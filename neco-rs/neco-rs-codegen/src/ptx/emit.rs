use crate::{Result, core_ir as c};
use std::collections::{BTreeMap, BTreeSet};

use super::error;

pub(super) fn emit(
    verified: &c::VerifiedModule<'_>,
    entry: c::FunctionId,
    name: &str,
    target: &str,
    warp_block_x: Option<i32>,
) -> Result<Vec<u8>> {
    Emitter::new(verified.module(), entry)?.compile(name, target, warp_block_x)
}

#[derive(Clone, PartialEq, Eq)]
struct Register {
    ty: c::TypeId,
    name: String,
}
struct Emitter<'a> {
    module: &'a c::Module,
    function: c::FunctionId,
    values: BTreeMap<c::ValueId, Vec<Register>>,
    types: BTreeMap<c::ValueId, c::TypeId>,
    counters: [usize; 4],
    text: String,
    edge_id: usize,
    shared: String,
    shared_count: usize,
}
impl<'a> Emitter<'a> {
    fn new(module: &'a c::Module, function: c::FunctionId) -> Result<Self> {
        let mut this = Self {
            module,
            function,
            values: BTreeMap::new(),
            types: BTreeMap::new(),
            counters: [1; 4],
            text: String::new(),
            edge_id: 0,
            shared: String::new(),
            shared_count: 0,
        };
        let f = &module.functions[function.0];
        // Expanded helpers forward every live view through many branches.
        // A block parameter with one common incoming register needs no copy.
        // Only reuse already allocated registers. Loop headers with unresolved
        // back edges keep their own registers for parallel assignment.
        let mut incoming = vec![Vec::new(); f.blocks.len()];
        for block in &f.blocks {
            if let Some(term) = &block.terminator {
                for edge in term.edges() {
                    incoming[edge.block.index].push(edge);
                }
            }
        }
        for (index, b) in f.blocks.iter().enumerate() {
            for (slot, v) in b.parameters.iter().enumerate() {
                let edges = &incoming[index];
                let common = edges.first().and_then(|first| {
                    let regs = this.values.get(&first.arguments[slot])?;
                    (index != f.entry.index
                        && edges
                            .iter()
                            .all(|edge| this.values.get(&edge.arguments[slot]) == Some(regs)))
                    .then(|| regs.clone())
                });
                let regs = match common {
                    Some(regs) => regs,
                    None => this.allocate(v.ty)?,
                };
                this.values.insert(v.id, regs);
                this.types.insert(v.id, v.ty);
            }
            for ins in &b.instructions {
                let v = &ins.result;
                let regs = this.allocate(v.ty)?;
                this.values.insert(v.id, regs);
                this.types.insert(v.id, v.ty);
            }
        }
        Ok(this)
    }
    fn allocate(&mut self, ty: c::TypeId) -> Result<Vec<Register>> {
        let class = match &self.module.types[ty.0] {
            c::Type::Unit => return Ok(vec![]),
            c::Type::Tuple(fields) | c::Type::Struct { fields, .. } => {
                return fields
                    .iter()
                    .flat_map(|t| {
                        self.allocate(*t)
                            .map_or_else(|e| vec![Err(e)], |xs| xs.into_iter().map(Ok).collect())
                    })
                    .collect();
            }
            c::Type::I32 | c::Type::U32 | c::Type::U8 => 0,
            c::Type::I64
            | c::Type::U64
            | c::Type::Resource {
                kind: c::ResourceKind::DeviceView | c::ResourceKind::SharedView,
                ..
            } => 1,
            c::Type::F32 => 2,
            c::Type::Bool => 3,
            _ => return Err(error("unsupported PTX value type")),
        };
        let prefix = ["r", "rd", "f", "p"][class];
        let name = format!("%{prefix}{}", self.counters[class]);
        self.counters[class] += 1;
        Ok(vec![Register { ty, name }])
    }
    fn instruction(&mut self, text: impl AsRef<str>) {
        self.text.push_str("    ");
        self.text.push_str(text.as_ref());
        self.text.push_str(";\n");
    }
    fn scalar(&self, id: c::ValueId) -> Result<Register> {
        let regs = &self.values[&id];
        if regs.len() != 1 {
            return Err(error("expected scalar"));
        }
        Ok(regs[0].clone())
    }
    fn mov(&mut self, to: &Register, from: &Register) {
        let suffix = match self.module.types[to.ty.0] {
            c::Type::Bool => "pred",
            c::Type::F32 => "f32",
            c::Type::I64 | c::Type::U64 | c::Type::Resource { .. } => "b64",
            _ => "b32",
        };
        self.instruction(format!("mov.{suffix} {}, {}", to.name, from.name));
    }
    fn copy(&mut self, to: &[Register], from: &[Register]) -> Result<()> {
        if to.len() != from.len() {
            return Err(error("aggregate layout mismatch"));
        }
        for (a, b) in to.iter().zip(from) {
            self.mov(a, b);
        }
        Ok(())
    }
    /// Preserve parallel assignment for exchanges and longer cycles.
    /// Only sources also written on this edge need a snapshot.
    fn edge(&mut self, edge: &c::Edge) -> Result<()> {
        let params = &self.module.functions[self.function.0].blocks[edge.block.index].parameters;
        let mut copies = vec![];
        let mut written = BTreeSet::new();
        for (parameter, argument) in params.iter().zip(&edge.arguments) {
            let src = &self.values[argument];
            let dst = &self.values[&parameter.id];
            if src != dst {
                written.extend(dst.iter().map(|r| r.name.clone()));
                copies.push((parameter.ty, dst.clone(), src.clone()));
            }
        }
        for (ty, _, src) in &mut copies {
            if src.iter().any(|r| written.contains(&r.name)) {
                let temps = self.allocate(*ty)?;
                self.copy(&temps, src)?;
                *src = temps;
            }
        }
        for (_, dst, src) in copies {
            self.copy(&dst, &src)?;
        }
        self.instruction(format!("bra B{}", edge.block.index));
        Ok(())
    }
    fn compile(mut self, name: &str, target: &str, warp_block_x: Option<i32>) -> Result<Vec<u8>> {
        let f = &self.module.functions[self.function.0];
        if f.target != c::Target::Ptx {
            return Err(error("entry is not PTX"));
        }
        let mut params = vec![];
        for (i, (ty, v)) in f
            .signature
            .parameters
            .iter()
            .zip(&f.blocks[f.entry.index].parameters)
            .enumerate()
        {
            let suffix = match self.module.types[ty.0] {
                c::Type::I32 | c::Type::U32 => "u32",
                c::Type::I64
                | c::Type::U64
                | c::Type::Resource {
                    kind: c::ResourceKind::DeviceView,
                    ..
                } => "u64",
                c::Type::F32 => "f32",
                c::Type::U8 => "u8",
                _ => return Err(error("kernel parameter ABI")),
            };
            params.push(format!("    .param .{suffix} arg{i}"));
            let reg = self.scalar(v.id)?;
            self.instruction(format!("ld.param.{suffix} {}, [arg{i}]", reg.name));
        }
        if let Some(block_x) = warp_block_x {
            // Unlike reqntid, this executable check does not assume a valid launch.
            // Block dimensions are uniform even for a partially active warp.
            for (axis, expected) in [("x", block_x), ("y", 1), ("z", 1)] {
                let word = format!("%r{}", self.counters[0]);
                self.counters[0] += 1;
                let pred = format!("%p{}", self.counters[3]);
                self.counters[3] += 1;
                self.instruction(format!("mov.u32 {word}, %ntid.{axis}"));
                self.instruction(format!("setp.ne.u32 {pred}, {word}, {expected}"));
                self.instruction(format!("@{pred} trap"));
            }
        }
        self.instruction(format!("bra B{}", f.entry.index));
        for (index, block) in f.blocks.iter().enumerate() {
            self.text.push_str(&format!("B{index}:\n"));
            for ins in &block.instructions {
                self.operation(ins)?;
            }
            match block
                .terminator
                .as_ref()
                .ok_or_else(|| error("missing terminator"))?
            {
                c::Terminator::Br(e) => self.edge(e)?,
                c::Terminator::CondBr { condition, yes, no } => {
                    let p = self.scalar(*condition)?;
                    let id = self.edge_id;
                    self.edge_id += 1;
                    self.instruction(format!("@{} bra E{id}", p.name));
                    self.edge(no)?;
                    self.text.push_str(&format!("E{id}:\n"));
                    self.edge(yes)?;
                }
                c::Terminator::Return { .. } => self.instruction("ret"),
                c::Terminator::Trap { .. } => self.instruction("trap"),
                _ => return Err(error("host terminator in PTX")),
            }
        }
        let word_regs = if warp_block_x.is_some() {
            "b32 %r"
        } else {
            "u32 %r"
        };
        let regs = [word_regs, "u64 %rd", "f32 %f", "pred %p"]
            .iter()
            .zip(self.counters)
            .filter(|(_, n)| *n > 1)
            .map(|(s, n)| format!("    .reg .{s}<{n}>;\n"))
            .collect::<String>();
        let launch = warp_block_x
            .map(|block_x| format!(".maxntid {block_x}, 1, 1\n"))
            .unwrap_or_default();
        let mut bytes = format!(".version 7.0\n.target {target}\n.address_size 64\n\n.visible .entry {name}(\n{}\n)\n{launch}{{\n{}{regs}{}}}\n", params.join(",\n"), self.shared, self.text).into_bytes();
        bytes.push(0);
        Ok(bytes)
    }
    fn operation(&mut self, ins: &c::Instruction) -> Result<()> {
        use c::Operation as O;
        let dst = self.values[&ins.result.id].clone();
        match &ins.operation {
            O::Constant(id) => {
                let literal = match self.module.constants[id.0] {
                    c::Constant::Unit => return Ok(()),
                    c::Constant::Bool(b) => {
                        self.instruction(format!(
                            "setp.ne.u32 {}, {}, 0",
                            dst[0].name,
                            u8::from(b)
                        ));
                        return Ok(());
                    }
                    c::Constant::I32(n) => n.to_string(),
                    c::Constant::I64(n) => n.to_string(),
                    c::Constant::U32(n) => n.to_string(),
                    c::Constant::U64(n) => n.to_string(),
                    c::Constant::U8(n) => n.to_string(),
                    c::Constant::F32Bits(n) => format!("0f{n:08x}"),
                    _ => return Err(error("host constant")),
                };
                let suffix = match self.module.types[ins.result.ty.0] {
                    c::Type::I64 | c::Type::U64 => "u64",
                    c::Type::F32 => "f32",
                    _ => "u32",
                };
                self.instruction(format!("mov.{suffix} {}, {literal}", dst[0].name));
            }
            O::Aggregate(values) => {
                let src = values
                    .iter()
                    .flat_map(|v| self.values[v].clone())
                    .collect::<Vec<_>>();
                self.copy(&dst, &src)?;
            }
            O::Project { aggregate, field } => {
                let aggregate_ty = self.value_type(*aggregate)?;
                let fields = match &self.module.types[aggregate_ty.0] {
                    c::Type::Tuple(xs) | c::Type::Struct { fields: xs, .. } => xs,
                    _ => return Err(error("projection type")),
                };
                let start = fields
                    .iter()
                    .take(*field)
                    .map(|t| self.width(*t))
                    .sum::<usize>();
                let src = self.values[aggregate][start..start + dst.len()].to_vec();
                self.copy(&dst, &src)?;
            }
            O::Binary { op, lhs, rhs } => {
                let a = self.scalar(*lhs)?;
                let mut b = self.scalar(*rhs)?;
                let ty = &self.module.types[a.ty.0];
                let opcode = binary(*op, ty)?;
                if matches!(op, c::BinaryOp::Shl | c::BinaryOp::Shr)
                    && matches!(ty, c::Type::I64 | c::Type::U64)
                {
                    let tmp = self.allocate(a.ty)?[0].clone();
                    self.instruction(format!("and.b64 {}, {}, 63", tmp.name, b.name));
                    // The physical shift count is u32 even in an all-i64 IR.
                    b = Register {
                        ty: a.ty,
                        name: format!("%r{}", self.counters[0]),
                    };
                    self.counters[0] += 1;
                    self.instruction(format!("cvt.u32.u64 {}, {}", b.name, tmp.name));
                }
                if matches!(ty, c::Type::U32 | c::Type::U64)
                    && matches!(op, c::BinaryOp::Div | c::BinaryOp::Rem)
                {
                    let pred = format!("%p{}", self.counters[3]);
                    self.counters[3] += 1;
                    let suffix = if *ty == c::Type::U64 { "u64" } else { "u32" };
                    self.instruction(format!("setp.eq.{suffix} {pred}, {}, 0", b.name));
                    self.instruction(format!("@{pred} trap"));
                }
                if matches!(op, c::BinaryOp::Shl | c::BinaryOp::Shr) && *ty == c::Type::U32 {
                    let tmp = self.allocate(a.ty)?[0].clone();
                    self.instruction(format!("and.b32 {}, {}, 31", tmp.name, b.name));
                    b = tmp;
                }
                self.instruction(format!("{opcode} {}, {}, {}", dst[0].name, a.name, b.name));
            }
            O::Compare { op, lhs, rhs } => {
                let a = self.scalar(*lhs)?;
                let b = self.scalar(*rhs)?;
                let kind = match op {
                    c::Comparison::Eq => "eq",
                    c::Comparison::Lt => "lt",
                    c::Comparison::Le => "le",
                    c::Comparison::Gt => "gt",
                    c::Comparison::Ge => "ge",
                };
                let suffix = match self.module.types[a.ty.0] {
                    c::Type::F32 => "f32",
                    c::Type::I32 => "s32",
                    c::Type::U32 => "u32",
                    c::Type::U64 => "u64",
                    _ => return Err(error("comparison type")),
                };
                self.instruction(format!(
                    "setp.{kind}.{suffix} {}, {}, {}",
                    dst[0].name, a.name, b.name
                ));
            }
            O::Sqrt(v) => {
                let a = self.scalar(*v)?;
                self.instruction(format!("sqrt.rn.f32 {}, {}", dst[0].name, a.name));
            }
            O::Convert(v) => {
                let a = self.scalar(*v)?;
                let opcode = match (
                    &self.module.types[a.ty.0],
                    &self.module.types[ins.result.ty.0],
                ) {
                    (c::Type::I32, c::Type::F32) => "cvt.rn.f32.s32".to_string(),
                    (c::Type::F32, c::Type::I32) => "cvt.rzi.s32.f32".to_string(),
                    (from, to) if c::conversion_allowed(from, to, c::Target::Ptx) => {
                        let suffix = |t: &c::Type| match t {
                            c::Type::I32 => "s32",
                            c::Type::I64 => "s64",
                            c::Type::U32 => "u32",
                            c::Type::U64 => "u64",
                            c::Type::U8 => "u8",
                            _ => unreachable!(),
                        };
                        // Convert signed i32 to a signed 64-bit pattern before interpreting as unsigned.
                        if matches!(from, c::Type::I32) && matches!(to, c::Type::U64) {
                            "cvt.s64.s32".to_string()
                        } else {
                            format!("cvt.{}.{}", suffix(to), suffix(from))
                        }
                    }
                    _ => return Err(error("conversion type")),
                };
                self.instruction(format!("{opcode} {}, {}", dst[0].name, a.name));
            }
            O::Bitcast(v) => {
                let a = self.scalar(*v)?;
                self.instruction(format!("mov.b32 {}, {}", dst[0].name, a.name));
            }
            O::Intrinsic {
                intrinsic,
                arguments,
            } => self.intrinsic(*intrinsic, arguments, &dst)?,
            _ => return Err(error(format!("unsupported operation {:?}", ins.operation))),
        }
        Ok(())
    }
    fn width(&self, ty: c::TypeId) -> usize {
        match &self.module.types[ty.0] {
            c::Type::Unit => 0,
            c::Type::Tuple(xs) | c::Type::Struct { fields: xs, .. } => {
                xs.iter().map(|t| self.width(*t)).sum()
            }
            _ => 1,
        }
    }
    fn value_type(&self, v: c::ValueId) -> Result<c::TypeId> {
        self.types
            .get(&v)
            .copied()
            .ok_or_else(|| error("value type"))
    }
    fn intrinsic(
        &mut self,
        id: c::IntrinsicId,
        args: &[c::ValueId],
        dst: &[Register],
    ) -> Result<()> {
        let d = &self.module.intrinsics[id.0];
        let name = c::ptx::decode(self.module, d).ok_or_else(|| error("intrinsic contract"))?;
        if let Some(reg) = c::ptx::special_register(name) {
            self.instruction(format!("mov.u32 {}, {reg}", dst[0].name));
            return Ok(());
        }
        if name == "warp_index" {
            let out = &dst[0].name;
            // Linear CTA thread order is x-fastest, including multidimensional blocks.
            // The hardware %warpid may change during execution and is not a CTA-local index.
            let coord = self.allocate(dst[0].ty)?.remove(0).name;
            let extent = self.allocate(dst[0].ty)?.remove(0).name;
            let linear = self.allocate(dst[0].ty)?.remove(0).name;
            self.instruction(format!("mov.u32 {linear}, %tid.z"));
            self.instruction(format!("mov.u32 {extent}, %ntid.y"));
            self.instruction(format!("mov.u32 {coord}, %tid.y"));
            self.instruction(format!("mad.lo.u32 {linear}, {linear}, {extent}, {coord}"));
            self.instruction(format!("mov.u32 {extent}, %ntid.x"));
            self.instruction(format!("mov.u32 {coord}, %tid.x"));
            self.instruction(format!("mad.lo.u32 {linear}, {linear}, {extent}, {coord}"));
            self.instruction(format!("shr.u32 {out}, {linear}, 5"));
            return Ok(());
        }
        if name == "warp_shuffle_xor_f32" {
            let value = self.scalar(args[0])?;
            let lane_mask = self.scalar(args[1])?;
            let bits = &self.allocate(lane_mask.ty)?[0].name;
            self.instruction(format!("mov.b32 {bits}, {}", value.name));
            self.instruction(format!(
                "shfl.sync.bfly.b32 {bits}, {bits}, {}, 31, 0xffffffff",
                lane_mask.name
            ));
            self.instruction(format!("mov.b32 {}, {bits}", dst[0].name));
            return Ok(());
        }
        if c::ptx::block_collective(name) {
            if name == "block_barrier_wait_async" {
                self.instruction("cp.async.wait_all");
            }
            self.instruction("bar.sync 0");
            return Ok(());
        }
        if name == "shared_end" {
            return Ok(());
        }
        if matches!(name, "shared_i32" | "shared_f32") {
            let length = self.module.functions[self.function.0]
                .blocks
                .iter()
                .flat_map(|b| &b.instructions)
                .find_map(|i| {
                    if i.result.id == args[0]
                        && let c::Operation::Constant(k) = i.operation
                        && let c::Constant::I32(n) = self.module.constants[k.0]
                    {
                        Some(n)
                    } else {
                        None
                    }
                })
                .ok_or_else(|| error("static shared literal length"))?;
            let bytes = u32::try_from(length)
                .ok()
                .filter(|n| *n > 0)
                .and_then(|n| n.checked_mul(4))
                .ok_or_else(|| error("static shared size overflow"))?;
            let symbol = format!("shared_{}", self.shared_count);
            self.shared_count += 1;
            self.shared
                .push_str(&format!("    .shared .align 16 .b8 {symbol}[{bytes}];\n"));
            self.instruction(format!("mov.u64 {}, {symbol}", dst[0].name));
            return Ok(());
        }
        if name == "pack_f16x2" {
            let lo = self.scalar(args[0])?;
            let hi = self.scalar(args[1])?;
            self.text.push_str(&format!(
                "    {{ .reg .b32 pair; cvt.rn.f16x2.f32 pair, {}, {}; mov.b32 {}, pair; }}\n",
                hi.name, lo.name, dst[0].name
            ));
            return Ok(());
        }
        if name == "exp2_approx_f32" {
            let input = self.scalar(args[0])?;
            self.instruction(format!("ex2.approx.f32 {}, {}", dst[0].name, input.name));
            return Ok(());
        }
        if matches!(name, "div_approx_f32" | "max_f32") {
            let opcode = if name == "max_f32" {
                "max.f32"
            } else {
                "div.approx.f32"
            };
            let a = self.scalar(args[0])?;
            let b = self.scalar(args[1])?;
            self.instruction(format!("{opcode} {}, {}, {}", dst[0].name, a.name, b.name));
            return Ok(());
        }
        if name == "unpack_f16_low" {
            let input = self.scalar(args[0])?;
            self.text.push_str(&format!(
                "    {{ .reg .b16 lo, hi; mov.b32 {{lo, hi}}, {}; cvt.f32.f16 {}, lo; }}\n",
                input.name, dst[0].name
            ));
            return Ok(());
        }
        if matches!(name, "mma_bf16" | "mma_f16") {
            let input_type = if name == "mma_bf16" { "bf16" } else { "f16" };
            let vector = |regs: &[Register]| {
                format!(
                    "{{{}}}",
                    regs.iter()
                        .map(|r| r.name.as_str())
                        .collect::<Vec<_>>()
                        .join(", ")
                )
            };
            self.instruction(format!(
                "mma.sync.aligned.m16n8k16.row.col.f32.{input_type}.{input_type}.f32 {}, {}, {}, {}",
                vector(dst),
                vector(&self.values[&args[0]]),
                vector(&self.values[&args[1]]),
                vector(&self.values[&args[2]])
            ));
            return Ok(());
        }
        if let Some(count) = c::ptx::ldmatrix_count(name) {
            let base = self.scalar(args[0])?;
            let index = self.scalar(args[1])?;
            let address = self.allocate(base.ty)?[0].clone();
            self.instruction(format!("mul.wide.s32 {}, {}, 4", address.name, index.name));
            self.instruction(format!(
                "add.u64 {}, {}, {}",
                address.name, base.name, address.name
            ));
            let words = dst[1..]
                .iter()
                .map(|reg| reg.name.as_str())
                .collect::<Vec<_>>()
                .join(", ");
            self.instruction(format!(
                "ldmatrix.sync.aligned.m8n8.x{count}.shared.b16 {{{words}}}, [{}]",
                address.name
            ));
            self.mov(&dst[0], &base);
            return Ok(());
        }
        if matches!(
            name,
            "copy_to_shared_v4" | "copy_to_shared_v4_async" | "copy_to_shared_v4_async_ca"
        ) {
            let source = self.scalar(args[0])?;
            let source_index = self.scalar(args[1])?;
            let destination = self.scalar(args[2])?;
            let destination_index = self.scalar(args[3])?;
            self.text.push_str(&format!(
                concat!(
                    "    {{\n",
                    "        .reg .b64 src, dst;\n",
                    "        .reg .b32 a, b, c, d;\n",
                    "        mul.wide.s32 src, {}, 4;\n",
                    "        add.u64 src, {}, src;\n",
                    "        mul.wide.s32 dst, {}, 4;\n",
                    "        add.u64 dst, {}, dst;\n",
                ),
                source_index.name, source.name, destination_index.name, destination.name
            ));
            if name != "copy_to_shared_v4" {
                let cache = if name == "copy_to_shared_v4_async_ca" {
                    "ca"
                } else {
                    "cg"
                };
                self.text.push_str("        cvt.u32.u64 a, dst;\n");
                self.text.push_str(&format!(
                    "        cp.async.{cache}.shared.global [a], [src], 16;\n"
                ));
            } else {
                self.text.push_str(concat!(
                    "        ld.global.v4.b32 {a, b, c, d}, [src];\n",
                    "        st.shared.v4.b32 [dst], {a, b, c, d};\n",
                ));
            }
            self.text.push_str("    }\n");
            self.mov(&dst[0], &source);
            self.mov(&dst[1], &destination);
            return Ok(());
        }
        let base = self.scalar(args[0])?;
        let index = self.scalar(args[1])?;
        let c::Type::Resource { arguments, .. } = &self.module.types[base.ty.0] else {
            return Err(error("device view"));
        };
        let element = arguments[0];
        let suffix = match self.module.types[element.0] {
            c::Type::I32 | c::Type::U32 => "u32",
            c::Type::I64 | c::Type::U64 => "u64",
            c::Type::F32 => "f32",
            c::Type::U8 => "u8",
            _ => return Err(error("device element")),
        };
        let size = match self.module.types[element.0] {
            c::Type::I64 | c::Type::U64 => 8,
            c::Type::U8 => 1,
            _ => 4,
        };
        let address = self.allocate(base.ty)?[0].clone();
        self.instruction(format!(
            "mul.wide.s32 {}, {}, {size}",
            address.name, index.name
        ));
        self.instruction(format!(
            "add.u64 {}, {}, {}",
            address.name, base.name, address.name
        ));
        let space = if name.starts_with("shared_") {
            "shared"
        } else {
            "global"
        };
        if matches!(
            name,
            "device_get_v2" | "device_set_v2" | "device_get_v4" | "device_set_v4"
        ) {
            let width = if name.ends_with("_v2") { 2 } else { 4 };
            let load = name.starts_with("device_get_");
            let registers = if load {
                &dst[1..]
            } else {
                &self.values[&args[2]]
            };
            let words = registers
                .iter()
                .map(|r| r.name.as_str())
                .collect::<Vec<_>>()
                .join(", ");
            let instruction = if load {
                format!("ld.global.v{width}.b32 {{{words}}}, [{}]", address.name)
            } else {
                format!("st.global.v{width}.b32 [{}], {{{words}}}", address.name)
            };
            self.instruction(instruction);
        } else if matches!(name, "device_get" | "device_get_streaming" | "shared_get") {
            let cache = if name == "device_get_streaming" {
                ".cs"
            } else {
                ""
            };
            self.instruction(format!(
                "ld.{space}{cache}.{suffix} {}, [{}]",
                dst[1].name, address.name
            ));
        } else {
            let value = self.scalar(args[2])?;
            self.instruction(format!(
                "st.{space}.{suffix} [{}], {}",
                address.name, value.name
            ));
        }
        self.mov(&dst[0], &base);
        Ok(())
    }
}
fn binary(op: c::BinaryOp, ty: &c::Type) -> Result<&'static str> {
    use c::BinaryOp::*;
    Ok(match (ty, op) {
        (c::Type::I32, Add) => "add.s32",
        (c::Type::I32, Sub) => "sub.s32",
        (c::Type::I32, Mul) => "mul.lo.s32",
        (c::Type::I32, Div) => "div.s32",
        (c::Type::I32, Rem) => "rem.s32",
        (c::Type::I32, Xor) => "xor.b32",
        (c::Type::I32, Shl) => "shl.b32",
        (c::Type::I32, Shr) => "shr.u32",
        (c::Type::U32, Add) => "add.u32",
        (c::Type::U32, Sub) => "sub.u32",
        (c::Type::U32, Mul) => "mul.lo.u32",
        (c::Type::U32, Div) => "div.u32",
        (c::Type::U32, Rem) => "rem.u32",
        (c::Type::U32, Xor) => "xor.b32",
        (c::Type::U32, Shl) => "shl.b32",
        (c::Type::U32, Shr) => "shr.u32",
        (c::Type::U64, Add) => "add.u64",
        (c::Type::U64, Sub) => "sub.u64",
        (c::Type::U64, Mul) => "mul.lo.u64",
        (c::Type::U64, Div) => "div.u64",
        (c::Type::U64, Rem) => "rem.u64",
        (c::Type::U64, Xor) => "xor.b64",
        (c::Type::U64, Shl) => "shl.b64",
        (c::Type::U64, Shr) => "shr.u64",
        (c::Type::I64, Add) => "add.s64",
        (c::Type::I64, Sub) => "sub.s64",
        (c::Type::I64, Mul) => "mul.lo.s64",
        (c::Type::I64, Div) => "div.s64",
        (c::Type::I64, Xor) => "xor.b64",
        (c::Type::I64, Shl) => "shl.b64",
        (c::Type::I64, Shr) => "shr.u64",
        (c::Type::F32, Add) => "add.rn.f32",
        (c::Type::F32, Sub) => "sub.rn.f32",
        (c::Type::F32, Mul) => "mul.rn.f32",
        (c::Type::F32, Div) => "div.rn.f32",
        _ => return Err(error("binary operation type")),
    })
}
