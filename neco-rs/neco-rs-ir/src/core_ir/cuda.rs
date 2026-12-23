//! Typed host Driver API shims. Physical output cells belong to the backend.
use super::*;
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CudaIntrinsic {
    Init,
    DeviceGet,
    DeviceGetAttribute,
    ContextGetDevice,
    ContextCreate,
    ModuleLoad,
    FunctionGet,
    Synchronize,
    ContextDestroy,
    ModuleUnload,
    Allocate,
    ToDevice,
    FromDevice,
    Free,
    Launch,
    LaunchPack,
    LaunchPackSequence2,
    LaunchPackSequence3,
    LaunchPackSequence9,
    LaunchPackSequence7,
    LaunchPackSequence17,
    LaunchPackSequence9Wait,
    LaunchPackSequence10Wait,
    LaunchPackSequence12Wait,
    LaunchPackSequence11Wait,
    LaunchPackSequence5Wait,
    LaunchPackSequence13Wait,
    LaunchPackSequence14Wait,
    LaunchPackSequence16Wait,
    LaunchPackSequence1Wait,
    LaunchPackSequence15Wait,
    LaunchPackSequence17Wait,
    LaunchPackSequence10,
    Require,
}
impl CudaIntrinsic {
    fn name(self) -> &'static str {
        match self {
            Self::Init => "init",
            Self::DeviceGet => "device_get",
            Self::DeviceGetAttribute => "device_get_attribute",
            Self::ContextGetDevice => "ctx_get_device",
            Self::ContextCreate => "ctx_create",
            Self::ModuleLoad => "module_load",
            Self::FunctionGet => "function_get",
            Self::Synchronize => "sync",
            Self::ContextDestroy => "ctx_destroy",
            Self::ModuleUnload => "module_unload",
            Self::Allocate => "allocate",
            Self::ToDevice => "to_device",
            Self::FromDevice => "from_device",
            Self::Free => "free",
            Self::Launch => "launch",
            Self::LaunchPack => "launch_pack",
            Self::LaunchPackSequence2 => "launch_pack_sequence2",
            Self::LaunchPackSequence3 => "launch_pack_sequence3",
            Self::LaunchPackSequence7 => "launch_pack_sequence7",
            Self::LaunchPackSequence17 => "launch_pack_sequence17",
            Self::LaunchPackSequence9Wait => "launch_pack_sequence9_wait",
            Self::LaunchPackSequence10Wait => "launch_pack_sequence10_wait",
            Self::LaunchPackSequence12Wait => "launch_pack_sequence12_wait",
            Self::LaunchPackSequence11Wait => "launch_pack_sequence11_wait",
            Self::LaunchPackSequence5Wait => "launch_pack_sequence5_wait",
            Self::LaunchPackSequence13Wait => "launch_pack_sequence13_wait",
            Self::LaunchPackSequence14Wait => "launch_pack_sequence14_wait",
            Self::LaunchPackSequence16Wait => "launch_pack_sequence16_wait",
            Self::LaunchPackSequence1Wait => "launch_pack_sequence1_wait",
            Self::LaunchPackSequence15Wait => "launch_pack_sequence15_wait",
            Self::LaunchPackSequence17Wait => "launch_pack_sequence17_wait",
            Self::LaunchPackSequence10 => "launch_pack_sequence10",
            Self::LaunchPackSequence9 => "launch_pack_sequence9",
            Self::Require => "require",
        }
    }
    pub fn sequence_len(self) -> Option<usize> {
        match self {
            Self::LaunchPackSequence2 => Some(2),
            Self::LaunchPackSequence3 => Some(3),
            Self::LaunchPackSequence7 => Some(7),
            Self::LaunchPackSequence17 => Some(17),
            Self::LaunchPackSequence9Wait => Some(9),
            Self::LaunchPackSequence10Wait => Some(10),
            Self::LaunchPackSequence12Wait => Some(12),
            Self::LaunchPackSequence11Wait => Some(11),
            Self::LaunchPackSequence5Wait => Some(5),
            Self::LaunchPackSequence13Wait => Some(13),
            Self::LaunchPackSequence14Wait => Some(14),
            Self::LaunchPackSequence16Wait => Some(16),
            Self::LaunchPackSequence1Wait => Some(1),
            Self::LaunchPackSequence15Wait => Some(15),
            Self::LaunchPackSequence17Wait => Some(17),
            Self::LaunchPackSequence10 => Some(10),
            Self::LaunchPackSequence9 => Some(9),
            _ => None,
        }
    }
    pub fn has_wait_argument(self) -> bool {
        matches!(
            self,
            Self::LaunchPackSequence1Wait
                | Self::LaunchPackSequence9Wait
                | Self::LaunchPackSequence10Wait
                | Self::LaunchPackSequence12Wait
                | Self::LaunchPackSequence11Wait
                | Self::LaunchPackSequence5Wait
                | Self::LaunchPackSequence13Wait
                | Self::LaunchPackSequence14Wait
                | Self::LaunchPackSequence16Wait
                | Self::LaunchPackSequence15Wait
                | Self::LaunchPackSequence17Wait
        )
    }
    pub fn from_loaded_sequence(name: &str) -> Option<Self> {
        match name {
            "IO::cu_launch_loaded_sequence2" => Some(Self::LaunchPackSequence2),
            "IO::cu_launch_loaded_sequence3" => Some(Self::LaunchPackSequence3),
            "IO::cu_launch_loaded_sequence7" => Some(Self::LaunchPackSequence7),
            "IO::cu_launch_loaded_sequence17" => Some(Self::LaunchPackSequence17),
            "IO::cu_launch_loaded_sequence9_wait" => Some(Self::LaunchPackSequence9Wait),
            "IO::cu_launch_loaded_sequence10_wait" => Some(Self::LaunchPackSequence10Wait),
            "IO::cu_launch_loaded_sequence12_wait" => Some(Self::LaunchPackSequence12Wait),
            "IO::cu_launch_loaded_sequence11_wait" => Some(Self::LaunchPackSequence11Wait),
            "IO::cu_launch_loaded_sequence5_wait" => Some(Self::LaunchPackSequence5Wait),
            "IO::cu_launch_loaded_sequence13_wait" => Some(Self::LaunchPackSequence13Wait),
            "IO::cu_launch_loaded_sequence14_wait" => Some(Self::LaunchPackSequence14Wait),
            "IO::cu_launch_loaded_sequence16_wait" => Some(Self::LaunchPackSequence16Wait),
            "IO::cu_launch_loaded_sequence1_wait" => Some(Self::LaunchPackSequence1Wait),
            "IO::cu_launch_loaded_sequence15_wait" => Some(Self::LaunchPackSequence15Wait),
            "IO::cu_launch_loaded_sequence17_wait" => Some(Self::LaunchPackSequence17Wait),
            "IO::cu_launch_loaded_sequence10" => Some(Self::LaunchPackSequence10),
            "IO::cu_launch_loaded_sequence9" => Some(Self::LaunchPackSequence9),
            _ => None,
        }
    }
    pub fn effects(self) -> Effects {
        Effects {
            external: self != Self::Require,
            reads_memory: matches!(
                self,
                Self::ModuleLoad
                    | Self::FunctionGet
                    | Self::ToDevice
                    | Self::Launch
                    | Self::LaunchPack
                    | Self::LaunchPackSequence2
                    | Self::LaunchPackSequence3
                    | Self::LaunchPackSequence7
                    | Self::LaunchPackSequence17
                    | Self::LaunchPackSequence9Wait
                    | Self::LaunchPackSequence10Wait
                    | Self::LaunchPackSequence12Wait
                    | Self::LaunchPackSequence11Wait
                    | Self::LaunchPackSequence5Wait
                    | Self::LaunchPackSequence13Wait
                    | Self::LaunchPackSequence14Wait
                    | Self::LaunchPackSequence16Wait
                    | Self::LaunchPackSequence1Wait
                    | Self::LaunchPackSequence15Wait
                    | Self::LaunchPackSequence17Wait
                    | Self::LaunchPackSequence10
                    | Self::LaunchPackSequence9
            ),
            writes_memory: matches!(
                self,
                Self::Allocate
                    | Self::FromDevice
                    | Self::ToDevice
                    | Self::Launch
                    | Self::LaunchPack
                    | Self::LaunchPackSequence2
                    | Self::LaunchPackSequence3
                    | Self::LaunchPackSequence7
                    | Self::LaunchPackSequence17
                    | Self::LaunchPackSequence9Wait
                    | Self::LaunchPackSequence10Wait
                    | Self::LaunchPackSequence12Wait
                    | Self::LaunchPackSequence11Wait
                    | Self::LaunchPackSequence5Wait
                    | Self::LaunchPackSequence13Wait
                    | Self::LaunchPackSequence14Wait
                    | Self::LaunchPackSequence16Wait
                    | Self::LaunchPackSequence1Wait
                    | Self::LaunchPackSequence15Wait
                    | Self::LaunchPackSequence17Wait
                    | Self::LaunchPackSequence10
                    | Self::LaunchPackSequence9
            ),
            allocates: self == Self::Allocate,
            frees: self == Self::Free,
            may_trap: matches!(
                self,
                Self::Allocate
                    | Self::ToDevice
                    | Self::FromDevice
                    | Self::Free
                    | Self::Launch
                    | Self::LaunchPack
                    | Self::LaunchPackSequence2
                    | Self::LaunchPackSequence3
                    | Self::LaunchPackSequence7
                    | Self::LaunchPackSequence17
                    | Self::LaunchPackSequence9Wait
                    | Self::LaunchPackSequence10Wait
                    | Self::LaunchPackSequence12Wait
                    | Self::LaunchPackSequence11Wait
                    | Self::LaunchPackSequence5Wait
                    | Self::LaunchPackSequence13Wait
                    | Self::LaunchPackSequence14Wait
                    | Self::LaunchPackSequence16Wait
                    | Self::LaunchPackSequence1Wait
                    | Self::LaunchPackSequence15Wait
                    | Self::LaunchPackSequence17Wait
                    | Self::LaunchPackSequence10
                    | Self::LaunchPackSequence9
                    | Self::Require
            ),
            ..Effects::default()
        }
    }
}
fn element(m: &Module, device: TypeId) -> Option<TypeId> {
    let Type::Resource {
        kind: ResourceKind::ArrayVlPtx,
        arguments,
    } = m.types.get(device.0)?
    else {
        return None;
    };
    let [element] = arguments.as_slice() else {
        return None;
    };
    matches!(
        m.types.get(element.0)?,
        Type::I32 | Type::I64 | Type::U32 | Type::U64 | Type::F32 | Type::U8
    )
    .then_some(*element)
}
impl Module {
    /// Transfers keep the actual host descriptor and the same device owner.
    /// Only the host array may be a process alias; other CUDA contracts retain
    /// their ordinary signatures until explicitly modeled.
    pub fn process_cuda_result(
        &mut self,
        intrinsic: IntrinsicId,
        arguments: &[TypeId],
    ) -> Option<TypeId> {
        let declaration = self.intrinsics.get(intrinsic.0)?.clone();
        verify_contract(self, &declaration).ok()?;
        let (op, _, _) = decode(&declaration)?;
        let host_index = match op {
            CudaIntrinsic::ToDevice => 0,
            CudaIntrinsic::FromDevice => 1,
            _ => return None,
        };
        if arguments.len() != declaration.signature.parameters.len() {
            return None;
        }
        for (index, (actual, expected)) in arguments
            .iter()
            .zip(&declaration.signature.parameters)
            .enumerate()
        {
            if index == host_index {
                if !matches!(self.types.get(actual.0), Some(Type::ProcessAlias { payload }) if payload == expected)
                {
                    return None;
                }
            } else if actual != expected {
                return None;
            }
        }
        let Type::Tuple(mut fields) = self.types.get(declaration.signature.result.0)?.clone()
        else {
            return None;
        };
        fields[host_index] = arguments[host_index];
        Some(self.process_shape(declaration.signature.result, fields))
    }
    pub fn owned_cuda_intrinsic(
        &mut self,
        op: CudaIntrinsic,
        concrete: Option<TypeId>,
        host: Option<TypeId>,
    ) -> Option<IntrinsicId> {
        let int = self.intern_type(Type::I32);
        let boolean = self.intern_type(Type::Bool);
        let wide = self.intern_type(Type::I64);
        let bytes = self.intern_type(Type::StaticBytes);
        let unit = self.intern_type(Type::Unit);
        match op {
            CudaIntrinsic::Allocate | CudaIntrinsic::Free | CudaIntrinsic::Launch => {
                element(self, concrete?)?;
                if host.is_some() {
                    return None;
                }
            }
            CudaIntrinsic::ToDevice | CudaIntrinsic::FromDevice => {
                let element = element(self, concrete?)?;
                let Type::Resource {
                    kind: ResourceKind::Array { .. } | ResourceKind::ArrayVl,
                    arguments,
                } = self.types.get(host?.0)?
                else {
                    return None;
                };
                if arguments.as_slice() != [element] {
                    return None;
                }
            }
            CudaIntrinsic::LaunchPack
            | CudaIntrinsic::LaunchPackSequence2
            | CudaIntrinsic::LaunchPackSequence3
            | CudaIntrinsic::LaunchPackSequence7
            | CudaIntrinsic::LaunchPackSequence17
            | CudaIntrinsic::LaunchPackSequence9Wait
            | CudaIntrinsic::LaunchPackSequence10Wait
            | CudaIntrinsic::LaunchPackSequence12Wait
            | CudaIntrinsic::LaunchPackSequence11Wait
            | CudaIntrinsic::LaunchPackSequence5Wait
            | CudaIntrinsic::LaunchPackSequence13Wait
            | CudaIntrinsic::LaunchPackSequence14Wait
            | CudaIntrinsic::LaunchPackSequence16Wait
            | CudaIntrinsic::LaunchPackSequence1Wait
            | CudaIntrinsic::LaunchPackSequence15Wait
            | CudaIntrinsic::LaunchPackSequence17Wait
            | CudaIntrinsic::LaunchPackSequence10
            | CudaIntrinsic::LaunchPackSequence9 => {
                let Type::Tuple(fields) = self.types.get(concrete?.0)? else {
                    return None;
                };
                for t in fields {
                    if !matches!(self.types.get(t.0), Some(Type::I32 | Type::U32 | Type::U64)) {
                        element(self, *t)?;
                    }
                }
                if host.is_some() {
                    return None;
                }
            }
            _ if concrete.is_some() || host.is_some() => return None,
            _ => {}
        }
        let (parameters, result) = match op {
            CudaIntrinsic::Require => (vec![int], unit),
            CudaIntrinsic::Init => (vec![int], int),
            CudaIntrinsic::DeviceGet => (vec![int], self.intern_type(Type::Tuple(vec![int, int]))),
            CudaIntrinsic::DeviceGetAttribute => (
                vec![int, int],
                self.intern_type(Type::Tuple(vec![int, int])),
            ),
            CudaIntrinsic::ContextGetDevice => {
                (vec![], self.intern_type(Type::Tuple(vec![int, int])))
            }
            CudaIntrinsic::ContextCreate => (
                vec![int, int],
                self.intern_type(Type::Tuple(vec![int, wide])),
            ),
            CudaIntrinsic::ModuleLoad => {
                (vec![bytes], self.intern_type(Type::Tuple(vec![int, wide])))
            }
            CudaIntrinsic::FunctionGet => (
                vec![wide, bytes],
                self.intern_type(Type::Tuple(vec![int, wide])),
            ),
            CudaIntrinsic::Synchronize => (vec![], int),
            CudaIntrinsic::ContextDestroy | CudaIntrinsic::ModuleUnload => (vec![wide], int),
            CudaIntrinsic::Allocate => {
                let device = concrete?;
                (vec![int], self.intern_type(Type::Tuple(vec![int, device])))
            }
            CudaIntrinsic::Free => (vec![concrete?], unit),
            CudaIntrinsic::ToDevice => {
                let device = concrete?;
                let host = host?;
                (
                    vec![host, device, int],
                    self.intern_type(Type::Tuple(vec![host, device, int])),
                )
            }
            CudaIntrinsic::FromDevice => {
                let device = concrete?;
                let host = host?;
                (
                    vec![device, host, int],
                    self.intern_type(Type::Tuple(vec![device, host, int])),
                )
            }
            CudaIntrinsic::Launch
            | CudaIntrinsic::LaunchPack
            | CudaIntrinsic::LaunchPackSequence2
            | CudaIntrinsic::LaunchPackSequence3
            | CudaIntrinsic::LaunchPackSequence7
            | CudaIntrinsic::LaunchPackSequence17
            | CudaIntrinsic::LaunchPackSequence9Wait
            | CudaIntrinsic::LaunchPackSequence10Wait
            | CudaIntrinsic::LaunchPackSequence12Wait
            | CudaIntrinsic::LaunchPackSequence11Wait
            | CudaIntrinsic::LaunchPackSequence5Wait
            | CudaIntrinsic::LaunchPackSequence13Wait
            | CudaIntrinsic::LaunchPackSequence14Wait
            | CudaIntrinsic::LaunchPackSequence16Wait
            | CudaIntrinsic::LaunchPackSequence1Wait
            | CudaIntrinsic::LaunchPackSequence15Wait
            | CudaIntrinsic::LaunchPackSequence17Wait
            | CudaIntrinsic::LaunchPackSequence10
            | CudaIntrinsic::LaunchPackSequence9 => {
                let owner = concrete?;
                (
                    if let Some(count) = op.sequence_len() {
                        let mut arguments = vec![wide; count];
                        arguments.push(owner);
                        arguments.extend(std::iter::repeat_n(int, count + 3));
                        if op.has_wait_argument() {
                            arguments.push(boolean);
                        }
                        arguments
                    } else {
                        vec![wide, owner, int, int, int, int, int, int]
                    },
                    self.intern_type(Type::Tuple(vec![owner, int])),
                )
            }
        };
        let part = |ty: Option<TypeId>| ty.map_or("none".into(), |t| format!("t{}", t.0));
        let name = format!("owned.cuda.{}.{}.{}", op.name(), part(concrete), part(host));
        if let Some(i) = self
            .intrinsics
            .iter()
            .position(|i| i.namespace == Namespace::Cuda && i.name == name)
        {
            return Some(IntrinsicId(i));
        }
        Some(self.intrinsic(Intrinsic {
            namespace: Namespace::Cuda,
            name,
            signature: Signature { parameters, result },
            targets: vec![Target::Cpu],
            effects: op.effects(),
            constraints: vec![],
        }))
    }
}
pub fn decode(i: &Intrinsic) -> Option<(CudaIntrinsic, Option<TypeId>, Option<TypeId>)> {
    if i.namespace != Namespace::Cuda {
        return None;
    }
    let parts: Vec<_> = i.name.strip_prefix("owned.cuda.")?.split('.').collect();
    let [name, concrete, host] = parts.as_slice() else {
        return None;
    };
    let op = match *name {
        "init" => CudaIntrinsic::Init,
        "device_get" => CudaIntrinsic::DeviceGet,
        "device_get_attribute" => CudaIntrinsic::DeviceGetAttribute,
        "ctx_get_device" => CudaIntrinsic::ContextGetDevice,
        "ctx_create" => CudaIntrinsic::ContextCreate,
        "module_load" => CudaIntrinsic::ModuleLoad,
        "function_get" => CudaIntrinsic::FunctionGet,
        "sync" => CudaIntrinsic::Synchronize,
        "ctx_destroy" => CudaIntrinsic::ContextDestroy,
        "module_unload" => CudaIntrinsic::ModuleUnload,
        "allocate" => CudaIntrinsic::Allocate,
        "to_device" => CudaIntrinsic::ToDevice,
        "from_device" => CudaIntrinsic::FromDevice,
        "free" => CudaIntrinsic::Free,
        "launch" => CudaIntrinsic::Launch,
        "launch_pack" => CudaIntrinsic::LaunchPack,
        "launch_pack_sequence2" => CudaIntrinsic::LaunchPackSequence2,
        "launch_pack_sequence3" => CudaIntrinsic::LaunchPackSequence3,
        "launch_pack_sequence7" => CudaIntrinsic::LaunchPackSequence7,
        "launch_pack_sequence17" => CudaIntrinsic::LaunchPackSequence17,
        "launch_pack_sequence9_wait" => CudaIntrinsic::LaunchPackSequence9Wait,
        "launch_pack_sequence10_wait" => CudaIntrinsic::LaunchPackSequence10Wait,
        "launch_pack_sequence12_wait" => CudaIntrinsic::LaunchPackSequence12Wait,
        "launch_pack_sequence11_wait" => CudaIntrinsic::LaunchPackSequence11Wait,
        "launch_pack_sequence5_wait" => CudaIntrinsic::LaunchPackSequence5Wait,
        "launch_pack_sequence13_wait" => CudaIntrinsic::LaunchPackSequence13Wait,
        "launch_pack_sequence14_wait" => CudaIntrinsic::LaunchPackSequence14Wait,
        "launch_pack_sequence16_wait" => CudaIntrinsic::LaunchPackSequence16Wait,
        "launch_pack_sequence1_wait" => CudaIntrinsic::LaunchPackSequence1Wait,
        "launch_pack_sequence15_wait" => CudaIntrinsic::LaunchPackSequence15Wait,
        "launch_pack_sequence17_wait" => CudaIntrinsic::LaunchPackSequence17Wait,
        "launch_pack_sequence10" => CudaIntrinsic::LaunchPackSequence10,
        "launch_pack_sequence9" => CudaIntrinsic::LaunchPackSequence9,
        "require" => CudaIntrinsic::Require,
        _ => return None,
    };
    fn part(s: &str) -> Option<Option<TypeId>> {
        if s == "none" {
            Some(None)
        } else {
            Some(Some(TypeId(s.strip_prefix('t')?.parse().ok()?)))
        }
    }
    Some((op, part(concrete)?, part(host)?))
}
#[allow(
    clippy::result_large_err,
    reason = "Keep structured public Diagnostic errors consistent with the verifier API."
)]
pub(crate) fn verify_contract(m: &Module, i: &Intrinsic) -> std::result::Result<(), Diagnostic> {
    if i.namespace != Namespace::Cuda || !i.name.starts_with("owned.") {
        return Ok(());
    }
    let invalid = || Diagnostic {
        kind: ErrorKind::Intrinsic,
        function: None,
        block: None,
        instruction: None,
        origin: None,
        message: "invalid owned CUDA intrinsic contract".into(),
    };
    let (op, concrete, host) = decode(i).ok_or_else(invalid)?;
    let mut expected = Module {
        types: m.types.clone(),
        ..Module::default()
    };
    let id = expected
        .owned_cuda_intrinsic(op, concrete, host)
        .ok_or_else(invalid)?;
    let e = &expected.intrinsics[id.0];
    if i.name != e.name
        || i.signature != e.signature
        || i.effects != e.effects
        || i.targets != e.targets
        || i.constraints != e.constraints
    {
        return Err(invalid());
    }
    Ok(())
}
