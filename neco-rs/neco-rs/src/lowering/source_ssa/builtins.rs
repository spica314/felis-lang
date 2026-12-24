use super::*;

impl Emitter<'_> {
    fn cuda_call(
        &mut self,
        op: c::CudaIntrinsic,
        values: &[V],
        concrete: Option<c::TypeId>,
    ) -> Result<V> {
        let intrinsic = self
            .module
            .owned_cuda_intrinsic(op, concrete, None)
            .ok_or_else(|| error("invalid generated CUDA signature"))?;
        let ty = self.module.intrinsics[intrinsic.0].signature.result;
        self.emit(ty, values, |arguments| c::Operation::Intrinsic {
            intrinsic,
            arguments,
        })
    }
    pub(super) fn ptx_intrinsic(&mut self, name: &str, ty: c::TypeId, values: &[V]) -> Result<V> {
        let parameters = values.iter().map(|v| self.value(*v).ty).collect();
        let declaration =
            c::ptx::declaration(name, parameters, ty).map_err(crate::Error::Unsupported)?;
        let intrinsic = self
            .module
            .intrinsics
            .iter()
            .position(|i| i.namespace == c::Namespace::Ptx && i.name == declaration.name)
            .map(c::IntrinsicId)
            .unwrap_or_else(|| self.module.intrinsic(declaration));
        self.emit(ty, values, |arguments| c::Operation::Intrinsic {
            intrinsic,
            arguments,
        })
    }
    pub(super) fn builtin(&mut self, id: N, name: &str, ty: c::TypeId, values: &[V]) -> Result<V> {
        use crate::lowering::scalar::ScalarPrimitive as P;
        if matches!(
            name,
            "device_get"
                | "device_get_streaming"
                | "device_set"
                | "mma_bf16"
                | "mma_f16"
                | "pack_f16x2"
                | "unpack_f16_low"
                | "warp_shuffle_xor_f32"
                | "shared_i32"
                | "shared_f32"
                | "shared_get"
                | "shared_set"
                | "copy_to_shared_v4"
                | "copy_to_shared_v4_async"
                | "copy_to_shared_v4_async_ca"
                | "device_get_v2"
                | "device_get_v4"
                | "device_set_v2"
                | "device_set_v4"
                | "exp2_approx_f32"
                | "div_approx_f32"
                | "max_f32"
                | "shared_ldmatrix_x2"
                | "shared_ldmatrix_x4"
                | "shared_end"
                | "block_barrier"
                | "block_barrier_wait_async"
        ) {
            return self.ptx_intrinsic(name, ty, values);
        }
        if let Some(primitive) = crate::lowering::scalar::scalar_primitive(name) {
            let operation = |args: Vec<c::ValueId>| match primitive {
                P::Binary { op, .. } => c::Operation::Binary {
                    op: op.core(),
                    lhs: args[0],
                    rhs: args[1],
                },
                P::Comparison { kind, .. } => c::Operation::Compare {
                    op: match kind {
                        crate::primitives::ComparisonKind::Eq => c::Comparison::Eq,
                        crate::primitives::ComparisonKind::Lt => c::Comparison::Lt,
                        crate::primitives::ComparisonKind::Lte => c::Comparison::Le,
                        crate::primitives::ComparisonKind::Gt => c::Comparison::Gt,
                        crate::primitives::ComparisonKind::Gte => c::Comparison::Ge,
                    },
                    lhs: args[0],
                    rhs: args[1],
                },
                P::Unary { .. } => c::Operation::Sqrt(args[0]),
                P::Conversion { .. }
                    if matches!(name, "f32_from_bits_i32" | "i32_bits_from_f32") =>
                {
                    c::Operation::Bitcast(args[0])
                }
                P::Conversion { .. } => c::Operation::Convert(args[0]),
            };
            return self.emit(ty, values, operation);
        }
        if matches!(
            name,
            "rc_new" | "rc_share" | "rc_read" | "rc_read_shared" | "rc_release"
        ) || name.starts_with("rc_read:")
        {
            let shape = if name == "rc_new" {
                if self.prepared.metadata_nodes.contains(&id)
                    && !self.safe_metadata_snapshot(values[0])
                {
                    return Err(error(
                        "metadata Rc ABI would force a deferred scalar; frontend phase graph required",
                    ));
                }
                let shape = self.source_shape(values[0])?;
                if self.prepared.metadata_nodes.contains(&id) && !shape.contains_metadata() {
                    return Err(error("metadata Rc payload requires a frontend value graph"));
                }
                shape.contains_metadata().then_some(shape)
            } else {
                match self
                    .runtime_shapes
                    .get(&values[0])
                    .map(SourceShape::unfolded)
                {
                    Some(SourceShape::Rc(_, payload)) => Some(*payload),
                    _ if self.prepared.metadata_nodes.contains(&id) && name != "rc_release" => {
                        return Err(error(
                            "metadata Rc read/share requires a frontend value graph",
                        ));
                    }
                    _ => None,
                }
            };
            let value = self.runtime_value(values[0])?;
            let actual = self.value(value).ty;
            let alternative = matches!(self.module.types[actual.0], c::Type::RcAlternative { .. });
            if name == "rc_release" && alternative {
                return self.emit(ty, &[value], |v| c::Operation::RcAlternativeRelease(v[0]));
            }
            let handle = if alternative {
                actual
            } else {
                self.module.process_payload(actual)
            };
            if name == "rc_share" {
                let result = self
                    .module
                    .intern_type(c::Type::Tuple(vec![handle, handle]));
                let result = self.emit(result, &[value], |v| c::Operation::RcShare(v[0]))?;
                if let Some(payload) = shape {
                    let fields = self.unpack(result)?;
                    for field in &fields {
                        self.runtime_shapes
                            .insert(*field, SourceShape::Rc(handle, Box::new(payload.clone())));
                    }
                    return self.source_aggregate(ty, fields);
                }
                return Ok(result);
            }
            let payload = if name == "rc_new" {
                actual
            } else {
                let payload_handle = if let c::Type::RcAlternative { handles, .. } =
                    &self.module.types[handle.0]
                {
                    let handles = handles.clone();
                    let payloads = handles
                        .iter()
                        .map(|h| match &self.module.types[h.0] {
                            c::Type::Resource { arguments, .. } => arguments[0],
                            _ => unreachable!(),
                        })
                        .collect::<Vec<_>>();
                    let outputs = payloads
                        .iter()
                        .map(|p| self.module.cloned_payload_type(*p))
                        .collect::<BTreeSet<_>>();
                    if outputs.len() != 1 {
                        return Err(error("Rc alternative read needs a common exact clone ABI"));
                    }
                    handles[0]
                } else {
                    handle
                };
                let c::Type::Resource {
                    kind: c::ResourceKind::Rc { .. },
                    arguments,
                } = &self.module.types[payload_handle.0]
                else {
                    return Err(error("Rc graph receiver"));
                };
                arguments[0]
            };
            let callbacks = if self.module.source_identity(payload) == payload {
                self.prepared
                    .callbacks
                    .get(&id)
                    .copied()
                    .ok_or_else(|| error("prepared Rc callback missing"))?
            } else if let Some(functions) = self.process_functions.callbacks.get(&payload) {
                *functions
            } else {
                let functions = self
                    .module
                    .owned_payload_functions(payload)
                    .map_err(|e| error(e.to_string()))?;
                self.process_functions.callbacks.insert(payload, functions);
                functions
            };
            let result = match name {
                "rc_new" => self
                    .module
                    .rc_payload_graph(ty, payload)
                    .ok_or_else(|| error("Rc payload source identity"))?,
                "rc_share" => self
                    .module
                    .intern_type(c::Type::Tuple(vec![handle, handle])),
                "rc_release" => ty,
                _ => {
                    let cloned = self.module.functions[callbacks.clone.0].signature.result;
                    self.module
                        .intern_type(c::Type::Tuple(vec![handle, cloned]))
                }
            };
            let result = self.emit(result, &[value], |v| match name {
                "rc_new" => c::Operation::RcNew {
                    payload: v[0],
                    clone: callbacks.clone,
                    drop: callbacks.drop,
                },
                "rc_share" => c::Operation::RcShare(v[0]),
                "rc_release" => c::Operation::RcRelease {
                    value: v[0],
                    drop: callbacks.drop,
                },
                _ => c::Operation::RcRead {
                    value: v[0],
                    clone: callbacks.clone,
                },
            })?;
            if let Some(shape) = shape {
                if name == "rc_new" {
                    let handle = self.module.source_identity(self.value(result).ty);
                    self.runtime_shapes
                        .insert(result, SourceShape::Rc(handle, Box::new(shape)));
                } else if name != "rc_release" {
                    let fields = self.unpack(result)?;
                    self.runtime_shapes
                        .insert(fields[0], SourceShape::Rc(handle, Box::new(shape.clone())));
                    let payload = self.restore_source_value(fields[1], &shape)?;
                    return self.source_aggregate(ty, vec![fields[0], payload]);
                }
            }
            return Ok(result);
        }
        if name == "static_bytes_len" {
            return self.emit(ty, values, |v| c::Operation::StaticBytesLen(v[0]));
        }
        if name == "static_bytes_get" {
            return self.emit(ty, values, |v| c::Operation::StaticBytesGet {
                bytes: v[0],
                index: v[1],
            });
        }
        let sequence = c::CudaIntrinsic::from_loaded_sequence(name);
        let sequence_len = sequence.and_then(c::CudaIntrinsic::sequence_len);
        if matches!(name, "IO::cu_launch_loaded" | "IO::cu_launch_typed") || sequence.is_some() {
            let targets = self.prepared.checked.kernels(id).to_vec();
            if targets.len() != sequence_len.unwrap_or(1) {
                return Err(error("typed launch kernel identities missing"));
            }
            let first_block = if name == "IO::cu_launch_typed" {
                4
            } else {
                sequence_len.map_or(5, |count| 2 * count + 1)
            };
            for target in targets {
                let (_, _, mma_block_x) = self
                    .kernel_data
                    .get(&target)
                    .copied()
                    .ok_or_else(|| error("typed launch artifact missing"))?;
                if let Some(block_x) = mma_block_x {
                    for (dimension, expected) in values[first_block..].iter().zip([block_x, 1, 1]) {
                        let expected = self.constant(c::Constant::I32(expected))?;
                        let int = self.source_value_type(expected);
                        let difference =
                            self.emit(int, &[*dimension, expected], |v| c::Operation::Binary {
                                op: c::BinaryOp::Sub,
                                lhs: v[0],
                                rhs: v[1],
                            })?;
                        self.cuda_call(c::CudaIntrinsic::Require, &[difference], None)?;
                    }
                }
            }
        }
        if name == "IO::cu_launch_loaded" || sequence.is_some() {
            let result = self.cuda_call(
                sequence.unwrap_or(c::CudaIntrinsic::LaunchPack),
                values,
                Some(self.source_value_type(values[sequence_len.unwrap_or(1)])),
            )?;
            if self.value(result).ty != ty {
                return Err(error("loaded typed launch result disagrees with checker"));
            }
            return Ok(result);
        }
        if name == "IO::cu_launch_typed" {
            let identity = self
                .prepared
                .checked
                .kernels(id)
                .first()
                .ok_or_else(|| error("typed launch kernel identity missing"))?;
            let (ptx, name, _) = self
                .kernel_data
                .get(identity)
                .copied()
                .ok_or_else(|| error("typed launch artifact missing"))?;
            let bytes = self.module.intern_type(c::Type::StaticBytes);
            let ptx = self.append_raw(bytes, c::Operation::StaticData(ptx))?;
            let module = self.cuda_call(c::CudaIntrinsic::ModuleLoad, &[ptx], None)?;
            let module = self.unpack(module)?;
            self.cuda_call(c::CudaIntrinsic::Require, &[module[0]], None)?;
            let name = self.append_raw(bytes, c::Operation::StaticData(name))?;
            let function =
                self.cuda_call(c::CudaIntrinsic::FunctionGet, &[module[1], name], None)?;
            let function = self.unpack(function)?;
            self.cuda_call(c::CudaIntrinsic::Require, &[function[0]], None)?;
            let mut args = vec![function[1]];
            args.extend_from_slice(values);
            let result = self.cuda_call(
                c::CudaIntrinsic::LaunchPack,
                &args,
                Some(self.source_value_type(values[0])),
            )?;
            let status = self.cuda_call(c::CudaIntrinsic::ModuleUnload, &[module[1]], None)?;
            self.cuda_call(c::CudaIntrinsic::Require, &[status], None)?;
            if self.value(result).ty != ty {
                return Err(error("typed launch result disagrees with checker"));
            }
            return Ok(result);
        }
        if let Some(op) = match name {
            "IO::cu_init" => Some(c::CudaIntrinsic::Init),
            "IO::cu_device_get" => Some(c::CudaIntrinsic::DeviceGet),
            "IO::cu_device_get_attribute" => Some(c::CudaIntrinsic::DeviceGetAttribute),
            "IO::cu_ctx_get_device" => Some(c::CudaIntrinsic::ContextGetDevice),
            "IO::cu_ctx_create_v2" => Some(c::CudaIntrinsic::ContextCreate),
            "IO::cu_module_load_data" => Some(c::CudaIntrinsic::ModuleLoad),
            "IO::cu_module_get_function" => Some(c::CudaIntrinsic::FunctionGet),
            "IO::cu_ctx_synchronize" => Some(c::CudaIntrinsic::Synchronize),
            "IO::cu_ctx_destroy_v2" => Some(c::CudaIntrinsic::ContextDestroy),
            "IO::cu_module_unload" => Some(c::CudaIntrinsic::ModuleUnload),
            "IO::arrayvlptx_new" => Some(c::CudaIntrinsic::Allocate),
            "IO::arrayvl_to_ptx" => Some(c::CudaIntrinsic::ToDevice),
            "IO::arrayvl_from_ptx" => Some(c::CudaIntrinsic::FromDevice),
            "IO::device_free" => Some(c::CudaIntrinsic::Free),
            "IO::cu_launch_kernel" => Some(c::CudaIntrinsic::Launch),
            _ => None,
        } {
            let (concrete, host) = match op {
                c::CudaIntrinsic::Allocate => {
                    let c::Type::Tuple(fields) = &self.module.types[ty.0] else {
                        return Err(error("device allocation result"));
                    };
                    (Some(fields[1]), None)
                }
                c::CudaIntrinsic::ToDevice => (
                    Some(self.source_value_type(values[1])),
                    Some(
                        self.module
                            .source_identity(self.source_value_type(values[0])),
                    ),
                ),
                c::CudaIntrinsic::FromDevice => (
                    Some(self.source_value_type(values[0])),
                    Some(
                        self.module
                            .source_identity(self.source_value_type(values[1])),
                    ),
                ),
                c::CudaIntrinsic::Free => (Some(self.source_value_type(values[0])), None),
                c::CudaIntrinsic::Launch => (Some(self.source_value_type(values[1])), None),
                _ => (None, None),
            };
            let intrinsic = self
                .module
                .owned_cuda_intrinsic(op, concrete, host)
                .ok_or_else(|| error("invalid concrete CUDA signature"))?;
            if self.module.intrinsics[intrinsic.0].signature.result != ty {
                return Err(error("CUDA concrete result disagrees with checker"));
            }
            return self.emit(ty, values, |arguments| c::Operation::Intrinsic {
                intrinsic,
                arguments,
            });
        }
        if name == "IO::arg" {
            let c::Type::Adt {
                variants: string_variants,
                ..
            } = &self.module.types[ty.0]
            else {
                return Err(error("argv requires nominal String"));
            };
            let [string_variant] = string_variants.as_slice() else {
                return Err(error("argv String variants"));
            };
            let [vec_ty] = string_variant.fields.as_slice() else {
                return Err(error("argv String fields"));
            };
            let vec_ty = *vec_ty;
            let c::Type::Adt {
                variants: vec_variants,
                ..
            } = &self.module.types[vec_ty.0]
            else {
                return Err(error("argv requires nominal Vec"));
            };
            let [vec_variant] = vec_variants.as_slice() else {
                return Err(error("argv Vec variants"));
            };
            let [array, int] = vec_variant.fields.as_slice() else {
                return Err(error("argv Vec fields"));
            };
            let (array, int) = (*array, *int);
            let intrinsic = self
                .module
                .owned_io_intrinsic(c::IoIntrinsic::ArgCopy, Some(array))
                .ok_or_else(|| error("argv owned byte array contract"))?;
            let pair = self.module.intern_type(c::Type::Tuple(vec![array, int]));
            let copied = self.emit(pair, values, |arguments| c::Operation::Intrinsic {
                intrinsic,
                arguments,
            })?;
            let fields = self.unpack(copied)?;
            let vector = self.emit(vec_ty, &fields, |fields| c::Operation::Variant {
                variant: 0,
                fields,
            })?;
            return self.emit(ty, &[vector], |fields| c::Operation::Variant {
                variant: 0,
                fields,
            });
        }
        if let Some(op) = match name {
            "IO::sys_read" => Some(c::IoIntrinsic::Read),
            "IO::sys_write" => Some(c::IoIntrinsic::Write),
            "IO::sys_send" => Some(c::IoIntrinsic::Send),
            "IO::sys_open" => Some(c::IoIntrinsic::Open),
            "IO::sys_close" => Some(c::IoIntrinsic::Close),
            "IO::socket_tcp4" => Some(c::IoIntrinsic::SocketTcp4),
            "IO::bind_tcp4" => Some(c::IoIntrinsic::BindTcp4),
            "IO::connect_tcp4" => Some(c::IoIntrinsic::ConnectTcp4),
            "IO::listen" => Some(c::IoIntrinsic::Listen),
            "IO::accept" => Some(c::IoIntrinsic::Accept),
            "file_descriptor_code" => Some(c::IoIntrinsic::DescriptorCode),
            "IO::argc" => Some(c::IoIntrinsic::ArgCount),
            _ => None,
        } {
            let op = match (op, values.first().map(|v| self.source_value_type(*v))) {
                (c::IoIntrinsic::Read, Some(t))
                    if self.module.types[t.0] == c::Type::StandardDescriptor =>
                {
                    c::IoIntrinsic::StandardRead
                }
                (c::IoIntrinsic::Write, Some(t))
                    if self.module.types[t.0] == c::Type::StandardDescriptor =>
                {
                    c::IoIntrinsic::StandardWrite
                }
                (c::IoIntrinsic::DescriptorCode, Some(t))
                    if self.module.types[t.0] == c::Type::StandardDescriptor =>
                {
                    c::IoIntrinsic::StandardCode
                }
                (op, _) => op,
            };
            let buffer = match op {
                c::IoIntrinsic::StandardRead
                | c::IoIntrinsic::StandardWrite
                | c::IoIntrinsic::Read
                | c::IoIntrinsic::Write
                | c::IoIntrinsic::Send => Some(self.source_value_type(values[1])),
                c::IoIntrinsic::Open => Some(
                    self.module
                        .source_identity(self.source_value_type(values[0])),
                ),
                _ => None,
            };
            let outcome = match op {
                c::IoIntrinsic::Open | c::IoIntrinsic::Accept => match &self.module.types[ty.0] {
                    c::Type::Tuple(fields) => Some(fields[1]),
                    _ => return Err(error("descriptor owner-return shape")),
                },
                c::IoIntrinsic::SocketTcp4 | c::IoIntrinsic::Close => Some(ty),
                _ => None,
            };
            let intrinsic = self
                .module
                .owned_io_intrinsic_with_outcome(op, buffer, outcome)
                .ok_or_else(|| error("invalid owned IO signature"))?;
            if self.module.intrinsics[intrinsic.0].signature.result != ty {
                return Err(error("IO concrete result disagrees with checker"));
            }
            return self.emit(ty, values, |arguments| c::Operation::Intrinsic {
                intrinsic,
                arguments,
            });
        }
        if name == "arena_fresh_identity" {
            let intrinsic = self.module.arena_identity_intrinsic();
            return self.emit(ty, values, |arguments| c::Operation::Intrinsic {
                intrinsic,
                arguments,
            });
        }
        if matches!(
            name,
            "owned_slots_new"
                | "owned_slots_len"
                | "owned_slots_occupied"
                | "owned_slots_take_full"
                | "owned_slots_put_empty"
                | "owned_slots_free_empty"
        ) {
            let op = match name {
                "owned_slots_new" => c::SlotsIntrinsic::New,
                "owned_slots_len" => c::SlotsIntrinsic::Len,
                "owned_slots_occupied" => c::SlotsIntrinsic::Occupied,
                "owned_slots_take_full" => c::SlotsIntrinsic::TakeFull,
                "owned_slots_put_empty" => c::SlotsIntrinsic::PutEmpty,
                "owned_slots_free_empty" => c::SlotsIntrinsic::FreeEmpty,
                _ => return Err(error("unknown OwnedSlots operation")),
            };
            let owner = if op == c::SlotsIntrinsic::New {
                ty
            } else {
                self.source_value_type(values[0])
            };
            let intrinsic = self.module.slots_intrinsic(op, owner).ok_or_else(|| {
                error("OwnedSlots element has unsupported layout or owner evidence")
            })?;
            if self.module.intrinsics[intrinsic.0].signature.result != ty {
                return Err(error("OwnedSlots result evidence mismatch"));
            }
            return self.emit(ty, values, |arguments| c::Operation::Intrinsic {
                intrinsic,
                arguments,
            });
        }
        let intrinsic = if matches!(name, "leak_box_new" | "leak_box_read") {
            let handle = if name == "leak_box_new" {
                ty
            } else {
                self.source_value_type(values[0])
            };
            self.module.leak_box_intrinsic(
                if name == "leak_box_new" {
                    c::LeakBoxIntrinsic::New
                } else {
                    c::LeakBoxIntrinsic::Read
                },
                handle,
            )
        } else {
            let op = match name {
                "array_new" | "arrayvl_new" => c::ArrayIntrinsic::New,
                "array_get" => c::ArrayIntrinsic::Get,
                "array_share_get" => c::ArrayIntrinsic::ShareGet,
                "array_share_clone" => c::ArrayIntrinsic::ShareClone,
                "array_set" => c::ArrayIntrinsic::Set,
                "array_len" => c::ArrayIntrinsic::Len,
                "array_clone" | "$array_clone" => c::ArrayIntrinsic::Clone,
                "array_free" => c::ArrayIntrinsic::Free,
                "array_vec_free" => c::ArrayIntrinsic::VecFree,
                "arrayvl_resize" => c::ArrayIntrinsic::Resize,
                "array_validate_prefix" => c::ArrayIntrinsic::PrefixCheck,
                _ => return Err(error(format!("builtin/artifact `{name}` is unconnected"))),
            };
            let array = if op == c::ArrayIntrinsic::New {
                ty
            } else {
                self.source_value_type(values[0])
            };
            let index = if matches!(
                op,
                c::ArrayIntrinsic::Get | c::ArrayIntrinsic::ShareGet | c::ArrayIntrinsic::Set
            ) {
                self.source_value_type(values[1])
            } else {
                self.module.intern_type(c::Type::I32)
            };
            self.module.owned_array_intrinsic(op, array, index)
        }
        .ok_or_else(|| error(format!("invalid concrete builtin `{name}`")))?;
        if self.module.intrinsics[intrinsic.0].signature.result != ty {
            return Err(error("builtin concrete result disagrees with checker"));
        }
        if name == "array_set"
            && self.has_shared_storage(values[0])
            && !self.storage_aliases.contains_key(&values[0])
        {
            self.storage_evidence.fill(StorageEvidence::Unknown);
        }
        let array_proof = if matches!(name, "array_new" | "arrayvl_new") {
            let substitutions = self
                .prepared
                .type_parameter_names
                .iter()
                .cloned()
                .zip(self.prepared.key.arguments.iter().cloned())
                .collect();
            let metadata = self
                .prepared
                .checked
                .type_arguments(id)
                .first()
                .map(|ty| {
                    self.declarations
                        .concretize_checked(ty, &substitutions)
                        .and_then(|ty| self.declarations.contains_metadata(&ty))
                })
                .transpose()?
                .unwrap_or(false);
            metadata.then_some(StorageEvidence::Empty)
        } else if let Some(cell) = values.first().and_then(|v| self.storage_aliases.get(v)) {
            Some(self.storage_evidence[*cell].clone())
        } else if values.first().is_some_and(|v| {
            matches!(v, V::Runtime(_))
                && self.module.ownership(self.value(*v).ty) == c::Ownership::Linear
        }) {
            match self.runtime_shapes.get(&values[0]) {
                Some(SourceShape::Array(_, proof)) => Some(proof.clone()),
                _ => None,
            }
        } else {
            None
        };
        let array_proof = if name == "array_set" {
            if let Some(proof) = array_proof {
                let shape = self.source_shape(values[2])?;
                let value = if shape.contains_metadata() {
                    StorageEvidence::Known(Box::new(shape))
                } else {
                    StorageEvidence::Unknown
                };
                Some(proof.merge(&value, |l, r| join_metadata_shapes(l, r).map(Box::new)))
            } else {
                None
            }
        } else {
            array_proof
        };
        let storage_cell = values
            .first()
            .and_then(|v| self.storage_aliases.get(v))
            .copied();
        if name == "array_set" && self.has_shared_storage(values[0]) {
            let roots = self.storage_root_set(values[0]);
            self.poison_storage_roots(roots.as_ref(), storage_cell);
        }
        if name == "array_set"
            && let (Some(cell), Some(proof)) = (storage_cell, &array_proof)
        {
            self.storage_evidence[cell] = proof.clone();
        }
        let result = self.emit(ty, values, |arguments| c::Operation::Intrinsic {
            intrinsic,
            arguments,
        })?;
        if let Some(proof) = array_proof {
            if matches!(
                name,
                "array_new"
                    | "arrayvl_new"
                    | "array_set"
                    | "arrayvl_resize"
                    | "array_validate_prefix"
            ) {
                self.runtime_shapes.insert(
                    result,
                    SourceShape::Array(self.module.source_identity(ty), proof),
                );
                if let Some(cell) = storage_cell {
                    self.storage_aliases.insert(result, cell);
                }
            } else if matches!(
                name,
                "array_get" | "array_share_get" | "array_len" | "array_clone" | "array_share_clone"
            ) {
                let fields = self.unpack(result)?;
                let array = SourceShape::Array(
                    self.module.source_identity(self.value(fields[0]).ty),
                    proof.clone(),
                );
                self.runtime_shapes.insert(fields[0], array.clone());
                if let Some(cell) = storage_cell {
                    self.storage_aliases.insert(fields[0], cell);
                }
                if matches!(name, "array_clone" | "array_share_clone") {
                    self.runtime_shapes.insert(fields[1], array);
                } else if matches!(name, "array_get" | "array_share_get")
                    && let StorageEvidence::Known(shape) = proof
                {
                    self.runtime_shapes.insert(fields[1], *shape);
                }
                return self.source_aggregate(ty, fields);
            }
        }
        Ok(result)
    }
}
