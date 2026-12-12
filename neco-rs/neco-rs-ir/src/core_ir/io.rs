//! Concrete Linux IO contracts preserve byte-buffer ownership on every return.
use super::*;
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum IoIntrinsic {
    Read,
    StandardRead,
    StandardWrite,
    StandardCode,
    Write,
    Send,
    Close,
    SocketTcp4,
    BindTcp4,
    ConnectTcp4,
    Listen,
    Accept,
    DescriptorCode,
    Open,
    Exit,
    ArgCount,
    ArgCopy,
    Panic,
}
impl IoIntrinsic {
    fn name(self) -> &'static str {
        match self {
            Self::Read => "read",
            Self::StandardRead => "standard_read",
            Self::StandardWrite => "standard_write",
            Self::StandardCode => "standard_code",
            Self::Write => "write",
            Self::Send => "send",
            Self::Close => "close",
            Self::SocketTcp4 => "socket_tcp4",
            Self::BindTcp4 => "bind_tcp4",
            Self::ConnectTcp4 => "connect_tcp4",
            Self::Listen => "listen",
            Self::Accept => "accept",
            Self::DescriptorCode => "descriptor_code",
            Self::Open => "open",
            Self::Exit => "exit",
            Self::ArgCount => "argc",
            Self::ArgCopy => "arg_copy",
            Self::Panic => "panic",
        }
    }
    pub fn effects(self) -> Effects {
        Effects {
            reads_memory: matches!(
                self,
                Self::Write
                    | Self::StandardWrite
                    | Self::Send
                    | Self::Open
                    | Self::ArgCount
                    | Self::ArgCopy
                    | Self::Panic
            ),
            writes_memory: matches!(
                self,
                Self::Read | Self::StandardRead | Self::Open | Self::ArgCopy
            ),
            may_trap: matches!(
                self,
                Self::BindTcp4
                    | Self::ConnectTcp4
                    | Self::Listen
                    | Self::Read
                    | Self::StandardRead
                    | Self::Write
                    | Self::StandardWrite
                    | Self::Send
                    | Self::Open
                    | Self::ArgCount
                    | Self::ArgCopy
                    | Self::Panic
            ),
            external: !matches!(self, Self::DescriptorCode | Self::StandardCode),
            non_returning: matches!(self, Self::Exit | Self::Panic),
            allocates: self == Self::ArgCopy,
            ..Effects::default()
        }
    }
}
impl Module {
    /// `buffer` is the concrete byte array/StaticBytes or nominal PathBuf type.
    /// Operations without a buffer use None; no arbitrary integer pointer ABI.
    pub fn owned_io_intrinsic(
        &mut self,
        op: IoIntrinsic,
        buffer: Option<TypeId>,
    ) -> Option<IntrinsicId> {
        self.owned_io_intrinsic_with_outcome(op, buffer, None)
    }
    pub fn owned_io_intrinsic_with_outcome(
        &mut self,
        op: IoIntrinsic,
        buffer: Option<TypeId>,
        outcome: Option<TypeId>,
    ) -> Option<IntrinsicId> {
        match op {
            IoIntrinsic::Read
            | IoIntrinsic::Write
            | IoIntrinsic::Send
            | IoIntrinsic::StandardRead
            | IoIntrinsic::StandardWrite => match self.types.get(buffer?.0)? {
                Type::StaticBytes
                    if matches!(
                        op,
                        IoIntrinsic::Write | IoIntrinsic::Send | IoIntrinsic::StandardWrite
                    ) => {}
                Type::Resource {
                    kind: ResourceKind::Array { .. } | ResourceKind::ArrayVl,
                    arguments,
                } if arguments.len() == 1 && self.types.get(arguments[0].0) == Some(&Type::U8) => {}
                _ => return None,
            },
            IoIntrinsic::Panic => {
                if self.types.get(buffer?.0)? != &Type::StaticBytes {
                    let Type::Adt { variants, .. } = self.types.get(buffer?.0)? else {
                        return None;
                    };
                    let [variant] = variants.as_slice() else {
                        return None;
                    };
                    let [vector] = variant.fields.as_slice() else {
                        return None;
                    };
                    let Type::Adt { variants, .. } = self.types.get(vector.0)? else {
                        return None;
                    };
                    let [variant] = variants.as_slice() else {
                        return None;
                    };
                    let [array, length] = variant.fields.as_slice() else {
                        return None;
                    };
                    if self.types.get(length.0) != Some(&Type::I32) {
                        return None;
                    }
                    let Type::Resource {
                        kind: ResourceKind::ArrayVl,
                        arguments,
                    } = self.types.get(array.0)?
                    else {
                        return None;
                    };
                    if arguments.len() != 1 || self.types.get(arguments[0].0) != Some(&Type::U8) {
                        return None;
                    }
                }
            }
            IoIntrinsic::ArgCopy => {
                let Type::Resource {
                    kind: ResourceKind::ArrayVl,
                    arguments,
                } = self.types.get(buffer?.0)?
                else {
                    return None;
                };
                if arguments.len() != 1 || self.types.get(arguments[0].0) != Some(&Type::U8) {
                    return None;
                }
            }
            IoIntrinsic::Open => {
                let Type::Adt { variants, .. } = self.types.get(buffer?.0)? else {
                    return None;
                };
                let [variant] = variants.as_slice() else {
                    return None;
                };
                let [array, length] = variant.fields.as_slice() else {
                    return None;
                };
                if self.types.get(length.0) != Some(&Type::I32) {
                    return None;
                }
                let Type::Resource {
                    kind: ResourceKind::ArrayVl,
                    arguments,
                } = self.types.get(array.0)?
                else {
                    return None;
                };
                if arguments.len() != 1 || self.types.get(arguments[0].0) != Some(&Type::U8) {
                    return None;
                }
            }
            _ if buffer.is_some() => return None,
            _ => {}
        }
        let fd = self.intern_type(
            if matches!(
                op,
                IoIntrinsic::StandardRead | IoIntrinsic::StandardWrite | IoIntrinsic::StandardCode
            ) {
                Type::StandardDescriptor
            } else {
                Type::FileDescriptor
            },
        );
        let int = self.intern_type(Type::I32);
        let unit = self.intern_type(Type::Unit);
        let needs_outcome = matches!(
            op,
            IoIntrinsic::Open | IoIntrinsic::SocketTcp4 | IoIntrinsic::Accept | IoIntrinsic::Close
        );
        let outcome = if needs_outcome {
            let success = if op == IoIntrinsic::Close { unit } else { fd };
            let outcome = outcome.unwrap_or_else(|| {
                self.intern_type(Type::Adt {
                    name: "Result".into(),
                    arguments: vec![success, int],
                    variants: vec![
                        Variant {
                            name: "ok".into(),
                            fields: vec![success],
                        },
                        Variant {
                            name: "err".into(),
                            fields: vec![int],
                        },
                    ],
                })
            });
            let Type::Adt {
                arguments,
                variants,
                ..
            } = self.types.get(outcome.0)?
            else {
                return None;
            };
            if arguments != &[success, int]
                || variants.len() != 2
                || variants[0].name != "ok"
                || variants[0].fields != [success]
                || variants[1].name != "err"
                || variants[1].fields != [int]
            {
                return None;
            }
            Some(outcome)
        } else {
            if outcome.is_some() {
                return None;
            }
            None
        };
        let (parameters, result) = match op {
            IoIntrinsic::Read
            | IoIntrinsic::Write
            | IoIntrinsic::Send
            | IoIntrinsic::StandardRead
            | IoIntrinsic::StandardWrite => {
                let buffer = buffer?;
                let result = if self.types[buffer.0] == Type::StaticBytes {
                    int
                } else {
                    self.intern_type(Type::Tuple(vec![buffer, int]))
                };
                let result = if matches!(op, IoIntrinsic::StandardRead | IoIntrinsic::StandardWrite)
                {
                    result
                } else {
                    let mut fields = vec![fd];
                    if self.types[buffer.0] != Type::StaticBytes {
                        fields.push(buffer);
                    }
                    fields.push(int);
                    self.intern_type(Type::Tuple(fields))
                };
                (vec![fd, buffer, int], result)
            }
            IoIntrinsic::Panic => (vec![buffer?], unit),
            IoIntrinsic::ArgCount => (vec![unit], int),
            IoIntrinsic::ArgCopy => {
                let array = buffer?;
                (vec![int], self.intern_type(Type::Tuple(vec![array, int])))
            }
            IoIntrinsic::Open => {
                let path = buffer?;
                (
                    vec![path, int, int],
                    self.intern_type(Type::Tuple(vec![path, outcome?])),
                )
            }
            IoIntrinsic::SocketTcp4 => (vec![unit], outcome?),
            IoIntrinsic::BindTcp4 | IoIntrinsic::ConnectTcp4 => (
                vec![fd, int, int, int, int, int],
                self.intern_type(Type::Tuple(vec![fd, int])),
            ),
            IoIntrinsic::Listen => (vec![fd, int], self.intern_type(Type::Tuple(vec![fd, int]))),
            IoIntrinsic::Accept => (vec![fd], self.intern_type(Type::Tuple(vec![fd, outcome?]))),
            IoIntrinsic::Close => (vec![fd], outcome?),
            IoIntrinsic::DescriptorCode => (vec![fd], self.intern_type(Type::Tuple(vec![fd, int]))),
            IoIntrinsic::StandardCode => (vec![fd], int),
            IoIntrinsic::Exit => (vec![int], unit),
        };
        let name = format!(
            "owned.io.{}.{}",
            op.name(),
            buffer.map_or("none".into(), |t| format!("t{}", t.0))
        );
        let name = if let Some(outcome) = outcome {
            format!("{name}.r{}", outcome.0)
        } else {
            name
        };
        if let Some(i) = self
            .intrinsics
            .iter()
            .position(|i| i.namespace == Namespace::LinuxIo && i.name == name)
        {
            return Some(IntrinsicId(i));
        }
        Some(self.intrinsic(Intrinsic {
            namespace: Namespace::LinuxIo,
            name,
            signature: Signature { parameters, result },
            targets: vec![Target::Cpu],
            effects: {
                let mut effects = op.effects();
                if outcome.is_some() && op != IoIntrinsic::Close {
                    effects.allocates = true;
                    effects.writes_memory = true;
                    effects.may_trap = true;
                }
                effects
            },
            constraints: vec![],
        }))
    }
}
pub fn decode(i: &Intrinsic) -> Option<(IoIntrinsic, Option<TypeId>)> {
    if i.namespace != Namespace::LinuxIo {
        return None;
    }
    let (name, buffer) = i.name.strip_prefix("owned.io.")?.split_once('.')?;
    let buffer = buffer.split('.').next()?;
    let op = match name {
        "read" => IoIntrinsic::Read,
        "standard_read" => IoIntrinsic::StandardRead,
        "standard_write" => IoIntrinsic::StandardWrite,
        "standard_code" => IoIntrinsic::StandardCode,
        "write" => IoIntrinsic::Write,
        "send" => IoIntrinsic::Send,
        "open" => IoIntrinsic::Open,
        "close" => IoIntrinsic::Close,
        "socket_tcp4" => IoIntrinsic::SocketTcp4,
        "bind_tcp4" => IoIntrinsic::BindTcp4,
        "connect_tcp4" => IoIntrinsic::ConnectTcp4,
        "listen" => IoIntrinsic::Listen,
        "accept" => IoIntrinsic::Accept,
        "descriptor_code" => IoIntrinsic::DescriptorCode,
        "exit" => IoIntrinsic::Exit,
        "argc" => IoIntrinsic::ArgCount,
        "arg_copy" => IoIntrinsic::ArgCopy,
        "panic" => IoIntrinsic::Panic,
        _ => return None,
    };
    let buffer = if buffer == "none" {
        None
    } else {
        Some(TypeId(buffer.strip_prefix('t')?.parse().ok()?))
    };
    Some((op, buffer))
}
#[allow(
    clippy::result_large_err,
    reason = "Keep structured public Diagnostic errors consistent with the verifier API."
)]
pub(crate) fn verify_contract(m: &Module, i: &Intrinsic) -> std::result::Result<(), Diagnostic> {
    if i.namespace != Namespace::LinuxIo || !i.name.starts_with("owned.") {
        return Ok(());
    }
    let invalid = || Diagnostic {
        kind: ErrorKind::Intrinsic,
        function: None,
        block: None,
        instruction: None,
        origin: None,
        message: "invalid owned IO intrinsic contract".into(),
    };
    let (op, buffer) = decode(i).ok_or_else(invalid)?;
    let mut expected = Module {
        types: m.types.clone(),
        ..Module::default()
    };
    let outcome = if matches!(
        op,
        IoIntrinsic::Open | IoIntrinsic::SocketTcp4 | IoIntrinsic::Accept | IoIntrinsic::Close
    ) {
        Some(TypeId(
            i.name
                .rsplit_once(".r")
                .ok_or_else(invalid)?
                .1
                .parse()
                .map_err(|_| invalid())?,
        ))
    } else {
        None
    };
    let id = expected
        .owned_io_intrinsic_with_outcome(op, buffer, outcome)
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn connect_contract_rejects_wrong_types_effects_and_targets() {
        let mut m = Module::default();
        let id = m
            .owned_io_intrinsic(IoIntrinsic::ConnectTcp4, None)
            .unwrap();
        let original = m.intrinsics[id.0].clone();
        verify_contract(&m, &original).unwrap();
        let mut bad = original.clone();
        bad.signature.parameters.swap(0, 1);
        assert!(verify_contract(&m, &bad).is_err());
        let mut bad = original.clone();
        bad.effects.may_trap = false;
        assert!(verify_contract(&m, &bad).is_err());
        let mut bad = original;
        bad.targets = vec![Target::Ptx];
        assert!(verify_contract(&m, &bad).is_err());
    }
    #[test]
    fn descriptor_contracts_preserve_rights_and_never_close_standard_streams() {
        let mut m = Module::default();
        let fd = m.intern_type(Type::FileDescriptor);
        let standard = m.intern_type(Type::StandardDescriptor);
        let byte = m.intern_type(Type::U8);
        let int = m.intern_type(Type::I32);
        let array = m.intern_type(Type::Resource {
            kind: ResourceKind::ArrayVl,
            arguments: vec![byte],
        });
        assert_eq!(m.ownership(fd), Ownership::Linear);
        assert_eq!(m.ownership(standard), Ownership::Copy);
        assert!(!m.process_alias_supported(fd));
        let read = m
            .owned_io_intrinsic(IoIntrinsic::Read, Some(array))
            .unwrap();
        assert_eq!(
            m.types[m.intrinsics[read.0].signature.result.0],
            Type::Tuple(vec![fd, array, int])
        );
        let read = m
            .owned_io_intrinsic(IoIntrinsic::StandardRead, Some(array))
            .unwrap();
        assert_eq!(m.intrinsics[read.0].signature.parameters[0], standard);
        assert_eq!(
            m.types[m.intrinsics[read.0].signature.result.0],
            Type::Tuple(vec![array, int])
        );
        let close = m.owned_io_intrinsic(IoIntrinsic::Close, None).unwrap();
        assert_eq!(m.intrinsics[close.0].signature.parameters, vec![fd]);
        let Type::Adt {
            arguments,
            variants,
            ..
        } = &m.types[m.intrinsics[close.0].signature.result.0]
        else {
            panic!()
        };
        assert_eq!(m.types[arguments[0].0], Type::Unit);
        assert_eq!(variants[1].fields, vec![int]);
        let socket = m.owned_io_intrinsic(IoIntrinsic::SocketTcp4, None).unwrap();
        let outcome = m.intrinsics[socket.0].signature.result;
        assert!(
            m.owned_io_intrinsic_with_outcome(IoIntrinsic::Close, None, Some(outcome))
                .is_none()
        );
        let mut forged = m.intrinsics[close.0].clone();
        forged.signature.parameters[0] = standard;
        assert!(verify_contract(&m, &forged).is_err());
    }
    #[test]
    fn standard_descriptor_constants_cannot_forge_other_numbers() {
        let mut m = Module::default();
        let standard = m.intern_type(Type::StandardDescriptor);
        let constant = m.constant(Constant::StandardDescriptor(2));
        let f = m.function(
            "forged-standard",
            Signature {
                parameters: vec![],
                result: standard,
            },
            Target::Cpu,
        );
        let mut b = FunctionBuilder::new(&mut m, f).unwrap();
        let block = b.block(&[], Origin::generated("entry")).unwrap();
        let value = b
            .append(
                block,
                standard,
                Operation::Constant(constant),
                Origin::generated("forged constant"),
            )
            .unwrap();
        b.terminate(
            block,
            Terminator::Return {
                value,
                end_regions: vec![],
            },
        )
        .unwrap();
        assert!(verify(&m).is_ok());
        m.constants[constant.0] = Constant::StandardDescriptor(3);
        assert!(verify(&m).is_err());
    }
}
