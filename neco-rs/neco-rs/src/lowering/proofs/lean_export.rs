//! Streaming reader for lean4export NDJSON 3.1.0.
//!
//! Node references are kept as IDs. Name and level ID zero are implicit;
//! expression ID zero is an ordinary record. Declarations are returned as
//! JSON payloads. [check_export] adds binder, declaration and proof checking
//! for an axiom-free fragment. [check_export_with_axioms] can explicitly
//! admit supported Lean axioms.
//!
//! ```no_run
//! use neco_rs::proofs::lean_export::{Reader, Record};
//! use std::{fs::File, io::BufReader};
//!
//! # fn main() -> Result<(), Box<dyn std::error::Error>> {
//! let reader = Reader::new(BufReader::new(File::open("export.ndjson")?))?;
//! for record in reader {
//!     if let Record::Expression(id, expression) = record? {
//!         println!("{id}: {expression:?}");
//!     }
//! }
//! # Ok(())
//! # }
//! ```

use neco_rs_json::{JsonEntry, JsonValue};
use std::{fmt, io::BufRead};

mod replay;
pub use replay::{
    LeanCheckFailure, LeanGapOutcome, LeanGapProgress, LeanGapTypePreparation, LeanGapWorkerCheckCost, LeanTheoremCheckAttempt, LeanTheoremCheckMode,
    LeanParallelGapOptions, scan_export_gaps, scan_export_gaps_parallel,
    scan_export_gaps_parallel_with_diagnostics, scan_export_gaps_with_diagnostics,
    scan_export_gaps_with_pipelined_input,
    CheckedDeclaration, DeclarationKind, LeanAxiom, LeanCacheActivity, LeanCheckingAdmissionRepeat,
    LeanCheckingAdmissionSample, LeanCheckingFuelCall, LeanCheckingFuelFrame, LeanCheckingFuelTrace,
    LeanComposedKeyRejections, LeanConversionDepthSample,
    LeanConversionDepthStats, LeanConversionDepthTrace,
    LeanConversionHead,
    LeanConversionOperand, LeanConversionProbeStats, LeanConversionProbes, LeanDefinitionExpansionLimit,
    LeanDefinitionExpansionPart, LeanExactConversionStats,
    LeanHeadWorkSample, LeanHeadWorkStats, LeanHeadWorkSummary,
    LeanNormalizationCall, LeanNormalizationDepthCalls,
    LeanNormalizationDepthFrame, LeanNormalizationDepthTrace, LeanNormalizationStorage,
    LeanJudgmentKeyStats, LeanRawExpressionSize, LeanRepeatedConversion, LeanRepeatedConversionPattern,
    LeanRepeatedNormalization, LeanReplayCacheStats,
    LeanReplayDiagnostics, LeanReplayOptions, LeanReplayProgress, LeanSharedSyntaxStats, LeanSubstitutionAbsenceActivity, LeanTheoremBodyBeforeRetry, LeanTheoremTypeBeforeRetry,
    LeanNaturalComparisonStats, LeanTheoremReplayStats, LeanUniverseSpecializationStats, check_export,
    check_export_parallel, check_export_parallel_with_staged_theorem_types, check_export_with_axioms, check_export_with_diagnostics, check_export_with_options,
};

type ParseResult<T> = Result<T, String>;

#[derive(Debug, PartialEq, Eq)]
pub struct ReadError {
    pub line: usize,
    pub message: String,
}

impl fmt::Display for ReadError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "lean4export line {}: {}", self.line, self.message)
    }
}

impl std::error::Error for ReadError {}

#[derive(Debug, PartialEq, Eq)]
pub struct Metadata {
    pub exporter_version: String,
    pub lean_version: String,
    pub lean_githash: String,
}

#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum Name {
    String { prefix: u32, text: String },
    Number { prefix: u32, digits: String },
}

#[derive(Debug, PartialEq, Eq)]
pub enum Level {
    Succ(u32),
    Max(u32, u32),
    Imax(u32, u32),
    Param(u32),
}

#[derive(Debug, PartialEq, Eq)]
pub enum BinderInfo {
    Default,
    Implicit,
    StrictImplicit,
    InstanceImplicit,
}

#[derive(Debug, PartialEq, Eq)]
pub struct Binder {
    pub name: u32,
    pub ty: u32,
    pub body: u32,
    pub info: BinderInfo,
}

#[derive(Debug, PartialEq, Eq)]
pub enum Expression {
    Bound(u32),
    Sort(u32),
    Constant {
        name: u32,
        levels: Vec<u32>,
    },
    Apply {
        function: u32,
        argument: u32,
    },
    Lambda(Binder),
    Pi(Binder),
    Let {
        name: u32,
        ty: u32,
        value: u32,
        body: u32,
        nondependent: bool,
    },
    Project {
        type_name: u32,
        field: u32,
        structure: u32,
    },
    Natural(String),
    String(String),
    Metadata {
        expression: u32,
        data: JsonValue,
    },
}

#[derive(Debug, PartialEq, Eq)]
pub enum Record {
    Name(u32, Name),
    Level(u32, Level),
    Expression(u32, Expression),
    Declaration { kind: String, payload: JsonValue },
}

/// Reads one record at a time and validates backward references in primitive
/// nodes. The caller can store records by ID to retain the input's sharing.
pub struct Reader<R> {
    input: R,
    buffer: String,
    line: usize,
    metadata: Metadata,
    next_name: u64,
    next_level: u64,
    next_expression: u64,
    failed: bool,
}

impl<R: BufRead> Reader<R> {
    pub fn new(mut input: R) -> Result<Self, ReadError> {
        let mut buffer = String::new();
        let metadata = (|| {
            input
                .read_line(&mut buffer)
                .map_err(|error| error.to_string())?;
            let json = parse_line(&buffer)?;
            let entries = object(&json)?;
            if entries.len() != 1 {
                return Err("expected one metadata record".into());
            }
            let meta = object(field(entries, "meta")?)?;
            let format = object(field(meta, "format")?)?;
            let exporter = object(field(meta, "exporter")?)?;
            let lean = object(field(meta, "lean")?)?;
            if string(field(format, "version")?)? != "3.1.0" {
                return Err("unsupported export format version (expected 3.1.0)".into());
            }
            if string(field(exporter, "name")?)? != "lean4export" {
                return Err("expected lean4export metadata".into());
            }
            Ok(Metadata {
                exporter_version: string(field(exporter, "version")?)?.into(),
                lean_version: string(field(lean, "version")?)?.into(),
                lean_githash: string(field(lean, "githash")?)?.into(),
            })
        })()
        .map_err(|message| ReadError { line: 1, message })?;
        Ok(Self {
            input,
            buffer,
            line: 1,
            metadata,
            next_name: 1,
            next_level: 1,
            next_expression: 0,
            failed: false,
        })
    }

    pub fn metadata(&self) -> &Metadata {
        &self.metadata
    }

    fn parse_record(&mut self, node: JsonValue) -> ParseResult<Record> {
        let entries = object(&node)?;
        if entries.len() == 1 {
            let mut entries = match node {
                JsonValue::Object(entries) => entries,
                _ => unreachable!("validated object above"),
            };
            let JsonEntry { key, value } = entries.pop().unwrap();
            if !matches!(
                key.as_str(),
                "axiom" | "def" | "opaque" | "thm" | "quot" | "inductive"
            ) {
                return Err(format!("unsupported record {key}"));
            }
            object(&value)?;
            return Ok(Record::Declaration {
                kind: key,
                payload: value,
            });
        }
        let [a, b] = entries else {
            return Err("expected a primitive tag and ID".into());
        };
        let (id, node) = if matches!(a.key.as_str(), "in" | "il" | "ie") {
            (a, b)
        } else {
            (b, a)
        };
        let index = integer(&id.value)?;
        let tag = node.key.as_str();
        let value = &node.value;
        match id.key.as_str() {
            "in" => {
                expect_id(index, self.next_name)?;
                let fields = object(value)?;
                let prefix = reference(field(fields, "pre")?, self.next_name, "name")?;
                let name = match tag {
                    "str" => Name::String {
                        prefix,
                        text: string(field(fields, "str")?)?.into(),
                    },
                    "num" => {
                        let JsonValue::Number(digits) = field(fields, "i")? else {
                            return Err("expected numeric name component".into());
                        };
                        Name::Number {
                            prefix,
                            digits: natural(digits)?,
                        }
                    }
                    _ => return Err(format!("unsupported name tag {tag}")),
                };
                self.next_name += 1;
                Ok(Record::Name(index, name))
            }
            "il" => {
                expect_id(index, self.next_level)?;
                let level = match tag {
                    "succ" => Level::Succ(reference(value, self.next_level, "level")?),
                    "param" => Level::Param(reference(value, self.next_name, "name")?),
                    "max" | "imax" => {
                        let JsonValue::Array(values) = value else {
                            return Err("expected two level IDs".into());
                        };
                        let [left, right] = values.as_slice() else {
                            return Err("expected two level IDs".into());
                        };
                        let left = reference(left, self.next_level, "level")?;
                        let right = reference(right, self.next_level, "level")?;
                        if tag == "max" {
                            Level::Max(left, right)
                        } else {
                            Level::Imax(left, right)
                        }
                    }
                    _ => return Err(format!("unsupported level tag {tag}")),
                };
                self.next_level += 1;
                Ok(Record::Level(index, level))
            }
            "ie" => {
                expect_id(index, self.next_expression)?;
                let expression = self.expression(tag, value)?;
                self.next_expression += 1;
                Ok(Record::Expression(index, expression))
            }
            _ => Err("expected name, level or expression ID".into()),
        }
    }

    fn expression(&self, tag: &str, value: &JsonValue) -> ParseResult<Expression> {
        let name = |value| reference(value, self.next_name, "name");
        let level = |value| reference(value, self.next_level, "level");
        let expr = |value| reference(value, self.next_expression, "expression");
        let fields = match tag {
            "bvar" => return Ok(Expression::Bound(integer(value)?)),
            "sort" => return Ok(Expression::Sort(level(value)?)),
            "natVal" => return Ok(Expression::Natural(natural(string(value)?)?)),
            "strVal" => return Ok(Expression::String(string(value)?.into())),
            _ => object(value)?,
        };
        let field = |key| field(fields, key);
        Ok(match tag {
            "const" => {
                let JsonValue::Array(levels) = field("us")? else {
                    return Err("expected an array of universe arguments".into());
                };
                Expression::Constant {
                    name: name(field("name")?)?,
                    levels: levels.iter().map(level).collect::<ParseResult<_>>()?,
                }
            }
            "app" => Expression::Apply {
                function: expr(field("fn")?)?,
                argument: expr(field("arg")?)?,
            },
            "lam" | "forallE" => {
                let info = match string(field("binderInfo")?)? {
                    "default" => BinderInfo::Default,
                    "implicit" => BinderInfo::Implicit,
                    "strictImplicit" => BinderInfo::StrictImplicit,
                    "instImplicit" => BinderInfo::InstanceImplicit,
                    other => return Err(format!("unsupported binder info {other}")),
                };
                let binder = Binder {
                    name: name(field("name")?)?,
                    ty: expr(field("type")?)?,
                    body: expr(field("body")?)?,
                    info,
                };
                if tag == "lam" {
                    Expression::Lambda(binder)
                } else {
                    Expression::Pi(binder)
                }
            }
            "letE" => {
                let JsonValue::Boolean(nondependent) = field("nondep")? else {
                    return Err("expected a boolean nondep field".into());
                };
                Expression::Let {
                    name: name(field("name")?)?,
                    ty: expr(field("type")?)?,
                    value: expr(field("value")?)?,
                    body: expr(field("body")?)?,
                    nondependent: *nondependent,
                }
            }
            "proj" => Expression::Project {
                type_name: name(field("typeName")?)?,
                field: integer(field("idx")?)?,
                structure: expr(field("struct")?)?,
            },
            "mdata" => {
                let data = field("data")?;
                object(data)?;
                Expression::Metadata {
                    expression: expr(field("expr")?)?,
                    data: data.clone(),
                }
            }
            _ => return Err(format!("unsupported expression tag {tag}")),
        })
    }
}

impl<R: BufRead> Iterator for Reader<R> {
    type Item = Result<Record, ReadError>;

    fn next(&mut self) -> Option<Self::Item> {
        if self.failed {
            return None;
        }
        self.buffer.clear();
        self.line += 1;
        let result = match self.input.read_line(&mut self.buffer) {
            Ok(0) => return None,
            Ok(_) => match compact_application(&self.buffer) {
                Some((index, function, argument))
                    if u64::from(index) == self.next_expression
                        && function < index
                        && argument < index =>
                {
                    self.next_expression += 1;
                    Ok(Record::Expression(index, Expression::Apply { function, argument }))
                }
                _ => parse_line(&self.buffer).and_then(|node| self.parse_record(node)),
            },
            Err(error) => Err(error.to_string()),
        };
        self.failed = result.is_err();
        Some(result.map_err(|message| ReadError {
            line: self.line,
            message,
        }))
    }
}

// Recognize one exact exporter spelling without allocating a JSON object.
// Other spellings and invalid IDs go through the general parser and validator.
fn compact_application(line: &str) -> Option<(u32, u32, u32)> {
    fn decimal(field: &str) -> Option<u32> {
        if field.len() > 1 && field.starts_with('0')
            || !field.bytes().all(|digit| digit.is_ascii_digit())
        {
            return None;
        }
        field.parse().ok()
    }

    let fields = line.strip_prefix(r#"{"app":{"arg":"#)?;
    let (argument, fields) = fields.split_once(r#","fn":"#)?;
    let (function, index) = fields.split_once(r#"},"ie":"#)?;
    let index = index.strip_suffix("}\n").or_else(|| index.strip_suffix('}'))?;
    Some((decimal(index)?, decimal(function)?, decimal(argument)?))
}

fn parse_line(line: &str) -> ParseResult<JsonValue> {
    neco_rs_json::parse_value(line).map_err(|error| error.to_string())
}

fn object(value: &JsonValue) -> ParseResult<&[JsonEntry]> {
    let JsonValue::Object(entries) = value else {
        return Err("expected a JSON object".into());
    };
    for (index, entry) in entries.iter().enumerate() {
        if entries[..index].iter().any(|other| other.key == entry.key) {
            return Err(format!("duplicate field {}", entry.key));
        }
    }
    Ok(entries)
}

fn field<'a>(fields: &'a [JsonEntry], key: &str) -> ParseResult<&'a JsonValue> {
    fields
        .iter()
        .find(|entry| entry.key == key)
        .map(|entry| &entry.value)
        .ok_or_else(|| format!("missing field {key}"))
}

fn string(value: &JsonValue) -> ParseResult<&str> {
    match value {
        JsonValue::String(value) => Ok(value),
        _ => Err("expected a string".into()),
    }
}

fn natural(digits: &str) -> ParseResult<String> {
    if digits.is_empty() || !digits.bytes().all(|byte| byte.is_ascii_digit()) {
        return Err("expected an unsigned decimal integer".into());
    }
    Ok(digits.into())
}

fn integer(value: &JsonValue) -> ParseResult<u32> {
    let JsonValue::Number(digits) = value else {
        return Err("expected an unsigned 32-bit integer".into());
    };
    if digits.starts_with('+') {
        return Err("expected an unsigned 32-bit integer".into());
    }
    digits
        .parse()
        .map_err(|_| "expected an unsigned 32-bit integer".into())
}

fn expect_id(actual: u32, next: u64) -> ParseResult<()> {
    if u64::from(actual) != next {
        return Err(format!("expected ID {next}, found {actual}"));
    }
    Ok(())
}

fn reference(value: &JsonValue, next: u64, kind: &str) -> ParseResult<u32> {
    let id = integer(value)?;
    if u64::from(id) >= next {
        return Err(format!("undefined {kind} ID {id}"));
    }
    Ok(id)
}

#[cfg(test)]
mod tests {
    use super::*;

    const HEADER: &str = r#"{"meta":{"exporter":{"name":"lean4export","version":"3.1.0"},"format":{"version":"3.1.0"},"lean":{"githash":"example","version":"4.35.0"}}}"#;

    fn read(rows: &str) -> Result<Vec<Record>, ReadError> {
        let input = format!("{HEADER}\n{rows}");
        let reader = Reader::new(input.as_bytes())?;
        assert_eq!(reader.metadata().lean_version, "4.35.0");
        reader.collect()
    }

    #[test]
    fn keeps_shared_expression_level_and_name_ids() {
        let records = read(
            r#"{"in":1,"str":{"pre":0,"str":"u"}}
{"num":{"pre":1,"i":18446744073709551616},"in":2}
{"il":1,"param":1}
{"succ":0,"il":2}
{"il":3,"imax":[2,1]}
{"ie":0,"sort":3}
{"const":{"name":2,"us":[1,3]},"ie":1}
{"bvar":0,"ie":2}
{"ie":3,"app":{"fn":1,"arg":2}}
{"ie":4,"lam":{"name":0,"type":0,"body":3,"binderInfo":"default"}}
{"forallE":{"name":1,"type":0,"body":0,"binderInfo":"implicit"},"ie":5}
{"ie":6,"letE":{"name":0,"type":5,"value":4,"body":2,"nondep":false}}
{"ie":7,"proj":{"typeName":2,"idx":0,"struct":6}}
{"ie":8,"natVal":"18446744073709551616"}
{"strVal":"hello\nworld","ie":9}
{"thm":{"name":2,"type":5,"value":4}}"#,
        )
        .unwrap();
        assert_eq!(records[4], Record::Level(3, Level::Imax(2, 1)));
        assert_eq!(records[5], Record::Expression(0, Expression::Sort(3)));
        assert_eq!(
            records[8],
            Record::Expression(
                3,
                Expression::Apply {
                    function: 1,
                    argument: 2
                }
            )
        );
        assert!(matches!(&records[15], Record::Declaration { kind, .. } if kind == "thm"));
    }

    #[test]
    fn rejects_invalid_version_and_primitive_references() {
        let bad_header = HEADER.replace("3.1.0", "4.0.0");
        let error = Reader::new(bad_header.as_bytes()).err().unwrap();
        assert_eq!(error.line, 1);
        assert!(error.message.contains("unsupported export format"));

        for (rows, line, message) in [
            (
                r#"{"in":1,"str":{"pre":1,"str":"u"}}"#,
                2,
                "undefined name ID 1",
            ),
            (r#"{"il":1,"imax":[0,1]}"#, 2, "undefined level ID 1"),
            (
                r#"{"ie":0,"app":{"fn":0,"arg":0}}"#,
                2,
                "undefined expression ID 0",
            ),
            (
                r#"{"ie":0,"sort":0}
{"ie":0,"bvar":0}"#,
                3,
                "expected ID 1, found 0",
            ),
            (r#"{"ie":0,"ie":1,"sort":0}"#, 2, "duplicate field ie"),
        ] {
            assert_eq!(
                read(rows).unwrap_err(),
                ReadError {
                    line,
                    message: message.into()
                }
            );
        }
    }

    #[test]
    fn compact_applications_preserve_records_and_validation() {
        let head = "{\"bvar\":0,\"ie\":0}\n{\"bvar\":1,\"ie\":1}\n";
        for application in [
            r#"{"app":{"arg":1,"fn":0},"ie":2}"#,
            r#"{"app":{"arg":1,"fn":2},"ie":2}"#,
            r#"{"app":{"arg":2,"fn":0},"ie":2}"#,
            r#"{"app":{"arg":1,"fn":0},"ie":3}"#,
            r#"{"app":{"arg":1,"fn":0},"ie":4294967296}"#,
        ] {
            let generic = format!(" {application}");
            assert_eq!(
                read(&format!("{head}{application}")),
                read(&format!("{head}{generic}")),
            );
        }
        let malformed = r#"{"app":{"arg":01,"fn":0},"ie":2}"#;
        assert_eq!(
            read(&format!("{head}{malformed}")).unwrap_err(),
            ReadError { line: 4, message: parse_line(malformed).unwrap_err() },
        );
    }
}
