use super::*;

fn run_safetensors_index_cases(cases: &[(&str, i64, i32)]) {
    use std::fmt::Write as _;
    let decls = r#"
        #use std_core::string::string_from_static;
        #use std_core::string::string_as_arrayvl;
        #use std_core::string::string_len;
        #use std_core::primitive::array::array_free;
        #use std_core::primitive::static_bytes::StaticBytes;
        #use std_core::primitive::i32::i32_eq;
        #use std_core::primitive::bool::bool_and;
        #use std_core::result::Result;
        #use std_safetensors::SafetensorsIndexError;
        #use std_safetensors::safetensors_tensor_index;
        #use std_safetensors::safetensors_tensor_index_free;
        #fn check : (bytes : StaticBytes) -> (payload_len : i64) -> (expected : i32) -> bool {
            #let source = string_from_static bytes;
            #let (source, len) = string_len source;
            #let header = string_as_arrayvl source;
            #let (header, result) = safetensors_tensor_index header len payload_len;
            array_free header;
            #let actual = #match result {
                Result::ok _ _ index => { safetensors_tensor_index_free index; 0i32 },
                Result::err _ _ error => #match error {
                    SafetensorsIndexError::invalid_json => 1i32,
                    SafetensorsIndexError::resource_limit_exceeded => 2i32,
                    SafetensorsIndexError::invalid_schema => 3i32,
                    SafetensorsIndexError::unsupported_dtype => 4i32,
                },
            };
            i32_eq actual expected
        }
    "#;
    let mut body = String::from("#let good = true;\n");
    for (i, &(header, payload, expected)) in cases.iter().enumerate() {
        writeln!(
            body,
            "#let case{i} = check {header:?} {payload}i64 {expected}i32;"
        )
        .unwrap();
        writeln!(body, "#let good = bool_and good case{i};").unwrap();
    }
    body.push_str("#let code = #if good { 42i32 } #else { 1i32 }; #let _ <- IO::sys_exit code;");
    run(decls, &body, 42);
}

#[test]
fn owned_safetensors_index_cases_1() {
    run_safetensors_index_cases(&[
        ("{}", 0, 0),
        (
            "{\"__metadata__\":{\"source\":\"test\"},\"scalar\":{\"dtype\":\"F32\",\"shape\":[],\"data_offsets\":[0,4]}} ",
            4,
            0,
        ),
        (
            "{\"later\":{\"dtype\":\"F32\",\"shape\":[1],\"data_offsets\":[4,8]},\"first\":{\"dtype\":\"F32\",\"shape\":[1],\"data_offsets\":[0,4]},\"empty\":{\"dtype\":\"F32\",\"shape\":[0,999],\"data_offsets\":[4,4]}}",
            8,
            0,
        ),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[],\"data_offsets\":[0,4]}}",
            4,
            0,
        ),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[],\"data_offsets\":[0,4]}}",
            5,
            3,
        ),
    ]);
}

#[test]
fn owned_safetensors_index_cases_2() {
    run_safetensors_index_cases(&[
        (
            "{\"a\":{\"dtype\":\"F16\",\"shape\":[],\"data_offsets\":[0,4]}}",
            4,
            4,
        ),
        ("{\"a\":{\"shape\":[],\"data_offsets\":[0,4]}}", 4, 3),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[],\"data_offsets\":[0,4]},\"a\":{\"dtype\":\"F32\",\"shape\":[],\"data_offsets\":[4,8]}}",
            8,
            3,
        ),
        ("{\"__metadata__\":{\"a\":1}}", 0, 3),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[-1],\"data_offsets\":[0,0]}}",
            0,
            3,
        ),
    ]);
}

#[test]
fn owned_safetensors_index_cases_3() {
    run_safetensors_index_cases(&[
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[2305843009213693952],\"data_offsets\":[0,0]}}",
            0,
            3,
        ),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[2147483648,2147483648],\"data_offsets\":[0,0]}}",
            0,
            3,
        ),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[1],\"data_offsets\":[0,3]}}",
            3,
            3,
        ),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[1],\"data_offsets\":[4,0]}}",
            4,
            3,
        ),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[1],\"data_offsets\":[1,5]}}",
            5,
            3,
        ),
    ]);
}

#[test]
fn owned_safetensors_index_cases_4() {
    run_safetensors_index_cases(&[
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[1],\"data_offsets\":[0,4]},\"b\":{\"dtype\":\"F32\",\"shape\":[1],\"data_offsets\":[2,6]}}",
            6,
            3,
        ),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[1],\"data_offsets\":[0,4]},\"b\":{\"dtype\":\"F32\",\"shape\":[0],\"data_offsets\":[2,2]}}",
            4,
            3,
        ),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[1],\"data_offsets\":[-1,3]}}",
            4,
            3,
        ),
        (
            " {\"a\":{\"dtype\":\"F32\",\"shape\":[],\"data_offsets\":[0,4]}}",
            4,
            3,
        ),
        ("{}\\t", 0, 3),
    ]);
}

#[test]
fn owned_safetensors_index_cases_5() {
    run_safetensors_index_cases(&[
        ("{broken}", 0, 1),
        ("{}", 9223372036854775807, 3),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[9223372036854775807,0],\"data_offsets\":[0,0]}}",
            0,
            0,
        ),
    ]);
}

#[test]
fn owned_safetensors_index_cases_6() {
    run_safetensors_index_cases(&[
        (
            "{\"\":{\"dtype\":\"F32\",\"shape\":[],\"data_offsets\":[0,4]}}",
            4,
            3,
        ),
        (
            "{\"a\":{\"dtype\":\"F32\",\"dtype\":\"F32\",\"shape\":[],\"data_offsets\":[0,4]}}",
            4,
            3,
        ),
        ("{\"__metadata__\":{\"a\":\"x\",\"a\":\"y\"}}", 0, 3),
    ]);
}

#[test]
fn owned_safetensors_index_escaped_names_and_fields() {
    run_safetensors_index_cases(&[
        (
            r#"{"\u0061":{"dtype":"F32","shape":[],"data_offsets":[0,4]}}"#,
            4,
            0,
        ),
        (
            r#"{"a":{"dtype":"F32","shape":[],"data_offsets":[0,4]},"\u0061":{"dtype":"F32","shape":[],"data_offsets":[4,8]}}"#,
            8,
            3,
        ),
        (
            r#"{"a":{"dtype":"F32","\u0073hape":[],"data_offsets":[0,4]}}"#,
            4,
            0,
        ),
        (
            r#"{"a":{"dtype":"F32","shape":[],"\u0073hape":[],"data_offsets":[0,4]}}"#,
            4,
            3,
        ),
    ]);
}

#[test]
fn owned_safetensors_index_escaped_metadata_and_unicode() {
    run_safetensors_index_cases(&[
        (r#"{"__metadata__":{"a":"x","\u0061":"y"}}"#, 0, 3),
        (r#"{"__metadata__":{"\u0061":"\n"}}"#, 0, 0),
        (
            r#"{"\uD83D\uDE00":{"dtype":"F32","shape":[],"data_offsets":[0,4]}}"#,
            4,
            0,
        ),
        (
            "{\"é\":{\"dtype\":\"F32\",\"shape\":[],\"data_offsets\":[0,4]}}",
            4,
            0,
        ),
    ]);
}

#[test]
fn owned_safetensors_index_copies_decoded_fields() {
    run(
        r#"
        #use std_core::string::string_from_static;
        #use std_core::string::string_as_arrayvl;
        #use std_core::string::string_len;
        #use std_core::primitive::array::array_free;
        #use std_core::primitive::array::array_get;
        #use std_core::primitive::vec::vec_get;
        #use std_core::primitive::vec::vec_free;
        #use std_core::primitive::i32::i32_eq;
        #use std_core::primitive::i64::i64_eq;
        #use std_core::primitive::u8::u8_eq;
        #use std_core::primitive::bool::bool_and;
        #use std_core::result::Result;
        #use std_safetensors::SafetensorsTensorIndex;
        #use std_safetensors::safetensors_tensor_index;
        "#,
        r#"
        #let source = string_from_static "{\"__metadata__\":{\"\\u0073\":\"\\u0076\"},\"\\u0061\":{\"dtype\":\"F32\",\"shape\":[],\"data_offsets\":[0,4]}}";
        #let (source, len) = string_len source;
        #let header = string_as_arrayvl source;
        #let (header, result) = safetensors_tensor_index header len 4i64;
        #let (header, first) = array_get header 0i32;
        array_free header;
        #let valid = #match result {
            Result::ok _ _ index => #match index {
                SafetensorsTensorIndex::index names name_ends shape shape_ends ranges metadata metadata_ends => {
                    #let (names, name) = vec_get u8 names 0i32;
                    #let (name_ends, name_end) = vec_get i32 name_ends 0i32;
                    #let (shape_ends, shape_end) = vec_get i32 shape_ends 0i32;
                    #let (ranges, start) = vec_get i64 ranges 0i32;
                    #let (ranges, end) = vec_get i64 ranges 1i32;
                    #let (metadata, key) = vec_get u8 metadata 0i32;
                    #let (metadata, value) = vec_get u8 metadata 1i32;
                    #let (metadata_ends, value_end) = vec_get i32 metadata_ends 1i32;
                    vec_free u8 names;
                    vec_free i32 name_ends;
                    vec_free i64 shape;
                    vec_free i32 shape_ends;
                    vec_free i64 ranges;
                    vec_free u8 metadata;
                    vec_free i32 metadata_ends;
                    #let valid = bool_and (u8_eq first '{') (u8_eq name 'a');
                    #let valid = bool_and valid (i32_eq name_end 1i32);
                    #let valid = bool_and valid (i32_eq shape_end 0i32);
                    #let valid = bool_and valid (i64_eq start 0i64);
                    #let valid = bool_and valid (i64_eq end 4i64);
                    #let valid = bool_and valid (u8_eq key 's');
                    #let valid = bool_and valid (u8_eq value 'v');
                    bool_and valid (i32_eq value_end 2i32)
                },
            },
            Result::err _ _ _ => false,
        };
        #let code = #if valid { 42i32 } #else { 1i32 };
        #let _ <- IO::sys_exit code;
        "#,
        42,
    );
}
