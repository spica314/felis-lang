use neco_rs_parser::{format::format_source, lossless::LosslessSource};
fn checked(source: &str) -> String {
    let result = format_source(source).unwrap_or_else(|e| panic!("{e}\nSOURCE:\n{source}"));
    assert_eq!(
        format_source(&result).unwrap(),
        result,
        "not idempotent: {source}"
    );
    let (before, after) = (
        LosslessSource::parse(source).unwrap(),
        LosslessSource::parse(&result).unwrap(),
    );
    assert!(before.same_non_whitespace(&after));
    assert!(before.same_syntax_without_positions(&after).unwrap());
    result
}
#[test]
fn simple_style() {
    assert_eq!(
        checked("#fn f:()->i32{#let x=1i32;x}"),
        "#fn f : () -> i32 {\n    #let x = 1i32;\n    x\n}\n"
    );
    assert_eq!(
        checked("#struct Point:Type[0]{x:i32,y:i32,}"),
        "#struct Point : Type[0] {\n    x : i32,\n    y : i32,\n}\n"
    );
    assert_eq!(checked(""), "");
    assert_eq!(checked(" \r\t"), "");
}
#[test]
fn preserves_real_syntax_samples() {
    for source in [
        "#pub #trait Duplicate : (t : Type[0]) -> Type[0] { duplicate : t -> (t, t), }",
        "#impl (t:Type[0]) : Trait (Box t) { #fn copy:(x:t)->t{x} }",
        "#fn f : () { #let x = missing_name; #loop (i:i32=0i32) { #if true { #break i; }; #continue (i32_add i 1i32); } }",
        "#fn f : () { #let ((x), (_, y)) = (1i32, ((), 2i32)); () }",
        "#compile_ptx kernel #to blob #with sm_80;",
        "#fn f : () { #let a = -1i32; #let b = 0xffu64; #let c = 1.25f32; () }",
        "#fn f : () { #let x = package /* preserve boundary */ :: name; () }",
        "#mod child; #use package::child #as alias;",
    ] {
        checked(source);
    }
}
#[test]
fn representative_std_projects_and_language_fixtures() {
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    for path in [
        "std/std_core/src/string.fe",
        "std/std_core/src/utf8.fe",
        "std/std_inference/src/http.fe",
        "examples/hello-http/src/main.fe",
        "projects/neco-sat/neco-sat-bin/src/main.fe",
        "tests/testcases/clone-copy-traits/src/main.fe",
        "tests/testcases/enum-match-basic/src/enum-match-basic.fe",
        "tests/testcases/compile-ptx-if/src/compile-ptx-if.fe",
    ] {
        let source = std::fs::read_to_string(root.join(path)).unwrap();
        checked(&source);
        checked(&source.replace('\n', "\r\n"));
    }
}
#[test]
fn comments_and_literals_are_opaque() {
    for prefix in ["", " ", "\r\n", "/*猫*/", "//猫\r\n"] {
        for middle in [" ", "\t", "\r\n", "/*a*//*b*/", "//x\n"] {
            for suffix in ["", "\r\n", "//tail", "/*tail*/", "\n \n\n"] {
                checked(&format!("{prefix}#fn{middle}f : () {{ () }}{suffix}"));
            }
        }
    }
    checked(
        "// url https://example.invalid/猫\r\n#fn f:(){#let x=\"a\\n\\\"猫\";/*keep\r\n  this  */#let c='\\n';()}//last",
    );
}

#[test]
fn width_continuations_and_opaque_unicode_exceptions() {
    let source = "#fn long_function : (first_parameter : SomeQuiteLongTypeName) -> (second_parameter : AnotherQuiteLongTypeName) -> (third_parameter : ThirdQuiteLongTypeName) -> FinalResultType { call first_parameter second_parameter third_parameter }";
    let output = checked(source);
    assert!(output.contains("\n    (second_parameter"), "{output}");
    assert!(
        output.lines().all(|line| line.chars().count() <= 100),
        "{output}"
    );
    let tuple = format!("#fn f : () {{ ({}) }}", vec!["argument_name"; 25].join(","));
    let output = checked(&tuple);
    assert!(
        output.lines().all(|line| line.chars().count() <= 100),
        "{output}"
    );
    let literal = format!("#fn f : () {{ \"{}\" }}", "猫".repeat(110));
    let output = checked(&literal);
    assert!(output.contains(&format!("\"{}\"", "猫".repeat(110))));
    assert!(output.lines().any(|line| line.chars().count() > 100));
}

#[test]
fn forall_commas_are_not_list_boundaries_and_lone_cr_is_trivia_only() {
    let source = "#theorem identity : #forall p : Prop, p -> p { p }";
    assert_eq!(
        checked(source),
        "#theorem identity : #forall p : Prop, p -> p { p }\n"
    );
    assert_eq!(checked("#fn\rf:(){\r()\r}"), "#fn f : () { () }\n");
    // The scanner treats lone CR inside a // comment as comment content.
    assert_eq!(checked("// protected\rtext"), "// protected\rtext\n");
    assert!(
        format_source("// protected\r")
            .unwrap_err()
            .to_string()
            .contains("line comment ending in lone CR")
    );
}

#[test]
fn rejects_incomplete_input_with_positioned_diagnostics() {
    for source in [
        "#fn f : () {",
        "#fn f : () { (1i32,,) }",
        "#theorem t :",
        "#impl T x { #fn f : ()",
        "#fn f : () { '\\q' }",
        "#mod ;",
    ] {
        let error = format_source(source).unwrap_err();
        let positioned = match &error {
            neco_rs_parser::Error::Error1(e) => e.span.is_some(),
            neco_rs_parser::Error::MessageWithSpan(..) => true,
            _ => false,
        };
        assert!(positioned, "{source}: {error}");
    }
}

#[test]
fn golden_declarations_control_flow_and_long_types() {
    assert_eq!(
        checked(include_str!("fixtures/format/forms.before.fe")),
        include_str!("fixtures/format/forms.after.fe")
    );
}

#[test]
fn golden_function_type_chains() {
    let source = include_str!("fixtures/format/function-types.before.fe");
    let expected = include_str!("fixtures/format/function-types.after.fe");
    assert_eq!(checked(source), expected);
    assert_eq!(checked(&source.replace('\n', "\r\n")), expected);
}

#[test]
fn function_type_width_uses_unicode_scalars_and_keeps_arrows_with_domains() {
    // Both inputs have the same scalar width, despite very different byte width.
    for name in [
        format!("\"{}\"", "a".repeat(60)),
        format!("\"{}\"", "猫".repeat(60)),
    ] {
        let output = checked(&format!("#type_alias F = {name} -> i32 -> i32;"));
        assert_eq!(output.lines().count(), 1, "{output}");
    }
    for name in [
        format!("\"{}\"", "a".repeat(80)),
        format!("\"{}\"", "猫".repeat(80)),
    ] {
        let output = checked(&format!("#type_alias F = {name} -> i32 -> i32;"));
        assert!(output.contains(" ->\n    i32 ->\n    i32;"), "{output}");
        assert!(
            output.lines().all(|line| line.chars().count() <= 100),
            "{output}"
        );
        assert!(
            !output
                .lines()
                .any(|line| line.trim_start().starts_with("->")),
            "{output}"
        );
    }
    // Independently terminated declarations must not share the overflow decision.
    let output = checked(&format!(
        "#type_alias Long = {} -> i32 -> i32; #type_alias Short = i32 -> i32;",
        "A".repeat(80)
    ));
    assert!(
        output.ends_with("#type_alias Short = i32 -> i32;\n"),
        "{output}"
    );
    // A long leading comment does not force a short type to expand.
    let output = checked(&format!(
        "// {}\n#type_alias Short = i32 -> i32;",
        "x".repeat(120)
    ));
    assert!(
        output.ends_with("#type_alias Short = i32 -> i32;\n"),
        "{output}"
    );
}

#[test]
fn golden_short_tail_blocks_and_non_block_braces() {
    let source = include_str!("fixtures/format/short-blocks.before.fe");
    assert_eq!(
        checked(source),
        include_str!("fixtures/format/short-blocks.after.fe")
    );
    // The multiline literal's own CRLF bytes must remain CRLF.
    let windows = checked(&source.replace('\n', "\r\n"));
    assert!(windows.contains("\"first\r\nsecond\""));
}

#[test]
fn compact_block_width_counts_padding_and_keeps_open_brace_on_header() {
    // This header plus literal and both interior spaces is exactly 100 scalars.
    let header = "#fn f : () ";
    let literal_len = 100 - header.chars().count() - "{ \"\" }".chars().count();
    for letter in ["a", "猫"] {
        let source = format!("#fn f:(){{\"{}\"}}", letter.repeat(literal_len));
        let output = checked(&source);
        assert_eq!(output.lines().count(), 1, "{output}");
        assert_eq!(output.trim_end().chars().count(), 100);
        let source = format!("#fn f:(){{\"{}\"}}", letter.repeat(literal_len + 1));
        let output = checked(&source);
        assert_eq!(output.lines().count(), 3, "{output}");
        assert!(output.starts_with("#fn f : () {\n"), "{output}");
    }
}

#[test]
fn golden_applications_generics_and_loop_states() {
    let source = include_str!("fixtures/format/applications.before.fe");
    let expected = include_str!("fixtures/format/applications.after.fe");
    assert_eq!(checked(source), expected);
    assert_eq!(
        checked(&source.replace('\n', "\r\n")),
        expected.replace("/* keep\n  these  bytes */", "/* keep\r\n  these  bytes */")
    );
    assert!(expected.lines().all(|line| line.chars().count() <= 100));
}

#[test]
fn application_width_reserves_terminators_and_counts_unicode_scalars() {
    for letter in ["a", "猫"] {
        for suffix in [";", ","] {
            // The comma variant is an expanded struct field, the semicolon a let.
            let (prefix, source_prefix, source_suffix) = if suffix == ";" {
                (
                    "    #let result = call ",
                    "#fn f:(){#let result=call ",
                    ";()}",
                )
            } else {
                ("    field : call ", "#struct S:Type[0]{field:call ", ",}")
            };
            let len = 100 - prefix.chars().count() - 2 - suffix.len();
            for extra in [0, 1] {
                let literal = format!("\"{}\"", letter.repeat(len + extra));
                let output = checked(&format!("{source_prefix}{literal}{source_suffix}"));
                if extra == 0 {
                    assert!(
                        output.contains(&format!("{prefix}{literal}{suffix}")),
                        "{output}"
                    );
                    assert!(
                        output.lines().any(|line| line.chars().count() == 100),
                        "{output}"
                    );
                } else {
                    assert!(
                        output.contains(&format!("call\n        {literal}{suffix}")),
                        "{output}"
                    );
                }
                assert!(
                    output.lines().all(|line| line.chars().count() <= 100),
                    "{output}"
                );
            }
        }
    }
}

#[test]
fn loop_state_width_reserves_body_brace_and_uses_independent_header_layout() {
    for letter in ["a", "猫"] {
        let prefix = "    #loop (state : T = ";
        let suffix = ") (other : T = value) {";
        let len = 100 - prefix.chars().count() - suffix.chars().count() - 2;
        for extra in [0, 1] {
            let literal = format!("\"{}\"", letter.repeat(len + extra));
            let output = checked(&format!(
                "#fn f:(){{#loop (state:T={literal}) (other:T=value){{#break state;}};()}}"
            ));
            if extra == 0 {
                assert!(
                    output.contains(&format!("{prefix}{literal}{suffix}")),
                    "{output}"
                );
            } else {
                assert!(
                    output.contains("    #loop\n        (state : T = "),
                    "{output}"
                );
                assert!(
                    output.contains("\n        (other : T = value)\n    {\n"),
                    "{output}"
                );
            }
            assert!(
                output.lines().all(|line| line.chars().count() <= 100),
                "{output}"
            );
        }
    }
}

#[test]
fn application_arguments_preserve_postfix_units_and_numeric_suffixes() {
    for argument in [
        "()",
        "((), ())",
        "(value : Type[0])",
        "(i32 -> i32)",
        "(nested first second).value",
        "package::value.>method",
        "0Xffu64",
        "1.25f32",
        "[i32 -> i32]",
        "[((),())]",
        "[#forall t:Type[0],t -> t]",
    ] {
        let source = format!(
            "#fn f:(){{#let result=call {argument} first_argument_with_descriptive_name second_argument_with_descriptive_name third_argument_with_descriptive_name;result}}"
        );
        let output = checked(&source);
        assert!(output.contains("#let result = call"), "{output}");
        assert!(
            output.contains("\n        first_argument_with_descriptive_name\n"),
            "{output}"
        );
        assert!(
            output.contains("\n        second_argument_with_descriptive_name\n"),
            "{output}"
        );
        assert!(
            output.lines().all(|line| line.chars().count() <= 100),
            "{output}"
        );
    }
}

#[test]
fn declaration_binders_are_not_application_arguments() {
    let output = checked(
        "#impl (first_type_parameter:Type[0]) (second_type_parameter:Type[0]) (third_type_parameter:Type[0]):TripleTrait (Triple first_type_parameter second_type_parameter third_type_parameter){}",
    );
    assert!(
        output.starts_with(
            "#impl\n    (first_type_parameter : Type[0])\n    (second_type_parameter : Type[0])\n"
        ),
        "{output}"
    );
    assert!(
        output.contains("\n    (third_type_parameter : Type[0])\n    : TripleTrait"),
        "{output}"
    );
}

#[test]
fn compound_arguments_keep_delimiter_layout_and_preservation_checks() {
    for expression in [
        "call (very_long_first_argument_name first second) (Point { x = first, y = second }) last_argument_with_descriptive_name",
        "call Point { x = first, y = second } last_argument_with_descriptive_name",
        "call #if condition { first } #else { second } last_argument_with_descriptive_name",
        "call #loop (state : T = initial) { #break state; } last_argument_with_descriptive_name",
        "call (#match value { First => first, _ => second, }) last_argument_with_descriptive_name",
    ] {
        checked(&format!("#fn f:(){{{expression}}}"));
    }
}

#[test]
fn generic_suffix_and_continue_width_boundaries_use_complete_ast_units() {
    for letter in ["a", "猫"] {
        let generic_prefix = "#type_alias X = Call[\"";
        let generic_suffix = "\"][T];";
        let generic_len = 100 - generic_prefix.chars().count() - generic_suffix.chars().count();
        let continue_prefix = "        #continue \"";
        let continue_suffix = "\" other;";
        let continue_len = 100 - continue_prefix.chars().count() - continue_suffix.chars().count();
        for extra in [0, 1] {
            let text = letter.repeat(generic_len + extra);
            let generic = checked(&format!("#type_alias X=Call[\"{text}\"][T];"));
            let state = letter.repeat(continue_len + extra);
            let continued = checked(&format!(
                "#fn f:(){{#loop (first:T=initial) (second:T=other){{#continue \"{state}\" other;}}}}"
            ));
            if extra == 0 {
                assert_eq!(generic.trim_end().chars().count(), 100);
                assert!(
                    continued.contains(&format!("{continue_prefix}{state}{continue_suffix}")),
                    "{continued}"
                );
            } else {
                assert_eq!(
                    generic,
                    format!("#type_alias X = Call\n    [\"{text}\"]\n    [T];\n")
                );
                assert!(
                    continued.contains(&format!(
                        "        #continue\n            \"{state}\"\n            other;"
                    )),
                    "{continued}"
                );
            }
            for output in [&generic, &continued] {
                assert!(
                    output.lines().all(|line| line.chars().count() <= 100),
                    "{output}"
                );
            }
        }
    }
}

#[test]
fn declaration_header_sections_preserve_ast_comments_and_short_forms() {
    let source = include_str!("fixtures/format/declaration-headers.before.fe");
    let expected = include_str!("fixtures/format/declaration-headers.after.fe");
    assert_eq!(checked(source), expected);
    assert_eq!(checked(&source.replace('\n', "\r\n")), expected);
    assert!(expected.lines().all(|line| line.chars().count() <= 100));
}

#[test]
fn declaration_header_width_reserves_body_and_counts_unicode_scalars() {
    for letter in ["a", "猫"] {
        let prefix = "#fn f : () #requires Trait \"";
        let suffix = "\" {";
        let length = 100 - prefix.chars().count() - suffix.chars().count();
        for extra in [0, 1] {
            let text = letter.repeat(length + extra);
            // A statement prevents the function body from becoming compact.
            let output = checked(&format!(
                "#fn f:() #requires Trait \"{text}\"{{#return ();}}"
            ));
            if extra == 0 {
                assert!(
                    output.starts_with(&format!("{prefix}{text}{suffix}\n")),
                    "{output}"
                );
                assert_eq!(output.lines().next().unwrap().chars().count(), 100);
            } else {
                assert!(
                    output.starts_with("#fn f : ()\n    #requires Trait "),
                    "{output}"
                );
                assert!(output.contains("\n{\n    #return ();\n}"), "{output}");
            }
            assert!(
                output.lines().all(|line| line.chars().count() <= 100),
                "{output}"
            );
        }
    }
}

#[test]
fn header_sections_are_independent_and_preserve_opaque_punctuation() {
    let output = checked(
        "#fn first:() #requires Trait (LongContainer first_argument_with_descriptive_name second_argument_with_descriptive_name){} #fn second:() #requires Trait T{()} #impl (t:Type[0]):Trait t{} #fn literal:(){\"#requires #with #impl (t : T) :\"}",
    );
    assert!(
        output.contains("\n    #requires Trait\n        (LongContainer "),
        "{output}"
    );
    assert!(
        output.contains("#fn second : () #requires Trait T { () }\n"),
        "{output}"
    );
    assert!(
        output.contains("#impl (t : Type[0]) : Trait t {}\n"),
        "{output}"
    );
    assert!(
        output.contains("\"#requires #with #impl (t : T) :\""),
        "{output}"
    );
}

#[test]
fn compound_application_arguments_keep_their_header_body_indent() {
    let source = include_str!("fixtures/format/compound-applications.before.fe");
    let expected = include_str!("fixtures/format/compound-applications.after.fe");
    assert_eq!(checked(source), expected);
    assert_eq!(
        checked(&source.replace('\n', "\r\n")),
        expected.replace("/* keep\n  these  bytes */", "/* keep\r\n  these  bytes */")
    );
    assert!(expected.lines().all(|line| line.chars().count() <= 100));
}

#[test]
fn compact_compound_arguments_reserve_terminators_and_stay_flat_at_width() {
    for letter in ["a", "猫"] {
        let prefix = "    #let result = call () { \"";
        let suffix = "\" } other;";
        let length = 100 - prefix.chars().count() - suffix.chars().count();
        for extra in [0, 1] {
            let text = letter.repeat(length + extra);
            let output = checked(&format!(
                "#fn f:(){{#let result=call () {{\"{text}\"}} other;result}}"
            ));
            if extra == 0 {
                assert!(
                    output.contains(&format!("{prefix}{text}{suffix}")),
                    "{output}"
                );
            } else {
                assert!(
                    output.contains("#let result = call\n        ()\n        { \""),
                    "{output}"
                );
                assert!(output.contains("\n        other;"), "{output}");
            }
            assert!(
                output.lines().all(|line| line.chars().count() <= 100),
                "{output}"
            );
        }
    }
}

#[test]
fn empty_implementation_body_reserves_both_braces_at_width() {
    for letter in ["a", "猫"] {
        let prefix = "#impl (t : Type[0]) : Trait \"";
        let suffix = "\" {}";
        let length = 100 - prefix.chars().count() - suffix.chars().count();
        for extra in [0, 1] {
            let text = letter.repeat(length + extra);
            let output = checked(&format!("#impl (t:Type[0]):Trait \"{text}\"{{}}"));
            if extra == 0 {
                assert_eq!(output, format!("{prefix}{text}{suffix}\n"));
            } else {
                assert!(
                    output.starts_with("#impl\n    (t : Type[0])\n    : Trait "),
                    "{output}"
                );
                assert!(output.ends_with("\n{}\n"), "{output}");
            }
            assert!(
                output.lines().all(|line| line.chars().count() <= 100),
                "{output}"
            );
        }
    }
}

#[test]
fn golden_compact_policy_and_generic_type_inventory() {
    for (source, expected) in [
        (
            include_str!("fixtures/format/compact-policy.before.fe"),
            include_str!("fixtures/format/compact-policy.after.fe"),
        ),
        (
            include_str!("fixtures/format/generic-types.before.fe"),
            include_str!("fixtures/format/generic-types.after.fe"),
        ),
    ] {
        assert_eq!(checked(source), expected);
        assert!(
            expected.lines().all(|line| line.chars().count() <= 100),
            "{expected}"
        );
    }
}

#[test]
fn compact_compound_and_inline_comment_width_boundaries() {
    for letter in ["a", "猫"] {
        for (before, after) in [
            ("/* inline */", ""),
            ("{", "}"),
            ("#if condition{", "}#else{other}"),
            ("call () {", "} argument"),
        ] {
            // First measure the canonical fixed syntax, then put a literal at
            // exactly 100 and 101 scalars. UTF-8 byte length is irrelevant.
            let skeleton = checked(&format!("#fn f:(){{{before}\"\"{after}}}"));
            assert_eq!(skeleton.lines().count(), 1, "{skeleton}");
            let count = 100 - skeleton.trim_end().chars().count();
            for extra in [0, 1] {
                let literal = letter.repeat(count + extra);
                let output = checked(&format!("#fn f:(){{{before}\"{literal}\"{after}}}"));
                if extra == 0 {
                    assert_eq!(output.trim_end().chars().count(), 100, "{output}");
                    assert_eq!(output.lines().count(), 1, "{output}");
                } else {
                    assert!(output.starts_with("#fn f : () {\n"), "{output}");
                }
                assert!(
                    output.lines().all(|line| line.chars().count() <= 100),
                    "{output}"
                );
            }
        }
    }
}

#[test]
fn forall_width_reserves_terminator_and_preserves_comment_attachment() {
    for letter in ["a", "猫"] {
        let prefix = "#type_alias F = #forall parameter : Type[0], ";
        let count = 100 - prefix.chars().count() - "\"\";".len();
        for extra in [0, 1] {
            let source = format!(
                "#type_alias F=#forall parameter:Type[0],\"{}\";",
                letter.repeat(count + extra)
            );
            let output = checked(&source);
            if extra == 0 {
                assert_eq!(output.trim_end().chars().count(), 100, "{output}");
                assert_eq!(output.lines().count(), 1, "{output}");
            } else {
                assert!(output.contains("Type[0],\n    \""), "{output}");
            }
            assert!(
                output.lines().all(|line| line.chars().count() <= 100),
                "{output}"
            );
        }
    }
    let source = "#type_alias F=#forall parameter_with_descriptive_name:Type[0],/* , -> 猫 */#forall second_parameter_with_descriptive_name:Type[0],// binder body\nRelation parameter_with_descriptive_name second_parameter_with_descriptive_name;";
    let output = checked(source);
    assert!(output.contains("Type[0], /* , -> 猫 */\n"), "{output}");
    assert!(output.contains("Type[0], // binder body\n"), "{output}");
    assert!(
        checked("#type_alias F=#forall t:Type[0],t;")
            .lines()
            .count()
            == 1
    );
}

#[test]
fn compact_block_postfix_width_reserves_field_method_and_generic_suffixes() {
    for letter in ["a", "猫"] {
        for postfix in [".field", ".>method", ".field[T]"] {
            let prefix = "    #let result = { \"";
            let suffix = format!("\" }}{postfix};");
            let count = 100 - prefix.chars().count() - suffix.chars().count();
            for extra in [0, 1] {
                let source = format!(
                    "#fn f:(){{#let result={{\"{}\"}}{postfix};result}}",
                    letter.repeat(count + extra)
                );
                let output = checked(&source);
                if extra == 0 {
                    assert!(
                        output.lines().any(|line| line.chars().count() == 100),
                        "{output}"
                    );
                    assert!(
                        output.contains(&format!("{prefix}{}{suffix}", letter.repeat(count))),
                        "{output}"
                    );
                } else if postfix == ".field[T]" {
                    // Square application arguments retain their existing
                    // complete-unit continuation instead of expanding a callee
                    // block that still fits on its own line.
                    assert!(output.contains("}.field\n        [T];"), "{output}");
                } else {
                    assert!(output.contains("#let result = {\n"), "{output}");
                }
                assert!(
                    output.lines().all(|line| line.chars().count() <= 100),
                    "{output}"
                );
            }
        }
    }
}

#[test]
fn golden_match_arms_and_comment_boundaries() {
    let source = include_str!("fixtures/format/match-arms.before.fe");
    let expected = include_str!("fixtures/format/match-arms.after.fe");
    assert_eq!(checked(source), expected);
    assert_eq!(checked(&source.replace('\n', "\r\n")), expected);
    assert!(expected.lines().all(|line| line.chars().count() <= 100));
}

#[test]
fn match_arm_width_counts_complete_result_and_comma_in_unicode_scalars() {
    for letter in ["a", "猫"] {
        let prefix = "        Choice::First => \"";
        let suffix = "\",";
        let count = 100 - prefix.chars().count() - suffix.chars().count();
        for extra in [0, 1] {
            let literal = letter.repeat(count + extra);
            let output = checked(&format!(
                "#fn f:(){{#match value{{Choice::First=>\"{literal}\",_=>other,}}}}"
            ));
            if extra == 0 {
                assert!(
                    output.contains(&format!("{prefix}{literal}{suffix}")),
                    "{output}"
                );
                assert!(output.lines().any(|line| line.chars().count() == 100));
            } else {
                assert!(
                    output.contains(&format!("Choice::First =>\n            \"{literal}\",")),
                    "{output}"
                );
            }
            assert!(
                output.lines().all(|line| line.chars().count() <= 100),
                "{output}"
            );
        }
    }
}

#[test]
fn match_arms_keep_comments_patterns_and_nested_expression_boundaries() {
    for pattern in [
        "_",
        "(first, second)",
        "Choice::Case first second",
        "Record { field = value }",
        "Choice::Case[T] value",
    ] {
        for result in [
            "()",
            "(first, second)",
            "{#let value=first;value}",
            "#if condition{first}#else{second}",
            "#match other{A=>first,_=>second,}",
            "#loop (state:T=initial){#break state;}",
            "(parameter:T)->Result",
            "#forall t:Type[0], Relation t",
        ] {
            for comment in [
                "/* arrow 猫 */",
                "/* arrow 猫 */\n",
                "// arrow 猫\n",
                "\n/* standalone */\n",
                "/* multi\n line */",
            ] {
                let source = format!(
                    "#fn f:(){{#match value{{{pattern} #if predicate first second=>{comment}{result},_=>fallback,}}}}"
                );
                checked(&source);
            }
        }
    }
    // Block results need no comma; their following arm still starts a line.
    let output = checked("#fn f:(){#match value{A=>{#return ();} B=>{#return ();}}}");
    assert!(output.contains("\n        B =>\n"), "{output}");
}

#[test]
fn standalone_list_comments_force_nested_layout_without_changing_inline_comments() {
    for source in [
        "#type_alias T=Family[\n/* parameter */\nFirst -> Second];",
        "#type_alias T=(First,\n/* field */\nSecond);",
        "#type_alias T=(First /* trailing */\n);",
        "#type_alias T=Family[First /* trailing */\n];",
    ] {
        let output = checked(source);
        assert!(output.contains("\n    "), "{output}");
    }
    assert_eq!(
        checked("#type_alias T=(First,/* inline */Second);"),
        "#type_alias T = (First, /* inline */ Second);\n"
    );
    assert_eq!(
        checked(include_str!("fixtures/format/commented-tuples.before.fe")),
        include_str!("fixtures/format/commented-tuples.after.fe")
    );

    // With eight spaces of list indent, the comment plus the literal
    // spans 100 or 101 scalars. The latter wraps at the same list indent.
    for ch in ['a', '猫'] {
        let fitting = format!("\"{}\"", ch.to_string().repeat(76));
        let overflowing = format!("\"{}\"", ch.to_string().repeat(77));
        for (element, separator) in [(fitting, " "), (overflowing, "\n        ")] {
            let source = format!("#type_alias T=Family[\n/* element */ {element}];");
            let expected = format!(
                "#type_alias T = Family\n    [\n        /* element */{separator}{element}\n    ];\n"
            );
            assert_eq!(checked(&source), expected);
        }
    }
}

#[test]
fn match_arrow_comment_newline_is_a_result_boundary_even_for_short_arms() {
    assert_eq!(
        checked("#fn f:(){#match value{A=>/* attached */\nshort,_=>other,}}"),
        "#fn f : () {\n    #match value {\n        A => /* attached */\n            short,\n        _ => other,\n    }\n}\n"
    );
}

#[test]
fn arrow_and_forall_comment_lines_keep_body_continuation_indent() {
    for (separator, source_prefix, expected_prefix) in [
        ("->", "#type_alias F=A", "#type_alias F = A ->"),
        (
            ",",
            "#type_alias F=#forall t:Type[0]",
            "#type_alias F = #forall t : Type[0],",
        ),
    ] {
        for (comment, expected) in [
            ("// body\n", " // body\n    B"),
            ("/* attached */\n", " /* attached */\n    B"),
            ("\n/* standalone */\n", "\n    /* standalone */\n    B"),
            ("/* inline */", " /* inline */ B"),
        ] {
            assert_eq!(
                checked(&format!("{source_prefix} {separator}{comment}B;")),
                format!("{expected_prefix}{expected};\n")
            );
        }
    }
}

#[test]
fn struct_field_values_own_continuation_indent() {
    let output = checked(
        "#fn f:(){Record { short=1i32, nested=Other { x=2i32, }, long=build_record first_argument_with_descriptive_name second_argument_with_descriptive_name third_argument_with_descriptive_name, }}",
    );
    assert!(
        output.contains("nested =\n            Other {\n                x = 2i32,\n            },"),
        "{output}"
    );
    assert!(
        output.contains(
            "long =\n            build_record\n                first_argument_with_descriptive_name"
        ),
        "{output}"
    );
}

#[test]
fn golden_struct_fields_and_comment_boundaries() {
    let source = include_str!("fixtures/format/struct-fields.before.fe");
    let expected = include_str!("fixtures/format/struct-fields.after.fe");
    assert_eq!(checked(source), expected);
    assert_eq!(checked(&source.replace('\n', "\r\n")), expected);
}

#[test]
fn struct_field_width_reserves_comma_and_counts_unicode_scalars() {
    for scalar in ["a", "猫"] {
        for (count, comma, fits) in [
            (81, ",", true),
            (82, ",", false),
            (82, "", true),
            (83, "", false),
        ] {
            let literal = format!("\"{}\"", scalar.repeat(count));
            let output = checked(&format!("#fn width:(){{Record{{value={literal}{comma}}}}}"));
            let expected = if fits {
                format!("        value = {literal}{comma}\n")
            } else {
                format!("        value =\n            {literal}{comma}\n")
            };
            assert!(output.contains(&expected), "{output}");
            assert!(
                output.lines().all(|line| line.chars().count() <= 100),
                "{output}"
            );
        }
    }
    // Keep ordinary declaration fields and let values on their existing path.
    assert_eq!(
        checked("#struct R:Type[0]{value:i32,} #fn f:(){#let value=1i32;R{value=value,}}"),
        "#struct R : Type[0] {\n    value : i32,\n}\n#fn f : () {\n    #let value = 1i32;\n    R {\n        value = value,\n    }\n}\n"
    );
}

#[test]
fn struct_equals_comments_keep_attachment_and_value_indent() {
    for separator in [
        "// attached\n",
        "/* inline */\n",
        "\n/* standalone */ ",
        "\n// standalone\n",
    ] {
        let output = checked(&format!(
            "#fn f:(){{Record{{value={separator}result,next=(),}}}}"
        ));
        assert!(output.contains("result,\n        next = (),"), "{output}");
        if separator.starts_with('\n') {
            assert!(output.contains("value =\n            /"), "{output}");
        } else {
            assert!(output.contains("value = /"), "{output}");
        }
    }
    let output = checked("#fn f:(){Record{value=/* inline */ result,next=(),}}");
    assert!(output.contains("value = /* inline */ result,"), "{output}");
}

#[test]
fn struct_fields_are_indexed_in_nested_declaration_and_type_positions() {
    let literal = "Record { value = Other { nested = () }, callback = #forall p : Prop, p -> p, next = short -> short, }";
    for source in [
        format!("#type_alias Alias = {literal};"),
        format!("#fn f[{literal}] : () {{ () }}"),
        format!("#theorem witness : ({literal}) {{ proof }}"),
        format!("#struct S : Type[0] {{ field : {literal}, }}"),
        format!("#trait T : Type[0] {{ method : {literal}, }}"),
        format!("#type T : Type[0] {{ constructor : {literal}, }}"),
        format!("#prop P : Prop {{ constructor : {literal}, }}"),
        format!("#impl (t : {literal}) : Trait Target {{ #fn f : () {{ () }} }}"),
        format!("#fn f : () {{ #let value : {literal} = (); () }}"),
        format!("#fn f : () {{ #loop (state : {literal} = ()) {{ #break (); }} }}"),
        format!("#fn f : () {{ #match input {{ _ #if predicate ({literal}) => (), }} }}"),
    ] {
        let output = checked(&source);
        assert!(output.contains("value =\n"), "{output}");
        assert!(
            output.contains("callback = #forall p : Prop, p -> p,"),
            "{output}"
        );
        assert!(output.contains("next = short -> short,"), "{output}");
    }
}

#[test]
fn struct_field_boundary_comments_preserve_opaque_bytes_and_independent_values() {
    for value in [
        "#forall p : Prop, p -> p",
        "first -> second -> result",
        "{ #let local = first; local }",
        "#if condition { first } #else { second }",
        "#match selected { First => first, _ => second, }",
        "#loop (state : Type[0] = initial) { #break state; }",
        "Other { nested = value, }",
    ] {
        for (before_equals, after_equals, after_value) in [
            ("/* label = , */", "/* inline */", "/* tail */"),
            (
                "/* label\r\n  bytes */",
                "// attached\r\n",
                "\n/* before comma */",
            ),
            ("", "/* attached */\n// standalone\n", "// value tail\n"),
        ] {
            let source = format!(
                "#fn f:(){{Record{{first {before_equals} ={after_equals}{value}{after_value},next=short -> short,}}}}"
            );
            let output = checked(&source);
            assert!(output.contains("next = short -> short,"), "{output}");
            assert!(
                output
                    .lines()
                    .any(|line| line.trim_start() == "first"
                        || line.trim_start().starts_with("first ")),
                "{output}"
            );
        }
    }
}

#[test]
fn inline_comments_after_braces_keep_punctuation_and_else_connected() {
    let output = checked(
        "#fn f:(){#let chosen=#if condition{first}/* between */#else{second};#let field={#let record=Record{value=chosen};record}/* postfix */.value;chosen}",
    );
    assert!(
        output.contains("#if condition { first } /* between */ #else { second };"),
        "{output}"
    );
    assert!(output.contains("} /* postfix */.value;"), "{output}");
    assert!(
        !output
            .lines()
            .any(|line| line.trim_start() == "," || line.trim_start() == ";"),
        "{output}"
    );
}

#[test]
fn golden_if_branches_keep_their_indent_after_comments() {
    assert_eq!(
        checked(include_str!("fixtures/format/if-branches.before.fe")),
        include_str!("fixtures/format/if-branches.after.fe")
    );
}

#[test]
fn if_branch_wrap_counts_unicode_scalars_in_inline_comments() {
    for condition_width in [53, 54] {
        let condition = "a".repeat(condition_width);
        let source =
            format!("#fn f:(){{#let x=#if {condition} {{b}} /* 注 */ /* two */ #else {{x}}; x}}");
        let output = checked(&source);
        let prefix = format!("    #let x = #if {condition} {{ b }} /* 注 */ /* two */");
        let inline_header = format!("{prefix} #else");
        match inline_header.chars().count() {
            100 => assert!(
                output.contains(&format!("{inline_header} {{\n")),
                "{output}"
            ),
            101 => assert!(
                output.contains(&format!("{prefix}\n    #else {{ x }};")),
                "{output}"
            ),
            width => panic!("unexpected test header width {width}"),
        }
    }
}

#[test]
fn golden_comment_width_breaks_match_explicit_line_breaks() {
    let source = include_str!("fixtures/format/comment-wrap.before.fe");
    let expected = include_str!("fixtures/format/comment-wrap.after.fe");
    assert_eq!(checked(source), expected);
    let explicit = source
        .replace("keyword */ condition", "keyword */\ncondition")
        .replace("detail */ #if", "detail */\n#if")
        .replace("state 猫 */ initial", "state 猫 */\ninitial")
        .replace("break 猫 */ value", "break 猫 */\nvalue")
        .replace("indentation 猫 */ result", "indentation 猫 */\nresult")
        .replace("header 猫 */ (Family", "header 猫 */\n(Family");
    assert_eq!(checked(&explicit), expected);
}

#[test]
fn comment_width_breaks_resume_at_the_syntax_indent() {
    for (prefix, value, suffix, indent) in [
        ("#if", "condition", " {one} #else {two}", "    "),
        ("Input ->", "Target", "", "        "),
        ("#forall a : Type,", "Target", "", "        "),
    ] {
        let comment_width = 100 - format!("    {prefix} /*  */ {value}").chars().count();
        let comment = "猫".repeat(comment_width);
        let source = format!("#fn f:(){{#let x=(); {prefix} /* {comment} */ {value}{suffix}}}");
        let output = checked(&source);
        assert!(
            output.contains(&format!("\n    {prefix} /* {comment} */ {value}")),
            "{output}"
        );

        let comment = "猫".repeat(comment_width + 1);
        let source = format!("#fn f:(){{#let x=(); {prefix} /* {comment} */ {value}{suffix}}}");
        let output = checked(&source);
        assert!(
            output.contains(&format!("\n    {prefix} /* {comment} */\n{indent}{value}")),
            "{output}"
        );
    }
}
