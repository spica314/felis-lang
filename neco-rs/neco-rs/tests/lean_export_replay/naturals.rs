use super::*;

#[test]
fn natural_subtraction_requires_the_checked_predecessor_equations() {
    let input = include_str!("../fixtures/lean-export/nat-sub.ndjson");
    let checked = check_export(input.as_bytes()).unwrap();
    assert_eq!(checked[checked.len() - 2].name, "largeNatSub");
    assert_eq!(checked.last().unwrap().name, "truncatedNatSub");

    let small = input
        .replace(r#""natVal":"40000""#, r#""natVal":"40""#)
        .replace(r#""natVal":"12345""#, r#""natVal":"13""#)
        .replace(r#""natVal":"27655""#, r#""natVal":"27""#);
    assert!(check_export(small.as_bytes()).is_ok());
    let forged = small.replace(
        r#"{"ie":345,"lam":{"binderInfo":"default","body":344,"name":129,"type":46}}"#,
        r#"{"ie":345,"lam":{"binderInfo":"default","body":1,"name":129,"type":46}}"#,
    );
    assert_ne!(forged, small);
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(
        error
            .message
            .contains("largeNatSub: logical term type mismatch"),
        "{error}"
    );
}

#[test]
fn natural_comparison_uses_only_validated_equations() {
    let input = include_str!("../fixtures/lean-export/nat-ble.ndjson");
    assert_eq!(
        check_export(input.as_bytes()).unwrap().last().unwrap().name,
        "bleBig"
    );

    let forged = input.replace(
        r#"{"ie":314,"lam":{"binderInfo":"default","body":313,"name":86,"type":60}}"#,
        r#"{"ie":314,"lam":{"binderInfo":"default","body":45,"name":86,"type":60}}"#,
    );
    assert_ne!(forged, input);
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(
        error.message.contains("bleBig: logical term type mismatch"),
        "{error}"
    );

    let false_inequality = input.replace(r#""natVal":"4294967296""#, r#""natVal":"1114112""#);
    assert_ne!(false_inequality, input);
    let error = check_export(false_inequality.as_bytes()).unwrap_err();
    assert!(
        error.message.contains("bleBig: logical term type mismatch"),
        "{error}"
    );
}

#[test]
fn natural_equality_uses_only_validated_equations() {
    let input = include_str!("../fixtures/lean-export/nat-beq.ndjson");
    let checked = check_export(input.as_bytes()).unwrap();
    assert!(
        checked
            .iter()
            .any(|declaration| declaration.name == "beqBigTrue")
    );
    assert_eq!(checked.last().unwrap().name, "beqBigFalse");

    let forged = input.replace(
        r#"{"ie":335,"lam":{"binderInfo":"default","body":334,"name":91,"type":60}}"#,
        r#"{"ie":335,"lam":{"binderInfo":"default","body":45,"name":91,"type":60}}"#,
    );
    assert_ne!(forged, input);
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(
        error
            .message
            .contains("beqBigTrue: logical term type mismatch"),
        "{error}"
    );
}

#[test]
fn natural_power_computes_with_validated_addition_and_multiplication() {
    let input = include_str!("../fixtures/lean-export/nat-arithmetic.ndjson");
    let checked = check_export(input.as_bytes()).unwrap();
    assert_eq!(checked.last().unwrap().name, "powBig");
    let forged = input.replace(r#""natVal":"4294967296""#, r#""natVal":"4294967295""#);
    assert_ne!(input, forged);
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(
        error.message.contains("powBig: logical term type mismatch"),
        "{error}"
    );
}

#[test]
fn validated_natural_powers_exceed_the_machine_word_range() {
    let prefix = include_str!("../fixtures/lean-export/nat-arithmetic.ndjson");
    // Use the fixture's validated Nat.pow and its instances of Eq and Eq.refl at Nat.
    let proof = r#"
{"ie":457,"const":{"name":58,"us":[]}}
{"ie":458,"natVal":"2"}
{"ie":459,"natVal":"128"}
{"ie":460,"app":{"fn":457,"arg":458}}
{"ie":461,"app":{"fn":460,"arg":459}}
{"ie":462,"natVal":"340282366920938463463374607431768211456"}
{"ie":463,"app":{"fn":436,"arg":461}}
{"ie":464,"app":{"fn":463,"arg":462}}
{"ie":465,"app":{"fn":455,"arg":462}}
{"in":138,"str":{"pre":0,"str":"beyondMachineWord"}}
{"thm":{"all":[138],"levelParams":[],"name":138,"type":464,"value":465}}
"#;
    let input = format!("{prefix}{}", proof.trim_start());
    let declarations = check_export(input.as_bytes()).unwrap();
    assert_eq!(declarations.last().unwrap().name, "beyondMachineWord");
    let forged = input.replace(
        "340282366920938463463374607431768211456",
        "340282366920938463463374607431768211457",
    );
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(
        error
            .message
            .contains("beyondMachineWord: logical term type mismatch"),
        "{error}"
    );
}

#[test]
fn natural_division_and_remainder_use_validated_fuel_equations() {
    let export = include_str!("../fixtures/lean-export/nat-divmod.ndjson");
    let checked = check_export(export.as_bytes()).unwrap();
    for name in [
        "largeDiv",
        "largeMod",
        "smallDividendDiv",
        "smallDividendMod",
        "zeroDivisorDiv",
        "zeroDivisorMod",
        "oneDivisorDiv",
        "oneDivisorMod",
    ] {
        assert!(
            checked.iter().any(|declaration| declaration.name == name),
            "{name}"
        );
    }

    // Give the checked declaration named Nat.div the body of spoofDivBody.
    const DIV_BODY: &str = r#""type":36,"value":4416"#;
    const SPOOF_BODY: &str = r#""type":36,"value":38"#;
    const HONEST_DIV: &str =
        r#"{"thm":{"all":[959],"levelParams":[],"name":959,"type":4433,"value":4434}}"#;
    const SPOOF_RESULT: &str = r#"{"thm":{"all":[960]"#;
    let forged = prefix_through(export, HONEST_DIV).replacen(DIV_BODY, SPOOF_BODY, 1);
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(
        error
            .message
            .contains("honestDiv: logical term type mismatch"),
        "{error}"
    );

    let forged_remainder = prefix_through(export, r#"{"thm":{"all":[1009]"#).replacen(
        r#""type":36,"value":4582"#,
        SPOOF_BODY,
        1,
    );
    let error = check_export(forged_remainder.as_bytes()).unwrap_err();
    assert!(
        error
            .message
            .contains("largeMod: logical term type mismatch"),
        "{error}"
    );

    let ordinary = prefix_through(export, SPOOF_RESULT)
        .replacen(DIV_BODY, SPOOF_BODY, 1)
        .replace(&format!("{HONEST_DIV}\n"), "")
        .replace(
            r#"{"const":{"name":12,"us":[]},"ie":4435}"#,
            r#"{"const":{"name":585,"us":[]},"ie":4435}"#,
        );
    let checked = check_export(ordinary.as_bytes()).unwrap();
    assert_eq!(checked.last().unwrap().name, "spoofDivResult");
}

#[test]
fn evaluated_natural_program_uses_its_checked_definition() {
    use neco_rs::proofs::lean_export::{LeanReplayOptions, check_export_with_diagnostics};

    let prefix = include_str!("../fixtures/lean-export/nat-arithmetic.ndjson");
    // Reuse Nat, Nat -> Nat -> Nat, Eq Nat, and Eq.refl Nat from the fixture.
    // This definition returns its first argument, including when the second is 3.
    let program = r#"
{"in":138,"str":{"pre":15,"str":"modCore"}}
{"ie":457,"lam":{"binderInfo":"default","body":2,"name":8,"type":43}}
{"ie":458,"lam":{"binderInfo":"default","body":457,"name":4,"type":43}}
{"def":{"all":[138],"hints":{"regular":1},"levelParams":[],"name":138,"safety":"safe","type":355,"value":458}}
{"ie":459,"const":{"name":138,"us":[]}}
{"ie":460,"natVal":"18480"}
{"ie":461,"natVal":"3"}
{"ie":462,"app":{"fn":459,"arg":460}}
{"ie":463,"app":{"fn":462,"arg":461}}
{"ie":464,"app":{"fn":436,"arg":463}}
{"ie":465,"app":{"fn":464,"arg":460}}
{"ie":466,"app":{"fn":455,"arg":460}}
{"in":139,"str":{"pre":0,"str":"programResult"}}
{"thm":{"all":[139],"levelParams":[],"name":139,"type":465,"value":466}}
{"in":140,"str":{"pre":0,"str":"programResultAgain"}}
{"thm":{"all":[140],"levelParams":[],"name":140,"type":465,"value":466}}
"#;
    let input = format!("{prefix}{}", program.trim_start());
    let mut program_steps = 0;
    let mut cached_calls = 0;
    let declarations = check_export_with_diagnostics(
        input.as_bytes(),
        &[],
        LeanReplayOptions::default(),
        |progress, diagnostics| {
            if progress
                .declarations
                .iter()
                .any(|d| d.name == "programResult")
            {
                program_steps = diagnostics.cache.natural_program_steps;
                assert!(progress.checking_steps >= program_steps);
            }
            if progress
                .declarations
                .iter()
                .any(|d| d.name == "programResultAgain")
            {
                cached_calls = diagnostics.cache.natural_program_hits;
                assert_eq!(diagnostics.cache.natural_program_steps, 0);
            }
        },
    )
    .unwrap();
    assert_eq!(declarations.last().unwrap().name, "programResultAgain");
    assert!(program_steps > 0);
    assert!(cached_calls > 0);

    // A modulus of zero for this input would be the numerical remainder,
    // yet the checked implementation deliberately returns 18,480.
    let forged = input
        .replace(
            r#""ie":465,"app":{"fn":464,"arg":460}"#,
            r#""ie":465,"app":{"fn":464,"arg":262}"#,
        )
        .replace(
            r#""ie":466,"app":{"fn":455,"arg":460}"#,
            r#""ie":466,"app":{"fn":455,"arg":262}"#,
        );
    assert_ne!(forged, input);
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(
        error
            .message
            .contains("programResult: logical term type mismatch"),
        "{error}"
    );
}

#[test]
fn nested_natural_additions_share_one_probe_budget() {
    use neco_rs::proofs::lean_export::{LeanReplayOptions, check_export_with_options};
    use std::{fmt::Write, num::NonZeroUsize};

    fn push(input: &mut String, next: &mut usize, fields: std::fmt::Arguments<'_>) -> usize {
        let id = *next;
        *next += 1;
        writeln!(input, r#"{{"ie":{id},{fields}}}"#).unwrap();
        id
    }

    fn apply(input: &mut String, next: &mut usize, function: usize, argument: usize) -> usize {
        push(
            input,
            next,
            format_args!(r#""app":{{"fn":{function},"arg":{argument}}}"#),
        )
    }

    let mut input = include_str!("../fixtures/lean-export/nat-arithmetic.ndjson").to_owned();
    let mut next = 457;
    let zero = push(&mut input, &mut next, format_args!(r#""natVal":"0""#));
    let one = push(&mut input, &mut next, format_args!(r#""natVal":"1""#));
    let expected = push(&mut input, &mut next, format_args!(r#""natVal":"80""#));
    // The fixture already exports Nat.add, Eq Nat, and Eq.refl Nat.
    let add_one = apply(&mut input, &mut next, 372, one);
    let mut sum = zero;
    for _ in 0..80 {
        sum = apply(&mut input, &mut next, add_one, sum);
    }
    let equality = apply(&mut input, &mut next, 436, sum);
    let expected_type = apply(&mut input, &mut next, equality, expected);
    let value = apply(&mut input, &mut next, 455, expected);
    input.push_str(r#"{"in":138,"str":{"pre":0,"str":"nestedAdd"}}"#);
    input.push('\n');
    writeln!(
        input,
        r#"{{"thm":{{"all":[138],"levelParams":[],"name":138,"type":{expected_type},"value":{value}}}}}"#,
    )
    .unwrap();
    let mut steps = 0;
    let declarations = check_export_with_options(
        input.as_bytes(),
        &[],
        LeanReplayOptions {
            checking_steps: NonZeroUsize::new(16_384),
            theorem_occurrences: None,
        },
        |progress| steps = progress.checking_steps,
    )
    .unwrap();
    assert_eq!(declarations.last().unwrap().name, "nestedAdd");
    assert!(
        steps < 1_500,
        "{steps} checking steps for nested natural addition"
    );
}
