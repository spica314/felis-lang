use neco_rs::proofs::lean_export::{LeanAxiom, check_export_parallel, check_export_parallel_with_staged_theorem_types};
use std::{env, error::Error, fs::File, io::BufReader, num::NonZeroUsize};

fn main() -> Result<(), Box<dyn Error>> {
    let usage = "usage: lean_export_check FILE [--workers COUNT] [--stage-theorem-types] [--standard-axioms]";
    let mut args = env::args().skip(1);
    let file = args.next().ok_or(usage)?;
    let mut workers = None;
    let mut standard_axioms = false;
    let mut stage_theorem_types = false;
    while let Some(argument) = args.next() {
        match argument.as_str() {
            "--workers" if workers.is_none() => {
                workers = Some(args.next().ok_or(usage)?.parse::<NonZeroUsize>()?);
            }
            "--standard-axioms" if !standard_axioms => standard_axioms = true,
            "--stage-theorem-types" if !stage_theorem_types => stage_theorem_types = true,
            _ => return Err(usage.into()),
        }
    }
    let axioms: &[_] = if standard_axioms {
        &[LeanAxiom::Propext, LeanAxiom::QuotSound, LeanAxiom::ClassicalChoice]
    } else {
        &[]
    };
    let workers = workers.unwrap_or(NonZeroUsize::MIN);
    let input = BufReader::new(File::open(file)?);
    let checked = if stage_theorem_types {
        check_export_parallel_with_staged_theorem_types(input, axioms, workers)
    } else {
        check_export_parallel(input, axioms, workers)
    }?;
    println!("checked_names={}", checked.len());
    Ok(())
}
