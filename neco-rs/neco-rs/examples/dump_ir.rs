//! Opt-in source/IR investigation, separate from normal compilation output.
fn main() -> Result<(), Box<dyn std::error::Error>> {
    let mut origins = false;
    let mut input = None;
    for arg in std::env::args().skip(1) {
        if arg == "--origins" && !origins {
            origins = true;
        } else if !arg.starts_with('-') && input.is_none() {
            input = Some(arg);
        } else {
            return Err("usage: dump_ir [--origins] <package-root>".into());
        }
    }
    let input = input.ok_or("usage: dump_ir [--origins] <package-root>")?;
    print!(
        "{}",
        neco_rs::dump_path_core_ir(std::path::Path::new(&input), origins)?
    );
    Ok(())
}
