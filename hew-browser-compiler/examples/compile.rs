//! Compile one source or a batch of input/output pairs using the same runtime.
use hew_browser_compiler::Compiler;
use std::fs;
fn main() -> Result<(), Box<dyn std::error::Error>> {
    let mut args = std::env::args_os().skip(1);
    let c = Compiler::new(&fs::read(args.next().ok_or("expected runtime")?)?)?;
    let mut failed = false;
    while let Some(path) = args.next() {
        let out = args.next().ok_or("expected output path")?;
        let result = c.compile(&fs::read_to_string(&path)?);
        for diagnostic in result.diagnostics {
            eprintln!("{}: {}", diagnostic.severity, diagnostic.message);
        }
        if let Some(bytes) = result.bytes {
            fs::write(out, bytes)?;
        } else {
            failed = true;
        }
    }
    if failed {
        return Err("compilation failed".into());
    }
    Ok(())
}
