//! Compile one file the way an app does, and report how long it took:
//! `compile <hew_runtime.wasm> <file.hew> <out.wasm> [repeat]`.

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let [runtime, source, output, rest @ ..] = args.as_slice() else {
        return Err("usage: compile <hew_runtime.wasm> <file.hew> <out.wasm> [repeat]".into());
    };
    let repeat = rest.first().map_or(Ok(1), |count| count.parse())?;
    let started = std::time::Instant::now();
    let compiler = hew_embed::Compiler::new(&std::fs::read(runtime)?, &std::env::temp_dir())?;
    println!("prepare {:.1?}", started.elapsed());
    let project = serde_json::json!({
        "entry": "main.hew",
        "files": [{ "path": "main.hew", "source": std::fs::read_to_string(source)? }],
    })
    .to_string();
    for _ in 0..repeat {
        let started = std::time::Instant::now();
        let compiled = compiler.compile(&project)?;
        println!("compile {:.1?}", started.elapsed());
        println!("{}", serde_json::to_string(&compiled.diagnostics)?);
        if let Some(module) = compiled.module {
            println!("{} bytes", module.len());
            std::fs::write(output, module)?;
        }
    }
    Ok(())
}
