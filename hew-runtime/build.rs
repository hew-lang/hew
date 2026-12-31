#[path = "../hew-cabi/src/stack_switch.rs"]
mod stack_switch;

fn main() {
    println!("cargo:rustc-check-cfg=cfg(hew_fault_loom)");
    println!("cargo:rustc-check-cfg=cfg(kani)");
    println!("cargo:rustc-check-cfg=cfg(hew_protocol_host)");
    println!("cargo:rustc-check-cfg=cfg(hew_sanitized)");
    // Sanitizer builds must see every frame release reach the allocator, so
    // the frame cache stays out of their way.
    println!("cargo:rustc-check-cfg=cfg(hew_asan)");
    println!("cargo:rustc-check-cfg=cfg(hew_tsan)");
    // Targets with a stack-switch routine run turns on pooled stacks, and
    // only they compile the switch and its stack bookkeeping. Miri cannot
    // run the routine's assembly.
    println!("cargo:rustc-check-cfg=cfg(hew_stack_switch)");
    let target = std::env::var("TARGET").expect("Cargo supplies the target triple");
    if stack_switch::stackful_polls(&target) && std::env::var_os("CARGO_CFG_MIRI").is_none() {
        println!("cargo:rustc-cfg=hew_stack_switch");
    }
    if let Ok(sanitizers) = std::env::var("CARGO_CFG_SANITIZE") {
        println!("cargo:rustc-cfg=hew_sanitized");
        // Pooled stacks announce each switch to the sanitizer in use.
        for sanitizer in sanitizers.split(',') {
            match sanitizer {
                "address" => println!("cargo:rustc-cfg=hew_asan"),
                "thread" => println!("cargo:rustc-cfg=hew_tsan"),
                _ => {}
            }
        }
    }
    println!("cargo:rerun-if-env-changed=LLVM_SYS_231_PREFIX");
    println!("cargo:rerun-if-changed=src/coro_llvm.cpp");
    // The coroutine builtins lower the indirect calls with LLVM's calling
    // convention. Prefer the compiler's configured LLVM installation.
    let msvc = std::env::var("CARGO_CFG_TARGET_ENV").is_ok_and(|target| target == "msvc");
    let compiler = if msvc { "clang-cl" } else { "clang" };
    let clang = discover_clang(compiler, msvc);
    cc::Build::new()
        .compiler(clang.clone())
        .cpp(true)
        .cpp_link_stdlib(None)
        .std("c++20")
        .file("src/coro_llvm.cpp")
        // A resume must be a tail jump in debug builds too, so that generated
        // code returns to the function that opened the turn.
        .opt_level(2)
        .flag(if msvc { "/EHsc" } else { "-fexceptions" })
        .compile("hew_coro_llvm");

    // The per-thread stack limit and poll state generated code reads on
    // function entry and safepoints. Share SAFEPOINT_BUDGET from hew-sir.
    let safepoint_budget = read_safepoint_budget("../hew-sir/src/lib.rs");
    println!("cargo:rustc-env=HEW_SAFEPOINT_BUDGET={safepoint_budget}");
    println!("cargo:rerun-if-changed=../hew-sir/src/lib.rs");
    println!("cargo:rerun-if-changed=src/stack_limit.c");
    cc::Build::new()
        .compiler(clang.clone())
        .define(
            "HEW_SAFEPOINT_BUDGET",
            safepoint_budget.to_string().as_str(),
        )
        .file("src/stack_limit.c")
        .compile("hew_stack_limit");

    // Weak references to the compiler's debug tables.
    println!("cargo:rerun-if-changed=src/debug_tables.c");
    let mut debug_tables = cc::Build::new();
    debug_tables
        .compiler(clang.clone())
        .file("src/debug_tables.c");
    if std::env::var_os("CARGO_CFG_WINDOWS").is_some() {
        // COFF archive processing can renumber symbols without rewriting
        // address-significance indices or retaining section leaders. Keep
        // this small fallback object intact through archive repackaging.
        debug_tables.flag("-fno-addrsig");
        if msvc {
            debug_tables.flags(["/Gy-", "/Gw-"]);
        } else {
            debug_tables.flags(["-fno-function-sections", "-fno-data-sections"]);
        }
    }
    debug_tables.compile("hew_debug_tables");

    // Build scripts run on the host, so use Cargo's target cfg env vars rather
    // than `#[cfg(unix)]`/`#[cfg(windows)]` to avoid leaking native link flags
    // into cross-target WASM test binaries.
    if std::env::var_os("CARGO_CFG_UNIX").is_some() {
        println!("cargo:rustc-link-lib=pthread");
        println!("cargo:rustc-link-lib=m");
    } else if std::env::var_os("CARGO_CFG_WINDOWS").is_some() {
        println!("cargo:rustc-link-lib=ws2_32");
        println!("cargo:rustc-link-lib=userenv");
    }
}

/// Read the single-source `SAFEPOINT_BUDGET` constant from `hew-sir/src/lib.rs`.
fn read_safepoint_budget(path: &str) -> u32 {
    let source = std::fs::read_to_string(path)
        .unwrap_or_else(|error| panic!("failed to read {path} for SAFEPOINT_BUDGET: {error}"));
    let mut found = None;
    for line in source.lines() {
        let trimmed = line.trim();
        let Some(rest) = trimmed.strip_prefix("pub const SAFEPOINT_BUDGET: u32 = ") else {
            continue;
        };
        let value = rest
            .strip_suffix(';')
            .unwrap_or_else(|| panic!("malformed SAFEPOINT_BUDGET line in {path}: {trimmed}"))
            .trim()
            .replace('_', "");
        let parsed: u32 = value.parse().unwrap_or_else(|error| {
            panic!("invalid SAFEPOINT_BUDGET `{value}` in {path}: {error}")
        });
        assert!(parsed > 0, "SAFEPOINT_BUDGET in {path} must be positive");
        assert!(
            found.replace(parsed).is_none(),
            "duplicate SAFEPOINT_BUDGET definition in {path}"
        );
    }
    found.unwrap_or_else(|| panic!("SAFEPOINT_BUDGET not found in {path}"))
}

/// Discover a clang executable matching LLVM 23 before falling back to bare `clang`.
fn discover_clang(compiler: &str, msvc: bool) -> std::path::PathBuf {
    let exe_name = if cfg!(windows) {
        format!("{compiler}.exe")
    } else {
        compiler.to_string()
    };
    if let Some(prefix) = std::env::var_os("LLVM_SYS_231_PREFIX") {
        return std::path::PathBuf::from(prefix).join("bin").join(&exe_name);
    }
    // Check llvm-config-23 (Debian/Ubuntu) and llvm-config23 (FreeBSD) --bindir,
    // matching llvm-sys's own versioned tool discovery.
    for tool in ["llvm-config-23", "llvm-config23"] {
        if let Ok(output) = std::process::Command::new(tool).arg("--bindir").output() {
            if output.status.success() {
                let bindir = String::from_utf8_lossy(&output.stdout).trim().to_string();
                if !bindir.is_empty() {
                    let candidate = std::path::PathBuf::from(bindir).join(&exe_name);
                    if candidate.is_file() {
                        return candidate;
                    }
                }
            }
        }
    }
    if !msvc {
        let versioned = if cfg!(windows) {
            "clang-23.exe"
        } else {
            "clang-23"
        };
        if let Some(path_var) = std::env::var_os("PATH") {
            for dir in std::env::split_paths(&path_var) {
                let candidate = dir.join(versioned);
                if candidate.is_file() {
                    return candidate;
                }
            }
        }
    }
    std::path::PathBuf::from(exe_name)
}
