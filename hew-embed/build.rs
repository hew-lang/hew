//! With the `lld` feature, compile the linker shim and link LLD's wasm driver.

#[cfg(feature = "lld")]
#[path = "../hew-codegen-rs/llvm_flags.rs"]
mod llvm_flags;

#[cfg(not(feature = "lld"))]
fn main() {}

#[cfg(feature = "lld")]
fn main() {
    println!("cargo:rerun-if-changed=src/lld_shim.cpp");
    println!("cargo:rerun-if-env-changed=HEW_LLD_PREFIX");
    let lld = std::path::PathBuf::from(std::env::var_os("HEW_LLD_PREFIX").expect(
        "the `lld` feature needs HEW_LLD_PREFIX, an LLD install (or build) \
         made with the same LLVM that hew-codegen-rs links",
    ));
    let config = std::env::var("DEP_HEW_LLVM_CONFIG_PATH")
        .expect("hew-codegen-rs reports the llvm-config it used");
    let query = |arg: &str| {
        let output = std::process::Command::new(&config)
            .arg(arg)
            .output()
            .unwrap_or_else(|error| panic!("failed to run {config}: {error}"));
        assert!(output.status.success(), "{config} {arg} failed");
        String::from_utf8(output.stdout)
            .expect("llvm-config output must be UTF-8")
            .trim()
            .to_owned()
    };
    let include = query("--includedir");
    let flags = llvm_flags::cxx_flags(&query("--cxxflags"), &include)
        .expect("cannot parse llvm-config C++ flags");
    cc::Build::new()
        .cpp(true)
        .file("src/lld_shim.cpp")
        .include(lld.join("include"))
        .include(include)
        .flags(flags)
        .std("c++17")
        .warnings(false)
        .compile("hew_lld_shim");
    println!(
        "cargo:rustc-link-search=native={}",
        lld.join("lib").display()
    );
    println!("cargo:rustc-link-lib=static=lldWasm");
    println!("cargo:rustc-link-lib=static=lldCommon");
}
