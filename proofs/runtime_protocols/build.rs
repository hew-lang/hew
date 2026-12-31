fn main() {
    println!("cargo:rustc-check-cfg=cfg(hew_protocol_host)");
    println!("cargo:rustc-cfg=hew_protocol_host");
}
