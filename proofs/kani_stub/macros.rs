//! Attribute macros of the type-checking Kani stub. Each leaves its item in
//! place for rustc to check; a stubbing attribute also makes rustc resolve both
//! functions and require one signature, as Kani does.

extern crate proc_macro;
use proc_macro::{Delimiter, Group, TokenStream, TokenTree};

#[proc_macro_attribute]
pub fn proof(_: TokenStream, harness: TokenStream) -> TokenStream {
    harness
}

#[proc_macro_attribute]
pub fn should_panic(_: TokenStream, harness: TokenStream) -> TokenStream {
    harness
}

#[proc_macro_attribute]
pub fn unwind(bound: TokenStream, harness: TokenStream) -> TokenStream {
    let check = format!("const _: u32 = {bound};");
    [harness, parse(&check)].into_iter().collect()
}

#[proc_macro_attribute]
pub fn stub(functions: TokenStream, harness: TokenStream) -> TokenStream {
    [harness, same_signature(functions)].into_iter().collect()
}

#[proc_macro_attribute]
pub fn use_stub_set(set: TokenStream, harness: TokenStream) -> TokenStream {
    let check = format!("const _: () = {set};");
    [harness, parse(&check)].into_iter().collect()
}

/// `stub_set!(name, stub(original, replacement), use_stub_set(other), ...)`
#[proc_macro]
pub fn stub_set(input: TokenStream) -> TokenStream {
    let mut tokens = input.into_iter();
    let name = tokens.next().expect("a stub set has a name");
    let mut checks = TokenStream::new();
    let mut kind = String::new();
    for token in tokens {
        match token {
            TokenTree::Ident(word) => kind = word.to_string(),
            TokenTree::Group(group) => checks.extend(match kind.as_str() {
                "stub" => same_signature(group.stream()),
                "use_stub_set" => parse(&format!("const _: () = {group};")),
                _ => panic!("unknown stub set entry `{kind}`"),
            }),
            _ => {}
        }
    }
    let body = Group::new(Delimiter::Brace, checks);
    parse(&format!(
        "#[allow(non_upper_case_globals)] const {name}: () = {body};"
    ))
}

#[proc_macro_derive(Arbitrary)]
pub fn arbitrary(item: TokenStream) -> TokenStream {
    let mut tokens = item.into_iter();
    tokens
        .find(|token| matches!(token.to_string().as_str(), "enum" | "struct"))
        .expect("an enum or struct");
    let name = tokens.next().expect("a type name");
    parse(&format!(
        "impl ::kani::Arbitrary for {name} {{ fn any() -> Self {{ loop {{}} }} }}"
    ))
}

/// Two functions of one signature unify to one function pointer type. Kani's
/// panic hook is unstable to name, and belongs to the toolchain rather than a
/// host, so only its replacement is resolved.
fn same_signature(functions: TokenStream) -> TokenStream {
    let text = functions.to_string();
    let (original, replacement) = text.split_once(',').expect("two functions");
    let original = if original.starts_with("core") {
        replacement
    } else {
        original
    };
    parse(&format!(
        "const _: () = {{ fn check() {{ let _ = [{original}, {replacement}]; }} }};"
    ))
}

fn parse(text: &str) -> TokenStream {
    text.parse().expect("well-formed check")
}
