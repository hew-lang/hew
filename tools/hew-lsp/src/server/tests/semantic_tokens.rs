use super::*;

fn semantic_token_data(source: &str, tokens: &[SemanticToken]) -> Vec<(String, u32, u32)> {
    let lo = compute_line_offsets(source);
    let mut line = 0u32;
    let mut col = 0u32;
    let mut data = Vec::new();
    for token in tokens {
        line += token.delta_line;
        if token.delta_line == 0 {
            col += token.delta_start;
        } else {
            col = token.delta_start;
        }
        let start = position_to_offset(source, &lo, Position::new(line, col));
        let end = position_to_offset(source, &lo, Position::new(line, col + token.length));
        data.push((
            source[start..end].to_string(),
            token.token_type,
            token.token_modifiers_bitset,
        ));
    }
    data
}

#[test]
fn semantic_tokens_for_let() {
    let source = "let x = 42;";
    let lo = compute_line_offsets(source);
    let analysis_tokens = hew_analysis::semantic_tokens::build_semantic_tokens(source);
    let tokens = analysis_tokens_to_lsp(source, &lo, &analysis_tokens)
        .expect("semantic token encoding should succeed");
    assert!(!tokens.is_empty());
    // First token should be `let` keyword
    assert_eq!(tokens[0].token_type, hew_analysis::token_types::KEYWORD);
    // Second token is `x` identifier — should have DECLARATION modifier (bit 0)
    assert_eq!(tokens[1].token_type, hew_analysis::token_types::VARIABLE);
    let decl = modifier_bit(&SemanticTokenModifier::DECLARATION);
    assert_eq!(
        tokens[1].token_modifiers_bitset & decl,
        decl,
        "x should be DECLARATION"
    );
}

#[test]
fn semantic_token_modifiers_const() {
    let source = "const Y = 1;";
    let lo = compute_line_offsets(source);
    let analysis_tokens = hew_analysis::semantic_tokens::build_semantic_tokens(source);
    let tokens = analysis_tokens_to_lsp(source, &lo, &analysis_tokens)
        .expect("semantic token encoding should succeed");
    let decl = modifier_bit(&SemanticTokenModifier::DECLARATION);
    let readonly = modifier_bit(&SemanticTokenModifier::READONLY);
    // Find the `const` keyword and the identifier after it.
    let const_tok = &tokens[0]; // `const`
    assert_eq!(const_tok.token_type, hew_analysis::token_types::KEYWORD);
    let y_tok = &tokens[1]; // `Y`
    assert_eq!(y_tok.token_type, hew_analysis::token_types::VARIABLE);
    assert_eq!(
        y_tok.token_modifiers_bitset & decl,
        decl,
        "Y should be DECLARATION"
    );
    assert_eq!(
        y_tok.token_modifiers_bitset & readonly,
        readonly,
        "Y should be READONLY"
    );
}

#[test]
fn semantic_tokens_include_bitwise_and_shift_operators() {
    let source = "fn main() { let a = 1; let b = 2; let x = ~a << b >> 1 & a | b ^ a; x <<= 1; x >>= 1; x &= 1; x |= 1; x ^= 1; }";
    let lo = compute_line_offsets(source);
    let analysis_tokens = hew_analysis::semantic_tokens::build_semantic_tokens(source);
    let tokens = analysis_tokens_to_lsp(source, &lo, &analysis_tokens)
        .expect("semantic token encoding should succeed");
    let operator_token_type = hew_analysis::token_types::OPERATOR;
    let token_data = semantic_token_data(source, &tokens);
    let operator_texts: Vec<String> = token_data
        .into_iter()
        .filter(|(_, token_type, _)| *token_type == operator_token_type)
        .map(|(text, _, _)| text)
        .collect();
    for op in [
        "~", "<<", ">>", "<<=", ">>=", "&=", "|=", "^=", "&", "|", "^",
    ] {
        assert!(
            operator_texts.iter().any(|text| text == op),
            "expected operator token '{op}', got {operator_texts:?}"
        );
    }
}

#[test]
fn semantic_tokens_mark_function_and_type_declarations() {
    let source = "type Point {\n    x: i32;\n}\n\ntrait Stream {\n    type Item;\n    fn next() -> i32;\n}\n\nfn calc(v: i32) -> i32 {\n    v\n}\n";
    let lo = compute_line_offsets(source);
    let analysis_tokens = hew_analysis::semantic_tokens::build_semantic_tokens(source);
    let tokens = analysis_tokens_to_lsp(source, &lo, &analysis_tokens)
        .expect("semantic token encoding should succeed");
    let token_data = semantic_token_data(source, &tokens);
    let function_token_type = hew_analysis::token_types::FUNCTION;
    let type_token_type = hew_analysis::token_types::TYPE;
    let decl = modifier_bit(&SemanticTokenModifier::DECLARATION);

    assert!(
        token_data
            .iter()
            .any(|(text, token_type, modifiers)| text == "calc"
                && *token_type == function_token_type
                && (modifiers & decl) == decl),
        "expected function declaration token for calc"
    );
    assert!(
        token_data
            .iter()
            .any(|(text, token_type, _)| text == "next" && *token_type == function_token_type),
        "expected function token for trait method next"
    );
    assert!(
        token_data
            .iter()
            .any(|(text, token_type, _)| text == "Point" && *token_type == type_token_type),
        "expected type token for Point"
    );
    assert!(
        token_data
            .iter()
            .any(|(text, token_type, _)| text == "Item" && *token_type == type_token_type),
        "expected type token for associated type Item"
    );
}

#[test]
fn semantic_tokens_reject_delta_underflow() {
    let source = "let alpha = 1; let beta = 2;";
    let lo = compute_line_offsets(source);
    let tokens = vec![
        hew_analysis::SemanticToken {
            start: source.find("beta").expect("beta token"),
            length: "beta".len(),
            token_type: hew_analysis::token_types::VARIABLE,
            modifiers: 0,
        },
        hew_analysis::SemanticToken {
            start: source.find("alpha").expect("alpha token"),
            length: "alpha".len(),
            token_type: hew_analysis::token_types::VARIABLE,
            modifiers: 0,
        },
    ];
    let err = analysis_tokens_to_lsp(source, &lo, &tokens)
        .expect_err("out-of-order tokens must be rejected");
    assert!(
        err.message().contains("semantic token delta underflow"),
        "expected underflow error, got: {err:?}"
    );
}

#[test]
fn semantic_token_legend_matches_hew_analysis_indices_and_modifiers() {
    use tower_lsp_server::ls_types::{SemanticTokenType, SemanticTokensServerCapabilities};

    let caps = build_server_capabilities();
    let Some(SemanticTokensServerCapabilities::SemanticTokensOptions(options)) =
        caps.semantic_tokens_provider
    else {
        panic!("server capabilities must advertise SemanticTokensOptions");
    };
    let legend = options.legend;

    let expected_types = [
        (
            hew_analysis::token_types::KEYWORD,
            SemanticTokenType::KEYWORD,
        ),
        (hew_analysis::token_types::TYPE, SemanticTokenType::TYPE),
        (
            hew_analysis::token_types::FUNCTION,
            SemanticTokenType::FUNCTION,
        ),
        (
            hew_analysis::token_types::VARIABLE,
            SemanticTokenType::VARIABLE,
        ),
        (hew_analysis::token_types::NUMBER, SemanticTokenType::NUMBER),
        (hew_analysis::token_types::STRING, SemanticTokenType::STRING),
        (
            hew_analysis::token_types::OPERATOR,
            SemanticTokenType::OPERATOR,
        ),
        (
            hew_analysis::token_types::COMMENT,
            SemanticTokenType::COMMENT,
        ),
        (
            hew_analysis::token_types::NAMESPACE,
            SemanticTokenType::NAMESPACE,
        ),
        (
            hew_analysis::token_types::PROPERTY,
            SemanticTokenType::PROPERTY,
        ),
        (
            hew_analysis::token_types::ENUM_MEMBER,
            SemanticTokenType::ENUM_MEMBER,
        ),
        (hew_analysis::token_types::METHOD, SemanticTokenType::METHOD),
        (
            hew_analysis::token_types::PARAMETER,
            SemanticTokenType::PARAMETER,
        ),
        (
            hew_analysis::token_types::TYPE_PARAMETER,
            SemanticTokenType::TYPE_PARAMETER,
        ),
    ];
    assert_eq!(
        legend.token_types.len(),
        hew_analysis::token_types::LEGEND.len(),
        "LSP token_types legend length must match hew_analysis::token_types::LEGEND"
    );
    assert_eq!(legend.token_types.len(), expected_types.len());
    for (index, expected) in expected_types {
        assert_eq!(
            legend.token_types[index as usize], expected,
            "LSP token_types[{index}] must match hew_analysis::token_types index"
        );
    }

    let expected_modifiers = [
        (
            hew_analysis::token_modifiers::DECLARATION,
            SemanticTokenModifier::DECLARATION,
        ),
        (
            hew_analysis::token_modifiers::READONLY,
            SemanticTokenModifier::READONLY,
        ),
    ];
    assert_eq!(
        legend.token_modifiers.len(),
        hew_analysis::token_modifiers::LEGEND.len(),
        "LSP token_modifiers legend length must match hew_analysis::token_modifiers::LEGEND"
    );
    assert_eq!(legend.token_modifiers.len(), expected_modifiers.len());
    for (bit, expected) in expected_modifiers {
        assert!(bit.is_power_of_two());
        let index = bit.trailing_zeros() as usize;
        assert_eq!(
            legend.token_modifiers[index], expected,
            "LSP token_modifiers[{index}] must match hew_analysis::token_modifiers bit"
        );
        assert_eq!(
            modifier_bit(&expected),
            bit,
            "modifier_bit({expected:?}) must match hew_analysis bitmask"
        );
    }
}

/// One syntax error leaves the rest of the file checked: the names around it
/// keep the kinds the checker gives them, and only the parse error is shown.
#[test]
fn a_syntax_error_keeps_checker_kinds_for_the_recovered_file() {
    let source = "type Pair<T> { first: T; second: T; }
fn first_of<T>(p: Pair<T>) -> T { p.first }
fn main() {
    let broken: Vec<i64> = (1 + ;
    let p = Pair { first: 1, second: 2 };
    let n = first_of(p);
    let undefined_here = missing_name;
}
";
    let uri = make_test_uri("/fake/project/recovered.hew");
    let document = analyze_document(&uri, source, &DashMap::new(), &[]);
    let errors = published_errors(&document, &uri);
    assert_eq!(
        errors.len(),
        1,
        "only the parse error is published: {errors:?}"
    );
    let tokens = hew_analysis::semantic_tokens::build_semantic_tokens_with_analysis(
        source,
        &document.parse_result,
        document.type_output.as_ref(),
    );
    let kinds: Vec<(&str, u32)> = tokens
        .iter()
        .map(|t| (&source[t.start..t.start + t.length], t.token_type))
        .collect();
    let type_kind = hew_analysis::token_types::TYPE;
    // `type Pair<T>` declares T; `Pair { .. }` after the error names the type.
    assert!(kinds
        .iter()
        .filter(|(text, _)| *text == "T")
        .all(|(_, kind)| *kind == hew_analysis::token_types::TYPE_PARAMETER));
    assert_eq!(
        kinds
            .iter()
            .filter(|(text, kind)| *text == "Pair" && *kind == type_kind)
            .count(),
        3,
        "{kinds:?}"
    );
    // The skipped statement has no checker facts; its spellings keep their
    // lexical kinds rather than falling to variable.
    assert!(
        kinds.contains(&("Vec", type_kind)),
        "a type in the skipped statement keeps its lexical kind: {kinds:?}"
    );
}

#[test]
fn members_a_parse_recovery_skips_keep_their_lexical_kinds() {
    let source = "type Point { x: i64; y: i64; }
impl Point {
    fn broken(self, other: Vec<Point> -> i64 { 1 }
    fn fine(self) -> i64 { self.x }
}
enum Shape { Many(Vec<Point>; Empty; }
actor Counter {
    let n: i64;
    fn helper(p: Vec<Point> -> i64 { 1 }
}
fn main() {}
";
    let uri = make_test_uri("/fake/project/skipped_members.hew");
    let document = analyze_document(&uri, source, &DashMap::new(), &[]);
    let tokens = hew_analysis::semantic_tokens::build_semantic_tokens_with_analysis(
        source,
        &document.parse_result,
        document.type_output.as_ref(),
    );
    let vec_kinds: Vec<u32> = tokens
        .iter()
        .filter(|t| &source[t.start..t.start + t.length] == "Vec")
        .map(|t| t.token_type)
        .collect();
    assert_eq!(vec_kinds, [hew_analysis::token_types::TYPE; 3]);
}
