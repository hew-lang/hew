//! A script: declarations, statements and expressions in one file, compiled
//! as one program whose expressions print their values.

use std::ops::Range;
use std::path::{Path, PathBuf};

use hew_compile::echo::{self, Echo};
use hew_compile::ProgramFrontendState;
use hew_types::Ty;

use super::classify::{self, InputCompleteness, InputKind};
use super::outcome::EvalError;
use super::weave::{listing, weave, Piece, Woven};

/// Where a script comes from and what it is compiled for.
#[derive(Debug, Clone, Default)]
pub(super) struct Context {
    /// Where the input was written.
    pub directory: PathBuf,
    /// Resolves manifest dependencies.
    project_dir: Option<PathBuf>,
    /// Where input that is not a file finds what it imports.
    pub import_dirs: Vec<PathBuf>,
    /// `None` for the host.
    pub target: Option<String>,
}

impl Context {
    /// For input written in `directory`. Inside a package, input that is not
    /// a file can import what the package's entry can.
    pub fn new(directory: &Path, target: Option<&str>) -> Self {
        let directory = directory
            .canonicalize()
            .unwrap_or_else(|_| directory.to_owned());
        let entry = hew_pkg::project::resolve_package(&directory)
            .ok()
            .and_then(|package| package.entry_path().parent().map(Path::to_owned));
        Self {
            project_dir: hew_pkg::project::find_package_root(&directory)
                .or(Some(directory.clone())),
            directory,
            import_dirs: entry.into_iter().collect(),
            target: target.map(str::to_owned),
        }
    }

    pub fn compile_options(&self) -> crate::compile::CompileOptions {
        crate::compile::CompileOptions {
            project_dir: self.project_dir.clone(),
            import_dirs: self.import_dirs.clone(),
            target: self.target.clone(),
            repl_fragment: true,
            ..crate::compile::CompileOptions::default()
        }
    }

    pub fn frontend_options(&self) -> Result<hew_compile::FrontendOptions, EvalError> {
        let target = crate::target::TargetSpec::from_requested(self.target.as_deref())
            .map_err(EvalError::Message)?;
        Ok(crate::compile::frontend_options(
            &target,
            &self.compile_options(),
        ))
    }
}

#[derive(Clone)]
struct Chunk {
    span: Range<usize>,
    kind: InputKind,
    /// A statement whose final `;` the author left out.
    unterminated: bool,
}

#[derive(Clone)]
pub(super) struct Script<'a> {
    text: &'a str,
    /// Shown in diagnostics.
    label: &'a str,
    /// Declarations from earlier inputs.
    remembered: String,
    /// Run the statements once for each line of standard input.
    each_line: bool,
    chunks: Vec<Chunk>,
}

impl<'a> Script<'a> {
    /// Split a whole file into its declarations, statements and expressions.
    pub fn new(text: &'a str, label: &'a str) -> Result<Self, EvalError> {
        let mut chunks = Vec::new();
        let mut start = 0;
        let mut offset = 0;
        let mut lines = text.split_inclusive('\n').peekable();
        while let Some(line) = lines.next() {
            if start == offset && is_blank_or_comment(line) {
                offset += line.len();
                start = offset;
                continue;
            }
            offset += line.len();
            let input = &text[start..offset];
            if lines.peek().is_some_and(|next| {
                continues(next)
                    || (next.trim_start().starts_with('-') && classify::lacks_semicolon(input))
                    || classify::input_completeness(input) == InputCompleteness::Incomplete
            }) {
                continue;
            }
            while let Some(length) = leading_import(&text[start..offset]) {
                chunks.push(Chunk::new(text, start..start + length)?);
                start += length;
            }
            chunks.push(Chunk::new(text, start..offset)?);
            start = offset;
        }
        Ok(Self {
            text,
            label,
            remembered: String::new(),
            each_line: false,
            chunks,
        })
    }

    /// Add declarations the prompt remembers from earlier inputs.
    pub fn remembering(mut self, declarations: String) -> Self {
        self.remembered = declarations;
        self
    }

    /// Run the statements once for each line of standard input, bound as `line`.
    pub fn for_each_line(mut self) -> Self {
        self.each_line = true;
        self
    }

    /// The source of each declaration.
    pub fn items(&self) -> impl Iterator<Item = &'a str> + '_ {
        self.chunks
            .iter()
            .filter(|chunk| chunk.kind == InputKind::Item)
            .map(|chunk| self.text[chunk.span.clone()].trim_end())
    }

    /// Whether the script does anything beyond declaring.
    pub fn runs(&self) -> bool {
        self.chunks
            .iter()
            .any(|chunk| chunk.kind != InputKind::Item)
    }

    /// Every declaration, on its own lines of the script.
    #[cfg(unix)]
    pub fn declarations(&self) -> Option<String> {
        let mut text = String::new();
        let mut end = 0;
        for chunk in &self.chunks {
            if chunk.kind == InputKind::Item {
                text.push_str(&blank_lines(&self.text[end..chunk.span.start]));
                text.push_str(&self.text[chunk.span.clone()]);
                end = chunk.span.end;
            }
        }
        (!text.is_empty()).then_some(text)
    }

    /// Every statement and expression in order, each on its own lines of the
    /// script.
    #[cfg(unix)]
    pub fn body(
        &self,
    ) -> impl Iterator<Item = (String, hew_compile::live::frontend::InputKind)> + '_ {
        use hew_compile::live::frontend::InputKind as Submission;
        self.chunks
            .iter()
            .filter(|chunk| chunk.kind != InputKind::Item)
            .map(|chunk| {
                let mut text = blank_lines(&self.text[..chunk.span.start]);
                text.push_str(self.text[chunk.span.clone()].trim_end());
                if chunk.unterminated {
                    text.push(';');
                }
                let kind = if chunk.kind == InputKind::Statement {
                    Submission::Statements
                } else {
                    Submission::Expression
                };
                (text, kind)
            })
    }

    /// The program in order, and the pieces generated around each expression.
    fn pieces(&self, echoes: &[Echo]) -> (Vec<Piece>, Vec<[usize; 2]>) {
        let mut wrappers = Vec::new();
        let mut pieces = Vec::new();
        if self.each_line {
            pieces.push(Piece::Generated("import std.io;".into()));
        }
        pieces.push(Piece::Generated(self.remembered.clone()));
        let (items, body): (Vec<_>, Vec<_>) = self
            .chunks
            .iter()
            .zip(echoes)
            .partition(|(chunk, _)| chunk.kind == InputKind::Item);
        pieces.extend(
            items
                .iter()
                .map(|(chunk, _)| Piece::Authored(chunk.span.clone())),
        );
        if body.is_empty() && self.defines_main() {
            return (pieces, wrappers);
        }
        pieces.push(Piece::Generated("fn main() {".into()));
        if self.each_line {
            pieces.push(Piece::Generated(
                "while let .Some(line) = io.read_line().expect(\"standard input\") {".into(),
            ));
        }
        for (chunk, echo) in body {
            let text = &self.text[chunk.span.clone()];
            if chunk.kind == InputKind::Statement {
                pieces.push(Piece::Authored(chunk.span.clone()));
                if chunk.unterminated {
                    pieces.push(Piece::Generated(";".into()));
                }
                continue;
            }
            // The value prints whether or not the author ended it with `;`.
            let length = text.trim_end().trim_end_matches(';').len();
            let expression = chunk.span.start..chunk.span.start + length;
            let text = &self.text[expression.clone()];
            let wrapper = echo.wrap(text);
            let before = pieces.len();
            pieces.push(Piece::Generated(wrapper.before));
            if wrapper.evaluates {
                pieces.push(Piece::Authored(expression));
            }
            wrappers.push([before, pieces.len()]);
            pieces.push(Piece::Generated(wrapper.after));
        }
        if self.each_line {
            pieces.push(Piece::Generated("}".into()));
        }
        pieces.push(Piece::Generated("}".into()));
        (pieces, wrappers)
    }

    fn defines_main(&self) -> bool {
        let main = |source: &str| {
            hew_parser::parse(source)
                .program
                .items
                .iter()
                .any(|(item, _)| {
                    matches!(item, hew_parser::ast::Item::Function(function)
                    if function.name.name.as_str() == "main")
                })
        };
        main(&self.remembered)
            || self
                .chunks
                .iter()
                .any(|chunk| chunk.kind == InputKind::Item && main(&self.text[chunk.span.clone()]))
    }

    fn calls_main(&self, chunk: &Chunk) -> bool {
        use hew_lexer::Token;
        let tokens = hew_lexer::lex(&self.text[chunk.span.clone()]);
        chunk.kind != InputKind::Item
            && tokens.iter().enumerate().any(|(at, (token, _))| {
                matches!(token, Token::Identifier("main"))
                    && matches!(tokens.get(at + 1), Some((Token::LeftParen, _)))
                    && !(at > 0 && matches!(tokens[at - 1].0, Token::Dot | Token::Fn))
            })
    }

    /// Whether the script is `main()` and nothing else.
    pub fn only_calls_main(&self) -> bool {
        use hew_lexer::Token;
        let tokens: Vec<_> = hew_lexer::lex(self.text)
            .into_iter()
            .map(|(token, _)| token)
            .collect();
        matches!(
            tokens.as_slice(),
            [
                Token::Identifier("main"),
                Token::LeftParen,
                Token::RightParen,
            ] | [
                Token::Identifier("main"),
                Token::LeftParen,
                Token::RightParen,
                Token::Semicolon,
            ]
        )
    }

    /// Drop errors about the generated code when one in the author's text
    /// explains the failure.
    fn keep_authored(&self, failure: &mut hew_compile::FrontendFailure) {
        let generated = |diagnostic: &hew_compile::FrontendDiagnostic| {
            diagnostic.filename.as_deref() == Some(self.label)
                && diagnostic
                    .span()
                    .is_some_and(|span| span.start >= self.text.len())
        };
        let explained = failure.diagnostics.iter().any(|diagnostic| {
            let warning = matches!(&diagnostic.kind,
                hew_compile::FrontendDiagnosticKind::Type(error)
                    if error.severity == hew_types::error::Severity::Warning);
            !warning && !generated(diagnostic)
        });
        if explained {
            failure
                .diagnostics
                .retain(|diagnostic| !generated(diagnostic));
        }
    }

    /// Check the script, choosing how each expression shows its value.
    pub fn check(&self, context: &Context) -> Result<Checked, EvalError> {
        let options = context.frontend_options()?;
        if (self.runs() || self.each_line) && self.defines_main() {
            return Err(EvalError::Message(format!(
                "{} defines `main` and also has statements outside it; \
                 move them into `main`, or rename the function",
                self.label
            )));
        }
        // The statements become a `main` of their own, so this would never end.
        if self.runs() && self.chunks.iter().any(|chunk| self.calls_main(chunk)) {
            return Err(EvalError::Message(
                "statements cannot call `main` here, because they run as the program's `main`; \
                 enter `main()` alone at the prompt, or use `hew run` on a file"
                    .into(),
            ));
        }
        let mut echoes = vec![Echo::default(); self.chunks.len()];
        let mut types: Option<Vec<Option<Ty>>> = None;
        loop {
            let (pieces, wrappers) = self.pieces(&echoes);
            let woven = weave(self.text, &pieces);
            if !accepted(&woven.parsed.errors) {
                return Err(self.malformed(&echoes, &woven));
            }
            let mut state = hew_compile::run_program_frontend(
                woven.parsed.program,
                &woven.source,
                self.label,
                &options,
            );
            // A rendering that shows a variable in place leaves the author's
            // expression out, so its type comes from the first check.
            let types = types.get_or_insert_with(|| self.expression_types(&state));
            let expressions = self
                .chunks
                .iter()
                .zip(&mut echoes)
                .filter(|(chunk, _)| chunk.kind == InputKind::Expression);
            let mut retry = false;
            for (((chunk, echo), wrapper), ty) in expressions.zip(&wrappers).zip(types) {
                let wrapper = wrapper.map(|piece| &woven.spans[piece]);
                if !echo::refuses(&state.diagnostics, &chunk.span, |at| {
                    wrapper.iter().any(|piece| piece.contains(&at))
                }) {
                    continue;
                }
                if let Some(next) = ty.as_ref().and_then(|ty| echo.next(ty)) {
                    *echo = next;
                    retry = true;
                }
            }
            if retry {
                continue;
            }
            crate::diagnostic::render_parse_diagnostics(
                &woven.source,
                self.label,
                &woven.parsed.errors,
            );
            if let Some(failure) = &mut state.stopped {
                self.keep_authored(failure);
            }
            return Checked::new(state, listing(self.text, &pieces));
        }
    }

    /// Report a parse failure as the author's text has it, not as the call
    /// that prints an expression does.
    fn malformed(&self, echoes: &[Echo], printing: &Woven) -> EvalError {
        let (mut pieces, wrappers) = self.pieces(echoes);
        for piece in wrappers.into_iter().flatten() {
            pieces[piece] = Piece::Generated(String::new());
        }
        let plain = weave(self.text, &pieces);
        let woven = if accepted(&plain.parsed.errors) {
            printing
        } else {
            &plain
        };
        crate::diagnostic::render_parse_diagnostics(
            &woven.source,
            self.label,
            &woven.parsed.errors,
        );
        EvalError::Reported
    }

    fn expression_types(&self, state: &hew_compile::DocumentFrontendState) -> Vec<Option<Ty>> {
        let checked = state
            .typecheck_result
            .as_ref()
            .and_then(|result| result.tco.as_ref());
        self.chunks
            .iter()
            .filter(|chunk| chunk.kind == InputKind::Expression)
            .map(|chunk| echo::type_within(checked?, &chunk.span))
            .collect()
    }

    /// The type of the script's last expression, without running anything.
    pub fn type_of(&self, context: &Context) -> Result<String, EvalError> {
        let echoes = vec![Echo::Discard; self.chunks.len()];
        let woven = weave(self.text, &self.pieces(&echoes).0);
        if !accepted(&woven.parsed.errors) {
            return Err(self.malformed(&echoes, &woven));
        }
        let mut state = hew_compile::run_program_frontend(
            woven.parsed.program,
            &woven.source,
            self.label,
            &context.frontend_options()?,
        );
        let ty = self.expression_types(&state).pop().flatten();
        if let Some(failure) = &mut state.stopped {
            self.keep_authored(failure);
            return Err(refused(failure));
        }
        ty.map(|ty| ty.user_facing().to_string())
            .ok_or_else(|| EvalError::Message("this expression has no known type".into()))
    }
}

impl Chunk {
    fn new(text: &str, span: Range<usize>) -> Result<Self, EvalError> {
        let kind = classify::classify(&text[span.clone()]);
        if let InputKind::Command(_) = kind {
            return Err(EvalError::Message(format!(
                "`{}` is a prompt command; run `hew eval` to use it",
                text[span].trim()
            )));
        }
        let unterminated =
            kind == InputKind::Statement && classify::lacks_semicolon(&text[span.clone()]);
        Ok(Self {
            span,
            kind,
            unterminated,
        })
    }
}

/// The length of an import that shares its line with what uses it, as in
/// `import std.fs; fs.read("notes.txt")`.
fn leading_import(input: &str) -> Option<usize> {
    let tokens = hew_lexer::lex(input);
    let end = tokens
        .iter()
        .position(|(token, _)| matches!(token, hew_lexer::Token::Semicolon))?;
    let imports = matches!(tokens.first(), Some((hew_lexer::Token::Import, _)));
    (imports && end + 1 < tokens.len()).then(|| tokens[end].1.end)
}

fn is_blank_or_comment(line: &str) -> bool {
    let line = line.trim();
    line.is_empty()
        || line.starts_with("#!")
        || (line.starts_with("//") && !line.starts_with("///"))
}

/// As many line breaks as `text` has.
#[cfg(unix)]
fn blank_lines(text: &str) -> String {
    "\n".repeat(text.matches('\n').count())
}

/// Whether a line can only continue the one before it: a method chain, an
/// `else` or an operator. A file can look ahead for these; the prompt cannot.
fn continues(line: &str) -> bool {
    let line = line.trim_start();
    let word = |keyword: &str| {
        line.strip_prefix(keyword)
            .is_some_and(|rest| !rest.starts_with(|c: char| c.is_alphanumeric() || c == '_'))
    };
    word("else")
        || ["+", "*", "/", "%", "&&", "||", "==", "!=", "<", ">", "??"]
            .iter()
            .any(|operator| line.starts_with(operator) && !line.starts_with("//"))
        || line
            .strip_prefix('.')
            .is_some_and(|rest| rest.starts_with(|c: char| c.is_lowercase() || c == '_'))
}

fn accepted(errors: &[hew_parser::ParseError]) -> bool {
    errors
        .iter()
        .all(|error| error.severity != hew_parser::Severity::Error)
}

fn refused(failure: &hew_compile::FrontendFailure) -> EvalError {
    if failure.diagnostics.is_empty() {
        return EvalError::Message(failure.message.clone());
    }
    crate::compile::render_frontend_diagnostics(&failure.diagnostics);
    EvalError::Reported
}

/// A checked program, ready to compile.
pub(super) struct Checked {
    state: ProgramFrontendState,
    pub listing: String,
}

impl Checked {
    pub fn new(
        state: hew_compile::DocumentFrontendState,
        listing: String,
    ) -> Result<Self, EvalError> {
        if let Some(failure) = &state.stopped {
            return Err(refused(failure));
        }
        Ok(Self {
            state: ProgramFrontendState {
                program: state.program,
                diagnostics: state.diagnostics,
                typecheck_result: state
                    .typecheck_result
                    .ok_or_else(|| EvalError::Message("the program was not checked".into()))?,
                source: state.source,
            },
            listing,
        })
    }

    pub fn compile(self, context: &Context) -> Result<super::outcome::Program, EvalError> {
        super::outcome::Program::build(&self.state, context)
    }
}
