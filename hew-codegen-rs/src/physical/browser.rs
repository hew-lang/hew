//! The web backend accepts a closed WASI executable only.
use super::*;
pub(super) type DebugSource<'a> = &'a std::convert::Infallible;
pub(super) type HostExport<'a> = &'a std::convert::Infallible;
pub(super) type ReloadPlan = std::convert::Infallible;

/// The scalar storage and pointer widths of the WASI runtime.
pub fn target_scalars() -> CodegenResult<TargetScalars> {
    target_scalars_from_data(&Context::create(), &TargetData, inkwell::TRIPLE)
}

/// A physical lowering or encoding failure, with the original source file
/// when the verified module attributed the instruction.
#[derive(Debug)]
pub struct EmissionError {
    pub message: String,
    pub file: Option<String>,
    pub span: Option<(usize, usize)>,
}

impl From<CodegenError> for EmissionError {
    fn from(error: CodegenError) -> Self {
        Self {
            message: error.to_string(),
            file: None,
            span: error
                .span()
                .map(|(start, end)| (start as usize, end as usize)),
        }
    }
}

/// Lower an executable and check its imports against the supplied runtime.
pub fn emit_side_module(
    verified: &VerifiedPhysicalModule,
    runtime: &inkwell::Runtime,
) -> Result<Vec<u8>, EmissionError> {
    let ctx = Context::create();
    let locate = |error| {
        let mut failure = EmissionError::from(error);
        if let Some(site) = ctx.site.get() {
            failure.file = verified
                .module()
                .debug
                .files
                .get(&site.file)
                .map(|file| file.display.clone());
            // MIR sites are points. Do not guess the length of a source token.
            let offset = site.offset as usize;
            failure.span.get_or_insert((offset, offset));
        }
        failure
    };
    let module = build_module_with_host(
        &ctx,
        verified.module(),
        "main",
        &TargetMachine,
        None,
        None,
        None,
    )
    .map_err(locate)?;
    module
        .emit(runtime)
        .map_err(CodegenError::FailClosed)
        .map_err(locate)
}
