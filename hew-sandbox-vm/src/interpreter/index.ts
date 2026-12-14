export { runBytecode, runForResult } from "./interpreter.js";
export { classifyHewFault, matchesExpectedFault } from "./expected-fault.js";
export {
  BytecodeValidationError,
  validateBytecodePackage,
} from "./schema-validator.js";
export {
  buildPlaygroundState,
  decodePlaygroundShare,
  encodePlaygroundShare,
  traceToDownloadJson,
  validateLessonManifest,
  PlaygroundIntegrationError,
} from "./playground.js";
export type {
  RunOptions,
  SandboxBytecodePackage,
  SandboxTrace,
  TraceEvent,
  RuntimeFailure,
  ReplayConfig,
} from "./types.js";
export type {
  PlaygroundSharePayload,
  PlaygroundState,
  LessonVirtualFile,
} from "./playground.js";
export { runProgram, type RunProgramResult } from "./run-program.js";
export { bridgesFromWasmModule } from "./wasm-bridges.js";
