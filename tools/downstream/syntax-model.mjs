/**
 * The editor view of docs/syntax-data.json, shared by the downstream
 * generators. Every word list a generator emits comes from here, and every
 * entry here is a whole category of the data, so a word added to the compiler
 * reaches each editor without a generator edit.
 */

import { readFileSync, existsSync } from 'fs';

export function loadSyntaxModel(path) {
  if (!existsSync(path)) {
    console.error(`Error: syntax-data.json not found at ${path}`);
    console.error('Set HEW_SYNTAX_DATA env var to the correct path.');
    process.exit(1);
  }
  const data = JSON.parse(readFileSync(path, 'utf8'));
  const kw = data.keywords;
  const types = data.types;
  const positions = data.contextual_positions;

  return {
    data,
    version: data.version,
    kw,
    types,
    // Keyword categories, by what an editor colours them as.
    control: kw.control_flow,
    declarations: kw.declarations,
    pointerMutability: kw.pointer_mutability,
    actors: kw.actors,
    supervisor: kw.supervisor,
    restartPolicy: kw.restart_policy,
    supervisorStrategy: kw.supervisor_strategy,
    wire: [...kw.wire, ...kw.wire_field],
    wireFieldKeywords: kw.wire_field,
    machine: kw.machine,
    logical: kw.logical,
    other: kw.other,
    retired: kw.retired,
    // Contextual words an editor with no parser may colour by spelling.
    contextual: [...positions.anywhere, ...positions.constant, ...positions.wire_field],
    overflowConstants: positions.constant,
    wireFieldQualifiers: positions.wire_field,
    callableQualifiers: data.callable_qualifiers,
    // Types.
    numericTypes: [...types.integer, ...types.float],
    primitiveTypes: types.primitive,
    genericTypes: [
      ...types.collections,
      ...types.option_result,
      ...types.constructors,
      ...types.smart_pointers,
      ...types.other,
    ],
    concurrencyTypes: types.concurrency,
    traits: types.marker_traits,
    none: types.none,
    // Operator categories, each a list of spellings. `path_separators`
    // describes paths rather than listing operators.
    operators: Object.fromEntries(
      Object.entries(data.operators).filter(([, spellings]) => Array.isArray(spellings))),
    durationSuffixes: data.literal_suffixes.duration,
  };
}

/** Every keyword category key of the data, for coverage reporting. */
export function keywordCategories(model) {
  return Object.keys(model.kw);
}
