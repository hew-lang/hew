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
    // Contextual words only a parser can place: by spelling they are names.
    structuralWords: positions.structural,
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

/**
 * The word lists of each editor scope, as whole categories of the data. `kind`
 * says what the words are; `name` is the identifier a source generator uses.
 * `mut` (pointer_mutability) is absent: it is written only in raw-pointer
 * types, so grammars carry it in their pointer rule.
 */
export function scopeGroups(model) {
  const group = (kind, name, scope, words) => ({ kind, name, scope, words });
  return [
    group('keyword', 'control', 'keyword.control.hew', model.control),
    group('keyword', 'declaration', 'keyword.declaration.hew', model.declarations),
    group('keyword', 'actor', 'keyword.actor.hew', model.actors),
    group('keyword', 'supervisor', 'keyword.supervisor.hew', model.supervisor),
    group('keyword', 'strategy', 'constant.language.strategy.hew',
      [...model.restartPolicy, ...model.supervisorStrategy]),
    group('keyword', 'wire', 'keyword.wire.hew', model.wire),
    group('keyword', 'machine', 'keyword.control.machine.hew', model.machine),
    group('keyword', 'other', 'keyword.other.hew', model.other),
    group('keyword', 'booleanLiteral', 'constant.language.boolean.hew', model.logical),
    group('keyword', 'retired', 'invalid.removed.hew', model.retired),
    group('none', 'none', 'constant.language.none.hew', model.none),
    group('type', 'numericTypes', 'storage.type.numeric.hew', model.numericTypes),
    group('type', 'primitiveTypes', 'storage.type.primitive.hew', model.primitiveTypes),
    group('type', 'genericTypes', 'storage.type.generic.hew', model.genericTypes),
    group('type', 'concurrencyTypes', 'storage.type.concurrency.hew', model.concurrencyTypes),
    group('type', 'markerTraits', 'storage.type.trait.hew', model.traits),
    // Contextual words whose spelling alone is syntax enough to colour. The
    // parser marks the others (`structural`, `attribute`) as names everywhere an
    // editor cannot see its clause; the language server colours those where the
    // parser reads them.
    group('contextual', 'contextual', 'variable.language.contextual.hew', model.contextual),
    // Inside `fn[...]`, the qualifiers the callable-capability rule colours.
    group('contextual', 'callableQualifiers', 'keyword.callable-capability.hew',
      model.callableQualifiers),
  ];
}

/** Every keyword category key of the data, for coverage reporting. */
export function keywordCategories(model) {
  return Object.keys(model.kw);
}
