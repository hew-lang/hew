#!/usr/bin/env node

/**
 * TextMate Grammar Generator for Hew (centralized)
 *
 * Reads the canonical syntax-data.json from the Hew compiler, reads the
 * template tmLanguage from vscode-hew, patches keyword and type regex
 * patterns, and writes the result to dist/hew.tmLanguage.json.
 *
 * Usage: node tools/downstream/generate-tmgrammar.mjs
 *
 * Environment variables:
 *   HEW_SYNTAX_DATA   Path to syntax-data.json
 *                      (default: REPO_ROOT/docs/syntax-data.json)
 *   HEW_TEXTMATE_TEMPLATE  Explicit template path (optional)
 *   HEW_VSCODE_HEW    Path to vscode-hew repo
 *                      (default: REPO_ROOT/../vscode-hew)
 */

import { readFileSync, writeFileSync, existsSync, mkdirSync } from 'fs';
import { resolve, dirname } from 'path';
import { fileURLToPath } from 'url';

const __dirname = dirname(fileURLToPath(import.meta.url));
const REPO_ROOT = resolve(__dirname, '../..');

const syntaxDataPath = process.env.HEW_SYNTAX_DATA
  || resolve(REPO_ROOT, 'docs/syntax-data.json');
const vscodeHewDir = process.env.HEW_VSCODE_HEW
  || resolve(REPO_ROOT, '..', 'vscode-hew');
const templatePath = process.env.HEW_TEXTMATE_TEMPLATE
  || resolve(vscodeHewDir, 'syntaxes/hew.tmLanguage.json');
const outputPath = resolve(REPO_ROOT, 'dist/hew.tmLanguage.json');

// -- Validate inputs -------------------------------------------------------

if (!existsSync(syntaxDataPath)) {
  console.error(`Error: syntax-data.json not found at ${syntaxDataPath}`);
  console.error('Set HEW_SYNTAX_DATA env var to the correct path.');
  process.exit(1);
}

if (!existsSync(templatePath)) {
  console.error(`Error: hew.tmLanguage.json template not found at ${templatePath}`);
  console.error('Set HEW_VSCODE_HEW env var to the vscode-hew repo root.');
  process.exit(1);
}

console.log(`Reading syntax data from: ${syntaxDataPath}`);
console.log(`Reading template from:    ${templatePath}`);
console.log(`Writing output to:        ${outputPath}\n`);

const syntaxData = JSON.parse(readFileSync(syntaxDataPath, 'utf8'));
const templateText = readFileSync(templatePath, 'utf8');
const grammar = JSON.parse(templateText);
const originalGrammar = JSON.stringify(grammar);

const kw = syntaxData.keywords;
const types = syntaxData.types;

// kw.supervisor_config mixes the structural field keywords (`child`,
// `restart`, `strategy`) with the restart-strategy value constants
// (`permanent`, `one_for_one`, ...). Split it here so both scopes stay
// derived from syntax-data.json instead of a hand-typed list: a retired
// word (e.g. `budget`) disappears on its own when it drops out of
// supervisor_config, and a contextual identifier (e.g. `pool`, which was
// never in supervisor_config) can't be hand-added to the wrong scope.
const SUPERVISOR_STRUCTURAL_KEYWORDS = new Set(['child', 'restart', 'strategy']);
const supervisorStrategyValues = kw.supervisor_config
  .filter(k => !SUPERVISOR_STRUCTURAL_KEYWORDS.has(k));

// -- Keyword group mapping -------------------------------------------------
// Maps TextMate scope names to keyword arrays derived from syntax-data.json.

const keywordGroups = {
  'keyword.control.hew': [...new Set([
    ...kw.control_flow,
    // Actor keywords that serve as control flow.
    'select', 'race', 'after', 'from', 'await', 'scope',
  ])],

  // `mut` is deliberately excluded from kw.declarations here even though
  // syntax-data.json lists it under declarations: it is operator-context
  // only (`*mut T` in extern/FFI/unsafe), never a general declaration
  // keyword — bare `mut` bindings are invalid in the current language
  // surface. The dedicated meta.type.pointer.raw.hew rule (vscode-hew's
  // template) already scopes it correctly as
  // storage.modifier.pointer-mutability.hew; adding it here would be
  // reachable by no valid Hew construct and vscode-hew's own vitest guard
  // ("does not include mut in declaration keywords") asserts it stays out.
  'keyword.declaration.hew': kw.declarations.filter(k => k !== 'mut'),

  'keyword.actor.hew': [
    'actor', 'fork', 'init', 'move', 'receive', 'spawn',
  ],

  'keyword.supervisor.hew': [
    'supervisor',
    ...kw.supervisor_config.filter(k => SUPERVISOR_STRUCTURAL_KEYWORDS.has(k)),
  ],

  'constant.language.strategy.hew': [...supervisorStrategyValues],

  'keyword.wire.hew': [...kw.wire],

  'keyword.control.machine.hew': [...kw.machine],

  'keyword.other.hew': [
    ...kw.other,
  ],

  'constant.language.boolean.hew': ['true', 'false'],
};

// -- Type group mapping ----------------------------------------------------

const typeGroups = {
  'storage.type.numeric.hew': [
    ...types.integer,
    ...types.float,
  ],

  'storage.type.primitive.hew': [
    ...types.primitive,
  ],

  'storage.type.generic.hew': [
    ...types.collections,
    // Option/Result types and constructors (None handled by constant.language.none.hew)
    'Option', 'Result', 'Ok', 'Err', 'Some',
    // Smart pointers
    'Arc', 'Rc', 'Weak',
    // Other named types
    ...types.other,
  ],

  'storage.type.concurrency.hew': [
    ...types.concurrency,
  ],

  'storage.type.trait.hew': [
    'Send', 'Frozen', 'Copy',
  ],
};

// -- Contextual identifiers ------------------------------------------------
// NOT keywords — have special meaning only in specific parser contexts.

// Type-decl attribute names (`#[resource]`, `#[linear]`, `#[opaque]`,
// `#[wire]`) only ever have keyword meaning inside `#[...]`, which the
// earlier #attributes pattern already scopes as meta.attribute.hew before
// the variables section is reached. Including them in the broad
// variable.language.contextual.hew fallback mis-highlights ordinary
// identifiers (`let resource = compute();`) as a contextual keyword —
// confirmed by empirical TextMate tokenization (hew-lang/hew#2410, which
// applied the same exclusion to editors/sublime/Hew.tmLanguage.json).
// Revisit if syntax-data.json's contextual_identifiers schema ever tags
// entries as "only valid inside an attribute" so this becomes data-driven.
const ATTRIBUTE_ONLY_CONTEXTUAL = ['resource', 'linear', 'opaque', 'wire'];

// Contextual identifiers common enough as ordinary names that a broad
// word-boundary match does more harm than the highlight is worth. `count` is
// the supervisor pool-arity clause, and also a routine field name and the
// `.count()` method, so a fallback match paints most of its real uses.
// Same exclusion reason as ATTRIBUTE_ONLY_CONTEXTUAL, different cause: these
// need the clause position, not an attribute, to be a keyword at all.
// Callable qualifiers and parameter ownership have dedicated structural patterns.
const BROAD_MATCH_UNSAFE_CONTEXTUAL = ['count', 'once', 'consume'];

const contextualNames = Object.keys(syntaxData.contextual_identifiers)
  .filter(name => name !== 'self' && name !== 'description'
    && !ATTRIBUTE_ONLY_CONTEXTUAL.includes(name)
    && !BROAD_MATCH_UNSAFE_CONTEXTUAL.includes(name));

const contextualGroup = {
  'variable.language.contextual.hew': contextualNames,
};

// -- Merge all groups ------------------------------------------------------

const allGroups = { ...keywordGroups, ...typeGroups, ...contextualGroup };

// -- Helper: build \b(word1|word2|...)\b regex -----------------------------

function buildRegex(keywords) {
  const sorted = [...keywords].sort();
  return `\\b(${sorted.join('|')})\\b`;
}

// -- Update existing patterns by scope name --------------------------------

const changes = [];
const handled = new Set();

function updatePatterns(patterns, path) {
  for (const pattern of patterns) {
    const scope = pattern.name;
    if (scope && allGroups[scope] && pattern.match) {
      const newRegex = buildRegex(allGroups[scope]);
      if (pattern.match !== newRegex) {
        changes.push({
          scope,
          path,
          oldMatch: pattern.match,
          newMatch: newRegex,
          action: 'updated',
        });
        pattern.match = newRegex;
      }
      handled.add(scope);
    }
    if (pattern.patterns) {
      updatePatterns(pattern.patterns, path);
    }
  }
}

updatePatterns(grammar.patterns, 'patterns');

for (const [key, value] of Object.entries(grammar.repository)) {
  // Retired spellings are deliberately highlighted by hand and must not be
  // replaced by generated keyword patterns.
  if (key === 'retired-syntax') continue;
  if (value.patterns) {
    updatePatterns(value.patterns, `repository.${key}`);
  }
}

// -- Add patterns for scopes not yet in the grammar ------------------------

for (const [scope, keywords] of Object.entries(allGroups)) {
  if (handled.has(scope)) continue;

  let section;
  if (scope.startsWith('keyword.') || scope.startsWith('constant.language.')) {
    section = 'keywords';
  } else if (scope.startsWith('storage.type.')) {
    section = 'types';
  } else if (scope.startsWith('variable.language.')) {
    section = 'variables';
  } else {
    continue;
  }

  if (!grammar.repository[section]?.patterns) continue;

  const commentMap = {
    'variable.language.contextual.hew': 'Contextual identifiers (special meaning in specific contexts)',
  };

  const newPattern = {
    comment: commentMap[scope] || `Generated from syntax-data.json`,
    name: scope,
    match: buildRegex(keywords),
  };

  // Insert contextual identifiers before the catch-all variable.other.hew
  if (section === 'variables') {
    const catchAllIdx = grammar.repository[section].patterns.findIndex(
      p => p.name === 'variable.other.hew'
    );
    if (catchAllIdx >= 0) {
      grammar.repository[section].patterns.splice(catchAllIdx, 0, newPattern);
    } else {
      grammar.repository[section].patterns.push(newPattern);
    }
  } else {
    grammar.repository[section].patterns.push(newPattern);
  }

  changes.push({
    scope,
    path: `repository.${section}`,
    newMatch: newPattern.match,
    action: 'added',
  });
  handled.add(scope);
}

// Macro tokens precede ordinary paths and calls; comments and strings keep priority.
grammar.repository.macros = {
  patterns: [
    { name: 'meta.definition.macro.hew', match: '\\b(macro)\\s+([a-zA-Z_][a-zA-Z0-9_]*)',
      captures: { 1: { name: 'keyword.declaration.hew' }, 2: { name: 'entity.name.function.macro.hew' } } },
    { name: 'variable.parameter.macro.hew', match: '\\$[a-zA-Z_][a-zA-Z0-9_]*' },
    { name: 'support.function.macro.hew', match: '\\b[a-zA-Z_][a-zA-Z0-9_]*(?=!\\s*\\()' },
    { name: 'keyword.operator.macro.hew', match: '\\$(?=\\()' },
  ],
};
if (!grammar.patterns.some(pattern => pattern.include === '#macros')) {
  const position = grammar.patterns.findIndex(pattern => pattern.include === '#paths');
  grammar.patterns.splice(position < 0 ? grammar.patterns.length : position, 0, { include: '#macros' });
}

// -- Write output ----------------------------------------------------------

mkdirSync(dirname(outputPath), { recursive: true });
// A synchronized template already has the editor repository's formatting.
const outputText = JSON.stringify(grammar) === originalGrammar
  ? templateText
  : JSON.stringify(grammar, null, 2) + '\n';
writeFileSync(outputPath, outputText);

// -- Report ----------------------------------------------------------------

console.log(`TextMate grammar generated from syntax-data.json v${syntaxData.version}\n`);

if (changes.length === 0) {
  console.log('No changes needed — grammar already in sync.');
} else {
  console.log(`${changes.length} pattern(s) changed:\n`);
  for (const c of changes) {
    if (c.action === 'added') {
      console.log(`  + ${c.scope} (new pattern in ${c.path})`);
      console.log(`    ${c.newMatch}\n`);
    } else {
      console.log(`  ~ ${c.scope} (${c.path})`);
      console.log(`    old: ${c.oldMatch}`);
      console.log(`    new: ${c.newMatch}\n`);
    }
  }
}

// -- Verify keyword coverage -----------------------------------------------

const coveredKeywords = new Set();
for (const keywords of Object.values(keywordGroups)) {
  for (const k of keywords) coveredKeywords.add(k);
}

// Deliberately unassigned by any keywordGroups entry (see the comment at its
// exclusion site above) \u2014 not a coverage gap, so exclude it from the
// "missing" report: `mut` is operator-context-only, already scoped correctly
// by the dedicated meta.type.pointer.raw.hew rule.
const intentionallyUnassigned = new Set(['mut']);

const missing = syntaxData.all_keywords
  .filter(k => !coveredKeywords.has(k) && !intentionallyUnassigned.has(k));
if (missing.length > 0) {
  console.log(`\u26a0 Keywords in all_keywords not assigned to any grammar scope:`);
  console.log(`   ${missing.join(', ')}\n`);
}

const intentionallyUnassignedKeywords = new Set(['from']);
const extras = [...coveredKeywords].filter(k =>
  !syntaxData.all_keywords.includes(k) && !intentionallyUnassignedKeywords.has(k));
if (extras.length > 0) {
  console.log(`\u26a0 Keywords in grammar scopes but not in all_keywords:`);
  console.log(`   ${extras.join(', ')}\n`);
}

console.log('Done.');
