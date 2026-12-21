#!/usr/bin/env node

/**
 * GNU nano Syntax File Generator for Hew
 *
 * Reads the canonical syntax-data.json from the Hew compiler and generates
 * a nano syntax highlighting file at dist/hew.nanorc.
 *
 * Colour mapping:
 *   Control flow keywords    → brightwhite
 *   Declaration keywords     → green
 *   Actor/concurrency        → brightgreen
 *   Supervisor               → brightgreen
 *   Wire protocol            → green
 *   Machine keywords         → green
 *   Other keywords           → green
 *   Strategy/policy constants→ brightmagenta
 *   Primitive types           → brightblue
 *   Generic/collection types  → brightblue
 *   Traits                    → brightblue
 *   Boolean/None              → brightmagenta
 *   Reserved keywords         → green
 *
 * Usage: node tools/downstream/generate-nano.mjs
 *
 * Environment variables:
 *   HEW_SYNTAX_DATA   Path to syntax-data.json
 *                      (default: REPO_ROOT/docs/syntax-data.json)
 */

import { readFileSync, writeFileSync, existsSync, mkdirSync } from 'fs';
import { resolve, dirname } from 'path';
import { fileURLToPath } from 'url';
import { loadSyntaxModel } from './syntax-model.mjs';

const __dirname = dirname(fileURLToPath(import.meta.url));
const REPO_ROOT = resolve(__dirname, '../..');

const syntaxDataPath = process.env.HEW_SYNTAX_DATA
  || resolve(REPO_ROOT, 'docs/syntax-data.json');
const outputPath = resolve(REPO_ROOT, 'dist/hew.nanorc');

console.log(`Reading syntax data from: ${syntaxDataPath}`);
console.log(`Writing output to:        ${outputPath}\n`);

const model = loadSyntaxModel(syntaxDataPath);
const syntaxData = model.data;

// -- Helper: build \<(word1|word2|...)\> regex for nano --------------------

function nanoKeywordRegex(words) {
  return `"\\<(${words.join('|')})\\>"`;
}

// -- Build output lines ----------------------------------------------------

const lines = [];

function emit(line) { lines.push(line); }
function blank() { lines.push(''); }

emit('## Hew syntax highlighting for GNU nano');
emit('## Generated from syntax-data.json — do not edit by hand.');
emit(`## syntax-data.json version: ${syntaxData.version}`);
blank();
emit('syntax "hew" "\\.hew$"');
blank();

// Select arm source clause `pattern from source => body`. Nano has no
// lookahead, so every `from` is painted and then painted back to the default
// colour where no arm arrow follows on the line (`let from = 2`, `from:`,
// `fn from(`). Later rules recolour what the second rule passes over.
emit('# Select arm source clause');
emit('color brightwhite "\\<from\\>"');
emit('color normal "\\<from([^[:alnum:]_[:space:]]|$|[[:space:]]+[^;{}=]*([;{}]|=[^>]|=$|$))"');
blank();

// Operators: every spelling the lexer tables as an operator, longest first so
// a compound operator is never read as its prefix. Nano paints later rules
// over earlier ones, so operators come first; attributes, macros, labels,
// comments and strings repaint the spellings they begin.
const operatorSpellings = Object.values(model.operators).flat();
const operatorRegex = [...new Set(operatorSpellings)]
  .sort((a, b) => b.length - a.length || a.localeCompare(b))
  .map(op => op.replace(/[\\^$.|?*+()[\]{}]/g, '\\$&'))
  .join('|');
emit('# Operators');
emit(`color white "${operatorRegex}"`);
blank();

// Comments
emit('# Comments');
emit('color cyan "//.*$"');
emit('color cyan start="/\\*" end="\\*/"');
blank();

// Strings
emit('# Strings');
emit('color yellow ""([^"\\\\]|\\\\.)*""');
emit("color yellow \"'([^'\\\\]|\\\\.)*'\"");
emit('# Raw strings');
emit('color yellow "r\\"([^\\"])*\\""');
blank();

// Regex literals
emit('# Regex literals');
emit('color yellow "re\\"([^"\\\\]|\\\\.)*\\""');
blank();

// F-strings
emit('# F-strings');
emit('color yellow "f\\"([^"\\\\]|\\\\.)*\\""');
blank();

// Escape sequences
emit('# Escape sequences in strings');
emit('color brightyellow "\\\\[nrt\\\\\\"0]"');
emit('color brightyellow "\\\\x[0-9a-fA-F]{2}"');
blank();

// Numbers
emit('# Numbers');
emit('color brightmagenta "\\<0[xX][0-9a-fA-F][0-9a-fA-F_]*\\>"');
emit('color brightmagenta "\\<0[bB][01][01_]*\\>"');
emit('color brightmagenta "\\<0[oO][0-7][0-7_]*\\>"');
emit('color brightmagenta "\\<[0-9][0-9_]*\\.[0-9][0-9_]*([eE][+-]?[0-9][0-9_]*)?\\>"');

// Duration literals
emit(`color brightmagenta "\\<[0-9][0-9_]*(\\.[0-9][0-9_]*)?(${
  model.durationSuffixes.map(suffix => suffix.replace(/[\\^$.|?*+()[\]{}]/g, '\\$&')).join('|')})\\>"`);
emit('color brightmagenta "\\<[0-9][0-9_]*\\>"');
blank();

// Boolean & None
emit('# Boolean & None');
emit(`color brightmagenta ${nanoKeywordRegex([...model.logical, ...model.none])}`);
blank();

function emitKeywords(title, colour, words) {
  emit(`# ${title}`);
  for (const chunk of chunkArray(words, 10)) {
    emit(`color ${colour} ${nanoKeywordRegex(chunk)}`);
  }
  blank();
}

emitKeywords('Control flow keywords', 'brightwhite', model.control);
emitKeywords('Declaration keywords', 'green',
  [...model.declarations, ...model.pointerMutability]);

// Callable qualifiers: any number, in any order, inside `fn[...]`.
const qualifier = `(${model.callableQualifiers.join('|')})`;
emit('# Callable qualifiers');
emit(`color green "\\<fn[[:space:]]*\\[[[:space:]]*${qualifier}([[:space:]]*,[[:space:]]*${qualifier})*[[:space:]]*\\]"`);
blank();

emitKeywords('Actor & concurrency', 'brightgreen', model.actors);
emitKeywords('Supervisor configuration', 'brightgreen',
  [...model.supervisor, ...model.restartPolicy, ...model.supervisorStrategy]);
emitKeywords('Wire protocol', 'green', model.wire);
emitKeywords('Machine keywords', 'green', model.machine);
emitKeywords('Other keywords', 'green', model.other);
emitKeywords('Retired keywords', 'red', model.retired);

// Contextual words whose spelling alone is syntax enough to colour.
emitKeywords('Contextual words', 'green', model.contextual);

emitKeywords('Types — primitives', 'brightblue',
  [...model.numericTypes, ...model.primitiveTypes]);
emitKeywords('Types — generic / collection / concurrency', 'brightblue',
  [...model.genericTypes, ...model.concurrencyTypes]);
emitKeywords('Traits', 'brightblue', model.traits);

// PascalCase type names
emit('# PascalCase type names');
emit('color brightblue "\\<[A-Z][a-zA-Z0-9_]*\\>"');
blank();

// Function definitions
emit('# Function definitions');
emit('color brightcyan "\\<fn +[a-zA-Z_][a-zA-Z0-9_]*"');
blank();

// Macros
emit('# Macro declarations, invocations and captures');
emit('color brightcyan "\\<macro +[a-zA-Z_][a-zA-Z0-9_]*|[a-zA-Z_][a-zA-Z0-9_]*!"');
emit('color brightmagenta "\\$[a-zA-Z_][a-zA-Z0-9_]*"');
blank();

// Attributes
emit('# Attributes');
emit('color magenta "#\\[[^\\]]*\\]"');
blank();

// Labels
emit('# Labels');
emit('color red "@[a-zA-Z_][a-zA-Z0-9_]*"');
blank();

// TODO/FIXME in comments
emit('# TODO/FIXME in comments');
emit('color brightyellow,cyan "\\<(TODO|FIXME|XXX|NOTE|HACK)\\>"');

// -- Write output ----------------------------------------------------------

mkdirSync(dirname(outputPath), { recursive: true });
writeFileSync(outputPath, lines.join('\n') + '\n');

console.log(`Generated nano syntax file (${lines.length} lines)`);
console.log('Done.');

// -- Helpers ---------------------------------------------------------------

function chunkArray(arr, size) {
  const chunks = [];
  for (let i = 0; i < arr.length; i += size) {
    chunks.push(arr.slice(i, i + size));
  }
  return chunks;
}
