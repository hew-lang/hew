#!/usr/bin/env node

/**
 * Vim Syntax File Patcher for Hew
 *
 * Reads the canonical syntax-data.json and patches `syn keyword` groups in
 * hew.vim between `" @sync:<category>` markers.
 *
 * For each `" @sync:<category>` marker, replaces the following `syn keyword`
 * line(s) (until the next blank line, comment-only line, or marker) with
 * regenerated keyword lists from syntax-data.json.
 *
 * Supported categories:
 *   control_flow, declarations, actors, supervisor, wire, machine, other,
 *   logical, none, supervisor_config, contextual, callable_qualifiers, types,
 *   operators, duration_suffixes
 *
 * Usage: node tools/downstream/patch-vim-syntax.mjs [HEW_VIM_PATH]
 *
 * Environment variables:
 *   HEW_SYNTAX_DATA   Path to syntax-data.json
 *                      (default: REPO_ROOT/docs/syntax-data.json)
 *   HEW_VIM_HEW       Path to vim-hew repo
 *                      (default: REPO_ROOT/../vim-hew)
 */

import { readFileSync, writeFileSync, existsSync } from 'fs';
import { resolve, dirname } from 'path';
import { fileURLToPath } from 'url';
import { loadSyntaxModel } from './syntax-model.mjs';

const __dirname = dirname(fileURLToPath(import.meta.url));
const REPO_ROOT = resolve(__dirname, '../..');

const syntaxDataPath = process.env.HEW_SYNTAX_DATA
  || resolve(REPO_ROOT, 'docs/syntax-data.json');
const vimHewDir = process.env.HEW_VIM_HEW
  || resolve(REPO_ROOT, '..', 'vim-hew');
const syntaxFilePath = process.argv[2]
  || resolve(vimHewDir, 'syntax/hew.vim');

// -- Validate inputs -------------------------------------------------------

if (!existsSync(syntaxFilePath)) {
  console.error(`Error: hew.vim not found at ${syntaxFilePath}`);
  console.error('Set HEW_VIM_HEW env var or pass the path as an argument.');
  process.exit(1);
}

console.log(`Reading syntax data from: ${syntaxDataPath}`);
console.log(`Patching vim syntax at:   ${syntaxFilePath}\n`);

const model = loadSyntaxModel(syntaxDataPath);
const originalSource = readFileSync(syntaxFilePath, 'utf8');

// -- Category → { group, keywords[] } mapping -----------------------------
// Each category produces one or more `syn keyword <group> <words...>` lines.
// A group is a union of whole categories of syntax-data.json.

const categoryMap = {
  control_flow: { group: 'hewControl', keywords: model.control },
  declarations: {
    group: 'hewDecl',
    keywords: [...model.declarations, ...model.pointerMutability],
  },
  actors: { group: 'hewActor', keywords: model.actors },
  supervisor: { group: 'hewSupervisor', keywords: model.supervisor },
  wire: { group: 'hewWire', keywords: [...model.wire, ...model.wireFieldQualifiers] },
  machine: { group: 'hewMachine', keywords: model.machine },
  other: { group: 'hewOther', keywords: model.other },
  retired: { group: 'hewRetired', keywords: model.retired },
  logical: { group: 'hewBool', keywords: model.logical },
  none: { group: 'hewNone', keywords: model.none },
  supervisor_config: {
    group: 'hewStrategy',
    keywords: () => [
      { words: [...model.restartPolicy, ...model.supervisorStrategy] },
      { words: model.overflowConstants },
    ],
  },
  // Contextual words are coloured where their spelling alone is syntax. The
  // wire field qualifiers are coloured with the wire group instead.
  contextual: {
    group: 'hewContextual',
    keywords: model.contextual.filter(w => !model.wireFieldQualifiers.includes(w)
      && !model.overflowConstants.includes(w)),
  },
  callable_qualifiers: {
    group: 'hewCallableCapability',
    keywords: model.callableQualifiers,
    suffix: 'contained',
  },
  types: {
    group: 'hewType',
    keywords: () => [
      { words: model.numericTypes },
      { words: model.primitiveTypes },
      { words: model.genericTypes },
      { words: model.concurrencyTypes },
      { words: model.traits },
    ],
  },
};

// Categories written as one `syn match` pattern rather than keyword lines.

/** Escape a literal spelling for a magic Vim pattern. */
function vimLiteral(text) {
  return text.replace(/[.*~[\]^$\\]/g, '\\$&');
}

const longestFirst = (a, b) => b.length - a.length || a.localeCompare(b);

/**
 * Operators, longest first so a longer spelling wins at its position. A
 * spelling that begins a comment opener (`/` before `//` and `/*`) does not
 * match there.
 */
function operatorPattern() {
  const styles = model.data.comment_styles;
  const openers = [styles.line, styles.block_start];
  const spellings = [...new Set(Object.values(model.operators).flat())].sort(longestFirst);
  return spellings.map(spelling => {
    const rests = openers
      .filter(opener => opener.length > spelling.length && opener.startsWith(spelling))
      .map(opener => vimLiteral(opener.slice(spelling.length)));
    const guard = rests.length ? `\\%(${rests.join('\\|')}\\)\\@!` : '';
    return vimLiteral(spelling) + guard;
  }).join('\\|');
}

function durationPattern() {
  const suffixes = [...model.durationSuffixes].sort(longestFirst).map(vimLiteral);
  return `\\<[0-9][0-9_]*\\%(\\.[0-9][0-9_]*\\)\\?\\%(${suffixes.join('\\|')}\\)\\>`;
}

const matchMap = {
  operators: { group: 'hewOperator', pattern: operatorPattern },
  duration_suffixes: { group: 'hewNumber', pattern: durationPattern },
};

// -- Patch logic -----------------------------------------------------------

const lines = originalSource.split('\n');
const output = [];
const changes = [];

let i = 0;
while (i < lines.length) {
  const line = lines[i];
  // `" @sync:<category> !word ...` leaves the named words to rules the file
  // writes by hand.
  const markerMatch = line.match(/^"\s*@sync:(\w+)((?:\s+!\w+)*)\s*$/);

  if (!markerMatch) {
    output.push(line);
    i++;
    continue;
  }

  const category = markerMatch[1];
  const omitted = markerMatch[2].split(/\s+!/).filter(Boolean);
  const config = categoryMap[category];
  const matchConfig = matchMap[category];

  if (matchConfig) {
    output.push(line);
    i++;
    while (i < lines.length && lines[i].startsWith(`syn match   ${matchConfig.group} `)) i++;
    output.push(`syn match   ${matchConfig.group.padEnd(14)} "${matchConfig.pattern()}"`);
    changes.push(category);
    continue;
  }

  if (!config) {
    console.warn(`  ? Unknown @sync category: ${category} (preserved as-is)`);
    output.push(line);
    i++;
    continue;
  }

  // Keep the marker line
  output.push(line);
  i++;

  // Skip old `syn keyword`/`syn match` lines until next blank line, marker, or non-syn line
  while (i < lines.length) {
    const nextLine = lines[i];
    // Stop at blank lines, new markers, or non-syn comment lines (that aren't blank)
    if (nextLine.trim() === '') break;
    if (/^"\s*@sync:/.test(nextLine)) break;
    // Stop at lines that aren't syn keyword/match for this group and aren't comments
    if (!nextLine.startsWith('syn ') && !nextLine.startsWith('" ')) break;
    // Skip syn lines and inline comments
    i++;
  }

  // Generate new keyword lines
  const group = config.group;
  const maxLineWidth = 78;
  const prefix = `syn keyword ${group}`;
  // Pad to align keywords at a consistent column (original uses varying padding)
  const paddedPrefix = prefix.length < 23 ? prefix.padEnd(23) : prefix + ' ';

  const keep = words => words.filter(w => !omitted.includes(w));
  if (typeof config.keywords === 'function') {
    // Multi-group output (e.g., types, supervisor_config)
    const groups = config.keywords();
    for (const g of groups) {
      output.push(formatKeywordLine(paddedPrefix, keep(g.words), maxLineWidth));
    }
  } else {
    // Chunk keywords into lines of reasonable width
    // Vim applies an option such as `contained` to one command at a time.
    const suffix = config.suffix ? ` ${config.suffix}` : '';
    const commands = formatKeywordLine(paddedPrefix, keep(config.keywords), maxLineWidth - suffix.length);
    for (const command of commands.split('\n')) {
      output.push(command + suffix);
    }
  }

  // Add extra lines if defined
  if (config.extraLines) {
    for (const extra of config.extraLines) {
      output.push(extra);
    }
  }

  changes.push(category);
}

// -- Format helper ---------------------------------------------------------

function formatKeywordLine(prefix, words, maxWidth) {
  // If all words fit on one line, use one line
  const oneLine = `${prefix} ${words.join(' ')}`;
  if (oneLine.length <= maxWidth) {
    return oneLine;
  }

  // Otherwise split across multiple lines
  const lines = [];
  let current = prefix;
  for (const word of words) {
    const candidate = current + ' ' + word;
    if (candidate.length > maxWidth && current !== prefix) {
      lines.push(current);
      current = prefix + ' ' + word;
    } else {
      current = candidate;
    }
  }
  if (current !== prefix) {
    lines.push(current);
  }
  return lines.join('\n');
}

// -- Write output ----------------------------------------------------------

const result = output.join('\n');

if (result === originalSource) {
  console.log('No changes needed — hew.vim already in sync.');
} else {
  writeFileSync(syntaxFilePath, result);
  console.log(`Patched ${changes.length} @sync section(s):`);
  for (const c of changes) {
    console.log(`  ~ @sync:${c}`);
  }
}

console.log('\nDone.');
