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
import { loadSyntaxModel } from './syntax-model.mjs';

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

const model = loadSyntaxModel(syntaxDataPath);
const syntaxData = model.data;
const templateText = readFileSync(templatePath, 'utf8');
const grammar = JSON.parse(templateText);
const originalGrammar = JSON.stringify(grammar);

// -- Scope groups ----------------------------------------------------------
// Each TextMate scope is a union of whole categories of syntax-data.json.
// `mut` (pointer_mutability) is written only in raw-pointer types, so the
// meta.type.pointer.raw.hew rule below carries it; listing it in a general
// keyword scope would colour a spelling no valid construct reaches.

const keywordGroups = {
  'keyword.control.hew': model.control,
  'keyword.declaration.hew': model.declarations,
  'keyword.actor.hew': model.actors,
  'keyword.supervisor.hew': model.supervisor,
  'constant.language.strategy.hew': [...model.restartPolicy, ...model.supervisorStrategy],
  'keyword.wire.hew': model.wire,
  'keyword.control.machine.hew': model.machine,
  'keyword.other.hew': model.other,
  'constant.language.boolean.hew': model.logical,
};

const scopedKeywordCategories = [
  'control_flow', 'declarations', 'actors', 'supervisor', 'restart_policy',
  'supervisor_strategy', 'wire', 'wire_field', 'machine', 'other', 'logical',
  'retired',
];
const unscopedKeywordCategories = ['pointer_mutability'];

const typeGroups = {
  'constant.language.none.hew': model.none,
  'storage.type.numeric.hew': model.numericTypes,
  'storage.type.primitive.hew': model.primitiveTypes,
  'storage.type.generic.hew': model.genericTypes,
  'storage.type.concurrency.hew': model.concurrencyTypes,
  'storage.type.trait.hew': model.traits,
};

// Contextual words whose spelling alone is syntax enough to colour. The
// parser marks the others (`structural`, `attribute`) as names everywhere an
// editor cannot see its clause; the language server colours those where the
// parser reads them.
const contextualGroup = {
  'variable.language.contextual.hew': model.contextual,
  // Inside `fn[...]`, the qualifiers the callable-capability rule colours.
  'keyword.callable-capability.hew': model.callableQualifiers,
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
    // A bare identifier named interface is ordinary Hew. Give the word
    // declaration scope only before an actor-style type name.
    if (pattern.comment === 'Actor declaration') {
      pattern.match = String.raw`\b(actor|interface)\s+([A-Z][a-zA-Z0-9_]*)`;
    }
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

// Retired keywords stay reserved, and the parser answers each with a
// migration diagnostic. They share the invalid.removed.hew scope with the
// hand-written retired spellings, so one generated rule, found by its
// comment, carries them first in the keyword repository.
const RETIRED_COMMENT = 'Retired keywords (generated): reserved, with a migration diagnostic';
{
  const keywordPatterns = grammar.repository.keywords.patterns;
  const retiredPattern = {
    comment: RETIRED_COMMENT,
    name: 'invalid.removed.hew',
    match: buildRegex(model.retired),
  };
  const existing = keywordPatterns.findIndex(p => p.comment === RETIRED_COMMENT);
  if (existing >= 0) {
    if (keywordPatterns[existing].match !== retiredPattern.match) {
      changes.push({
        scope: 'invalid.removed.hew', path: 'repository.keywords',
        oldMatch: keywordPatterns[existing].match, newMatch: retiredPattern.match,
        action: 'updated',
      });
    }
    keywordPatterns[existing] = retiredPattern;
  } else {
    keywordPatterns.unshift(retiredPattern);
    changes.push({
      scope: 'invalid.removed.hew', path: 'repository.keywords',
      newMatch: retiredPattern.match, action: 'added',
    });
  }
}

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

// -- Literals and operators -----------------------------------------------

function escapeRegex(text) {
  return text.replace(/[.*+?^${}()|[\]\\\/-]/g, '\\$&');
}

const longestFirst = (a, b) => b.length - a.length || a.localeCompare(b);

// Hew treats `////` and longer runs as ordinary line comments; only `///`
// (not followed by `/`) begins an item doc comment.
const docCommentRule = grammar.repository.comments?.patterns?.find(
  pattern => pattern.name === 'comment.line.documentation.hew');
if (docCommentRule) {
  const docPrefix = syntaxData.comment_styles.doc;
  const docChar = docPrefix.slice(-1);
  const newMatch = `${docPrefix}(?!${docChar}).*$`;
  if (docCommentRule.match !== newMatch) {
    changes.push({
      action: 'updated',
      scope: docCommentRule.name,
      path: 'repository.comments.patterns',
      oldMatch: docCommentRule.match,
      newMatch,
    });
    docCommentRule.match = newMatch;
  }
}

// Block comments nest only with block comments; including all `#comments`
// lets a `//` line rule inside `/* //// */ fn x() {}` swallow `*/`.
const blockCommentPatterns = grammar.repository.comments?.patterns;
const blockCommentIdx = blockCommentPatterns?.findIndex(
  pattern => pattern.name === 'comment.block.hew');
if (blockCommentIdx !== undefined && blockCommentIdx >= 0) {
  const blockRule = blockCommentPatterns[blockCommentIdx];
  const includesAllComments = blockRule.patterns?.some(p => p.include === '#comments');
  if (includesAllComments) {
    changes.push({
      action: 'updated',
      scope: 'comment.block.hew',
      path: 'repository.block-comment',
      oldMatch: 'include #comments',
      newMatch: 'include #block-comment',
    });
    grammar.repository['block-comment'] = {
      name: 'comment.block.hew',
      begin: blockRule.begin,
      end: blockRule.end,
      patterns: [{ include: '#block-comment' }],
    };
    blockCommentPatterns[blockCommentIdx] = { include: '#block-comment' };
  }
}

// A raw pointer is `*const T` or `*<pointer mutability> T`.
const pointerRule = grammar.repository.types.patterns.find(
  pattern => pattern.name === 'meta.type.pointer.raw.hew');
pointerRule.match = `(\\*)\\s*(${['const', ...model.pointerMutability].join('|')})\\b`;

const durationRule = grammar.repository.numbers.patterns.find(
  pattern => pattern.name === 'constant.numeric.duration.hew');
durationRule.match = `\\b[0-9][0-9_]*(\\.[0-9][0-9_]*)?(${
  [...model.durationSuffixes].sort(longestFirst).map(escapeRegex).join('|')})\\b`;

// One rule per spelling length and category, longest first: at any position
// the longest operator wins whichever categories its prefixes belong to.
// Structural spellings (`::`, `#[`, `$`, a path's `.`) meet their own rules
// earlier in the top-level order.
const operatorRules = Object.entries(model.operators)
  .flatMap(([category, spellings]) => spellings.map(spelling => ({ category, spelling })))
  .sort((a, b) => b.spelling.length - a.spelling.length || a.category.localeCompare(b.category));
const operatorPatterns = [];
for (const { category, spelling } of operatorRules) {
  const name = `keyword.operator.${category}.hew`;
  const last = operatorPatterns[operatorPatterns.length - 1];
  if (last && last.name === name && last.length === spelling.length) {
    last.spellings.push(spelling);
  } else {
    operatorPatterns.push({ name, length: spelling.length, spellings: [spelling] });
  }
}
grammar.repository.operators = {
  comment: 'Generated from the operator categories of syntax-data.json.',
  patterns: operatorPatterns.map(({ name, spellings }) => ({
    name,
    match: spellings.map(escapeRegex).join('|'),
  })),
};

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
// Every keyword category of the data must be scoped, or named as deliberately
// left to a dedicated rule in the template.

const categories = Object.keys(model.kw);
const unassigned = categories.filter(
  c => !scopedKeywordCategories.includes(c) && !unscopedKeywordCategories.includes(c));
if (unassigned.length > 0) {
  console.log(`\u26a0 Keyword categories not assigned to any grammar scope: ${unassigned.join(', ')}\n`);
}

console.log('Done.');
