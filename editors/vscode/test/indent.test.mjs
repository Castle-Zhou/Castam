import test from 'node:test';
import assert from 'node:assert/strict';
import { computeEnterTargetIndent, computeUnclosedDelimiterDepth } from '../src/indent.ts';

test('computeUnclosedDelimiterDepth counts {, [, ( ignoring strings, chars, comments', () => {
  assert.equal(computeUnclosedDelimiterDepth('x = { a = 1 }'), 0);
  assert.equal(computeUnclosedDelimiterDepth('impl Show(T) = {\n  show = x => x'), 1);
  assert.equal(computeUnclosedDelimiterDepth('xs = [\n  { a = 1 }'), 1);
  assert.equal(computeUnclosedDelimiterDepth("if c == '{' then \"[\" // (\n/* { */"), 0);
});

test('Enter at end of else branch single-line record outdents to top-level (screenshot case)', () => {
  const lines = [
    'advance = (c: Char, lexer: LexState) =>',
    "  if c == '\\n' then",
    '    { ...lexer, line = lexer.line + 1, col = 0 }',
    '  else',
    '    { ...lexer, col = lexer.col + 1 }'
  ];
  assert.equal(computeEnterTargetIndent(lines, 2, true), '');
});

test('Enter at end of then branch aligns with if for typing else', () => {
  const lines = [
    'advance = (c: Char, lexer: LexState) =>',
    "  if c == '\\n' then",
    '    { ...lexer, line = lexer.line + 1, col = 0 }'
  ];
  assert.equal(computeEnterTargetIndent(lines, 2, true), '  ');
});

test('Enter at end of else branch inside impl/mutual outdents to enclosing brace depth', () => {
  const lines = [
    'impl Show(T) = {',
    '  show = x =>',
    '    if x then',
    '      "yes"',
    '    else',
    '      "no"'
  ];
  assert.equal(computeEnterTargetIndent(lines, 2, true), '  ');
});

test('Enter after nested if/then/else inside outer then aligns with outer if', () => {
  const lines = [
    'f = (a: Bool, b: Bool) =>',
    '  if a then',
    '    if b then',
    '      1',
    '    else',
    '      2'
  ];
  assert.equal(computeEnterTargetIndent(lines, 2, true), '  ');
});

test('Enter after multiline record closing brace in then aligns with if', () => {
  const lines = [
    'f = (index: Int) =>',
    '  if index == 0 then',
    '    {',
    '      changed = True',
    '    }'
  ];
  assert.equal(computeEnterTargetIndent(lines, 2, true), '  ');
});

test('Enter after standalone closing brace at top-level returns empty indent', () => {
  const lines = [
    'impl Show(T) = {',
    '  show = x => "ok"',
    '}'
  ];
  assert.equal(computeEnterTargetIndent(lines, 2, true), '');
});

test('Enter after single-line record inside list keeps list indent', () => {
  const lines = [
    'xs = [',
    '  { a = 1 },',
    '  { b = 2 }'
  ];
  assert.equal(computeEnterTargetIndent(lines, 2, true), undefined);
});

test('Enter after pattern branch does not outdent', () => {
  const lines = [
    'show =',
    '  @A => { a = 1 }'
  ];
  assert.equal(computeEnterTargetIndent(lines, 2, true), undefined);
});

test('Enter on blank line does not override indent', () => {
  assert.equal(computeEnterTargetIndent(['x = 1', '  '], 2, true), undefined);
});
