import { StreamLanguage, type StreamParser, type StringStream } from '@codemirror/language';
import { tagHighlighter, tags as t } from '@lezer/highlight';

// From the workbook (`web/src/lib/highlighter.ts`): only the two languages of this page, Prolog and the SLD notation.

/** Maps token types to the same `.tok-*` classes the editor uses, styled in `styles.css`. */
export const classHighlighter = tagHighlighter([
  { tag: [t.keyword, t.controlKeyword, t.definitionKeyword, t.moduleKeyword, t.operatorKeyword, t.modifier, t.self, t.null], class: 'tok-keyword' },
  { tag: [t.typeName, t.className, t.namespace, t.tagName, t.meta], class: 'tok-type' },
  { tag: [t.string, t.special(t.string), t.character, t.regexp, t.attributeValue], class: 'tok-string' },
  { tag: [t.number, t.integer, t.float, t.bool, t.atom], class: 'tok-number' },
  { tag: [t.comment, t.lineComment, t.blockComment, t.docComment], class: 'tok-comment' },
  { tag: [t.definition(t.variableName), t.function(t.variableName), t.standard(t.variableName), t.propertyName, t.attributeName, t.labelName], class: 'tok-def' },
  { tag: [t.operator, t.punctuation], class: 'tok-op' },
  { tag: t.escape, class: 'tok-op' },
]);

/** The Prolog tokenizer: enough for readable highlighting of facts, rules and queries. */
function prologToken(stream: StringStream, state: { block: boolean }): string | null {
  if (state.block) {
    if (stream.skipTo('*/')) {
      stream.match('*/');
      state.block = false;
    } else stream.skipToEnd();
    return 'comment';
  }
  if (stream.eatSpace()) return null;
  if (stream.match('/*')) {
    state.block = true;
    return 'comment';
  }
  if (stream.eat('%')) {
    stream.skipToEnd();
    return 'comment';
  }
  const q = stream.peek();
  if (q === '"' || q === "'" || q === '`') {
    stream.next();
    let escaped = false;
    let c: string | void;
    while ((c = stream.next()) != null) {
      if (c === q && !escaped) break;
      escaped = !escaped && c === '\\';
    }
    return q === "'" ? 'atom' : 'string';
  }
  if (stream.match(/^\d+(\.\d+)?([eE][+-]?\d+)?/)) return 'number';
  if (stream.match(/^[A-Z_][A-Za-z0-9_]*/)) return 'variableName';
  if (stream.match(/^[a-z][A-Za-z0-9_]*/)) return stream.match(/^(?=\()/, false) ? 'variableName.function' : 'atom';
  if (stream.match(/^(:-|-->|\\\+|=\.\.|=:=|=\\=|\\==|==|=<|>=|=|<|>|is\b|->|;|\|)/)) return 'operator';
  stream.next();
  return 'punctuation';
}

const prolog: StreamParser<{ block: boolean }> = {
  startState: () => ({ block: false }),
  token: prologToken,
  languageData: { commentTokens: { line: '%', block: { open: '/*', close: '*/' } } },
};

/**
 * The notation of SLD trees (https://github.com/melfkammholz/sldcheck): lines starting with `?-` are nodes, lines
 * starting with `|` are steps, and what they contain is Prolog. The bars that give the tree its structure are
 * operators, so they recede; the words of the notation are keywords; the names of nodes (`@c`) and the numbers of
 * clauses (`#2`) are marked where they stand.
 */
const sld: StreamParser<{ block: boolean; line: 'node' | 'step' | 'other' | null }> = {
  startState: () => ({ block: false, line: null }),
  token(stream, state) {
    if (stream.sol()) state.line = null;
    if (state.block) return prologToken(stream, state);
    if (stream.eatSpace()) return null;
    // The first thing on a line says what kind of line it is.
    if (state.line === null) {
      if (stream.match('?-')) {
        state.line = 'node';
        return 'operator';
      }
      if (stream.peek() === '|' && !stream.match(/^\|->/, false)) {
        stream.next();
        state.line = 'step';
        return 'operator';
      }
      state.line = 'other';
    }
    if (stream.match(/^@[A-Za-z0-9_]+/)) return 'typeName';
    if (stream.match('|->')) return 'operator';
    if (stream.eat('!')) return 'keyword';
    if (state.line === 'step') {
      // As in the notation: not a word of a longer name, and not the start of a term such as `fails(x)` or `by.`.
      if (stream.match(/^(?:pruned|builtin|fails|by)(?![A-Za-z0-9_(.])/) || stream.match(/^no\s+rule(?![A-Za-z0-9_(.])/)) return 'keyword';
      if (stream.match(/^#\d+/)) return 'number';
    }
    return prologToken(stream, state);
  },
  languageData: { commentTokens: { line: '%', block: { open: '/*', close: '*/' } } },
};

export const prologLanguage = StreamLanguage.define(prolog);
export const sldLanguage = StreamLanguage.define(sld);
