import { setDiagnostics, type Diagnostic as CmDiagnostic } from '@codemirror/lint';
import { EditorState, Prec, StateEffect, StateField, type Extension } from '@codemirror/state';
import { Decoration, EditorView, keymap, type DecorationSet } from '@codemirror/view';
import { useEffect, useLayoutEffect, useRef } from 'react';
import type { Finding } from '../checker';
import { baseExtensions } from './setup';

// From the workbook (`web/src/components/CodeMirrorEditor.tsx`): the parts this page uses.

export interface EditorProps {
  value: string;
  onChange: (text: string) => void;
  language: Extension;
  /** Shown in the gutter and under the text. Positions are 1-based, as sldcheck prints them. */
  diagnostics?: Finding[];
  placeholder?: string;
  /** Ctrl/Cmd+Enter */
  onSubmit?: () => void;
  label: string;
  /** The CodeMirror view, for moving the cursor from outside. Null when it goes. */
  onView?: (view: EditorView | null) => void;
  /** More behaviour. Read once, when the editor is made. */
  extensions?: Extension;
  /** A line to highlight, because something elsewhere that stands for it is pointed at. Not scrolled to. */
  hoverLine?: number | null;
}

const setHoverLine = StateEffect.define<number | null>();
const hoverLineMark = Decoration.line({ class: 'cm-hoverLine' });
/** The highlighted line; it goes away when its line is edited away. */
const hoverLineField = StateField.define<DecorationSet>({
  create: () => Decoration.none,
  update(deco, tr) {
    deco = deco.map(tr.changes);
    for (const e of tr.effects) {
      if (!e.is(setHoverLine)) continue;
      const n = e.value;
      deco = n !== null && n >= 1 && n <= tr.state.doc.lines ? Decoration.set([hoverLineMark.range(tr.state.doc.line(n).from)]) : Decoration.none;
    }
    return deco;
  },
  provide: (f) => EditorView.decorations.from(f),
});

/** Where a finding is in the document, clamped to it. Without an end, it covers the rest of its word, or one character. */
export function rangeOf(doc: EditorState['doc'], d: Finding): { from: number; to: number } {
  const line = doc.line(Math.min(Math.max(d.line, 1), doc.lines));
  const from = Math.min(line.from + Math.max(d.column - 1, 0), line.to);
  let to: number;
  if (d.endLine !== undefined && d.endColumn !== undefined) {
    const endLine = doc.line(Math.min(Math.max(d.endLine, 1), doc.lines));
    to = Math.min(endLine.from + Math.max(d.endColumn - 1, 0), endLine.to);
  } else {
    const word = /^[\w?:-]+/.exec(line.text.slice(from - line.from));
    to = from + (word ? word[0].length : 1);
  }
  if (to <= from) to = from + 1;
  return { from: Math.min(from, doc.length), to: Math.min(to, doc.length) };
}

/** A CodeMirror view behind React. `value` is the source of truth: when it differs from the document, the document is replaced. */
export function Editor({ value, onChange, language, diagnostics, placeholder, onSubmit, label, onView, extensions, hoverLine }: EditorProps) {
  const host = useRef<HTMLDivElement>(null);
  const view = useRef<EditorView | null>(null);
  const onChangeRef = useRef(onChange);
  const onSubmitRef = useRef(onSubmit);
  const onViewRef = useRef(onView);
  onChangeRef.current = onChange;
  onSubmitRef.current = onSubmit;
  onViewRef.current = onView;

  useLayoutEffect(() => {
    const v = new EditorView({
      parent: host.current!,
      state: EditorState.create({
        doc: value,
        extensions: [
          baseExtensions({ language, ...(placeholder ? { placeholder } : {}) }),
          extensions ?? [],
          hoverLineField,
          Prec.highest(
            keymap.of([
              {
                key: 'Mod-Enter',
                run: () => {
                  onSubmitRef.current?.();
                  return !!onSubmitRef.current;
                },
              },
            ]),
          ),
          EditorView.contentAttributes.of({ 'aria-label': label, spellcheck: 'false', autocapitalize: 'off', autocorrect: 'off' }),
          EditorView.updateListener.of((u) => {
            if (u.docChanged) onChangeRef.current(u.state.doc.toString());
          }),
        ],
      }),
    });
    view.current = v;
    onViewRef.current?.(v);
    return () => {
      v.destroy();
      view.current = null;
      onViewRef.current?.(null);
    };
    // The view is made once per mount; props that change later are applied below.
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [language]);

  useEffect(() => {
    const v = view.current;
    if (v && v.state.doc.toString() !== value) v.dispatch({ changes: { from: 0, to: v.state.doc.length, insert: value } });
  }, [value]);

  useEffect(() => {
    const v = view.current;
    if (!v) return;
    const out: CmDiagnostic[] = (diagnostics ?? []).map((d) => ({ ...rangeOf(v.state.doc, d), severity: d.severity, message: d.message, source: d.code }));
    v.dispatch(setDiagnostics(v.state, out));
    // Positions refer to the text that was checked; CodeMirror maps them through later edits.
  }, [diagnostics]);

  useEffect(() => {
    view.current?.dispatch({ effects: setHoverLine.of(hoverLine ?? null) });
  }, [hoverLine]);

  // `isolate`: CodeMirror's own panels and tooltips use high z-indexes, which must not reach what is drawn above.
  return <div ref={host} className="isolate h-full min-h-0 overflow-hidden" />;
}
