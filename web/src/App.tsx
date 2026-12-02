import { EditorView } from '@codemirror/view';
import { BookOpen, Check, Download, Link, Monitor, Moon, Sun } from 'lucide-react';
import { useCallback, useEffect, useMemo, useRef, useState } from 'react';
import { Checker, type Finding, type InputProblem } from './checker';
import { FindingsPanel, type CheckState } from './components/FindingsPanel';
import { Group, Panel } from './components/Panels';
import { ResizeHandle } from './components/ResizeHandle';
import type { Problem } from './components/SldTreeView';
import { SldTreeView } from './components/SldTreeView';
import { Editor, rangeOf } from './editor/Editor';
import { prologLanguage, sldLanguage } from './editor/languages';
import { examples, firstExample } from './lib/examples';
import { THEMES, useTheme, type Theme } from './lib/theme';
import { fromHash, load, NO_FLAGS, save, shareUrl, type Flags, type Saved } from './lib/persist';
import { usePreview } from './usePreview';

const checker = new Checker({ wasmUrl: `${import.meta.env.BASE_URL}sldcheck.wasm` });
const REPO = 'https://github.com/melfkammholz/sldcheck';

/** What the page opens with: a shared link, else what was there last time, else an example. */
function initial(): Saved {
  const shared = fromHash(location.hash);
  if (shared) {
    // The link has done its work: from now on the texts are the reader's own, kept like any other.
    history.replaceState(null, '', location.pathname + location.search);
    return shared;
  }
  return load() ?? { program: firstExample.program, tree: firstExample.tree, flags: NO_FLAGS };
}

const asFinding = (p: InputProblem): Finding => ({ in: p.in, severity: 'error', code: p.in === 'tree' ? 'S001' : 'S002', line: p.line, column: p.column, message: p.message, ...(p.endLine !== undefined && p.endColumn !== undefined ? { endLine: p.endLine, endColumn: p.endColumn } : {}) });

/**
 * The program and the tree, the picture of the tree drawn again as it is typed, and the full check on request. The
 * parts that tie the editor to the picture come from the workbook (`ExerciseView.tsx`): the picture marks what the
 * cursor is at, a click in the picture goes to the line, and pointing at a node highlights its line.
 */
export function App() {
  const [start] = useState(initial);
  const [program, setProgram] = useState(start.program);
  const [tree, setTree] = useState(start.tree);
  const [flags, setFlags] = useState<Flags>(start.flags);
  const preview = usePreview(checker, program, tree);
  // Counts the times the texts were replaced as a whole (an example, a shared link): the picture then starts over.
  const [shown, setShown] = useState(0);
  const wide = useWide();

  // Kept as it is typed.
  useEffect(() => {
    const t = setTimeout(() => save({ program, tree, flags }), 300);
    return () => clearTimeout(t);
  }, [program, tree, flags]);

  // A shared link pasted into this tab.
  useEffect(() => {
    const onHash = () => {
      const s = fromHash(location.hash);
      if (!s) return;
      history.replaceState(null, '', location.pathname + location.search);
      setProgram(s.program);
      setTree(s.tree);
      setFlags(s.flags);
      setShown((n) => n + 1);
    };
    window.addEventListener('hashchange', onHash);
    return () => window.removeEventListener('hashchange', onHash);
  }, []);

  const [theme, setTheme] = useTheme();
  const [version, setVersion] = useState<string | null>(null);
  useEffect(() => {
    checker.version().then(setVersion, () => setVersion(null));
  }, []);

  // The line of the cursor in the tree, and a way to go to a place.
  const [cursorLine, setCursorLine] = useState(1);
  const cursorLineRef = useRef(1);
  const treeView = useRef<EditorView | null>(null);
  const programView = useRef<EditorView | null>(null);
  // A node or edge of the tree that is pointed at (or focused) highlights its line.
  const [hoverLine, setHoverLine] = useState<number | null>(null);
  const cursorExtension = useMemo(
    () =>
      EditorView.updateListener.of((u) => {
        if (!u.selectionSet && !u.docChanged) return;
        const line = u.state.doc.lineAt(u.state.selection.main.head).number;
        if (line !== cursorLineRef.current) {
          cursorLineRef.current = line;
          setCursorLine(line);
        }
      }),
    [],
  );

  const viewOf = (where: 'tree' | 'program') => (where === 'tree' ? treeView.current : programView.current);
  const jumpTo = (view: EditorView | null, line: number) => {
    if (!view) return;
    const at = view.state.doc.line(Math.min(Math.max(line, 1), view.state.doc.lines));
    view.dispatch({ selection: { anchor: at.from }, scrollIntoView: true });
    view.focus();
  };
  const select = (f: Finding) => {
    const view = viewOf(f.in);
    if (!view) return;
    const r = rangeOf(view.state.doc, f);
    view.dispatch({ selection: { anchor: r.from, head: r.to }, scrollIntoView: true });
    view.focus();
  };

  // The full check, on request. Its findings hold for the texts and flags it ran on.
  const [check, setCheck] = useState<CheckState>({ status: 'idle' });
  const [checked, setChecked] = useState<Saved | null>(null);
  const outdated = checked === null || checked.program !== program || checked.tree !== tree || checked.flags.allowAnonymous !== flags.allowAnonymous || checked.flags.requireAnswers !== flags.requireAnswers;
  const runCheck = useCallback(() => {
    const ran: Saved = { program, tree, flags };
    setCheck({ status: 'running' });
    void checker.run({ mode: 'check', program, tree, flags }).then((o) => {
      switch (o.kind) {
        case 'superseded':
          return;
        case 'findings':
          setCheck({ status: 'done', findings: o.findings });
          break;
        case 'syntax':
        case 'program':
          setCheck({ status: 'done', findings: [asFinding(o.problem)] });
          break;
        case 'failed':
          setCheck({ status: 'failed', message: o.message });
          break;
        case 'tree':
          setCheck({ status: 'failed', message: 'sldcheck printed a tree where findings were expected.' });
          break;
      }
      setChecked(ran);
    });
  }, [program, tree, flags]);

  // In the editors: the findings of the check while they hold, else the syntax error found while typing.
  const p = preview.problem;
  const findings = check.status === 'done' && !outdated ? check.findings : null;
  const treeMarks = useMemo(() => (findings ? findings.filter((f) => f.in === 'tree') : p?.in === 'tree' ? [asFinding(p)] : []), [findings, p]);
  const programMarks = useMemo(() => (findings ? findings.filter((f) => f.in === 'program') : p?.in === 'program' ? [asFinding(p)] : []), [findings, p]);
  const problems = useMemo<Problem[]>(() => (findings ?? []).filter((f) => f.in === 'tree').map((f) => ({ line: f.line, severity: f.severity })), [findings]);

  const [notice, setNotice] = useState<string | null>(null);
  useEffect(() => {
    if (!notice) return;
    const t = setTimeout(() => setNotice(null), 2500);
    return () => clearTimeout(t);
  }, [notice]);

  const share = async () => {
    const url = shareUrl({ program, tree, flags }, location.origin + location.pathname);
    try {
      await navigator.clipboard.writeText(url);
      setNotice('Link copied');
    } catch {
      window.prompt('Copy this link:', url);
    }
  };

  const [exampleName, setExampleName] = useState<string | null>(() => examples.find((e) => e.program === start.program && e.tree === start.tree)?.name ?? null);
  const openExample = (name: string) => {
    const e = examples.find((x) => x.name === name);
    if (!e) return;
    const own = !examples.some((x) => x.program === program && x.tree === tree);
    if (own && !window.confirm(`Replace your program and tree with the example “${name}”?`)) return;
    setProgram(e.program);
    setTree(e.tree);
    setExampleName(e.name);
    setShown((n) => n + 1);
  };

  const download = () => {
    const a = document.createElement('a');
    a.href = URL.createObjectURL(new Blob([tree], { type: 'text/plain;charset=utf-8' }));
    a.download = `${exampleName ?? 'tree'}.sld`;
    a.click();
    setTimeout(() => URL.revokeObjectURL(a.href), 0);
  };

  return (
    <div className="flex h-full flex-col">
      <header className="flex flex-wrap items-center gap-x-4 gap-y-2 border-b border-line bg-sheet px-4 py-2">
        <h1 className="flex items-baseline gap-2">
          <span className="font-mono text-[15px] font-semibold">sldcheck</span>
          {version ? <span className="font-mono text-xs text-ink-3">{version}</span> : null}
        </h1>
        <label className="flex items-center gap-2 text-[13px] text-ink-2">
          <span className="sr-only">Load an example</span>
          <select value="" onChange={(e) => openExample(e.target.value)} className="rounded-md border border-line bg-sheet px-2 py-1 text-[13px] text-ink hover:border-line-strong">
            <option value="" disabled>
              Examples…
            </option>
            {examples.map((e) => (
              <option key={e.name} value={e.name}>
                {e.name}
              </option>
            ))}
          </select>
        </label>
        <div className="ml-auto flex flex-wrap items-center gap-x-4 gap-y-2">
          <Flag label="Allow _ in the tree" title="--allow-anonymous: goals and rules in the tree may use _; it need not appear in a substitution" checked={flags.allowAnonymous} onChange={(v) => setFlags({ ...flags, allowAnonymous: v })} />
          <Flag label="Require answers" title="--require-answers: a proven node without its answer is an error, not a warning" checked={flags.requireAnswers} onChange={(v) => setFlags({ ...flags, requireAnswers: v })} />
          <button
            type="button"
            onClick={runCheck}
            title="Check the tree against the program (Ctrl+Enter)"
            className="inline-flex items-center gap-1.5 rounded-md bg-accent px-3 py-1 text-[13px] font-medium text-accent-ink hover:opacity-90"
          >
            <Check className="size-4" aria-hidden /> Check
          </button>
          <div className="flex items-center gap-1">
            <HeaderButton onClick={share} label="Copy a link to the program and the tree">
              <Link className="size-4" aria-hidden /> Share
            </HeaderButton>
            <HeaderButton onClick={download} label="Download the tree as .sld">
              <Download className="size-4" aria-hidden /> .sld
            </HeaderButton>
            <a href={`${REPO}/blob/main/NOTATION.md`} target="_blank" rel="noreferrer" className="inline-flex items-center gap-1.5 rounded-md px-2 py-1 text-[13px] text-ink-2 hover:bg-sunk hover:text-ink">
              <BookOpen className="size-4" aria-hidden /> Notation
            </a>
            <ThemeButton theme={theme} onChange={setTheme} />
          </div>
          <span role="status" className="min-w-0 text-xs text-done">
            {notice}
          </span>
        </div>
      </header>
      <main className="min-h-0 flex-1">
        <Group orientation={wide ? 'horizontal' : 'vertical'}>
          <Panel defaultSize="50" minSize="20">
            <Group orientation="vertical">
              <Panel defaultSize="60" minSize="15">
                <Pane title="SLD tree">
                  <Editor
                    value={tree}
                    onChange={setTree}
                    language={sldLanguage}
                    label="SLD tree"
                    diagnostics={treeMarks}
                    onSubmit={runCheck}
                    extensions={cursorExtension}
                    hoverLine={hoverLine}
                    onView={(v) => (treeView.current = v)}
                  />
                </Pane>
              </Panel>
              <ResizeHandle direction="column" />
              <Panel defaultSize="40" minSize="15">
                <Pane title="Program">
                  <Editor value={program} onChange={setProgram} language={prologLanguage} label="Prolog program" diagnostics={programMarks} onSubmit={runCheck} onView={(v) => (programView.current = v)} />
                </Pane>
              </Panel>
            </Group>
          </Panel>
          <ResizeHandle direction={wide ? 'row' : 'column'} />
          <Panel defaultSize="50" minSize="20">
            <Group orientation="vertical">
              <Panel defaultSize="72" minSize="20">
                <div className="flex h-full min-w-0 flex-col bg-sheet">
                  <div className="min-h-0 flex-1">
                    <SldTreeView tree={preview.tree} stale={preview.stale} problems={problems} cursorLine={cursorLine} source={tree} reset={shown} onSelectLine={(l) => jumpTo(treeView.current, l)} onHoverLine={setHoverLine} />
                  </div>
                  {p || preview.failure ? (
                    <button type="button" className="border-t border-line bg-sunk/60 px-4 py-2 text-left font-mono text-xs text-danger" onClick={() => p && jumpTo(viewOf(p.in), p.line)}>
                      {p ? `${p.in === 'tree' ? 'Tree' : 'Program'}, line ${p.line}, column ${p.column}: ${p.message}` : preview.failure}
                    </button>
                  ) : null}
                </div>
              </Panel>
              <ResizeHandle direction="column" />
              <Panel defaultSize="28" minSize="8">
                <FindingsPanel check={check} outdated={outdated} onSelect={select} />
              </Panel>
            </Group>
          </Panel>
        </Group>
      </main>
    </div>
  );
}

function Pane({ title, children }: { title: string; children: React.ReactNode }) {
  return (
    <section className="flex h-full min-h-0 min-w-0 flex-col bg-sheet">
      <h2 className="border-b border-line px-4 py-1.5 text-xs font-medium uppercase tracking-wide text-ink-3">{title}</h2>
      <div className="min-h-0 flex-1">{children}</div>
    </section>
  );
}

function Flag({ label, title, checked, onChange }: { label: string; title: string; checked: boolean; onChange: (v: boolean) => void }) {
  return (
    <label title={title} className="flex cursor-pointer items-center gap-1.5 text-[13px] text-ink-2">
      <input type="checkbox" className="wb-check" checked={checked} onChange={(e) => onChange(e.target.checked)} />
      {label}
    </label>
  );
}

function HeaderButton({ onClick, label, children }: { onClick: () => void; label: string; children: React.ReactNode }) {
  return (
    <button type="button" onClick={onClick} title={label} aria-label={label} className="inline-flex items-center gap-1.5 rounded-md px-2 py-1 text-[13px] text-ink-2 hover:bg-sunk hover:text-ink">
      {children}
    </button>
  );
}

const THEME_ICON = { system: Monitor, light: Sun, dark: Moon };

/** Goes round system, light and dark; shows the one chosen. */
function ThemeButton({ theme, onChange }: { theme: Theme; onChange: (t: Theme) => void }) {
  const next = THEMES[(THEMES.indexOf(theme) + 1) % THEMES.length]!;
  const Icon = THEME_ICON[theme];
  return (
    <HeaderButton onClick={() => onChange(next)} label={`Theme: ${theme} (switch to ${next})`}>
      <Icon className="size-4" aria-hidden />
    </HeaderButton>
  );
}

/** Wide enough for the editors and the picture side by side. */
function useWide() {
  const query = '(min-width: 768px)';
  const [wide, setWide] = useState(() => matchMedia(query).matches);
  useEffect(() => {
    const m = matchMedia(query);
    const on = () => setWide(m.matches);
    m.addEventListener('change', on);
    return () => m.removeEventListener('change', on);
  }, []);
  return wide;
}
