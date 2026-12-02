import { clsx } from 'clsx';
import { CircleAlert, CircleCheck, Info, LoaderCircle, TriangleAlert } from 'lucide-react';
import type { Finding } from '../checker';

/** Where the check is. `findings` are for the texts as they were when it ran. */
export type CheckState =
  | { status: 'idle' }
  | { status: 'running' }
  | { status: 'done'; findings: Finding[] }
  | { status: 'failed'; message: string };

interface Props {
  check: CheckState;
  /** The texts or the flags changed since the check. */
  outdated: boolean;
  onSelect: (f: Finding) => void;
}

const ORDER = { error: 0, warning: 1, info: 2 } as const;
const ICON = { error: CircleAlert, warning: TriangleAlert, info: Info } as const;
const COLOUR = { error: 'text-danger', warning: 'text-warn', info: 'text-ink-3' } as const;

const plural = (n: number, word: string) => `${n} ${word}${n === 1 ? '' : 's'}`;

/** What the last check found, a line each. A click goes to where it is. */
export function FindingsPanel({ check, outdated, onSelect }: Props) {
  const findings = check.status === 'done' ? [...check.findings].sort((a, b) => (a.in === b.in ? 0 : a.in === 'program' ? -1 : 1) || ORDER[a.severity] - ORDER[b.severity] || a.line - b.line || a.column - b.column) : [];
  const count = (s: Finding['severity']) => findings.filter((f) => f.severity === s).length;

  let summary: React.ReactNode;
  switch (check.status) {
    case 'idle':
      summary = <span className="text-ink-3">Not checked yet.</span>;
      break;
    case 'running':
      summary = (
        <span className="inline-flex items-center gap-1.5 text-ink-3">
          <LoaderCircle className="size-3.5 animate-spin" aria-hidden /> Checking…
        </span>
      );
      break;
    case 'failed':
      summary = <span className="text-danger">The check could not run.</span>;
      break;
    case 'done': {
      const parts = [count('error') && plural(count('error'), 'error'), count('warning') && plural(count('warning'), 'warning'), count('info') && plural(count('info'), 'note')].filter(Boolean);
      summary =
        count('error') === 0 ? (
          <span className="inline-flex items-center gap-1.5 text-done">
            <CircleCheck className="size-3.5" aria-hidden /> No errors{parts.length ? `, ${parts.join(', ')}` : ''}.
          </span>
        ) : (
          <span className="text-danger">{parts.join(', ')}.</span>
        );
    }
  }

  return (
    <section aria-label="Check results" className="flex h-full min-h-0 flex-col bg-sheet">
      <div className="flex items-center gap-3 px-4 py-1.5 text-xs">
        <h2 className="font-medium uppercase tracking-wide text-ink-3">Check</h2>
        <span aria-live="polite" className="flex items-center">
          {summary}
        </span>
        {outdated && (check.status === 'done' || check.status === 'failed') ? <span className="ml-auto text-ink-3">Edited since; check again to update.</span> : null}
      </div>
      {check.status === 'failed' ? <pre className="overflow-auto px-4 pb-2 font-mono text-xs whitespace-pre-wrap text-danger">{check.message}</pre> : null}
      {findings.length ? (
        <ul className={clsx('min-h-0 overflow-auto pb-1', outdated && 'opacity-55')}>
          {findings.map((f, i) => {
            const Icon = ICON[f.severity];
            return (
              <li key={i}>
                <button type="button" onClick={() => onSelect(f)} className="flex w-full items-start gap-2 px-4 py-1 text-left text-[13px] hover:bg-sunk">
                  <Icon className={clsx('mt-0.5 size-3.5 shrink-0', COLOUR[f.severity])} aria-label={f.severity} />
                  <span className="w-24 shrink-0 font-mono text-xs leading-5 text-ink-3">
                    {f.in === 'tree' ? 'Tree' : 'Program'} {f.line}:{f.column}
                  </span>
                  <span className="shrink-0 font-mono text-xs leading-5 text-ink-2">{f.code}</span>
                  <span className="min-w-0">{f.message}</span>
                </button>
              </li>
            );
          })}
        </ul>
      ) : null}
    </section>
  );
}
