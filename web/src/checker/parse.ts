import type { SldNode, SldStepKind, SldTree } from '../sld/layout';

/**
 * What sldcheck prints, read back. Taken from the workbook (`server/src/runners/sldcheck.ts`), without its Node parts.
 *
 * `--json` prints `{ version, diagnostics: [{ severity, code, file, line, column, endLine, endColumn, message }] }` and
 * exits with 0 (no errors) or 1 (errors). A syntax error is a diagnostic too (`S001` in the tree, `S002` in the
 * program), with exit status 2. `--tree` prints the tree it read, `{ version, tree, negations, diagnostics }`.
 */

export interface Finding {
  /** The text it is in: sldcheck names the file, and `S002` is always in the program. */
  in: 'tree' | 'program';
  severity: 'error' | 'warning' | 'info';
  code: string;
  line: number;
  column: number;
  /** Where it ends (exclusive), when sldcheck says. */
  endLine?: number;
  endColumn?: number;
  message: string;
}

/** A syntax error: in the tree, or in the program. */
export interface InputProblem {
  in: 'tree' | 'program';
  line: number;
  column: number;
  endLine?: number;
  endColumn?: number;
  message: string;
}

/** What one run of the checker printed. */
export interface RunResult {
  code: number;
  stdout: string;
  stderr: string;
}

/** A tree without anything in it, for example the empty starter: not worth a syntax error. */
export function isBlank(tree: string): boolean {
  return tree.replace(/\/\*[\s\S]*?\*\//g, '').split('\n').every((l) => l.trim() === '' || l.trim().startsWith('%'));
}

/** The diagnostics of `--json`, or null when the output is not what is expected. */
export function parseFindings(stdout: string): Finding[] | null {
  let json: unknown;
  try {
    json = JSON.parse(stdout);
  } catch {
    return null;
  }
  const list = (json as { diagnostics?: unknown } | null)?.diagnostics;
  if (!Array.isArray(list)) return null;
  const out: Finding[] = [];
  for (const f of list as Record<string, unknown>[]) {
    const { severity, code, file, line, column, endLine, endColumn, message } = f ?? {};
    if ((severity !== 'error' && severity !== 'warning' && severity !== 'info') || typeof code !== 'string' || typeof line !== 'number' || typeof column !== 'number' || typeof message !== 'string') return null;
    const where = code === 'S002' || (typeof file === 'string' && file.endsWith('.pl')) ? 'program' : 'tree';
    out.push({ in: where, severity, code, line, column, message, ...(typeof endLine === 'number' && typeof endColumn === 'number' ? { endLine, endColumn } : {}) });
  }
  return out;
}

const STEP_KINDS: readonly string[] = ['resolve', 'builtin', 'cut', 'negation', 'negation-fails', 'pruned', 'no-rule', 'builtin-fails', 'fails'];
const isObject = (x: unknown): x is Record<string, unknown> => typeof x === 'object' && x !== null && !Array.isArray(x);
const isBindings = (x: unknown): boolean => Array.isArray(x) && x.every((b) => isObject(b) && typeof b.var === 'string' && typeof b.term === 'string');

function isNode(x: unknown): x is SldNode {
  if (!isObject(x) || typeof x.line !== 'number' || typeof x.column !== 'number' || typeof x.goal !== 'string') return false;
  if (x.name !== null && typeof x.name !== 'string') return false;
  if (x.answer !== null && !isBindings(x.answer)) return false;
  return Array.isArray(x.steps) && x.steps.every(isStep);
}

function isStep(x: unknown): boolean {
  if (!isObject(x) || typeof x.line !== 'number' || typeof x.column !== 'number' || !STEP_KINDS.includes(x.kind as SldStepKind)) return false;
  for (const key of ['rule', 'tree', 'predicate', 'by', 'ref'])
    if (x[key] !== undefined && typeof x[key] !== 'string') return false;
  if (x.clause !== undefined && typeof x.clause !== 'number') return false;
  if (x.subst !== undefined && !isBindings(x.subst)) return false;
  return x.child === null || isNode(x.child);
}

/** The tree of `--tree`, or null when the output is not what is expected. */
export function parseSldTree(stdout: string): SldTree | null {
  let json: unknown;
  try {
    json = JSON.parse(stdout);
  } catch {
    return null;
  }
  if (!isObject(json) || !(json.tree === null || isNode(json.tree)) || !Array.isArray(json.negations) || !json.negations.every(isNode)) return null;
  return { tree: json.tree, negations: json.negations };
}

/** A syntax error that came as a diagnostic: `S001` is in the tree, `S002` in the program. */
export function inputProblemOf(findings: Finding[]): InputProblem | null {
  const f = findings.find((x) => x.code === 'S001' || x.code === 'S002');
  if (!f) return null;
  return { in: f.code === 'S002' ? 'program' : 'tree', line: f.line, column: f.column, message: f.message, ...(f.endLine !== undefined && f.endColumn !== undefined ? { endLine: f.endLine, endColumn: f.endColumn } : {}) };
}

export type SldOutcome =
  | { kind: 'findings'; findings: Finding[] }
  | { kind: 'tree'; tree: SldTree }
  | { kind: 'syntax'; problem: InputProblem }
  | { kind: 'program'; problem: InputProblem }
  | { kind: 'failed'; message: string };

/** What a run means: `mode` is what was asked for, `--tree` or `--json`. */
export function outcomeOf(mode: 'tree' | 'check', r: RunResult): SldOutcome {
  const unexpected = (): SldOutcome => ({ kind: 'failed', message: `sldcheck printed something unexpected:\n${r.stdout.slice(0, 400)}` });
  if (mode === 'tree' && r.code === 0) {
    const tree = parseSldTree(r.stdout);
    return tree ? { kind: 'tree', tree } : unexpected();
  }
  if (r.code === 0 || r.code === 1) {
    const findings = parseFindings(r.stdout);
    return findings ? { kind: 'findings', findings } : unexpected();
  }
  const found = r.code === 2 ? parseFindings(r.stdout) : null;
  const problem = found && inputProblemOf(found);
  if (problem) return { kind: problem.in === 'program' ? 'program' : 'syntax', problem };
  return { kind: 'failed', message: r.stderr.trim().split('\n').slice(0, 8).join('\n') || `sldcheck stopped with status ${r.code}.` };
}
