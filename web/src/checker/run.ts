import { ConsoleStdout, File, OpenFile, PreopenDirectory, WASI } from '@bjorn3/browser_wasi_shim';
import type { RunResult } from './parse';

/** A request to the checker: the two texts, and what to do with them. */
export interface CheckRequest {
  /** `tree`: only read the tree (`--tree`), for drawing it. `check`: check it against the program (`--json`). */
  mode: 'tree' | 'check';
  program: string;
  tree: string;
  flags?: { allowAnonymous?: boolean; requireAnswers?: boolean };
}

export const TREE_PATH = '/work/tree.sld';
export const PROGRAM_PATH = '/work/program.pl';

/** The command line for a request, as the CLI takes it. */
export function argsOf(req: CheckRequest): string[] {
  const flags = req.mode === 'tree' ? ['--tree'] : ['--json'];
  if (req.mode === 'check' && req.flags?.allowAnonymous) flags.push('--allow-anonymous');
  if (req.mode === 'check' && req.flags?.requireAnswers) flags.push('--require-answers');
  return ['sldcheck', ...flags, TREE_PATH, PROGRAM_PATH];
}

/**
 * Runs sldcheck once: a fresh instance of the compiled module, with both files in a `/work` directory held in memory,
 * and stdout and stderr caught. `args[0]` is the program name, as in C.
 */
export async function runSldcheck(module: WebAssembly.Module, args: string[], files: Record<string, string>): Promise<RunResult> {
  const enc = new TextEncoder();
  const stdout: Uint8Array[] = [];
  const stderr: Uint8Array[] = [];
  const contents = new Map(Object.entries(files).map(([name, text]) => [name, new File(enc.encode(text), { readonly: true })]));
  const fds = [
    new OpenFile(new File(new Uint8Array(), { readonly: true })),
    new ConsoleStdout((b) => stdout.push(b.slice())),
    new ConsoleStdout((b) => stderr.push(b.slice())),
    new PreopenDirectory('/work', contents),
  ];
  const wasi = new WASI(args, [], fds);
  const instance = await WebAssembly.instantiate(module, { wasi_snapshot_preview1: wasi.wasiImport });
  const code = wasi.start(instance as unknown as Parameters<WASI['start']>[0]);
  return { code, stdout: decode(stdout), stderr: decode(stderr) };
}

/** Runs a request: the files at the paths `argsOf` names. */
export function runRequest(module: WebAssembly.Module, req: CheckRequest): Promise<RunResult> {
  return runSldcheck(module, argsOf(req), { 'tree.sld': req.tree, 'program.pl': req.program });
}

function decode(chunks: Uint8Array[]): string {
  const all = new Uint8Array(chunks.reduce((n, c) => n + c.length, 0));
  let at = 0;
  for (const c of chunks) {
    all.set(c, at);
    at += c.length;
  }
  return new TextDecoder().decode(all);
}
