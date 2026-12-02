import { execFileSync, spawnSync } from 'node:child_process';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { afterAll, beforeAll, describe, expect, it } from 'vitest';
import { outcomeOf } from '../src/checker/parse';
import { argsOf, runRequest, runSldcheck, type CheckRequest } from '../src/checker/run';

// The glue of the worker, run in Node against the real module: every example must give what the native CLI gives.
// Needs `npm run wasm` (public/sldcheck.wasm) and a native build (`cabal build`).

const root = path.resolve(import.meta.dirname, '../..');
const examples = path.join(root, 'examples');
const wasmPath = path.resolve(import.meta.dirname, '../public/sldcheck.wasm');

let module: WebAssembly.Module;
let native: string;
let tmp: string;

beforeAll(async () => {
  if (!fs.existsSync(wasmPath)) throw new Error(`${wasmPath} is missing: run \`npm run wasm\` first.`);
  module = await WebAssembly.compile(fs.readFileSync(wasmPath));
  execFileSync('cabal', ['build', '-v0', 'exe:sldcheck'], { cwd: root });
  native = execFileSync('cabal', ['list-bin', '-v0', 'exe:sldcheck'], { cwd: root, encoding: 'utf8' }).trim();
  tmp = fs.mkdtempSync(path.join(os.tmpdir(), 'sldcheck-web-'));
}, 300_000);

afterAll(() => {
  if (tmp) fs.rmSync(tmp, { recursive: true, force: true });
});

/** The native CLI on the same request, its paths written as the worker's. */
function runNative(req: CheckRequest) {
  fs.writeFileSync(path.join(tmp, 'tree.sld'), req.tree);
  fs.writeFileSync(path.join(tmp, 'program.pl'), req.program);
  const args = argsOf(req).slice(1).map((a) => a.replace('/work', tmp));
  const r = spawnSync(native, args, { encoding: 'utf8' });
  const back = (s: string) => s.replaceAll(tmp, '/work');
  return { code: r.status ?? -1, stdout: back(r.stdout), stderr: back(r.stderr) };
}

/** Each tree with its program: `ancestor-split.sld` goes with `ancestor.pl`, as in test/Spec.hs. */
const pairs = fs
  .readdirSync(examples)
  .filter((f) => f.endsWith('.sld'))
  .sort()
  .map((f) => {
    const base = f.slice(0, -4);
    const own = path.join(examples, `${base}.pl`);
    const prog = fs.existsSync(own) ? own : path.join(examples, `${base.split('-')[0]}.pl`);
    return { name: base, tree: fs.readFileSync(path.join(examples, f), 'utf8'), program: fs.readFileSync(prog, 'utf8') };
  });

const modes: { label: string; mode: CheckRequest['mode']; flags?: CheckRequest['flags'] }[] = [
  { label: '--tree', mode: 'tree' },
  { label: '--json', mode: 'check' },
  { label: '--json --allow-anonymous --require-answers', mode: 'check', flags: { allowAnonymous: true, requireAnswers: true } },
];

describe('the wasm build in the worker glue gives what the CLI gives', () => {
  for (const p of pairs) {
    for (const m of modes) {
      it(`${p.name} ${m.label}`, async () => {
        const req: CheckRequest = { mode: m.mode, program: p.program, tree: p.tree, ...(m.flags ? { flags: m.flags } : {}) };
        const got = await runRequest(module, req);
        expect(got).toEqual(runNative(req));
        expect(outcomeOf(m.mode, got).kind).toBe(m.mode === 'tree' ? 'tree' : 'findings');
      });
    }
  }

  it('a syntax error in the tree is S001, with the tree it is in', async () => {
    const req: CheckRequest = { mode: 'tree', program: 'p.\n', tree: '?- p.\n  [1] p :-\n' };
    const got = await runRequest(module, req);
    expect(got).toEqual(runNative(req));
    const o = outcomeOf('tree', got);
    expect(o.kind).toBe('syntax');
    if (o.kind === 'syntax') expect(o.problem.in).toBe('tree');
  });

  it('a syntax error in the program is S002', async () => {
    const req: CheckRequest = { mode: 'check', program: 'p :- .\n', tree: '?- p.\n' };
    const got = await runRequest(module, req);
    expect(got).toEqual(runNative(req));
    expect(outcomeOf('check', got).kind).toBe('program');
  });

  it('--version', async () => {
    const version = /^version:\s*(\S+)/m.exec(fs.readFileSync(path.join(root, 'sldcheck.cabal'), 'utf8'))![1];
    const got = await runSldcheck(module, ['sldcheck', '--version'], {});
    expect(got.code).toBe(0);
    expect(got.stdout.trim()).toBe(`sldcheck ${version}`);
  });

  it('runs again and again on the one module', async () => {
    const p = pairs.find((x) => x.name === 'ancestor')!;
    const req: CheckRequest = { mode: 'check', program: p.program, tree: p.tree };
    const first = await runRequest(module, req);
    for (let i = 0; i < 20; i++) expect(await runRequest(module, req)).toEqual(first);
  });
});
