import { describe, expect, it } from 'vitest';
import { Checker, type WorkerLike } from '../src/checker/index';
import type { WorkerIn, WorkerOut } from '../src/checker/worker';

/** A worker that answers only when told to. */
class FakeWorker implements WorkerLike {
  onmessage: ((e: MessageEvent<WorkerOut>) => void) | null = null;
  onerror: ((e: ErrorEvent) => void) | null = null;
  received: WorkerIn[] = [];
  terminated = false;
  postMessage(msg: WorkerIn): void {
    this.received.push(msg);
  }
  terminate(): void {
    this.terminated = true;
  }
  /** Answers the last request with what `--tree` prints for an empty tree. */
  answer(stdout = '{"version":"0.5.0.0","tree":null,"negations":[],"diagnostics":[]}', code = 0): void {
    const last = this.received.at(-1)!;
    this.onmessage?.({ data: { id: last.id, result: { code, stdout, stderr: '' } } } as MessageEvent<WorkerOut>);
  }
  get requests() {
    return this.received.filter((m) => !('url' in m));
  }
}

function setup(timeoutMs = { tree: 1000, check: 1000 }) {
  const workers: FakeWorker[] = [];
  const checker = new Checker({ wasmUrl: '/x.wasm', timeoutMs, createWorker: () => (workers.push(new FakeWorker()), workers.at(-1)!) });
  return { checker, workers };
}

const req = (mode: 'tree' | 'check', tree = '?- p.') => ({ mode, program: 'p.', tree });
const tick = () => new Promise((r) => setTimeout(r, 0));

describe('Checker', () => {
  it('loads the module first, then runs one request at a time', async () => {
    const { checker, workers } = setup();
    const a = checker.run(req('tree'));
    const b = checker.run(req('check'));
    const w = workers[0]!;
    expect('url' in w.received[0]!).toBe(true);
    expect(w.requests).toHaveLength(1);
    w.answer();
    expect((await a).kind).toBe('tree');
    expect(w.requests).toHaveLength(2);
    w.answer('{"version":"0.5.0.0","diagnostics":[]}');
    expect(await b).toEqual({ kind: 'findings', findings: [] });
  });

  it('a newer request replaces an older pending one of the same mode, not one of the other mode', async () => {
    const { checker, workers } = setup();
    const running = checker.run(req('tree', '1'));
    const check = checker.run(req('check', '2'));
    const old = checker.run(req('tree', '3'));
    const latest = checker.run(req('tree', '4'));
    expect(await old).toEqual({ kind: 'superseded' });
    const w = workers[0]!;
    w.answer();
    await running;
    w.answer('{"version":"0.5.0.0","diagnostics":[]}');
    expect((await check).kind).toBe('findings');
    const last = w.requests.at(-1)!;
    expect('req' in last && last.req.tree).toBe('4');
    w.answer();
    expect((await latest).kind).toBe('tree');
    expect(w.requests).toHaveLength(3);
  });

  it('a run that hangs is stopped, and the next request gets a new worker', async () => {
    const { checker, workers } = setup({ tree: 20, check: 20 });
    const hung = checker.run(req('check'));
    expect(await hung).toEqual({ kind: 'failed', message: 'The check took too long and was stopped.' });
    expect(workers[0]!.terminated).toBe(true);
    const next = checker.run(req('tree'));
    await tick();
    expect(workers).toHaveLength(2);
    expect('url' in workers[1]!.received[0]!).toBe(true);
    workers[1]!.answer();
    expect((await next).kind).toBe('tree');
  });

  it('a worker that crashes fails its request, and the next one runs on a new worker', async () => {
    const { checker, workers } = setup();
    const a = checker.run(req('check'));
    const b = checker.run(req('tree'));
    workers[0]!.onerror?.({ message: 'boom' } as ErrorEvent);
    expect(await a).toEqual({ kind: 'failed', message: 'boom' });
    expect(workers).toHaveLength(2);
    workers[1]!.answer();
    expect((await b).kind).toBe('tree');
  });

  it('an error from the worker is a failed outcome', async () => {
    const { checker, workers } = setup();
    const a = checker.run(req('check'));
    const w = workers[0]!;
    const last = w.received.at(-1)!;
    w.onmessage?.({ data: { id: last.id, error: 'no module' } } as MessageEvent<WorkerOut>);
    expect(await a).toEqual({ kind: 'failed', message: 'no module' });
  });
});
