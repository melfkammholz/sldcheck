import { outcomeOf, type SldOutcome } from './parse';
import type { CheckRequest } from './run';
import type { WorkerIn, WorkerOut } from './worker';

export type { CheckRequest } from './run';
export * from './parse';

/** What a request comes to: what the checker said, or that a newer request of the same mode took its place. */
export type CheckOutcome = SldOutcome | { kind: 'superseded' };

/** The part of a `Worker` the client uses. */
export interface WorkerLike {
  postMessage(msg: WorkerIn): void;
  onmessage: ((e: MessageEvent<WorkerOut>) => void) | null;
  onerror: ((e: ErrorEvent) => void) | null;
  terminate(): void;
}

export interface CheckerOptions {
  /** Where `sldcheck.wasm` is served. */
  wasmUrl: string;
  /** How long a run may take before the worker is stopped and started again. */
  timeoutMs?: { tree: number; check: number };
  createWorker?: () => WorkerLike;
}

type Payload = { req: CheckRequest } | { version: true };

interface Job {
  payload: Payload;
  /** Pending jobs of the same lane replace each other. */
  lane: 'tree' | 'check' | 'version';
  timeoutMs: number;
  resolve: (r: WorkerOut) => void;
}

const defaultWorker = (): WorkerLike => new Worker(new URL('./worker.ts', import.meta.url), { type: 'module' }) as unknown as WorkerLike;

/**
 * The checker in a Web Worker, behind promises. One request runs at a time; a newer request replaces an older one of
 * the same mode that has not started yet (which then comes to `superseded`). A run that takes too long is stopped by
 * terminating the worker, and the next request starts a new one.
 */
export class Checker {
  private worker: WorkerLike | null = null;
  private nextId = 1;
  private running: { id: number; job: Job; timer: ReturnType<typeof setTimeout> } | null = null;
  private pending: Job[] = [];
  private readonly timeouts: { tree: number; check: number };
  private readonly createWorker: () => WorkerLike;

  constructor(private readonly opts: CheckerOptions) {
    this.timeouts = opts.timeoutMs ?? { tree: 10_000, check: 30_000 };
    this.createWorker = opts.createWorker ?? defaultWorker;
  }

  /** Runs a request: `tree` reads the tree for drawing it, `check` checks it against the program. */
  async run(req: CheckRequest): Promise<CheckOutcome> {
    const out = await this.enqueue({ req }, req.mode, this.timeouts[req.mode]);
    if (out === 'superseded') return { kind: 'superseded' };
    if ('error' in out) return { kind: 'failed', message: out.error };
    return outcomeOf(req.mode, out.result);
  }

  /** The checker's version, as `--version` prints it (`0.6.0.0`). */
  async version(): Promise<string> {
    const out = await this.enqueue({ version: true }, 'version', this.timeouts.tree);
    if (out === 'superseded') return this.version();
    if ('error' in out) throw new Error(out.error);
    return out.result.stdout.trim().replace(/^sldcheck\s+/, '');
  }

  /** Stops the worker; pending requests come to `superseded`. */
  dispose(): void {
    for (const job of this.pending) job.resolve(SUPERSEDED);
    this.pending = [];
    if (this.running) {
      clearTimeout(this.running.timer);
      this.running.job.resolve(SUPERSEDED);
      this.running = null;
    }
    this.worker?.terminate();
    this.worker = null;
  }

  private enqueue(payload: Payload, lane: Job['lane'], timeoutMs: number): Promise<WorkerOut | 'superseded'> {
    return new Promise((resolve) => {
      const job: Job = { payload, lane, timeoutMs, resolve: (r) => resolve(r === SUPERSEDED ? 'superseded' : r) };
      if (lane !== 'version') {
        for (const old of this.pending.filter((j) => j.lane === lane)) old.resolve(SUPERSEDED);
        this.pending = this.pending.filter((j) => j.lane !== lane);
      }
      this.pending.push(job);
      this.pump();
    });
  }

  private ensureWorker(): WorkerLike {
    if (this.worker) return this.worker;
    const w = this.createWorker();
    w.onmessage = (e) => this.finish(e.data.id, e.data);
    w.onerror = (e) => {
      // First away with the broken worker, so that the next request starts a new one.
      this.restart();
      if (this.running) this.finish(this.running.id, { id: this.running.id, error: e.message || 'The checker stopped.' });
    };
    // Its answer has an id no job waits for; when loading fails, the first request reports why.
    w.postMessage({ id: this.nextId++, url: this.opts.wasmUrl });
    this.worker = w;
    return w;
  }

  private pump(): void {
    if (this.running) return;
    const job = this.pending.shift();
    if (!job) return;
    const id = this.nextId++;
    const timer = setTimeout(() => {
      this.restart();
      this.finish(id, { id, error: 'The check took too long and was stopped.' });
    }, job.timeoutMs);
    this.running = { id, job, timer };
    this.ensureWorker().postMessage({ id, ...job.payload });
  }

  private finish(id: number, out: WorkerOut): void {
    if (!this.running || this.running.id !== id) return;
    clearTimeout(this.running.timer);
    const { job } = this.running;
    this.running = null;
    job.resolve(out);
    this.pump();
  }

  private restart(): void {
    this.worker?.terminate();
    this.worker = null;
  }
}

/** Stands for "a newer request took its place" inside the queue. */
const SUPERSEDED = { id: -1, error: 'superseded' } as const satisfies WorkerOut;
