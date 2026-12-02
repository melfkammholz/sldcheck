/// <reference lib="webworker" />
import { runRequest, runSldcheck, type CheckRequest } from './run';
import type { RunResult } from './parse';

/**
 * The checker, off the main thread. The module is fetched and compiled once; each request gets a fresh instance.
 *
 * In:  `{ id, url }` first (where the .wasm is), then `{ id, req }` or `{ id, version: true }`.
 * Out: `{ id, result }` or `{ id, error }`.
 */
export type WorkerIn = { id: number; url: string } | { id: number; req: CheckRequest } | { id: number; version: true };
export type WorkerOut = { id: number; result: RunResult } | { id: number; error: string };

declare const self: DedicatedWorkerGlobalScope;

let module: Promise<WebAssembly.Module> | null = null;

self.onmessage = async (e: MessageEvent<WorkerIn>) => {
  const msg = e.data;
  try {
    if ('url' in msg) {
      module = WebAssembly.compileStreaming(fetch(msg.url)).catch(async () => WebAssembly.compile(await (await fetch(msg.url)).arrayBuffer()));
      await module;
      self.postMessage({ id: msg.id, result: { code: 0, stdout: '', stderr: '' } } satisfies WorkerOut);
      return;
    }
    if (!module) throw new Error('The checker was not loaded.');
    const m = await module;
    const result = 'req' in msg ? await runRequest(m, msg.req) : await runSldcheck(m, ['sldcheck', '--version'], {});
    self.postMessage({ id: msg.id, result } satisfies WorkerOut);
  } catch (err) {
    self.postMessage({ id: msg.id, error: err instanceof Error ? err.message : String(err) } satisfies WorkerOut);
  }
};
