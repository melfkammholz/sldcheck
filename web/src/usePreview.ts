import { useEffect, useRef, useState } from 'react';
import { isBlank, type Checker, type InputProblem } from './checker';
import type { SldTree } from './sld/layout';

export interface Preview {
  /** The last tree that could be read. Null: none yet, or the text is blank. */
  tree: SldTree | null;
  /** The text now cannot be read, so `tree` is from before. */
  stale: boolean;
  /** Why it cannot be read: a syntax error in the tree or the program. */
  problem: InputProblem | null;
  /** The checker itself failed (it could not be loaded, or it stopped). */
  failure: string | null;
}

const EMPTY: Preview = { tree: null, stale: false, problem: null, failure: null };

/**
 * The tree as it is written, read again a moment after each change (`--tree`). While the text cannot be read, the
 * last tree that could stays, marked stale, as in the workbook (`useRepl`).
 */
export function usePreview(checker: Checker, program: string, tree: string, delayMs = 150): Preview {
  const [state, setState] = useState<Preview>(EMPTY);
  const first = useRef(true);

  useEffect(() => {
    if (isBlank(tree)) {
      setState(EMPTY);
      return;
    }
    let live = true;
    // The first reading needs no wait: it is what the page opens with.
    const delay = first.current ? 0 : delayMs;
    first.current = false;
    const timer = setTimeout(() => {
      void checker.run({ mode: 'tree', program, tree }).then((o) => {
        if (!live) return;
        switch (o.kind) {
          case 'superseded':
            return;
          case 'tree':
            return setState({ tree: o.tree, stale: false, problem: null, failure: null });
          case 'syntax':
            return setState((s) => ({ ...s, stale: s.tree !== null, problem: o.problem, failure: null }));
          case 'program':
            return setState((s) => ({ ...s, stale: false, problem: o.problem, failure: null }));
          case 'failed':
            return setState((s) => ({ ...s, failure: o.message }));
          case 'findings':
            return setState((s) => ({ ...s, failure: 'sldcheck printed findings where a tree was expected.' }));
        }
      });
    }, delay);
    return () => {
      live = false;
      clearTimeout(timer);
    };
  }, [checker, program, tree, delayMs]);

  return state;
}
