import { compressToEncodedURIComponent, decompressFromEncodedURIComponent } from 'lz-string';

/** What the page keeps: both texts and the flags of the check. */
export interface Saved {
  program: string;
  tree: string;
  flags: Flags;
}

export interface Flags {
  allowAnonymous: boolean;
  requireAnswers: boolean;
}

export const NO_FLAGS: Flags = { allowAnonymous: false, requireAnswers: false };

const KEY = 'sldcheck:v1';
const HASH = '#s=';

function asSaved(x: unknown): Saved | null {
  if (typeof x !== 'object' || x === null) return null;
  const { program, tree, flags } = x as Record<string, unknown>;
  if (typeof program !== 'string' || typeof tree !== 'string') return null;
  const f = (typeof flags === 'object' && flags !== null ? flags : {}) as Record<string, unknown>;
  return { program, tree, flags: { allowAnonymous: f.allowAnonymous === true, requireAnswers: f.requireAnswers === true } };
}

/** The texts of a shared link (`#s=…`), or null when the hash holds none. */
export function fromHash(hash: string): Saved | null {
  if (!hash.startsWith(HASH)) return null;
  try {
    const json = decompressFromEncodedURIComponent(hash.slice(HASH.length));
    return json ? asSaved(JSON.parse(json)) : null;
  } catch {
    return null;
  }
}

/** A link that opens the page with these texts. */
export function shareUrl(s: Saved, base: string): string {
  return `${base}${HASH}${compressToEncodedURIComponent(JSON.stringify(s))}`;
}

export function load(): Saved | null {
  try {
    const raw = localStorage.getItem(KEY);
    return raw ? asSaved(JSON.parse(raw)) : null;
  } catch {
    return null;
  }
}

export function save(s: Saved): void {
  try {
    localStorage.setItem(KEY, JSON.stringify(s));
  } catch {
    // Full or forbidden (private windows): the texts are not kept, the page still works.
  }
}
