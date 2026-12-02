import { describe, expect, it } from 'vitest';
import { examples } from '../src/lib/examples';
import { fromHash, shareUrl } from '../src/lib/persist';

describe('examples', () => {
  it('every tree has its program; variants take the program of their stem', () => {
    const names = examples.map((e) => e.name);
    expect(names).toContain('cut');
    expect(names).toContain('ancestor-split');
    expect(names).toContain('ancestor-partial');
    const stem = examples.find((e) => e.name === 'ancestor')!;
    for (const v of ['ancestor-split', 'ancestor-partial', 'ancestor-broken']) expect(examples.find((e) => e.name === v)!.program).toBe(stem.program);
  });
});

describe('share links', () => {
  it('carry both texts and the flags', () => {
    const s = { program: 'p(X) :- q(X).\n% ünïcode → ok\n', tree: '?- p(a).\n  | p(X1) :- q(X1).\n', flags: { allowAnonymous: true, requireAnswers: false } };
    const url = shareUrl(s, 'https://example.org/sldcheck/');
    expect(url.startsWith('https://example.org/sldcheck/#s=')).toBe(true);
    expect(fromHash(url.slice(url.indexOf('#')))).toEqual(s);
  });

  it('ignore a hash that holds none', () => {
    expect(fromHash('')).toBeNull();
    expect(fromHash('#top')).toBeNull();
    expect(fromHash('#s=garbage!!')).toBeNull();
  });
});
