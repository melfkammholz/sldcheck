/** The examples of the repository, bundled when the page is built. */

export interface Example {
  name: string;
  tree: string;
  program: string;
}

const files = import.meta.glob<string>('../../../examples/*.{sld,pl}', { query: '?raw', import: 'default', eager: true });
const byName = new Map(Object.entries(files).map(([path, text]) => [path.slice(path.lastIndexOf('/') + 1), text]));

/**
 * Each tree with its program: `x.sld` goes with `x.pl`, and a variant such as `ancestor-split.sld` with the program of
 * its stem, `ancestor.pl` (as in `test/Spec.hs`).
 */
export const examples: Example[] = [...byName.keys()]
  .filter((f) => f.endsWith('.sld'))
  .sort()
  .flatMap((f) => {
    const name = f.slice(0, -4);
    const program = byName.get(`${name}.pl`) ?? byName.get(`${name.split('-')[0]}.pl`);
    return program === undefined ? [] : [{ name, tree: byName.get(f)!, program }];
  });

export const firstExample: Example = examples.find((e) => e.name === 'cut') ?? examples[0]!;
