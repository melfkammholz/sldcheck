import { useEffect, useState } from 'react';

/**
 * The colour theme: the system's setting, or light or dark whatever it is. The choice is kept in localStorage; the
 * theme in use is `data-theme` on <html> ("light" or "dark"), which the dark tokens in `styles.css` key on.
 * `index.html` sets it before the first paint, with the same key, so a dark page does not flash light.
 */
export type Theme = 'system' | 'light' | 'dark';

export const THEMES: Theme[] = ['system', 'light', 'dark'];

const KEY = 'sldcheck:theme';
const DARK = '(prefers-color-scheme: dark)';

function loadTheme(): Theme {
  try {
    const t = localStorage.getItem(KEY);
    return t === 'light' || t === 'dark' ? t : 'system';
  } catch {
    return 'system';
  }
}

function apply(theme: Theme) {
  const dark = theme === 'dark' || (theme === 'system' && matchMedia(DARK).matches);
  document.documentElement.dataset.theme = dark ? 'dark' : 'light';
}

export function useTheme(): [Theme, (t: Theme) => void] {
  const [theme, setTheme] = useState(loadTheme);
  useEffect(() => {
    apply(theme);
    try {
      if (theme === 'system') localStorage.removeItem(KEY);
      else localStorage.setItem(KEY, theme);
    } catch {
      // Not kept; the theme still changes.
    }
    if (theme !== 'system') return;
    const m = matchMedia(DARK);
    const follow = () => apply('system');
    m.addEventListener('change', follow);
    return () => m.removeEventListener('change', follow);
  }, [theme]);
  return [theme, setTheme];
}
