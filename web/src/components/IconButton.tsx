import { clsx } from 'clsx';
import type { ButtonHTMLAttributes } from 'react';

/** A button that is only an icon: its label is read out and shown as a tooltip. From the workbook's `ui.tsx`. */
export function IconButton({ label, children, className, ...p }: ButtonHTMLAttributes<HTMLButtonElement> & { label: string }) {
  return (
    <button
      type="button"
      aria-label={label}
      title={label}
      {...p}
      className={clsx('inline-flex size-8 items-center justify-center rounded-md text-ink-2 transition-colors hover:bg-sunk hover:text-ink disabled:opacity-40', className)}
    >
      {children}
    </button>
  );
}
