import { clsx } from 'clsx';
import { Separator } from './Panels';

/** Between two panels: a line, with a wider grip to take hold of, that turns the accent while pointed at or dragged. From the workbook. */
export function ResizeHandle({ direction }: { direction: 'row' | 'column' }) {
  return (
    <Separator className={clsx('relative z-10 shrink-0 bg-line transition-colors hover:bg-accent data-[separator=active]:bg-accent', direction === 'row' ? 'w-px' : 'h-px')}>
      <span className={clsx('absolute', direction === 'row' ? 'inset-y-0 -inset-x-1.5' : 'inset-x-0 -inset-y-1.5')} />
    </Separator>
  );
}
