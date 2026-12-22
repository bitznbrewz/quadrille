import { useEffect, useRef, useState } from 'react';
import type { TableView, RulesStateView } from '../protocol';
import { tableStore } from '../store/tableStore';
import { threatensViewer } from './model';

// Views may arrive within one React batch. Observe every authoritative frame,
// retaining only the last directly threatening spell before it leaves the
// stack. A live decision always wins over the replay, even on a slow client.
export function useImpact(view: TableView, rules: RulesStateView, enabled: boolean) {
  const [replay, setReplay] = useState<TableView | null>(null);
  const hasDecision = rules.pending_prompt != null || rules.phase[0] !== 'Active';
  const responded = useRef<number | null>(null);
  useEffect(() => {
    if (hasDecision) {
      responded.current = view.stack[0]?.id ?? null;
      setReplay(null);
    }
  }, [hasDecision, view]);
  useEffect(() => {
    setReplay(null);
    if (!enabled) return;
    let last = tableStore.getViewSnap().view;
    return tableStore.subscribe('view', () => {
      const next = tableStore.getViewSnap().view;
      const previous = last;
      last = next;
      if (!next || !previous || !threatensViewer(previous)) return;
      const id = previous.stack[0].id;
      if (id !== responded.current && !next.stack.some((s) => s.id === id)) setReplay(previous);
    });
  }, [enabled]);
  useEffect(() => {
    if (!replay) return;
    const timer = window.setTimeout(() => setReplay(null), 3000);
    return () => window.clearTimeout(timer);
  }, [replay]);
  return { impact: enabled && !hasDecision ? replay : null, skip: () => setReplay(null) };
}
