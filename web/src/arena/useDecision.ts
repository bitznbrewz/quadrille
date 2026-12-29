import { useEffect, useMemo, useState } from 'react';
import { sfx } from '../engine/sfx';
import { tableStore } from '../store/tableStore';
import type {
  ManaColor,
  PaymentPreview,
  PaymentRequest,
  PlayerView,
  RulesAction,
  RulesStateView,
  RulesTarget,
} from '../protocol';
import {
  type Catalog,
  type Play,
  assignAttacker,
  emptyFight,
  groupPlays,
  manaColors,
  plays,
  sameTarget,
  selectFighter,
  targetOf,
  visibleCard,
} from './model';
import type { PreviewPayment } from './usePaymentChannel';

type Intent =
  | { kind: 'idle' }
  | { kind: 'choices'; groups: Play[][]; specific: boolean }
  | { kind: 'target'; moves: Play[] }
  | Review;
interface Review {
  kind: 'payment';
  choice: Play;
  reserve: ManaColor[];
  extra: ManaColor[];
  avoid?: number;
}
type Estimate = { review: Review } & (
  | { preview: PaymentPreview; payment: PaymentRequest; warning?: string; release?: boolean }
  | { error: string }
);
const idle: Intent = { kind: 'idle' };
const noMoves: Play[] = [];
export const colors: ManaColor[] = ['W', 'U', 'B', 'R', 'G'];

function indexMoves(moves: Play[], idOf: (play: Play) => number | undefined) {
  if (!moves.length) return null;
  const index = new Map<number, Play[]>();
  for (const play of moves) {
    const id = idOf(play);
    if (id == null) continue;
    const group = index.get(id);
    if (group) group.push(play);
    else index.set(id, [play]);
  }
  return index;
}

function request(index: number, reserve: ManaColor[]): PaymentRequest {
  return { index, leave_open: reserve.map((color) => [color]) };
}

function useEstimate(decision: number | null, review: Review | null, previewPayment: PreviewPayment) {
  const [estimate, setEstimate] = useState<Estimate | null>(null);
  useEffect(() => {
    if (!review || decision == null) {
      setEstimate(null);
      return;
    }
    const { choice, reserve, extra, avoid } = review;
    const original = request(choice.index, [...reserve, ...extra]);
    let cancel: () => void = () => {};
    // A source can be exchanged only if the engine supports another legal
    // plan. Try a bounded set of color holds, never dropping the player's hold.
    const ordinary = () => {
      cancel = previewPayment(decision, original, (result) => {
        if ('preview' in result) {
          setEstimate({
            review,
            ...result,
            payment: original,
            warning: avoid != null ? 'No alternate source found' : undefined,
          });
        } else if (result.interrupted) {
          setEstimate({ review, error: result.error });
        } else if (reserve.length > 0 && extra.length === 0) {
          // The engine supports holds for casts and special actions. Activations
          // share the cast wire shape but only accept an unconstrained preview.
          const fallback = request(choice.index, []);
          cancel = previewPayment(decision, fallback, (other) => {
            setEstimate(
              'preview' in other
                ? { review, ...other, payment: fallback, release: !other.preview.is_activation }
                : { review, error: other.error },
            );
          });
        } else {
          setEstimate({
            review,
            error: extra.length ? 'Unable to keep all those colors available.' : result.error,
          });
        }
      });
    };
    if (avoid == null || original.leave_open.length >= 16) ordinary();
    else {
      const options = [...colors];
      const attempt = () => {
        const color = options.shift();
        if (!color) return ordinary();
        const candidate = request(choice.index, [...reserve, ...extra, color]);
        cancel = previewPayment(decision, candidate, (r) => {
          if ('preview' in r && !r.preview.tapped.includes(avoid) && !r.preview.spent.includes(avoid)) {
            setEstimate({ review, ...r, payment: candidate });
          } else if ('error' in r && r.interrupted) setEstimate({ review, error: r.error });
          else attempt();
        });
      };
      attempt();
    }
    return () => cancel();
  }, [review, decision, previewPayment]);
  return estimate?.review === review ? estimate : null;
}

export function useDecision(
  rules: RulesStateView,
  me: PlayerView | undefined,
  catalog: Catalog,
  send: (action: RulesAction) => void,
  previewPayment: PreviewPayment,
) {
  const { pending_prompt: prompt } = rules;
  const decision = prompt ? rules.decision_id : null;
  const [id, setId] = useState(decision);
  const [intent, setIntent] = useState<Intent>(idle);
  const [fight, setFight] = useState(emptyFight);
  const [holdId, setHoldId] = useState<number | null>(null);
  // The room can repeat a prompt while someone chats. Only a change of
  // decision invalidates in-progress target, combat and payment selections.
  if (id !== decision) {
    setId(decision);
    setIntent(idle);
    setFight(emptyFight);
  }
  const held = me?.hand.find((o) => o.id === holdId);
  if (!held && holdId != null) setHoldId(null);
  const hold = held ? visibleCard(held, catalog) : null;
  const moves = useMemo(() => plays(prompt), [prompt]);
  const byCard = useMemo(() => indexMoves(moves, (p) => p.kind[1].card_id), [moves]);
  const offered = (id: number) => byCard?.get(id) ?? noMoves;
  const review = intent.kind === 'payment' ? intent : null;
  const estimate = useEstimate(decision, review, previewPayment);
  const payment = estimate && 'preview' in estimate ? estimate : null;
  const error = estimate && 'error' in estimate ? estimate.error : null;
  // Keep Undo and Reset available after an unsuccessful color adjustment.
  // Wait for the first estimate before offering edits to an unknown action.
  const canAdjust = payment
    ? !payment.preview.is_activation && !payment.release
    : !!review && (review.extra.length > 0 || review.avoid != null);
  const targetMoves = intent.kind === 'target' ? intent.moves : noMoves;
  // Players, permanents and stack items can share an ID. Check the kind within that bucket.
  const byTargetId = useMemo(() => indexMoves(targetMoves, (p) => targetOf(p)?.[1]), [targetMoves]);
  const aiming = (t: RulesTarget) => byTargetId?.get(t[1])?.some((p) => sameTarget(targetOf(p), t)) ?? false;
  const current = review?.choice ?? targetMoves[0];
  const selectedTarget = review ? targetOf(review.choice) : null;
  const canHold = (id: number) => {
    const obj = me?.hand.find((o) => o.id === id);
    return obj && manaColors(visibleCard(obj, catalog)).length > 0;
  };
  function toggleHold(id: number) {
    if (!canHold(id)) return;
    const next = id === holdId ? null : id;
    setHoldId(next);
    if (review) {
      const obj = me?.hand.find((o) => o.id === next && o.id !== review.choice.kind[1].card_id);
      setIntent({
        ...review,
        extra: [],
        avoid: undefined,
        reserve: obj ? manaColors(visibleCard(obj, catalog)) : [],
      });
    }
  }
  function choose(choice: Play) {
    if (decision == null) return;
    tableStore.setHovered(null);
    if (choice.kind[0] === 'Play_land') {
      setIntent(idle);
      sfx.drop();
      send(['Choose_legal_index', { index: choice.index }]);
    } else {
      setIntent({
        kind: 'payment',
        choice,
        reserve: choice.kind[1].card_id === holdId ? [] : manaColors(hold),
        extra: [],
      });
    }
  }
  function begin(list: Play[]) {
    if (!list.length) return;
    const groups = groupPlays(list);
    if (groups.length > 1) setIntent({ kind: 'choices', groups, specific: false });
    else if (targetOf(list[0])) setIntent({ kind: 'target', moves: list });
    else choose(list[0]);
  }
  function aim(target: RulesTarget) {
    const list = byTargetId?.get(target[1])?.filter((p) => sameTarget(targetOf(p), target)) ?? noMoves;
    if (list.length === 1) choose(list[0]);
    else if (list.length > 1) setIntent({ kind: 'choices', groups: list.map((c) => [c]), specific: true });
  }
  function confirm() {
    if (!payment || !review || decision == null) return;
    if (payment.release) setHoldId(null);
    const { index, leave_open } = payment.payment;
    tableStore.setHovered(null);
    sfx.cast();
    send(leave_open.length ? ['Choose_with_mana', payment.payment] : ['Choose_legal_index', { index }]);
  }
  function setExtra(extra: ManaColor[], avoid?: number) {
    if (review && canAdjust) setIntent({ ...review, extra, avoid });
  }
  function fighter(id: number) {
    const next = selectFighter(fight, id, prompt);
    if (next) setFight(next);
    return !!next;
  }
  function defender(seat: number) {
    if (
      prompt?.[0] !== 'Declare_attackers' ||
      fight.selected == null ||
      !prompt[1].legal_defenders.includes(seat)
    )
      return false;
    setFight(assignAttacker(fight, seat));
    return true;
  }
  function submitCombat() {
    if (fight.selected != null) return;
    if (fight.attacks.size) sfx.attack();
    if (prompt?.[0] === 'Declare_attackers')
      send([
        'Declare_attackers',
        { assignments: Array.from(fight.attacks, ([attacker, defender]) => ({ attacker, defender })) },
      ]);
    if (prompt?.[0] === 'Declare_blockers')
      send([
        'Declare_blockers',
        { assignments: Array.from(fight.blocks, ([blocker, attacker]) => ({ blocker, attacker })) },
      ]);
  }
  const clearFight = () => setFight(emptyFight);
  const cancel = () => setIntent(idle);
  return {
    intent,
    cancel,
    begin,
    moves,
    offered,
    choose,
    targetMoves,
    aiming,
    aim,
    current,
    selectedTarget,
    review,
    payment,
    error,
    canAdjust,
    confirm,
    setExtra,
    holdId,
    hold,
    canHold,
    toggleHold,
    fight,
    clearFight,
    fighter,
    defender,
    submitCombat,
  };
}

export type Decision = ReturnType<typeof useDecision>;
