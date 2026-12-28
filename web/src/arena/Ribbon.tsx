import type { ReactNode } from 'react';
import { ALL_STEPS, resolveCard, type CardRef, type RulesTarget } from '../protocol';
import { useBoard, type Board } from './arenaContext';
import { findObject, manaColors, targetName, toTarget, visibleCard, type Play } from './model';
import { Icon, Mana } from './Icons';
import { Picture, useHover } from './Pieces';

export function playCard({ view, catalog, rules }: Board, p: Play) {
  const id = p.kind[1].card_id;
  const obj = findObject(view, id);
  if (obj) return visibleCard(obj, catalog);
  if (id === rules.playable_library_top_id) return view.library_view?.cards[0]?.card ?? null;
  return null;
}

function Spell({ card, onClick }: { card: CardRef; onClick: () => void }) {
  const hover = useHover(card);
  return (
    <button
      className="piece"
      id="spell"
      {...hover}
      onClick={() => {
        hover.onPointerLeave();
        onClick();
      }}
      aria-label={'Inspect ' + card.name}
    >
      <span className="face">
        <Picture card={card} />
      </span>
    </button>
  );
}

function Review({
  card,
  tag,
  title,
  detail,
  sub,
  warn = false,
  close,
  onClick,
}: {
  card?: CardRef | null;
  tag: string;
  title: string;
  detail?: ReactNode;
  sub?: ReactNode;
  warn?: boolean;
  close?: () => void;
  onClick?: () => void;
}) {
  const { setPanel } = useBoard();
  return (
    <div className={'review' + (!card ? ' without' : '')}>
      {card && <Spell card={card} onClick={onClick ?? (() => setPanel({ kind: 'spell' }))} />}
      <div className="copy">
        <div className="label">{tag}</div>
        <div className={'headline' + (title.length > 21 ? ' tight' : '')} title={title}>
          {title}
        </div>
        {detail && <div className="desc">{detail}</div>}
        {sub && <div className={'small' + (warn ? ' warn' : '')}>{sub}</div>}
      </div>
      {close && (
        <button className="close" aria-label="Cancel" onClick={close}>
          <Icon name="x" />
        </button>
      )}
    </div>
  );
}

function Payment() {
  const board = useBoard();
  const { view, catalog, decision: d, setPanel } = board;
  const { review, payment, error } = d;
  if (!review) return null;
  const p = payment?.preview;
  const card = playCard(board, review.choice);
  const selected = d.selectedTarget;
  const title = review.choice.kind[1].card_name;
  let text = 'Checking mana…';
  if (p) {
    const list = p.tapped.map((id) => targetName(view, catalog, ['Permanent', id])).join(' + ');
    const costs = [
      p.tapped.length > 0 && 'Tap ' + (list.length <= 26 ? list : p.tapped.length + ' highlighted sources'),
      p.spent.length > 0 &&
        'Spend ' + p.spent.map((id) => targetName(view, catalog, ['Permanent', id])).join(' + '),
      p.life_paid > 0 && 'Pay ' + p.life_paid + ' life',
      p.needs_choice && 'More choices follow',
    ].filter(Boolean);
    text = costs.join(' · ') || 'No sources tapped';
  }
  const open = payment?.payment.leave_open.map(([c]) => c) ?? [];
  const ignoresHold = p?.is_activation && review.reserve.length > 0;
  return (
    <Review
      tag={
        payment?.release
          ? 'Mana hold conflict'
          : error
            ? 'Check payment'
            : p?.needs_choice
              ? 'Review action'
              : 'Suggested payment'
      }
      title={title}
      card={card}
      detail={
        error ?? (
          d.canAdjust ? (
            <button className="link" onClick={() => setPanel({ kind: 'mana' })} title="Adjust payment">
              {text}
            </button>
          ) : text
        )
      }
      warn={!!(error || payment?.warning || payment?.release || ignoresHold)}
      sub={
        payment?.release ? (
          <>
            <Mana pips={review.reserve} /> Releases {d.hold?.name ?? 'your hold'}
          </>
        ) : ignoresHold ? (
          'Mana holds do not apply to abilities'
        ) : error ? (
          d.canAdjust && (
            <button className="link" onClick={() => setPanel({ kind: 'mana' })}>
              Adjust payment
            </button>
          )
        ) : (
          (payment?.warning ?? (
            <>
              {open.length > 0 ? (
                <>
                  <Mana pips={open} /> protected
                </>
              ) : p && !p.needs_choice ? (
                `${p.open_sources} sources open`
              ) : null}
              {selected && <span> → {targetName(view, catalog, selected)}</span>}
            </>
          ))
        )
      }
      close={d.cancel}
    />
  );
}

function Combat({ attack }: { attack: boolean }) {
  const {
    decision: { fight },
    rules,
    view,
    catalog,
  } = useBoard();
  const selected = fight.selected;
  const name = selected != null ? targetName(view, catalog, ['Permanent', selected]) : null;
  const incoming =
    rules.pending_prompt?.[0] === 'Declare_blockers' &&
    selected != null &&
    rules.pending_prompt[1].incoming_attackers.includes(selected);
  const count = attack ? fight.attacks.size : fight.blocks.size;
  const title = attack
    ? name
      ? 'Choose a defender'
      : 'Declare attackers'
    : name
      ? incoming
        ? 'Choose a blocker'
        : 'Choose an attacker'
      : 'Declare blockers';
  const help = attack ? 'Select a creature, then a portrait.' : 'Pair your creatures with attackers.';
  const unblocked =
    rules.pending_prompt?.[0] === 'Declare_blockers'
      ? rules.pending_prompt[1].incoming_attackers.length - new Set(fight.blocks.values()).size
      : 0;
  const status = attack ? count + ' attacking' : unblocked ? unblocked + ' unblocked' : 'All blocked';
  return (
    <div className="combat-instructions">
      <div>
        <Icon name={attack ? 'swords' : 'shield'} />
        {title}
        <span>{status}</span>
      </div>
      <small>{name ?? (count ? 'Select an assigned creature to undo.' : help)}</small>
    </div>
  );
}

function Message({ phase }: { phase: string }) {
  const board = useBoard();
  const { view, me, rules, decision: d, setPanel, replay, catalog } = board;
  const prompt = rules.pending_prompt;
  const active = view.players.find((p) => p.seat === view.active_player)?.name ?? 'Opponent';
  const ours = view.active_player === me?.seat;
  const top = view.stack[0];
  if (rules.phase[0] === 'Finished') return null;
  if (d.review) return <Payment />;
  if (d.current)
    return (
      <Review
        card={playCard(board, d.current)}
        tag="Choose a target"
        title={d.current.kind[1].card_name}
        detail="Select a highlighted target"
        sub={
          d.targetMoves.length === 1
            ? '1 legal target'
            : `${d.targetMoves.length} legal choices across the table`
        }
        close={d.cancel}
      />
    );
  if (prompt?.[0] === 'Declare_attackers' || prompt?.[0] === 'Declare_blockers')
    return <Combat attack={prompt[0] === 'Declare_attackers'} />;
  if (prompt?.[0] === 'Opening_hand' || prompt?.[0] === 'Choose_options') return null;
  if (top) {
    const caster = view.players.find((p) => p.seat === top.controller)?.name;
    return (
      <Review
        card={resolveCard(top, catalog)}
        title={top.label}
        tag={replay ? 'Impact replay' : `${caster ?? 'Player'} · On the stack`}
        detail={
          top.targets.length
            ? 'Targeting ' + top.targets.map((t) => targetName(view, catalog, toTarget(t))).join(', ')
            : 'On the stack'
        }
        sub={
          replay ? (
            <>
              <Icon name="clock" /> 3s · Showing the last target
            </>
          ) : prompt ? (
            'Your response'
          ) : (
            `${view.stack.length} on stack`
          )
        }
        warn={replay}
        onClick={() => setPanel({ kind: 'stack' })}
      />
    );
  }
  if (d.hold && prompt?.[0] === 'Priority')
    return (
      <Review
        tag="Keeping mana available"
        title={d.hold.name}
        card={d.hold}
        detail="Choose a spell to review payment"
        sub={
          <>
            <Mana pips={manaColors(d.hold)} /> protected on your next cast
          </>
        }
        close={() => d.toggleHold(d.holdId!)}
      />
    );
  const waiting =
    rules.awaiting_seat != null ? view.players.find((p) => p.seat === rules.awaiting_seat)?.name : null;
  return (
    <div className="initiative">
      <span className="label">
        {prompt ? (ours ? 'Your turn' : 'Your priority') : ours ? 'Your turn' : active + '’s turn'}
      </span>
      <div className="headline">{phase}</div>
      {d.moves.length ? (
        <button className="small link" onClick={() => setPanel({ kind: 'moves' })}>
          Available plays <Icon name="right" />
        </button>
      ) : (
        <span className="small">
          {prompt
            ? 'You have priority'
            : waiting
              ? `Waiting for ${waiting}`
              : me
                ? 'Resolving…'
                : 'Spectating'}
        </span>
      )}
    </div>
  );
}

function action(board: Board, pass: () => void, skip: () => void) {
  const { decision: d, rules, replay, setPanel } = board;
  const prompt = rules.pending_prompt;
  if (replay) return { label: 'Skip', run: skip };
  if (d.review)
    return {
      label: d.payment?.release
        ? d.payment.preview.needs_choice ||
          d.payment.preview.is_special_action ||
          d.review.choice.kind[0] === 'Special_action'
          ? 'Release & confirm'
          : 'Release & cast'
        : d.payment?.preview.needs_choice
          ? 'Continue'
          : d.payment?.preview.is_activation
            ? 'Activate'
            : d.payment?.preview.is_special_action ||
                d.review.choice.kind[0] === 'Special_action'
              ? 'Confirm'
              : 'Cast spell',
      run: d.payment ? d.confirm : undefined,
      alt: d.canAdjust ? 'Adjust mana' : undefined,
      other: () => setPanel({ kind: 'mana' }),
    };
  if (d.targetMoves.length)
    return { label: 'Targets', run: () => setPanel({ kind: 'targets' }), alt: 'Cancel', other: d.cancel };
  if (prompt?.[0] === 'Declare_attackers' || prompt?.[0] === 'Declare_blockers') {
    const attack = prompt[0] === 'Declare_attackers',
      n = attack ? d.fight.attacks.size : d.fight.blocks.size;
    return {
      label: attack ? (n ? 'Attack · ' + n : 'No attacks') : n ? 'Block · ' + n : 'No blocks',
      run: d.fight.selected == null ? d.submitCombat : undefined,
      alt: 'Clear',
      other: d.clearFight,
    };
  }
  if (prompt?.[0] === 'Priority')
    return {
      label: 'Pass',
      run: pass,
      alt: d.moves.length ? 'All plays' : undefined,
      other: () => setPanel({ kind: 'moves' }),
    };
  return { label: board.me ? 'Waiting' : 'Spectating', run: undefined };
}

export function Ribbon({ pass, skip }: { pass: () => void; skip: () => void }) {
  const board = useBoard();
  const { view, rules, replay } = board;
  const step = ALL_STEPS.find((s) => s.key === view.step[0]);
  const phase =
    view.step[0] === 'First_main'
      ? 'First main phase'
      : view.step[0] === 'Second_main'
        ? 'Second main phase'
        : (step?.label ?? view.step[0]);
  const a = action(board, pass, skip);
  return (
    <>
      <div id="middle" aria-live="polite">
        <Message phase={phase} />
      </div>
      {rules.phase[0] !== 'Finished' && (
        <div id="action">
          <button className="major" disabled={!a.run} onClick={a.run}>
            {a.label}
          </button>
          <span id="phase">
            Turn {view.turn_number} <i /> {step?.short ?? phase}
          </span>
          {a.alt && (
            <button id="alt" onClick={a.other}>
              {a.alt}
            </button>
          )}
        </div>
      )}
      {replay && (
        <div key={view.stack[0].id} id="tempo">
          <div />
        </div>
      )}
    </>
  );
}

export function targetAnchor(t: RulesTarget) {
  return t[0] === 'Player' ? 'seat' + t[1] : t[0] === 'Permanent' ? 'p' + t[1] : 'stack-card-' + t[1];
}
