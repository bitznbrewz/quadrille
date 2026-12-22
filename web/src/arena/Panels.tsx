import { useLayoutEffect, useRef, useState, type ReactNode } from 'react';
import { CardPreview } from '../components/CardZoom';
import { objectStatusLabels } from '../components/RulesStatus';
import { resolveCard, type CardRef, type VisibleObject } from '../protocol';
import { tableStore } from '../store/tableStore';
import { pileNames, useBoard, type Panel } from './arenaContext';
import {
  findObject,
  groupPlays,
  manaColors,
  targetName,
  targetOf,
  targetSeat,
  toTarget,
  visibleCard,
  type Play,
} from './model';
import { colorNames, Icon, Mana } from './Icons';
import { Picture } from './Pieces';
import { playCard } from './Ribbon';
import { colors } from './useDecision';

function Dialog({ title, children, close }: { title: string; children: ReactNode; close: () => void }) {
  const ref = useRef<HTMLDialogElement>(null);
  useLayoutEffect(() => {
    tableStore.setHovered(null);
    const el = ref.current!;
    if (el.showModal) el.showModal();
    else el.open = true;
    return () => el.close?.();
  }, []);
  return (
    <dialog
      className="zonehelp"
      ref={ref}
      aria-label={title}
      onCancel={(e) => {
        e.preventDefault();
        close();
      }}
      onClick={(e) => {
        if (e.target === e.currentTarget) close();
      }}
    >
      <header>
        <span className="headline">{title}</span>
        <button className="close" aria-label="Close" onClick={close}>
          <Icon name="x" />
        </button>
      </header>
      <div className="scroll">{children}</div>
    </dialog>
  );
}

function Item({
  card,
  index = 0,
  name,
  detail,
  onClick,
  ready = false,
}: {
  card?: CardRef | null;
  index?: number;
  name: string;
  detail?: ReactNode;
  onClick: () => void;
  ready?: boolean;
}) {
  return (
    <button type="button" className={'item' + (ready ? ' checked' : '')} onClick={onClick}>
      {card && (
        <span className="thumb">
          <Picture card={card} index={index} />
        </span>
      )}
      <span className="words">
        <strong>{name}</strong>
        {detail && <small>{detail}</small>}
      </span>
      <Icon name="right" />
    </button>
  );
}

function Inspect({ card, obj }: { card: CardRef; obj?: VisibleObject }) {
  const { decision: d, begin, useCard, view, catalog } = useBoard();
  const [index, setIndex] = useState(obj?.active_face ?? 0);
  const choices = obj ? d.offered(obj.id) : [];
  const hold = obj && d.canHold(obj.id);
  const target = obj && d.aiming(['Permanent', obj.id]);
  const assignment =
    obj &&
    obj.zone[0] === 'Battlefield' &&
    (view.players.some((p) => p.battlefield.some((o) => o.attached_to === obj.id)) ||
      obj.attached_to != null);
  const actions = choices.length > 0 && !d.review && !d.targetMoves.length;
  const status = objectStatusLabels(obj?.rules_status);
  return (
    <div className="arena-inspect">
      <div className="arena-card">
        <CardPreview card={card} activeFace={index} obj={obj} />
      </div>
      {status.map((label) => (
        <p key={label}>{label}</p>
      ))}
      {assignment && obj && (
        <div>
          {obj.attached_to != null && (
            <p>Attached to {targetName(view, catalog, ['Permanent', obj.attached_to])}</p>
          )}
          {view.players.flatMap((p) =>
            p.battlefield
              .filter((o) => o.attached_to === obj.id)
              .map((o) => <p key={o.id}>Attached · {visibleCard(o, catalog)?.name}</p>),
          )}
        </div>
      )}
      <footer>
        {card.faces.length > 1 && (
          <button onClick={() => setIndex((index + 1) % card.faces.length)}>Other face</button>
        )}
        {hold && (
          <button onClick={() => d.toggleHold(obj.id)}>
            <Icon name="shield" />
            {obj.id === d.holdId ? 'Release mana' : 'Keep mana available'} <Mana pips={manaColors(card)} />
          </button>
        )}
        {target ? (
          <button className="commit" onClick={() => useCard(obj)}>
            Select target
          </button>
        ) : (
          actions && (
            <button className="commit" onClick={() => begin(choices)}>
              {choices.length === 1 && choices[0].kind[0] === 'Play_land' ? 'Play land' : 'Review play'}
            </button>
          )
        )}
      </footer>
    </div>
  );
}

function PlayOption({ group, specific }: { group: Play[]; specific: boolean }) {
  const board = useBoard();
  const { view, catalog, begin, pin } = board;
  const p = group[0],
    target = targetOf(p);
  let card = playCard(board, p);
  const owner = targetSeat(view, target);
  const player = view.players.find((q) => q.seat === owner);
  if (specific && target) {
    if (target[0] === 'Permanent') {
      const obj = findObject(view, target[1]);
      card = obj ? visibleCard(obj, catalog) : null;
    } else if (target[0] === 'Stack_item')
      card = resolveCard(
        view.stack.find((item) => item.id === target[1]),
        catalog,
      );
    else card = null;
  }
  const name = specific && target ? targetName(view, catalog, target) : p.kind[1].card_name;
  const detail = specific && target
    ? `${player?.name ?? ''} · ${target[0].replace('_', ' ')} #${target[1]} · ${p.description}`
    : group.length > 1
      ? `${group.length} possible targets`
      : p.description;
  return (
    <Item
      card={card}
      name={name}
      detail={detail}
      onClick={() => {
        if (specific) {
          pin(null);
          board.decision.choose(p);
        } else begin(group);
      }}
    />
  );
}

function PaymentOptions() {
  const { decision: d, setPanel, view, catalog } = useBoard();
  const { payment, review, hold, holdId } = d;
  if (!review) return null;
  const reserve = review.reserve;
  const extra = payment ? payment.payment.leave_open.slice(reserve.length).map(([c]) => c) : review.extra;
  const preview = payment?.preview;
  const paid = preview && d.canAdjust ? [...preview.tapped, ...preview.spent] : [];
  return (
    <>
      <p>Choose colors to keep available. The server will recalculate the payment before you confirm.</p>
      {hold && reserve.length > 0 && holdId != null && (
        <button className="item" onClick={() => d.toggleHold(holdId)}>
          <Icon name="shield" />
          <span className="words">
            Release {hold.name}
            <Mana pips={reserve} />
          </span>
        </button>
      )}
      <div className="mana-buttons">
        {colors.map((c) => (
          <button
            key={c}
            aria-label={'Keep one more ' + colorNames[c]}
            disabled={!d.canAdjust || extra.length + reserve.length >= 16}
            onClick={() => d.setExtra([...extra, c])}
          >
            <Mana pips={[c]} /> +
          </button>
        ))}
      </div>
      <div className="extra-pips">
        {extra.length > 0 ? (
          <>
            <Mana pips={extra} />
            <button onClick={() => d.setExtra(extra.slice(0, -1))}>Undo</button>
            <button onClick={() => d.setExtra([])}>Reset</button>
          </>
        ) : (
          <small>No additional colors held</small>
        )}
      </div>
      {payment?.release && (
        <p>
          There is no payment that preserves this hold. Cancel to keep it, or confirm its release on the
          board.
        </p>
      )}
      <p role="status">
        {d.error ??
          payment?.warning ??
          (preview
            ? `${preview.open_sources} sources open${preview.life_paid ? ' · Pay ' + preview.life_paid + ' life' : ''}${preview.needs_choice ? ' · More choices follow' : ''}`
            : 'Checking payment…')}
      </p>
      {paid.map((id) => (
        <Item
          key={id}
          name={targetName(view, catalog, ['Permanent', id])}
          detail={(preview?.spent.includes(id) ? 'Spend' : 'Tap') + ' · Try another source'}
          onClick={() => d.setExtra(extra, id)}
        />
      ))}
      <footer>
        <button className="commit" onClick={() => setPanel(null)}>
          Back to review
        </button>
      </footer>
    </>
  );
}

export function Panels({ panel, menu }: { panel: Panel | null; menu: ReactNode }) {
  const board = useBoard();
  const { decision: d, view, catalog, setPanel, inspect, aim, rules, me, begin } = board;
  const close = () => setPanel(null);
  // A card that leaves the projection must also lose its inspection state.
  // Otherwise the dialog reopens if the same object returns, blocking shortcuts meanwhile.
  const obj = panel?.kind === 'inspect' ? findObject(view, panel.id) : undefined;
  const card = panel?.kind === 'stack-card'
    ? resolveCard(view.stack.find((s) => s.id === panel.id), catalog)
    : obj && visibleCard(obj, catalog);
  const lostCard = (panel?.kind === 'inspect' || panel?.kind === 'stack-card') && !card;
  useLayoutEffect(() => {
    if (lostCard) setPanel(null);
  }, [lostCard, setPanel]);
  const intent = d.intent;
  if (intent.kind === 'choices')
    return (
      <Dialog title="Choose a play" close={d.cancel}>
        {intent.groups.map((group) => (
          <PlayOption key={group[0].index} group={group} specific={intent.specific} />
        ))}
      </Dialog>
    );
  if (!panel) return null;
  switch (panel.kind) {
    case 'menu':
      return (
        <Dialog title="Table settings" close={close}>
          {menu}
        </Dialog>
      );
    case 'mana':
      return d.review ? (
        <Dialog title="Adjust payment" close={close}>
          <PaymentOptions />
        </Dialog>
      ) : null;
    case 'inspect': {
      return obj && card ? (
        <Dialog key={obj.id} title={card.name} close={close}>
          <Inspect card={card} obj={obj} />
        </Dialog>
      ) : null;
    }
    case 'spell':
    case 'stack-card': {
      const face = panel.kind === 'stack-card' ? card : d.current ? playCard(board, d.current) : d.hold;
      return face ? (
        <Dialog key={face.name} title={face.name} close={close}>
          <Inspect card={face} />
        </Dialog>
      ) : null;
    }
    case 'moves':
      return (
        <Dialog title="Available plays" close={close}>
          {groupPlays(d.moves).map((group) => (
            <PlayOption key={group[0].index} group={group} specific={false} />
          ))}
          {!d.moves.length && <p>No plays available at this time.</p>}
        </Dialog>
      );
    case 'targets':
      return (
        <Dialog title="Choose a target" close={close}>
          {d.targetMoves.map((choice) => (
            <PlayOption key={choice.index} group={[choice]} specific />
          ))}
        </Dialog>
      );
    case 'stack':
      return (
        <Dialog title="Stack" close={close}>
          {view.stack.map((item, i) => {
            const card = resolveCard(item, catalog);
            const legal = d.aiming(['Stack_item', item.id]);
            const player = view.players.find((p) => p.seat === item.controller);
            const label = [
              i === 0 ? 'Top' : null,
              player?.name,
              ...item.targets.map((t) => '→ ' + targetName(view, catalog, toTarget(t))),
            ]
              .filter(Boolean)
              .join(' · ');
            return (
              <Item
                key={item.id}
                name={item.label}
                card={card}
                detail={legal ? 'Target · ' + label : label}
                ready={legal}
                onClick={() => {
                  if (legal) aim(['Stack_item', item.id]);
                  else if (card) setPanel({ kind: 'stack-card', id: item.id });
                }}
              />
            );
          })}
          {!view.stack.length && <p>The stack is empty.</p>}
        </Dialog>
      );
    case 'pile': {
      const player = view.players.find((p) => p.seat === panel.seat);
      if (!player || (panel.pile === 'hand' && me !== player)) return null;
      const objects = player[panel.pile];
      const meta = rules.players_meta.find((p) => p.seat === player.seat);
      return (
        <Dialog title={`${player.name} · ${pileNames[panel.pile]} (${objects.length})`} close={close}>
          {panel.pile === 'battlefield' && meta && (
            <p>
              {meta.open_mana_sources} open sources ·{' '}
              {meta.mana_pool.length
                ? 'Floating ' + meta.mana_pool.map(([c, n]) => n + c).join(' ')
                : 'Empty mana pool'}
            </p>
          )}
          {objects.map((obj) => {
            const card = visibleCard(obj, catalog);
            const actions = d.offered(obj.id);
            return (
              <div className="pile-option" key={obj.id}>
                <Item
                  card={card}
                  index={obj.active_face}
                  name={card?.name ?? 'Face down'}
                  ready={actions.length > 0}
                  detail={[
                    obj.face_down && card && 'Face down',
                    obj.tapped && 'Tapped',
                    obj.prepared_spell && 'Prepared · ' + obj.prepared_spell,
                    ...objectStatusLabels(obj.rules_status),
                    card?.type_line,
                  ]
                    .filter(Boolean)
                    .join(' · ')}
                  onClick={() => inspect(obj)}
                />
                {actions.length > 0 && d.intent.kind === 'idle' && (
                  <button onClick={() => begin(actions)}>Play</button>
                )}
              </div>
            );
          })}
          {!objects.length && <p>This zone is empty.</p>}
        </Dialog>
      );
    }
  }
}
