import { CardRef, PlayerView, RulesObjectStatus, resolveCard } from '../protocol';

function statusBadges(status: RulesObjectStatus): string[] {
  const labels: string[] = [];
  if (status.midway.length) labels.push(`Midway — ${status.midway.join(', ')}`);
  if (status.ring_bearer) labels.push('Ring-bearer');
  if (status.class_level !== null) labels.push(`Level ${status.class_level}`);
  if (status.foretold) labels.push('Foretold');
  if (status.suspended !== null) labels.push(`Suspended · ${status.suspended} time`);
  return labels;
}

export function objectStatusLabels(status?: RulesObjectStatus | null): string[] {
  if (!status) return [];
  const labels = statusBadges(status);
  if (status.attraction_lights.length) labels.unshift(`Lights ${status.attraction_lights.join(' · ')}`);
  return labels;
}

function AttractionLights({ lights }: { lights: number[] }) {
  if (lights.length === 0) return null;
  return (
    <span className="card-badge attraction-lights" aria-label={`Lights ${lights.join(', ')}`}>
      {lights.map((n) => <b key={n}>{n}</b>)}
    </span>
  );
}

export const RulesBadges = ({ status }: { status: RulesObjectStatus }) => (
  <>
    <AttractionLights lights={status.attraction_lights} />
    {statusBadges(status).map((label) => (
      <span className="card-badge rules-badge" key={label}>{label}</span>
    ))}
  </>
);

function hasAttractions(player: PlayerView): boolean {
  const status = player.rules_status;
  return !!(status?.attraction_deck_count || status?.junkyard.length || status?.last_visit
    || player.battlefield.some((o) => o.rules_status?.attraction_lights.length));
}

export function RulesStatusChip({ player, compact, onOpen }: {
  player: PlayerView;
  compact?: boolean;
  onOpen: (seat: number) => void;
}) {
  const status = player.rules_status;
  if (!status) return null;
  const showDeck = hasAttractions(player);
  const visit = status.last_visit;
  const description = [
    showDeck && `Attraction deck ${status.attraction_deck_count} · Junkyard ${status.junkyard.length}`,
    visit && `Last Visit ${visit.result} — ${visit.attractions.join(', ') || 'no matches'}`,
    status.wishboard_count > 0 && `Wishboard ${status.wishboard_count}`,
    status.tickets > 0 && `Tickets ${status.tickets}`,
    status.ring_level > 0 && `Ring level ${status.ring_level}`,
    status.restricted_mana.length > 0 && `Restricted mana ${status.restricted_mana.length}`,
  ].filter(Boolean).join(' · ');
  return (
    <button
      type="button"
      className={`rules-status-chip ${compact ? 'compact-stat-btn' : 'counter-chip'}`}
      title={description}
      aria-label={`${player.name} · ${description}`}
      onClick={(event) => { event.stopPropagation(); onOpen(player.seat); }}
    >
      {showDeck && <span>{compact ? 'A' : 'Attractions'} {status.attraction_deck_count}</span>}
      {visit && <b>{compact ? 'd6' : 'Visit'} {visit.result}</b>}
      {!compact && showDeck && <span>Junk {status.junkyard.length}</span>}
      {status.wishboard_count > 0 && (!compact || !showDeck) && <span>Wish {status.wishboard_count}</span>}
      {status.tickets > 0 && !compact && <span>{status.tickets} TK</span>}
      {status.ring_level > 0 && (!compact || !showDeck) && <span>Ring {status.ring_level}</span>}
      {status.restricted_mana.length > 0 && !compact && <span>◇{status.restricted_mana.length} restricted</span>}
      {compact && !showDeck && !status.wishboard_count && !status.ring_level && (
        status.tickets ? `${status.tickets} TK` : `◇${status.restricted_mana.length}`
      )}
    </button>
  );
}

export function RulesDetails({ player, wishboard, catalog }: {
  player: PlayerView;
  wishboard?: string[];
  catalog: ReadonlyMap<number, CardRef>;
}) {
  const status = player.rules_status;
  if (!status) return null;
  const visit = status.last_visit;
  const attractions = player.battlefield.filter((o) => o.rules_status?.attraction_lights.length);
  const bearer = player.battlefield.find((o) => o.rules_status?.ring_bearer);
  return (
    <section className="player-rules-details" aria-label="Rules details">
      {hasAttractions(player) && (
        <>
          <h3>Attractions</h3>
          <div className="rules-deck-counts">
            <span>Deck <b>{status.attraction_deck_count}</b></span>
            <span>Junkyard <b>{status.junkyard.length}</b></span>
            <span>Visits this turn <b>{status.visits_this_turn}</b></span>
          </div>
          {visit && (
            <div className="rules-visit">
              <strong>Last Visit · {visit.result}</strong>
              <span>Rolled {visit.rolls.join(', ')} · {visit.attractions.join(', ') || 'No matches'}</span>
            </div>
          )}
          {attractions.map((obj) => (
            <div key={obj.id} className="modal-list-row">
              <div>
                <strong>{resolveCard(obj, catalog)?.name ?? 'Attraction'}</strong>
                {obj.rules_status?.midway.map((card, i) => (
                  <div key={i} className="rules-midway">Midway — {card}</div>
                ))}
              </div>
              <AttractionLights lights={obj.rules_status!.attraction_lights} />
            </div>
          ))}
          {status.junkyard.length > 0 && (
            <details><summary>Junkyard · {status.junkyard.length}</summary>
              <ul>{status.junkyard.map((name, i) => <li key={i}>{name}</li>)}</ul>
            </details>
          )}
        </>
      )}
      {status.wishboard_count > 0 && (wishboard?.length ? (
        <details><summary>Wishboard · {status.wishboard_count}</summary>
          <ul>{wishboard.map((name, i) => <li key={i}>{name}</li>)}</ul>
        </details>
      ) : <strong>Wishboard · {status.wishboard_count}</strong>)}
      {status.tickets > 0 && <span>Tickets · {status.tickets}</span>}
      {status.ring_level > 0 && (
        <span>Ring level {status.ring_level} · {bearer ? resolveCard(bearer, catalog)?.name : 'No Ring-bearer'}</span>
      )}
      {status.restricted_mana.map(([symbol, types], i) => (
        <span key={i}>{`{${symbol}}`} · {types.join(' or ')} spells only</span>
      ))}
    </section>
  );
}
