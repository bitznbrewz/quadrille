import React, { useMemo, useState } from 'react';
import { formatCompileStage, formatCompiledRulesStatus } from '../protocol';
import type {
  CompileStage,
  CompiledCardReport,
  CompiledRulesStatus,
  DeckCoverageSummary,
  Seat,
} from '../protocol';

export interface CompileJobState {
  active: boolean;
  seq: number | null;
  targetSeat: Seat | null;
  completed: number;
  total: number;
  currentCard: string | null;
  stage: CompileStage | null;
  result: {
    catalog_added: number;
    rules_compiled: number;
    rules_failed: number;
    results: CompiledCardReport[];
    warnings: string[];
  } | null;
  error: string | null;
}

export const INITIAL_COMPILE_JOB_STATE: CompileJobState = {
  active: false,
  seq: null,
  targetSeat: null,
  completed: 0,
  total: 0,
  currentCard: null,
  stage: null,
  result: null,
  error: null,
};

export interface CardCoverageWidgetProps {
  coverage: DeckCoverageSummary;
  compileState: CompileJobState;
  onCompileMissing: (opts: {
    compileCatalog: boolean;
    compileRules: boolean;
    targetSeat?: Seat | null;
  }) => void;
  onRequestEngineUpgrade?: (opts: { targetSeat?: Seat | null }) => void;
  upgradeRequesting?: boolean;
  targetSeat?: Seat | null;
  seatLabel?: string | null;
  compact?: boolean;
  disabledReason?: string | null;
}

interface MissingCardChip {
  name: string;
  tag: 'Both' | 'Cat' | 'CR';
}

const SparkAnvilEmblem: React.FC<{ active?: boolean; complete?: boolean }> = ({
  active = false,
  complete = false,
}) => (
  <svg
    className={`forge-anvil-svg ${active ? 'is-forging' : ''}`}
    width="20"
    height="20"
    viewBox="0 0 24 24"
    fill="none"
    aria-hidden="true"
  >
    <path
      d="M12 1.8L13.15 4.85L16.2 6L13.15 7.15L12 10.2L10.85 7.15L7.8 6L10.85 4.85L12 1.8Z"
      fill={
        active
          ? 'var(--sig-cobalt)'
          : complete
            ? 'var(--sig-celadon)'
            : 'var(--sig-brass)'
      }
    />
    <path
      d="M4 12.2H18.4C19.6 12.2 20.6 12.7 21.3 13.5L18.2 15.6H16.2L17.4 19.6H6.6L7.8 15.6H6.2C4.7 15.6 3.5 14.4 3.2 12.9C3.1 12.5 3.5 12.2 4 12.2Z"
      fill={complete ? 'var(--sig-celadon)' : 'var(--sig-brass)'}
      opacity="0.9"
    />
    <rect
      x="5"
      y="19.6"
      width="14"
      height="2"
      rx="1"
      fill={complete ? 'var(--sig-celadon-border)' : 'var(--sig-brass-border)'}
    />
    <circle cx="12" cy="6" r="1.15" fill="var(--sig-celadon)" />
  </svg>
);

function formatRoleLabel(role: string): string {
  return role.replace(/_/g, ' ');
}

function statusMeta(status: CompiledRulesStatus): {
  tone: 'celadon' | 'brass' | 'vermilion' | 'muted';
  label: string;
} {
  const label = formatCompiledRulesStatus(status);
  switch (status[0]) {
    case 'Full':
    case 'Builtin':
      return { tone: 'celadon', label };
    case 'Partial':
      return { tone: 'brass', label };
    case 'Failed':
      return { tone: 'vermilion', label };
    case 'Skipped':
      return { tone: 'muted', label };
    default: {
      const _exhaustive: never = status[0];
      return { tone: 'muted', label: String(_exhaustive) };
    }
  }
}

export const CardCoverageWidget: React.FC<CardCoverageWidgetProps> = ({
  coverage,
  compileState,
  onCompileMissing,
  onRequestEngineUpgrade,
  upgradeRequesting = false,
  targetSeat = null,
  seatLabel = null,
  compact = false,
  disabledReason = null,
}) => {
  const [showAllChips, setShowAllChips] = useState(false);
  const [showDetails, setShowDetails] = useState(false);
  const [wantCatalog, setWantCatalog] = useState(true);
  const [wantRules, setWantRules] = useState(true);
  const [expandedCards, setExpandedCards] = useState<Record<string, boolean>>({});
  const [expandedSexp, setExpandedSexp] = useState<Record<string, boolean>>({});

  const missingChips = useMemo<MissingCardChip[]>(() => {
    const catSet = new Set(coverage.missing_catalog_cards);
    const rulesSet = new Set(coverage.missing_rules_cards);
    const seen = new Set<string>();
    const out: MissingCardChip[] = [];

    for (const name of coverage.missing_rules_cards) {
      if (seen.has(name)) continue;
      seen.add(name);
      out.push({ name, tag: catSet.has(name) ? 'Both' : 'CR' });
    }
    for (const name of coverage.missing_catalog_cards) {
      if (seen.has(name)) continue;
      seen.add(name);
      out.push({ name, tag: rulesSet.has(name) ? 'Both' : 'Cat' });
    }
    return out;
  }, [coverage.missing_catalog_cards, coverage.missing_rules_cards]);

  const hasMissingCat = coverage.missing_catalog_cards.length > 0;
  const hasMissingRules = coverage.missing_rules_cards.length > 0;
  const totalMissing = missingChips.length;
  const allCompiled = !hasMissingCat && !hasMissingRules;

  const normalizedTarget = targetSeat ?? null;
  const normalizedJobTarget = compileState.targetSeat ?? null;
  const isMatchingJob = normalizedJobTarget === normalizedTarget;
  const isThisJobActive = compileState.active && isMatchingJob;
  const isOtherJobActive = compileState.active && !isMatchingJob;

  const effectiveCatalog = hasMissingCat ? (hasMissingRules ? wantCatalog : true) : false;
  const effectiveRules = hasMissingRules ? (hasMissingCat ? wantRules : true) : false;

  const selectedCompileCount = useMemo(() => {
    const set = new Set<string>();
    if (effectiveCatalog) {
      for (const c of coverage.missing_catalog_cards) set.add(c);
    }
    if (effectiveRules) {
      for (const c of coverage.missing_rules_cards) set.add(c);
    }
    return set.size;
  }, [effectiveCatalog, effectiveRules, coverage.missing_catalog_cards, coverage.missing_rules_cards]);

  const progressRatio =
    compileState.total > 0
      ? Math.min(1, Math.max(0.08, compileState.completed / compileState.total))
      : 0.2;

  const maxPreviewChips = compact ? 5 : 6;
  const visibleChips = showAllChips ? missingChips : missingChips.slice(0, maxPreviewChips);
  const hiddenChipCount = Math.max(0, missingChips.length - visibleChips.length);

  const toggleRow = (key: string) => {
    setExpandedCards((prev) => ({ ...prev, [key]: !prev[key] }));
  };

  const toggleSexp = (key: string) => {
    setExpandedSexp((prev) => ({ ...prev, [key]: !prev[key] }));
  };

  const canTriggerCompile =
    !disabledReason &&
    !compileState.active &&
    selectedCompileCount > 0 &&
    (effectiveCatalog || effectiveRules);

  const requestedUpgradeSet = useMemo(
    () => new Set(coverage.upgrade_requested_cards ?? []),
    [coverage.upgrade_requested_cards],
  );

  const upgradeGapCards = useMemo(() => {
    const seen = new Set<string>();
    const out: string[] = [];
    for (const name of coverage.missing_rules_cards) {
      if (!seen.has(name)) {
        seen.add(name);
        out.push(name);
      }
    }
    for (const [name] of coverage.partial_rules_cards) {
      if (!seen.has(name)) {
        seen.add(name);
        out.push(name);
      }
    }
    return out;
  }, [coverage.missing_rules_cards, coverage.partial_rules_cards]);

  const unrequestedUpgradeCount = useMemo(
    () => upgradeGapCards.filter((name) => !requestedUpgradeSet.has(name)).length,
    [upgradeGapCards, requestedUpgradeSet],
  );

  const showUpgradeButton =
    Boolean(coverage.upgrade_webhook_configured) &&
    Boolean(onRequestEngineUpgrade) &&
    upgradeGapCards.length > 0 &&
    !isThisJobActive;

  const showResultSection = isMatchingJob && compileState.result !== null;
  const showErrorBanner = isMatchingJob && Boolean(compileState.error);

  const headline = isThisJobActive
    ? compileState.currentCard
      ? `Sparky is learning ${compileState.currentCard}…`
      : 'Sparky is reading your cards…'
    : allCompiled
      ? `All ${coverage.total_unique} cards ready to play`
      : totalMissing === 1
        ? '1 card Sparky hasn’t learned yet'
        : `${totalMissing} cards Sparky hasn’t learned yet`;

  const learnedCount =
    compileState.result !== null
      ? Math.max(compileState.result.rules_compiled, compileState.result.catalog_added)
      : 0;

  return (
    <section
      className={`forge-widget ${compact ? 'is-compact' : ''} ${allCompiled ? 'is-complete' : 'has-missing'} ${isThisJobActive ? 'is-active' : ''}`}
      aria-label="Sparky Card Forge"
    >
      {/* Clean Single-Line Header + Primary CTA */}
      <div className="forge-top-row">
        <div className="forge-lead">
          <SparkAnvilEmblem active={isThisJobActive} complete={allCompiled} />
          <div className="forge-headline-group">
            <span className="forge-headline">{headline}</span>
            {seatLabel && <span className="forge-seat-sub">{seatLabel}</span>}
          </div>
        </div>

        <div className="forge-top-actions">
          {isThisJobActive ? (
            <span className="forge-live-counter">
              {compileState.total > 0
                ? `${compileState.completed} / ${compileState.total}`
                : formatCompileStage(compileState.stage)}
            </span>
          ) : totalMissing > 0 ? (
            <button
              type="button"
              className="forge-cta-btn"
              disabled={!canTriggerCompile}
              title={
                disabledReason ??
                (isOtherJobActive
                  ? 'Sparky is busy learning another seat’s deck'
                  : 'Ask Sparky to learn these missing cards')
              }
              onClick={() =>
                onCompileMissing({
                  compileCatalog: effectiveCatalog,
                  compileRules: effectiveRules,
                  targetSeat: normalizedTarget,
                })
              }
            >
              {isOtherJobActive
                ? 'Sparky busy…'
                : `✦ Import Missing (${selectedCompileCount})`}
            </button>
          ) : (
            coverage.rules_runtime_compiled > 0 && (
              <span
                className="forge-ready-pill"
                title="Cards Sparky learned for this table"
              >
                +{coverage.rules_runtime_compiled} learned
              </span>
            )
          )}

          {showUpgradeButton && unrequestedUpgradeCount > 0 && (
            <button
              type="button"
              className="forge-cta-btn"
              disabled={Boolean(disabledReason) || compileState.active || upgradeRequesting}
              title="Send these unsupported cards to T3 Code to add full engine support"
              onClick={() => onRequestEngineUpgrade?.({ targetSeat: normalizedTarget })}
            >
              {upgradeRequesting
                ? 'Requesting…'
                : unrequestedUpgradeCount > 25
                  ? `Request Engine Upgrade (25 of ${unrequestedUpgradeCount})`
                  : `Request Engine Upgrade (${unrequestedUpgradeCount})`}
            </button>
          )}

          {showUpgradeButton && unrequestedUpgradeCount === 0 && (
            <span
              className="forge-ready-pill"
              title="An engine upgrade has been requested in T3 Code for these cards"
            >
              Upgrade requested ({requestedUpgradeSet.size})
            </span>
          )}

          <button
            type="button"
            className={`forge-details-toggle ${showDetails ? 'is-open' : ''}`}
            aria-expanded={showDetails}
            onClick={() => setShowDetails((v) => !v)}
          >
            {showDetails ? 'Hide details' : 'Details'}
            <span aria-hidden="true">{showDetails ? ' ▾' : ' ▸'}</span>
          </button>
        </div>
      </div>

      {/* Live Progress Bar (only while Sparky is working) */}
      {isThisJobActive && (
        <div className="forge-live-block" role="status" aria-live="polite">
          <div className="forge-live-rail">
            <span
              className="forge-live-fill"
              style={{ transform: `scaleX(${progressRatio})` }}
            />
          </div>
          <span className="forge-live-stage">{formatCompileStage(compileState.stage)}…</span>
        </div>
      )}

      {/* Missing Card Pills (clean, breathable, no noisy technical tags) */}
      {!isThisJobActive && missingChips.length > 0 && (
        <div className="forge-chip-tray">
          {visibleChips.map((chip) => (
            <span
              key={chip.name}
              className="forge-card-chip"
              title={
                chip.tag === 'Both'
                  ? `${chip.name} — missing from Catalog & Rules Engine`
                  : chip.tag === 'Cat'
                    ? `${chip.name} — missing from Card Catalog`
                    : `${chip.name} — missing from Rules Engine`
              }
            >
              <span className="forge-chip-dot" aria-hidden="true" />
              <span className="forge-chip-name">{chip.name}</span>
            </span>
          ))}
          {hiddenChipCount > 0 && (
            <button
              type="button"
              className="forge-chip-more-btn"
              onClick={() => setShowAllChips(true)}
            >
              +{hiddenChipCount} more
            </button>
          )}
          {showAllChips && missingChips.length > maxPreviewChips && (
            <button
              type="button"
              className="forge-chip-more-btn"
              onClick={() => setShowAllChips(false)}
            >
              Less
            </button>
          )}
        </div>
      )}

      {/* Subtle status notice if disabled or Sparky offline */}
      {disabledReason && !isThisJobActive && totalMissing > 0 && (
        <div className="forge-subtle-note">{disabledReason}</div>
      )}
      {!disabledReason && !coverage.sparky_configured && hasMissingRules && !isThisJobActive && (
        <div className="forge-subtle-note">
          Sparky server isn’t configured — basic cards still compile offline.
        </div>
      )}

      {/* Error Banner */}
      {showErrorBanner && (
        <div className="forge-error-banner" role="alert">
          Couldn’t reach Sparky: {compileState.error}
        </div>
      )}

      {/* Friendly One-Line Result Toast (details stay neatly collapsed unless opened) */}
      {showResultSection && compileState.result && !isThisJobActive && (
        <div className="forge-result-summary-bar">
          <span className="forge-result-summary-text">
            {learnedCount > 0 ? (
              <>
                <span className="forge-ok-dot" aria-hidden="true">
                  ✓
                </span>{' '}
                Sparky learned <strong>{learnedCount}</strong>{' '}
                {learnedCount === 1 ? 'card' : 'cards'}
              </>
            ) : (
              'No new cards needed'
            )}
            {compileState.result.rules_failed > 0 && (
              <span className="forge-failed-inline">
                {' '}
                · {compileState.result.rules_failed}{' '}
                {compileState.result.rules_failed === 1 ? 'needs' : 'need'} manual play
              </span>
            )}
          </span>
          {compileState.result.results.length > 0 && !showDetails && (
            <button
              type="button"
              className="forge-inline-link"
              onClick={() => setShowDetails(true)}
            >
              Inspect {compileState.result.results.length} cards ▸
            </button>
          )}
        </div>
      )}

      {/* Collapsible Engineering Details & Card Inspector Drawer */}
      {showDetails && (
        <div className="forge-details-drawer">
          <div className="forge-stats-strip">
            <span>
              Catalog: <strong>{coverage.catalog_covered}/{coverage.total_unique}</strong>
            </span>
            <span className="forge-dot-sep">·</span>
            <span>
              Rules: <strong className="tone-celadon">{coverage.rules_full}</strong> full,{' '}
              <strong className="tone-brass">{coverage.rules_partial}</strong> partial,{' '}
              <strong>{coverage.rules_fallback}</strong> uncompiled
            </span>
          </div>

          {hasMissingCat && hasMissingRules && !isThisJobActive && (
            <div className="forge-target-toggles">
              <label className="forge-toggle-check">
                <input
                  type="checkbox"
                  checked={wantCatalog}
                  disabled={Boolean(disabledReason) || compileState.active}
                  onChange={(e) => setWantCatalog(e.target.checked)}
                />
                <span>Catalog ({coverage.missing_catalog_cards.length})</span>
              </label>
              <label className="forge-toggle-check">
                <input
                  type="checkbox"
                  checked={wantRules}
                  disabled={Boolean(disabledReason) || compileState.active}
                  onChange={(e) => setWantRules(e.target.checked)}
                />
                <span>Rules Engine ({coverage.missing_rules_cards.length})</span>
              </label>
            </div>
          )}

          {showResultSection && compileState.result && compileState.result.warnings.length > 0 && (
            <ul className="forge-warnings-list">
              {compileState.result.warnings.map((w, idx) => (
                <li key={idx}>{w}</li>
              ))}
            </ul>
          )}

          {showResultSection && compileState.result && compileState.result.results.length > 0 && (
            <div className="forge-results-list">
              {compileState.result.results.map((item, idx) => {
                const rowKey = `${item.card_name}-${idx}`;
                const meta = statusMeta(item.rules_status);
                const isOpen = Boolean(expandedCards[rowKey]);
                const isSexpOpen = Boolean(expandedSexp[rowKey]);
                return (
                  <div
                    key={rowKey}
                    className={`forge-result-row ${isOpen ? 'is-open' : ''}`}
                  >
                    <button
                      type="button"
                      className="forge-result-trigger"
                      aria-expanded={isOpen}
                      onClick={() => toggleRow(rowKey)}
                    >
                      <span
                        className={`forge-status-dot tone-${meta.tone}`}
                        title={meta.label}
                        aria-label={meta.label}
                      />
                      <span className="forge-result-name">{item.card_name}</span>
                      {item.summary && (
                        <span className="forge-result-summary-inline">{item.summary}</span>
                      )}
                      <span className="forge-chevron" aria-hidden="true">
                        {isOpen ? '▾' : '▸'}
                      </span>
                    </button>

                    {isOpen && (
                      <div className="forge-inspector">
                        <div className="forge-inspector-top">
                          <span className={`forge-status-pill tone-${meta.tone}`}>
                            {meta.label}
                          </span>
                          {item.catalog_roles.length > 0 && (
                            <span className="forge-inspector-roles">
                              {item.catalog_roles.map(formatRoleLabel).join(' · ')}
                            </span>
                          )}
                        </div>
                        <div className="forge-inspector-summary">
                          {item.summary || 'No rules summary reported.'}
                        </div>
                        {item.rules_omissions && (
                          <div className="forge-inspector-omission">
                            <strong>Note:</strong> {item.rules_omissions}
                          </div>
                        )}
                        {item.warnings.length > 0 && (
                          <ul className="forge-inspector-warnings">
                            {item.warnings.map((w, wi) => (
                              <li key={wi}>{w}</li>
                            ))}
                          </ul>
                        )}
                        {item.sexp_preview && (
                          <div className="forge-sexp-wrap">
                            <button
                              type="button"
                              className="forge-sexp-toggle"
                              onClick={() => toggleSexp(rowKey)}
                            >
                              {isSexpOpen ? '▾ Hide engine S-exp' : '▸ Show engine S-exp'}
                            </button>
                            {isSexpOpen && (
                              <pre className="forge-sexp-pre">{item.sexp_preview}</pre>
                            )}
                          </div>
                        )}
                      </div>
                    )}
                  </div>
                );
              })}
            </div>
          )}
        </div>
      )}
    </section>
  );
};
