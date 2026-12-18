import React from 'react';
import {
  CardRef,
  Command,
  PlayerView,
  Seat,
  cmd,
} from '../protocol';
import { tableStore } from '../store/tableStore';
import { BoardSurface } from './BoardSurface';
import { ContextMenuTarget } from './ContextMenu';
import { LibraryTop } from './LibraryTop';

interface OpponentFocusDrawerProps {
  opponent: PlayerView;
  allPlayers: PlayerView[];
  catalog: ReadonlyMap<number, CardRef>;
  mySeat: Seat | null;
  isRulesActive?: boolean;
  attackingIds?: ReadonlySet<number>;
  blockingIds?: ReadonlySet<number>;
  legalTargetObjectIds?: ReadonlySet<number>;
  selectedTargetObjectId?: number | null;
  pendingPickMode: 'none' | 'attach' | 'arrow' | 'rules-target';
  onCommand: (c: Command) => number;
  onOpenContextMenu: (e: React.MouseEvent, target: ContextMenuTarget) => void;
  onOpenPile: (seat: Seat, pile: 'graveyard' | 'exile' | 'command') => void;
  onOpenPlayerDetails: (seat: Seat) => void;
  onPickTargetObject: (objectId: number) => void;
}

/**
 * Phase 5 Click-to-Focus Opponent Drawer.
 * Expands any opponent's battlefield into a crisp full-width inspection surface
 * positioned cleanly above your hand & priority controls.
 */
export const OpponentFocusDrawer: React.FC<OpponentFocusDrawerProps> = ({
  opponent,
  allPlayers,
  catalog,
  mySeat,
  isRulesActive = false,
  attackingIds,
  blockingIds,
  legalTargetObjectIds,
  selectedTargetObjectId = null,
  pendingPickMode,
  onCommand,
  onOpenContextMenu,
  onOpenPile,
  onOpenPlayerDetails,
  onPickTargetObject,
}) => {
  const canAct = mySeat !== null;
  const maxCmdrDmg = opponent.commander_damage.reduce((m, e) => Math.max(m, e.damage), 0);

  return (
    <div className="focus-drawer" role="dialog" aria-label={`Inspecting ${opponent.name}'s battlefield`}>
      <div className="focus-drawer-head">
        <div className="focus-drawer-title">
          <span className="focus-badge">FOCUSED SEAT {opponent.seat + 1}</span>
          <strong>{opponent.name}</strong>
          <span className="focus-meta">
            Life: <strong>{opponent.life}</strong> · Permanents: <strong>{opponent.battlefield.length}</strong> · Hand: <strong>{opponent.hand_count}</strong> ·{' '}
            {isRulesActive && opponent.revealed_library_top ? (
              <LibraryTop card={opponent.revealed_library_top} player={opponent} compact />
            ) : <>Lib: <strong>{opponent.library_count}</strong></>}
          </span>
        </div>

        <div className="focus-drawer-actions">
          {canAct && !isRulesActive && (
            <>
              <button onClick={() => onCommand(cmd.adjustLife(opponent.seat, -1))}>-1 Life</button>
              <button onClick={() => onCommand(cmd.adjustLife(opponent.seat, 1))}>+1 Life</button>
            </>
          )}
          <button onClick={() => onOpenPile(opponent.seat, 'graveyard')}>
            GY ({opponent.graveyard.length})
          </button>
          <button onClick={() => onOpenPile(opponent.seat, 'exile')}>
            Exile ({opponent.exile.length})
          </button>
          <button onClick={() => onOpenPile(opponent.seat, 'command')}>
            Cmd ({opponent.command.length})
          </button>
          <button onClick={() => onOpenPlayerDetails(opponent.seat)}>
            Cmdr Dmg{maxCmdrDmg > 0 ? `: ${maxCmdrDmg}` : ''}
          </button>
          <button className="primary" onClick={() => tableStore.setFocusedOpponent(null)}>
            ✕ Close Focus
          </button>
        </div>
      </div>

      <div className="focus-drawer-board">
        <BoardSurface
          seat={opponent.seat}
          objects={opponent.battlefield}
          allPlayers={allPlayers}
          catalog={catalog}
          isSelf={false}
          canAct={canAct}
          mySeat={mySeat}
          imageTier="normal"
          arrowAnchorScope="drawer"
          isRulesActive={isRulesActive}
          attackingIds={attackingIds}
          blockingIds={blockingIds}
          legalTargetObjectIds={legalTargetObjectIds}
          selectedTargetObjectId={selectedTargetObjectId}
          pendingPickMode={pendingPickMode}
          onCommand={onCommand}
          onOpenContextMenu={onOpenContextMenu}
          onPickTargetObject={onPickTargetObject}
        />
      </div>
    </div>
  );
};
