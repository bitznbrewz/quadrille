import { createContext, useContext } from 'react';
import type { PlayerView, RulesStateView, Seat, TableView, RulesTarget, VisibleObject } from '../protocol';
import type { Decision } from './useDecision';
import type { Catalog, Play } from './model';
import type { Camera } from './projection';

export type Pile = 'command' | 'exile' | 'graveyard' | 'battlefield' | 'hand';
export const pileNames = {
  command: 'Command zone',
  exile: 'Exile',
  graveyard: 'Graveyard',
  battlefield: 'Battlefield',
  hand: 'Hand',
};
export type Panel =
  | { kind: 'pile'; seat: number; pile: Pile }
  | { kind: 'inspect'; id: number }
  | { kind: 'stack-card'; id: number }
  | { kind: 'spell' | 'moves' | 'targets' | 'menu' | 'stack' | 'mana' };

export type HoverTarget = { target: RulesTarget; anchor: HTMLButtonElement };

export interface Board {
  view: TableView;
  rules: RulesStateView;
  catalog: Catalog;
  camera: Camera;
  me?: PlayerView;
  lower: PlayerView;
  upper?: PlayerView;
  decision: Decision;
  replay: boolean;
  targets: RulesTarget[];
  setPanel: (panel: Panel | null) => void;
  onDetails: (seat: Seat) => void;
  inspect: (obj: VisibleObject) => void;
  useCard: (obj: VisibleObject) => void;
  begin: (list: Play[]) => void;
  aim: (target: RulesTarget) => void;
  pin: (seat: number | null) => void;
  hoverTarget: (hover: HoverTarget | null) => void;
}
export const ArenaContext = createContext<Board | null>(null);
export function useBoard() {
  const board = useContext(ArenaContext);
  if (!board) throw Error('Missing board');
  return board;
}
