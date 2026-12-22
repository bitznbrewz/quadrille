import type { ManaColor } from '../protocol';
const art = {
  deck: (
    <>
      <path d="m4 8 8-4 8 4-8 4zM4 12l8 4 8-4M4 16l8 4 8-4" />
    </>
  ),
  grave: (
    <>
      <path d="M5 19V9a7 7 0 0 1 14 0v10M3 20h18M9 10h6M10 14h4" />
    </>
  ),
  out: (
    <>
      <path d="M21 12c-7-2-7-2-9-10-2 8-2 8-9 10 7 2 7 2 9 10 2-8 2-8 9-10ZM17 5l2-2M5 19l2-2" />
    </>
  ),
  hand: (
    <>
      <path d="M4 19 1.5 8l4.4-1M8 18 7 5l4.6-.5M12 18l1.2-14L22 5l-1.3 14z" />
    </>
  ),
  drop: (
    <>
      <path d="M12 2C10 6 5 11 5 15a7 7 0 1 0 14 0c0-4-5-9-7-13Z" />
    </>
  ),
  U: (
    <>
      <path fillRule="evenodd" d="M15 1C12 7 5 10 5 16a7 7 0 0 0 14 0c0-5-6-8-4-15Zm1 13q4 6-2 6 3-2 2-6Z" />
    </>
  ),
  G: (
    <>
      <path d="M11 15c-5 4-12-1-7-6-2-3 3-6 5-5 0-4 7-4 7 0q6-1 5 5c5 4-1 10-7 6l1 5 4 2H6l4-2Z" />
    </>
  ),
  x: (
    <>
      <path d="m6 6 12 12M6 18 18 6" />
    </>
  ),
  left: (
    <>
      <path d="m15 5-7 7 7 7" />
    </>
  ),
  right: (
    <>
      <path d="m9 5 7 7-7 7" />
    </>
  ),
  tick: (
    <>
      <path d="m5 12 4 4L19 6" />
    </>
  ),
  replay: (
    <>
      <path d="M3 4v6h6M3 10a9 9 0 1 1 2 8" />
    </>
  ),
  shield: (
    <>
      <path d="M12 2 3.5 5v6c0 5 3 8 8.5 11 5.5-3 8.5-6 8.5-11V5ZM8 12l3 3 5-6" />
    </>
  ),
  logo: (
    <>
      <path d="m12 1 8.8 11L12 23 3.2 12ZM12 5l5.4 7-5.4 7-5.4-7ZM12 1v22M3.2 12h17.6" />
    </>
  ),
  play: (
    <>
      <path d="M7 4.8v14.4L19 12Z" fill="currentColor" strokeWidth="1" />
    </>
  ),
  pause: (
    <>
      <path d="M8 5v14M16 5v14" strokeWidth="4" />
    </>
  ),
  more: (
    <>
      <circle cx="5" cy="12" r="1.15" fill="currentColor" />
      <circle cx="12" cy="12" r="1.15" fill="currentColor" />
      <circle cx="19" cy="12" r="1.15" fill="currentColor" />
    </>
  ),
  hour: (
    <>
      <path d="M5 3h14M5 21h14M7 3v4q1 3 5 5-4 2-5 5v4M17 3v4q-1 3-5 5 4 2 5 5v4" />
    </>
  ),
  follow: (
    <>
      <path d="M5 7v9h9M5 16 19 2M17 9v-6h-6" />
      <path d="M20 12v8H4V4h6" />
    </>
  ),
  flame: (
    <>
      <path d="M11 2c2 5-5 7-4 12l-2-3C1 25 22 24 19 11q0 5-3 5c3-6-1-12-5-14Z" />
    </>
  ),
  R: (
    <>
      <path d="M13 1C12 6 2 8 5 17q1 4 6 4c-4-4 4-5 1-9 4 3 5 6 3 9 5-2 7-10 3-14 1 2 0 4-1 4 0-6-5-5-4-10Z" />
    </>
  ),
  B: (
    <>
      <path
        fillRule="evenodd"
        d="M8 19v-2c-8-1-7-15 4-15s12 14 4 15v4h-2v-3h-1v3h-2v-3h-1v3H8Zm-1-9q-2 5 4 4l-1-3Zm10 0  -3 1-1 3q6 1 4-4Z"
      />
    </>
  ),
  W: (
    <>
      <circle cx="12" cy="12" r="6" />
      <path d="M12 1v22M1 12h22M4 4l16 16M4 20 20 4" stroke="currentColor" strokeWidth="1.7" />
    </>
  ),
  clock: (
    <>
      <circle cx="12" cy="12" r="9" />
      <path d="M12 6v6l4 2" />
    </>
  ),
  swords: (
    <>
      <path d="m3 3 1 5 14 13M21 3l-5 1L3 18M3 16l5 5M16 21l5-5M16 4l4 4M4 4l4 4" />
    </>
  ),
  move: (
    <>
      <path d="M3 12h17m-5-5 5 5-5 5" />
    </>
  ),
  cards: (
    <>
      <path d="M8 5h12v16H8zM4 18 2 3l12-1" />
    </>
  ),
  chat: <path d="M3 4h18v13H9l-6 4zM7 9h10M7 13h6" />,
  menu: <path d="M3 6h18M3 12h18M3 18h18" />,
  link: <path d="M10 14l4-4m-6 1-2 2a4 4 0 0 0 6 6l2-2m2-4 2-2a4 4 0 0 0-6-6l-2 2" />,
};
export type SymbolName = keyof typeof art;
export function Icon({ name }: { name: SymbolName }) {
  return (
    <svg viewBox="0 0 24 24" aria-hidden="true">
      {art[name]}
    </svg>
  );
}
export const colorNames = { W: 'white', U: 'blue', B: 'black', R: 'red', G: 'green' };
export function Mana({ pips }: { pips: ManaColor[] }) {
  return (
    <span className="mana" aria-label={pips.map((c) => colorNames[c]).join(' ')}>
      {pips.map((c, i) => (
        <i key={i} className={c}>
          <Icon name={c} />
        </i>
      ))}
    </span>
  );
}
