import { JSDOM } from 'jsdom';
import { act } from 'react';
import type { ServerMsg } from '../protocol';

// Mount the real table with an in-memory WebSocket, including the room join
// and the same OCaml wire messages used by the production app.
export async function mountTable(board: 'classic' | 'observatory' = 'observatory') {
  const { window } = new JSDOM('<div id="root"></div>', {
    url: 'http://localhost/?room=pod-42', pretendToBeVisual: true,
  });
  const { document, localStorage } = window;
  const sockets: Socket[] = [];
  class Socket {
    static readonly OPEN = 1;
    readyState = Socket.OPEN;
    onopen?: () => void;
    onclose?: () => void;
    onmessage?: (event: { data: string }) => void;
    constructor(readonly url: string) { sockets.push(this); }
    readonly sent: string[] = [];
    send(data: string) { this.sent.push(data); }
    receive(message: ServerMsg) { this.onmessage?.({ data: JSON.stringify(message) }); }
    close() { this.readyState = 3; this.onclose?.(); }
  }
  class Observer { observe() {} disconnect() {} }
  Object.defineProperty(window, 'matchMedia', { value: () => ({ matches: true }) });
  Object.assign(globalThis, {
    window, document, WebSocket: Socket, IS_REACT_ACT_ENVIRONMENT: true,
    HTMLElement: window.HTMLElement, Element: window.Element, Node: window.Node,
    requestAnimationFrame: window.requestAnimationFrame.bind(window),
    cancelAnimationFrame: window.cancelAnimationFrame.bind(window),
    ResizeObserver: Observer, fetch: async () => new Response('null'),
  });
  Object.defineProperty(globalThis, 'localStorage', { value: localStorage, configurable: true });
  Object.defineProperty(window.HTMLCanvasElement.prototype, 'getContext', { value: () => null });
  if (board === 'classic') localStorage.setItem('quadrille-table:rules-board', board);
  localStorage.setItem('quadrille-table:name', 'Alice');
  localStorage.setItem('quadrille-table:token:pod-42', 'tok_abc123');
  // React checks input-event support when the renderer first loads.
  const { createRoot } = await import('react-dom/client');
  const { App } = await import('../App');
  const { tableStore } = await import('../store/tableStore');
  const root = createRoot(document.getElementById('root')!);
  await act(async () => { root.render(<App />); });
  return {
    sockets, window, document, tableStore,
    cleanup() {
      act(() => root.unmount());
      window.close();
    },
  };
}
