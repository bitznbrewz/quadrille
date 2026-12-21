import { useCallback, useEffect, useRef, type RefObject } from 'react';
import type { ClientMsg, PaymentPreview, PaymentRequest, ServerMsg, RulesStateView } from '../protocol';

type Response = { preview: PaymentPreview } | { error: string; interrupted?: boolean };
export type PreviewPayment = (
  decision: number,
  payment: PaymentRequest,
  receive: (response: Response) => void,
) => () => void;

// The UI owns at most one preview. Preview errors share the normal server
// Error envelope but must never clear the submitted action or acknowledge it.
export function usePaymentChannel(
  seq: RefObject<number>,
  rules: RefObject<RulesStateView | null>,
  send: (msg: ClientMsg) => void,
) {
  const requests = useRef(new Map<number, (result: Response) => void>());
  const resetPayments = useCallback(() => {
    for (const receive of requests.current.values()) receive({ error: 'Disconnected', interrupted: true });
    requests.current.clear();
  }, []);
  useEffect(() => resetPayments, [resetPayments]);

  const previewPayment = useCallback<PreviewPayment>(
    (decision, payment, receive) => {
      if (rules.current?.decision_id !== decision) {
        receive({ error: 'This decision has changed.', interrupted: true });
        return () => {};
      }
      const id = seq.current++;
      let active = true;
      const finish = (response: Response) => {
        window.clearTimeout(timer);
        requests.current.delete(id);
        if (active && rules.current?.decision_id === decision) receive(response);
      };
      const timer = window.setTimeout(
        () => finish({ error: 'Payment preview timed out. Try again.', interrupted: true }),
        10000,
      );
      requests.current.set(id, finish);
      send(['Preview_payment', { seq: id, decision_id: decision, payment }]);
      // Keep swallowing late replies for superseded requests until they expire.
      return () => {
        active = false;
      };
    },
    [seq, rules, send],
  );

  const handlePaymentReply = useCallback(
    (message: ServerMsg) => {
      if (message[0] === 'Payment_preview') {
        const { seq, decision_id, preview } = message[1];
        if (rules.current?.decision_id === decision_id) requests.current.get(seq)?.({ preview });
        return true;
      }
      if (message[0] === 'Error' && message[1].seq != null) {
        const handler = requests.current.get(message[1].seq);
        if (handler) {
          handler({ error: message[1].message });
          return true;
        }
      }
      return false;
    },
    [rules],
  );
  return { previewPayment, handlePaymentReply, resetPayments };
}
