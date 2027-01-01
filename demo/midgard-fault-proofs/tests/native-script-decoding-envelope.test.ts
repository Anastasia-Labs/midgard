/**
 * native-script-decoding envelope and frontier charts, in the
 * native-script-decoding-envelope.step-*.ts files imported below. They are pure
 * Data.to byte measurement plus blueprint arithmetic; no transaction is
 * evaluated. Step 02's redeemer stacks three MPF membership openings, a full
 * block header and a forced leaf: if its worst admissible instance cannot fit
 * the 16,384-byte L1 envelope, the fix is an on-chain format change, not an
 * offchain workaround. The other charts give the segment planner its byte
 * frontiers. On work-bounded axes the charts record that a 2^128 adversary can
 * exhaust the envelope rather than claim safety. The redeemer-to-transaction
 * gap is STEP_TX_OVERHEAD_ALLOWANCE_BYTES in the step-01 file.
 */

import "./native-script-decoding-envelope.step-01-redeemer-envelope-chart-both-carriages.js";
import "./native-script-decoding-envelope.step-02-redeemer-envelope-chart-the-escalation-capable-check-2-3.js";
import "./native-script-decoding-envelope.step-03-redeemer-envelope-chart-windows-frames-tier-frontier.js";
