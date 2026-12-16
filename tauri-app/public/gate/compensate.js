// Compensation: whether a file's matrix can be trusted, and the sums. No screen code, so it also runs in Node.
//
// A spillover matrix has a row per colour and a column per channel: how much of that colour's signal turns up
// in that channel. Compensated values are the stored ones times the inverse of the matrix. Kestrel inverts it.
// The sums are done here, in double precision, so that what is drawn, gated and written is one and the same number.

import { invertMatrix, isIdentity, identity } from './vendor/kestrel/src/core/compensation.js';
import { keywordGetter } from './vendor/kestrel/src/core/fcs-parse.js';

/** Where a file may keep a matrix. Once one has been applied these must go, or the next program applies it again. */
export const isMatrixKeyword = (K) => ['$SPILLOVER', 'SPILLOVER', '$SPILL', 'SPILL', '$COMP', 'COMP'].includes(K) || /^\$DFC\d+TO\d+$/.test(K);
export const APPLIED = 'MARMOT_COMPENSATION';

const few = (list) => (list.length > 4 ? `${list.slice(0, 3).join(', ')} and ${list.length - 3} more` : list.join(', '));

/** Why this file's values must not be compensated at all. '' when they may be. */
export function whyNever(parsed) {
  const get = keywordGetter(parsed.keywords);
  if (get(APPLIED)) return 'was already compensated here';
  if (parsed.channels.some((c) => /^(fj)?comp-/i.test(c.name))) return 'has channels marked Comp- or FJComp-, so its values are compensated already';
  return '';
}

/** Why these channels of this file cannot be compensated. '' when they can. */
export function whyNotChannels(names, parsed, layout) {
  const at = names.map((n) => parsed.channels.findIndex((c) => c.name === n));
  const missing = names.filter((n, i) => at[i] < 0);
  if (missing.length) return `has no channel called ${few(missing)}`;
  if (new Set(at).size !== at.length) return 'has a matrix that names a channel twice';
  const other = names.filter((n, i) => parsed.channels[at[i]].type !== 'F');
  if (other.length) return `does not store ${few(other)} as 32-bit decimals, which is all the marmots can compensate`;
  if (layout.little === null) return 'stores its numbers in an unusual byte order';
  const gains = new Set(at.map((i) => parsed.channels[i].gain || 1));
  if (gains.size > 1) return 'has a different amplifier gain ($PnG) on some of its channels';
  return '';
}

/** The matrix a file carries: { names, matrix } if it can be used, else { why }. */
export function fileMatrix(parsed, layout) {
  const sp = parsed.spillover;
  if (!sp) return { why: 'carries no compensation matrix' };
  const get = keywordGetter(parsed.keywords);
  // BD's spectral instruments keep the matrix that unmixed the colours in the same place. That has been done.
  if (get('BDSPECTRAL UNMIXED') || get('BDSPECTRAL UNMIXING METHOD')) return { why: 'carries an unmixing matrix, which its instrument has already used' };
  if (sp.matrix.some((r, i) => Math.abs(r[i] - 1) > 1e-6)) return { why: 'carries a matrix that does not read 100% down its diagonal, so it is no ordinary compensation matrix' };
  const why = whyNotChannels(sp.names, parsed, layout);
  if (why) return { why };
  if (isIdentity(sp)) return { why: 'carries an empty compensation matrix' };
  return { names: sp.names.slice(), matrix: sp.matrix.map((r) => r.slice()) };
}

export const emptyMatrix = (names) => ({ names: names.slice(), matrix: identity(names.length) });
export const copyMatrix = (m) => ({ names: m.names.slice(), matrix: m.matrix.map((r) => r.slice()) });
export const sameMatrix = (a, b) => JSON.stringify([a.names, a.matrix]) === JSON.stringify([b.names, b.matrix]);

/** A matrix ready to use on one file: which of its channels, and for each the parts that make up its value. */
export function prepare(m, parsed) {
  const inv = invertMatrix(m.matrix);
  const idx = m.names.map((n) => parsed.channels.findIndex((c) => c.name === n));
  const parts = idx.map((_, j) => idx.map((p, k) => [p, inv[k][j]]).filter((t) => t[1] !== 0));
  return { names: m.names, idx, parts };
}

/** One channel compensated, for the events in `at` (all of them if left out). `j` counts along the matrix. */
export function compensated(columns, ready, j, at = null) {
  const src = ready.parts[j].map((t) => columns[t[0]]), w = ready.parts[j].map((t) => t[1]);
  const n = at ? at.length : columns[ready.idx[j]].length, out = new Float32Array(n);
  for (let i = 0; i < n; i++) {
    const e = at ? at[i] : i;
    let t = 0;
    for (let k = 0; k < w.length; k++) t += src[k][e] * w[k];
    out[i] = t;
  }
  return out;
}
