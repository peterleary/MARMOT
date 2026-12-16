// Writing a gated file by copying the kept events' bytes straight out of the original file.
//
// Kestrel reads a file into 32-bit decimals for plotting and gating. The gated file is not written from
// those: each kept event's row of bytes is copied, unchanged, from the original File, and the original
// TEXT is kept word for word apart from the few keywords that have to change. So every value is the
// original's, whatever the channel type. The one exception is a file the user asked to compensate: there
// the compensated channels, and only those, get new values. No DOM in here, so it also runs in Node (see test/).

import { parseFCS } from './vendor/kestrel/src/core/fcs-parse.js';
import { isMatrixKeyword } from './compensate.js';

const utf8 = new TextDecoder('utf-8');
const cp1252 = new TextDecoder('windows-1252');
const encoder = new TextEncoder();
const CHUNK = 64 * 1024 * 1024;   // bytes read from the original at a time
const HEADER = 58;                // the new TEXT starts straight after the header
const MAX8 = 99999999;            // the largest offset the header's 8-digit fields can hold

/** Keywords that are rewritten in a gated file (everything else in the TEXT is kept as it was). */
export const REWRITTEN = ['$TOT', '$BEGINDATA', '$ENDDATA', '$NEXTDATA', '$BEGINANALYSIS', '$ENDANALYSIS', '$BEGINSTEXT', '$ENDSTEXT'];
const ALWAYS = ['$TOT', '$BEGINDATA', '$ENDDATA', '$NEXTDATA'];   // added if the original lacks them

/** The file's layout could not be established with certainty, so it is not copied. */
export class LayoutError extends Error {}

// ---------------------------------------------------------------- small helpers

function ascii(bytes, a, b) {
  let s = '';
  for (let i = a; i < b; i++) s += String.fromCharCode(bytes[i]);
  return s;
}

function readHeader(bytes, base) {
  if (bytes.length < base + HEADER) throw new LayoutError('the file is too short to hold an FCS header');
  const version = ascii(bytes, base, base + 6);
  if (!/^FCS\d\.\d$/.test(version)) throw new LayoutError('the header does not start with an FCS version');
  const field = (s) => {
    const t = ascii(bytes, base + s, base + s + 8);
    if (!/^ *\d* *$/.test(t)) throw new LayoutError(`the header holds an offset that is not a number ("${t.trim()}")`);
    return t.trim() === '' ? 0 : Number(t.trim());
  };
  return { version, textStart: field(10), textEnd: field(18), dataStart: field(26), dataEnd: field(34) };
}

const isDelim = (d) => (a, i) => a[i] === d;

/** Split a TEXT segment into raw tokens, as the standard says: a doubled delimiter is part of a token. */
function splitRaw(seg) {
  const d = seg[0];
  const at = isDelim(d);
  const toks = [];
  let start = 1;
  let i = 1;
  const n = seg.length;
  while (i < n) {
    if (!at(seg, i)) { i++; continue; }
    if (i + 1 < n && at(seg, i + 1)) { i += 2; continue; }
    toks.push(seg.slice(start, i));
    i++;
    start = i;
  }
  if (start < n) {
    const rest = seg.subarray(start, n);
    if (!rest.every((b) => b === 0 || b === 9 || b === 10 || b === 13 || b === 32)) toks.push(rest.slice());
  }
  return { delim: d, toks };
}

function unescape(raw, d) {
  const out = [];
  for (let i = 0; i < raw.length; i++) { out.push(raw[i]); if (raw[i] === d && raw[i + 1] === d) i++; }
  return Uint8Array.from(out);
}

function escape(bytes, d) {
  const out = [];
  for (const b of bytes) { out.push(b); if (b === d) out.push(d); }
  return Uint8Array.from(out);
}

// windows-1252 the other way round, for TEXT segments that are not UTF-8 (Kestrel reads those as windows-1252)
const CP1252 = (() => {
  const m = new Map();
  for (let b = 0; b < 256; b++) m.set(cp1252.decode(Uint8Array.of(b)), b);
  return m;
})();
function encodeString(str, useUtf8) {
  if (useUtf8) return encoder.encode(str);
  return Uint8Array.from(Array.from(str, (ch) => (CP1252.has(ch) ? CP1252.get(ch) : 0x3f)));
}

function readSegment(seg, what) {
  if (seg.length < 2) throw new LayoutError(`its ${what} is empty`);
  const useUtf8 = !utf8.decode(seg).includes('�');   // Kestrel's own rule for choosing the encoding
  const dec = useUtf8 ? utf8 : cp1252;
  const { delim, toks } = splitRaw(seg);
  if (toks.length % 2) throw new LayoutError(`its ${what} does not split into keyword and value pairs`);
  const pairs = [];
  for (let i = 0; i < toks.length; i += 2) {
    const key = dec.decode(unescape(toks[i], delim));
    const value = dec.decode(unescape(toks[i + 1], delim));
    pairs.push({ k: toks[i], v: toks[i + 1], key: key.trim(), K: key.trim().toUpperCase(), value });
  }
  return { delim, useUtf8, pairs };
}

const digits = (v) => v !== undefined && /^\s*\d+\s*$/.test(v);

function readText(bytes, base, h) {
  if (!(h.textEnd > h.textStart) || h.textStart < HEADER || base + h.textEnd >= bytes.length) throw new LayoutError('the header does not point at a readable TEXT segment');
  const prim = readSegment(bytes.subarray(base + h.textStart, base + h.textEnd + 1), 'TEXT segment');
  const keywords = {};
  for (const p of prim.pairs) if (p.key !== '') keywords[p.key] = p.value;
  const pairs = prim.pairs.slice();
  // A supplemental TEXT segment of its own is folded in, by the same rule Kestrel reads it with:
  // only keywords the primary TEXT does not have. Its values are written with the primary delimiter.
  const up = (K) => { for (const p of prim.pairs) if (p.K === K) return p.value; return undefined; };
  const sS = digits(up('$BEGINSTEXT')) ? Number(up('$BEGINSTEXT')) : 0;
  const sE = digits(up('$ENDSTEXT')) ? Number(up('$ENDSTEXT')) : 0;
  let folded = 0;
  if (sS > 0 && sE > sS && base + sE < bytes.length && (sS > h.textEnd || sE < h.textStart)) {
    const sup = readSegment(bytes.subarray(base + sS, base + sE + 1), 'supplemental TEXT segment');
    const seen = {};
    for (const p of sup.pairs) {
      if (p.key === '' || p.key in keywords) continue;
      seen[p.key] = p.value;
      pairs.push({ k: escape(encodeString(p.key, prim.useUtf8), prim.delim), v: escape(encodeString(p.value, prim.useUtf8), prim.delim), key: p.key, K: p.K, value: p.value });
      folded++;
    }
    Object.assign(keywords, seen);
  }
  return { delim: prim.delim, useUtf8: prim.useUtf8, pairs, keywords, folded };
}

function getter(pairs) {
  const m = new Map();
  for (const p of pairs) if (p.key !== '') m.set(p.K, p.value);
  return (K) => m.get(K);
}

// ---------------------------------------------------------------- the layout

/**
 * Where a file's events are and how wide each one is, read from its header and TEXT the way the FCS
 * standard says. Throws a LayoutError if that cannot be established with certainty.
 * `bytes` is the whole file. `dataset` is the data set Kestrel chose (parsed.datasetIndex).
 */
export function analyseFCS(bytes, dataset = 0) {
  // The $NEXTDATA chain, walked as Kestrel walks it
  const bases = [0];
  for (let guard = 0; guard < 1000; guard++) {
    const b = bases[bases.length - 1];
    let next = 0;
    try {
      const t = readText(bytes, b, readHeader(bytes, b));
      const v = getter(t.pairs)('$NEXTDATA');
      next = digits(v) ? Number(v) : 0;
    } catch (e) {
      if (bases.length === 1) throw e;
      break;
    }
    if (next > 0 && b + next + HEADER <= bytes.length) bases.push(b + next); else break;
  }
  if (!(dataset < bases.length)) throw new LayoutError('the data set Kestrel read could not be found again');
  const base = bases[dataset];
  const h = readHeader(bytes, base);
  const t = readText(bytes, base, h);
  const get = getter(t.pairs);

  const mode = String(get('$MODE') ?? 'L').trim().toUpperCase();
  if (mode !== 'L') throw new LayoutError(`it is not list-mode data ($MODE ${mode})`);
  const datatype = String(get('$DATATYPE') ?? '').trim().toUpperCase();
  if (datatype === 'A') throw new LayoutError('it stores its values as text ($DATATYPE A)');
  if (!['I', 'F', 'D'].includes(datatype)) throw new LayoutError(`it declares an unknown data type ($DATATYPE ${datatype})`);
  if (!digits(get('$PAR')) || !(Number(get('$PAR')) > 0)) throw new LayoutError('it does not say how many channels it has ($PAR)');
  const P = Number(get('$PAR'));
  const types = [];
  const widths = [];
  for (let p = 1; p <= P; p++) {
    const own = String(get(`$P${p}DATATYPE`) ?? '').trim().toUpperCase();
    const type = ['I', 'F', 'D'].includes(own) ? own : datatype;
    const raw = get(`$P${p}B`);
    if (!digits(raw)) throw new LayoutError(`channel ${p} does not give a whole number of bits ($P${p}B ${raw === undefined ? 'missing' : String(raw).trim()})`);
    const bits = Number(raw);
    if (!(bits > 0) || bits % 8) throw new LayoutError(`channel ${p} is stored in ${bits} bits, not a whole number of bytes`);
    if ((type === 'F' && bits !== 32) || (type === 'D' && bits !== 64) || (type === 'I' && bits > 64)) throw new LayoutError(`channel ${p} is type ${type} in ${bits} bits, which do not go together`);
    types.push(type);
    widths.push(bits / 8);
  }
  const rowBytes = widths.reduce((a, w) => a + w, 0);

  // The data segment: the header's offsets, or $BEGINDATA / $ENDDATA when the header has none
  const tB = get('$BEGINDATA'), tE = get('$ENDDATA');
  if ((tB !== undefined && !digits(tB)) || (tE !== undefined && !digits(tE))) throw new LayoutError('its $BEGINDATA or $ENDDATA is not a number');
  const textBegin = tB === undefined ? 0 : Number(tB), textEnd = tE === undefined ? 0 : Number(tE);
  let start, end;
  if (h.dataStart !== 0 && h.dataEnd !== 0 && h.dataEnd >= h.dataStart) {
    start = h.dataStart; end = h.dataEnd;
    if (textBegin > 0 && textBegin !== start) throw new LayoutError('its header and its TEXT disagree on where the data start');
  } else {
    start = textBegin; end = textEnd;
  }
  const totRaw = get('$TOT');
  if (totRaw !== undefined && !digits(totRaw)) throw new LayoutError('its $TOT is not a number');
  let n;
  if (totRaw !== undefined && Number(totRaw) === 0) n = 0;
  else {
    if (!(start > 0 && end >= start)) throw new LayoutError('the data segment could not be found');
    const L = end - start + 1;
    if (totRaw === undefined) {
      if (L % rowBytes) throw new LayoutError('it does not say how many events it holds ($TOT), and the data segment is not a whole number of events');
      n = L / rowBytes;
    } else n = Number(totRaw);
    const need = n * rowBytes;
    // $ENDDATA is the last byte (L = need). Some writers point one past it, or one short of it.
    if (Math.abs(L - need) > 1) throw new LayoutError(`its data segment holds ${L} bytes, but ${n} events of ${rowBytes} bytes need ${need}`);
    if (base + start + need > bytes.length) throw new LayoutError('the file ends before its last event');
  }
  const order = String(get('$BYTEORD') ?? '').replace(/\s/g, '');
  return {
    little: order === '1,2,3,4' ? true : order === '4,3,2,1' ? false : null,
    version: h.version, base, delim: t.delim, useUtf8: t.useUtf8, pairs: t.pairs, keywords: t.keywords, folded: t.folded,
    types, widths, rowBytes, nEvents: n, dataStart: base + start, fileSize: bytes.length,
    head: bytes.slice(base, base + h.textEnd + 1),   // to tell, at export, that the file has not changed
  };
}

/**
 * Whether Kestrel read the file the way the layout describes, so that Kestrel's event k is row k.
 * Returns '' when it did, else why not.
 */
export function matchesKestrel(L, parsed) {
  if (parsed.nEvents !== L.nEvents) return `Kestrel read ${parsed.nEvents} events, the layout says ${L.nEvents}`;
  if (parsed.channels.length !== L.types.length) return `Kestrel read ${parsed.channels.length} channels, the layout says ${L.types.length}`;
  for (let p = 0; p < L.types.length; p++) if (parsed.channels[p].type !== L.types[p]) return `channel ${p + 1} is type ${parsed.channels[p].type} to Kestrel and ${L.types[p]} in the layout`;
  const a = parsed.keywords, b = L.keywords;
  const ka = Object.keys(a), kb = Object.keys(b);
  if (ka.length !== kb.length) return 'Kestrel read a different set of keywords';
  for (const k of ka) if (!(k in b) || b[k] !== a[k]) return `Kestrel read the keyword ${k} differently`;
  return '';
}

// ---------------------------------------------------------------- reading the original again

async function sameFile(file, L) {
  if (file.size !== L.fileSize) throw new Error(`${file.name || 'The original file'} has changed size since it was loaded. Please load it again.`);
  const head = new Uint8Array(await file.slice(L.base, L.base + L.head.length).arrayBuffer());
  if (head.length !== L.head.length || head.some((b, i) => b !== L.head[i])) throw new Error(`${file.name || 'The original file'} has changed since it was loaded. Please load it again.`);
}

function checkIndices(L, indices) {
  for (let k = 0; k < indices.length; k++) {
    if (!(indices[k] < L.nEvents) || (k && !(indices[k] > indices[k - 1]))) throw new Error('The events to keep are not in order, so nothing was written.');
  }
}

/** Call fn(k, row) for each kept event k, with `row` its original bytes, reading the original in chunks. */
async function eachRow(file, L, indices, fn) {
  const W = L.rowBytes;
  const per = Math.max(1, Math.floor(CHUNK / W));
  let k = 0;
  while (k < indices.length) {
    const r0 = indices[k];
    const r1 = Math.min(L.nEvents, r0 + per);
    const buf = new Uint8Array(await file.slice(L.dataStart + r0 * W, L.dataStart + r1 * W).arrayBuffer());
    if (buf.length !== (r1 - r0) * W) throw new Error('The original file could not be read in full.');
    while (k < indices.length && indices[k] < r1) {
      const o = (indices[k] - r0) * W;
      fn(k, buf.subarray(o, o + W));
      k++;
    }
  }
}

/** Where in a row each of these channels starts. */
const offsets = (L, idx) => idx.map((p) => L.widths.slice(0, p).reduce((a, w) => a + w, 0));

// ---------------------------------------------------------------- writing

function pad8(v) {
  const s = String(v);
  if (s.length > 8) throw new Error('An offset does not fit in the FCS header.');
  return ' '.repeat(8 - s.length) + s;
}

/**
 * The gated file: the original's header version, its TEXT with only REWRITTEN and `extra` changed or
 * added, then the kept events' rows copied from `file`. `extra` are keywords to set (the MARMOT_* ones),
 * spelled as they should be written. Returns a Uint8Array.
 * `comp` is left out for a plain copy. With { idx, columns, parts } the channels `idx` are written with the
 * compensated values in `columns` (per channel, all events), and the matrix keywords are left out.
 */
export async function writeGated(file, L, indices, extra = {}, comp = null) {
  await sameFile(file, L);
  checkIndices(L, indices);
  const n = indices.length;
  const W = L.rowBytes;
  const d = L.delim;
  const set = new Map();   // KEY -> [spelling, value]
  const put = (k, v) => set.set(k.trim().toUpperCase(), [k, String(v)]);
  for (const K of ['$NEXTDATA', '$BEGINANALYSIS', '$ENDANALYSIS', '$BEGINSTEXT', '$ENDSTEXT']) put(K, 0);
  put('$TOT', n);
  put('$BEGINDATA', 0);
  put('$ENDDATA', 0);
  for (const [k, v] of Object.entries(extra)) if (v !== undefined && v !== null) put(k, v);
  const delimChar = (L.useUtf8 ? utf8 : cp1252).decode(Uint8Array.of(d));
  const encVal = (v) => {
    let s = v === '' ? ' ' : v;
    if (s.startsWith(delimChar)) s = ' ' + s;   // a value may not start or end with the delimiter
    if (s.endsWith(delimChar)) s += ' ';
    return escape(encodeString(s, L.useUtf8), d);
  };
  const pairs = comp ? L.pairs.filter((p) => !isMatrixKeyword(p.K)) : L.pairs;
  const present = new Set(pairs.map((p) => p.K));
  const added = [];
  for (const [K, [k]] of set) if (!present.has(K) && (ALWAYS.includes(K) || !REWRITTEN.includes(K))) added.push([K, k]);

  const build = () => {
    const parts = [Uint8Array.of(d)];
    let len = 1;
    const push = (a) => { parts.push(a, Uint8Array.of(d)); len += a.length + 1; };
    for (const p of pairs) { push(p.k); push(set.has(p.K) ? encVal(set.get(p.K)[1]) : p.v); }
    for (const [K, k] of added) { push(escape(encodeString(k, L.useUtf8), d)); push(encVal(set.get(K)[1])); }
    const out = new Uint8Array(len);
    let o = 0;
    for (const a of parts) { out.set(a, o); o += a.length; }
    return out;
  };

  let begin = 0, end = 0, text;
  for (let iter = 0; ; iter++) {
    if (iter > 20) throw new Error('The offsets in the TEXT segment would not settle.');
    put('$BEGINDATA', begin);
    put('$ENDDATA', end);
    text = build();
    const nb = n ? HEADER + text.length : 0;
    const ne = n ? nb + n * W - 1 : 0;
    if (nb === begin && ne === end) break;
    begin = nb;
    end = ne;
  }
  const textEnd = HEADER + text.length - 1;
  if (textEnd > MAX8) throw new Error('The TEXT segment is too long for the FCS header.');
  const big = end > MAX8;
  if (big && Number(L.version.slice(3)) < 3) throw new Error(`The gated file would be too big for ${L.version}, which cannot point past 99,999,999 bytes.`);
  const header = L.version + '    ' + pad8(HEADER) + pad8(textEnd) + pad8(big ? 0 : begin) + pad8(big ? 0 : end) + pad8(0) + pad8(0);
  const out = new Uint8Array(HEADER + text.length + n * W + 8);
  out.set(encoder.encode(header), 0);
  out.set(text, HEADER);
  let pos = HEADER + text.length;
  const dv = new DataView(out.buffer), off = comp ? offsets(L, comp.idx) : [];
  await eachRow(file, L, indices, (k, row) => {
    out.set(row, pos);
    for (let j = 0; j < off.length; j++) dv.setFloat32(pos + off[j], comp.columns[j][indices[k]], L.little);
    pos += W;
  });
  out.set(encoder.encode('00000000'), pos);   // no CRC worked out, as the standard allows
  return out;
}

// ---------------------------------------------------------------- the check

const sameBits = (a, b) => a === b || (a !== a && b !== b);

/**
 * Proves the written file against the original on disk. Returns '' if it holds, else what is wrong.
 * (a) every kept row is byte-identical to the original's row, found through the written file's own header
 * and TEXT; (b) Kestrel reads the written file with the expected events and channel names, and the same
 * values as it read from the original for those events; (c) every original keyword is there with the same
 * value, apart from REWRITTEN and the keys of `extra`, and nothing else was added.
 * With `comp`, its channels are worked out once more from the original's bytes and must match exactly,
 * every other channel must still be byte-identical, and the matrix keywords must be gone.
 */
export async function checkGated(written, file, L, indices, parsed, extra = {}, comp = null) {
  const n = indices.length;
  // (a)
  let WL;
  try { WL = analyseFCS(written, 0); } catch (e) { return `its own layout could not be read (${e.message})`; }
  if (WL.version !== L.version) return `it says ${WL.version}, the original ${L.version}`;
  if (WL.nEvents !== n) return `holds ${WL.nEvents} events, expected ${n}`;
  if (WL.rowBytes !== L.rowBytes) return `has rows of ${WL.rowBytes} bytes, the original ${L.rowBytes}`;
  const W = L.rowBytes;
  let badRows = 0, badComp = 0;
  const off = comp ? offsets(L, comp.idx) : [], isComp = new Uint8Array(W);
  for (const o of off) isComp.fill(1, o, o + 4);
  // the channels the sums draw on, counted along the matrix
  const all = off, raw = new Float64Array(off.length), where = new Map(comp ? comp.idx.map((p, j) => [p, j]) : []);
  const parts = comp ? comp.parts.map((list) => list.map(([p, w]) => [where.get(p), w])) : [];
  const out = new DataView(written.buffer, written.byteOffset, written.length);
  await sameFile(file, L);
  await eachRow(file, L, indices, (k, row) => {
    const o = WL.dataStart + k * W;
    for (let j = 0; j < W; j++) if (!isComp[j] && written[o + j] !== row[j]) { badRows++; break; }
    if (!comp) return;
    const was = new DataView(row.buffer, row.byteOffset, W);
    for (let p = 0; p < raw.length; p++) raw[p] = was.getFloat32(all[p], L.little);
    for (let j = 0; j < off.length; j++) {
      let t = 0;
      for (const [p, w] of parts[j]) t += raw[p] * w;
      if (!sameBits(out.getFloat32(o + off[j], L.little), Math.fround(t))) { badComp++; break; }
    }
  });
  if (badRows) return `${badRows} events differ from the original file byte for byte`;
  if (badComp) return `${badComp} events are not compensated as the matrix says`;
  // (b)
  let back;
  try { back = parseFCS(written, { applyGain: false }); } catch (e) { return `Kestrel could not read it back (${e.message})`; }
  if (back.nEvents !== n) return `Kestrel reads ${back.nEvents} events, expected ${n}`;
  if (back.channels.length !== parsed.channels.length) return `has ${back.channels.length} channels, expected ${parsed.channels.length}`;
  let badVals = 0;
  for (let p = 0; p < back.channels.length; p++) {
    if (back.channels[p].name !== parsed.channels[p].name) return `channel ${p + 1} is called ${back.channels[p].name}, expected ${parsed.channels[p].name}`;
    const a = back.columns[p], b = where.has(p) ? comp.columns[where.get(p)] : parsed.columns[p];
    for (let k = 0; k < n; k++) if (!sameBits(a[k], b[indices[k]])) badVals++;
  }
  if (badVals) return `Kestrel reads ${badVals} values differently from the original`;
  // (c)
  const changed = new Set(REWRITTEN.concat(Object.keys(extra).map((k) => k.trim().toUpperCase())));
  const orig = parsed.keywords, got = back.keywords;
  for (const k of Object.keys(orig)) {
    if (changed.has(k.toUpperCase())) continue;
    if (comp && isMatrixKeyword(k.trim().toUpperCase())) { if (k in got) return `the matrix keyword ${k} is still there`; continue; }
    if (!(k in got)) return `the keyword ${k} is missing`;
    if (got[k] !== orig[k]) return `the keyword ${k} has changed`;
  }
  for (const k of Object.keys(got)) if (!(k in orig) && !changed.has(k.toUpperCase())) return `the keyword ${k} was added`;
  const tot = Object.keys(got).find((k) => k.toUpperCase() === '$TOT');
  if (!tot || Number(got[tot]) !== n) return '$TOT does not match the events written';
  return '';
}
