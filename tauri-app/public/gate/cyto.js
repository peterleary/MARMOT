// The cytometry side of the gate helper. Every piece of maths that decides which cell is in or
// out is Kestrel's (vendored unchanged under ./vendor/kestrel). This file only wires it together:
// which files are loaded, which scale each channel is drawn on, the cascade of gates, and what
// gets written out. See NOTES.md for the list of Kestrel functions used and why.

import { parseFCS, classifyChannel, keywordGetter } from './vendor/kestrel/src/core/fcs-parse.js';
import { makeTransform, normalizeSpec } from './vendor/kestrel/src/core/transforms.js';
import { estimateLogicleW } from './vendor/kestrel/src/core/logicle.js';
import { evaluateGate, polygonToScale, ROOT, EDGE_LO, EDGE_HI } from './vendor/kestrel/src/core/gates.js';
import { autoPregate, findLiveThreshold, findCells, smooth1d, simplifyPolygon, guessPregateChannels } from './vendor/kestrel/src/core/autogate.js';
import { exportGatingML } from './vendor/kestrel/src/core/gatingml.js';
import { spilloverToString, isIdentity } from './vendor/kestrel/src/core/compensation.js';
import { APPLIED, whyNever, whyNotChannels, fileMatrix, emptyMatrix, copyMatrix, sameMatrix, prepare, compensated } from './compensate.js';
import { analyseFCS, matchesKestrel, writeGated, checkGated, LayoutError } from './bytecopy.js';

export const KESTREL_COMMIT = '05f0c7b';
const SUGGEST_MAX = 200000;          // events a suggestion is worked out from (Kestrel's own app uses the same number)
const VIABILITY = /viab|live|dead|zombie|fvs/i;

export const S = {
  samples: [],     // { name, stem, parsed, N, index, root, pops[], popVer[], gate{}, sug{}, flag{}, moved{}, cut{}, on{} }
  channels: [],    // channels every loaded file has: { name, label, kind }
  specs: {},       // channel name -> Kestrel scale spec, shared by all samples: what is drawn and gated on
  auto: {},        // the same as worked out from the cells. Suggestions are always made on these
  axes: {},        // channel name -> the spec the user set instead
  steps: [],       // the cascade: { id, name, x, y, side, kind, axis }
  notes: [],       // things the user should know about the files
  setupNotes: [],  // things the user should know about the default gates
  comp: { mode: 'off', own: null, ver: 0, stale: false },   // 'off', 'file' (each file's own matrix) or 'own' (one matrix for all)
  everyone: false, // whether a gate changed in one sample changes in all of them
  nextId: 1,
  started: false,
};

// ---------------------------------------------------------------- files

function namesOf(list, all) {
  if (list.length === all) return 'every channel';
  const names = list.map((c) => c.name);
  return names.length > 6 ? `${names.slice(0, 5).join(', ')} and ${names.length - 5} more` : names.join(', ');
}

let loaded = 0;   // every file read gets a number of its own

/**
 * Load one file. `file` is the File it came from: the gated file is written by copying the kept events'
 * bytes out of it again at the end (bytecopy.js), so its bytes are not held while you gate.
 */
export function addSample(fileName, buffer, file = null) {
  // applyGain false: Kestrel would otherwise divide every value by $PnG. We never alter values.
  // parseFCS reports $SPILLOVER in its result but does not apply it. It is only applied if the user asks (see S.comp).
  const parsed = parseFCS(buffer, { applyGain: false });
  // The gated file is a byte copy of the kept events, so its values are the original's whatever the
  // channel type. That needs a layout we can be sure of (list mode, whole bytes per channel, a data
  // segment the size $TOT says), read the same way by Kestrel. Anything else is turned away.
  let layout;
  try {
    layout = analyseFCS(new Uint8Array(buffer), parsed.datasetIndex);
  } catch (e) {
    if (!(e instanceof LayoutError)) throw e;
    const r = new Error(`${fileName} can't be gated here, because ${e.message}. The gate helper could not copy its events exactly, so this file has to be gated elsewhere.`);
    r.rejected = true;
    throw r;
  }
  const differs = matchesKestrel(layout, parsed);
  if (differs) {
    const r = new Error(`${fileName} can't be gated here, because the gate helper could not be sure that it copies the same events the gating engine reads (${differs}). This file has to be gated elsewhere.`);
    r.rejected = true;
    throw r;
  }
  const index = new Map();
  const dupes = [];
  parsed.channels.forEach((c, i) => { if (index.has(c.name)) dupes.push(c.name); else index.set(c.name, i); });
  const root = new Uint32Array(parsed.nEvents);
  for (let i = 0; i < root.length; i++) root[i] = i;
  const s = {
    name: fileName, stem: fileName.replace(/\.fcs$/i, ''), parsed, N: parsed.nEvents, index, root, file, layout,
    id: ++loaded, never: whyNever(parsed), spill: fileMatrix(parsed, layout), compCache: new Map(),
    scaledCache: new Map(), pops: [], popVer: [], gate: {}, sug: {}, flag: {}, moved: {}, cut: {}, on: {}, warnings: [],
  };
  for (const w of parsed.warnings || []) s.warnings.push(w);
  if (dupes.length) s.warnings.push(`has more than one channel called ${dupes.join(', ')}. Only the first of each is used for gating.`);
  if (parsed.channels.some((c) => c.gain && c.gain !== 1)) s.warnings.push('has an amplifier gain ($PnG) on some channels. The values are used as stored, not divided by the gain.');
  // Kestrel draws and gates on 32-bit decimals (about seven significant figures). Double precision, and
  // whole numbers above 2^24 (unless $PnR keeps them below it), are rounded for that. Only the plots and
  // the in-or-out decisions see the rounding; the gated file is copied byte for byte.
  const P = parsed.channels.length;
  const fine = parsed.channels.filter((c) => !c.logAmplified && (c.type === 'D'
    || (c.type === 'I' && typeof c.bits === 'number' && c.bits > 24 && !(c.range > 0 && Math.ceil(Math.log2(c.range)) <= 24))));
  if (fine.length) s.warnings.push(`has channels stored more finely than the plots can show (${namesOf(fine, P)}). They are drawn and gated with their values rounded to about seven significant figures. The gated file still holds every original value exactly.`);
  const logged = parsed.channels.filter((c) => c.logAmplified);
  if (logged.length) s.warnings.push(`has log-amplified channels (${namesOf(logged, P)}). They are drawn and gated as linear values worked out from the stored numbers ($PnE). The gated file keeps the stored numbers unchanged.`);
  const at = S.samples.findIndex((t) => t.name === fileName);
  if (at >= 0) S.samples[at] = s; else S.samples.push(s);
  return s;
}

const stored = (s, ch) => { const i = s.index.get(ch); return i === undefined ? null : s.parsed.columns[i]; };
/** A channel's values as they are gated: compensated if that is switched on, else as stored. */
const col = (s, ch) => (S.comp.mode === 'off' ? stored(s, ch) : compCol(s, ch));

// ---------------------------------------------------------------- compensation

/** The matrix on show for a sample: the user's own, or the one in its file. null if there is none. */
export const matrixOf = (s) => (S.comp.mode === 'own' ? S.comp.own : s.spill.names ? s.spill : null);

function readyFor(s) {
  const m = matrixOf(s);
  if (!m || isIdentity(m)) return null;   // nothing to do, so the values stay exactly as stored
  if (s.readyFor !== m || s.readyVer !== S.comp.ver) { s.ready = prepare(m, s.parsed); s.readyFor = m; s.readyVer = S.comp.ver; s.ready.keys = s.ready.parts.map((t) => JSON.stringify(t)); }
  return s.ready;
}

/** What a channel's values are made of. It only changes when they do, so an edit to the matrix redoes no more than it has to. */
export function madeOf(s, ch, on = S.comp.mode !== 'off') {
  const r = on ? readyFor(s) : null, j = r ? r.names.indexOf(ch) : -1;
  return j < 0 ? 'stored' : r.keys[j];
}

/** A channel compensated with the matrix on show, whether or not that is switched on. */
function compCol(s, ch) {
  const r = readyFor(s), j = r ? r.names.indexOf(ch) : -1;
  if (j < 0) return stored(s, ch);
  const had = s.compCache.get(ch);
  if (had && had.key === r.keys[j]) return had.arr;
  const arr = compensated(s.parsed.columns, r, j);
  s.compCache.set(ch, { key: r.keys[j], arr });
  return arr;
}

/** At most `max` of a channel's values, thinned evenly, without working out the rest. */
function someOf(s, ch, max) {
  const r = S.comp.mode === 'off' ? null : readyFor(s), j = r ? r.names.indexOf(ch) : -1;
  if (j < 0) return evenly(stored(s, ch), max);
  return compensated(s.parsed.columns, r, j, thin(s.root, max));
}

/** Why each choice on the compensation page cannot be taken, '' when it can. */
export function compBlocks() {
  const never = S.samples.find((s) => s.never);
  if (never) return { file: `${never.name} ${never.never}.`, own: `${never.name} ${never.never}.` };
  const none = S.samples.filter((s) => !s.spill.names);
  const file = !none.length ? '' : `${none.length === S.samples.length && none.length > 1 ? `Every file ${none[0].spill.why}` : `${none[0].name} ${none[0].spill.why}`}.`;
  const names = (S.comp.own || startMatrix()).names;
  let own = names.length > 1 ? '' : 'The files have fewer than two colours in common.';
  for (const s of S.samples) { const why = own ? '' : whyNotChannels(names, s.parsed, s.layout); if (why) own = `${s.name} ${why}.`; }
  return { file, own };
}

/** What the user's own matrix starts from: the first file's, or an empty one over the colours every file has. */
function startMatrix(s = S.samples.find((t) => t.spill.names)) {
  if (s && s.spill.names) return copyMatrix(s.spill);
  const layout = { little: true };
  return emptyMatrix(markers().filter((c) => c.kind === 'fluor' && S.samples.every((t) => !whyNotChannels([c.name], t.parsed, layout))).map((c) => c.name));
}
/**
 * The channels that are markers, by MARMOT's own rule: a name of its own, not just the channel's again. It leaves
 * out the raw detectors and shape measurements of spectral and imaging instruments. Files without any names use every channel.
 */
export function markers() {
  const own = (c) => !!c.label && c.label.trim() !== c.name.trim(), all = S.channels.filter(isFluor), named = all.some(own);
  return all.filter((c) => !named || own(c));
}
export const matricesDiffer = () => { const w = S.samples.filter((s) => s.spill.names); return w.some((s) => !sameMatrix(s.spill, w[0].spill)); };
/** Files that all carry a usable matrix nobody has applied. */
export const compWaiting = () => S.comp.mode === 'off' && S.samples.length > 0 && !compBlocks().file;

function compTouched() { S.comp.ver++; S.comp.stale = true; }
export function setCompMode(mode, s = null) {
  if (mode === S.comp.mode) return;
  if (mode === 'own' && !S.comp.own) S.comp.own = startMatrix(s && s.spill.names ? s : undefined);
  S.comp.mode = mode;
  compTouched();
}
/** One number of the matrix changed. The matrix is then the user's own, for every sample. */
export function editSpill(from, into, value, s) {
  const base = S.comp.mode === 'own' ? S.comp.own : matrixOf(s) || startMatrix();
  const m = copyMatrix(base);
  m.matrix[m.names.indexOf(from)][m.names.indexOf(into)] = value;
  prepare(m, s.parsed);   // throws if the matrix can no longer be inverted, before anything is changed
  S.comp.own = m;
  S.comp.mode = 'own';
  compTouched();
}
/** Throw the user's own matrix away and go back to the files' (or to an empty one). */
export function resetOwn() { S.comp.own = null; S.comp.mode = compBlocks().file ? 'off' : 'file'; compTouched(); }

/**
 * After the matrix changed: new scales, new suggestions, new counts, from the first gate drawn on a channel
 * that changed. The gates before it see the same numbers as before. Gates you moved stay where you put them.
 */
export function settleComp(upTo = S.steps.length) {
  if (S.comp.stale) {
    S.comp.stale = false;
    rebuildChannels();
    const from = S.steps.findIndex((st) => st.from !== drawnOn(st));
    if (from >= 0) upTo = Math.min(upTo, from);
  }
  if (upTo < S.steps.length) setup(upTo);
}
/** What a gate's two axes are made of: their scales, and in every sample the parts of their values. */
const drawnOn = (st) => [st.x, st.y].map((ch) => [auto(ch).key, ...S.samples.map((s) => `${s.id}:${madeOf(s, ch)}`)].join(';')).join('&');

/** The two channels of a pair, as stored and compensated, on the same scales. For the plots on the compensation page. */
export function pairView(s, x, y) {
  const tx = tf(x), ty = tf(y);
  return { tx, ty, before: [tx.scaleArray(stored(s, x)), ty.scaleArray(stored(s, y))], after: [tx.scaleArray(compCol(s, x)), ty.scaleArray(compCol(s, y))] };
}

/** What the writer needs to compensate a sample's file, or null to copy it as it is. */
function compFor(s) {
  const r = S.comp.mode === 'off' ? null : readyFor(s);
  return r ? { idx: r.idx, parts: r.parts, columns: r.names.map((n) => compCol(s, n)), text: spilloverToString(matrixOf(s)) } : null;
}
export const compInWords = () => (S.comp.mode === 'off' || !S.samples.some(readyFor) ? '' : S.comp.mode === 'file' ? "Each file's own matrix" : 'Your own matrix, the same for every file');
export const chan = (name) => S.channels.find((c) => c.name === name) || null;
export const chanLabel = (name) => { const c = chan(name); return c && c.label ? `${c.label} (${c.name})` : name; };
export const tf = (name) => makeTransform(S.specs[name]);
const isScatter = (c) => !!c && c.kind === 'scatter';
const isFluor = (c) => !!c && (c.kind === 'fluor' || c.kind === 'mass');

function niceCeil(v) {
  if (!(v > 0)) return 1;
  const e = Math.pow(10, Math.floor(Math.log10(v)));
  const m = v / e;
  for (const k of [1, 1.2, 1.5, 2, 2.5, 3, 4, 5, 6, 8, 10]) if (m <= k * (1 + 1e-12)) return k * e;
  return 10 * e;
}

function evenly(arr, max) {   // the same even thinning Kestrel uses for its scale suggestions
  if (arr.length <= max) return arr;
  const out = new Float32Array(max);
  const step = arr.length / max;
  for (let i = 0; i < max; i++) out[i] = arr[Math.floor(i * step)];
  return out;
}

/** The room round zero (W, at least the one given) with which a biexponential axis starts at `low` or before. */
export function roomFor({ T, W, A }, low) {
  while (W < 2 && makeTransform({ type: 'logicle', T, W, M: 4.5, A }).inverse(0) > low) W = Math.min(2, W + 0.02);
  return W;
}

const specCache = new Map();   // channel name -> the scale worked out for it, and from what

/** Work out the shared channel list, marker labels and one scale per channel from the loaded files. */
export function rebuildChannels() {
  S.notes = [];
  S.channels = [];
  S.specs = {};
  S.auto = {};
  if (!S.samples.length) return;
  const said = new Map();   // the same note for several files is given once
  for (const s of S.samples) for (const w of s.warnings) said.set(w, (said.get(w) || []).concat(s.name));
  for (const [w, who] of said) {
    S.notes.push(who.length > 1 && who.length === S.samples.length && /^has /.test(w) ? `Every file ${w}`
      : `${who[0]} ${w}${who.length > 1 ? ` The same goes for ${who.slice(1).join(', ')}.` : ''}`);
  }
  const first = S.samples[0];
  const seen = new Set();
  const missing = new Set();
  const clash = [];
  for (const s of S.samples) for (const c of s.parsed.channels) if (!S.samples.every((t) => t.index.has(c.name))) missing.add(c.name);
  for (const c0 of first.parsed.channels) {
    if (seen.has(c0.name) || missing.has(c0.name)) continue;
    seen.add(c0.name);
    const labels = S.samples.map((s) => s.parsed.channels[s.index.get(c0.name)].label).filter((l) => l);
    const label = labels.length ? labels[0] : '';
    if (new Set(labels).size > 1) clash.push(`${c0.name} (${Array.from(new Set(labels)).join(' or ')})`);
    S.channels.push({ name: c0.name, label, kind: classifyChannel(c0.name, label) });
  }
  if (missing.size) S.notes.push(`Not every file has these channels, so they are left out of the pickers. ${Array.from(missing).join(', ')}.`);
  if (clash.length) S.notes.push(`The files disagree about the marker on some channels. The first file's name is shown. ${clash.join('; ')}.`);
  const unlabelled = S.samples.filter((s) => s.parsed.channels.every((c) => !c.label)).map((s) => s.name);
  if (unlabelled.length && unlabelled.length < S.samples.length) S.notes.push(`${unlabelled.join(', ')} ${unlabelled.length > 1 ? 'have' : 'has'} no marker names, so the marker names of the other files are shown for the same channels.`);

  for (const c of S.channels) {
    const per = S.samples.map((s) => s.parsed.channels[s.index.get(c.name)]);
    const dmax = Math.max(...per.map((p) => p.max));
    const dmin = Math.min(...per.map((p) => p.min));
    const key = S.samples.map((s) => `${s.id}:${madeOf(s, c.name)}`).join('|') + c.kind, had = specCache.get(c.name);
    if (had && had.key === key) { S.auto[c.name] = had.spec; continue; }
    let spec;
    if (c.kind === 'fluor') {
      // As Kestrel's own screen does for a fluorescence channel (src/ui/state/derived.js, defaultSpec):
      // logicle, T from $PnR, M 4.5, A 0, W estimated from the data and kept between 0.3 and 2.
      const parts = S.samples.map((s) => someOf(s, c.name, 40000));
      const pooled = new Float32Array(parts.reduce((t, p) => t + p.length, 0));
      let o = 0;
      for (const p of parts) { pooled.set(p, o); o += p.length; }
      // Some instruments (BD's S8) give the largest number a computer's integer holds, 2^31, as every channel's
      // range. That says nothing about the detector and would squash the cells into a corner, so the top then
      // comes from the cells: well past the 99.9% point. Cells beyond it are drawn, and counted, on the edge.
      const ranges = per.map((p) => p.range).filter((r) => r > 1 && r < 2 ** 30);
      const inOrder = Float32Array.from(pooled).sort(), at = (q) => (inOrder.length ? inOrder[Math.floor(q * (inOrder.length - 1))] : 0);
      const far = Math.min(2 * at(0.9999), 10 * at(0.999));
      const T = ranges.length ? Math.max(...ranges) : niceCeil(Math.max(1000, far > 0 ? Math.min(far, dmax > 0 ? dmax : far) : 262144));
      let W = 0.5;
      try { W = estimateLogicleW(pooled, T, 4.5, 0); } catch (e) { W = 0.5; }
      W = Math.min(2, Math.max(0.3, Number.isFinite(W) ? W : 0.5));
      // and there is room for all but the lowest 1% of cells below zero
      if (!ranges.length) W = roomFor({ T, W, A: 0 }, at(0.01));
      spec = { type: 'logicle', T, W, M: 4.5, A: 0 };
    } else if (c.kind === 'mass') {
      spec = { type: 'arcsinh', cofactor: 5, max: niceCeil(Math.max(100, dmax * 1.5)), min: -10 };
    } else {
      // The top of a linear axis comes from the bulk of the events (the 99.9% point, with a little room),
      // not from the single largest one, which would squash the cells into the bottom of the plot.
      // Events beyond it are drawn, and counted, on the edge.
      const parts = S.samples.map((s) => Array.from(someOf(s, c.name, 40000)));
      const pooled = [].concat(...parts).filter(Number.isFinite).sort((a, b) => a - b);
      const top = pooled.length ? pooled[Math.min(pooled.length - 1, Math.floor(0.999 * pooled.length))] * 1.05 : dmax;
      spec = { type: 'linear', min: c.kind === 'scatter' || !(dmin < 0) ? 0 : -niceCeil(-dmin), max: niceCeil(top > 0 ? Math.min(top, dmax) : dmax) };
    }
    S.auto[c.name] = normalizeSpec(spec);
    specCache.set(c.name, { key, spec: S.auto[c.name] });
  }
  for (const c of S.channels) S.specs[c.name] = S.axes[c.name] || S.auto[c.name];
}

// ---------------------------------------------------------------- the axes

const auto = (name) => makeTransform(S.auto[name]);
/**
 * Set how a channel is shown, for every sample (null: back to the automatic axis). This is the view only.
 * Every gate is tested on the scale it was made on (scalesOf), so no count changes.
 */
export function setAxis(ch, spec) {
  if (spec) S.axes[ch] = normalizeSpec(spec); else delete S.axes[ch];
  S.specs[ch] = S.axes[ch] || S.auto[ch];
}
/** The scales a sample's gate is tested on: those it was drawn on, or the automatic ones for a gate the marmots made. */
const scalesOf = (s, st) => s.on[st.id] || { x: S.auto[st.x], y: S.auto[st.y] };
export function gateTf(s, st) { const on = scalesOf(s, st); return [makeTransform(on.x), makeTransform(on.y)]; }
/** A gate was drawn on the plot as it is shown now. */
export function drawnHere(s, st) { s.on[st.id] = { x: S.specs[st.x], y: S.specs[st.y] }; }

/**
 * A gate as it looks on the axes in view: its corners and its outline, in scale values. On other axes than its
 * own a straight edge bends, and an edge at the end of its own axis, which means "and everything beyond", runs
 * to the end of the one in view.
 */
export function gateInView(poly, st, [ox, oy]) {
  const vx = tf(st.x), vy = tf(st.y), own = polygonToScale(poly, ox, oy);
  if (ox.key === vx.key && oy.key === vy.key) return { corners: own, outline: own };
  const see = (o, from, to) => (o <= 0 ? Math.min(EDGE_LO, to.scale(from.inverse(0))) : o >= 1 ? Math.max(EDGE_HI, to.scale(from.inverse(1))) : to.scale(from.inverse(o)));
  const show = (p) => [see(p[0], ox, vx), see(p[1], oy, vy)];
  let box = own;   // what counts is the part on its own axes, where the cells beyond are put on the edge
  for (const k of [0, 1]) for (const [end, inside] of [[0, (v) => v >= 0], [1, (v) => v <= 1]]) {
    const out = [];
    box.forEach((b, i) => {
      const a = box[(i + box.length - 1) % box.length];
      if (inside(a[k]) !== inside(b[k])) {
        const t = (end - a[k]) / (b[k] - a[k]), c = [a[0] + t * (b[0] - a[0]), a[1] + t * (b[1] - a[1])];
        c[k] = end;
        out.push(c);
      }
      if (inside(b[k])) out.push(b);
    });
    box = out;
  }
  const outline = [], N = 40, near = 1e-6;
  box.forEach((a, i) => {
    const b = box[(i + 1) % box.length];
    outline.push(show(a));
    for (const t of [near, ...Array.from({ length: N - 1 }, (_, q) => (q + 1) / N), 1 - near]) outline.push(show([a[0] + t * (b[0] - a[0]), a[1] + t * (b[1] - a[1])]));
  });
  return { corners: own.map(show), outline };
}
/** What the axis box shows: the scale in use, whether the user set it, and how far the values go. */
export function axisOf(ch) {
  const c = chan(ch), per = S.samples.map((s) => s.parsed.channels[s.index.get(ch)]);
  return { spec: S.specs[ch], auto: S.auto[ch], own: !!S.axes[ch], kind: c.kind, min: Math.min(...per.map((p) => p.min)), max: Math.max(...per.map((p) => p.max)) };
}

// ---------------------------------------------------------------- populations

/** A channel's values on a scale. Two are kept per channel: one for the view, one for the gates. */
function scaledOn(s, ch, spec, slot = 'gate') {
  const t = makeTransform(spec);
  const key = `${t.key}|${madeOf(s, ch)}`;
  for (const q of ['gate', 'view']) { const had = s.scaledCache.get(`${q} ${ch}`); if (had && had.key === key) return had.arr; }
  let c = null;
  if (!c || c.key !== key) {
    const raw = col(s, ch);
    if (!raw) return null;
    c = { key, arr: t.scaleArray(raw) };
    s.scaledCache.set(`${slot} ${ch}`, c);
  }
  return c.arr;
}
export const scaled = (s, ch) => scaledOn(s, ch, S.specs[ch], 'view');

function ctxOf(s, st) {
  const on = scalesOf(s, st), spec = (ch) => (ch === st.x ? on.x : on.y);
  return { values: (ch) => col(s, ch), scaled: (ch) => scaledOn(s, ch, spec(ch)), transform: (ch) => makeTransform(spec(ch)), pop: () => null, N: s.N };
}

/**
 * Which of the parent's events are inside the polygon. Kestrel's evaluateGate, polygon type, tested
 * on the display scale. The gate is handed over without its own "scale" field, which is Kestrel's
 * path for a gate drawn on a plot: events beyond the end of an axis count as sitting on its edge.
 */
export function insideGate(s, st, poly, parent) {
  return evaluateGate({ id: st.id, name: st.name, parent: ROOT, type: 'polygon', x: st.x, y: st.y, polygon: poly }, parent, ctxOf(s, st));
}

/** The same question asked the strict Gating-ML way (no piling up on the axis edge). Only used to report the difference. */
function insideGateStrict(s, st, poly, parent) {
  const g = { id: st.id, name: st.name, parent: ROOT, type: 'polygon', x: st.x, y: st.y, polygon: poly, scale: scalesOf(s, st) };
  const ctx = { ...ctxOf(s, st), scaledWith: (ch, spec) => scaledOn(s, ch, spec), transformFor: (spec) => makeTransform(spec) };
  return evaluateGate(g, parent, ctx);
}

export const parentPop = (s, i) => (i > 0 ? s.pops[i - 1] : s.root);
export const parentVer = (s, i) => (i > 0 ? s.popVer[i - 1] : 0);
export const kept = (s, i) => ({ before: parentPop(s, i).length, after: s.pops[i].length });

let popNo = 0;   // every new set of cells gets a number never used before, also when gates come and go
function setPop(s, i, arr) {
  const old = s.pops[i];
  let same = !!old && old.length === arr.length;
  if (same) for (let k = 0; k < arr.length; k++) if (old[k] !== arr[k]) { same = false; break; }
  if (!same) { s.pops[i] = arr; s.popVer[i] = ++popNo; }
}

// ---------------------------------------------------------------- where the marmots would draw a gate

const scatterFamily = (n) => n.replace(/[-_ ]?[AHW]$/i, '').toUpperCase();
const scatterSuffix = (n) => { const m = /[-_ ]?([AHW])$/i.exec(n); return m ? m[1].toUpperCase() : ''; };

/** What sort of suggestion fits this pair of channels. */
export function gateKind(st) {
  const cx = chan(st.x), cy = chan(st.y);
  if (isScatter(cx) && isScatter(cy)) {
    const sx = scatterSuffix(st.x), sy = scatterSuffix(st.y);
    if (scatterFamily(st.x) === scatterFamily(st.y) && ((sx === 'A' && sy === 'H') || (sx === 'H' && sy === 'A'))) return { kind: 'line', axis: '' };
    const fx = /^FSC/i.test(st.x), fy = /^FSC/i.test(st.y), ssx = /^SSC/i.test(st.x), ssy = /^SSC/i.test(st.y);
    if (sx === sy && ((fx && ssy) || (ssx && fy))) return { kind: 'cells', axis: '' };
    return { kind: 'none', axis: '' };
  }
  const axis = isFluor(cx) ? 'x' : isFluor(cy) ? 'y' : '';
  if (!axis) return { kind: 'none', axis: '' };
  const c = axis === 'x' ? cx : cy;
  return { kind: VIABILITY.test(c.label || '') || VIABILITY.test(c.name) ? 'live' : 'gap', axis };
}

function thin(idx, max) {
  if (idx.length <= max) return idx;
  const out = new Uint32Array(max);
  const step = idx.length / max;
  for (let i = 0; i < max; i++) out[i] = idx[Math.floor(i * step)];
  return out;
}
/** Some events' values on the automatic scale, which suggestions are made on. */
function gather(s, ch, idx) {
  const out = new Float32Array(idx.length), a = scaledOn(s, ch, S.auto[ch]);
  for (let k = 0; k < idx.length; k++) out[k] = a[idx[k]];
  return out;
}
const c01 = (v) => (v > 0 ? (v < 1 ? v : 1) : 0);
function quantile01(vals, q) {   // of scale values, with off-axis events counted on the edge
  if (!vals.length) return 0.5;
  const t = Float32Array.from(vals, c01).sort();
  return t[Math.min(t.length - 1, Math.floor(q * t.length))];
}
function median(a) {
  const t = a.slice().sort((p, q) => p - q), m = t.length >> 1;
  return t.length % 2 ? t[m] : (t[m - 1] + t[m]) / 2;
}

/**
 * The marmots' own bit: the valley between the two main clouds of one channel, on its display scale.
 * Returns NaN when there are not really two. (Kestrel has no general routine for this; its
 * findLiveThreshold is written for a viability dye. Kestrel's smooth1d does the smoothing.)
 */
function valley(v) {
  const n = v.length;
  if (n < 50) return NaN;
  const B = 256;
  const h = new Float64Array(B);
  for (let i = 0; i < n; i++) { const x = v[i]; if (x >= 0 && x < 1) h[Math.min(B - 1, (x * B) | 0)]++; }
  const hs = smooth1d(h, 3);
  let top = 0;
  for (let i = 0; i < B; i++) if (hs[i] > top) top = hs[i];
  if (!(top > 0)) return NaN;
  const peaks = [];
  for (let i = 1; i < B - 1; i++) if (hs[i] >= 0.02 * top && hs[i] > hs[i - 1] && hs[i] >= hs[i + 1]) peaks.push(i);
  if (peaks.length < 2) return NaN;
  peaks.sort((p, q) => hs[q] - hs[p]);
  const p1 = peaks[0];
  for (const p2 of peaks.slice(1)) {   // the tallest other hump with a proper dip in between
    const a = Math.min(p1, p2), b = Math.max(p1, p2);
    let m = a;
    for (let i = a; i <= b; i++) if (hs[i] < hs[m]) m = i;
    if (hs[m] > 0.6 * Math.min(hs[p1], hs[p2])) continue;
    const cut = (m + 0.5) / B;
    let below = 0;
    for (let i = 0; i < n; i++) if (v[i] < cut) below++;
    if (below / n < 0.02 || below / n > 0.98) continue;
    return cut;
  }
  return NaN;
}

/** A rectangle in scale space, as data-unit corners. Edges at EDGE_LO / EDGE_HI sit just beyond the axis. */
function rectPoly(axis, a0, a1, tx, ty) {
  const b0 = EDGE_LO, b1 = EDGE_HI;
  const pts = axis === 'x' ? [[a0, b0], [a1, b0], [a1, b1], [a0, b1]] : [[b0, a0], [b1, a0], [b1, a1], [b0, a1]];
  return pts.map(([px, py]) => [tx.inverse(px), ty.inverse(py)]);
}

/** When there is nothing to suggest: a box round the middle of the cells. */
function boxPoly(xs, ys, tx, ty) {
  const few = xs.length < 3;
  const x0 = few ? 0.25 : quantile01(xs, 0.02), x1 = few ? 0.75 : quantile01(xs, 0.98);
  const y0 = few ? 0.25 : quantile01(ys, 0.02), y1 = few ? 0.75 : quantile01(ys, 0.98);
  const pad = (a, b) => (b - a < 0.02 ? [Math.max(0, a - 0.02), Math.min(1, b + 0.02)] : [a, b]);
  const [px0, px1] = pad(x0, x1), [py0, py1] = pad(y0, y1);
  return [[px0, py0], [px1, py0], [px1, py1], [px0, py1]].map(([px, py]) => [tx.inverse(px), ty.inverse(py)]);
}

const TOO_FEW = 'Too few cells reach this gate for the marmots to suggest anything. The box is only a placeholder.';

/** How far the heights have to be multiplied for Kestrel's singlet finder, which looks at height / area from 0.03 to 10. */
function heightFactor(a, h) {
  const r = [];
  for (let k = 0; k < a.length; k++) if (a[k] > 0 && h[k] > 0) r.push(Math.log10(h[k] / a[k]));
  const mid = r.length ? median(r) : 0;
  return mid < -1.1 || mid > 0.6 ? 10 ** -mid : 1;   // the S8 gives areas a thousand times the heights
}

function suggest(i) {
  const st = S.steps[i];
  const k = gateKind(st);
  st.kind = k.kind;
  st.axis = k.axis;
  const tx = auto(st.x), ty = auto(st.y);
  const per = S.samples.map((s) => {
    const idx = thin(parentPop(s, i), SUGGEST_MAX);
    return { s, n: idx.length, xs: gather(s, st.x, idx), ys: gather(s, st.y, idx) };
  });
  const fallback = (p, why) => { p.s.sug[st.id] = boxPoly(p.xs, p.ys, tx, ty); p.s.flag[st.id] = why; p.s.cut[st.id] = null; };

  if (st.kind === 'line') {
    // Kestrel's autoPregate, singlets step only: findSingletRatio finds the ridge of height / area,
    // and autoPregate turns it into a band-shaped polygon in data units.
    const xIsArea = scatterSuffix(st.x) === 'A';
    const bothLinear = S.auto[st.x].type === 'linear' && S.auto[st.y].type === 'linear';
    for (const p of per) {
      if (p.n < 50) { fallback(p, TOO_FEW); continue; }
      const cols = { fscA: xIsArea ? p.xs : p.ys, fscH: xIsArea ? p.ys : p.xs };
      const tA = xIsArea ? tx : ty, tH = xIsArea ? ty : tx;
      const by = heightFactor(Array.from(cols.fscA, (v) => tA.inverse(v)), Array.from(cols.fscH, (v) => tH.inverse(v)));
      const res = autoPregate(cols, { fscA: tA, fscH: by === 1 ? tH : { inverse: (v) => by * tH.inverse(v) } }, { cells: false, singlets: true, live: false });
      if (!res.singlets) { fallback(p, 'The marmots could not find the line of single cells here. Please draw the gate yourself.'); continue; }
      let poly = res.singlets.polygon.map(([a, h]) => (xIsArea ? [a, h / by] : [h / by, a]));
      if (bothLinear && poly.length > 4) {
        // On two linear axes the band's edges are straight, so its in-between corners lie on the line
        // between their neighbours. Kestrel's simplifyPolygon drops exactly those, leaving four corners to drag.
        const tagged = polygonToScale(poly, tx, ty).map((q, j) => [q[0], q[1], j]);
        poly = simplifyPolygon(tagged, 4).map((q) => poly[q[2]]);
      }
      p.s.sug[st.id] = poly;
      p.s.cut[st.id] = { ratio_low: res.singlets.ratio.lo / by, ratio_high: res.singlets.ratio.hi / by, ratio_mode: res.singlets.ratio.mode / by };
      p.s.flag[st.id] = res.singlets.kept < 0.5 ? 'Fewer than half of the cells lie on the line of single cells here. Worth a look.'
        : res.singlets.ratio.hi > 8 * res.singlets.ratio.lo ? 'The line of single cells is very broad here, so this gate may let doublets through. Worth a look.' : '';
    }
    return;
  }

  if (st.kind === 'cells') {
    // Kestrel's findCells: forward scatter first, side scatter second, both on the display scale.
    const xIsF = /^FSC/i.test(st.x);
    for (const p of per) {
      if (p.n < 50) { fallback(p, TOO_FEW); continue; }
      const r = findCells(xIsF ? p.xs : p.ys, xIsF ? p.ys : p.xs);
      if (!r.polygon || r.polygon.length < 3) { fallback(p, 'The marmots could not find the main cloud of cells here. Please draw the gate yourself.'); continue; }
      p.s.sug[st.id] = r.polygon.map(([f, sd]) => (xIsF ? [tx.inverse(f), ty.inverse(sd)] : [tx.inverse(sd), ty.inverse(f)]));
      p.s.cut[st.id] = { debris_threshold_scale: r.threshold };
      p.s.flag[st.id] = '';
    }
    return;
  }

  if (st.kind === 'live' || st.kind === 'gap') {
    const dim = st.side === 'auto' ? st.kind === 'live' : st.side === 'dim';
    const along = per.map((p) => (st.axis === 'x' ? p.xs : p.ys));
    const cuts = along.map((v, j) => {
      if (per[j].n < 50) return NaN;
      if (st.kind === 'gap') return valley(v);
      const t = findLiveThreshold(v);   // Kestrel: where the dim, living cells run out (scale units)
      return t === null ? NaN : t;
    });
    const good = cuts.filter((c) => !Number.isNaN(c));
    // No sample shows two clouds: there is nothing to go on, so the gate keeps every cell until it is drawn by hand.
    // A placeholder must never remove cells.
    const shared = good.length ? median(good) : (dim ? EDGE_HI : EDGE_LO);
    per.forEach((p, j) => {
      const none = Number.isNaN(cuts[j]);
      const cut = none ? shared : cuts[j];
      p.s.sug[st.id] = rectPoly(st.axis, dim ? EDGE_LO : cut, dim ? cut : EDGE_HI, tx, ty);
      p.s.cut[st.id] = { edge_scale: cut, edge_value: (st.axis === 'x' ? tx : ty).inverse(cut), found_in_this_sample: !none, keeps: dim ? 'dim side' : 'bright side' };
      let below = 0;
      for (let q = 0; q < along[j].length; q++) if (along[j][q] < cut) below++;
      const keptShare = p.n ? (dim ? below : p.n - below) / p.n : 0;
      let flag = '';
      if (p.n < 50) flag = TOO_FEW;
      else if (!good.length) flag = 'The marmots see only one cloud in every sample for this channel, so this gate keeps every cell for now. Please draw it yourself.';
      else if (none) flag = "The marmots see only one cloud here. The gate's edge is borrowed from the other samples." + (dim ? ' There may simply be hardly any bright cells.' : '');
      else if (Math.abs(cut - shared) > 0.08) flag = "This gate sits some way from the other samples'. Worth a look. A different staining day, or a population in between?";
      else if (st.kind === 'live' && keptShare < 0.5) flag = 'Fewer than half of the cells are on the side this gate keeps. Worth a look.';
      p.s.flag[st.id] = flag;
    });
    return;
  }

  for (const p of per) fallback(p, p.n < 50 ? TOO_FEW : 'The marmots have no suggestion for this pair of channels. The box holds the middle of the cells. Please draw the gate yourself.');
}

export const copyPoly = (p) => p.map((v) => v.slice());

/** Ask the marmots again from gate `from` onwards. Gates you moved stay where you put them. */
export function setup(from) {
  for (let i = Math.max(0, from); i < S.steps.length; i++) {
    const st = S.steps[i];
    suggest(i);
    st.from = drawnOn(st);
    for (const s of S.samples) {
      if (!s.moved[st.id] || !s.gate[st.id]) { s.gate[st.id] = copyPoly(s.sug[st.id]); s.moved[st.id] = false; delete s.on[st.id]; }
      setPop(s, i, insideGate(s, st, s.gate[st.id], parentPop(s, i)));
    }
  }
  for (const s of S.samples) { s.pops.length = S.steps.length; s.popVer.length = S.steps.length; }
}

export function samePoly(a, b) {
  if (!a || !b || a.length !== b.length) return false;
  return a.every((p, i) => Math.abs(p[0] - b[i][0]) <= 1e-9 * Math.max(1, Math.abs(b[i][0])) && Math.abs(p[1] - b[i][1]) <= 1e-9 * Math.max(1, Math.abs(b[i][1])));
}

/** Give one sample's gate to others. Call commitGate after it. */
export function shareGate(i, from, to) {
  const id = S.steps[i].id, on = scalesOf(from, S.steps[i]);
  for (const s of to) if (s !== from) { s.gate[id] = copyPoly(from.gate[id]); s.on[id] = on; }
}
/** Files added while gates are shared get the gates that all the others, `before`, have in common. */
export function shareWithNew(before) {
  const added = S.samples.filter((s) => !before.includes(s));
  if (!S.everyone || !before.length || !added.length) return;
  S.steps.forEach((st, i) => {
    if (!before.every((s) => s.moved[st.id] && samePoly(s.gate[st.id], before[0].gate[st.id]))) return;
    shareGate(i, before[0], added);
    commitGate(i, added);
  });
}

/** A gate was edited for these samples: note whether it still is the suggestion, recount, and let the later gates follow. */
export function commitGate(i, samples) {
  const st = S.steps[i];
  for (const s of samples) {
    s.moved[st.id] = !samePoly(s.gate[st.id], s.sug[st.id]);
    if (s.moved[st.id]) s.on[st.id] = scalesOf(s, st);   // it keeps them, also when more files change the automatic ones
    else delete s.on[st.id];
    setPop(s, i, insideGate(s, st, s.gate[st.id], parentPop(s, i)));
  }
  setup(i + 1);
}

/** Channels changed: forget the hand-drawn versions of this gate and ask again. */
export function redoGate(i) {
  const st = S.steps[i];
  for (const s of S.samples) s.moved[st.id] = false;
  setup(i);
}

export function addGate() {
  const used = S.steps.flatMap((t) => [t.x, t.y]);
  const fl = S.channels.filter(isFluor), sc = S.channels.filter(isScatter);
  const x = (fl.find((c) => !used.includes(c.name)) || fl[0] || S.channels[0]).name;
  const g = guessPregateChannels(S.channels);
  const y = [g.sscA, sc[0] && sc[0].name, ...S.channels.map((c) => c.name)].find((n) => n && n !== x);
  const id = 'g' + S.nextId;
  S.steps.push({ id, name: 'Gate ' + S.nextId, x, y, side: 'auto', kind: '', axis: '' });
  S.nextId++;
  setup(S.steps.length - 1);
}

export function removeGate(i) {
  const [st] = S.steps.splice(i, 1);
  for (const s of S.samples) {
    for (const k of ['gate', 'sug', 'flag', 'moved', 'cut', 'on']) delete s[k][st.id];
    s.pops.splice(i, 1);
    s.popVer.splice(i, 1);
  }
  setup(i);
}

/** The gates as they stand, as text, so the page can be opened again later and carry on from here. */
export function saveState() {
  return JSON.stringify({
    steps: S.steps.map(({ id, name, x, y, side }) => ({ id, name, x, y, side })), nextId: S.nextId,
    samples: S.samples.map((s) => ({ name: s.name, gate: s.gate, moved: s.moved, on: s.on })),
    comp: { mode: S.comp.mode, own: S.comp.own }, axes: S.axes, everyone: S.everyone,
  });
}

/** What undo needs: the gates, and which of them are the user's own in which sample. The rest the marmots can draw again. */
export function keepGates() {
  return {
    steps: S.steps.map(({ id, name, x, y, side }) => ({ id, name, x, y, side })),
    samples: S.samples.map((s) => ({ id: s.id, gates: Object.fromEntries(S.steps.filter((st) => s.moved[st.id]).map((st) => [st.id, { poly: copyPoly(s.gate[st.id]), on: s.on[st.id] }])) })),
    comp: { mode: S.comp.mode, own: S.comp.own },   // a matrix is never changed in place, so it need not be copied
  };
}
/** Put back what keepGates kept, and recount from the first gate that differs. */
export function putGates(k) {
  const now = keepGates(), sees = (w, i) => w.steps[i] && JSON.stringify([w.steps[i].id, w.steps[i].x, w.steps[i].y, w.steps[i].side, w.samples.map((s) => s.gates[w.steps[i].id] || 0)]);
  let from = 0;
  while (from < k.steps.length && sees(now, from) === sees(k, from)) from++;
  const had = new Map(S.steps.map((st) => [st.id, st]));
  S.steps = k.steps.map((t) => Object.assign(had.get(t.id) || { kind: '', axis: '' }, t));
  for (const s of S.samples) {
    const own = k.samples.find((t) => t.id === s.id).gates;
    for (const id of had.keys()) if (!S.steps.some((st) => st.id === id)) for (const p of ['gate', 'sug', 'flag', 'moved', 'cut', 'on']) delete s[p][id];
    for (const { id } of S.steps.slice(from)) {
      s.moved[id] = !!own[id];
      if (own[id]) { s.gate[id] = copyPoly(own[id].poly); s.on[id] = own[id].on; } else delete s.on[id];
    }
    s.pops.length = s.popVer.length = Math.min(s.pops.length, from);   // the gates after this may be others now
  }
  if (k.comp.mode !== S.comp.mode || k.comp.own !== S.comp.own) { Object.assign(S.comp, k.comp); compTouched(); }
  settleComp(from);
}

/**
 * Put back gates kept by saveState. Call it after the files are added and before startOrRefresh, which
 * then keeps the gates you moved and asks the marmots again for the rest, as it does when files are added.
 */
export function restoreState(text) {
  const st = JSON.parse(text);
  S.steps = st.steps.map((t) => ({ ...t, kind: '', axis: '' }));
  S.nextId = st.nextId;
  if (st.comp) { S.comp.mode = st.comp.mode; S.comp.own = st.comp.own; S.comp.ver++; }
  S.axes = st.axes || {};
  S.everyone = !!st.everyone;
  S.started = true;
  for (const was of st.samples) {
    const s = S.samples.find((t) => t.name === was.name);
    if (s) { s.gate = was.gate; s.moved = was.moved; s.on = was.on || {}; }
  }
}

/** First load: the usual three gates, where their channels can be found. After that: keep the cascade, drop what no longer fits. */
export function startOrRefresh() {
  S.compNote = '';
  if (S.samples.length && S.comp.mode !== 'off') {   // a file added since may not go with the matrix
    const why = compBlocks()[S.comp.mode];
    if (why) { S.comp.mode = 'off'; S.comp.ver++; S.compNote = `Compensation was switched off. ${why}`; }
  }
  rebuildChannels();
  if (!S.samples.length) return;
  if (!S.started) {
    S.started = true;
    S.setupNotes = [];
    const g = guessPregateChannels(S.channels);   // Kestrel's own guess at FSC-A, FSC-H and SSC-A by name
    const stains = S.channels.filter((c) => c.kind !== 'scatter' && c.kind !== 'time');
    const viab = stains.find((c) => VIABILITY.test(c.label || '')) || stains.find((c) => VIABILITY.test(c.name));
    const isCD45 = (t) => /^cd45(?![a-z0-9])/i.test(String(t || '').trim());
    const cd45 = stains.find((c) => isCD45(c.label)) || stains.find((c) => isCD45(c.name));
    const add = (name, x, y) => { S.steps.push({ id: 'g' + S.nextId, name, x, y, side: 'auto', kind: '', axis: '' }); S.nextId++; };
    if (g.fscA && g.fscH) add('Singlets', g.fscA, g.fscH);
    else S.setupNotes.push('The marmots could not find FSC-A and FSC-H, so there is no Singlets gate to start with.');
    if (viab && g.fscA) add('Live', viab.name, g.fscA);
    else S.setupNotes.push(viab ? 'The marmots could not find FSC-A, so there is no Live gate to start with.' : 'The marmots could not find a viability dye among the marker names, so there is no Live gate to start with. Add one with "+ Add a gate" if you have one.');
    if (cd45 && g.sscA) add('CD45+', cd45.name, g.sscA);
    else S.setupNotes.push(cd45 ? 'The marmots could not find SSC-A, so there is no CD45+ gate to start with.' : 'The marmots could not find a channel labelled CD45, so there is no CD45+ gate to start with.');
  } else {
    for (let i = S.steps.length - 1; i >= 0; i--) {
      const st = S.steps[i];
      if (chan(st.x) && chan(st.y)) continue;
      S.setupNotes.push(`The gate "${st.name}" was removed, because not every file has its channels.`);
      S.steps.splice(i, 1);
    }
  }
  for (const s of S.samples) { s.pops = []; s.popVer = s.popVer || []; }
  setup(0);
}

// ---------------------------------------------------------------- writing out

/**
 * The gated file's name for each sample, in the order of S.samples. Two that would come out the same
 * (a.fcs and a.FCS), or the same as a name already `taken`, are numbered, so no file replaces another.
 */
function gatedNames(taken) {
  const used = new Set(taken.map((n) => n.toLowerCase()));
  return S.samples.map((s) => {
    let name = `${s.stem}_gated.fcs`;
    for (let n = 2; used.has(name.toLowerCase()); n++) name = `${s.stem}_gated_${n}.fcs`;
    used.add(name.toLowerCase());
    return name;
  });
}

/**
 * The MARMOT_* keywords for a gated file. A file that was gated here before keeps its first record:
 * where it came from and how many events it had before any gating. The new gates are added after the
 * earlier ones.
 */
function gateKeywords(s, gateNames, comp) {
  const get = keywordGetter(s.parsed.keywords);
  const key = (K) => Object.keys(s.parsed.keywords).find((k) => k.toUpperCase() === K) || K;   // the file's own spelling, so it is replaced, not doubled
  const has = (K) => { const v = get(K); return v !== undefined && v !== null && String(v).trim() !== ''; };
  const out = { [key('MARMOT_GATES')]: has('MARMOT_GATES') ? `${String(get('MARMOT_GATES')).trim()} / ${gateNames}` : gateNames, [key('MARMOT_GATE_ENGINE')]: `Kestrel ${KESTREL_COMMIT}` };
  if (!has('MARMOT_GATED_FROM')) out[key('MARMOT_GATED_FROM')] = s.name;
  if (!has('MARMOT_EVENTS_BEFORE_GATING')) out[key('MARMOT_EVENTS_BEFORE_GATING')] = s.N;
  if (comp) {
    out[APPLIED] = comp.text;   // the matrix moves here, where no program looks for one to apply
    if (has('APPLY COMPENSATION')) out[key('APPLY COMPENSATION')] = 'FALSE';
  }
  return out;
}

/**
 * Everything "Gate and carry on" writes: one gated FCS per sample, gates.json and gates.xml.
 * `taken` are file names the gated files must not take (files still waiting beside them).
 * Each gated file is the kept events' bytes copied from the original File, then checked against it
 * (bytecopy.js); a failed check is returned in `check`. `progress` gets a line to show while it works.
 */
export async function buildExport(taken = [], progress = () => {}) {
  if (!S.steps.length) throw new Error('There are no gates, so there is nothing to write.');
  const last = S.steps.length - 1;
  const files = [];
  const gateNames = S.steps.map((t) => t.name).join(' / ');
  const names = gatedNames(taken);
  for (const [k, s] of S.samples.entries()) {
    const idx = s.pops[last];
    const name = names[k];
    if (!idx.length) { files.push({ name, skipped: 'No events are inside the last gate, so no file was written.', sample: s.name }); continue; }
    if (!s.file) throw new Error(`The original of ${s.name} is no longer to hand, so its gated file cannot be written. Please load it again.`);
    const comp = compFor(s);
    const extra = gateKeywords(s, gateNames, comp);
    progress(`Writing ${s.stem} (${k + 1} of ${S.samples.length})…`);
    const bytes = await writeGated(s.file, s.layout, idx, extra, comp);
    progress(`Checking ${s.stem} (${k + 1} of ${S.samples.length})…`);
    files.push({ name, body: bytes, sample: s.name, events: idx.length, of: s.N, check: await checkGated(bytes, s.file, s.layout, idx, s.parsed, extra, comp) });
  }

  const round = (p) => p.map((v) => [v[0], v[1]]);
  const json = {
    what: 'MARMOT gate helper (beta). The cascade of gates as drawn, for every sample.',
    written: new Date().toISOString(),
    engine: `Kestrel (MIT), commit ${KESTREL_COMMIT}, used unchanged`,
    how_membership_is_tested: 'Each gate is a polygon. Its corners are stored in data units. Corners and events are put on the scale given for each axis of that sample\'s gate (Kestrel makeTransform), events beyond the end of an axis are moved onto its edge (scale value limited to 0..1), and the event is in if it lies inside the polygon with straight edges on that scale (Kestrel evaluateGate, even-odd rule). Each gate only sees the events its predecessor kept. ' + (compInWords() ? 'The gates were drawn on compensated values, and the gated files hold those values.' : 'No compensation is applied.'),
    compensation: compInWords() ? { applied: compInWords(), how: 'Compensated values are the stored ones times the inverse of the spillover matrix. Rows are the colours that spill, columns the channels they land in.' } : { applied: 'none' },
    samples: S.samples.map((s, k) => ({ ...(compInWords() ? { spillover: { names: matrixOf(s).names, matrix: matrixOf(s).matrix } } : {}), file: s.name, events: s.N, gated_file: names[k], events_kept: s.pops[last].length })),
    gates: S.steps.map((st, i) => ({
      order: i + 1, name: st.name, parent: i ? S.steps[i - 1].name : 'All events',
      x: st.x, y: st.y, x_marker: (chan(st.x) || {}).label || '', y_marker: (chan(st.y) || {}).label || '',
      suggestion_method: { line: 'Kestrel autoPregate (singlets)', cells: 'Kestrel findCells', live: 'Kestrel findLiveThreshold', gap: 'marmot valley between two clouds (Kestrel smooth1d)', none: 'none, box round the middle of the cells' }[st.kind] || st.kind,
      scale: { x: S.auto[st.x], y: S.auto[st.y] },   // the automatic one, for suggestions. Each sample's gate has its own below
      samples: Object.fromEntries(S.samples.map((s) => {
        const parent = parentPop(s, i);
        const [tx, ty] = gateTf(s, st);
        const rec = {
          scale: scalesOf(s, st),
          source: s.moved[st.id] ? 'moved' : 'suggested',
          unsure: s.flag[st.id] && !s.moved[st.id] ? s.flag[st.id] : '',
          vertices: round(s.gate[st.id]),
          vertices_on_scale: polygonToScale(s.gate[st.id], tx, ty),
          events_in: parent.length,
          events_out: s.pops[i].length,
          events_out_strict_gating_ml: insideGateStrict(s, st, s.gate[st.id], parent).length,
          suggestion: s.cut[st.id] || null,
        };
        if (s.moved[st.id]) rec.suggested_vertices = round(s.sug[st.id]);
        return [s.name, rec];
      })),
    })),
  };
  files.push({ name: 'gates.json', body: JSON.stringify(json, null, 2), text: true });

  // Gating-ML 2.0 of the cascade as drawn on the first sample, written by Kestrel's exportGatingML.
  const s0 = S.samples[0];
  const xml = exportGatingML({
    gates: S.steps.map((st, i) => ({ id: st.id, name: st.name, parent: i ? S.steps[i - 1].id : ROOT, type: 'polygon', x: st.x, y: st.y, color: '#2E241C', polygon: s0.gate[st.id], scale: scalesOf(s0, st) })),
    transforms: S.auto, compensation: compInWords() ? { mode: 'matrix', matrix: { name: 'Compensation', ...matrixOf(s0) } } : { mode: 'none' }, appName: `MARMOT gate helper (Kestrel ${KESTREL_COMMIT}), gates of ${s0.name}`,
  });
  files.push({ name: 'gates.xml', body: xml, text: true, about: s0.name });
  return files;
}
