// Tests for the byte-copy writer (../bytecopy.js) and its use in ../cyto.js.
// Run with:  node tauri-app/public/gate/test/byte-copy.test.mjs
// Small FCS files are built here in memory, gated with a fixed subset of events, written, checked, and
// read back by a reader of this file's own (not Kestrel's), which must find the original values.

import { parseFCS } from '../vendor/kestrel/src/core/fcs-parse.js';
import { analyseFCS, matchesKestrel, writeGated, checkGated, REWRITTEN, LayoutError } from '../bytecopy.js';
import * as cyto from '../cyto.js';

let failures = 0;
const ok = (cond, what) => { if (!cond) { failures++; console.log(`  FAIL ${what}`); } };
const enc = new TextEncoder();
const dec = new TextDecoder('utf-8');

// ---------------------------------------------------------------- building test files

/** chans: [{ name, type: 'F'|'D'|'I', bits }]; values: per channel, an array of numbers (or BigInt for 64-bit I). */
function packRows(chans, values, little = true) {
  const W = chans.reduce((a, c) => a + c.bits / 8, 0);
  const n = values[0].length;
  const buf = new Uint8Array(n * W);
  const dv = new DataView(buf.buffer);
  for (let i = 0; i < n; i++) {
    let o = i * W;
    chans.forEach((c, p) => {
      const v = values[p][i];
      if (c.type === 'F') dv.setFloat32(o, v, little);
      else if (c.type === 'D') dv.setFloat64(o, v, little);
      else if (c.bits === 8) dv.setUint8(o, v);
      else if (c.bits === 16) dv.setUint16(o, v, little);
      else if (c.bits === 32) dv.setUint32(o, v, little);
      else if (c.bits === 64) dv.setBigUint64(o, BigInt(v), little);
      o += c.bits / 8;
    });
  }
  return buf;
}

function textOf(pairs, d) {
  const esc = (s) => String(s).split(d).join(d + d);
  return d + pairs.map(([k, v]) => esc(k) + d + esc(v) + d).join('');
}

/**
 * An FCS file: header, TEXT at 58, then DATA, then (optionally) a supplemental TEXT, then a CRC.
 * `opts.zeroHeader` puts 0 for the data offsets in the header (real ones in TEXT); `opts.endPlus` adds to
 * $ENDDATA (1 = the exclusive convention); `opts.stext` = { delim, pairs } for a supplemental TEXT.
 */
function buildFCS({ version = 'FCS3.1', delim = '|', pairs, data, zeroHeader = false, endPlus = 0, stext = null }) {
  const sBytes = stext ? enc.encode(textOf(stext.pairs, stext.delim)) : null;
  let begin = 0, end = 0, sb = 0, se = 0, text;
  for (let it = 0; it < 20; it++) {
    const all = pairs.concat([['$BEGINDATA', begin], ['$ENDDATA', end]], stext ? [['$BEGINSTEXT', sb], ['$ENDSTEXT', se]] : []);
    text = enc.encode(textOf(all, delim));
    const nb = 58 + text.length, ne = nb + data.length - 1 + endPlus;
    const nsb = sBytes ? nb + data.length : 0, nse = sBytes ? nsb + sBytes.length - 1 : 0;
    if (nb === begin && ne === end && nsb === sb && nse === se) break;
    begin = nb; end = ne; sb = nsb; se = nse;
  }
  const p8 = (v) => String(v).padStart(8, ' ');
  const head = version + '    ' + p8(58) + p8(58 + text.length - 1) + p8(zeroHeader ? 0 : begin) + p8(zeroHeader ? 0 : end) + p8(0) + p8(0);
  const out = new Uint8Array(58 + text.length + data.length + (sBytes ? sBytes.length : 0) + 8);
  out.set(enc.encode(head), 0);
  out.set(text, 58);
  out.set(data, 58 + text.length);
  if (sBytes) out.set(sBytes, 58 + text.length + data.length);
  out.set(enc.encode('00000000'), out.length - 8);
  return out;
}

function chanPairs(chans, { perType = false, range = {} } = {}) {
  const out = [];
  chans.forEach((c, i) => {
    const p = i + 1;
    out.push([`$P${p}N`, c.name], [`$P${p}B`, c.bits], [`$P${p}E`, '0,0'], [`$P${p}R`, range[p] || 262144]);
    if (c.label) out.push([`$P${p}S`, c.label]);
    if (perType) out.push([`$P${p}DATATYPE`, c.type]);
  });
  return out;
}

// ---------------------------------------------------------------- an independent reader

function ownRead(bytes) {
  const a = (s, e) => String.fromCharCode(...bytes.subarray(s, e));
  const version = a(0, 6);
  const tS = +a(10, 18).trim(), tE = +a(18, 26).trim();
  let dS = +a(26, 34).trim(), dE = +a(34, 42).trim();
  const seg = bytes.subarray(tS, tE + 1);
  const d = seg[0];
  const toks = [];
  let cur = [];
  for (let i = 1; i < seg.length; i++) {
    if (seg[i] === d && seg[i + 1] === d) { cur.push(d); i++; continue; }
    if (seg[i] === d) { toks.push(dec.decode(Uint8Array.from(cur))); cur = []; continue; }
    cur.push(seg[i]);
  }
  const kw = new Map();
  for (let i = 0; i + 1 < toks.length; i += 2) kw.set(toks[i].trim().toUpperCase(), toks[i + 1]);
  if (!dS) { dS = +kw.get('$BEGINDATA'); dE = +kw.get('$ENDDATA'); }
  const P = +kw.get('$PAR'), n = +kw.get('$TOT'), dt = kw.get('$DATATYPE').trim();
  const little = kw.get('$BYTEORD').trim().startsWith('1');
  const ch = [];
  for (let p = 1; p <= P; p++) ch.push({ type: (kw.get(`$P${p}DATATYPE`) || dt).trim(), bits: +kw.get(`$P${p}B`) });
  const W = ch.reduce((s, c) => s + c.bits / 8, 0);
  const dv = new DataView(bytes.buffer, bytes.byteOffset);
  const cols = ch.map(() => []);
  for (let i = 0; i < n; i++) {
    let o = dS + i * W;
    ch.forEach((c, p) => {
      let v;
      if (c.type === 'F') v = dv.getFloat32(o, little);
      else if (c.type === 'D') v = dv.getFloat64(o, little);
      else if (c.bits === 8) v = dv.getUint8(o);
      else if (c.bits === 16) v = dv.getUint16(o, little);
      else if (c.bits === 32) v = dv.getUint32(o, little);
      else v = dv.getBigUint64(o, little);
      cols[p].push(v);
      o += c.bits / 8;
    });
  }
  return { version, kw, n, cols, dataLen: dE - dS + 1, W };
}

// ---------------------------------------------------------------- one case

async function runCase(label, bytes, origValues, indices, folded = []) {   // folded: keywords from a supplemental TEXT
  console.log(`- ${label}`);
  const parsed = parseFCS(bytes, { applyGain: false });
  const L = analyseFCS(bytes, parsed.datasetIndex);
  ok(matchesKestrel(L, parsed) === '', `layout matches Kestrel (${matchesKestrel(L, parsed)})`);
  const file = new Blob([bytes]);
  const extra = { MARMOT_GATES: 'Singlets / Live', MARMOT_GATED_FROM: 'test.fcs', MARMOT_EVENTS_BEFORE_GATING: L.nEvents };
  const written = await writeGated(file, L, indices, extra);
  const check = await checkGated(written, file, L, indices, parsed, extra);
  ok(check === '', `checkGated passes (${check})`);
  // the independent reader: same values, same keywords apart from the rewritten ones
  const a = ownRead(bytes), b = ownRead(written);
  ok(b.version === a.version, `version kept (${b.version})`);
  ok(b.n === indices.length, `own reader finds ${b.n} events, expected ${indices.length}`);
  ok(b.dataLen === indices.length * a.W, 'own reader finds the data segment exactly n x row bytes long');
  let bad = 0;
  for (let p = 0; p < origValues.length; p++) {
    for (let k = 0; k < indices.length; k++) {
      const want = origValues[p][indices[k]], inOrig = a.cols[p][indices[k]], got = b.cols[p][k];
      if (!Object.is(got, inOrig)) bad++;                                  // the gated file holds the original file's value
      if (!Object.is(inOrig, want) && !Object.is(inOrig, Math.fround(want))) bad++;   // which is the value the file was built from
    }
  }
  ok(bad === 0, `own reader: kept values equal the originals (${bad} differ)`);
  const changed = new Set(REWRITTEN.concat(Object.keys(extra), folded));
  let kwBad = 0;
  for (const [K, v] of a.kw) if (!changed.has(K) && b.kw.get(K) !== v) kwBad++;
  for (const K of b.kw.keys()) if (!a.kw.has(K) && !changed.has(K)) kwBad++;
  ok(kwBad === 0, `own reader: every other keyword kept word for word (${kwBad} differ)`);
  ok(b.kw.get('MARMOT_GATES') === 'Singlets / Live', 'MARMOT_GATES written');
  // the check must bite: change one byte of one kept event and it has to fail
  const tampered = written.slice();
  const WL = analyseFCS(written);
  tampered[WL.dataStart + Math.floor(indices.length / 2) * WL.rowBytes + 1] ^= 0xff;
  const t = await checkGated(tampered, file, L, indices, parsed, extra);
  ok(t !== '', `a changed byte is caught (${t})`);
  return { written, parsed, L };
}

const N = 1000;
const subset = Array.from({ length: N }, (_, i) => i).filter((i) => (i * 7919) % 5 < 2);
const idx = Uint32Array.from(subset);
const rnd = (() => { let s = 12345; return () => ((s = (s * 1103515245 + 12345) >>> 0) / 4294967296); })();

// 1. plain single precision
{
  const chans = [{ name: 'FSC-A', type: 'F', bits: 32 }, { name: 'SSC-A', type: 'F', bits: 32 }, { name: 'B1-A', type: 'F', bits: 32, label: 'CD45' }, { name: 'Time', type: 'F', bits: 32 }];
  const vals = chans.map(() => Array.from({ length: N }, () => Math.fround((rnd() - 0.1) * 250000)));
  const bytes = buildFCS({ pairs: [['$PAR', 4], ['$TOT', N], ['$DATATYPE', 'F'], ['$BYTEORD', '1,2,3,4'], ['$MODE', 'L'], ['$NEXTDATA', 0], ['$SPILLOVER', '1,B1-A,1']].concat(chanPairs(chans)), data: packRows(chans, vals) });
  await runCase('single precision, FCS 3.1', bytes, vals, idx);
}

// 2. FCS 3.2, mixed $PnDATATYPE, a 32-bit integer channel above 2^24
{
  const chans = [{ name: 'FSC-A', type: 'F', bits: 32 }, { name: 'Count', type: 'I', bits: 32 }, { name: 'Fine', type: 'D', bits: 64 }, { name: 'Small', type: 'I', bits: 16 }, { name: 'B1-A', type: 'F', bits: 32 }];
  const vals = [
    Array.from({ length: N }, () => Math.fround(rnd() * 1e5)),
    Array.from({ length: N }, (_, i) => (i % 3 === 0 ? 4000000001 : 16777217 + i)),   // not representable in 32-bit decimals
    Array.from({ length: N }, () => rnd() * 1e6 + 1e-9),
    Array.from({ length: N }, () => Math.floor(rnd() * 65535)),
    Array.from({ length: N }, () => Math.fround(rnd() * 1e5)),
  ];
  const bytes = buildFCS({ version: 'FCS3.2', pairs: [['$PAR', 5], ['$TOT', N], ['$DATATYPE', 'F'], ['$BYTEORD', '1,2,3,4'], ['$NEXTDATA', 0]].concat(chanPairs(chans, { perType: true, range: { 2: 4294967296, 4: 65536 } })), data: packRows(chans, vals) });
  const r = await runCase('FCS 3.2, mixed $PnDATATYPE, 32-bit integers above 2^24', bytes, vals, idx);
  const own = ownRead(r.written);
  ok(own.cols[1].includes(4000000001), 'the value 4000000001 is in the gated file exactly');
  ok(!Array.from(r.parsed.columns[1]).includes(4000000001), '(Kestrel itself holds it rounded, as expected)');
}

// 3. double precision, big endian
{
  const chans = [{ name: 'FSC-A', type: 'D', bits: 64 }, { name: 'SSC-A', type: 'D', bits: 64 }, { name: 'B1-A', type: 'D', bits: 64 }];
  const vals = chans.map(() => Array.from({ length: N }, () => rnd() * 1e5 + Math.PI * 1e-7));
  const bytes = buildFCS({ version: 'FCS3.0', pairs: [['$PAR', 3], ['$TOT', N], ['$DATATYPE', 'D'], ['$BYTEORD', '4,3,2,1'], ['$MODE', 'L'], ['$NEXTDATA', 0]].concat(chanPairs(chans)), data: packRows(chans, vals, false) });
  await runCase('double precision, big endian, FCS 3.0', bytes, vals, idx);
}

// 4. the delimiter doubled inside values, and a delimiter other than |
{
  const chans = [{ name: 'FSC-A', type: 'F', bits: 32 }, { name: 'B1/A', type: 'F', bits: 32, label: 'CD4//CD8' }];
  const vals = chans.map(() => Array.from({ length: N }, () => Math.fround(rnd() * 1000)));
  const bytes = buildFCS({ delim: '/', pairs: [['$PAR', 2], ['$TOT', N], ['$DATATYPE', 'F'], ['$BYTEORD', '1,2,3,4'], ['$MODE', 'L'], ['$NEXTDATA', 0], ['$FIL', 'plate 1/well A1.fcs'], ['NOTE', 'mix 50/50, then wash']].concat(chanPairs(chans)), data: packRows(chans, vals) });
  const r = await runCase("delimiter '/' doubled inside values", bytes, vals, idx);
  ok(ownRead(r.written).kw.get('$FIL') === 'plate 1/well A1.fcs', 'a value with the delimiter in it reads back the same');
}

// 5. header data offsets 0, real ones in TEXT; $ENDDATA one past the end; a supplemental TEXT
{
  const chans = [{ name: 'FSC-A', type: 'F', bits: 32 }, { name: 'SSC-A', type: 'I', bits: 16 }];
  const vals = [Array.from({ length: N }, () => Math.fround(rnd() * 1000)), Array.from({ length: N }, () => Math.floor(rnd() * 1000))];
  const bytes = buildFCS({ zeroHeader: true, endPlus: 1, stext: { delim: '\\', pairs: [['EXTRA KEY', 'from the supplemental text'], ['$TOT', 999999]] },
    pairs: [['$PAR', 2], ['$TOT', N], ['$DATATYPE', 'F'], ['$BYTEORD', '1,2,3,4'], ['$MODE', 'L'], ['$NEXTDATA', 0], ['$BEGINANALYSIS', 0], ['$ENDANALYSIS', 0]].concat(chanPairs(chans, { perType: true })), data: packRows(chans, vals) });
  const r = await runCase('header offsets 0, $ENDDATA one past the end, supplemental TEXT folded in', bytes, vals, idx, ['EXTRA KEY']);
  const own = ownRead(r.written);
  ok(own.kw.get('EXTRA KEY') === 'from the supplemental text', 'a supplemental keyword is folded into the TEXT');
  ok(own.kw.get('$BEGINSTEXT') === '0' && own.kw.get('$ENDSTEXT') === '0', '$BEGINSTEXT / $ENDSTEXT set to 0');
}

// 6. files the byte copy must turn away
console.log('- files turned away');
{
  const chans = [{ name: 'FSC-A', type: 'F', bits: 32 }];
  const vals = [Array.from({ length: 10 }, () => 1)];
  const base = [['$PAR', 1], ['$DATATYPE', 'F'], ['$BYTEORD', '1,2,3,4'], ['$NEXTDATA', 0]];
  const refuse = (label, bytes) => {
    let msg = '';
    try { analyseFCS(bytes); } catch (e) { msg = e instanceof LayoutError ? e.message : `wrong error: ${e.message}`; }
    ok(msg && !msg.startsWith('wrong'), `${label} is refused (${msg || 'accepted'})`);
    if (msg) console.log(`  refused, ${label}: ${msg}`);
  };
  refuse('a data segment one event too long', buildFCS({ pairs: base.concat([['$TOT', 9], ['$MODE', 'L']], chanPairs(chans)), data: packRows(chans, vals) }));
  refuse('$MODE C', buildFCS({ pairs: base.concat([['$TOT', 10], ['$MODE', 'C']], chanPairs(chans)), data: packRows(chans, vals) }));
  const twelve = [['$P1N', 'X'], ['$P1B', 12], ['$P1R', 4096], ['$P1E', '0,0']];
  refuse('a 12-bit integer channel', buildFCS({ pairs: [['$PAR', 1], ['$DATATYPE', 'I'], ['$BYTEORD', '1,2'], ['$TOT', 10], ['$MODE', 'L']].concat(twelve), data: new Uint8Array(15) }));
}

// 7. through cyto.js, as the page uses it: addSample, gates, buildExport
console.log('- through cyto.js (addSample, buildExport)');
{
  const chans = [{ name: 'FSC-A', type: 'F', bits: 32 }, { name: 'FSC-H', type: 'F', bits: 32 }, { name: 'SSC-A', type: 'F', bits: 32 }, { name: 'Count', type: 'I', bits: 32 }, { name: 'B1-A', type: 'F', bits: 32, label: 'CD45' }];
  const vals = [0, 1, 2].map(() => Array.from({ length: N }, () => Math.fround(rnd() * 200000)));
  vals.push(Array.from({ length: N }, (_, i) => 4000000001 + i));
  vals.push(Array.from({ length: N }, () => Math.fround(rnd() * 100000)));
  const bytes = buildFCS({ version: 'FCS3.2', pairs: [['$PAR', 5], ['$TOT', N], ['$DATATYPE', 'F'], ['$BYTEORD', '1,2,3,4'], ['$NEXTDATA', 0]].concat(chanPairs(chans, { perType: true, range: { 4: 4294967296 } })), data: packRows(chans, vals) });
  const file = new File([bytes], 'cyto.fcs');
  const s = cyto.addSample('cyto.fcs', bytes.buffer.slice(0), file);
  ok(s.warnings.some((w) => w.includes('Count') && w.includes('exactly')), `a note names the rounded channel (${s.warnings.join(' | ')})`);
  cyto.startOrRefresh();
  ok(cyto.S.steps.length > 0, 'the default gates are set up');
  const files = await cyto.buildExport([]);
  const fcs = files.find((f) => f.body && !f.text);
  ok(fcs && fcs.check === '', `buildExport's check passes (${fcs && fcs.check})`);
  ok(fcs && fcs.body instanceof Uint8Array, 'the gated file is handed over as bytes');
  ok(files.some((f) => f.name === 'gates.json') && files.some((f) => f.name === 'gates.xml'), 'gates.json and gates.xml are still written');
  const kept = cyto.S.samples[0].pops[cyto.S.steps.length - 1];
  const own = ownRead(fcs.body);
  ok(own.n === kept.length, `the gated file holds the ${kept.length} events in the last gate`);
  ok(Array.from(kept).every((i, k) => own.cols[3][k] === 4000000001 + i), 'the 32-bit integer channel holds the original values');
  console.log(`  ${N} events, ${kept.length} kept by the default gates`);
  let refused = '';
  try { cyto.addSample('bad.fcs', buildFCS({ pairs: [['$PAR', 1], ['$DATATYPE', 'F'], ['$BYTEORD', '1,2,3,4'], ['$TOT', 9], ['$MODE', 'L'], ['$NEXTDATA', 0]].concat(chanPairs([chans[0]])), data: new Uint8Array(40) }).buffer, null); } catch (e) { refused = e.rejected ? e.message : ''; }
  ok(refused !== '', 'addSample turns away a file whose data length does not match $TOT');
  console.log(`  turned away: ${refused}`);
}

// 8. compensation: the values written, the matrix taken out, and what is refused
console.log('- compensation');
{
  const reset = () => { cyto.S.samples = []; cyto.S.steps = []; cyto.S.started = false; cyto.S.comp = { mode: 'off', own: null, ver: 0, stale: false }; };
  const N = 400, M = [[1, 0.2, 0], [-0.05, 1, 0.1], [0, 0.3, 1]];
  const chans = ['FSC-A', 'B1-A', 'B2-A', 'B3-A', 'Time'].map((name) => ({ name, type: 'F', bits: 32 }));
  const truth = [1, 2, 3].map((c) => Array.from({ length: N }, (_, i) => ((i * 37 * c) % 1000) * (c + 1)));
  const spilt = [0, 1, 2].map((j) => truth[0].map((_, i) => Math.fround(truth[0][i] * M[0][j] + truth[1][i] * M[1][j] + truth[2][i] * M[2][j])));
  const vals = [Array.from({ length: N }, (_, i) => 1000 + i), ...spilt, Array.from({ length: N }, (_, i) => i)];
  const spill = (names, m) => [names.length, ...names, ...m.flat()].join(',');
  const make = (little, extra) => buildFCS({ pairs: [['$PAR', 5], ['$TOT', N], ['$DATATYPE', 'F'], ['$BYTEORD', little ? '1,2,3,4' : '4,3,2,1'], ['$MODE', 'L'], ['$NEXTDATA', 0]].concat(extra, chanPairs(chans)), data: packRows(chans, vals, little) });
  const names = ['B1-A', 'B2-A', 'B3-A'];
  const load = (bytes, name = 'c.fcs') => { const f = new File([bytes], name); return cyto.addSample(name, bytes.buffer, f); };
  for (const little of [true, false]) {
    reset();
    load(make(little, [['$SPILLOVER', spill(names, M)], ['APPLY COMPENSATION', 'TRUE']]));
    cyto.startOrRefresh(); cyto.addGate();
    ok(cyto.compWaiting(), 'a file with a matrix is noticed');
    const plain = (await cyto.buildExport([])).find((f) => /fcs$/.test(f.name));
    ok(plain.check === '' && parseFCS(plain.body).spillover, 'switched off, the file is copied with its matrix');
    const state = (() => { cyto.setCompMode('file'); cyto.settleComp(); return cyto.saveState(); })();
    const out = (await cyto.buildExport([])).find((f) => /fcs$/.test(f.name));
    ok(out.check === '', `the check passes (${out.check})`);
    const back = parseFCS(out.body, { applyGain: false }), kept = cyto.S.samples[0].pops[0];
    ok(back.nEvents === kept.length && kept.length > 0, 'the kept events are there');
    let worst = 0;
    for (let c = 0; c < 3; c++) kept.forEach((e, k) => { worst = Math.max(worst, Math.abs(back.columns[c + 1][k] - truth[c][e])); });
    ok(worst < 0.01, `the spill is taken out (off by ${worst})`);
    ok(Array.from(kept).every((e, k) => back.columns[0][k] === vals[0][e] && back.columns[4][k] === vals[4][e]), 'the other channels are untouched');
    ok(!back.spillover && !Object.keys(back.keywords).some((k) => /SPILL/i.test(k)), 'the matrix cannot be applied a second time');
    ok(String(back.keywords.MARMOT_COMPENSATION).startsWith('3,B1-A') && back.keywords['APPLY COMPENSATION'] === 'FALSE', 'the matrix used is written down');
    load(out.body, 'again.fcs');
    ok(cyto.compBlocks().own.includes('already compensated'), 'a compensated file is not compensated again');
    reset();
    load(make(little, [['$SPILLOVER', spill(names, M)], ['APPLY COMPENSATION', 'TRUE']]));
    cyto.restoreState(state); cyto.startOrRefresh();
    const twice = (await cyto.buildExport([])).find((f) => /fcs$/.test(f.name));
    ok(Buffer.compare(Buffer.from(twice.body), Buffer.from(out.body)) === 0, 'coming back later gives the same file');
  }
  const why = (extra) => { reset(); load(make(true, extra)); cyto.startOrRefresh(); return cyto.compBlocks(); };
  ok(/no channel called/.test(why([['$SPILLOVER', spill(['B1-A', 'X-A'], [[1, 0.1], [0, 1]])]]).file), 'a matrix for other channels is refused');
  ok(/unmixing matrix/.test(why([['SPILL', spill(names, M)], ['BDSPECTRAL UNMIXED', 'x']]).file), 'an unmixing matrix is refused');
  ok(/diagonal/.test(why([['$SPILLOVER', spill(['B1-A', 'B2-A'], [[0.5, 0.1], [0, 1]])]]).file), 'a matrix without 100% on its diagonal is refused');
  const bare = why([]);
  ok(/carries no/.test(bare.file) && bare.own === '', 'without a matrix you can still make your own');
  cyto.addGate(); cyto.editSpill('B1-A', 'B2-A', 0.2, cyto.S.samples[0]);
  let err = ''; try { cyto.editSpill('B2-A', 'B1-A', 5, cyto.S.samples[0]); } catch (e) { err = e.message; }
  ok(/singular/.test(err) && cyto.S.comp.own.matrix[1][0] === 0, 'an impossible matrix is refused and the last one kept');
  reset();
}

console.log(failures ? `\n${failures} FAILED` : '\nAll byte-copy tests passed.');
process.exit(failures ? 1 : 0);
