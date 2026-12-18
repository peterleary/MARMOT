// The screen: buttons, tables, the plots and the mouse. What is in or out of a gate is decided in
// cyto.js by Kestrel; this file only asks and shows.

import { polygonToScale } from './vendor/kestrel/src/core/gates.js';
import { vertexFromScale, translateGeometry, pointInPolygon, distToSegment } from './vendor/kestrel/src/core/gate-geometry.js';
import { S, addSample, startOrRefresh, commitGate, redoGate, addGate, removeGate, kept, parentPop, parentVer, scaled, tf, chanLabel, insideGate, copyPoly, buildExport, saveState, restoreState, matrixOf, compBlocks, matricesDiffer, compWaiting, compInWords, setCompMode, editSpill, resetOwn, settleComp, pairView, madeOf, chan, setAxis, axisOf, roomFor, gateTf, drawnHere, gateInView, shareGate, shareWithNew, samePoly, markers } from './cyto.js';
import { past, canUndo, canRedo, startHistory, note as noteChange, goTo } from './history.js';
import { draw, frame, mapper, clearPlotCache, GLOW } from './plot.js';

const LIVE_COUNT_MAX = 200000;   // above this many cells the percentage waits for you to let go of the mouse

let curStep = 0, cur = 0, view = 'gate';
let drag = null, drawing = null;   // drawing: the corners clicked so far for a gate drawn from scratch
let spare = null;   // the place on the gate's edge the mouse is at, where a new corner is on offer
let exported = null;
let peek = null;   // { x, y }: another pair of channels on show, while the gate stays on its own
const unread = new Set();   // names of files that could not be read, or cannot be gated here
const turnedAway = new Map();   // file name -> why it cannot be gated here, shown with the other notes about the files

const $ = (id) => document.getElementById(id);
const esc = (t) => String(t).replace(/[&<>"]/g, (c) => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' }[c]));
const num = (n) => n.toLocaleString('en-GB');
const pct = (a, b) => (b ? (100 * a / b).toFixed(1) + '%' : '–');
const c01 = (v) => (v > 0 ? (v < 1 ? v : 1) : 0);
const safe = (fn, where) => (...args) => {
  try {
    const r = fn(...args);
    if (r && typeof r.catch === 'function') r.catch((e) => window.showError(e, where));
    return r;
  } catch (e) { window.showError(e, where); }
};
const big = $('big');

/** The gate on screen, with the pair of channels in view: its own, or the one you are looking at meanwhile. */
const inView = () => (peek ? { ...S.steps[curStep], ...peek } : S.steps[curStep]);

// ---------------------------------------------------------------- drawing a plot

let third = '';   // the channel that gives the cells their colour; none: how crowded it is
let glowOf = { key: '' };
/** Which values of that channel are dimmest and brightest: zero (or the lowest 1%) and the highest 1% of all samples' cells, so a colour means the same in each. */
function glow() {
  const key = [third, tf(third).key, ...S.samples.map((s) => `${s.id}:${madeOf(s, third)}`)].join('|');
  if (glowOf.key === key) return glowOf;
  const some = [];
  for (const s of S.samples) {
    const v = scaled(s, third), step = Math.max(1, Math.floor(s.root.length / 5000));
    for (let i = 0; i < s.root.length; i += step) { const q = v[s.root[i]]; if (Number.isFinite(q)) some.push(c01(q)); }
  }
  some.sort((a, b) => a - b);
  // dim starts at zero, not in the noise below it, or cells negative for the marker would look half bright
  const lo = Math.max(some[Math.floor(0.01 * some.length)] || 0, c01(tf(third).scale(0))), hi = some[Math.floor(0.99 * some.length)] || 1;
  return (glowOf = { key, lo, hi: Math.max(hi, lo + 0.05) });
}

function plotData(si, big_) {
  const s = S.samples[si], st = inView();
  const tx = tf(st.x), ty = tf(st.y);
  const g = third && glow();
  return {
    third: g && { v: scaled(s, third), lo: g.lo, hi: g.hi },
    big: big_, key: `${g ? g.key : ''}|${si}|${st.id}|${st.x}|${st.y}|${tx.key}|${ty.key}|${parentVer(s, curStep)}|${madeOf(s, st.x)}|${madeOf(s, st.y)}`,
    sx: scaled(s, st.x), sy: scaled(s, st.y), idx: parentPop(s, curStep), tx, ty,
  };
}

function drawBig(livePct) {
  const s = S.samples[cur], st = S.steps[curStep], d = plotData(cur, true);
  if (drawing) { d.sketch = drawing; return draw(big, d); }
  if (peek) return draw(big, d);   // only the cells: the gate belongs to another pair
  ({ corners: d.poly, outline: d.outline } = gateInView(s.gate[st.id], st, gateTf(s, st)));
  if (s.moved[st.id] || drag) d.sug = gateInView(s.sug[st.id], st, gateTf({ on: {} }, st)).outline;
  const k = kept(s, curStep);
  if (!drag) d.spare = spare;
  d.label = `${st.name}  ${livePct === undefined ? pct(k.after, k.before) : livePct}`;
  draw(big, d);
}

// ---------------------------------------------------------------- the page

function stopDrawing() {
  drawing = null;
  $('drawNew').textContent = 'Draw my own gate';
  big.style.cursor = 'default';
}

/**
 * Names short enough to read at a glance: what every file's name starts and ends with is left off, up to
 * a space or a mark, so no word is cut in two. The full name stays in the tooltip.
 */
let shorts = [];
function shortNames(names) {
  if (names.length < 2) return names.slice();
  const ends = (list) => {   // how much of the start all names share, back to the last space or mark
    let n = 0;
    while (list.every((t) => n < t.length && t[n] === list[0][n])) n++;
    while (n > 0 && !/[\s_.-]/.test(list[0][n - 1])) n--;
    return n;
  };
  const a = ends(names), rest = names.map((t) => t.slice(a));
  const b = ends(rest.map((t) => Array.from(t).reverse().join('')));
  const out = rest.map((t) => t.slice(0, t.length - b));
  return out.every((t) => t.trim()) && new Set(out).size === new Set(names).size ? out : names.slice();
}
const shortOf = (s) => shorts[S.samples.indexOf(s)] || s.stem;

function render() {
  if (drawing) stopDrawing();
  drag = null;
  spare = null;
  noteChange((id) => { const s = S.samples.find((t) => t.id === id); return s ? shortOf(s) : ''; });
  if ($('box').open) return renderComp();   // the page underneath catches up when the matrix is closed
  settleComp();
  const n = S.samples.length;
  $('status').textContent = n ? `${num(n)} ${n === 1 ? 'file' : 'files'}, ${num(S.samples.reduce((t, s) => t + s.N, 0))} events` : 'No FCS files yet. Drop some anywhere on the page.';
  const notes = Array.from(turnedAway.values()).concat(S.compNote || []), quiet = S.setupNotes.concat(S.notes);   // what needs doing, and what is good to know
  $('fileNotes').hidden = !quiet.length;
  $('fileNotes').firstElementChild.textContent = `${quiet.length} ${quiet.length === 1 ? 'note' : 'notes'} about your files`;
  $('fileNotes').lastElementChild.innerHTML = quiet.map((t) => `<li>${esc(t)}</li>`).join('');
  $('loadNotes').hidden = !notes.length;
  $('loadNotes').innerHTML = notes.length ? `<ul>${notes.map((t) => `<li>${esc(t)}</li>`).join('')}</ul>` : '';
  shorts = shortNames(S.samples.map((s) => s.stem));
  if (third && !chan(third)) third = '';   // files added since may not have it
  if (curStep >= S.steps.length) curStep = Math.max(0, S.steps.length - 1);
  if (cur >= n) cur = Math.max(0, n - 1);
  const none = !n || !S.steps.length;
  if (none && view === 'summary') view = 'gate';
  $('steps').innerHTML = !n ? '' : S.steps.map((st, i) => `<button data-i="${i}" aria-pressed="${view === 'gate' && i === curStep}">${i + 1}. ${esc(st.name)}</button>`).join('<i></i>')
    + '<button class="add" data-add="1" title="Add another gate after the last one">+ Add a gate</button>';
  $('dock').hidden = none || view !== 'gate';
  renderUndo();
  $('dock').innerHTML = `Compensation${compInWords() ? ' on' : compWaiting() ? '<span class="dot" title="Your files carry a matrix that is not applied"></span>' : ''}`;
  $('work').classList.toggle('beside', dock);
  $('spill').hidden = !dock;
  $('review').hidden = none || view === 'summary';
  $('export').hidden = none || view !== 'summary';
  $('empty').hidden = !none;
  $('emptyTxt').textContent = !n ? 'Nothing to gate yet.' : 'No gates yet. Press "+ Add a gate" to start your cascade.';
  $('work').hidden = none || view !== 'gate';
  $('summary').hidden = none || view !== 'summary';
  if (none) return;
  if (view === 'summary') return renderSummary();

  const st = S.steps[curStep], s = S.samples[cur], k = kept(s, curStep), parent = curStep ? S.steps[curStep - 1].name : 'All events';
  const opts = (sel) => S.channels.map((c) => `<option value="${esc(c.name)}"${c.name === sel ? ' selected' : ''}>${esc(chanLabel(c.name))}</option>`).join('');
  $('gname').value = st.name;
  $('gx').innerHTML = opts(inView().x);
  $('gy').innerHTML = opts(inView().y);
  $('gc').innerHTML = `<option value="">How crowded it is</option>${opts(third)}`;
  $('glow').hidden = !third;
  renderAxis();
  $('flip').hidden = st.kind !== 'gap' && st.kind !== 'live';
  $('title').textContent = `in ${shortOf(s)}`;
  $('title').title = s.name;
  $('keptPct').textContent = pct(k.after, k.before);
  $('keptTxt').textContent = `of ${parent}, ${num(k.after)} of ${num(k.before)}`;
  $('dock').setAttribute('aria-pressed', String(dock));
  const note = $('note'), msg = s.flag[st.id];
  if (msg && !s.moved[st.id]) { note.className = 'note warn'; note.textContent = msg; } else {
    note.className = 'note ok';
    note.textContent = s.moved[st.id] ? "You drew this gate yourself. The marmots' suggestion is the dotted outline."
      : st.kind === 'line' ? 'Single cells lie along a line. Twice the area, twice the height. Doublets fall below it. The marmots drew the gate along that line.'
      : st.kind === 'cells' ? 'The marmots drew round the main cloud of cells and left the debris in the corner out.'
      : st.kind === 'live' && (st.side === 'auto' || st.side === 'dim') ? "The marmots put the gate's edge where the dim, living cells run out, before the bright dead ones begin."
      : st.kind === 'live' ? "The marmots put the gate's edge where the dim, living cells run out. This gate keeps the bright side."
      : "The marmots put the gate's edge in the gap between the two clouds of this sample.";
  }
  $('toAll').setAttribute('aria-pressed', String(S.everyone));
  const apart = S.everyone && !peek ? S.samples.filter((t) => t !== s && t.moved[st.id] && !samePoly(t.gate[st.id], s.gate[st.id])) : [];
  if (apart.length) {
    note.className = 'note warn';
    note.textContent = `${apart.length === 1 ? `${shortOf(apart[0])} has` : `${apart.length} other samples have`} a gate of ${apart.length === 1 ? 'its' : 'their'} own here. With "Apply to every sample" on, your next change replaces ${apart.length === 1 ? 'it' : 'them'}.`;
  }
  for (const id of ['reset', 'flip']) $(id).disabled = !!peek;
  if (peek) {
    $('keptPct').textContent = num(k.before);
    $('keptTxt').textContent = `cells from ${parent}`;
    note.className = 'note ok peek';
    note.innerHTML = `<span>Just looking. ${esc(st.name)} stays on ${esc(shortChan(st.x))} and ${esc(shortChan(st.y))}, unless you draw a gate here.</span><button data-peek="use">Use this pair</button><button data-peek="back">Back to my gate</button>`;
  }
  drawBig();
  const scrolled = [$('minis').scrollTop, $('minis').scrollLeft];
  $('minis').innerHTML = S.samples.map((t, i) => {
    const q = kept(t, curStep);
    return `<button class="mini${i === cur ? ' sel' : ''}" data-i="${i}" title="${esc(t.name)}" aria-pressed="${i === cur}"><canvas></canvas><span class="mh"><b>${esc(shorts[i])}</b>${t.moved[st.id] ? '<i class="dot mine" title="You changed it"></i>' : t.flag[st.id] ? '<i class="dot" title="Please look"></i>' : ''}<span>${peek ? '' : pct(q.after, q.before)}</span></span></button>`;
  }).join('');
  [$('minis').scrollTop, $('minis').scrollLeft] = scrolled;
  document.querySelectorAll('#minis canvas').forEach((cv, i) => {
    const d = plotData(i, false), t = S.samples[i];
    if (!peek) ({ corners: d.poly, outline: d.outline } = gateInView(t.gate[st.id], st, gateTf(t, st)));
    draw(cv, d);
  });
  if (dock) renderSpill();
}

/** The button, and the list while it is open: the latest change on top, and where you are marked. */
function renderUndo() {
  const { list, at } = past(), box = $('undoList');
  $('undoBox').hidden = list.length < 2;
  if (list.length < 2) showUndo(false);
  $('undo').disabled = !canUndo();
  $('undo').title = canUndo() ? `Undo: ${list[at].says}` : 'Nothing left to undo';
  if (!box.hidden) box.innerHTML = list.map((h, i) => `<button data-i="${i}" class="${i > at ? 'ahead' : ''}" aria-pressed="${i === at}">${esc(h.says)}</button>`).reverse().join('');
}
function showUndo(open) {
  $('undoList').hidden = !open;
  $('undoMore').setAttribute('aria-expanded', String(open));
}

function renderSummary() {
  const steps = S.steps, T = new Array(steps.length + 1).fill(0), last = steps[steps.length - 1];
  $('sumHeadRow').innerHTML = '<th>Sample</th><th class="r">Events</th>' + steps.map((st) => `<th class="r">${esc(st.name)}</th>`).join('') + '<th class="r">Kept</th><th></th>';
  const shares = S.samples.map((s) => (s.N ? kept(s, steps.length - 1).after / s.N : 0));
  const most = Math.max(...shares) || 1, usual = shares.slice().sort((a, b) => a - b)[shares.length >> 1];
  $('sumBody').innerHTML = S.samples.map((s) => {
    const q = steps.map((st, i) => kept(s, i)), fin = q[q.length - 1].after, share = s.N ? fin / s.N : 0;
    T[0] += s.N;
    q.forEach((v, i) => { T[i + 1] += v.after; });
    return `<tr><td title="${esc(s.name)}">${esc(shortOf(s))}</td><td class="r">${num(s.N)}</td>`
      + q.map((v, i) => `<td class="r">${s.flag[steps[i].id] && !s.moved[steps[i].id] ? '<i class="dot" title="The marmots were unsure of this gate"></i>' : ''}${pct(v.after, v.before)}</td>`).join('')
      + `<td class="r"><b>${num(fin)}</b> (${pct(fin, s.N)})</td><td><div class="bar"><i style="width:${100 * share / most}%"></i></div></td></tr>`;
  }).join('');
  const F = T[T.length - 1];
  $('sumFoot').innerHTML = `<td>All samples</td><td class="r">${num(T[0])}</td>` + steps.map((st, i) => `<td class="r">${pct(T[i + 1], T[i])}</td>`).join('') + `<td class="r">${num(F)} (${pct(F, T[0])})</td><td></td>`;
  $('sumHead').innerHTML = `<b>${num(F)}</b> cells (${esc(last.name)}) go on to MARMOT${compInWords() ? ', compensated' : ''}`;
  const lines = [], some = (list) => (list.length > 4 ? `${list.slice(0, 3).join(', ')} and ${list.length - 3} more` : list.join(', '));
  if (compWaiting()) lines.push('<b>Compensation.</b> Your files carry a compensation matrix that is not applied. <button class="lnk" data-comp="1">Show me</button>');
  steps.forEach((st, i) => {
    const who = S.samples.filter((s) => s.flag[st.id] && !s.moved[st.id]).map(shortOf);
    if (who.length) lines.push(`<b>${esc(st.name)}.</b> The marmots were unsure of this gate in ${who.length === S.samples.length ? (who.length === 1 ? 'this sample' : 'every sample') : esc(some(who))}. A look is enough, you don't have to move it. <button class="lnk" data-i="${i}">Show me</button>`);
  });
  const empty = S.samples.filter((s, i) => !shares[i]).map(shortOf), low = S.samples.filter((s, i) => shares[i] && shares[i] < usual / 2).map(shortOf);
  if (empty.length) lines.push(`<b>No cells left.</b> Nothing is inside the last gate in ${esc(some(empty))}, so ${empty.length === 1 ? 'it goes' : 'they go'} no further.`);
  if (low.length) lines.push(`<b>Fewer cells than the others.</b> ${esc(some(low))} ${low.length === 1 ? 'keeps' : 'keep'} less than half the usual share of cells (${pct(usual, 1)}). Worth knowing before comparing conditions.`);
  $('sumWarn').hidden = !lines.length;
  $('sumWarn').innerHTML = lines.map((t) => `<p>${t}</p>`).join('');
  const r = $('result');
  r.hidden = !exported;
  if (exported) r.innerHTML = exported;
}

// ---------------------------------------------------------------- compensation

let pair = null;   // { from, into }: the square of the matrix on show
let dock = false, listed = '', showAll = false;   // dock: the list of spills stays beside the gates
const shortChan = (name) => { const c = chan(name); return (c && c.label) || name; };
const per = (v) => { const t = Math.round(v * 1e4) / 100; return Object.is(t, -0) ? 0 : t; };

function renderModes(why) {
  for (const b of document.querySelectorAll('[data-mode]')) {
    const k = b.dataset.mode;
    b.setAttribute('aria-pressed', String(k === S.comp.mode));
    b.disabled = k !== 'off' && !!why[k];
    b.title = why[k] || '';
  }
  for (const b of document.querySelectorAll('[data-undo]')) b.hidden = !S.comp.own;
}

function renderComp() {
  const s = S.samples[cur], mode = S.comp.mode, why = compBlocks(), m = matrixOf(s);
  renderModes(why);
  $('cWhich').textContent = mode === 'own' ? 'one matrix for every sample' : m ? `the matrix in ${shortOf(s)}` : '';
  $('cSay').textContent = why.own && why.file ? `${why.file} The marmots leave the values as they are.`
    : mode === 'own' ? 'Your own matrix is applied to every sample. Your original files are not changed.'
    : mode === 'file' ? `The matrix saved in each file is applied to that file.${matricesDiffer() ? ' The files do not all carry the same one, so each sample gets its own.' : ''}`
    : why.file ? `${why.file} Nothing is applied. You can still make a matrix of your own.`
    : 'Your files carry a matrix, and nothing has applied it yet. Compare the two plots for a few pairs, then choose. If you change a number, your matrix is used for every sample.';
  const has = !!m && m.names.length > 1;
  $('matrix').parentElement.hidden = !has;
  $('comp').lastElementChild.hidden = !has;
  $('comp').classList.toggle('bare', !has);
  if (!has) return;

  const names = m.names, at = (n) => names.indexOf(n);
  if (!pair || at(pair.from) < 0 || at(pair.into) < 0 || pair.from === pair.into) {   // start at the biggest spill
    let best = -1;
    m.matrix.forEach((r, i) => r.forEach((v, j) => { if (i !== j && Math.abs(v) > best) { best = Math.abs(v); pair = { from: names[i], into: names[j] }; } }));
  }
  const f = at(pair.from), t = at(pair.into);
  const { on, off } = fitMatrix(m, f, t);   // the colours on show, counted along the matrix
  $('matrix').innerHTML = `<colgroup><col>${on.map(() => '<col>').join('')}</colgroup><thead><tr><th></th>${on.map((j) => `<th class="${j === t ? 'on' : ''}" title="${esc(chanLabel(names[j]))}"><span>${esc(shortChan(names[j]))}</span></th>`).join('')}</tr></thead><tbody>`
    + on.map((i) => `<tr><th class="${i === f ? 'on' : ''}" title="${esc(chanLabel(names[i]))}">${esc(shortChan(names[i]))}</th>${on.map((j) => { const v = m.matrix[i][j]; return i === j ? '<td class="me"></td>'
      : `<td data-f="${i}" data-t="${j}" class="${i === f && j === t ? 'sel' : ''}${Math.abs(v) >= 0.0995 ? ' long' : ''}" style="${tint(v)}" title="${esc(`${shortChan(names[i])} into ${shortChan(names[j])}, ${per(v)}%`)}">${v ? per(v).toFixed(1).replace('-', '−') : ''}</td>`; }).join('')}</tr>`).join('') + '</tbody>';
  $('cHidden').hidden = !off && !showAll;
  $('cHidden').textContent = showAll ? 'Hide the colours without spill' : `Show all ${names.length} colours`;
  const opts = (sel) => names.map((n) => `<option value="${esc(n)}"${n === sel ? ' selected' : ''} title="${esc(chanLabel(n))}">${esc(shortChan(n))}</option>`).join('');
  $('cFrom').innerHTML = opts(pair.from);
  $('cInto').innerHTML = opts(pair.into);
  $('cWho').innerHTML = S.samples.map((x, i) => `<option value="${i}"${i === cur ? ' selected' : ''}>${esc(shortOf(x))}</option>`).join('');
  $('cVal').value = per(m.matrix[f][t]);
  $('cVal').disabled = !!compBlocks().own;
  $('cAfterCap').textContent = mode === 'off' ? 'Compensated, if you apply the matrix' : 'Compensated';
  const v = pairView(s, pair.from, pair.into);
  for (const [id, d] of [['cBefore', v.before], ['cAfter', v.after]]) {
    draw($(id), { big: true, key: `${id}|${cur}|${s.name}|${pair.from}|${pair.into}|${v.tx.key}|${v.ty.key}|${id === 'cAfter' ? madeOf(s, pair.from, true) + madeOf(s, pair.into, true) : ''}`, sx: d[0], sy: d[1], idx: s.root, tx: v.tx, ty: v.ty });
  }
  $('cNote').className = 'note ok';
  $('cNote').textContent = `${shortChan(pair.from)} runs across, ${shortChan(pair.into)} up. When the number is right, cells bright for ${shortChan(pair.from)} alone sit level with the dim ones. If they climb to the right there is spill left, and if they dip too much was taken away.`;
}

const tint = (v) => (v ? `background:rgba(${v > 0 ? '192,98,43' : '46,125,121'},${(0.08 + 0.47 * Math.sqrt(Math.min(1, Math.abs(v) / 0.1))).toFixed(3)})` : '');

/**
 * The whole matrix in view, every number in its square. The squares are as big as the window allows, the plots
 * sit beside it if there is room and below it if not. If a big panel still does not fit, the colours that
 * neither spill nor are spilt into are left out, and a button brings them back.
 */
function fitMatrix(m, f, t) {
  const SQ = 24, NAMES = 78, page = $('comp'), W = page.clientWidth, EDGE = 34;
  let on = m.names.map((_, i) => i);
  const need = (n) => NAMES + SQ * n + EDGE;
  if (need(on.length) > W - 16 && !showAll) on = on.filter((i) => i === f || i === t || m.matrix.some((r, k) => k !== i && (r[i] || m.matrix[i][k])));
  const n = on.length, beside = W - need(n) - 14 >= 340;
  page.classList.toggle('below', !beside);
  const w = Math.min(38, Math.max(SQ, ((beside ? Math.min(W * 0.66, W - 354) : W - 16) - NAMES - EDGE) / n));
  page.style.gridTemplateColumns = beside ? `${Math.max(420, NAMES + w * n + EDGE)}px minmax(0, 1fr)` : '';
  const tbl = $('matrix'), top = 70, H = beside ? tbl.parentElement.clientHeight : window.innerHeight - 200;   // 200: what stands above it
  tbl.style.width = `${NAMES + w * n}px`;
  tbl.style.setProperty('--w', `${w}px`);
  tbl.style.setProperty('--names', `${NAMES}px`);
  tbl.style.setProperty('--top', `${top}px`);
  tbl.style.setProperty('--h', `${Math.min(24, Math.max(14, (H - top - 2) / n))}px`);
  return { on, off: m.names.length - n };
}

// The list beside a gate: what spills into its two channels, biggest first, each number there to be changed
function renderSpill(again = false) {
  const s = S.samples[cur], st = inView(), m = matrixOf(s), why = compBlocks();
  renderModes(why);
  const key = [st.x, st.y, cur, S.comp.mode, S.comp.own ? 1 : 0].join('|');
  if (key === listed && !again) return;   // the rows keep their places while you work on them
  listed = key;
  if (!m) { $('spillList').innerHTML = `<p class="caveat">${esc(why.own ? `${why.own} The marmots leave the values as they are.` : `${why.file} You can still make a matrix of your own.`)}</p>`; return; }
  if (!m.names.includes(st.x) && !m.names.includes(st.y)) { $('spillList').innerHTML = '<p class="caveat">This gate is not drawn on a colour, so compensation does not change it. Pick a gate on a marker to see what spills into it.</p>'; return; }
  $('spillList').innerHTML = [st.x, st.y].map((ch) => {
    const t = m.names.indexOf(ch);
    if (t < 0) return `<h3>${esc(shortChan(ch))}</h3><p class="caveat">Not in the matrix, so nothing is taken out of it.</p>`;
    const rows = m.names.map((n, i) => ({ n, i, v: m.matrix[i][t] })).filter((r) => r.i !== t);
    const put = rows.filter((r) => r.v).sort((a, b) => Math.abs(b.v) - Math.abs(a.v)), rest = rows.filter((r) => !r.v);
    return `<h3>Into ${esc(shortChan(ch))}</h3>${put.map((r) => spillRow(r.n, ch, r.v)).join('')}${put.length ? '' : '<p class="caveat">Nothing yet.</p>'}`
      + (why.own ? '' : `<select class="more" data-into="${esc(ch)}" aria-label="Add a colour that spills into ${esc(shortChan(ch))}"><option value="">+ Add a colour</option>${rest.map((r) => `<option value="${esc(r.n)}">${esc(shortChan(r.n))}</option>`).join('')}</select>`);
  }).join('');
}
const spillRow = (from, into, v) => `<label class="srow"><span title="${esc(chanLabel(from))}">${esc(shortChan(from))}</span><input type="number" step="0.1" value="${per(v)}" data-from="${esc(from)}" data-into="${esc(into)}" style="${tint(v)}"${compBlocks().own ? ' disabled' : ''}>%</label>`;

/** A number was typed: put it in the matrix. Returns what is wrong with it, or ''. */
function takeSpill(from, into, v) {
  if (!Number.isFinite(v)) return 'That is not a number, so the matrix is as it was.';
  try { editSpill(from, into, v / 100, S.samples[cur]); } catch (err) { return 'With that number the matrix can no longer be worked out, so it is as it was.'; }
  exported = null;
  listed = [inView()?.x, inView()?.y, cur, 'own', 1].join('|');
  return '';
}

const compDo = (fn, where) => safe((e) => { exported = null; fn(e); render(); }, where);
document.querySelectorAll('[data-mode], [data-undo]').forEach((el) => el.addEventListener('click', compDo((e) => {
  const b = e.target.closest('button');
  if (b && b.dataset.mode) setCompMode(b.dataset.mode, S.samples[cur]);
  else if (b && b.dataset.undo) { resetOwn(); listed = ''; }
}, 'changing the compensation')));
$('cHidden').addEventListener('click', safe(() => { showAll = !showAll; render(); }, 'showing every colour'));
$('matrix').addEventListener('click', compDo((e) => { const c = e.target.closest('td[data-f]'), m = matrixOf(S.samples[cur]); if (c) pair = { from: m.names[+c.dataset.f], into: m.names[+c.dataset.t] }; }, 'choosing a pair'));
for (const [id, k, o] of [['cFrom', 'from', 'into'], ['cInto', 'into', 'from']]) {
  $(id).addEventListener('change', compDo((e) => { const was = pair[k]; pair[k] = e.target.value; if (pair[o] === pair[k]) pair[o] = was; }, 'choosing a pair'));
}
$('cWho').addEventListener('change', compDo((e) => { cur = +e.target.value; }, 'choosing a sample'));
// The plots and the gates follow while you type or hold an arrow key, at most once per repaint
let queued = 0;
const live = (el, where, from, into) => {
  el.addEventListener('input', safe((e) => {
    const box = e.target;
    if (queued || box.type !== 'number') return;
    queued = setTimeout(safe(() => {
      queued = 0;
      if (!Number.isFinite(box.valueAsNumber) || takeSpill(from(box), into(box), box.valueAsNumber)) return;   // the note comes when you are done typing
      const typed = box.value;
      render();
      if (box.value !== typed) box.value = typed;   // "1." on its way to "1.5"
    }, 'following the matrix'), 30);
  }, 'changing the matrix'));
  el.addEventListener('change', safe((e) => {
    const box = e.target;
    if (box.type !== 'number') return;
    clearTimeout(queued);
    queued = 0;
    const bad = takeSpill(from(box), into(box), box.valueAsNumber), m = matrixOf(S.samples[cur]);
    render();
    if (m) { const v = m.matrix[m.names.indexOf(from(box))][m.names.indexOf(into(box))]; box.value = per(v); if (box.dataset.from) box.style.cssText = tint(v); }
    $(where).hidden = !bad;
    $(where).textContent = bad;
  }, 'changing the matrix'));
};
live($('cVal'), 'cBad', () => pair.from, () => pair.into);
live($('spillList'), 'spillBad', (b) => b.dataset.from, (b) => b.dataset.into);
$('spillList').addEventListener('change', safe((e) => {   // another colour for the list, to be given its number
  const p = e.target;
  if (!p.classList.contains('more') || !p.value) return;
  p.insertAdjacentHTML('beforebegin', spillRow(p.value, p.dataset.into, 0));
  p.querySelector(`option[value="${CSS.escape(p.value)}"]`).remove();
  p.value = '';
  p.previousElementSibling.querySelector('input').select();
}, 'adding a colour'));
/** The whole matrix opens over the page, and closing it leaves you where you were. */
function openBox() { $('box').showModal(); renderComp(); }
$('boxDone').addEventListener('click', () => $('box').close());
$('box').addEventListener('close', safe(() => { listed = ''; render(); }, 'closing the matrix'));
$('undock').addEventListener('click', safe(() => { dock = false; render(); }, 'closing the list'));
$('spillAll').addEventListener('click', safe(() => { const m = matrixOf(S.samples[cur]), st = inView(); if (m && m.names.includes(st.x) && m.names.includes(st.y)) pair = { from: st.x, into: st.y }; openBox(); }, 'showing the matrix'));
$('dock').addEventListener('click', safe(() => { if (drawing) stopDrawing(); dock = !dock; listed = ''; render(); }, 'showing the spills'));

// ---------------------------------------------------------------- the axes

let axis = '';   // 'x' or 'y' while its box is open
const AXIS_HI = (a) => Math.log10(Math.max(a.max, a.auto.T || a.auto.max, 1000) * 1.2);
const AXIS_LO = (a) => Math.min(AXIS_HI(a) - 1, a.spec.type === 'logicle' ? 2 : AXIS_HI(a) - 4);

function renderAxis() {
  const st = inView(), box = $('axbox');
  const can = (ch) => !!chan(ch) && chan(ch).kind !== 'mass';
  for (const b of document.querySelectorAll('.ax')) { b.hidden = !st || !can(st[b.dataset.ax]); b.setAttribute('aria-pressed', String(axis === b.dataset.ax)); b.classList.toggle('mine', !!st && !!S.axes[st[b.dataset.ax]]); }
  box.hidden = !axis || !st || !can(st[axis]);
  if (box.hidden) { axis = ''; return; }
  box.className = `axbox ${axis}`;
  const a = axisOf(st[axis]), log = a.spec.type === 'logicle', busy = document.activeElement;
  const put = (id, v) => { if ($(id) !== busy) $(id).value = v; };
  $('axName').textContent = chanLabel(st[axis]);
  for (const b of $('axType').children) b.setAttribute('aria-pressed', String(b.dataset.type === a.spec.type));
  const top = log ? a.spec.T : a.spec.max, lo = AXIS_LO(a), hi = AXIS_HI(a);
  put('axTop', (Math.log10(Math.max(top, 1e-9)) - lo) / (hi - lo));
  put('axTopN', +top.toPrecision(4));
  for (const id of ['axWRow', 'axARow']) $(id).hidden = !log;
  $('axMinRow').hidden = log;
  if (log) { put('axW', a.spec.W); put('axA', a.spec.A); } else put('axMinN', +a.spec.min.toPrecision(4));
  $('axAuto').disabled = !a.own;
  const alike = likeThis(), what = a.kind === 'scatter' ? 'scatter channel' : 'marker', key = tf(st[axis]).key;
  $('axAll').parentElement.hidden = alike.length < 2 || (a.kind !== 'fluor' && a.kind !== 'scatter');
  $('axAll').textContent = `Apply to every ${what}`;
  $('axAll').disabled = alike.every((c) => tf(c).key === key);
  $('axAutoAll').textContent = `Fit every ${what} to its cells`;
  $('axAutoAll').hidden = !alike.some((c) => S.axes[c]);
  $('axSay').textContent = 'For every sample. This changes the view, not the cells or the gates. Cells beyond the end sit on the edge.';
}
/** Change the open axis. A gate being drawn keeps its corners where they were put. */
function turnAxis(to) {
  const ch = inView()[axis];
  turnAxes([ch], to && { ...S.specs[ch], ...to });
}
/** The same for a list of channels, all to one spec (null: each back to its own cells). */
function turnAxes(list, spec) {
  const st = inView(), was = [tf(st.x), tf(st.y)], pts = drawing && drawing.pts;
  for (const ch of list) setAxis(ch, spec);
  const now = [tf(st.x), tf(st.y)];
  if (pts) for (const p of pts) for (const k of [0, 1]) if (now[k].key !== was[k].key && p[k] > 0 && p[k] < 1) p[k] = c01(now[k].scale(was[k].inverse(p[k])));
  render();
  if (pts) startDrawing(pts);
}
/** The channels that can share the open axis: every colour, or every scatter channel. */
const likeThis = () => { const kind = chan(inView()[axis]).kind; return S.channels.filter((c) => c.kind === kind).map((c) => c.name); };
for (const b of document.querySelectorAll('.ax')) b.addEventListener('click', safe((e) => { e.preventDefault(); axis = axis === b.dataset.ax ? '' : b.dataset.ax; renderAxis(); }, 'opening the axis'));
$('axClose').addEventListener('click', safe(() => { axis = ''; renderAxis(); }, 'closing the axis'));
$('axAll').addEventListener('click', safe(() => turnAxes(likeThis(), { ...S.specs[inView()[axis]] }), 'changing every axis'));
$('axAutoAll').addEventListener('click', safe(() => turnAxes(likeThis(), null), 'fitting every axis'));
$('axAuto').addEventListener('click', safe(() => turnAxis(null), 'fitting the axis'));
$('axType').addEventListener('click', safe((e) => {
  const b = e.target.closest('button'), a = b && axisOf(inView()[axis]);
  if (!b || b.dataset.type === a.spec.type) return;
  if (b.dataset.type === a.auto.type) return turnAxis(null);
  const top = a.spec.T || a.spec.max;
  turnAxis(b.dataset.type === 'linear' ? { type: 'linear', min: Math.max(a.min, -top / 10), max: top } : { type: 'logicle', T: top, W: 0.5, M: 4.5, A: 0 });
}, 'changing the axis'));
/** A new top. The other end of a biexponential axis stays where it was, so only the top moves. */
const topTo = (v) => {
  const ch = inView()[axis], sp = S.specs[ch];
  return sp.type === 'logicle' ? { T: v, W: roomFor({ T: v, W: Math.min(sp.W, S.auto[ch].W || sp.W), A: sp.A }, tf(ch).inverse(0) * 0.98) } : { max: v };
};
let turning = 0;
for (const [id, to] of [
  ['axTop', (b) => { const a = axisOf(inView()[axis]), lo = AXIS_LO(a); return topTo(+(10 ** (lo + b.valueAsNumber * (AXIS_HI(a) - lo))).toPrecision(3)); }],
  ['axW', (b) => ({ W: b.valueAsNumber })], ['axA', (b) => ({ A: b.valueAsNumber })],
]) $(id).addEventListener('input', safe((e) => { if (!turning) turning = setTimeout(safe(() => { turning = 0; if (axis) turnAxis(to(e.target)); }, 'changing the axis'), 30); }, 'changing the axis'));
$('axTopN').addEventListener('change', safe((e) => {
  const v = e.target.valueAsNumber, sp = S.specs[inView()[axis]];
  e.target.blur();
  if (v > 0 && (sp.type === 'logicle' || v > sp.min)) turnAxis(topTo(v)); else renderAxis();
}, 'changing the axis'));
$('axMinN').addEventListener('change', safe((e) => {
  const v = e.target.valueAsNumber, sp = S.specs[inView()[axis]];
  e.target.blur();
  if (v < sp.max) turnAxis({ min: v }); else renderAxis();
}, 'changing the axis'));

/** A sample's gate was changed by hand, so in every sample if that is switched on. */
function changed([s]) {
  exported = null;
  if (S.everyone) shareGate(curStep, s, S.samples);
  commitGate(curStep, S.everyone ? S.samples : [s]);
  render();
}

// ---------------------------------------------------------------- buttons and pickers

$('helpBtn').addEventListener('click', () => { const h = $('help'); h.hidden = !h.hidden; $('helpBtn').setAttribute('aria-expanded', String(!h.hidden)); });

$('steps').addEventListener('click', safe((e) => {
  const b = e.target.closest('button');
  if (!b) return;
  peek = null;
  if (b.dataset.add) { exported = null; addGate(); curStep = S.steps.length - 1; view = 'gate'; }
  else { view = 'gate'; curStep = +b.dataset.i; }
  render();
}, 'changing gate'));
$('sumWarn').addEventListener('click', safe((e) => { const b = e.target.closest('button'); if (!b) return; if (b.dataset.comp) return openBox(); peek = null; view = 'gate'; curStep = +b.dataset.i; render(); window.scrollTo(0, 0); }, 'showing the gate'));
$('review').addEventListener('click', safe(() => { peek = null; view = 'summary'; render(); window.scrollTo(0, 0); }, 'showing the summary'));
$('gname').addEventListener('change', safe((e) => { exported = null; S.steps[curStep].name = e.target.value.trim() || 'Gate'; render(); }, 'renaming the gate'));
function repoint(axis, value) {
  const st = S.steps[curStep], other = axis === 'x' ? 'y' : 'x';
  if (peek) {   // still only looking
    if (peek[other] === value) peek[other] = peek[axis];
    peek[axis] = value;
    if (peek.x === st.x && peek.y === st.y) peek = null;
    return render();
  }
  exported = null;
  if (st[other] === value) st[other] = st[axis];   // the same channel twice makes no plot, so they swap
  st[axis] = value;
  st.side = 'auto';
  redoGate(curStep);
  render();
}
$('gx').addEventListener('change', safe((e) => repoint('x', e.target.value), 'changing the x channel'));
$('gy').addEventListener('change', safe((e) => repoint('y', e.target.value), 'changing the y channel'));
$('gc').addEventListener('change', safe((e) => { const pts = drawing && drawing.pts; third = e.target.value; render(); if (pts) startDrawing(pts); }, 'colouring the cells'));
$('glow').querySelector('i').style.background = `linear-gradient(90deg, ${GLOW.join(', ')})`;
$('flip').addEventListener('click', safe(() => {
  const st = S.steps[curStep], dim = st.side === 'auto' ? st.kind === 'live' : st.side === 'dim';
  exported = null;
  st.side = dim ? 'bright' : 'dim';
  redoGate(curStep);
  render();
}, 'flipping the gate'));
function dropGate(i) {
  peek = null;
  exported = null;
  removeGate(i);
  if (i < curStep) curStep--;
  curStep = Math.min(curStep, Math.max(0, S.steps.length - 1));
  render();
}
$('remove').addEventListener('click', safe(() => dropGate(curStep), 'removing the gate'));

// Right-click: a small menu for a gate, on its button at the top or on the plot
let onMenu = [];
function showMenu(e, items) {   // items: [words, what to do]
  onMenu = items;
  const box = $('menu');
  box.innerHTML = items.map(([t], i) => `<button data-i="${i}" role="menuitem">${esc(t)}</button>`).join('');
  box.hidden = !items.length;
  box.style.left = `${Math.max(4, Math.min(e.clientX, window.innerWidth - box.offsetWidth - 8))}px`;
  box.style.top = `${Math.max(4, Math.min(e.clientY, window.innerHeight - box.offsetHeight - 8))}px`;
}
const hideMenu = () => { $('menu').hidden = true; };
$('menu').addEventListener('click', safe((e) => { const b = e.target.closest('button'); if (!b) return; hideMenu(); onMenu[+b.dataset.i][1](); }, 'using the menu'));
$('menu').addEventListener('contextmenu', (e) => e.preventDefault());
window.addEventListener('pointerdown', (e) => { if (!e.target.closest('#menu')) hideMenu(); }, true);
window.addEventListener('resize', hideMenu);
window.addEventListener('blur', hideMenu);
$('steps').addEventListener('contextmenu', safe((e) => {
  const b = e.target.closest('button[data-i]');
  if (!b) return;
  e.preventDefault();
  const i = +b.dataset.i;
  showMenu(e, [[`Remove ${S.steps[i].name}`, () => dropGate(i)]]);
}, 'opening the menu'));
big.addEventListener('contextmenu', safe((e) => {
  e.preventDefault();
  if (!S.samples.length || !S.steps.length || view !== 'gate' || drawing || drag || peek) return;
  const g = geom(), p = at(e, g), c = nearCorner(gateInView(g.poly, g.st, [g.ox, g.oy]).corners, g.m, p.px, p.py);
  if (c < 0 && !pointInPolygon([p.gx, p.gy], polygonToScale(g.poly, g.ox, g.oy))) return;
  const i = curStep;
  showMenu(e, [...(c >= 0 && g.poly.length > 3 ? [['Remove this corner', () => { g.poly.splice(c, 1); changed([g.s]); }]] : []), [`Remove ${g.st.name}`, () => dropGate(i)]]);
}, 'opening the menu'));
$('minis').addEventListener('click', safe((e) => { const b = e.target.closest('.mini'); if (b) { cur = +b.dataset.i; render(); } }, 'choosing a sample'));
$('reset').addEventListener('click', safe(() => {
  const id = S.steps[curStep].id, list = S.everyone ? S.samples : [S.samples[cur]];   // each its own suggestion
  for (const s of list) { s.gate[id] = copyPoly(s.sug[id]); delete s.on[id]; }
  exported = null;
  commitGate(curStep, list);
  render();
}, "going back to the marmots' gate"));
$('toAll').addEventListener('click', safe(() => {
  S.everyone = !S.everyone;
  const s = S.samples[cur];
  if (S.everyone && !peek && !drawing && s.moved[S.steps[curStep].id]) changed([s]);   // the gate you made here goes to the others at once
  else if (drawing) $('toAll').setAttribute('aria-pressed', String(S.everyone)); else render();
}, 'applying to every sample'));

// Flying through the markers: Cmd (or Ctrl) with J for the next and K for the one before, Shift for the other
// axis. It only looks. The gate keeps its own channels until you draw on the pair in view, or say to use it.
const MAC = /Mac|iPhone|iPad/.test(navigator.platform);
// Which key, in small letters. A browser filling in a text box sends a key event with no key at all.
const keyOf = (e) => (typeof e.key === 'string' ? e.key.toLowerCase() : '');
const isMarker = (ch) => markers().some((c) => c.name === ch);
let steps = 0, flying = 0;
function fly(by, shift) {
  const st = inView(), along = isMarker(st.x) || !isMarker(st.y) ? 'x' : 'y', ax = shift ? (along === 'x' ? 'y' : 'x') : along;
  const list = markers().map((c) => c.name).filter((n) => n !== st[ax === 'x' ? 'y' : 'x']), at = list.indexOf(st[ax]);
  if (!list.length) return;
  const to = at < 0 ? (by > 0 ? by - 1 : list.length + by) : at + by;
  const next = { x: st.x, y: st.y, [ax]: list[((to % list.length) + list.length) % list.length] }, own = S.steps[curStep];
  peek = next.x === own.x && next.y === own.y ? null : next;
  render();
}
window.addEventListener('keydown', safe((e) => {
  const k = keyOf(e);
  if (!(MAC ? e.metaKey : e.ctrlKey) || e.altKey || (k !== 'j' && k !== 'k')) return;
  e.preventDefault();   // also while there is nothing to do, or the browser's own shortcut answers
  if (!S.samples.length || !S.steps.length || view !== 'gate' || drawing || drag || $('box').open) return;
  steps += k === 'j' ? 1 : -1;
  const shift = e.shiftKey;
  if (!flying) flying = setTimeout(safe(() => { const by = steps; steps = flying = 0; if (by && !drawing && view === 'gate') fly(by, shift); }, 'changing the marker'), 0);   // a held key skips ahead rather than queueing
}, 'changing the marker'));
$('flyHint').textContent = MAC ? '⌘J ⌘K' : 'Ctrl+J Ctrl+K';
$('flyHelp').textContent = MAC ? '⌘J and ⌘K' : 'Ctrl+J and Ctrl+K';
$('note').addEventListener('click', safe((e) => {
  const b = e.target.closest('[data-peek]');
  if (!b || !peek) return;
  if (b.dataset.peek === 'use') { exported = null; Object.assign(S.steps[curStep], peek, { side: 'auto' }); redoGate(curStep); }
  peek = null;
  render();
}, 'choosing the pair'));

// Undo. Going back shows the gate it happened to, or you would not see what changed.
function travel(i) {
  if (drag || $('box').open) return;
  if (drawing) stopDrawing();
  exported = null;
  peek = null;
  const here = S.steps[curStep] && S.steps[curStep].id, gate = goTo(i);
  const to = S.steps.findIndex((st) => st.id === gate), stay = S.steps.findIndex((st) => st.id === here);
  curStep = to >= 0 ? to : stay >= 0 ? stay : Math.min(curStep, Math.max(0, S.steps.length - 1));
  listed = '';
  render();
}
$('undo').addEventListener('click', safe(() => travel(past().at - 1), 'undoing'));
$('undoMore').addEventListener('click', safe(() => { showUndo($('undoList').hidden); renderUndo(); }, 'showing what you did'));
$('undoList').addEventListener('click', safe((e) => { const b = e.target.closest('button'); if (b) travel(+b.dataset.i); }, 'going back'));
window.addEventListener('pointerdown', (e) => { if (!e.target.closest('#undoBox')) showUndo(false); });
const typing = (el) => !!el && (el.tagName === 'INPUT' && el.type !== 'range');   // a box you are typing in has its own undo
window.addEventListener('keydown', safe((e) => {
  const k = keyOf(e), again = (k === 'z' && e.shiftKey) || (k === 'y' && !MAC);
  if (!(MAC ? e.metaKey : e.ctrlKey) || e.altKey || (k !== 'z' && !again) || typing(e.target) || $('box').open) return;
  e.preventDefault();
  if (drag) return;
  if (drawing) {   // the last corner
    if (again) return;
    drawing.pts.pop();
    if (drawing.pts.length) sketch(); else { stopDrawing(); render(); }
  } else if (again ? canRedo() : canUndo()) travel(past().at + (again ? 1 : -1));
}, 'undoing'));
$('undoHelp').textContent = MAC ? '⌘Z' : 'Ctrl+Z';

// ---------------------------------------------------------------- the mouse on the big plot
// Drag a corner, or drag inside the gate to move all of it; drag or double-click an edge to add a corner, double-click a corner
// to remove it. All of it happens on the display scale and goes back to data units through Kestrel
// (vertexFromScale, translateGeometry), so a corner pushed to the edge of the plot lands just beyond the axis.

function geom() {
  const st = inView(), s = S.samples[cur], f = frame(big, true), tx = tf(st.x), ty = tf(st.y), [ox, oy] = gateTf(s, st);   // the axes in view, and the gate's own
  return { st, s, f, m: mapper(f), tx, ty, ox, oy, poly: s.gate[st.id] };
}
function at(e, g) {
  const r = big.getBoundingClientRect(), px = e.clientX - r.left, py = e.clientY - r.top;
  const sx = g.m.sX(px), sy = g.m.sY(py), own = (v, t, o) => (v <= 0 || v >= 1 || t.key === o.key ? v : o.scale(t.inverse(v)));
  return { px, py, sx, sy, gx: own(sx, g.tx, g.ox), gy: own(sy, g.ty, g.oy) };   // gx, gy: the same place on the gate's own axes
}
function nearCorner(ps, m, px, py, reach = 14) {
  let best = -1, bd = reach;
  ps.forEach((p, i) => { const dd = Math.hypot(m.X(c01(p[0])) - px, m.Y(c01(p[1])) - py); if (dd < bd) { bd = dd; best = i; } });
  return best;
}
/** The edge the mouse is on: which one, and the nearest place on it. */
function nearEdge(ps, m, px, py, reach) {
  let best = null, bd = reach;
  ps.forEach((a, i) => {
    const b = ps[(i + 1) % ps.length], A = [m.X(a[0]), m.Y(a[1])], B = [m.X(b[0]), m.Y(b[1])], dd = distToSegment([px, py], A, B);
    if (dd >= bd) return;
    const dx = B[0] - A[0], dy = B[1] - A[1], t = c01(((px - A[0]) * dx + (py - A[1]) * dy) / (dx * dx + dy * dy || 1));
    bd = dd;
    best = { after: i, at: [a[0] + t * (b[0] - a[0]), a[1] + t * (b[1] - a[1])] };
  });
  return best;
}
const EDGE_REACH = 7;
function sketch(mouse) { drawing.mouse = mouse || null; drawBig(); }
function finish() {
  const g = geom(), pts = drawing.pts.filter((p, i, a) => !i || Math.abs(p[0] - a[i - 1][0]) + Math.abs(p[1] - a[i - 1][1]) > 1e-9);
  stopDrawing();
  if (pts.length >= 3 && peek) {   // drawn on the pair in view, so the gate moves there
    Object.assign(S.steps[curStep], peek, { side: 'auto' });
    peek = null;
    redoGate(curStep);
  }
  if (pts.length >= 3) { g.s.gate[g.st.id] = pts.map((p) => vertexFromScale(p, g.tx, g.ty)); drawnHere(g.s, g.st); changed([g.s]); } else render();
}

function startDrawing(pts) {
  drawing = { pts, mouse: null };
  $('drawNew').textContent = 'Cancel drawing';
  big.style.cursor = 'crosshair';
  const n = $('note');
  n.className = 'note ok';
  n.textContent = 'Click on the plot to place each corner of your gate. Click the first corner again, or double-click, to close it. Escape cancels.';
  $('keptPct').textContent = '–';
  $('keptTxt').textContent = 'drawing a new gate';
  sketch();
}
$('drawNew').addEventListener('click', safe(() => { if (drawing) { stopDrawing(); render(); } else startDrawing([]); }, 'starting to draw'));
// Esc undoes or closes the nearest thing. It is always taken here: an Esc the page leaves alone goes on to the
// Mac app's window, which then leaves full screen.
window.addEventListener('keydown', safe((e) => {
  if (e.key !== 'Escape') return;
  e.preventDefault();
  if ($('box').open) $('box').close();
  else if (!$('menu').hidden) hideMenu();
  else if (!$('undoList').hidden) showUndo(false);
  else if (drag) { S.samples[cur].gate[S.steps[curStep].id] = drag.was; drag = null; render(); }
  else if (drawing) { stopDrawing(); render(); }
  else if (axis) { axis = ''; renderAxis(); }
  else if (peek) { peek = null; render(); }
}, 'pressing Esc'));

big.addEventListener('pointerdown', safe((e) => {
  if (e.button || (MAC && e.ctrlKey)) return;   // a right-click opens the menu
  if (!S.samples.length || !S.steps.length || view !== 'gate') return;
  const g = geom(), p = at(e, g);
  if (drawing) {
    const f0 = drawing.pts[0];
    if (drawing.pts.length >= 3 && Math.hypot(g.m.X(f0[0]) - p.px, g.m.Y(f0[1]) - p.py) < 12) return finish();
    drawing.pts.push([c01(p.sx), c01(p.sy)]);
    return sketch([p.px, p.py]);
  }
  if (peek) return;
  const ps = polygonToScale(g.poly, g.ox, g.oy), corners = gateInView(g.poly, g.st, [g.ox, g.oy]).corners, c = nearCorner(corners, g.m, p.px, p.py), edge = nearEdge(corners, g.m, p.px, p.py, EDGE_REACH), was = copyPoly(g.poly);
  if (c >= 0) drag = { corner: c, moved: false };
  else if (edge) {   // a new corner, if it is dragged anywhere
    g.poly.splice(edge.after + 1, 0, vertexFromScale([c01(p.gx), c01(p.gy)], g.ox, g.oy));
    drag = { corner: edge.after + 1, fresh: true, moved: false };
  }
  else if (pointInPolygon([p.gx, p.gy], ps)) {
    const xs = ps.map((q) => q[0]), ys = ps.map((q) => q[1]);
    drag = { from: [p.gx, p.gy], start: copyPoly(g.poly), box: [Math.min(...xs), Math.max(...xs), Math.min(...ys), Math.max(...ys)], moved: false };
  } else return;
  drag.was = was;   // for Esc
  spare = null;
  big.setPointerCapture(e.pointerId);
}, 'picking up the gate'));

big.addEventListener('pointermove', safe((e) => {
  if (!S.samples.length || !S.steps.length || view !== 'gate') return;
  const g = geom(), p = at(e, g);
  if (drawing) return sketch([p.px, p.py]);
  if (peek) { big.style.cursor = 'default'; return; }
  if (!drag) {
    const corners = gateInView(g.poly, g.st, [g.ox, g.oy]).corners, c = nearCorner(corners, g.m, p.px, p.py), edge = c < 0 && nearEdge(corners, g.m, p.px, p.py, EDGE_REACH), had = spare;
    spare = edge ? edge.at : null;
    if (had || spare) drawBig();
    big.style.cursor = c >= 0 || edge ? 'grab' : pointInPolygon([p.gx, p.gy], polygonToScale(g.poly, g.ox, g.oy)) ? 'move' : 'default';
    return;
  }
  if (drag.corner !== undefined) g.poly[drag.corner] = vertexFromScale([c01(p.gx), c01(p.gy)], g.ox, g.oy);
  else {
    // the gate may leave the plot, but never entirely
    const lim = (d, lo, hi) => Math.min(0.95 - lo, Math.max(0.05 - hi, d));
    const dx = lim(p.gx - drag.from[0], drag.box[0], drag.box[1]), dy = lim(p.gy - drag.from[1], drag.box[2], drag.box[3]);
    const moved = translateGeometry({ type: 'polygon', polygon: drag.start }, dx, dy, g.ox, g.oy).polygon;
    moved.forEach((v, i) => { g.poly[i] = v; });
  }
  drag.moved = true;
  const parent = parentPop(g.s, curStep);
  if (parent.length <= LIVE_COUNT_MAX) {   // the count itself is Kestrel's, on every parent event
    const live = pct(insideGate(g.s, g.st, g.poly, parent).length, parent.length);
    $('keptPct').textContent = live;
    drawBig(live);
  } else drawBig('…');
}, 'moving the gate'));

const drop = safe(() => { if (!drag) return; const was = drag; drag = null; if (was.moved) changed([S.samples[cur]]); else if (was.fresh) { S.samples[cur].gate[S.steps[curStep].id] = was.was; drawBig(); } }, 'letting go of the gate');
big.addEventListener('pointerup', drop);
big.addEventListener('pointercancel', drop);
big.addEventListener('pointerleave', safe(() => { if (spare) { spare = null; drawBig(); } }, 'leaving the plot'));

big.addEventListener('dblclick', safe((e) => {
  if (!S.samples.length || !S.steps.length || view !== 'gate') return;
  if (drawing) return finish();
  if (peek) return;
  const g = geom(), p = at(e, g), ps = gateInView(g.poly, g.st, [g.ox, g.oy]).corners, c = nearCorner(ps, g.m, p.px, p.py);
  if (c >= 0) { if (g.poly.length <= 3) return; g.poly.splice(c, 1); }
  else {
    const edge = nearEdge(ps, g.m, p.px, p.py, 12);
    if (!edge) return;
    g.poly.splice(edge.after + 1, 0, [g.ox.inverse(c01(p.gx)), g.oy.inverse(c01(p.gy))]);
  }
  changed([g.s]);
}, 'adding or removing a corner'));

let resizeTimer = 0;
window.addEventListener('resize', () => {
  clearTimeout(resizeTimer);
  resizeTimer = setTimeout(safe(() => {
    clearPlotCache();
    // A gate being dragged has already moved. Redrawing would drop the drag without recounting,
    // leaving the counts on the old gate, so the move is taken as finished here.
    const was = drag;
    drag = null;
    if (was && was.fresh && !was.moved) S.samples[cur].gate[S.steps[curStep].id] = was.was;
    if (was && was.moved) changed([S.samples[cur]]); else render();
  }, 'redrawing'), 120);
});

// ---------------------------------------------------------------- gate and carry on

// MARMOT's page (the one this sits inside) leaves its hand-over here: the files to gate, and where to
// send the gated ones. Opened on its own, the page takes dropped files and offers downloads instead.
const bridge = (() => { try { return window.parent !== window && window.parent.marmotGate ? window.parent.marmotGate : null; } catch (e) { return null; } })();

function download(name, body) {
  const a = document.createElement('a');
  a.href = URL.createObjectURL(new Blob([body]));
  a.download = name;
  document.body.appendChild(a);
  a.click();
  a.remove();
  setTimeout(() => URL.revokeObjectURL(a.href), 60000);
}

$('export').addEventListener('click', safe(async () => {
  const btn = $('export');
  btn.disabled = true;
  btn.textContent = 'The marmots are writing…';
  try {
    await new Promise((r) => setTimeout(r, 30));   // let the button repaint first
    const files = await buildExport(Array.from(unread), (t) => { btn.textContent = t; });
    // Every file is read back and compared with the original file before it goes anywhere
    const bad = files.filter((f) => f.check);
    if (bad.length) throw new Error(`The gated file for ${bad.map((f) => f.sample).join(', ')} did not match its original when checked (${bad[0].check}). Nothing was handed on.`);
    const gated = files.filter((f) => f.body && !f.text);
    const skipped = files.filter((f) => f.skipped).map((f) => f.sample);
    const text = (n) => (files.find((f) => f.name === n) || {}).body || '';
    const result = {
      files: gated.map((f) => ({ name: f.name, from: f.sample, bytes: f.body, events: f.events, of: f.of })),
      skipped, gates: S.steps.map((st) => st.name), gatesJson: text('gates.json'), gatesXml: text('gates.xml'),
      state: saveState(), originals: S.samples.map((s) => s.file),   // to come back and change the gates later
      compensation: compInWords(),
      failed: Array.from(unread),   // not gated: MARMOT's page names them, as they are still in its list
    };
    if (bridge) return bridge.done(result);
    for (const f of gated) download(f.name, f.body);
    download('gates.json', result.gatesJson);
    download('gates.xml', result.gatesXml);
    exported = `<b>Downloaded.</b> ${num(gated.length)} gated ${gated.length === 1 ? 'file' : 'files'}, gates.json and gates.xml.${skipped.length ? ` No file for ${esc(skipped.join(', '))}, because no events are inside the last gate.` : ''}`;
    render();
  } finally {
    btn.disabled = false;
    btn.textContent = 'Gate and carry on to MARMOT';
  }
}, 'writing the gated files'));

if (bridge) {
  $('cancel').hidden = false;
  $('cancel').addEventListener('click', safe(() => bridge.cancel(), 'going back'));
}

// ---------------------------------------------------------------- loading

async function loadFiles(files, state = null) {   // File objects, read one at a time so only one is held as raw bytes
  const failed = [], before = S.samples.slice();
  for (const f of files) {
    $('status').textContent = `Reading ${f.name}…`;
    await new Promise((r) => setTimeout(r, 0));   // let the line above show
    // The File itself is kept: the gated file is copied out of it again when it is written
    try { addSample(f.name, await f.arrayBuffer(), f); unread.delete(f.name); turnedAway.delete(f.name); } catch (e) {
      unread.add(f.name);
      // A file whose events cannot be copied exactly is turned away with a plain note; anything else is an error
      if (e.rejected) { turnedAway.set(f.name, e.message); continue; }
      e.message = `${f.name} could not be read. ${e.message}`;
      failed.push(e);
    }
  }
  exported = null;
  peek = null;
  clearPlotCache();
  if (state && S.samples.length) restoreState(state);
  startOrRefresh();
  if (!state) shareWithNew(before);
  startHistory(state ? 'The gates as you left them' : before.length ? 'The gates when you added files' : 'The gates as the marmots drew them');
  render();
  for (const e of failed) window.showError(e, 'reading a file');
}

async function start() {
  window.focus();   // so the shortcuts work before the first click
  if (bridge && bridge.files && bridge.files.length) return loadFiles(bridge.files, bridge.state);
  render();
}

let dragDepth = 0;
window.addEventListener('dragenter', (e) => { e.preventDefault(); dragDepth++; document.body.classList.add('dropping'); });
window.addEventListener('dragleave', () => { dragDepth = Math.max(0, dragDepth - 1); if (!dragDepth) document.body.classList.remove('dropping'); });
window.addEventListener('dragover', (e) => { e.preventDefault(); });
window.addEventListener('drop', safe(async (e) => {
  e.preventDefault();
  dragDepth = 0;
  document.body.classList.remove('dropping');
  const files = Array.from((e.dataTransfer && e.dataTransfer.files) || []);
  const fcs = files.filter((f) => /\.fcs$/i.test(f.name));
  if (!fcs.length) { if (files.length) throw new Error('None of the dropped files is an FCS file (the name has to end in .fcs).'); return; }
  await loadFiles(fcs);
}, 'reading the dropped files'));

safe(start, 'loading the files')();
