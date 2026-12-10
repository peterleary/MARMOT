// Drawing only: the pseudocolour plot, its axes, and the gate on top. No cytometry decisions here.
// Everything is placed by its scale value (0 at the start of an axis, 1 at its end), which the
// caller gets from Kestrel's transforms.

const RAMP = ['#1B3A8C', '#1E78C8', '#22B2B8', '#58C456', '#E6D43A', '#F08A24', '#D62F1F'];   // sparse to dense
const MAX_POINTS = 50000;   // events drawn per plot. Counts never use this, only the picture does.
const FONT = '-apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif';
const css = (n) => getComputedStyle(document.documentElement).getPropertyValue(n).trim();
const c01 = (v) => (v > 0 ? (v < 1 ? v : 1) : 0);

const cache = new Map();   // finished dot layers, so dragging a gate does not redraw the cells
export function clearPlotCache() { cache.clear(); }

export function frame(cv, big) {
  const w = cv.clientWidth, h = cv.clientHeight;
  const pad = big ? { l: 62, r: 16, t: 12, b: 42 } : { l: 4, r: 4, t: 4, b: 4 };
  return { w, h, pad, W: Math.max(1, w - pad.l - pad.r), H: Math.max(1, h - pad.t - pad.b) };
}

/** Between pixels and scale values. */
export function mapper(f) {
  return {
    X: (s) => f.pad.l + s * f.W,
    Y: (s) => f.pad.t + f.H - s * f.H,
    sX: (p) => (p - f.pad.l) / f.W,
    sY: (p) => (f.pad.t + f.H - p) / f.H,
  };
}

function pickTicks(t, toPx, minGap) {
  const lin = t.type === 'linear';
  const all = t.ticks().filter((k) => k.s >= -1e-9 && k.s <= 1 + 1e-9 && (lin || k.v === 0 || Math.abs(k.v) >= 1000));
  const labelled = [];
  for (const k of all.filter((q) => q.major && q.label).sort((a, b) => b.priority - a.priority)) {
    const p = toPx(k.s);
    if (labelled.every((q) => Math.abs(q.p - p) >= minGap)) labelled.push({ p, label: k.label });
  }
  return { marks: all.map((k) => ({ p: toPx(k.s), major: k.major })), labelled };
}

function buildBase(d, f, dpr) {
  const off = document.createElement('canvas');
  off.width = Math.max(1, Math.round(f.w * dpr));
  off.height = Math.max(1, Math.round(f.h * dpr));
  const x = off.getContext('2d');
  x.setTransform(dpr, 0, 0, dpr, 0, 0);
  x.fillStyle = '#FFFFFF';
  x.fillRect(f.pad.l, f.pad.t, f.W, f.H);

  // the cells: each one a small square, coloured by how crowded its neighbourhood is
  const total = d.idx.length, n = Math.min(total, MAX_POINTS), step = total / (n || 1);
  const gx = d.big ? 110 : 44, gy = d.big ? 80 : 30, sz = d.big ? 2 : 1.4;
  const bins = new Uint32Array(gx * gy), bin = new Int32Array(n), px = new Float32Array(n), py = new Float32Array(n);
  let top = 1;
  for (let k = 0; k < n; k++) {
    const i = d.idx[n === total ? k : Math.floor(k * step)];
    const u = c01(d.sx[i]), v = c01(d.sy[i]);   // beyond the end of an axis: piled up on its edge
    const b = Math.min(gy - 1, Math.floor((1 - v) * gy)) * gx + Math.min(gx - 1, Math.floor(u * gx));
    bin[k] = b;
    if (++bins[b] > top) top = bins[b];
    px[k] = Math.min(f.pad.l + f.W - sz, f.pad.l + u * f.W);
    py[k] = Math.min(f.pad.t + f.H - sz, f.pad.t + (1 - v) * f.H);
  }
  const level = new Uint8Array(n);
  for (let k = 0; k < n; k++) level[k] = Math.min(RAMP.length - 1, Math.floor(Math.pow(bins[bin[k]] / top, 0.45) * RAMP.length));
  for (let lvl = 0; lvl < RAMP.length; lvl++) {
    x.fillStyle = RAMP[lvl];
    for (let k = 0; k < n; k++) if (level[k] === lvl) x.fillRect(px[k], py[k], sz, sz);
  }
  x.strokeStyle = css('--line2');
  x.lineWidth = 1;
  x.strokeRect(f.pad.l + 0.5, f.pad.t + 0.5, f.W - 1, f.H - 1);

  if (d.big) {
    const m = mapper(f), faint = css('--faint');
    const xt = pickTicks(d.tx, m.X, 26), yt = pickTicks(d.ty, m.Y, 16);
    x.fillStyle = faint;
    for (const k of xt.marks) x.fillRect(Math.round(k.p), f.pad.t + f.H, 1, k.major ? 5 : 3);
    for (const k of yt.marks) x.fillRect(f.pad.l - (k.major ? 5 : 3), Math.round(k.p), k.major ? 5 : 3, 1);
    x.font = `12px ${FONT}`;
    x.textAlign = 'center';
    for (const k of xt.labelled) x.fillText(k.label, k.p, f.pad.t + f.H + 17);
    x.textAlign = 'right';
    for (const k of yt.labelled) x.fillText(k.label, f.pad.l - 8, k.p + 4);
    x.textAlign = 'center';
    x.fillStyle = css('--muted');
    x.font = `13px ${FONT}`;
    x.fillText(d.xTitle, f.pad.l + f.W / 2, f.h - 6);
    x.save();
    x.translate(13, f.pad.t + f.H / 2);
    x.rotate(-Math.PI / 2);
    x.fillText(d.yTitle, 0, 0);
    x.restore();
  }
  return off;
}

function trace(x, pts, m) {
  x.beginPath();
  pts.forEach((p, i) => (i ? x.lineTo(m.X(p[0]), m.Y(p[1])) : x.moveTo(m.X(p[0]), m.Y(p[1]))));
}
function handle(x, m, p, fill) {
  const hx = m.X(c01(p[0])), hy = m.Y(c01(p[1]));   // a corner beyond the axis shows its handle on the edge
  x.fillStyle = fill;
  x.fillRect(hx - 4.5, hy - 4.5, 9, 9);
  x.strokeRect(hx - 4.5, hy - 4.5, 9, 9);
}

/**
 * Draw one plot.
 * d: { big, key, sx, sy, idx, tx, ty, xTitle, yTitle,        the cells (scale values, parent event numbers, Kestrel transforms)
 *      poly, sug, label,                                     the gate and the marmots' suggestion, corners as scale values
 *      sketch: { pts, mouse } }                              a gate being drawn by hand (instead of poly)
 */
export function draw(cv, d) {
  const dpr = window.devicePixelRatio || 1;
  const f = frame(cv, d.big);
  const pw = Math.max(1, Math.round(f.w * dpr)), ph = Math.max(1, Math.round(f.h * dpr));
  if (cv.width !== pw || cv.height !== ph) { cv.width = pw; cv.height = ph; }
  const x = cv.getContext('2d');
  x.setTransform(1, 0, 0, 1, 0, 0);
  x.clearRect(0, 0, pw, ph);
  const key = `${d.key}|${pw}x${ph}|${d.big ? 'b' : 'm'}`;
  let base = cache.get(key);
  if (!base) {
    if (cache.size > 150) cache.clear();
    base = buildBase(d, f, dpr);
    cache.set(key, base);
  }
  x.drawImage(base, 0, 0);
  x.setTransform(dpr, 0, 0, dpr, 0, 0);
  const m = mapper(f), ink = css('--ink');

  if (d.sketch) {
    const pts = d.sketch.pts;
    x.strokeStyle = ink;
    x.lineWidth = 2;
    trace(x, pts, m);
    if (d.sketch.mouse && pts.length) x.lineTo(d.sketch.mouse[0], d.sketch.mouse[1]);
    x.stroke();
    x.lineWidth = 1.5;
    pts.forEach((p, i) => handle(x, m, p, i ? '#fff' : css('--teal')));
    return;
  }
  if (!d.poly) return;

  x.save();
  x.beginPath();
  x.rect(f.pad.l, f.pad.t, f.W, f.H);
  x.clip();
  if (d.big && d.sug) {
    trace(x, d.sug, m);
    x.closePath();
    x.setLineDash([4, 4]);
    x.strokeStyle = css('--faint');
    x.lineWidth = 1;
    x.stroke();
    x.setLineDash([]);
  }
  trace(x, d.poly, m);
  x.closePath();
  x.fillStyle = 'rgba(46,36,28,0.05)';
  x.fill();
  x.strokeStyle = ink;
  x.lineWidth = d.big ? 2 : 1.3;
  x.stroke();
  x.restore();

  if (d.big) {
    x.strokeStyle = ink;
    x.lineWidth = 1.5;
    d.poly.forEach((p) => handle(x, m, p, '#fff'));
    if (d.label) {
      const xs = d.poly.map((p) => m.X(c01(p[0]))), ys = d.poly.map((p) => m.Y(c01(p[1])));
      const cx = xs.reduce((t, v) => t + v, 0) / xs.length;
      const ty = Math.max(f.pad.t + 22, Math.min(...ys) - 10);
      x.font = `600 14px ${FONT}`;
      x.textAlign = 'center';
      const tw = x.measureText(d.label).width + 14;
      const lx = Math.min(f.pad.l + f.W - tw / 2 - 4, Math.max(f.pad.l + tw / 2 + 4, cx));
      x.fillStyle = 'rgba(255,255,255,0.92)';
      x.fillRect(lx - tw / 2, ty - 16, tw, 22);
      x.strokeStyle = css('--line2');
      x.lineWidth = 1;
      x.strokeRect(lx - tw / 2 + 0.5, ty - 15.5, tw - 1, 21);
      x.fillStyle = ink;
      x.fillText(d.label, lx, ty);
    }
  }
  x.textAlign = 'left';
}
