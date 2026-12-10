// Condition colours exactly as the pipeline picks them (QMD chunk
// analysis_condition_colours): one pool of Set1 (9), Dark2 (8), Paired (12)
// and the first 8 of Set3,
// handed out first to the conditions (in Conditions Order), then to the levels
// of every other File Data column. With more levels than the pool holds, R's
// colorRampPalette stretches the pool, which changes every colour; we do the
// same so the screen never promises a colour the report won't use.
export const POOL = [
  "#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00", "#FFFF33", "#A65628", "#F781BF", "#999999",
  "#1B9E77", "#D95F02", "#7570B3", "#E7298A", "#66A61E", "#E6AB02", "#A6761D", "#666666",
  "#A6CEE3", "#1F78B4", "#B2DF8A", "#33A02C", "#FB9A99", "#E31A1C", "#FDBF6F", "#FF7F00", "#CAB2D6", "#6A3D9A", "#FFFF99", "#B15928",
  "#8DD3C7", "#FFFFB3", "#BEBADA", "#FB8072", "#80B1D3", "#FDB462", "#B3DE69", "#FCCDE5",
];

const hex2rgb = (h) => [1, 3, 5].map((i) => parseInt(h.slice(i, i + 2), 16));
const rgb2hex = (c, f = Math.round) => "#" + c.map((v) => f(v).toString(16).padStart(2, "0").toUpperCase()).join("");

// R's colorRampPalette(pool)(n): linear interpolation in RGB along the pool.
function ramp(pool, n) {
  const cols = pool.map(hex2rgb);
  const out = [];
  for (let i = 0; i < n; i++) {
    const x = n === 1 ? 0 : (i * (cols.length - 1)) / (n - 1);
    const lo = Math.floor(x), hi = Math.min(lo + 1, cols.length - 1), f = x - lo;
    // rgb(maxColorValue = 255) in R truncates to whole numbers, so floor, not round
    out.push(rgb2hex(cols[lo].map((v, k) => v + (cols[hi][k] - v) * f), Math.floor));
  }
  return out;
}

/** The ordered conditions: Conditions Order first, then any others found in File Data. */
export function conditionOrder(meta) {
  const sd = meta.study_data, fd = meta.file_data;
  const oi = sd.headers.indexOf("Conditions Order");
  const listed = oi < 0 ? [] : sd.rows.map((r) => (r[oi] || "").trim()).filter(Boolean);
  const ci = fd.headers.indexOf("condition");
  const used = ci < 0 ? [] : [...new Set(fd.rows.map((r) => (r[ci] || "").trim()).filter(Boolean))];
  return [...listed.filter((c) => used.includes(c)), ...used.filter((c) => !listed.includes(c))];
}

/** Map condition -> colour, as the report will draw it. */
export function conditionColours(meta) {
  const conds = conditionOrder(meta);
  const fd = meta.file_data;
  let others = 0;
  fd.headers.forEach((h, i) => {
    if (["file_name", "sample_id", "condition"].includes(h)) return;
    others += new Set(fd.rows.map((r) => (r[i] || "").trim()).filter(Boolean)).size;
  });
  const n = conds.length + others;
  const pool = n > POOL.length ? ramp(POOL, n) : POOL;
  return Object.fromEntries(conds.map((c, i) => [c, pool[i]]));
}

/** A pale chip background and readable text colour for a condition colour. */
export function chipTone(hex) {
  const [r, g, b] = hex2rgb(hex);
  const mix = (t) => rgb2hex([r, g, b].map((v) => v + (255 - v) * t));
  const lum = (0.299 * r + 0.587 * g + 0.114 * b) / 255;
  const dark = rgb2hex([r, g, b].map((v) => v * (lum > 0.6 ? 0.35 : 0.55)));
  return { bg: mix(0.82), fg: dark, border: mix(0.55) };
}
