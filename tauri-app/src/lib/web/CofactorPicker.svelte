<script>
  // The live cofactor picker. A sample of cells (up to about 12,000, the same
  // cells every time) is read from the uploaded files by the server, exactly
  // as the pipeline reads them; here they are transformed as the pipeline
  // does, asinh(value / cofactor), and drawn per condition as the cofactor
  // changes. One marker at a time, or all of them following one slider.
  import { metadata, fcsFolder, getSettingValue } from "../stores/metadata.js";
  import { invoke } from "../platform.js";
  import { conditionOrder, conditionColours } from "./colours.js";

  // markers: [{ name, channel, cof }]; setCof(name, value); setAll(value)
  let { markers, setCof, setAll } = $props();

  // ── The sample ──────────────────────────────────────────────────────
  let sample = $state(null);       // { conditions, cell_condition, values, skipped }
  let loading = $state(false);
  let failed = $state("");
  let wanted = $derived(markers.map((m) => [m.name, m.channel || m.name]));
  let files = $derived.by(() => {
    const fd = $metadata.file_data, fi = fd.headers.indexOf("file_name"), ci = fd.headers.indexOf("condition");
    return fd.rows.map((r) => [(r[fi] || "").trim(), (r[ci] || "").trim() || "No condition"]).filter((f) => f[0]);
  });
  let key = $derived(JSON.stringify([$fcsFolder, files, wanted]));
  let lastKey = "";
  $effect(() => {
    const k = key, folder = $fcsFolder;
    if (!open || k === lastKey || !folder || !files.length || !wanted.length) return;
    lastKey = k; loading = true; failed = "";
    invoke("fcs_cofactor_sample", { folder, files, markers: wanted })
      .then((s) => { if (k === lastKey) sample = s; })
      .catch((e) => { if (k === lastKey) { failed = String(e.message || e); sample = null; } })
      .finally(() => { if (k === lastKey) loading = false; });
  });

  let open = $state(false);
  let seeAll = $state(false);
  // Full screen: the picker fills the window; Esc or the button brings it back
  let full = $state(false);
  $effect(() => {
    if (!full) return;
    const esc = (e) => { if (e.key === "Escape") full = false; };
    window.addEventListener("keydown", esc);
    document.body.style.overflow = "hidden";
    return () => { window.removeEventListener("keydown", esc); document.body.style.overflow = ""; };
  });
  let shared = $state(true);
  let current = $state(0);                   // index into markers
  let cur = $derived(markers[Math.min(current, markers.length - 1)]);
  const MIN = 5, MAX = 20000;
  const PRESETS = [5, 50, 500, 1000, 2500, 5000, 10000, 15000];   // as the report's Cofactor Histograms
  const toS = (c) => Math.round(1000 * Math.log(c / MIN) / Math.log(MAX / MIN));
  const fromS = (s) => { const c = MIN * Math.pow(MAX / MIN, s / 1000); return c < 100 ? Math.round(c) : Math.round(c / 10) * 10; };
  const fmt = (n) => Number(n).toLocaleString("en-GB");
  const num = (v) => { const n = Number(String(v).trim()); return n > 0 ? n : null; };

  let trial = $state(2500);                  // the cofactor being tried
  $effect(() => { const c = num(cur?.cof); if (c && !seeAll) trial = c; });   // follow the marker picked

  // ── Colours and order of the conditions, as the report draws them ──
  let order = $derived(conditionOrder($metadata));
  let colours = $derived(conditionColours($metadata));
  let byCond = $state(true);

  // ── Drawing ─────────────────────────────────────────────────────────
  // trueSizes off: each curve scaled to the same height (as the report).
  // On: curves keep their cell counts, and in See all every marker shares
  // one axis, so you can see which markers spread widest.
  let trueSizes = $state(false);
  const transformed = (mi, cof) => { const v = sample.values[mi], t = new Float64Array(v.length); for (let i = 0; i < v.length; i++) t[i] = Math.asinh(v[i] / cof); return t; };
  function spanOf(t) {
    const s = Float64Array.from(t).sort();
    let lo = s[Math.floor(s.length * 0.002)], hi = s[Math.min(s.length - 1, Math.floor(s.length * 0.998))];
    if (!(hi > lo)) { lo -= 1; hi += 1; }
    const pad = (hi - lo) * 0.05;
    return [lo - pad, hi + pad];
  }
  function curves(t, lo, hi, bins) {
    const cc = sample.cell_condition;
    const groups = byCond ? sample.conditions.map((c, gi) => ({ c, gi })) : [{ c: "All cells", gi: -1 }];
    const w = (hi - lo) / bins;
    const out = groups.map(({ c, gi }) => {
      const h = new Float64Array(bins);
      for (let i = 0; i < t.length; i++) {
        if (gi >= 0 && cc[i] !== gi) continue;
        const b = Math.floor((t[i] - lo) / w);
        if (b >= 0 && b < bins) h[b]++;
      }
      const s = new Float64Array(bins);
      for (let i = 0; i < bins; i++) s[i] = (h[Math.max(0, i - 2)] + 2 * h[Math.max(0, i - 1)] + 3 * h[i] + 2 * h[Math.min(bins - 1, i + 1)] + h[Math.min(bins - 1, i + 2)]) / 9;
      return { c, col: gi < 0 ? "var(--teal)" : colours[c] || "var(--teal)", y: Array.from(s) };
    });
    const at = (x) => { const i = order.indexOf(x.c); return i < 0 ? 1e6 : i; };
    out.sort((a, b) => at(a) - at(b));
    if (!trueSizes) for (const o of out) { const top = Math.max(...o.y) || 1; o.y = o.y.map((v) => v / top); }
    return out;
  }
  // opts: { range: [lo, hi] shared axis, ymax: shared height, ghost: cofactor }
  function svgFor(mi, cof, mini, opts = {}) {
    const W = mini ? 300 : 760, H = mini ? 140 : 280, L = mini ? 8 : 40, R = mini ? 8 : 12, T = 10, B = mini ? 22 : 34, bins = mini ? 80 : 140;
    const t = transformed(mi, cof);
    const [lo, hi] = opts.range || spanOf(t);
    const out = curves(t, lo, hi, bins);
    const ymax = opts.ymax || Math.max(...out.map((o) => Math.max(...o.y))) || 1;
    const X = (i) => L + ((i + 0.5) / bins) * (W - L - R);
    const Y = (v) => H - B - Math.min(1, v / ymax) * 0.92 * (H - T - B);
    const xv = (v) => L + ((v - lo) / (hi - lo)) * (W - L - R);
    const path = (y) => y.map((v, i) => `${i ? "L" : "M"}${X(i).toFixed(1)},${Y(v).toFixed(1)}`).join("");
    let s = "";
    const step = mini && hi - lo > 8 ? 2 : 1;
    for (let k = Math.ceil(lo / step) * step; k <= hi; k += step) {
      s += `<line x1="${xv(k)}" x2="${xv(k)}" y1="${T}" y2="${H - B}" stroke="var(--soft)"/>`;
      s += `<text x="${xv(k)}" y="${H - B + 16}" font-size="${mini ? 11 : 12}" fill="var(--faint)" text-anchor="middle">${k}</text>`;
    }
    if (lo < 0 && hi > 0) s += `<line x1="${xv(0)}" x2="${xv(0)}" y1="${T}" y2="${H - B}" stroke="var(--line2)" stroke-dasharray="3 3"/>`;
    s += `<line x1="${L}" x2="${W - R}" y1="${H - B}" y2="${H - B}" stroke="var(--line2)"/>`;
    if (!mini) s += `<text x="${(L + W - R) / 2}" y="${H - 3}" font-size="12" fill="var(--muted)" text-anchor="middle">asinh(${esc(markers[mi].name)} / ${fmt(cof)})</text>`;
    if (opts.ghost) {
      // the same cells at the table's cofactor, drawn on this axis
      const g = curves(transformed(mi, opts.ghost), lo, hi, bins);
      const all = g.reduce((a, o) => a.map((v, i) => Math.max(v, o.y[i])), new Array(bins).fill(0));
      s += `<path d="${path(all)}" fill="none" stroke="var(--faint)" stroke-width="1.5" stroke-dasharray="4 3" opacity="0.8"/>`;
    }
    for (const o of out) {
      s += `<path d="${path(o.y)}L${X(bins - 1)},${H - B}L${X(0)},${H - B}Z" fill="${o.col}" fill-opacity="${out.length > 1 ? 0.08 : 0.15}"/>`;
      s += `<path d="${path(o.y)}" fill="none" stroke="${o.col}" stroke-width="${mini ? 1.5 : 2}"/>`;
    }
    return `<svg viewBox="0 0 ${W} ${H}" role="img" aria-label="${esc(markers[mi].name)} at cofactor ${fmt(cof)}">${s}</svg>`;
  }

  // The marmots' rough guess, from the cells near zero. Mass cytometry
  // piles cells on exactly zero, so a spike there says nothing; skip it.
  function guess(mi, cof) {
    const v = sample.values[mi];
    const zeros = v.reduce((n, x) => n + (x === 0), 0) / v.length;
    let s2 = 0, n = 0;
    for (const x of v) { const t = Math.asinh(x / cof); if (t > -3 && t < 1.2) { s2 += t * t; n++; } }
    const sd = Math.sqrt(s2 / Math.max(1, n));
    if (sd > 0.8) return "The negatives look split into two humps either side of zero. Try a <b>bigger</b> cofactor.";
    if (sd < 0.1 && zeros < 0.2) return "The negatives look squashed into a spike at zero, where dim cells may hide. A <b>smaller</b> cofactor might show more.";
    return "Looks reasonable. One hump near zero, the positives apart.";
  }
  let quantNorm = $derived(String(getSettingValue($metadata.pipeline_settings, "quantileNormaliseAll") || "").trim().toUpperCase() === "TRUE");

  const esc = (x) => String(x).replace(/[&<>"]/g, (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" })[c]);

  // Redraw at most about once a frame while the slider moves (a timer,
  // not requestAnimationFrame, which stops in a hidden tab)
  let drawn = $state({ one: "", hint: "", many: [] });
  let raf = 0;
  $effect(() => {
    const deps = [sample, trial, seeAll, shared, byCond, current, markers, colours, trueSizes, showGhost];
    if (!sample || !open) return;
    clearTimeout(raf);
    raf = setTimeout(() => {
      if (seeAll) {
        const cofs = markers.map((m) => (shared ? trial : num(m.cof) || trial));
        let opts = {};
        if (trueSizes) {
          // one axis for every marker, and one height
          let lo = Infinity, hi = -Infinity;
          markers.forEach((_, i) => { const [a, b] = spanOf(transformed(i, cofs[i])); lo = Math.min(lo, a); hi = Math.max(hi, b); });
          let ymax = 0;
          markers.forEach((_, i) => { for (const o of curves(transformed(i, cofs[i]), lo, hi, 80)) ymax = Math.max(ymax, ...o.y); });
          opts = { range: [lo, hi], ymax };
        }
        drawn = { one: "", hint: "", many: markers.map((m, i) => ({ name: m.name, cof: cofs[i], svg: svgFor(i, cofs[i], true, opts) })) };
      } else if (cur) {
        const mi = Math.min(current, markers.length - 1), sheet = num(cur.cof);
        drawn = { one: svgFor(mi, trial, false, { ghost: showGhost && sheet && sheet !== trial ? sheet : 0 }), hint: guess(mi, trial), many: [] };
      }
    }, 16);
    return () => clearTimeout(raf);
  });
  let showGhost = $state(true);

  let skipped = $derived(sample?.skipped || []);
  let nCells = $derived(sample ? sample.cell_condition.length : 0);
  let allSame = $derived(markers.every((m) => num(m.cof) === trial));
</script>

<section class="card picker" class:folded={!open} class:full>
  <button type="button" class="phead" aria-expanded={open} onclick={() => (open = !open)}>
    <span class="chev" class:open aria-hidden="true">▸</span>
    <span class="ptext">
      <span class="ptitle"><svg class="icon" viewBox="0 0 24 24" width="20" height="20" aria-hidden="true"><path d="M2 20h20" stroke="currentColor" stroke-width="2" fill="none"/><path d="M3 19c2-1 3-10 5-10s3 7 5 7 2-12 4-12 3 14 4 15" stroke="currentColor" stroke-width="2" fill="none" stroke-linecap="round"/></svg>Try cofactors</span>
      <span class="hint">See how each cofactor squashes your cells before you run. Slide until the negatives sit together near zero and the positives stand clearly apart.</span>
    </span>
    <span class="ptoggle">{open ? "Hide" : "Show the histograms"}</span>
  </button>

  {#if open}
    {#if !markers.length}
      <p class="hint">No markers yet.</p>
    {:else if loading && !sample}
      <p class="hint">The marmots are fetching a sample of your cells…</p>
    {:else if failed}
      <p class="warn">The marmots couldn't read the cells for this. {failed}</p>
    {:else if sample}
      <div class="body" class:wide={seeAll}>
        <div class="list" role="listbox" aria-label="Markers" hidden={seeAll}>
          {#each markers as m, i (m.name)}
            <button type="button" role="option" aria-selected={!seeAll && i === current} class:on={!seeAll && i === current}
                    onclick={() => { current = i; seeAll = false; trial = num(m.cof) || trial; }}>
              <span>{m.name}</span><span class="cf">{m.cof ? fmt(m.cof) : "?"}</span>
            </button>
          {/each}
        </div>

        <div class="main">
          <div class="mhead">
            <h3>{seeAll ? "All markers" : cur?.name}</h3>
            <span class="hint">{seeAll ? (shared ? `All at ${fmt(trial)}. Drag the slider and watch them all move.` : "Each at its own cofactor. Click one to tune it.") : `${cur?.channel || ""} · ${fmt(nCells)} cells sampled from ${files.length - skipped.length} files`}</span>
            <button type="button" class="btn sm" class:pressed={seeAll} aria-pressed={seeAll} style="margin-left: auto" onclick={() => (seeAll = !seeAll)}>{seeAll ? "Back to one marker" : "See all"}</button>
            <button type="button" class="btn sm" class:pressed={full} aria-pressed={full} onclick={() => (full = !full)}>{full ? "Exit full screen" : "Full screen"}</button>
          </div>

          {#if !seeAll}{@html drawn.one}{/if}

          <div class="legend">
            {#if byCond}
              {#each order.filter((c) => sample.conditions.includes(c)) as c}<span><i style="background: {colours[c]}"></i>{c}</span>{/each}
            {:else}<span><i style="background: var(--teal)"></i>All cells</span>{/if}
            {#if !seeAll && showGhost && num(cur?.cof) && num(cur?.cof) !== trial}<span><i style="background: var(--faint)"></i>At the table's {fmt(cur.cof)}</span>{/if}
            <span class="hint">{trueSizes ? (seeAll ? "True sizes: every marker on one axis and one height." : "True sizes: each curve keeps its number of cells.") : "Each curve is scaled to the same height, so compare shapes rather than heights."}</span>
          </div>

          <div class="ctl">
            <label for="cfslide" class="hint">Cofactor</label>
            <input id="cfslide" type="range" min="0" max="1000" step="1" value={toS(trial)} disabled={seeAll && !shared}
                   oninput={(e) => (trial = fromS(Number(e.target.value)))} style="flex: 1 1 260px; accent-color: var(--teal)">
            <input type="text" inputmode="numeric" aria-label="Cofactor to try" value={trial} disabled={seeAll && !shared} style="width: 90px; text-align: right"
                   onchange={(e) => { const n = num(e.target.value); if (n) trial = n; }}>
          </div>
          <div class="ctl">
            <span class="presets">{#each PRESETS as p}<button type="button" class="btn sm" disabled={seeAll && !shared} onclick={() => (trial = p)}>{fmt(p)}</button>{/each}</span>
            <span style="flex: 1"></span>
            <label class="chkl"><input type="checkbox" bind:checked={byCond}> One line per condition</label>
            <label class="chkl"><input type="checkbox" bind:checked={trueSizes}> True sizes</label>
            {#if seeAll}
              <label class="chkl"><input type="checkbox" bind:checked={shared}> Same cofactor for all</label>
            {:else}
              <label class="chkl"><input type="checkbox" bind:checked={showGhost}> Show the table's value</label>
            {/if}
          </div>
          <div class="ctl">
            {#if seeAll}
              <button type="button" class="primary sm" disabled={!shared || allSame} onclick={() => setAll(String(trial))}>Use {fmt(trial)} for all {markers.length} markers</button>
            {:else}
              <button type="button" class="primary sm" disabled={num(cur?.cof) === trial} onclick={() => setCof(cur.name, String(trial))}>Use {fmt(trial)} for {cur?.name}</button>
              <button type="button" class="btn sm" disabled={!num(cur?.cof) || num(cur?.cof) === trial} onclick={() => (trial = num(cur.cof))}>Back to the table's {cur?.cof ? fmt(cur.cof) : ""}</button>
            {/if}
          </div>

          {#if !seeAll && drawn.hint}<div class="guess"><b>The marmots' rough guess:</b> {@html drawn.hint}</div>{/if}
          {#if seeAll && trueSizes}
            <p class="hint" style="margin: 0">{quantNorm
              ? "Quantile normalisation is on, so every marker is stretched to the same range before clustering and the maps. How wide a marker spreads here won't change how much it counts."
              : "Clustering and the maps use these values as they are, so markers that spread wider pull harder. A marker that dwarfs the rest may want a bigger cofactor, a titration, or a rethink of the panel."}</p>
          {/if}
          {#if seeAll}
            <div class="minis">
              {#each drawn.many as d, i (d.name)}
                <button type="button" class="mini" title="Open {d.name}" onclick={() => { current = i; seeAll = false; trial = num(markers[i].cof) || trial; }}>
                  <span class="mh"><b>{d.name}</b><span>{fmt(d.cof)}</span></span>
                  {@html d.svg}
                </button>
              {/each}
            </div>
          {/if}

          {#if skipped.length}<p class="hint">Left out of the sample, since they lack a marker or couldn't be read: {skipped.join(", ")}.</p>{/if}
          <p class="caveat">This is a guide only. Picking cofactors is a dark art of its own, so please see the
            <a href="https://github.com/peterleary/MARMOT/wiki/Cofactors" target="_blank" rel="noopener">Cofactors page on the MARMOT wiki</a>
            before trusting any hump. The report's Cofactor Histograms show all of your cells after QC.</p>
        </div>
      </div>
    {/if}
  {/if}
</section>

<style>
  .picker { display: flex; flex-direction: column; gap: 12px; }
  .phead { font: inherit; color: inherit; text-align: left; display: flex; align-items: flex-start; gap: 12px; width: 100%;
    background: none; border: none; padding: 0; cursor: pointer; }
  .ptext { flex: 1 1 auto; display: flex; flex-direction: column; gap: 4px; }
  .ptitle { font-size: 18px; font-weight: 600; color: var(--brown); display: inline-flex; align-items: center; gap: 8px; }
  .icon { color: var(--teal); }
  .picker.folded { background: var(--teal-tint); border-color: var(--teal-line); }
  .chev { display: inline-block; font-size: 14px; color: var(--teal); margin-top: 4px; transition: transform .15s; }
  .chev.open { transform: rotate(90deg); }
  .ptoggle { font-size: 13px; color: var(--teal-dk); font-weight: 600; white-space: nowrap; margin-top: 3px; }
  .phead:hover .ptoggle { text-decoration: underline; }
  .folded .ptoggle { background: var(--teal); color: #fff; padding: 8px 14px; border-radius: 8px; margin-top: 0; align-self: center; }
  .folded .phead:hover .ptoggle { background: var(--teal-dk); text-decoration: none; }
  .folded .chev { align-self: center; margin-top: 0; }
  .body { display: grid; grid-template-columns: minmax(180px, 230px) minmax(0, 1fr); gap: 18px; align-items: start; }
  .body.wide { grid-template-columns: minmax(0, 1fr); }
  .list[hidden] { display: none; }
  .picker.full { position: fixed; inset: 12px; z-index: 50; overflow: auto; margin: 0; box-shadow: 0 10px 40px rgba(46, 36, 28, 0.25); }
  .picker.full .list { max-height: calc(100vh - 200px); }
  .picker.full .main > :global(svg) { max-height: calc(100vh - 420px); }
  @media (max-width: 900px) { .body { grid-template-columns: 1fr; } .list { max-height: 180px; } }
  .list { display: flex; flex-direction: column; gap: 2px; max-height: 560px; overflow: auto; border: 1px solid var(--line); border-radius: 10px; padding: 4px; }
  .list button { font: inherit; font-size: 14px; display: flex; justify-content: space-between; gap: 8px; padding: 6px 10px; border: none;
    background: none; border-radius: 6px; cursor: pointer; color: var(--ink); text-align: left; }
  .list button:hover { background: var(--teal-tint); }
  .list button.on { background: var(--teal-bg); font-weight: 600; }
  .cf { color: var(--muted); font-variant-numeric: tabular-nums; }
  .main { min-width: 0; display: flex; flex-direction: column; gap: 8px; }
  .main :global(svg) { width: 100%; height: auto; display: block; }
  .mhead { display: flex; align-items: baseline; gap: 12px; flex-wrap: wrap; }
  .mhead h3 { margin: 0; font-size: 17px; color: var(--brown); }
  .legend { display: flex; gap: 6px 14px; flex-wrap: wrap; font-size: 13px; color: var(--muted); align-items: center; }
  .legend i { display: inline-block; width: 14px; height: 3px; vertical-align: middle; margin-right: 5px; }
  .ctl { display: flex; align-items: center; gap: 10px; flex-wrap: wrap; }
  .presets { display: flex; gap: 6px; flex-wrap: wrap; }
  .chkl { display: inline-flex; align-items: center; gap: 6px; font-size: 14px; color: var(--muted); }
  .pressed { background: var(--teal-bg); border-color: var(--teal-line); }
  .primary.sm { font-size: 13px; padding: 6px 12px; }
  .minis { display: grid; grid-template-columns: repeat(auto-fill, minmax(190px, 1fr)); gap: 8px; margin-top: 6px; }
  .mini { font: inherit; display: flex; flex-direction: column; gap: 2px; padding: 8px; text-align: left; border-radius: 10px;
    border: 1px solid var(--line); background: #fff; cursor: pointer; }
  .mini:hover { border-color: var(--teal-line); background: var(--teal-tint); }
  .mh { display: flex; justify-content: space-between; font-size: 13px; color: var(--muted); font-variant-numeric: tabular-nums; }
  .mh b { color: var(--brown); }
  .guess { font-size: 13px; padding: 8px 12px; border-radius: 8px; background: var(--teal-tint); border: 1px solid var(--teal-line); color: var(--teal-dk); }
  .caveat { font-size: 13px; color: var(--muted); margin: 4px 0 0; }
  .caveat a { color: var(--teal-dk); font-weight: 600; }
  .warn { margin: 0; font-size: 13px; padding: 8px 12px; border-radius: 8px; background: var(--amber-bg); color: var(--amber); }
</style>
