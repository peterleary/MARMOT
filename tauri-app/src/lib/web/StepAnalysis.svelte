<script module>
  // What this screen shows, kept for the session: which preset card is picked,
  // what Custom was filled in from, the open tab and how the map cells are set
  // (and which uploaded sheet the screen has already opened on, see below).
  // The settings themselves live in the sheet; without this, leaving the step
  // (say, to watch a run) and coming back showed "Custom, from Standard" again,
  // which looked as if the settings had been reset.
  const UI_KEY = "marmot-web-analysis-ui";
  function loadUi() {
    try { return { mode: "custom", base: "standard", tab: 0, cellMode: "same", ...JSON.parse(sessionStorage.getItem(UI_KEY) || "{}") }; }
    catch { return { mode: "custom", base: "standard", tab: 0, cellMode: "same" }; }
  }
  const ui = $state(loadUi());
</script>

<script>
  // Step 4: analysis settings and the pre-flight check. Custom is where you
  // start; a preset fills every setting in at once. The pre-flight is the
  // same check the desktop app runs, re-run as things change, and nothing
  // runs until it passes.
  import { metadata, fcsFolder, updateSetting, getSettingValue } from "../stores/metadata.js";
  import { packageStatus } from "../stores/pipeline.js";
  import { invoke, isLocal } from "../platform.js";
  import { fileCells } from "./cellCounts.js";
  import { STUDY, studyList, studyRowsBy, setStudyColumns, besideConditions, writeConditionsOrder } from "./sheet.js";
  import { get } from "svelte/store";
  import { STANDARD, PRESETS, isOn, kList, loadSaved, saveSaved, summarise, sheetSettings } from "./settings.js";

  let { go } = $props();

  const KEYS = Object.keys(STANDARD);
  let current = $derived(Object.fromEntries(KEYS.map((k) => [k, getSettingValue($metadata.pipeline_settings, k) ?? ""])));

  let saved = $state(loadSaved());
  // An uploaded metadata sheet is a card of its own, "Your sheet": its settings
  // as they arrived. Unlike the presets it opens on every setting.
  let presets = $derived({
    ...($sheetSettings ? { sheet: { name: "Your sheet", tag: "uploaded", time: $sheetSettings.name,
      blurb: "The settings in the metadata sheet you uploaded, just as they arrived.", values: { ...STANDARD, ...$sheetSettings.values } } } : {}),
    ...PRESETS,
    ...Object.fromEntries(saved.map((s, i) => [`saved${i}`, { name: s.name, tag: "saved by you", time: "Remembered in this browser",
      blurb: "Your own settings, remembered from an earlier run.", values: { ...STANDARD, ...s.values } }])),
  });

  // A sheet that has just arrived: open on it, once. A sheet that has gone
  // (Start again): back to where the screen normally starts.
  {
    const sheet = get(sheetSettings);
    if (sheet && ui.sheetStamp !== sheet.stamp) Object.assign(ui, { mode: "sheet", base: "sheet", sheetStamp: sheet.stamp });
    if (!sheet && ui.mode === "sheet") ui.mode = "custom";
    if (!sheet && ui.base === "sheet") ui.base = "standard";
  }
  // "custom", "sheet" or a preset id, and what the settings were filled in from (kept for the session, see above)
  let mode = $state(ui.mode);
  let base = $state(ui.base);
  function apply(values) { for (const k of KEYS) if ((current[k] ?? "") !== (values[k] ?? "")) updateSetting(k, values[k] ?? ""); }
  function pickPreset(id) { mode = id; if (id !== "custom") { base = id; apply(presets[id].values); } }
  function fillFrom(id) { base = id; mode = id === "sheet" ? "sheet" : "custom"; apply(presets[id].values); }
  let baseValues = $derived(presets[base]?.values || STANDARD);
  let changed = $derived(KEYS.filter((k) => String(current[k] ?? "") !== String(baseValues[k] ?? "")));

  // ── The settings, grouped ────────────────────────────────────────────
  const fileCols = $derived($metadata.file_data.headers.filter((h) => !["file_name", "sample_id", "condition"].includes(h)));
  const avail = (o) => !(o in $packageStatus) || $packageStatus[o] !== false;
  let groups = $derived([
    { title: "Cells and samples", blurb: "How much of each file the marmots read.", rows: [
      { k: "downsampleTo", kind: "text", label: "Cells per FCS file", hint: "Fewer is quicker. Leave blank for every cell.", ph: "every cell" },
      { k: "excludeTheseSamples", kind: "text", label: "Samples to leave out", hint: "Sample names, separated by commas.", ph: "none" } ] },
    { title: "Clustering", blurb: "Groups the cells into clusters. Several resolutions can be compared; one drives the rest of the report.", rows: [
      { k: "clusteringMethodToUse", kind: "select", label: "Method", hint: "The M versions are the marmots’ own fall-backs; please use and cite the originals.",
        opts: [["FlowSOM", "FlowSOM"], ["Rphenograph", "Rphenograph"], ["PARC", "PARC"], ["Mphenograph", "Mphenograph (fall-back)"], ["MfastPG", "MfastPG (fall-back)"], ["Mparc", "Mparc (fall-back)"]] },
      { k: "markersToClusterBy", kind: "select", label: "Markers to cluster by", hint: "All markers, or only the type or state ones from the Markers step.", opts: [["all", "all"], ["type", "type"], ["state", "state"]] },
      { k: "kValuesIWant", kind: "text", label: "Resolutions (k) to compare", hint: "Between 10 and 100. Even numbers for FlowSOM, odd for the PhenoGraph family." },
      { k: "knn", kind: "select", label: "Main k", hint: "Used for DA, DS and most figures.", opts: [...kList(current.kValuesIWant).map((x) => [x, x]),
          ...(kList(current.kValuesIWant).includes(current.knn) ? [] : [[current.knn, `${current.knn || "none"} (not one of the resolutions)`]])] } ] },
    { title: "Maps", blurb: "The report draws one map. UMAP is always made as well, so the Explorer has it too.", cells: true, rows: [
      { k: "dimRedMethodToUse", kind: "select", label: "Map in the report", hint: "PaCMAP and t-SNE are made only if picked here. t-SNE is slow on many cells.", opts: [["UMAP", "UMAP"], ["TSNE", "t-SNE"], ["pacmap", "PaCMAP"], ["Mpacmap", "Mpacmap (fall-back)"]] },
      { k: "markersToDimRedBy", kind: "select", label: "Markers for the maps", hint: "Usually the type markers.", opts: [["type", "type"], ["state", "state"], ["all", "all"]] } ] },
    { title: "Quality and batches", blurb: "Checks each file over time, and corrects for batches if you have them.", rows: [
      { k: "runQC", kind: "select", label: "Quality control", hint: "Flags unstable stretches of acquisition.", opts: [["PeacoQC", "PeacoQC"], ["FlowAI", "FlowAI"], ["None", "None"]] },
      { k: "useQC", kind: "switch", label: "Keep only the cells that pass QC", hint: "When off, QC is reported, but every cell is kept." },
      { k: "batchColumn", kind: "select", label: "Batch column", hint: "A column from Your data naming each sample’s batch.", opts: [["", "None"], ...fileCols.map((h) => [h, h])] } ] },
    { title: "scGate", blurb: "Gates cells by pairs of markers you name, such as Tregs by FoxP3 and CD25. Cells that pass a gate are kept, and each gets the best-scoring gate it passed.", pairs: true, rows: [
      { k: "runScGate", kind: "switch", label: "Run scGate on the marker pairs", hint: pairs.filter(pairOk).length ? "" : "Add a marker pair below first." } ] },
    { title: "Figures", blurb: "How the report and the saved figures look.", rows: [
      { k: "viridisColour", kind: "palette", label: "Expression palette", hint: "Colours for marker expression." },
      { k: "figureDPI", kind: "text", label: "Figure resolution (dpi)", hint: "Higher is sharper; the report gets bigger." },
      { k: "gimmePDFs", kind: "switch", label: "Save figures as PDFs", hint: "Beside the report, for papers." },
      { k: "greyscalePlots", kind: "switch", label: "Greyscale heatmaps", hint: "" },
      { k: "quantileNormaliseAll", kind: "switch", label: "Quantile-normalised values everywhere", hint: "When off, only where a figure needs it." } ] },
    { title: "The computer", blurb: isLocal ? "What this computer gives this run." : "What the server gives this run.", rows: [
      { k: "nCores", kind: "text", label: "Cores", hint: "" },
      { k: "ramPerCore", kind: "text", label: "Memory per core (GB)", hint: "" } ] },
  ]);
  // Every palette the pipeline knows (the template's list)
  const PALETTES = [
    ["Viridis", ["magma", "inferno", "plasma", "viridis", "cividis", "rocket", "mako", "turbo"]],
    ["Scico", ["bam", "berlin", "brocO", "corkO", "lapaz", "lisbon", "romaO", "vikO"]],
    ["Diverging", ["BrBG", "PiYG", "PRGn", "PuOr", "RdBu", "RdGy", "RdYlBu", "RdYlGn", "Spectral"]],
    ["Just for fun", ["Marmot", "Swiss", "Lucky"]],
  ];
  const wasText = (r, v) => r.kind === "switch" ? (isOn(v) ? "on" : "off")
    : r.kind === "select" ? ((r.opts.find((o) => o[0] === v) || [v, v])[1] || "none") : (v === "" ? "blank" : v);

  // ── The settings as tabs ─────────────────────────────────────────────
  let tab = $state(ui.tab);
  $effect(() => {
    Object.assign(ui, { mode, base, tab, cellMode });
    try { sessionStorage.setItem(UI_KEY, JSON.stringify({ mode, base, tab, cellMode, sheetStamp: ui.sheetStamp })); } catch { /* fine */ }
  });
  const changedIn = (g) => g.rows.filter((r) => changed.includes(r.k)).length;

  // ── Cells shown in the maps (Study Data "Cells per condition in UMAPs etc.") ──
  // The sheet holds, per condition, the cells to take from EACH sample, as a
  // number or simple sum (the pipeline evaluates "2000/4"). The screen speaks
  // in cells per condition and writes them as total/samples. A wholly blank
  // column means every cell (the pipeline's own reading), and it stays blank
  // until a number is chosen here: opening this step writes nothing.
  let condRows = $derived(studyRowsBy($metadata, STUDY.order, [STUDY.cells]));   // each condition with the entry on its own row
  let conds = $derived(condRows.map((r) => r[0]));
  let samplesIn = $derived.by(() => {
    const fd = $metadata.file_data, ci = fd.headers.indexOf("condition"), out = {};
    for (const r of fd.rows) { const c = (r[ci] || "").trim(); if (c) out[c] = (out[c] || 0) + 1; }
    return out;
  });
  let cellsRaw = $derived(condRows.map((r) => r[1]));
  const totalFrom = (v, n) => {
    v = (v || "").trim(); let m;
    if ((m = v.match(/^(\d+)\s*\/\s*(\d+)$/))) return Math.round((Number(m[1]) / Number(m[2])) * n);
    if ((m = v.match(/^\d+$/))) return Number(v) * n;
    return null;
  };
  let cellTotals = $derived(conds.map((c, i) => totalFrom(cellsRaw[i], samplesIn[c] || 1)));
  let everyCell = $derived(cellsRaw.every((v) => !v));
  // "same" is the default; "different" only when the sheet already differs
  let cellMode = $state(ui.cellMode);
  $effect(() => { if (!everyCell && new Set(cellTotals).size > 1) cellMode = "different"; });
  function writeCells(totals) {
    // written with the order (and the colours), so each entry stays on its condition's row
    const beside = besideConditions($metadata);
    writeConditionsOrder($metadata, conds, Object.fromEntries(conds.map((c, i) => [c, { ...beside[c], cells: totals[i] ? `${totals[i]}/${samplesIn[c] || 1}` : "" }])));
  }

  // Cells in each file, from the FCS headers (before QC). The pipeline takes
  // up to total/samples cells from each sample, or all of a smaller one, so
  // from these we can say how much of each condition the maps will show.
  // (counts from cellCounts.js, shared with the Ready to run panel)
  let perFile = $derived(Number(String(current.downsampleTo || "").replace(/[^0-9]/g, "")) || Infinity);
  let sampleCells = $derived.by(() => {
    const fd = $metadata.file_data, fi = fd.headers.indexOf("file_name"), ci = fd.headers.indexOf("condition"), out = {};
    for (const r of fd.rows) {
      const c = (r[ci] || "").trim(), n = $fileCells[(r[fi] || "").trim()];
      if (c && n != null) (out[c] ||= []).push(Math.min(n, perFile));
    }
    return out;
  });
  let haveCounts = $derived(conds.length > 0 && conds.every((c) => (sampleCells[c] || []).length));
  const shownOf = (c, total) => (sampleCells[c] || []).reduce((s, n) => s + Math.min(n, Math.floor(total / ((sampleCells[c] || []).length || 1))), 0);
  const availOf = (c) => (sampleCells[c] || []).reduce((s, n) => s + n, 0);
  let sliderMax = $derived(haveCounts ? Math.max(2000, Math.ceil(Math.max(...conds.map(availOf)) / 1000) * 1000) : 40000);
  const stepOf = (max) => (max > 200000 ? 1000 : max > 40000 ? 500 : 100);
  const fmtN = (n) => Math.round(n).toLocaleString("en-GB");
  const readN = (x) => { const n = Math.round(Number(String(x).replace(/[^0-9.]/g, ""))); return n > 0 ? n : null; };
  let defaultTotal = $derived(haveCounts ? Math.min(10000, Math.floor(Math.min(...conds.map(availOf)) / 100) * 100 || 100) : 10000);

  // The curve: share of each condition shown as the cells per condition grow
  const CW = 420, CH = 150, CL = 36, CB = 22;
  let curves = $derived.by(() => {
    if (!haveCounts) return [];
    return conds.map((c) => {
      const a = availOf(c) || 1, pts = [];
      for (let k = 0; k <= 60; k++) { const t = (k / 60) * sliderMax; pts.push([t, shownOf(c, t) / a]); }
      return { c, d: pts.map(([t, f], k) => `${k ? "L" : "M"}${(CL + (t / sliderMax) * (CW - CL - 6)).toFixed(1)},${(6 + (1 - f) * (CH - CB - 6)).toFixed(1)}`).join("") };
    });
  });
  const cx = (t) => CL + (Math.min(t, sliderMax) / sliderMax) * (CW - CL - 6);
  const CURVE_COLS = ["#2E7D79", "#C0622B", "#6B5CA5", "#B08A1E", "#3F6FB0", "#A23B72", "#5A8F3D", "#7A5C45"];

  // ── Marker pairs (Study Data "Marker Pairs", "Name: Marker1 Marker2") ──
  let markerNames = $derived(studyList($metadata, STUDY.include));
  // The screen keeps its own list, so a pair still being filled in stays on
  // screen; only complete pairs (a name and two different markers) go into
  // the sheet, since the pipeline can't read an unfinished one.
  const readPairs = () => studyList($metadata, STUDY.pairs).map((t) => {
    const [name, rest = ""] = t.split(/:\s*/);
    const [a = "", b = ""] = rest.trim().split(/\s+/);
    return { name: name.trim(), a, b };
  });
  let pairs = $state(readPairs());
  const pairOk = (p) => !!(p.name.trim() && p.a && p.b && p.a !== p.b);
  function writePairs(list) {
    pairs = list;
    setStudyColumns({ [STUDY.pairs]: list.filter(pairOk).map((p) => `${p.name.trim()}: ${p.a} ${p.b}`) });
    if (!list.filter(pairOk).length && isOn(current.runScGate)) updateSetting("runScGate", "FALSE");
  }
  function setPair(i, field, value) { writePairs(pairs.map((p, k) => (k === i ? { ...p, [field]: value } : p))); }
  function addPair() { pairs = [...pairs, { name: "", a: "", b: "" }]; }
  function dropPair(i) { writePairs(pairs.filter((_, k) => k !== i)); }

  // ── Remember these settings ──────────────────────────────────────────
  let remember = $state(false);
  let saveName = $state("My usual");
  function rememberNow() {
    const name = saveName.trim() || "My usual";
    const list = [...saved.filter((s) => s.name !== name), { name, values: { ...current } }];
    saved = list; saveSaved(list);
  }

</script>

<div>
  <h1>Analysis</h1>
  <p class="lede">Set every option yourself, or let a preset decide how hard the marmots work.</p>
</div>

<div class="presets">
  <button type="button" class="preset" class:on={mode === "custom"} aria-pressed={mode === "custom"} onclick={() => pickPreset("custom")}>
    <span class="ptop"><span class="pname">Custom</span><span class="pill" style="background: var(--brown); color: #fff">every option</span></span>
    <span class="hint">Set each option yourself, filled in from {presets[base]?.name || "Standard"} to start with.</span>
    <span class="ptime">You decide</span>
  </button>
  {#each Object.entries(presets) as [id, p]}
    <button type="button" class="preset" class:on={mode === id} class:saved={id.startsWith("saved")} aria-pressed={mode === id} onclick={() => pickPreset(id)}>
      <span class="ptop"><span class="pname">{p.name}</span>
        <span class="pill" style={p.tag === "proposed" ? "background: var(--amber-bg); color: var(--amber)" : p.tag === "saved by you" ? "background: var(--soft); color: var(--brown)" : "background: var(--teal-bg); color: var(--teal-dk)"}>{p.tag}</span></span>
      <span class="hint">{p.blurb}</span>
      <span class="ptime" title={id === "sheet" ? p.time : null}>{p.time}</span>
    </button>
  {/each}
</div>

<div class="cols">
  <section class="card settings">
    {#if mode !== "custom" && mode !== "sheet"}
      <h2 style="margin-top: 6px">What {presets[mode].name} sets</h2>
      {#each summarise(current) as [label, value]}
        <div class="sum"><span class="hint" style="font-size: 14px">{label}</span><span style="font-weight: 500; text-align: right">{value}</span></div>
      {/each}
      <p class="hint" style="margin-top: 10px">UMAP and t-SNE are always made too, for the Explorer.</p>
      <button type="button" class="lnk" style="margin-top: 12px; font-size: 14px" onclick={() => (mode = "custom")}>Start from {presets[mode].name} and change anything</button>
    {:else}
      <div class="shead">
        <div>
          <h2 style="margin: 0">Every setting</h2>
          <p class="hint" style="margin-top: 2px">Filled in from {presets[base]?.name}. Anything you change is marked.</p>
        </div>
        <span class="sctl">
          <label for="fillFrom" class="hint">Fill in from</label>
          <select id="fillFrom" value={base} onchange={(e) => fillFrom(e.target.value)} style="font-size: 13px; padding: 5px 8px">
            {#each Object.entries(presets) as [id, p]}<option value={id}>{p.name}</option>{/each}
          </select>
          <span class="pill" style={changed.length ? "background: var(--teal-bg); color: var(--teal-dk)" : "background: var(--soft); color: var(--muted)"}>
            {changed.length === 0 ? "Nothing changed" : changed.length === 1 ? "1 changed" : `${changed.length} changed`}</span>
          {#if changed.length}<button type="button" class="lnk" onclick={() => apply(baseValues)}>Undo all</button>{/if}
        </span>
      </div>

      <div class="tabs" role="tablist" aria-label="Settings">
        {#each groups as g, i}
          {@const n = changedIn(g)}
          <button type="button" role="tab" class="tab" class:on={tab === i} aria-selected={tab === i} onclick={() => (tab = i)}>
            {g.title}{#if n}<span class="tn" title="{n} changed">{n}</span>{/if}
          </button>
        {/each}
      </div>
      {#each [groups[tab]] as g (g.title)}
        <div class="sgrp" role="tabpanel">
          <p class="hint gblurb">{g.blurb}</p>
          <div class="srows">
            {#each g.rows as r}
              {@const v = current[r.k] ?? ""}
              {@const was = baseValues[r.k] ?? ""}
              {@const isChanged = String(v) !== String(was)}
              <div class="srow" class:changed={isChanged}>
                <div class="slabel">
                  <label for="set-{r.k}" style="font-size: 14px; font-weight: 500">{r.label}</label>
                  {#if r.hint || isChanged}<div class="hint" style="font-size: 12px; margin-top: 2px">{r.hint}{#if isChanged} In {presets[base]?.name} it is {wasText(r, was)}.{/if}</div>{/if}
                </div>
                <div class="ctl">
                  {#if r.kind === "select"}
                    <select id="set-{r.k}" value={v} onchange={(e) => updateSetting(r.k, e.target.value)}>
                      {#each r.opts as [ov, ol]}<option value={ov} disabled={!avail(ov)}>{ol}{avail(ov) ? "" : " (not installed)"}</option>{/each}
                    </select>
                  {:else if r.kind === "palette"}
                    <select id="set-{r.k}" value={v} onchange={(e) => updateSetting(r.k, e.target.value)}>
                      {#each PALETTES as [group, names]}<optgroup label={group}>{#each names as x}<option value={x}>{x}</option>{/each}</optgroup>{/each}
                    </select>
                  {:else if r.kind === "text"}
                    <input id="set-{r.k}" type="text" value={v} placeholder={r.ph || ""} oninput={(e) => updateSetting(r.k, e.target.value)}>
                  {:else}
                    <span class="swwrap">{isOn(v) ? "On" : "Off"}
                      <button type="button" id="set-{r.k}" class="sw" role="switch" aria-checked={isOn(v)} aria-label={r.label}
                              class:on={isOn(v)} disabled={r.k === "runScGate" && !isOn(v) && !pairs.filter(pairOk).length}
                              onclick={() => updateSetting(r.k, isOn(v) ? "FALSE" : "TRUE")}><span></span></button></span>
                  {/if}
                </div>
              </div>
            {/each}
            {#if g.cells}
              <div class="pairs">
                <div class="phead2"><b>Cells shown in the maps</b><span class="hint">Clustering and the tests always use every cell. This only thins out the maps, so no condition crowds out the others.</span></div>
                {#if !conds.length}
                  <p class="hint" style="margin: 0">Set your conditions on the Groups step first.</p>
                {:else}
                  <div class="cmode">
                    <label class="chkl"><input type="radio" name="cmode" checked={!everyCell && cellMode === "same"} onchange={() => { cellMode = "same"; writeCells(conds.map(() => (!everyCell && cellTotals[0]) || defaultTotal)); }}> The same for every condition</label>
                    <label class="chkl"><input type="radio" name="cmode" checked={!everyCell && cellMode === "different"} onchange={() => { cellMode = "different"; if (everyCell) writeCells(conds.map(() => defaultTotal)); }}> Different per condition</label>
                    <label class="chkl"><input type="radio" name="cmode" checked={everyCell} onchange={() => writeCells([])}> Every cell</label>
                  </div>
                  {#if !everyCell}
                    <div class="cgrid">
                      <div>
                        {#if cellMode === "same"}
                          <div class="cline">
                            <input type="range" min="100" max={sliderMax} step={stepOf(sliderMax)} value={Math.min(cellTotals[0] || defaultTotal, sliderMax)} aria-label="Cells per condition (slider)"
                                   oninput={(e) => writeCells(conds.map(() => Number(e.target.value)))} style="flex: 1 1 220px; accent-color: var(--teal)">
                            <span class="numwrap"><input class="numin" type="text" inputmode="numeric" aria-label="Cells per condition" value={cellTotals[0] || ""}
                                   onchange={(e) => { const n = readN(e.target.value); if (n) writeCells(conds.map(() => n)); else e.target.value = cellTotals[0] || ""; }}> per condition</span>
                          </div>
                        {:else}
                          {#each conds as c, i}
                            <div class="cline">
                              <span class="cname"><i style="background:{CURVE_COLS[i % CURVE_COLS.length]}"></i>{c}</span>
                              <input type="range" min="100" max={sliderMax} step={stepOf(sliderMax)} value={Math.min(cellTotals[i] || defaultTotal, sliderMax)} aria-label="Cells for {c} (slider)"
                                     oninput={(e) => writeCells(conds.map((_, k) => (k === i ? Number(e.target.value) : cellTotals[k] || defaultTotal)))} style="flex: 1 1 180px; accent-color: var(--teal)">
                              <span class="numwrap"><input class="numin" type="text" inputmode="numeric" aria-label="Cells for {c}" value={cellTotals[i] || ""}
                                     onchange={(e) => { const n = readN(e.target.value); if (n) writeCells(conds.map((_, k) => (k === i ? n : cellTotals[k] || defaultTotal))); else e.target.value = cellTotals[i] || ""; }}></span>
                            </div>
                          {/each}
                        {/if}
                        <p class="hint" style="margin: 4px 0 0">Each condition's number is shared equally between its samples. A sample with fewer cells than its share gives all it has.</p>
                        <table class="ctab">
                          <thead><tr><th>Condition</th><th>Samples</th><th>Cells in the files</th><th>Shown in the maps</th><th>Share shown</th></tr></thead>
                          <tbody>
                            {#each conds as c, i}
                              {@const avail = availOf(c)}
                              {@const asked = cellTotals[i] || 0}
                              {@const shown = haveCounts ? shownOf(c, asked) : null}
                              <tr><td><span class="cname"><i style="background:{CURVE_COLS[i % CURVE_COLS.length]}"></i>{c}</span></td>
                                <td class="hint">{samplesIn[c] || 0}</td>
                                <td class="hint">{haveCounts ? fmtN(avail) : "…"}</td>
                                <td class:short={shown != null && shown < asked}>{shown == null ? fmtN(asked) : fmtN(shown)}{#if shown != null && shown < asked}<span class="hint">&nbsp;of {fmtN(asked)}</span>{/if}</td>
                                <td>{shown == null || !avail ? "?" : `${Math.round((100 * shown) / avail)}%`}</td></tr>
                            {/each}
                          </tbody>
                        </table>
                        {#if haveCounts && conds.some((c, i) => shownOf(c, cellTotals[i] || 0) < (cellTotals[i] || 0))}
                          <p class="hint" style="margin: 6px 0 0">Orange: some of its samples are small, so that condition shows fewer cells than you asked for.</p>
                        {/if}
                        {#if haveCounts}<p class="hint" style="margin: 2px 0 0">Counts are from the file headers, before QC.</p>{/if}
                      </div>
                      {#if haveCounts}
                        <figure class="curve" aria-label="Share of each condition shown, by cells per condition">
                          <svg viewBox="0 0 {CW} {CH}">
                            {#each [0, 0.5, 1] as f}
                              <line x1={CL} x2={CW - 6} y1={6 + (1 - f) * (CH - CB - 6)} y2={6 + (1 - f) * (CH - CB - 6)} stroke="var(--soft)" />
                              <text x={CL - 6} y={10 + (1 - f) * (CH - CB - 6)} text-anchor="end" font-size="11" fill="var(--faint)">{f * 100}%</text>
                            {/each}
                            {#each curves as k, i}
                              <path d={k.d} fill="none" stroke={CURVE_COLS[i % CURVE_COLS.length]} stroke-width="2" />
                            {/each}
                            {#each conds as c, i}
                              {#if cellMode === "different" || i === 0}
                                <line x1={cx(cellTotals[i] || 0)} x2={cx(cellTotals[i] || 0)} y1="6" y2={CH - CB} stroke={cellMode === "same" ? "var(--brown)" : CURVE_COLS[i % CURVE_COLS.length]} stroke-dasharray="3 3" />
                              {/if}
                            {/each}
                            <text x={CL} y={CH - 6} font-size="11" fill="var(--faint)">0</text>
                            <text x={CW - 6} y={CH - 6} font-size="11" fill="var(--faint)" text-anchor="end">{fmtN(sliderMax)}</text>
                            <text x={(CL + CW) / 2} y={CH - 6} font-size="11" fill="var(--muted)" text-anchor="middle">cells per condition you ask for</text>
                          </svg>
                          <figcaption class="hint">The share of each condition's cells the maps would show, for every number you could pick. The dashed line is your pick. Once a line flattens, more cells add little.</figcaption>
                        </figure>
                      {/if}
                    </div>
                  {/if}
                {/if}
              </div>
            {/if}
            {#if g.pairs}
              <div class="pairs">
                <div class="phead2"><b>Marker pairs</b><span class="hint">A name, and the two markers that define it.</span></div>
                {#each pairs as p, i}
                  <div class="pair" class:bad={!pairOk(p)}>
                    <input type="text" aria-label="Name of pair {i + 1}" value={p.name} placeholder="e.g. Tregs" oninput={(e) => setPair(i, "name", e.target.value.replace(/:/g, ""))}>
                    <select aria-label="First marker of {p.name || `pair ${i + 1}`}" value={p.a} onchange={(e) => setPair(i, "a", e.target.value)}>
                      <option value="">First marker…</option>
                      {#each markerNames as m}<option value={m}>{m}</option>{/each}
                      {#if p.a && !markerNames.includes(p.a)}<option value={p.a}>{p.a} (not one of your markers)</option>{/if}
                    </select>
                    <select aria-label="Second marker of {p.name || `pair ${i + 1}`}" value={p.b} onchange={(e) => setPair(i, "b", e.target.value)}>
                      <option value="">Second marker…</option>
                      {#each markerNames as m}<option value={m}>{m}</option>{/each}
                      {#if p.b && !markerNames.includes(p.b)}<option value={p.b}>{p.b} (not one of your markers)</option>{/if}
                    </select>
                    <button type="button" class="lnk" aria-label="Remove {p.name || `pair ${i + 1}`}" onclick={() => dropPair(i)}>Remove</button>
                  </div>
                {:else}
                  <p class="hint" style="margin: 0">No marker pairs yet.</p>
                {/each}
                <button type="button" class="btn sm" style="align-self: flex-start" onclick={addPair}>Add a marker pair</button>
                {#if pairs.some((p) => !pairOk(p))}<p class="hint" style="margin: 0; color: var(--amber)">Each pair needs a name and two different markers. Unfinished pairs aren't used.</p>{/if}
              </div>
            {/if}
          </div>
        </div>
      {/each}

      <div class="remember">
        <label class="chkl"><input type="checkbox" bind:checked={remember}> Remember these settings</label>
        {#if remember}
          <label for="pname" class="hint">as</label>
          <input id="pname" type="text" bind:value={saveName} style="width: 170px">
          <button type="button" class="btn sm" onclick={rememberNow}>Remember</button>
          <span class="hint">They appear beside the presets next time, in this browser.</span>
        {/if}
      </div>
    {/if}
  </section>

</div>

<div class="footer">
  <button type="button" class="back" onclick={() => go(3)}>Back</button>
</div>

<style>
  .presets { display: grid; grid-template-columns: repeat(auto-fit, minmax(190px, 1fr)); gap: 12px; }
  .preset { font: inherit; text-align: left; cursor: pointer; border-radius: 12px; padding: 16px 18px; background: #fff;
    border: 1px solid var(--line); display: flex; flex-direction: column; gap: 6px; color: var(--ink); }
  .preset.saved { border-style: dashed; border-color: #B5A595; }
  .preset.on { border: 2px solid var(--teal); padding: 15px 17px; }
  .ptop { display: flex; align-items: center; gap: 8px; width: 100%; }
  .pname { font-size: 16px; font-weight: 600; }
  .ptop .pill { margin-left: auto; font-size: 11px; padding: 2px 8px; }
  .ptime { font-size: 12px; color: var(--brown); overflow: hidden; text-overflow: ellipsis; white-space: nowrap; max-width: 100%; }
  .cols { display: flex; flex-wrap: wrap; gap: 20px; align-items: flex-start; }
  .settings { flex: 999 1 460px; min-width: 0; padding: 6px 18px 16px; }
  .sum { display: flex; justify-content: space-between; gap: 12px; padding: 9px 0; border-bottom: 1px solid var(--soft); font-size: 14px; }
  .shead { display: flex; align-items: center; gap: 12px; flex-wrap: wrap; padding: 12px 0 14px; }
  .sctl { margin-left: auto; display: flex; align-items: center; gap: 10px; flex-wrap: wrap; }
  .tabs { display: flex; flex-wrap: wrap; gap: 4px; border-bottom: 1px solid var(--line); }
  .tab { font: inherit; font-size: 14px; padding: 9px 14px; border: none; background: none; color: var(--muted); cursor: pointer;
    border-bottom: 2px solid transparent; margin-bottom: -1px; display: inline-flex; align-items: center; gap: 6px; }
  .tab:hover { color: var(--ink); }
  .tab.on { color: var(--brown); font-weight: 600; border-bottom-color: var(--teal); }
  .tn { font-size: 11px; font-weight: 600; min-width: 18px; height: 18px; padding: 0 5px; border-radius: 999px; background: var(--teal-bg); color: var(--teal-dk);
    display: inline-flex; align-items: center; justify-content: center; box-sizing: border-box; }
  .sgrp { padding: 16px 0 6px; display: flex; flex-direction: column; gap: 10px; min-height: 260px; }
  .gblurb { margin: 0 12px; max-width: 75ch; }
  .pairs { margin-top: 8px; padding: 14px 12px 4px; border-top: 1px solid var(--soft); display: flex; flex-direction: column; gap: 8px; }
  .cmode, .cline { display: flex; align-items: center; gap: 16px; flex-wrap: wrap; }
  .ctab { border-collapse: collapse; font-size: 14px; }
  .ctab th { text-align: left; font-size: 12px; font-weight: 600; color: var(--muted); padding: 6px 12px 6px 0; white-space: nowrap; }
  .ctab td { padding: 4px 12px 4px 0; font-variant-numeric: tabular-nums; }
  .ctab { margin-top: 10px; }
  .ctab td.short { color: var(--amber); font-weight: 600; }
  .cgrid { display: grid; grid-template-columns: minmax(0, 1fr) minmax(0, 440px); gap: 20px; align-items: start; }
  @media (max-width: 1000px) { .cgrid { grid-template-columns: 1fr; } }
  .cline { margin-bottom: 6px; }
  .cname { display: inline-flex; align-items: center; gap: 6px; min-width: 110px; font-size: 14px; }
  .cname i { width: 10px; height: 10px; border-radius: 50%; display: inline-block; }
  .numwrap { display: inline-flex; align-items: center; gap: 8px; font-size: 14px; white-space: nowrap; }
  .numin { width: 96px; text-align: right; font-weight: 600; font-variant-numeric: tabular-nums; }
  .curve { margin: 0; }
  .curve svg { width: 100%; height: auto; display: block; }
  .phead2 { display: flex; align-items: baseline; gap: 10px; flex-wrap: wrap; font-size: 14px; }
  .pair { display: grid; grid-template-columns: minmax(120px, 1.2fr) minmax(110px, 1fr) minmax(110px, 1fr) auto; gap: 8px; align-items: center; }
  .pair.bad input:placeholder-shown, .pair.bad select:invalid { border-color: #D9A47E; }
  @media (max-width: 640px) { .pair { grid-template-columns: 1fr 1fr; } }
  .srows { display: flex; flex-direction: column; gap: 2px; min-width: 0; }
  .srow { display: flex; align-items: center; gap: 16px; padding: 9px 12px; border-radius: 8px; border-left: 3px solid transparent; }
  .srow:hover { background: #FAF7F2; }
  .srow.changed { border-left-color: var(--teal); }
  .slabel { flex: 1 1 auto; min-width: 0; }
  .ctl { flex: 0 0 240px; display: flex; justify-content: flex-end; }
  .ctl select, .ctl input { width: 100%; box-sizing: border-box; }
  .swwrap { display: inline-flex; align-items: center; gap: 10px; font-size: 13px; color: var(--muted); }
  .sw { position: relative; width: 40px; height: 22px; border-radius: 999px; border: none; cursor: pointer; padding: 0; background: var(--line2); }
  .sw.on { background: var(--teal); }
  .sw span { position: absolute; top: 3px; left: 3px; width: 16px; height: 16px; border-radius: 50%; background: #fff;
    box-shadow: 0 1px 2px rgba(0,0,0,.25); transition: left .15s; }
  .sw.on span { left: 21px; }
  .remember { margin-top: 18px; padding: 14px 16px; border-radius: 10px; background: var(--soft); display: flex; align-items: center; gap: 12px; flex-wrap: wrap; }
  .chkl { display: inline-flex; align-items: center; gap: 8px; font-size: 14px; }
</style>
