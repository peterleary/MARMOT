<script>
  // The ready-to-run panel: the numbers, the pre-flight check (re-run as the
  // setup changes) and the Run button. It sits in the same place on the first
  // four steps, so the run is always one click away once everything passes.
  import { metadata, fcsFolder, runName, preflightReport, getSettingValue } from "../stores/metadata.js";
  import { fileCells } from "./cellCounts.js";
  import { invoke, fileUrl, isLocal, revealPath } from "../platform.js";
  import { STUDY, studyList, studyRowsBy, markerUse } from "./sheet.js";
  import { runNameProblem } from "./run.js";
  import { checkUploadFolder, clearedOut, pending, uploadedFcs } from "../utils/web-upload.js";

  import { pipelineState, marmotInstalled, rChecked, packageStatus } from "../stores/pipeline.js";

  let { startRun, seeRun, install } = $props();
  // This computer has no MARMOT R package the app can run (none, or a 1.x
  // one, which stops on the sheet this app writes): install before running
  let needsMarmot = $derived(isLocal && $rChecked && !$marmotInstalled);
  // One run at a time: while one is going, the button leads back to it
  let running = $derived($pipelineState === "running");

  // ── Cells: from the file headers, before QC ─────────────────────────
  const setting = (k) => String(getSettingValue($metadata.pipeline_settings, k) ?? "").trim();
  let cells = $derived.by(() => {
    const fd = $metadata.file_data, fi = fd.headers.indexOf("file_name"), si = fd.headers.indexOf("sample_id");
    const left = new Set(setting("excludeTheseSamples").split(",").map((x) => x.trim()).filter(Boolean));
    const cap = Number(setting("downsampleTo").replace(/[^0-9]/g, "")) || Infinity;
    let inFiles = 0, analysed = 0, known = 0, rows = 0;
    for (const r of fd.rows) {
      if (left.has((r[si] || "").trim())) continue;
      rows++;
      const n = $fileCells[(r[fi] || "").trim()];
      if (n == null) continue;
      known++; inFiles += n; analysed += Math.min(n, cap);
    }
    return { inFiles, analysed, capped: cap !== Infinity && analysed < inFiles, cap, complete: rows > 0 && known === rows, left: left.size };
  });
  // Slow combinations on large data, from timings we measured: Mparc took
  // about 4 to 6 minutes per resolution on a million cells on a laptop
  // (1,000,000 synthetic cells, one population of half the cells); maps from
  // every cell, and tSNE above all, can take hours. A guide, not a promise.
  let slow = $derived.by(() => {
    const out = [];
    if (!cells.complete) return out;
    const n = cells.analysed, ks = setting("kValuesIWant").split(",").map((x) => x.trim()).filter(Boolean).length || 1;
    if (setting("clusteringMethodToUse") === "Mparc" && n >= 300000) {
      const lo = Math.max(1, Math.round((4 * n * ks) / 1e6)), hi = Math.max(lo + 1, Math.round((8 * n * ks) / 1e6));
      out.push(`Mparc on ${big(n)} cells with ${ks} resolution${ks === 1 ? "" : "s"} may take roughly ${lo} to ${hi} minutes${isLocal ? "" : ", more on a busy server"}. MfastPG, FlowSOM or the Python PARC are much quicker.`);
    }
    const everyCell = studyRowsBy($metadata, STUDY.order, [STUDY.cells]).every(([, v]) => !v);
    if (everyCell && n >= 500000) {
      out.push(`The maps are set to use every cell (${big(n)}), which can take a long time. Choosing how many cells the maps show (Analysis, Maps tab) keeps it quick, and clustering still uses every cell.`);
    }
    if (setting("dimRedMethodToUse") === "TSNE" && n >= 200000) {
      out.push("tSNE is the slowest map to make. UMAP or PaCMAP are much quicker.");
    }
    return out;
  });
  const big = (n) => n >= 1e6 ? `${(n / 1e6).toFixed(n >= 1e7 ? 0 : 1)} million` : Math.round(n).toLocaleString("en-GB");

  // ── Pre-flight: re-run as the setup changes ──────────────────────────
  let checking = $state(false);
  let pfError = $state("");
  let timer;
  let asked = 0;   // counts the checks sent, so only the answer to the latest one is used
  $effect(() => {
    const m = $metadata, folder = $fcsFolder;
    $uploadedFcs;   // (again when files come or go, whatever the sheet says)
    clearTimeout(timer);
    // an answer still on its way is for an older setup: disown it
    const mine = ++asked;
    pfError = "";
    if (!folder) { checking = false; return; }
    // files still to upload: what is on the server is not yet what will be analysed
    if ($pending.length) { checking = false; preflightReport.set(null); return; }
    checking = true;
    timer = setTimeout(async () => {
      try {
        const report = await invoke("check_metadata", { metadata: m, fcsFolder: folder });
        if (mine === asked) preflightReport.set(report);
      } catch (e) {
        if (mine !== asked) return;
        preflightReport.set(null);
        // the folder may have gone in the nightly clear-out, which has its own message
        if (await checkUploadFolder() && mine === asked) pfError = String(e.message || e);
      } finally { if (mine === asked) checking = false; }
    }, 500);
    // (also when the panel goes away, so a late answer is not used)
    return () => { clearTimeout(timer); asked++; };
  });
  // The checks name settings by their sheet variables; say them as this screen does
  const WORDS = { knn: "Main k", kValuesIWant: "Resolutions (k)", downsampleTo: "Cells per FCS file",
    clusteringMethodToUse: "Clustering method", markersToClusterBy: "Markers to cluster by", dimRedMethodToUse: "Map in the report",
    markersToDimRedBy: "Markers for the maps", runQC: "Quality control", useQC: "Keep only QC-passed cells", runScGate: "scGate",
    excludeTheseSamples: "Samples to leave out", viridisColour: "Expression palette", figureDPI: "Figure resolution",
    nCores: "Cores", ramPerCore: "Memory per core", batchColumn: "Batch column", gimmePDFs: "PDF figures" };
  const plain = (t) => String(t ?? "").replace(/\b(knn|kValuesIWant|downsampleTo|clusteringMethodToUse|markersToClusterBy|dimRedMethodToUse|markersToDimRedBy|runQC|useQC|runScGate|excludeTheseSamples|viridisColour|figureDPI|nCores|ramPerCore|batchColumn|gimmePDFs)\b/g, (m) => WORDS[m]);
  let report = $derived($preflightReport);
  let checks = $derived((report?.checks || []).filter((c) => c.status !== "skip"));
  let fails = $derived(checks.filter((c) => c.status === "fail"));
  let warns = $derived(checks.filter((c) => c.status === "warn"));
  let pfOk = $derived(!!report && fails.length === 0 && !checking && !pfError);
  let nameProblem = $derived(runNameProblem($runName));
  let runError = $state("");
  async function run() {
    runError = "";
    try { await startRun(); }
    catch (e) {
      // if the nightly clear-out took the files, that is said instead (below, and on Your data)
      if (await checkUploadFolder()) runError = "The run could not start. " + (e.message || e);
    }
  }
  let showAll = $state(false);

  // ── Ready-to-run numbers ─────────────────────────────────────────────
  let markerTypes = $derived(studyRowsBy($metadata, STUDY.include, [STUDY.type]).map(([, t]) => markerUse(t)));
  let nType = $derived(markerTypes.filter((t) => t === "type").length);
  let nState = $derived(markerTypes.filter((t) => t === "state").length);

  let sheetLink = $state("");
  async function downloadSheet() {
    const path = `${$fcsFolder}/${($runName || "MARMOT").replace(/[^A-Za-z0-9]/g, "_")}_metadata.xlsx`;
    await invoke("write_excel", { metadata: $metadata, path });
    // Local: it is saved beside the uploaded files; show it there
    if (isLocal) { await revealPath(path); return; }
    sheetLink = fileUrl(path);
    window.location.href = sheetLink;
  }
</script>

<aside class="card" aria-label="Ready to run">
  <h2>Ready to run</h2>
  <div class="tiles">
    <div><span>Samples</span><b>{$metadata.file_data.rows.length}</b></div>
    <div><span>Comparisons</span><b>{studyList($metadata, STUDY.tests).length}</b></div>
    <div><span>Type markers</span><b>{nType}</b></div>
    <div><span>State markers</span><b>{nState}</b></div>
  </div>
  {#if cells.complete}
    <div class="cellsum">
      <div><span>Cells in the files</span><b>{big(cells.inFiles)}</b></div>
      <div><span>Cells to analyse</span><b>{big(cells.analysed)}</b></div>
      {#each slow as w}<p class="slow">{w}</p>{/each}
      <p class="hint">{cells.capped ? `At most ${cells.cap.toLocaleString("en-GB")} from each file (Cells per FCS file).` : "Every cell in every file."}{cells.left ? ` ${cells.left} sample${cells.left === 1 ? "" : "s"} left out.` : ""} Before QC.</p>
    </div>
  {/if}

  <div class="pf" class:bad={!checking && (fails.length || pfError)} class:good={pfOk}>
    <div class="pfhead">
      <span class="dot">{!$fcsFolder ? "" : pfError && !checking ? "!" : checking || !report ? "…" : pfOk ? "✓" : "!"}</span>
      <span style="font-size: 14px; font-weight: 600">Pre-flight check</span>
      {#if report && !checking}<span class="hint" style="margin-left: auto; font-size: 12px">{checks.length - fails.length - warns.length} of {checks.length} passed</span>{/if}
    </div>
    {#if !$fcsFolder || $pending.length}
      <span class="hint">{$clearedOut ? (isLocal ? "Your uploaded files are no longer in your MARMOT folder. Upload them again on Your data to carry on." : "The nightly clear-out removed your uploaded files from the server. Upload them again on Your data to carry on.") : "Once your files are in, the marmots check everything as you go."}</span>
    {:else if pfError && !checking}
      <span class="msg">The check itself failed. {pfError}</span>
    {:else if checking || !report}
      <span class="hint">The marmots are checking your files and settings…</span>
    {:else if fails.length}
      <span class="msg">{fails.length === 1 ? "One thing to fix" : `${fails.length} things to fix`} before the marmots set off.</span>
    {:else}
      <span class="msg ok">Nothing to fix. The marmots are raring to go.</span>
    {/if}
    {#each [...fails, ...warns] as c}
      <div class="issue" class:warn={c.status === "warn"}>
        <b>{plain(c.label)}</b><br><span class="hint">{plain(c.message)}</span>
        {#if c.details?.length}<ul>{#each c.details.slice(0, 5) as d}<li>{plain(d)}</li>{/each}{#if c.details.length > 5}<li>…and {c.details.length - 5} more</li>{/if}</ul>{/if}
      </div>
    {/each}
    {#if report}
      <button type="button" class="lnk" onclick={() => (showAll = !showAll)}>{showAll ? "Hide the checks" : "See every check"}</button>
      {#if showAll}
        <ul class="all">
          {#each checks as c}
            <li><span class="m" class:f={c.status === "fail"} class:w={c.status === "warn"}>{c.status === "pass" ? "✓" : c.status === "warn" ? "!" : "✗"}</span>{plain(c.label)}</li>
          {/each}
        </ul>
      {/if}
    {/if}
  </div>

  <label for="runname" class="hint">Run name</label>
  <input id="runname" type="text" bind:value={$runName} aria-invalid={!!nameProblem}>
  {#if nameProblem}<span class="msg">{nameProblem}</span>{/if}
  {#if runError}<span class="msg">{runError}</span>{/if}
  {#if running}
    <span class="hint">The marmots are still digging. Changes made here are for the next run.</span>
    <button type="button" class="primary run ready" onclick={seeRun}>See the run</button>
  {:else if needsMarmot}
    <span class="msg">{$packageStatus.marmotVersion ? `This computer has MARMOT ${$packageStatus.marmotVersion}, which is too old for this app.` : "MARMOT's R package isn't on this computer yet."}</span>
    <button type="button" class="primary run ready" onclick={install}>{$packageStatus.marmotVersion ? "Update MARMOT first" : "Install MARMOT first"}</button>
  {:else}
  <button type="button" class="primary run" class:ready={pfOk && !nameProblem} disabled={!pfOk || !!nameProblem} onclick={run}>{!pfOk ? (!$fcsFolder || $pending.length ? "Upload your files first" : "Fix the pre-flight first") : nameProblem ? "Fix the run name first" : "Run MARMOT"}</button>
  {/if}
  <button type="button" class="lnk" style="align-self: center" disabled={!$fcsFolder} onclick={downloadSheet}>{isLocal ? "Save the filled metadata sheet" : "Download the filled metadata sheet"}</button>
</aside>

<style>
  aside { display: flex; flex-direction: column; gap: 12px; position: sticky; top: 12px; }
  .tiles { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 8px; }
  .tiles div { background: var(--bg); border-radius: 8px; padding: 10px; display: flex; flex-direction: column; }
  .tiles span { font-size: 12px; color: var(--muted); }
  .tiles b { font-size: 20px; font-weight: 600; }
  .cellsum { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 8px; }
  .cellsum div { background: var(--bg); border-radius: 8px; padding: 10px; display: flex; flex-direction: column; }
  .cellsum span { font-size: 12px; color: var(--muted); }
  .cellsum b { font-size: 18px; font-weight: 600; }
  .cellsum p { grid-column: 1 / -1; margin: 0; font-size: 12px; }
  .cellsum p.slow { font-size: 12px; padding: 8px 10px; border-radius: 8px; background: var(--amber-bg); color: var(--amber); }
  .pf { border: 1px solid var(--line); border-radius: 10px; padding: 12px 14px; display: flex; flex-direction: column; gap: 8px; }
  .pf.good { border-color: var(--teal-line); background: var(--teal-tint); }
  .pf.bad { border-color: var(--red-line); background: var(--red-bg); }
  .pfhead { display: flex; align-items: center; gap: 8px; }
  .dot { width: 22px; height: 22px; border-radius: 50%; display: inline-flex; align-items: center; justify-content: center;
    font-size: 12px; background: var(--faint); color: #fff; }
  .pf.good .dot { background: var(--teal); }
  .pf.bad .dot { background: var(--red); }
  .msg { font-size: 13px; color: #7A1712; }
  .msg.ok { color: var(--teal-dk); }
  .issue { font-size: 13px; background: #fff; border-radius: 8px; padding: 8px 10px; border-left: 3px solid var(--red); }
  .issue.warn { border-left-color: #D9A47E; }
  .issue ul { margin: 4px 0 0 16px; padding: 0; font-size: 12px; color: var(--muted); }
  .all { list-style: none; margin: 0; padding: 0; display: flex; flex-direction: column; gap: 3px; font-size: 12px; }
  .all .m { display: inline-block; width: 14px; color: var(--teal); }
  .all .m.f { color: var(--red); }
  .all .m.w { color: #B7791F; }
  aside .primary { width: 100%; }
  .run.ready { animation: pulse 1.8s ease-out infinite; }
  .run.ready:hover { animation: none; }
  @keyframes pulse {
    0% { box-shadow: 0 0 0 0 rgba(46, 125, 121, 0.55); }
    70% { box-shadow: 0 0 0 12px rgba(46, 125, 121, 0); }
    100% { box-shadow: 0 0 0 0 rgba(46, 125, 121, 0); }
  }
  @media (prefers-reduced-motion: reduce) { .run.ready { animation: none; } }
</style>
