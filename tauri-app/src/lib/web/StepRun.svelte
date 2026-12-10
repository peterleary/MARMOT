<script>
  // Step 5: run and results. While the marmots dig: the stages, progress
  // and the log. Afterwards: the report, the Explorer, naming clusters,
  // and the download, with the midnight clear-out stated plainly. (Local,
  // in the desktop app: nothing is cleared, and the results are shown in
  // their folder rather than downloaded.)
  import { invoke, fileUrl, zipUrl, openExplorer, isLocal, openPath } from "../platform.js";
  import { tell } from "./dialogs.js";
  import { pipelineState, logLines, startTime, finishTime, pipelineProgress, pipelineOutputDir, pipelineHtmlPath, rscriptPath, stopRun } from "../stores/pipeline.js";
  import { runName } from "../stores/metadata.js";
  import ExtensionPanel from "../components/ExtensionPanel.svelte";
  import { newRun } from "./session.js";
  import MarmotStrip from "./MarmotStrip.svelte";

  let { go } = $props();

  // The pipeline's chunks are named by part; group them into stages
  const STAGES = [
    ["Read files", /^(setup|input|analysis_(fcs|read|load|metadata|panel|cell_object|transform|cofactor))/],
    ["Quality control", /^analysis_(qc|scgate|batch)/],
    ["Clustering", /^analysis_cluster/],
    ["Maps", /^analysis_(dim|dr|umap|tsne|pacmap)/],
    ["DA and DS", /^analysis_(da|ds)/],
    ["Report", /^report/],
  ];
  let stageAt = $derived.by(() => {
    const ch = $pipelineProgress?.chunk || "";
    const i = STAGES.findIndex(([, re]) => re.test(ch));
    return i;
  });
  let lastStage = $state(0);
  $effect(() => { if (stageAt > lastStage) lastStage = stageAt; });
  $effect(() => { if ($pipelineState === "running" && !$pipelineProgress) lastStage = 0; });
  const humanise = (ch) => (ch || "").replace(/^(analysis|report|setup)_/, "").replace(/_/g, " ");

  let now = $state(Date.now());
  $effect(() => { const t = setInterval(() => (now = Date.now()), 1000); return () => clearInterval(t); });
  const fmt = (s) => s >= 3600 ? `${Math.floor(s / 3600)} h ${Math.floor((s % 3600) / 60)} min` : `${Math.floor(s / 60)}:${String(s % 60).padStart(2, "0")}`;
  let elapsed = $derived($startTime ? Math.floor((now - $startTime) / 1000) : 0);
  let finishedIn = $state(null);
  $effect(() => {
    if ($pipelineState === "running") { finishedIn = null; return; }
    if ($pipelineState === "done" && finishedIn === null)
      finishedIn = $finishTime && $startTime ? Math.floor(($finishTime - $startTime) / 1000) : elapsed;
  });

  // Time left before midnight on the server (Zurich)
  let leftToMidnight = $derived.by(() => {
    const parts = new Intl.DateTimeFormat("en-GB", { timeZone: "Europe/Zurich", hour: "2-digit", minute: "2-digit", second: "2-digit", hourCycle: "h23" })
      .formatToParts(new Date(now)).reduce((o, p) => ((o[p.type] = p.value), o), {});
    const s = 86400 - (Number(parts.hour) * 3600 + Number(parts.minute) * 60 + Number(parts.second));
    return `${Math.floor(s / 3600)} h ${Math.floor((s % 3600) / 60)} min`;
  });

  // ── A pulse for long steps ─────────────────────────────────────────
  // A step prints nothing until it finishes, so on big data the screen can
  // sit still for a long while. How long this step has run, and whether the
  // run's processes are busy right now (CPU, measured on the server), tell
  // slow from stuck.
  let stepSince = $state(Date.now());
  let lastChunk = "";
  $effect(() => {
    const ch = $pipelineProgress?.chunk || "";
    if (ch !== lastChunk) { lastChunk = ch; stepSince = Date.now(); }
  });
  let stepFor = $derived(Math.max(0, Math.floor((now - stepSince) / 1000)));
  let cores = $state(null);          // cores busy just now; null until measured
  let quietSince = $state(null);
  $effect(() => {
    if ($pipelineState !== "running") { cores = null; quietSince = null; return; }
    let live = true;
    const beat = async () => {
      const p = await invoke("pipeline_pulse").catch(() => null);
      if (!live || !p?.running || p.cores == null) return;
      cores = p.cores;
      if (p.cores < 0.2) { if (quietSince === null) quietSince = Date.now(); } else quietSince = null;
    };
    beat();
    const t = setInterval(beat, 15000);
    return () => { live = false; clearInterval(t); };
  });
  let quietFor = $derived(quietSince ? Math.floor((now - quietSince) / 1000) : 0);
  const mins = (s) => s < 120 ? `${s} s` : s < 7200 ? `${Math.floor(s / 60)} min` : `${Math.floor(s / 3600)} h ${Math.floor((s % 3600) / 60)} min`;

  let showLog = $state(false);
  $effect(() => { if ($pipelineState === "error") showLog = true; });
  let logBox = $state(null);
  $effect(() => { if ($logLines && logBox) logBox.scrollTop = logBox.scrollHeight; });

  let stopError = $state("");
  async function stop() {
    stopError = "";
    try { await stopRun(); }
    catch (e) { stopError = "The marmots couldn't stop the run. " + (e.message || e); }
  }
  let explorerStarting = $state(false);
  async function explore() {
    explorerStarting = true;
    try { await openExplorer($pipelineOutputDir + "/R_files", $rscriptPath); }
    catch (e) { tell("The Explorer would not start: " + (e.message || e)); }
    finally { setTimeout(() => (explorerStarting = false), 15000); }
  }
  // The zip is made on the server first, which takes a while for a big run
  let zipping = $state(false);
  let zipError = $state("");
  async function downloadAll() {
    if (zipping) return;
    zipping = true; zipError = "";
    try {
      await invoke("prepare_zip", { path: $pipelineOutputDir });
      const a = document.createElement("a");
      a.href = zipUrl($pipelineOutputDir); a.download = "";
      document.body.appendChild(a); a.click(); a.remove();
    } catch (e) { zipError = "The marmots couldn't pack the zip: " + (e.message || e); }
    finally { zipping = false; }
  }
  // Local: the results are already on this computer, so show their folder
  async function showResults() {
    zipError = "";
    try { await openPath($pipelineOutputDir); }
    catch (e) { zipError = "The marmots couldn't open the folder: " + (e.message || e); }
  }
  let naming = $state(false);
  let running = $derived($pipelineState === "running");
  let done = $derived($pipelineState === "done" && !!$pipelineOutputDir);
</script>

{#if naming}
  <div class="top">
    <div>
      <h1>Name your clusters</h1>
      <p class="lede">Then redraw the report for your populations, without clustering again.</p>
    </div>
    <button type="button" class="btn" style="margin-left: auto" onclick={() => (naming = false)}>Back to the results</button>
  </div>
  <div class="card legacy"><ExtensionPanel onActiveTab={() => (naming = false)} /></div>
{:else}
  <div class="top">
    <div>
      <h1>{done ? "Your results are ready" : running ? "The marmots are digging…" : $pipelineState === "error" ? "The marmots hit a rock" : $pipelineState === "cancelled" ? "Run stopped" : "Nothing running yet"}</h1>
      <p class="lede">
        {#if done}Finished in {fmt(finishedIn ?? elapsed)}. Hopefully the marmots did a good job. {isLocal ? "Your results are in your MARMOT folder, and they stay there." : "Download what you want to keep, as everything is deleted at midnight."}
        {:else if running}{isLocal ? "Keep MARMOT open until the marmots finish. Quitting the app stops the run." : "The marmots carry on even if you close this tab. Open MARMOT again and you'll land back here. Your results are stored until midnight."}
        {:else if $pipelineState === "error"}Something went wrong. The log below says what; most problems are in the sheet or the settings.
        {:else if $pipelineState === "cancelled"}You stopped the run. Change anything you like and run again.
        {:else}Set things up, then press Run MARMOT on the Analysis screen.{/if}
      </p>
    </div>
    {#if running}<button type="button" class="btn" style="margin-left: auto" onclick={stop}>Stop the run</button>{/if}
  </div>
  {#if stopError}<p class="zerr">{stopError}</p>{/if}

  {#if running || $pipelineState === "error" || $pipelineState === "cancelled" || done}
    <section class="card prog">
      <div class="phead">
        <span style="font-size: 15px; font-weight: 600">{done ? "Done" : running ? (humanise($pipelineProgress?.chunk) || "Starting R…") : $pipelineState === "error" ? "Stopped with an error" : "Stopped"}</span>
        <span class="hint" style="margin-left: auto; font-variant-numeric: tabular-nums">
          {#if $pipelineProgress}{$pipelineProgress.done} of {$pipelineProgress.total} steps · {/if}{fmt(done ? (finishedIn ?? elapsed) : elapsed)}
        </span>
      </div>
      {#if running && stepFor >= 60}
        <div class="pulse" class:quiet={quietFor >= 300}>
          {#if cores === null}
            <span class="hint">This step has run for {mins(stepFor)}. Long steps print nothing until they finish.</span>
          {:else if quietFor >= 300}
            <span class="beat off"></span>
            <span>This step has run for {mins(stepFor)}, and the computer has been idle for {mins(quietFor)}. If it stays like this, the run may be stuck: have a look at the log.</span>
          {:else}
            <span class="beat" class:busy={cores >= 0.2}></span>
            <span>This step has run for {mins(stepFor)}. The computer is busy ({cores >= 1.5 ? `about ${Math.round(cores)} cores` : "one core"}), so the marmots are still at it. Long steps print nothing until they finish, so please be patient.</span>
          {/if}
        </div>
      {/if}
      <div class="track"><div class="fill" class:err={$pipelineState === "error"} style="width: {done ? 100 : $pipelineProgress ? ($pipelineProgress.done / $pipelineProgress.total) * 100 : 0}%"></div></div>
      <div class="stages">
        {#each STAGES as [name], i}
          {@const fin = done || i < lastStage}
          {@const cur = running && i === lastStage}
          <div class="stage" class:fin class:cur><span class="sd">{fin ? "✓" : cur ? "•" : ""}</span>{name}</div>
        {/each}
      </div>
      <button type="button" class="lnk" aria-expanded={showLog} onclick={() => (showLog = !showLog)}>{showLog ? "Hide the log" : "Show the log"}</button>
      {#if showLog}<pre bind:this={logBox}>{$logLines.slice(-400).join("\n")}</pre>{/if}
    </section>
  {/if}

  {#if done}
    {#if !isLocal}
    <div class="deadline">
      <b>Deleted at midnight</b>
      <span>{leftToMidnight} left. Your FCS files and these results are cleared from the server every night.</span>
      <button type="button" class="zlink" onclick={downloadAll} disabled={zipping}>{zipping ? "Packing the zip…" : "Download everything"}</button>
    </div>
    {/if}
    <div class="cards">
      <a class="rcard" href={fileUrl($pipelineHtmlPath)} target="_blank" rel="noopener"><b>Open the report</b><span class="hint">QC, clusters, maps, DA and DS, in your browser.</span></a>
      <button type="button" class="rcard" onclick={explore} disabled={explorerStarting}><b>{explorerStarting ? "Starting the Explorer…" : "Explore the results"}</b><span class="hint">The Explorer opens in {isLocal ? "your browser" : "a new tab"}, with maps, markers and heatmaps.</span></button>
      <button type="button" class="rcard" onclick={() => (naming = true)}><b>Name your clusters</b><span class="hint">Then redraw the report for your populations, without clustering again.</span></button>
      {#if isLocal}
      <button type="button" class="rcard" onclick={showResults}><b>Show the results in the Finder</b><span class="hint">The report, Excel files and R files, in their folder on this computer.</span></button>
      {:else}
      <button type="button" class="rcard" onclick={downloadAll} disabled={zipping} aria-busy={zipping}>
        <b>{#if zipping}<span class="spin" aria-hidden="true"></span>Packing the zip…{:else}Download everything{/if}</b>
        <span class="hint">{zipping ? "The marmots are packing your results. The download starts by itself, and big runs take a minute or two." : "The report, Excel files and R files, as one zip."}</span>
      </button>
      {/if}
    </div>
    {#if zipError}<p class="zerr">{zipError}</p>{/if}
  {/if}

  <MarmotStrip phase={$pipelineState} />

  <div class="footer">
    {#if !running}<button type="button" class="back" onclick={() => go(4)}>Back to the settings</button>{/if}
    {#if !running}<button type="button" class="lnk" style="margin-left: auto; font-size: 14px" onclick={newRun}>Start a new run</button>{/if}
  </div>
{/if}

<style>
  .top { display: flex; align-items: flex-end; gap: 16px; flex-wrap: wrap; }
  .prog { display: flex; flex-direction: column; gap: 14px; }
  .phead { display: flex; align-items: center; gap: 12px; flex-wrap: wrap; }
  .track { height: 8px; border-radius: 999px; background: var(--line); overflow: hidden; }
  .fill { height: 8px; background: var(--teal); transition: width .4s; }
  .fill.err { background: var(--red); }
  .stages { display: grid; grid-template-columns: repeat(auto-fit, minmax(120px, 1fr)); gap: 8px; }
  .stage { display: flex; align-items: center; gap: 8px; font-size: 13px; color: var(--faint); }
  .stage.fin, .stage.cur { color: var(--ink); }
  .sd { width: 18px; height: 18px; border-radius: 50%; display: inline-flex; align-items: center; justify-content: center; font-size: 11px;
    background: var(--soft); color: #fff; }
  .stage.fin .sd { background: var(--teal-bg); color: var(--teal-dk); }
  .stage.cur .sd { background: var(--teal); }
  pre { margin: 0; padding: 12px 14px; background: var(--ink); color: var(--line); border-radius: 8px; font-size: 12px; line-height: 1.6;
    overflow: auto; max-height: 360px; white-space: pre-wrap; }
  .deadline { display: flex; align-items: center; gap: 12px; padding: 12px 16px; border-radius: 10px; background: var(--amber-bg);
    color: var(--amber); font-size: 14px; flex-wrap: wrap; }
  .zlink { color: var(--amber); font-weight: 500; }
  .zlink { margin-left: auto; font: inherit; font-size: 14px; background: none; border: none; padding: 0; cursor: pointer; text-decoration: underline; }
  .zlink:disabled { cursor: progress; text-decoration: none; }
  .pulse { display: flex; align-items: center; gap: 10px; font-size: 13px; color: var(--teal-dk); background: var(--teal-tint);
    border: 1px solid var(--teal-line); border-radius: 8px; padding: 8px 12px; margin: 4px 0 10px; }
  .pulse.quiet { color: var(--amber); background: var(--amber-bg); border-color: #E8C3A4; }
  .beat { flex: 0 0 10px; width: 10px; height: 10px; border-radius: 50%; background: var(--faint); }
  .beat.busy { background: var(--teal); animation: beat 1.6s ease-out infinite; }
  .beat.off { background: var(--amber); }
  @keyframes beat { 0% { box-shadow: 0 0 0 0 rgba(46,125,121,.5); } 70% { box-shadow: 0 0 0 8px rgba(46,125,121,0); } 100% { box-shadow: 0 0 0 0 rgba(46,125,121,0); } }
  @media (prefers-reduced-motion: reduce) { .beat.busy { animation: none; } }
  .rcard:disabled[aria-busy="true"] { cursor: progress; border-color: #7FBDB8; }
  .spin { display: inline-block; width: 13px; height: 13px; margin-right: 8px; vertical-align: -1px; border-radius: 50%;
    border: 2px solid var(--teal-bg); border-top-color: var(--teal); animation: spin .8s linear infinite; }
  @keyframes spin { to { transform: rotate(360deg); } }
  @media (prefers-reduced-motion: reduce) { .spin { animation: none; } }
  .zerr { margin: 0; font-size: 13px; padding: 8px 12px; border-radius: 8px; background: var(--red-bg); color: var(--red); }
  .cards { display: grid; grid-template-columns: repeat(auto-fit, minmax(210px, 1fr)); gap: 12px; }
  .rcard { font: inherit; text-align: left; text-decoration: none; color: var(--ink); background: #fff; border: 1px solid var(--line);
    border-radius: 12px; padding: 18px; display: flex; flex-direction: column; gap: 6px; cursor: pointer; }
  .rcard b { font-size: 16px; }
  .rcard:hover { border-color: #7FBDB8; }
  .rcard:disabled { opacity: .7; cursor: default; }
  .legacy { padding: 0; overflow: hidden; }
</style>
