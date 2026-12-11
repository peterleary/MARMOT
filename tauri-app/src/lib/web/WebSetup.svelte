<script>
  // The web app's setup, as five steps (the design agreed on 2026-11-25):
  // your data, groups and comparisons, markers, analysis, run and results.
  // Every screen reads and writes the same metadata store as the desktop app,
  // so the sheet, the pre-flight check and the run are unchanged underneath.
  import "./web.css";
  import { metadata, runName } from "../stores/metadata.js";
  import { MARMOT_VERSION } from "../stores/constants.js";
  import StepData from "./StepData.svelte";
  import StepGroups from "./StepGroups.svelte";
  import StepMarkers from "./StepMarkers.svelte";
  import StepAnalysis from "./StepAnalysis.svelte";
  import StepRun from "./StepRun.svelte";
  import ReadyPanel from "./ReadyPanel.svelte";
  import { startWebRun } from "./run.js";
  import { restore, saveSession, startAgain } from "./session.js";
  import { rscriptPath, pipelineState, marmotInstalled, rChecked, packageStatus } from "../stores/pipeline.js";
  import { pending } from "../utils/web-upload.js";
  import { isLocal } from "../platform.js";
  import { ask, tell } from "./dialogs.js";
  import InstallPanel from "../components/InstallPanel.svelte";

  // Local (the desktop app): MARMOT's R package is installed from here, with
  // the desktop app's Install panel. It opens by itself if MARMOT is missing.
  let installing = $state(false);
  let nudged = false;
  $effect(() => {
    if (isLocal && $rChecked && !$marmotInstalled && !nudged) { nudged = true; installing = true; }
  });

  let step = $state(1);
  const steps = ["Your data", "Groups and comparisons", "Markers", "Analysis", "Run and results"];

  let hasFiles = $derived($metadata.file_data.rows.length > 0);
  // Steps stay ticked once passed, and all of them once a run has finished
  let reached = $state(1);
  $effect(() => { if (step > reached) reached = step; });
  let runDone = $derived($pipelineState === "done");

  // After a refresh: pick up a run, or this tab's setup. Wait until the app
  // has started (it sets a blank sheet first), then restore over it.
  let restored = $state(false);
  $effect(() => {
    if (restored || !$rscriptPath) return;
    restored = true;
    restore().then((n) => (step = n)).catch(() => {});
  });
  // Files dropped anywhere wait on step 1, so show it
  let pendingCount = 0;
  $effect(() => { const n = $pending.length; if (n > pendingCount && step !== 1) step = 1; pendingCount = n; });

  // Keep this tab's setup as it changes
  $effect(() => {
    const m = $metadata, s = step;
    if (!restored) return;
    const t = setTimeout(() => saveSession(s), 400);
    return () => clearTimeout(t);
  });
  // Ask before leaving while the marmots dig (a browser tab; the app's window
  // has no such question)
  $effect(() => {
    if (isLocal || $pipelineState !== "running") return;
    const warn = (e) => { e.preventDefault(); e.returnValue = ""; };
    window.addEventListener("beforeunload", warn);
    return () => window.removeEventListener("beforeunload", warn);
  });
  // Delete everything on the server and begin from nothing (local: nothing
  // is deleted, as the files are the user's own; the page starts from nothing)
  let clearing = $state(false);
  let somethingHere = $derived(hasFiles || $pipelineState !== "idle");
  async function again() {
    const msg = isLocal
      ? ($pipelineState === "running" ? "Stop the run and start again from a blank page?" : "Start again from a blank page?")
        + " Nothing is deleted: your files and results stay in your MARMOT folder."
      : ($pipelineState === "running"
        ? "Stop the run, and delete your uploaded files and results now?"
        : "Delete your uploaded files and results now, and start again?") + " This can't be undone.";
    if (!(await ask(msg))) return;
    clearing = true;
    try { await startAgain(); }
    catch (e) { clearing = false; tell("The marmots couldn't clear up: " + (e.message || e)); }
  }
  const go = (n) => { step = n; document.querySelector(".mw")?.scrollTo(0, 0); };
</script>

<div class="mw">
  <header class="banner" style="background-image: url(./marmot-banner.jpg)">
    <span class="brand">
      <img src="./marmot-logo.png" alt="" width="44" height="48">
      <span class="brand-text">
        <span class="name">MARMOT</span>
        <span class="sub">{hasFiles ? $runName : "Spectral flow, from FCS files to a report"}</span>
      </span>
    </span>
    {#if isLocal}<button type="button" class="again" onclick={() => (installing = !installing)}>{installing ? "Back to the setup" : "Install"}</button>{/if}
    {#if somethingHere}<button type="button" class="again" class:after={isLocal} onclick={again} disabled={clearing}>{clearing ? "Clearing up…" : "Start again"}</button>{/if}
    <span class="where" class:after={somethingHere || isLocal}>v{MARMOT_VERSION}</span>
  </header>

  {#if installing}
  <div class="frame">
    <main>
      <div class="insttop">
        <div>
          <h1>Install MARMOT</h1>
          <p class="lede">{$rChecked && !$marmotInstalled && $packageStatus.marmotVersion
            ? `This computer has MARMOT ${$packageStatus.marmotVersion}, which is too old for this app. Press Install MARMOT below to bring it up to date. Your results and files are not touched.`
            : $rChecked && !$marmotInstalled
            ? "MARMOT's R package isn't on this computer yet. Press Install MARMOT below. The first time takes a while, as the marmots fetch a lot of packages."
            : "MARMOT's R package and its extras, on this computer. Come back here to update them."}</p>
        </div>
        <button type="button" class="btn" style="margin-left: auto" onclick={() => (installing = false)}>Back to the setup</button>
      </div>
      <div class="card inst"><InstallPanel /></div>
    </main>
  </div>
  {:else}
  <div class="frame">
    <nav aria-label="Setup steps">
      {#each steps as label, i}
        {@const n = i + 1}
        {@const done = runDone || n < reached}
        <button type="button" class="step" class:on={n === step} aria-current={n === step ? "step" : undefined}
                disabled={n > 1 && !hasFiles} onclick={() => go(n)}>
          <span class="num" class:done class:cur={n === step}>{done ? "✓" : n}</span>{label}
        </button>
      {/each}
    </nav>

    <main>
      {#if step === 1}
        <StepData {go} />
      {:else if step === 2}
        <StepGroups {go} />
      {:else if step === 3}
        <StepMarkers {go} />
      {:else if step === 4}
        <StepAnalysis {go} />
      {:else}
        <StepRun {go} />
      {/if}
    </main>
    {#if step <= 4}
      <div class="side"><ReadyPanel startRun={async () => { await startWebRun(); go(5); }} seeRun={() => go(5)} install={() => (installing = true)} /></div>
    {/if}
  </div>
  {/if}

  <footer>
    <span class="hand">pipeline handcrafted by the marmots in Switzerland&nbsp; <span class="swiss-flag" aria-label="Switzerland">+</span> 🥕 🐿️ 🏔️</span>
  </footer>
</div>

<style>
  .banner { display: flex; align-items: center; gap: 16px; padding: 22px clamp(20px, 3vw, 48px); min-height: 92px; flex-wrap: wrap;
    background: #4FC3B5 center bottom / cover no-repeat; }
  .brand { display: inline-flex; align-items: center; gap: 12px; padding: 8px 16px 8px 10px; border-radius: 14px; background: #F7F5EC; }
  .brand-text { display: flex; flex-direction: column; }
  .name { font-family: "Space Grotesk", Inter, sans-serif; font-weight: 600; font-size: 24px; line-height: 1; letter-spacing: 0.04em; color: var(--brown); }
  .sub { font-size: 13px; color: var(--muted); }
  .where { margin-left: auto; font-size: 13px; padding: 6px 12px; border-radius: 999px; background: #F7F5EC; color: var(--brown); }
  .again { margin-left: auto; font: inherit; font-size: 13px; padding: 6px 12px; border-radius: 999px; border: none; cursor: pointer;
    background: #F7F5EC; color: var(--brown); }
  .again:hover:not(:disabled) { background: #fff; }
  .again:disabled { opacity: .7; cursor: default; }
  .where.after, .again.after { margin-left: 0; }
  .insttop { display: flex; align-items: flex-end; gap: 16px; flex-wrap: wrap; }
  .inst { padding: 0; overflow: hidden; height: max(560px, calc(100vh - 330px)); }
  .frame { display: flex; flex-wrap: wrap; gap: clamp(24px, 3vw, 56px); padding: clamp(24px, 2.6vw, 44px) clamp(20px, 3vw, 48px); max-width: 1760px; width: 100%; margin: 0 auto; box-sizing: border-box; }
  nav { flex: 1 1 210px; max-width: 250px; display: flex; flex-direction: column; gap: 6px; }
  .side { flex: 1 1 280px; max-width: 360px; }
  @media (max-width: 1100px) { .side { max-width: none; } }
  main { flex: 999 1 560px; min-width: 0; display: flex; flex-direction: column; gap: clamp(20px, 1.8vw, 28px); }
  footer { margin-top: auto; padding: 18px 28px 22px; display: flex; flex-direction: column; align-items: center; gap: 2px;
    font-size: 12px; color: var(--faint); text-align: center; }
  .hand { font-size: 12px; font-style: italic; color: var(--brown); letter-spacing: 0.01em; }
  .swiss-flag { display: inline-block; width: 0.9em; height: 0.9em; background: #d52b1e; color: #fff; font-weight: 900;
    font-style: normal; font-size: 0.75em; line-height: 0.9em; text-align: center; border-radius: 1px; vertical-align: -1px; }
  .step { display: flex; align-items: center; gap: 10px; padding: 10px 12px; border-radius: 8px; border: none; background: none;
    color: #5B4A3C; font: inherit; font-size: 14px; text-align: left; cursor: pointer; }
  .step:hover:not(:disabled) { background: var(--soft); color: var(--ink); }
  .step:disabled { color: var(--faint); cursor: default; }
  .step.on { background: var(--soft); color: var(--brown); font-weight: 600; }
  .num { width: 24px; height: 24px; border-radius: 50%; display: inline-flex; align-items: center; justify-content: center;
    font-size: 12px; border: 1px solid var(--line2); flex: 0 0 auto; }
  .num.done { background: var(--teal-bg); border-color: var(--teal-line); color: var(--teal-dk); }
  .num.cur { background: var(--brown); border-color: var(--brown); color: #fff; }
</style>
