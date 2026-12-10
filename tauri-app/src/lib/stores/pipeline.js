import { writable, get } from "svelte/store";
import { listen } from "../platform.js";
import { invoke } from "../platform.js";

// Pipeline run state: "idle" | "running" | "done" | "error" | "cancelled"
export const pipelineState = writable("idle");

// Log lines
export const logLines = writable([]);

// Start time for elapsed timer, and (web, after a refresh) when the run ended
export const startTime = writable(null);
export const finishTime = writable(null);

// Quarto chunk progress — updated as Quarto renders each chunk.
// Shape: { done: number, total: number, chunk: string } | null
export const pipelineProgress = writable(null);

// Post-run output paths (set on successful pipeline completion)
export const pipelineOutputDir = writable(null); // Results_Files_* dir path
export const pipelineHtmlPath = writable(null);  // MARMOT_Pipeline_<name>.html path

// R environment info
export const rscriptPath = writable("");
export const rVersion = writable("");
export const marmotInstalled = writable(false);
// True once the start-up check of R has answered (so "MARMOT is not
// installed" can be told from "not checked yet")
export const rChecked = writable(false);

// Quarto environment info
export const quartoPath = writable("");
export const quartoVersion = writable("");

export const installState = writable("idle"); // "idle" | "running" | "done" | "error"
export const installLines = writable([]);
export const installStartTime = writable(null);

// Optional package availability — updated by query_installed_packages on startup
// and after check_setup / install. Default true so nothing is pre-disabled.
export const packageStatus = writable({
  Rphenograph: true, PeacoQC: true, flowAI: true, PARC: false, pacmap: false,
});

export function addLogLine(line) {
  logLines.update((lines) => [...lines, line]);
}

export function clearLog() {
  logLines.set([]);
}

// ── Pipeline execution ──────────────────────────────────────────────
// Lives in the store (module scope) so event listeners survive tab switches.

let activeUnlistenLog = null;
let activeUnlistenProgress = null;
let activeUnlistenDone = null;

function cleanupListeners() {
  if (activeUnlistenLog) { activeUnlistenLog(); activeUnlistenLog = null; }
  if (activeUnlistenProgress) { activeUnlistenProgress(); activeUnlistenProgress = null; }
  if (activeUnlistenDone) { activeUnlistenDone(); activeUnlistenDone = null; }
}

/**
 * Launch the pipeline. Called from Toolbar; listeners persist in module scope
 * so switching away from the setup tab does not kill them.
 */
/** What a finished run leaves behind: find its results folder and report. */
async function finishRun(result, fcsFolder, runName) {
  // A run the user stopped ends without success too, but that is not an error
  const stopped = !result.success && (stopRequested || result.cancelled || get(pipelineState) === "cancelled");
  stopRequested = false;
  pipelineState.set(result.success ? "done" : stopped ? "cancelled" : "error");
  if (result.success) {
    try {
      const resultsDir = await invoke("find_latest_results_dir", { fcsFolder });
      pipelineOutputDir.set(resultsDir);
      pipelineHtmlPath.set(`${resultsDir}/MARMOT_Pipeline_${runName}.html`);
    } catch (e) {
      console.warn("Could not locate output directory:", e);
    }
  }
}

/**
 * Listen to a run's log, progress and end. Used when starting a run, and by
 * the web app to pick up a run already going after the page was refreshed.
 */
export async function attachRunListeners({ runName, fcsFolder }) {
  cleanupListeners();
  activeUnlistenLog = await listen("pipeline-log", (event) => {
    addLogLine(event.payload);
  });
  activeUnlistenProgress = await listen("pipeline-progress", (event) => {
    pipelineProgress.set(event.payload);
  });
  activeUnlistenDone = await listen("pipeline-done", async (event) => {
    await finishRun(event.payload, fcsFolder, runName);
    cleanupListeners();
  });
}

/**
 * Stop the run. It ends on "cancelled", whether the process's end is heard
 * before or after the answer to this request. Rejects, with the reason, if
 * the run could not be stopped.
 */
let stopRequested = false;
export async function stopRun() {
  stopRequested = true;
  try { await invoke("cancel_pipeline"); }
  catch (e) { stopRequested = false; throw e; }
  pipelineState.set("cancelled");
}

/** Web: show a run the server already knows about (after a refresh). */
export async function resumeRun(status) {
  logLines.set(status.log || []);
  pipelineProgress.set(status.progress || null);
  startTime.set(status.started_ms || Date.now());
  finishTime.set(status.finished_ms || null);
  if (status.running) {
    pipelineState.set("running");
    await attachRunListeners({ runName: status.run_name, fcsFolder: status.fcs_folder });
  } else if (status.done) {
    await finishRun({ ...status.done, cancelled: !!status.cancelled }, status.fcs_folder, status.run_name);
  }
}

export async function launchPipeline({ rscriptPath: rPath, metadataPath, runName, fcsFolder }) {
  // Event listeners live in module scope, not tied to any component
  await attachRunListeners({ runName, fcsFolder });

  // Start
  clearLog();
  pipelineProgress.set(null);
  stopRequested = false;
  pipelineState.set("running");
  startTime.set(Date.now());
  finishTime.set(null);

  try {
    await invoke("run_pipeline", { rscriptPath: rPath, metadataPath, runName });
  } catch (e) {
    addLogLine("ERROR: " + e);
    pipelineState.set("error");
    cleanupListeners();
  }
}
