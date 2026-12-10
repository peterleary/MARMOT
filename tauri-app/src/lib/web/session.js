// Web: survive a refresh. The setup is kept in this tab's sessionStorage (a
// convenience only; it may be unavailable), and the server is asked about
// the latest run so a refreshed page picks it up.
import { get } from "svelte/store";
import { invoke } from "../platform.js";
import { metadata, fcsFolder, runName, isDirty } from "../stores/metadata.js";
import { resumeRun, startTime } from "../stores/pipeline.js";
import { checkUploadFolder } from "../utils/web-upload.js";
import { withMissingSettings, forgetSheetSettings } from "./settings.js";

const KEY = "marmot.web.setup";
const SET_ASIDE = "marmot.web.setAside";   // start time of a finished run the user moved on from

export function saveSession(step) {
  try {
    sessionStorage.setItem(KEY, JSON.stringify({ metadata: get(metadata), fcsFolder: get(fcsFolder), runName: get(runName), step }));
  } catch { /* storage unavailable or full: nothing to do */ }
}

/** Start again from nothing: forget this tab's setup and the last run. */
export function newRun() {
  try {
    sessionStorage.removeItem(KEY);
    forgetSheetSettings();
    const started = get(startTime);
    if (started) sessionStorage.setItem(SET_ASIDE, String(started));
  } catch { /* fine */ }
  window.location.reload();
}

/** Start again: stop any run, delete this user's uploads and results on the
 *  server, and reload to a blank page. */
export async function startAgain() {
  await invoke("start_again");
  forgetSheetSettings();
  try { sessionStorage.removeItem(KEY); sessionStorage.removeItem(SET_ASIDE); sessionStorage.removeItem("marmot-web-analysis-ui"); } catch { /* fine */ }
  window.location.reload();
}

/** On load: returns the step to show. */
export async function restore() {
  let setAside = 0, saved = null;
  try {
    setAside = Number(sessionStorage.getItem(SET_ASIDE) || 0);
    saved = JSON.parse(sessionStorage.getItem(KEY) || "null");
  } catch { /* fine */ }

  const status = await invoke("pipeline_status").catch(() => null);

  if (saved?.metadata) {
    metadata.set(saved.metadata);
    fcsFolder.set(saved.fcsFolder || "");
    if (saved.runName) runName.set(saved.runName);
    isDirty.set(false);
  }
  // Which files are on the server; false if the nightly clear-out took the
  // folder (the screen then says so, and asks for the files again)
  const here = await checkUploadFolder();

  // A run still going: always show it, with the sheet it was started from
  if (status?.running) {
    if (!saved?.metadata && status.metadata_path) {
      const data = await invoke("read_excel", { path: status.metadata_path }).catch(() => null);
      if (data) { metadata.set(withMissingSettings(data)); fcsFolder.set(status.fcs_folder); runName.set(status.run_name); }
    }
    await resumeRun(status);
    return 5;
  }
  // A run that finished: show its results, unless the user moved on from it
  // ("Start a new run") or this tab was set up for different files
  if (here && status?.done && !(setAside && status.started_ms <= setAside) && (!saved?.fcsFolder || saved.fcsFolder === status.fcs_folder)) {
    if (!saved?.metadata && status.metadata_path) {
      const data = await invoke("read_excel", { path: status.metadata_path }).catch(() => null);
      if (data) { metadata.set(withMissingSettings(data)); fcsFolder.set(status.fcs_folder); runName.set(status.run_name); }
    }
    await resumeRun(status);
    return 5;
  }
  return saved?.step || 1;
}
