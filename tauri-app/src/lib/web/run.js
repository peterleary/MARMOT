// Start a pipeline run from the web screens: the same steps as the desktop
// toolbar's Run button (save the sheet beside the FCS files, then launch).
import { get } from "svelte/store";
import { invoke } from "../platform.js";
import { metadata, fcsFolder, runName } from "../stores/metadata.js";
import { rscriptPath, launchPipeline, pipelineOutputDir, pipelineHtmlPath, pipelineState } from "../stores/pipeline.js";

/**
 * Why the pipeline can't use this run name, or "" if it can. The name becomes
 * part of the report's file name and its title, so it must be a plain name.
 * (The server checks the same; see run_name_problem in runner.rs.)
 */
export function runNameProblem(name) {
  name = String(name ?? "").trim();
  if (/[\/\\"]/.test(name)) return "The run name becomes a file name, so it can't have a slash, a backslash or a double quote in it.";
  if (/[\u0000-\u001f\u007f]/.test(name)) return "The run name has a character that can't be typed, such as a tab or a line break. Please retype it.";
  if (name.startsWith(".")) return "The run name can't start with a full stop.";
  if ([...name].length > 80) return "The run name is too long. Please keep it to 80 characters.";
  return "";
}

export async function startWebRun() {
  // One run at a time. A second start would be refused by the server, and
  // would leave the screen showing an error while the first run carried on.
  if (get(pipelineState) === "running") throw new Error("A run is already going. Wait for it to finish, or stop it first.");
  const folder = get(fcsFolder);
  const name = (get(runName) || "MARMOT").trim() || "MARMOT";
  const problem = runNameProblem(name);
  if (problem) throw new Error(problem);
  const metadataPath = folder + "/" + name.replace(/[^A-Za-z0-9]/g, "_") + "_metadata.xlsx";
  await invoke("write_excel", { metadata: get(metadata), path: metadataPath });
  pipelineOutputDir.set(null);
  pipelineHtmlPath.set(null);
  // not awaited: the run reports through the pipeline store as it goes
  launchPipeline({ rscriptPath: get(rscriptPath), metadataPath, runName: name, fcsFolder: folder });
}
