// The analysis settings the web screens offer, and the presets.
// "Standard" is exactly the pipeline's own defaults (the QMD's input_settings
// chunk, read 2026-11-25). Quick look and Thorough are proposals, marked so.

import { writable } from "svelte/store";

export const STANDARD = {
  downsampleTo: "10000", excludeTheseSamples: "",
  clusteringMethodToUse: "FlowSOM", markersToClusterBy: "all", kValuesIWant: "20, 40, 60", knn: "20",
  dimRedMethodToUse: "UMAP", markersToDimRedBy: "type",
  runQC: "PeacoQC", useQC: "FALSE", runScGate: "FALSE", batchColumn: "",
  viridisColour: "lapaz", figureDPI: "120", gimmePDFs: "FALSE", greyscalePlots: "FALSE", quantileNormaliseAll: "FALSE",
  nCores: "4", ramPerCore: "6",
};

export const PRESETS = {
  quick: { name: "Quick look", tag: "proposed", time: "Minutes",
    blurb: "A peek out of the burrow, to check settings and cofactors first.",
    values: { ...STANDARD, downsampleTo: "2000", kValuesIWant: "20", knn: "20", runQC: "None" } },
  standard: { name: "Standard", tag: "today’s defaults", time: "About 10–30 minutes",
    blurb: "The pipeline’s own defaults, as they ship now.", values: { ...STANDARD } },
  thorough: { name: "Thorough", tag: "proposed", time: "An hour or more",
    blurb: "The full expedition, with every cell, the original PhenoGraph and PaCMAP.",
    values: { ...STANDARD, downsampleTo: "", clusteringMethodToUse: "Rphenograph", kValuesIWant: "15, 25, 45", knn: "25",
      dimRedMethodToUse: "pacmap", useQC: "TRUE", gimmePDFs: "TRUE" } },
};

/**
 * A sheet from an older version may lack the row of a newer setting. The
 * pipeline then uses its default, so give the sheet that row with that very
 * default: the result is the same, and the screens show what will be used
 * (a missing row would otherwise look like a blank one, which for
 * downsampleTo means every cell).
 */
export function withMissingSettings(meta) {
  const have = new Set((meta.pipeline_settings || []).map((s) => s.variable));
  const missing = Object.keys(STANDARD).filter((k) => !have.has(k));
  if (!missing.length) return meta;
  return { ...meta, pipeline_settings: [...(meta.pipeline_settings || []), ...missing.map((k) => ({ variable: k, setting: STANDARD[k], info: "" }))] };
}

// The settings of the metadata sheet the user uploaded, exactly as they
// arrived: { name, stamp, values } or null. The Analysis screen offers them as
// a "Your sheet" card, so they can be seen for what they are and got back
// after trying a preset. Kept for the session, like the rest of the setup.
const SHEET_KEY = "marmot.web.sheetSettings";
function loadSheet() {
  try { return JSON.parse(sessionStorage.getItem(SHEET_KEY) || "null"); } catch { return null; }
}
export const sheetSettings = writable(loadSheet());
export function keepSheetSettings(name, meta) {
  const row = (k) => (meta.pipeline_settings || []).find((s) => s.variable === k);
  const kept = { name, stamp: Date.now(),
    values: Object.fromEntries(Object.keys(STANDARD).map((k) => [k, String(row(k)?.setting ?? "")])) };
  sheetSettings.set(kept);
  try { sessionStorage.setItem(SHEET_KEY, JSON.stringify(kept)); } catch { /* fine */ }
}
export function forgetSheetSettings() {
  sheetSettings.set(null);
  try { sessionStorage.removeItem(SHEET_KEY); } catch { /* fine */ }
}

export const isOn = (v) => /^(true|t|yes|1)$/i.test(String(v ?? "").trim());
export const kList = (v) => String(v ?? "").split(/[,\s]+/).map((x) => x.trim()).filter(Boolean);

// Remembered settings live in this browser only (a convenience, nothing more)
const KEY = "marmot.web.savedSettings";
export function loadSaved() {
  try { return JSON.parse(localStorage.getItem(KEY) || "[]"); } catch { return []; }
}
export function saveSaved(list) {
  try { localStorage.setItem(KEY, JSON.stringify(list)); } catch { /* private window: fine */ }
}

/** A short description of a set of values, for the preset summary. */
export function summarise(v) {
  const ks = kList(v.kValuesIWant);
  return [
    ["Cells per file", v.downsampleTo ? Number(v.downsampleTo).toLocaleString("en-GB") : "Every cell"],
    ["Clustering", `${v.clusteringMethodToUse}, k ${ks.join(", ")}${ks.length > 1 ? ` (main ${v.knn})` : ""}`],
    ["Map in the report", { UMAP: "UMAP", TSNE: "t-SNE", pacmap: "PaCMAP", Mpacmap: "Mpacmap (fall-back)" }[v.dimRedMethodToUse] || v.dimRedMethodToUse],
    ["Quality control", v.runQC === "None" ? "None" : `${v.runQC}${isOn(v.useQC) ? ", applied" : " (reported, not applied)"}`],
    ["scGate", isOn(v.runScGate) ? "On" : "Off"],
    ["PDF figures", isOn(v.gimmePDFs) ? "Yes" : "No"],
  ];
}
