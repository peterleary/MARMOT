// One door to the outside world, for the desktop app (Tauri) and the web
// app (marmot-web) alike. The screens import from here, never from Tauri
// directly, so the same screens run in both.
//
// Desktop: everything goes to Tauri, exactly as before.
// Web: invoke() posts to /api/<command> on the marmot-web server, listen()
//      follows the server's event stream, and the file dialogs give way to
//      uploads (handled by the screens that need them).
// Local: the desktop app showing the web screens. The app runs the same
//      server inside itself, on this computer only, and its window shows
//      that page. So the screens are the web ones (isWeb is true), with
//      isLocal for the few things that differ on the user's own computer:
//      nothing is cleared at midnight, there are no downloads or new tabs in
//      the window (files are shown in the Finder, links open in the browser),
//      and MARMOT can be installed.
import { invoke as tauriInvoke } from "@tauri-apps/api/core";
import { listen as tauriListen } from "@tauri-apps/api/event";
import { open as tauriOpenDialog, save as tauriSaveDialog } from "@tauri-apps/plugin-dialog";
import { open as tauriOpenExternal } from "@tauri-apps/plugin-shell";

// The app's own server marks its page (see local_index in server.rs)
export const isLocal = typeof document !== "undefined"
  && document.querySelector('meta[name="marmot-mode"]')?.content === "local";
// Tauri's own commands are not used in local mode, even though the page sits
// in a Tauri window
export const isDesktop = typeof window !== "undefined" && !!window.__TAURI_INTERNALS__ && !isLocal;
export const isWeb = !isDesktop;

// ── Commands ────────────────────────────────────────────────────────────
export async function invoke(command, args = {}) {
  if (isDesktop) return tauriInvoke(command, args);
  const res = await fetch(`api/${command}`, {
    method: "POST",
    headers: { "Content-Type": "application/json" },
    body: JSON.stringify(args),
  });
  const text = await res.text();
  const body = text ? JSON.parse(text) : null;
  // Like Tauri: a failed command rejects with its error message
  if (!res.ok) throw (body && body.error) || `${command} failed (${res.status})`;
  return body;
}

// ── Events (pipeline log, install log, ...) ─────────────────────────────
let source = null;
const handlers = new Map();   // event name -> Set of callbacks

function eventSource() {
  if (source) return source;
  source = new EventSource("api/events");
  source.onmessage = (msg) => {
    let ev;
    try { ev = JSON.parse(msg.data); } catch { return; }
    for (const cb of handlers.get(ev.event) || []) cb({ event: ev.event, payload: ev.payload });
  };
  return source;
}

export async function listen(event, callback) {
  if (isDesktop) return tauriListen(event, callback);
  eventSource();
  if (!handlers.has(event)) handlers.set(event, new Set());
  handlers.get(event).add(callback);
  return () => handlers.get(event)?.delete(callback);   // unlisten, as Tauri gives
}

// ── Dialogs and links ───────────────────────────────────────────────────
// On the web there is no file dialog: callers get null and offer an upload.
export async function openDialog(options) {
  return isDesktop ? tauriOpenDialog(options) : null;
}
export async function saveDialog(options) {
  return isDesktop ? tauriSaveDialog(options) : null;
}
export async function openExternal(url) {
  if (isDesktop) return tauriOpenExternal(url);
  // Local: the app's window has no tabs, so links open in the user's own
  // browser (which can reach the app's page on this computer too)
  if (isLocal) return invoke("open_external", { url: new URL(url, window.location.href).href });
  window.open(url, "_blank", "noopener");
}
// Local: every link that would open a new tab (or leave the app's page)
// goes to the browser instead
if (isLocal) {
  document.addEventListener("click", (e) => {
    const a = e.target?.closest?.("a[href]");
    if (!a || a.hasAttribute("download")) return;
    if (a.target !== "_blank" && a.origin === window.location.origin) return;
    e.preventDefault();
    openExternal(a.href).catch(() => {});
  }, true);
}

/** Local: show a file of the work folder in the Finder (a folder is opened). */
export const revealPath = (path) => invoke("reveal_path", { path });
/** Local: open a file or folder of the work folder with the computer's own program. */
export const openPath = (path) => invoke("open_path", { path });

// ── Web only: uploads and downloads ─────────────────────────────────────
// Files go to the server's work area; links point back into it.

/** Upload files (File objects) into a new work folder, or into `folder`. */
export async function uploadFiles(files, folder = null) {
  const form = new FormData();
  if (folder) form.append("folder", folder);
  for (const f of files) form.append("files", f, f.name);
  const res = await fetch("api/upload", { method: "POST", body: form });
  const body = await res.json().catch(() => null);
  if (!res.ok) throw (body && body.error) || `Upload failed (${res.status})`;
  return body;   // { folder, files: [names] }
}

/**
 * Upload one file (into `folder`, or a new work folder), reporting progress.
 * onProgress(bytesSent) is called as it goes. Returns { folder, files } and
 * the request, so the caller can abort it (xhr.abort()).
 */
export function uploadFileWithProgress(file, folder, onProgress) {
  const xhr = new XMLHttpRequest();
  const done = new Promise((resolve, reject) => {
    const form = new FormData();
    if (folder) form.append("folder", folder);
    form.append("files", file, file.name);
    xhr.open("POST", "api/upload");
    xhr.upload.onprogress = (e) => { if (e.lengthComputable) onProgress?.(e.loaded); };
    xhr.onload = () => {
      let body = null;
      try { body = JSON.parse(xhr.responseText); } catch { /* not JSON */ }
      if (xhr.status >= 200 && xhr.status < 300 && body) resolve(body);
      else reject((body && body.error) || `Upload failed (${xhr.status})`);
    };
    xhr.onerror = () => reject(isLocal ? "The copy broke off." : "The connection to the server broke off.");
    xhr.onabort = () => reject("cancelled");
    xhr.send(form);
  });
  return { done, xhr };
}

/** Ask the browser for files, as a dialog would. Resolves to [] if cancelled. */
export function pickFiles({ accept = "", multiple = true } = {}) {
  return new Promise((resolve) => {
    const input = document.createElement("input");
    input.type = "file";
    input.accept = accept;
    input.multiple = multiple;
    input.onchange = () => resolve(Array.from(input.files || []));
    input.oncancel = () => resolve([]);
    input.click();
  });
}

/** A link to a file in the work area (reports open in the browser). */
export const fileUrl = (path) => `api/file?path=${encodeURIComponent(path)}`;
/** A link to a results folder as one zip. */
export const zipUrl = (path) => `api/zip?path=${encodeURIComponent(path)}`;

/**
 * Open the Explorer on a run's R_files. Desktop: a local Shiny window, as
 * before (local: in the user's browser). Web: the server starts it and the page opens it in a new tab (the
 * tab opens at once, so pop-up blockers allow it, then moves to the Explorer).
 */
export async function openExplorer(rFilesPath, rscriptPath) {
  if (isDesktop) return tauriInvoke("launch_shiny_app", { rscriptPath, rFilesPath });
  // Local: the app starts it, and it opens in the user's own browser
  if (isLocal) {
    const { url } = await invoke("launch_shiny_app", { rFilesPath });
    return openExternal(url);
  }
  const tab = window.open("", "_blank");
  if (tab) tab.document.write("<p style='font-family:sans-serif;padding:2rem'>Starting the MARMOT Explorer… (this can take a minute)</p>");
  try {
    const { url } = await invoke("launch_shiny_app", { rFilesPath });
    const target = new URL(url, window.location.href).toString();
    if (tab) tab.location.href = target; else window.open(target, "_blank");
  } catch (e) {
    if (tab) tab.close();
    throw e;
  }
}

/** Web: the results folders in the work area, newest first. */
export async function listResults() {
  return isWeb ? invoke("list_results") : [];
}
