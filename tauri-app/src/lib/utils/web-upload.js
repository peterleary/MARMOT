// Web app: files arrive by upload (button or drag and drop anywhere on the
// page) instead of a folder path. FCS files, and optionally the metadata
// sheet, go into one work folder on the server; then the sheet is opened, or
// the folder scanned exactly as "Open FCS Folder" does on the desktop.
import { writable } from "svelte/store";
import { invoke, uploadFileWithProgress, isLocal } from "../platform.js";
import { get } from "svelte/store";
import { metadata, isDirty, fcsFolder } from "../stores/metadata.js";
import { scanFcsFolder } from "./fcs-scan.js";
import { gatedRenames } from "./gated-names.js";
import { withMissingSettings, keepSheetSettings } from "../web/settings.js";

export const uploading = writable(false);
// What the last upload did, for the screen to say: { kind, text } or null
export const uploadNote = writable(null);
// The FCS files actually in the upload folder (to mark sheet rows without one)
export const uploadedFcs = writable([]);
// True once the nightly clear-out is found to have taken the upload folder,
// until files are uploaded again (the rows then show as not uploaded)
export const clearedOut = writable(false);

/**
 * Is the upload folder still on the server? The nightly clear-out deletes it
 * while the page stays open. If the server says it is gone, say so plainly and
 * forget the folder, so the next upload makes a fresh one. Returns false if
 * the folder was gone.
 */
export async function checkUploadFolder() {
  const folder = get(fcsFolder);
  if (!folder) return true;
  let gone = false;
  try {
    const files = await invoke("scan_fcs_folder", { path: folder });
    // a folder that had files and now has none was emptied
    gone = files.length === 0 && get(uploadedFcs).length > 0;
    if (!gone) uploadedFcs.set(files);
  } catch (e) {
    // the server's own answer (a string) means the folder is not there; a
    // broken connection (anything else) proves nothing
    gone = typeof e === "string";
  }
  if (!gone) return true;
  fcsFolder.set("");
  uploadedFcs.set([]);
  clearedOut.set(true);
  uploadNote.set({ kind: "warn", text: CLEARED });
  return false;
}
// (local: nothing is cleared by the app, so the user moved or deleted the folder)
const CLEARED = isLocal
  ? "The folder with your uploaded files is no longer in your MARMOT folder. What you filled in is still here. Upload the files again to carry on."
  : "The nightly clear-out removed your uploaded files from the server. What you filled in is still here. Upload the files again to carry on.";

// Rows written before gating follow their files to the gated ones ("a.fcs" to
// "a_gated.fcs"), with everything filled in for them. Returns how many did.
function followGated(files) {
  const fd = get(metadata).file_data, fi = fd.headers.indexOf("file_name");
  if (fi < 0) return 0;
  const name = (r) => (r[fi] || "").trim();
  const to = gatedRenames(fd.rows.map(name), files, get(gateRecord)?.from);
  if (to.size) metadata.update((m) => ({ ...m, file_data: { headers: fd.headers,
    rows: fd.rows.map((r) => to.has(name(r)) ? r.map((v, i) => (i === fi ? to.get(name(r)) : v)) : r) } }));
  return to.size;
}
const followed = (n) => `${n} ${n === 1 ? "row now points" : "rows now point"} to the gated ${n === 1 ? "file" : "files"}`;

// After a sheet arrives: keep its rows for files that are here, add rows for
// uploaded files it doesn't list, and say what didn't line up. Rows for files
// not here are kept (they may be uploaded next) and marked on screen.
async function reconcile(folder) {
  const files = await invoke("scan_fcs_folder", { path: folder }).catch(() => []);
  uploadedFcs.set(files);
  const gated = followGated(files);
  let added = 0, missing = 0;
  metadata.update((m) => {
    const fd = { headers: [...m.file_data.headers], rows: m.file_data.rows.map((r) => [...r]) };
    for (const h of ["file_name", "sample_id", "condition"]) if (!fd.headers.includes(h)) { fd.headers.push(h); fd.rows.forEach((r) => r.push("")); }
    const fi = fd.headers.indexOf("file_name"), si = fd.headers.indexOf("sample_id");
    const listed = new Set(fd.rows.map((r) => (r[fi] || "").trim()));
    missing = [...listed].filter((f) => f && !files.includes(f)).length;
    for (const f of files) {
      if (listed.has(f)) continue;
      const row = fd.headers.map(() => "");
      row[fi] = f; row[si] = f.replace(/\.fcs$/i, "");
      fd.rows.push(row); added++;
    }
    return { ...m, file_data: fd };
  });
  return { added, missing, gated, here: files.length };
}

/** Once files are on the server: read the sheet, or scan the FCS files. */
async function afterUpload(folder, names) {
  clearedOut.set(false);
  {
    const sheet = names.find((n) => /\.xlsx$/i.test(n));
    if (sheet) {
      const data = withMissingSettings(await invoke("read_excel", { path: folder + "/" + sheet }));
      metadata.set(data);
      keepSheetSettings(sheet, data);
      isDirty.set(false);
      fcsFolder.set(folder);
      const { added, missing, gated } = await reconcile(folder);
      const bits = [];
      if (gated) bits.push(followed(gated));
      if (added) bits.push(`${added} uploaded ${added === 1 ? "file wasn't" : "files weren't"} in it, so the marmots added ${added === 1 ? "a row" : "rows"}`);
      if (missing) bits.push(`${missing} of its files ${missing === 1 ? "isn't" : "aren't"} uploaded (marked below)`);
      uploadNote.set({ kind: missing ? "warn" : "info", text: `Read your metadata sheet, ${sheet}.` + (bits.length ? " " + bits.join("; ") + "." : "") });
    } else {
      // Keep what was already typed in for files we knew about
      const gated = followGated(await invoke("scan_fcs_folder", { path: folder }).catch(() => []));
      const before = get(metadata).file_data;
      const fn = before.headers.indexOf("file_name");
      const kept = new Map(fn < 0 ? [] : before.rows.map((r) => [r[fn], r]));
      const result = await scanFcsFolder(folder);
      uploadedFcs.set(await invoke("scan_fcs_folder", { path: folder }).catch(() => []));
      if (kept.size) {
        metadata.update((m) => {
          const i = m.file_data.headers.indexOf("file_name");
          const headers = [...new Set([...m.file_data.headers, ...before.headers])];
          // rows for files not here are kept (they may be uploaded next), in their order
          const here = new Map(m.file_data.rows.map((r) => [r[i], r]));
          const none = m.file_data.headers.map(() => "");
          const names = [...new Set([...[...kept.keys()].filter((f) => f), ...here.keys()])];
          const rows = names.map((f) => {
            const r = here.get(f) || none, old = kept.get(f);
            return headers.map((h) => {
              const o = old ? old[before.headers.indexOf(h)] : undefined;
              const n = r[m.file_data.headers.indexOf(h)];
              return (o ?? "") !== "" ? o : (n ?? "");
            });
          });
          return { ...m, file_data: { headers, rows } };
        });
      }
      if (gated) uploadNote.set({ kind: result?.kind || "info", text: `${followed(gated)}, with what you had filled in.${result ? " " + result.text : ""}` });
      else if (result) uploadNote.set(result);
    }
  }
}

// ── Web: choose first, then upload with progress ─────────────────────────
// Dropped or chosen files wait in a list; nothing leaves the computer until
// "Upload all". Then they go one at a time, so the screen can show which
// file, how far, how fast, and Cancel can stop it.

export const pending = writable([]);       // File objects waiting to go
export const progress = writable(null);    // { sent, total, file, index, count, started } while uploading
export const BIG_BYTES = 1024 ** 3;        // above this, warn that the server will be slow
// The server's limit for one upload folder, and how much this one holds
export const limits = writable({ max: null, used: 0 });
export async function refreshLimits() {
  const r = await invoke("web_limits", { folder: get(fcsFolder) || "" }).catch(() => null);
  if (r) limits.set({ max: r.max_upload_bytes, used: r.used_bytes });
}

export function addPending(files) {
  const ok = Array.from(files).filter((f) => /\.(fcs|xlsx)$/i.test(f.name));
  const skipped = Array.from(files).length - ok.length;
  pending.update((list) => {
    const byName = new Map(list.map((f) => [f.name, f]));
    for (const f of ok) byName.set(f.name, f);       // the same name again replaces it
    return [...byName.values()];
  });
  if (skipped) uploadNote.set({ kind: "warn", text: `${skipped} ${skipped === 1 ? "file was" : "files were"} left out. Only .fcs files and the metadata sheet (.xlsx) can be uploaded.` });
}
// Gate first (beta): what the gate helper handed back. The gated files take
// the place of their originals in the waiting list; the record of the gates
// stays here for the screen to offer as downloads. `names` are the gated
// files' names, `from` says which file each was gated from, and `failed` the
// files Gate first could not use, which are still in the list as they came.
// `originals` and `state` are the ungated files and the gates as they were
// left, so that Gate first can be opened again and the gates changed (until
// the page is reloaded, as a browser cannot keep hold of files longer).
export const gateRecord = writable(null);   // { gates, files, kept, of, skipped, failed, names, from, json, xml, compensation, originals, state } or null
export async function applyGated(result) {
  const before = get(gateRecord);
  const names = result.files.map((f) => f.name);
  // (made anew here, as the gate helper's own page is about to go)
  const originals = result.originals.map((f) => new File([f], f.name));
  const made = result.files.map((f) => new File([f.bytes], f.name, { type: "application/octet-stream" }));
  // Gates changed: the files of the earlier gates go, here and on the server,
  // so none of them can end up in the analysis beside the new ones
  const old = before?.names || [];
  const stale = old.filter((n) => get(uploadedFcs).includes(n));
  for (const n of stale) await invoke("delete_upload_file", { path: get(fcsFolder) + "/" + n });
  if (stale.length) { uploadedFcs.update((l) => l.filter((f) => !stale.includes(f))); uploadNote.set(null); refreshLimits(); }
  const gone = new Set([...old, ...result.files.map((f) => f.from), ...result.skipped]);
  pending.update((list) => [...list.filter((f) => !gone.has(f.name)), ...made]);
  gateRecord.set({
    gates: result.gates, files: made.length, skipped: result.skipped, failed: result.failed || [],
    names, from: Object.fromEntries(result.files.map((f) => [f.name, f.from])),
    kept: result.files.reduce((n, f) => n + f.events, 0), of: result.files.reduce((n, f) => n + f.of, 0),
    json: result.gatesJson, xml: result.gatesXml, compensation: result.compensation || "", originals, state: result.state,
  });
}
export function removePending(name) { pending.update((l) => l.filter((f) => f.name !== name)); }
export function clearPending() { pending.set([]); }

let current = null;   // the request in flight, for Cancel
let cancelled = false;
export function cancelUpload() { cancelled = true; current?.abort(); }

export async function uploadAll() {
  // The sheet goes last, so it is read once every FCS file is there
  const files = [...get(pending)].sort((a, b) => /\.xlsx$/i.test(a.name) - /\.xlsx$/i.test(b.name));
  if (!files.length) return;
  const total = files.reduce((n, f) => n + f.size, 0);
  cancelled = false;
  uploading.set(true);
  uploadNote.set(null);
  // The folder may have gone in the nightly clear-out: then a fresh one is made
  const wasCleared = !(await checkUploadFolder());
  let folder = get(fcsFolder) || null, sentBefore = 0;
  const names = [];
  progress.set({ sent: 0, total, file: files[0].name, index: 0, count: files.length, started: Date.now() });
  try {
    for (let i = 0; i < files.length; i++) {
      const f = files[i];
      progress.update((p) => ({ ...p, file: f.name, index: i }));
      const { done, xhr } = uploadFileWithProgress(f, folder, (b) => progress.update((p) => ({ ...p, sent: sentBefore + b })));
      current = xhr;
      const body = await done;
      folder = body.folder;
      names.push(...body.files);
      sentBefore += f.size;
      pending.update((l) => l.filter((x) => x !== f));   // this one is safely there
    }
    current = null;
    progress.update((p) => ({ ...p, sent: total, file: "", reading: true }));
    // a file sent again under the same name is a new file: forget what was known of it
    uploadedFcs.update((l) => l.filter((f) => !names.includes(f)));
    await afterUpload(folder, names);
    // keep saying why the earlier files are gone, beside what this upload found
    if (wasCleared) uploadNote.update((n) => ({ kind: "warn", text: (isLocal ? "Your earlier uploads were no longer in your MARMOT folder, so these files went into a fresh folder." : "The nightly clear-out had removed your earlier uploads, so these files went into a fresh folder.") + (n ? " " + n.text : "") }));
    await refreshLimits();
  } catch (e) {
    if (folder && names.length) await afterUpload(folder, names).catch(() => {});   // keep what did arrive
    uploadNote.set(cancelled
      ? { kind: "warn", text: `Upload cancelled. ${names.length} of ${files.length} files arrived; the rest are still in the list.` }
      : { kind: "warn", text: "The upload failed. " + (e.message || e) + " The files that didn't arrive are still in the list." });
  } finally {
    current = null;
    uploading.set(false);
    progress.set(null);
  }
}
