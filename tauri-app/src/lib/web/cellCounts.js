// Cells in each uploaded file, from its header ($TOT), asked of the server
// once per set of files and shared by every screen that needs it.
import { writable, derived, get } from "svelte/store";
import { invoke } from "../platform.js";
import { metadata, fcsFolder } from "../stores/metadata.js";
import { uploadedFcs } from "../utils/web-upload.js";

export const fileCells = writable({});   // file name -> cells (null if unreadable)
let lastKey = "", lastFolder = "";

const wanted = derived([metadata, fcsFolder, uploadedFcs], ([$m, $f, $up]) => {
  const fd = $m.file_data, fi = fd.headers.indexOf("file_name");
  // Only files that are on the server: a file the sheet lists but that is not
  // uploaded yet has no count, and must not be remembered as unreadable
  return { folder: $f, up: $up, files: fd.rows.map((r) => (r[fi] || "").trim()).filter((f) => f && $up.includes(f)) };
});

wanted.subscribe(({ folder, up, files }) => {
  // a different upload folder holds different files, whatever their names
  if (folder !== lastFolder) { lastFolder = folder; lastKey = ""; fileCells.set({}); }
  // a file that has gone from the server may come back with other cells in it
  if (Object.keys(get(fileCells)).some((f) => !up.includes(f))) {
    lastKey = "";
    fileCells.update((h) => Object.fromEntries(Object.entries(h).filter(([f]) => up.includes(f))));
  }
  if (!folder || !files.length) return;
  const have = get(fileCells);
  const missing = files.filter((f) => !(f in have));
  const key = folder + "|" + missing.join("|");
  if (!missing.length || key === lastKey) return;
  lastKey = key;
  invoke("fcs_cell_counts", { folder, files: missing })
    .then((c) => { if (get(fcsFolder) === folder) fileCells.update((h) => ({ ...h, ...(c || {}) })); })
    .catch(() => { lastKey = ""; });
});
