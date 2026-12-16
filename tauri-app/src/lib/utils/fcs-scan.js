import { invoke } from "../platform.js";
import { get } from "svelte/store";
import { metadata, isDirty, fcsFolder } from "../stores/metadata.js";

/**
 * Point the app at a folder of FCS files. Enumerates the `.fcs` files,
 * populates the file_data table (one row per file, file_name + sample_id
 * pre-filled), peeks the first file for marker info, and auto-fills the
 * Study Data markers column if it's currently empty.
 *
 * Returns a small status object used by the UI to show info/warning banners.
 *   { kind: "info" | "warn", text: string } | null
 *
 * Shared between Toolbar's Browse button and FileData's Scan FCS Folder
 * button so both entry points behave identically.
 */
export async function scanFcsFolder(selectedPath) {
  fcsFolder.set(selectedPath);

  const files = await invoke("scan_fcs_folder", { path: selectedPath });

  // (a new object each time: the screens redraw only when they are given one)
  metadata.update((m) => {
    const was = m.file_data.headers, first = ["file_name", "sample_id", "condition"];
    const headers = was.includes("file_name") ? was : [...first, ...was.filter((h) => !first.includes(h))];
    const rows = files.map((fname) => headers.map((h) =>
      h === "file_name" ? fname : h === "sample_id" ? fname.replace(/\.fcs$/i, "") : ""));
    return { ...m, file_data: { headers, rows } };
  });

  isDirty.set(true);

  if (files.length === 0) {
    return { kind: "warn", text: `No .fcs files found in ${selectedPath}.` };
  }

  // Peek the first FCS file for marker info
  try {
    const firstPath = `${selectedPath}/${files[0]}`;
    const peeked = await invoke("peek_fcs_markers", { path: firstPath });
    return autoFillMarkers(peeked, files[0]);
  } catch (e) {
    console.warn("Marker peek failed:", e);
    return {
      kind: "warn",
      text: `Could not read markers from ${files[0]}: ${e}`,
    };
  }
}

// Prefer $PnS (long name) when present; fall back to $PnN (channel name).
// Each channel appears in EXACTLY ONE column:
//   - real markers → "Markers to include"
//   - scatter / time / CyTOF metadata → "Markers to exclude completely"
// The user can move individual entries between columns if they disagree
// (e.g. keep SSC-A as a lineage feature by cutting it from exclude and
// pasting into include).
function autoFillMarkers(peeked, sourceFile) {
  const asName = (p) =>
    (p.long_name && p.long_name.trim()) || p.short_name.trim();

  const includeNames = peeked
    .filter((p) => !p.is_scatter)
    .map(asName)
    .filter((n) => n);
  const excludeNames = peeked
    .filter((p) => p.is_scatter)
    .map(asName)
    .filter((n) => n);

  if (includeNames.length === 0 && excludeNames.length === 0) {
    return { kind: "warn", text: `No channels detected in ${sourceFile}.` };
  }

  let filled = false;
  let existed = false;
  metadata.update((m) => {
    const mkIdx = m.study_data.headers.findIndex((h) =>
      /include|cluster/i.test(h)
    );
    const exIdx = m.study_data.headers.findIndex((h) =>
      /exclude/i.test(h)
    );
    if (mkIdx < 0) return m;

    const existing = m.study_data.rows
      .map((r) => (r[mkIdx] || "").trim())
      .filter((v) => v);

    if (existing.length > 0) {
      existed = true;
      return m;
    }

    const blank = m.study_data.headers.map(() => "");
    const n = Math.max(m.study_data.rows.length, includeNames.length, excludeNames.length);
    const rows = Array.from({ length: n }, (_, i) => {
      const r = [...(m.study_data.rows[i] || blank)];
      if (i < includeNames.length) r[mkIdx] = includeNames[i];
      if (exIdx >= 0 && i < excludeNames.length) r[exIdx] = excludeNames[i];
      return r;
    });
    filled = true;
    return { ...m, study_data: { ...m.study_data, rows } };
  });

  if (filled) {
    isDirty.set(true);
    const named = peeked.some((p) => p.long_name && p.long_name.trim() && p.long_name.trim() !== p.short_name.trim());
    if (!named) {
      return {
        kind: "warn",
        text: `${sourceFile} has no marker names, so the marmots couldn't tell markers from other channels. Check the markers by hand. ${includeNames.length} channels are under markers, and ${excludeNames.length} (scatter, time and the like) are not.`,
      };
    }
    const others = excludeNames.length
      ? ` The other ${excludeNames.length} channels (scatter, time, and channels without a marker name, such as raw detectors) are under "Markers to exclude completely".`
      : "";
    return {
      kind: "info",
      text: `Found ${includeNames.length} markers in ${sourceFile}.${others}`,
    };
  }
  if (existed) {
    const totalNames = includeNames.length + excludeNames.length;
    return {
      kind: "info",
      text: `Found ${totalNames} channels in ${sourceFile}. Your marker list was already filled in, so the marmots left it as it was.`,
    };
  }
  return null;
}
