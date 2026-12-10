// Small helpers for the metadata sheet as the web screens use it. Study Data
// is a set of independent lists side by side (one per column), padded with
// blanks; File Data is one row per FCS file.
import { metadata, isDirty } from "../stores/metadata.js";

export const STUDY = {
  order: "Conditions Order",
  colours: "Condition colours",
  cells: "Cells per condition in UMAPs etc.",
  tests: "Conditions To Test",
  include: "Markers to include",
  type: "Marker Type",
  cofactor: "Cofactors for markers to use",
  display: "Display names for markers",
  exclude: "Markers to exclude completely",
  pairs: "Marker Pairs",
};

/** The non-blank values of one Study Data column, in order. */
export function studyList(meta, header) {
  const i = meta.study_data.headers.indexOf(header);
  return i < 0 ? [] : meta.study_data.rows.map((r) => (r[i] ?? "").toString().trim()).filter(Boolean);
}

/**
 * The rows of Study Data where `key` is filled in, each as [key, ...others],
 * every value from that same row. This is how the pipeline reads the columns
 * that belong to a marker or a condition, so a blank cell inside the key
 * column cannot shift its companions onto the wrong row.
 */
export function studyRowsBy(meta, key, others = []) {
  const h = meta.study_data.headers, ki = h.indexOf(key);
  if (ki < 0) return [];
  const cell = (r, i) => (i < 0 ? "" : (r[i] ?? "").toString().trim());
  const at = others.map((o) => h.indexOf(o));
  return meta.study_data.rows.filter((r) => cell(r, ki)).map((r) => [cell(r, ki), ...at.map((i) => cell(r, i))]);
}

/** Marker Type as the pipeline reads it: capitals and spaces around it ignored, so "Type" and "STATE " count. */
export const markerUse = (t) => { t = String(t ?? "").trim().toLowerCase(); return t === "type" || t === "state" ? t : ""; };

/** The key the pipeline compares names by (name_key in R/name_matching.R): capitals, spaces, hyphens and underscores ignored. */
export const nameKey = (x) => String(x ?? "").replace(/[\s_-]/g, "").toUpperCase();

/** Replace whole Study Data columns at once: { header: [values] }. Adds a missing column. */
export function setStudyColumns(cols) {
  metadata.update((m) => {
    const sd = { headers: [...m.study_data.headers], rows: m.study_data.rows.map((r) => [...r]) };
    for (const [h, vals] of Object.entries(cols)) {
      let i = sd.headers.indexOf(h);
      if (i < 0) { sd.headers.push(h); sd.rows.forEach((r) => r.push("")); i = sd.headers.length - 1; }
      while (sd.rows.length < vals.length) sd.rows.push(sd.headers.map(() => ""));
      sd.rows.forEach((r, k) => { while (r.length < sd.headers.length) r.push(""); r[i] = vals[k] ?? ""; });
    }
    // drop rows that ended up wholly blank at the bottom
    while (sd.rows.length && sd.rows[sd.rows.length - 1].every((v) => !String(v ?? "").trim())) sd.rows.pop();
    return { ...m, study_data: sd };
  });
  isDirty.set(true);
}

/** Set one File Data cell. */
export function setFileCell(row, header, value) {
  metadata.update((m) => {
    const fd = { headers: [...m.file_data.headers], rows: m.file_data.rows.map((r) => [...r]) };
    let i = fd.headers.indexOf(header);
    if (i < 0) { fd.headers.push(header); fd.rows.forEach((r) => r.push("")); i = fd.headers.length - 1; }
    fd.rows[row][i] = value;
    return { ...m, file_data: fd };
  });
  isDirty.set(true);
}

/** Add an empty File Data column. */
export function addFileColumn(header) {
  metadata.update((m) => {
    if (m.file_data.headers.includes(header)) return m;
    return { ...m, file_data: { headers: [...m.file_data.headers, header], rows: m.file_data.rows.map((r) => [...r, ""]) } };
  });
  isDirty.set(true);
}

/** What sits on the same row as each condition in Conditions Order: { condition: { colour, cells } }. */
export function besideConditions(meta) {
  return Object.fromEntries(studyRowsBy(meta, STUDY.order, [STUDY.colours, STUDY.cells]).map(([c, colour, cells]) => [c, { colour, cells }]));
}

/**
 * Write Conditions Order together with the columns the pipeline reads against
 * it row by row (the colours and the cells for the maps), so each condition
 * keeps its own. The one place the order is written.
 */
export function writeConditionsOrder(meta, next, beside = besideConditions(meta)) {
  const colours = meta.study_data.headers.includes(STUDY.colours) || next.some((c) => beside[c]?.colour);
  setStudyColumns({
    [STUDY.order]: next,
    ...(colours ? { [STUDY.colours]: next.map((c) => beside[c]?.colour || "") } : {}),
    [STUDY.cells]: next.map((c) => beside[c]?.cells || ""),
  });
}

/**
 * Keep Conditions Order in step with File Data: drop conditions no file uses,
 * add new ones at the end. A condition keeps its place, colour and cells when
 * the files spell it differently in a way the pipeline ignores (capitals,
 * spaces, hyphens, underscores), so a sheet's own order is not swapped for the
 * files' order, and when it was renamed (one name gone, one new name instead).
 * The order then takes the files' spelling, so screen and sheet agree.
 */
export function syncConditionsOrder(meta) {
  const ci = meta.file_data.headers.indexOf("condition");
  const used = ci < 0 ? [] : [...new Set(meta.file_data.rows.map((r) => (r[ci] || "").trim()).filter(Boolean))];
  const rows = studyRowsBy(meta, STUDY.order, [STUDY.colours, STUDY.cells]);
  const listed = rows.map((r) => r[0]);
  const fresh = used.filter((c) => !listed.includes(c));
  // What each listed condition is called in the files now (null: no file uses it)
  const now = listed.map((c) => {
    if (used.includes(c)) return c;
    const k = fresh.findIndex((u) => nameKey(u) === nameKey(c));
    return k < 0 ? null : fresh.splice(k, 1)[0];
  });
  const gone = now.flatMap((c, i) => (c === null ? [i] : []));
  if (gone.length === 1 && fresh.length === 1) now[gone[0]] = fresh.pop();
  const next = [...new Set([...now.filter((c) => c !== null), ...fresh])];
  if (next.join("\u0000") === listed.join("\u0000")) return;
  const beside = {};
  now.forEach((c, i) => { if (c !== null && !(c in beside)) beside[c] = { colour: rows[i][1], cells: rows[i][2] }; });
  writeConditionsOrder(meta, next, beside);
  // A condition that changed its name changes it in the comparisons too
  const renamed = new Map(listed.flatMap((c, i) => (now[i] !== null && now[i] !== c ? [[c, now[i]]] : [])));
  if (renamed.size) {
    const tests = studyList(meta, STUDY.tests);
    const respelt = tests.map((t) => {
      const m = t.match(/^\s*(.+?)\s+(over|vs\.?|versus)\s+(.+?)\s*$/i);
      return m && (renamed.has(m[1]) || renamed.has(m[3])) ? `${renamed.get(m[1]) ?? m[1]} ${m[2]} ${renamed.get(m[3]) ?? m[3]}` : t;
    });
    if (respelt.join("\u0000") !== tests.join("\u0000")) setStudyColumns({ [STUDY.tests]: respelt });
  }
}
