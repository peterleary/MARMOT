// A metadata sheet filled in before gating lists "a.fcs", but after Gate first
// the file here is "a_gated.fcs". These find which row belongs to which gated
// file, so the row (sample name, condition and the rest) follows its file.

/** The names a gated file had before gating, nearest first. `from` is what
 *  Gate first said: gated name -> the name it was gated from. For a file it
 *  didn't make in this session, its usual name ending is read instead. */
function earlierNames(name, from) {
  const out = [];
  let at = name;
  while (from[at] && !out.includes(from[at])) { at = from[at]; out.push(at); }
  if (!out.length) {
    const m = /^(.+)_gated(\.fcs)$/i.exec(name);
    if (m) out.push(m[1] + m[2]);
  }
  return out;
}

/**
 * Which sheet rows should be renamed: a Map of listed name -> gated name.
 * Only where there is no doubt: the listed file is not here, the gated one is
 * and has no row of its own, and no other file or row lays claim to it.
 */
export function gatedRenames(listed, here, from = {}) {
  const inSheet = new Set(listed), present = new Set(here);
  const claims = new Map();   // listed name -> the gated files that came from it
  for (const f of here) {
    if (inSheet.has(f)) continue;
    const old = earlierNames(f, from).find((n) => inSheet.has(n) && !present.has(n));
    if (old) claims.set(old, [...(claims.get(old) || []), f]);
  }
  const out = new Map();
  for (const [old, files] of claims) {
    if (files.length === 1 && listed.filter((n) => n === old).length === 1) out.set(old, files[0]);
  }
  return out;
}
