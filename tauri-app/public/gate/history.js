// What undo goes back through. After every change the page asks `note()` to look at the gates and the
// compensation; if they differ from the last time, the change gets a line of its own, put into words by
// comparing the two. So no button has to remember to say what it did.
// The axes and "Apply to every sample" are not in here: they are how you look and work, not what you made.

import { S, keepGates, putGates, chanLabel, chan } from './cyto.js';

const MOST = 200;
let list = [], at = -1;   // { was: the gates as they stood, says, when, typed }, oldest first; `at` is where you are

export const past = () => ({ list, at });
export const canUndo = () => at > 0;
export const canRedo = () => at < list.length - 1;

const short = (name) => { const c = chan(name); return (c && c.label) || chanLabel(name); };
const ofGate = (k, id) => k.samples.map((s) => JSON.stringify(s.gates[id] || 0));
const numbers = (m) => (m ? JSON.stringify([m.names, m.matrix.map((r) => Array.from(r))]) : '');
const sameComp = (a, b) => a.comp.mode === b.comp.mode && (a.comp.own === b.comp.own || numbers(a.comp.own) === numbers(b.comp.own));
const same = (a, b) => sameComp(a, b) && JSON.stringify([a.steps, a.samples]) === JSON.stringify([b.steps, b.samples]);

/** One number of the matrix that changed, if only one did. */
function oneSpill(a, b) {
  if (!a || !b || a.names.join() !== b.names.join()) return null;
  let hit = null;
  for (let i = 0; i < a.names.length; i++) for (let j = 0; j < a.names.length; j++) {
    if (a.matrix[i][j] === b.matrix[i][j]) continue;
    if (hit) return null;
    hit = { from: a.names[i], into: a.names[j], v: b.matrix[i][j] };
  }
  return hit;
}

/** What happened between two moments: { says, gate: the gate it happened to, typed: which number was being typed }. */
function between(a, b, nameOf) {
  const had = new Map(a.steps.map((t) => [t.id, t])), has = new Map(b.steps.map((t) => [t.id, t]));
  const added = b.steps.find((t) => !had.has(t.id)), gone = a.steps.find((t) => !has.has(t.id));
  if (added) return { says: `Added ${added.name}`, gate: added.id };
  if (gone) return { says: `Removed ${gone.name}`, gate: gone.id };   // so undoing it shows the gate that came back
  for (const t of b.steps) {
    const o = had.get(t.id);
    if (o.x !== t.x || o.y !== t.y) return { says: `Moved ${t.name} to ${short(t.x)} and ${short(t.y)}`, gate: t.id };
    if (o.side !== t.side) return { says: `Kept the other side in ${t.name}`, gate: t.id };
  }
  for (const t of b.steps) {
    const was = ofGate(a, t.id), now = ofGate(b, t.id), hit = now.flatMap((g, i) => (g !== was[i] ? [i] : []));
    if (!hit.length) continue;
    const where = hit.length === 1 ? nameOf(b.samples[hit[0]].id) : hit.length === now.length ? 'every sample' : `${hit.length} samples`;
    return { says: hit.every((i) => now[i] === '0') ? `Put back the marmots' ${t.name} in ${where}` : `Changed ${t.name} in ${where}`, gate: t.id };
  }
  if (!sameComp(a, b)) {
    const one = b.comp.mode === 'own' && oneSpill(a.comp.own, b.comp.own);
    if (one) return { says: `Spill of ${short(one.from)} into ${short(one.into)} to ${+(100 * one.v).toFixed(2)}%`, typed: `${one.from}|${one.into}` };
    if (a.comp.own && !b.comp.own) return { says: 'Threw my matrix away' };
    if (a.comp.mode !== b.comp.mode) return { says: b.comp.mode === 'off' ? 'Switched compensation off' : b.comp.mode === 'file' ? "Applied each file's matrix" : 'Applied my own matrix' };
    return { says: 'Changed my matrix' };
  }
  const named = b.steps.find((t) => had.get(t.id).name !== t.name);
  return { says: named ? `Renamed ${had.get(named.id).name} to ${named.name}` : 'Changed the gates', gate: named && named.id };
}

/** Start again from the gates as they are now: files came in, so what went before no longer fits them. */
export function startHistory(says) { list = S.samples.length ? [{ was: keepGates(), says }] : []; at = list.length - 1; }

/** Call after anything that may have changed the gates. `nameOf` gives a sample's short name. */
export function note(nameOf) {
  if (at < 0) return;
  const now = keepGates();
  if (same(list[at].was, now)) return;
  const what = between(list[at].was, now, nameOf), when = Date.now(), last = list[at];
  list.length = at + 1;   // a new change after an undo: what was undone is gone
  // a number held on an arrow key, or typed digit by digit, is one change
  if (what.typed && last.typed === what.typed && when - last.when < 2000) { Object.assign(last, { was: now, says: what.says, when }); return; }
  list.push({ was: now, when, ...what });
  if (list.length > MOST) list.splice(1, 1);   // the first one, where it all began, stays
  at = list.length - 1;
}

/** Go to a moment in the list. Returns the id of the gate to show, if a gate is what changed. */
export function goTo(i) {
  if (i < 0 || i >= list.length || i === at) return null;
  const gate = list[i < at ? i + 1 : i].gate;   // back: what was undone last; forward: what was done last
  at = i;
  putGates(list[i].was);
  return gate || null;
}
