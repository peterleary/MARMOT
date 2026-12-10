<script>
  // Step 2: groups and comparisons. The order of the conditions (first = the
  // reference, and the order in every figure), their colours, what to
  // compare. (How many cells the maps show is on the Analysis step, Maps tab.)
  import { metadata } from "../stores/metadata.js";
  import { conditionOrder, conditionColours, POOL } from "./colours.js";
  import { STUDY, studyList, setStudyColumns, syncConditionsOrder, besideConditions, writeConditionsOrder } from "./sheet.js";

  let { go } = $props();

  // Chosen colours reach the report only once the pipeline reads the
  // "Condition colours" column; until then the picker stays hidden.
  const COLOUR_PICKER = true;

  $effect(() => { syncConditionsOrder($metadata); });

  let order = $derived(conditionOrder($metadata));
  let auto = $derived(conditionColours($metadata));
  // What the sheet holds beside each condition, on its own row: its colour and
  // its cells for the maps. They travel with the condition whenever the order
  // is written, exactly as the sheet had them.
  let beside = $derived(besideConditions($metadata));
  let own = $derived(Object.fromEntries(Object.entries(beside).map(([c, b]) => [c, b.colour]).filter(([, v]) => /^#[0-9A-Fa-f]{6}$/.test(v))));
  let colourOf = (c) => own[c] || auto[c];

  let fd = $derived($metadata.file_data);
  let samplesOf = $derived.by(() => {
    const ci = fd.headers.indexOf("condition"), si = fd.headers.indexOf("sample_id");
    const out = {};
    for (const r of fd.rows) { const c = (r[ci] || "").trim(); if (c) (out[c] ||= []).push(r[si]); }
    return out;
  });

  const writeOrder = (next, b = beside) => writeConditionsOrder($metadata, next, b);
  function move(i, d) {
    const j = i + d;
    if (j < 0 || j >= order.length) return;
    const o = [...order]; [o[i], o[j]] = [o[j], o[i]];
    // A lone "second over the reference" comparison follows the new reference,
    // and only then: moving any other condition leaves the comparison as it is
    const follow = comps.length === 1 && comps[0].a === order[1] && comps[0].b === order[0] && o[0] !== order[0];
    writeOrder(o);
    if (follow && o.length >= 2) writeComps([{ a: o[1], b: o[0] }]);
  }

  let open = $state(null);
  function setColour(c, hex) {
    writeOrder(order, { ...beside, [c]: { ...beside[c], colour: hex ? hex.toUpperCase() : "" } });
  }

  // ── Comparisons: "A over B" rows in Conditions To Test ────────────────
  let comps = $derived(studyList($metadata, STUDY.tests).map((t) => {
    const m = t.match(/^\s*(.+?)\s+(?:over|vs\.?|versus)\s+(.+?)\s*$/i);
    return m ? { a: m[1], b: m[2] } : { a: "", b: "", raw: t };
  }));
  function writeComps(list) {
    setStudyColumns({ [STUDY.tests]: list.map((k) => (k.raw && !k.a ? k.raw : `${k.a} over ${k.b}`)) });
  }
  function setComp(i, side, v) { const l = comps.map((k) => ({ ...k })); l[i][side] = v; writeComps(l); }
  function addComp() {
    const used = new Set(comps.map((k) => k.a + "|" + k.b));
    const ref = order[0];
    const a = order.slice(1).find((c) => !used.has(c + "|" + ref)) || order[1] || order[0];
    writeComps([...comps, { a, b: ref }]);
  }
  function removeComp(i) { writeComps(comps.filter((_, k) => k !== i)); }

  // Start with one comparison against the reference, as most people want
  let startedComps = false;
  $effect(() => {
    if (order.length >= 2 && studyList($metadata, STUDY.tests).length === 0 && !startedComps) {
      startedComps = true;
      writeComps([{ a: order[1], b: order[0] }]);
    }
  });

  let checks = $derived.by(() => {
    const out = [];
    const nS = order.map((c) => (samplesOf[c] || []).length);
    out.push({ ok: true, text: `${order.length} conditions, ${nS.join(" / ")} samples` });
    if (nS.some((n) => n < 2)) out.push({ ok: false, text: "A condition with one sample can't be tested. DA and DS need at least two per group." });
    const pid = fd.headers.find((h) => /patient/i.test(h));
    if (pid) {
      const pi = fd.headers.indexOf(pid), ci = fd.headers.indexOf("condition");
      const byP = {};
      fd.rows.forEach((r) => { const p = (r[pi] || "").trim(); if (p) (byP[p] ||= new Set()).add(r[ci]); });
      const full = Object.values(byP).filter((s) => s.size === order.length).length;
      if (full) out.push({ ok: true, text: `${full} ${pid} values have a sample in every condition. MARMOT doesn't pair them in the tests; it's noted here so you know.`, muted: true });
    }
    const bad = comps.filter((k) => !order.includes(k.a) || !order.includes(k.b) || k.a === k.b);
    if (!comps.length) out.push({ ok: false, text: "No comparisons yet, so the report will have no DA or DS." });
    else if (bad.length) out.push({ ok: false, text: "A comparison names a condition that isn't in your files, or compares a condition with itself." });
    else out.push({ ok: true, text: comps.length === 1 ? `One comparison, ${comps[0].a} over ${comps[0].b}` : `${comps.length} comparisons` });
    return out;
  });
  let canGo = $derived(order.length >= 2 && comps.length > 0 && !checks.some((c) => !c.ok));
</script>

<div>
  <h1>Groups and comparisons</h1>
  <p class="lede">Put the conditions in the order you want them in every figure, then say what to compare.</p>
</div>

<div class="cols">
  <div class="main">
    <section class="card">
      <h2>Conditions, in order</h2>
      <p class="hint" style="margin-bottom: 14px">The first is the reference in comparisons and comes first in figures.</p>
      <div class="list">
        {#each order as c, i (c)}
          <div class="cond">
            {#if COLOUR_PICKER}
              <button type="button" class="sw" aria-label="Colour for {c}" style="background: {colourOf(c)}" onclick={() => (open = open === c ? null : c)}></button>
            {:else}
              <span class="sw" style="background: {colourOf(c)}" title="The colour {c} gets in the report"></span>
            {/if}
            <span class="name">{c}</span>
            <span class="hint">{(samplesOf[c] || []).length} samples</span>
            {#if i === 0}<span class="pill" style="background: var(--soft); color: var(--brown)">reference</span>{/if}
            <span class="moves">
              <button type="button" class="icon" aria-label="Move {c} up" disabled={i === 0} onclick={() => move(i, -1)}>
                <svg aria-hidden="true" width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><path d="M6 15l6-6 6 6"/></svg></button>
              <button type="button" class="icon" aria-label="Move {c} down" disabled={i === order.length - 1} onclick={() => move(i, 1)}>
                <svg aria-hidden="true" width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><path d="M6 9l6 6 6-6"/></svg></button>
            </span>
          </div>
          {#if COLOUR_PICKER && open === c}
            <div class="picker">
              {#each POOL.slice(0, 9) as hex}
                <button type="button" class="sw" aria-label="Use {hex}" style="background: {hex}" onclick={() => { setColour(c, hex); open = null; }}></button>
              {/each}
              <label class="hint own">or your own <input type="color" value={colourOf(c)} oninput={(e) => setColour(c, e.target.value)}></label>
              <button type="button" class="btn sm" style="margin-left: auto" onclick={() => { setColour(c, null); open = null; }}>Back to the default</button>
            </div>
          {/if}
        {/each}
      </div>
      <p class="hint" style="margin-top: 12px">
        {#if COLOUR_PICKER}
          {Object.keys(own).length ? "Your colours go into every figure in the report." : "The marmots colour conditions by their order. Click a swatch to choose your own, and it goes into the report."}
        {:else}
          These are the colours the report will use; they follow the order.
        {/if}
      </p>
    </section>

    <section class="card">
      <h2>Comparisons</h2>
      <p class="hint" style="margin-bottom: 14px">Each one gets differential abundance and differential state.</p>
      <div class="list">
        {#each comps as k, i}
          <div class="comp">
            <label class="hint" for="ca{i}">Compare</label>
            <select id="ca{i}" value={k.a} onchange={(e) => setComp(i, "a", e.target.value)}>
              {#each order as c}<option value={c}>{c}</option>{/each}
            </select>
            <span class="hint" style="font-size: 14px">over</span>
            <select aria-label="Baseline for comparison {i + 1}" value={k.b} onchange={(e) => setComp(i, "b", e.target.value)}>
              {#each order as c}<option value={c}>{c}</option>{/each}
            </select>
            <button type="button" class="icon" style="margin-left: auto" aria-label="Remove comparison {i + 1}" onclick={() => removeComp(i)}>
              <svg aria-hidden="true" width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><path d="M6 6l12 12M18 6L6 18"/></svg></button>
          </div>
        {/each}
      </div>
      <button type="button" class="btn" style="margin-top: 12px" onclick={addComp}>Add a comparison</button>
    </section>

  </div>

  <aside class="card" aria-label="Design check">
    <h2>Design check</h2>
    {#each checks as c}
      <div class="chk-row" class:muted={c.muted}><span style="color: {c.ok ? 'var(--teal)' : 'var(--red)'}">{c.ok ? "✓" : "!"}</span><span>{c.text}</span></div>
    {/each}
  </aside>
</div>

<div class="footer">
  <button type="button" class="back" onclick={() => go(1)}>Back</button>
  <button type="button" class="primary" disabled={!canGo} onclick={() => go(3)}>Next, markers</button>
</div>

<style>
  .cols { display: flex; flex-wrap: wrap; gap: 20px; align-items: flex-start; }
  .main { flex: 999 1 420px; min-width: 0; display: flex; flex-direction: column; gap: 20px; }
  aside { flex: 1 1 260px; display: flex; flex-direction: column; gap: 12px; }
  .list { display: flex; flex-direction: column; gap: 8px; }
  .cond { display: flex; align-items: center; gap: 12px; padding: 10px 12px; border: 1px solid var(--line); border-radius: 10px; }
  .name { font-size: 15px; font-weight: 500; }
  .sw { width: 22px; height: 22px; border-radius: 6px; border: 2px solid #fff; box-shadow: 0 0 0 1px var(--line2); padding: 0; flex: 0 0 auto; }
  button.sw { cursor: pointer; }
  .moves { margin-left: auto; display: flex; gap: 6px; }
  .icon { width: 30px; height: 30px; border: 1px solid var(--line2); border-radius: 8px; background: #fff; color: var(--brown);
    display: inline-flex; align-items: center; justify-content: center; cursor: pointer; }
  .icon:disabled { color: var(--line2); cursor: default; }
  .picker { display: flex; align-items: center; gap: 6px; flex-wrap: wrap; padding: 4px 12px 8px 46px; }
  .own { display: inline-flex; align-items: center; gap: 6px; margin-left: 6px; }
  .comp { display: flex; align-items: center; gap: 10px; flex-wrap: wrap; }
  .chk-row { display: flex; gap: 10px; align-items: flex-start; font-size: 14px; }
  .chk-row.muted { color: var(--muted); font-size: 13px; }
</style>
