<script>
  // Step 3: markers, as two tables. Markers (type, state, neither, with
  // cofactors and display names) and the other channels (scatter, time, raw
  // detectors, light loss...), which stay out of the analysis. Click rows to
  // select them (Shift-click for a run), then set them all at once, or drag
  // them from one table to the other. Underneath it is the sheet's Markers to
  // include / Marker Type / Cofactors / Display names, plus Markers to
  // exclude completely for the other channels.
  import { metadata, fcsFolder } from "../stores/metadata.js";
  import { invoke } from "../platform.js";
  import { STUDY, studyList, studyRowsBy, markerUse, setStudyColumns } from "./sheet.js";
  import GreekKeys from "./GreekKeys.svelte";
  import CofactorPicker from "./CofactorPicker.svelte";

  let { go } = $props();

  // ── The channels in the files (for the Channel column and the guesses) ─
  let peeked = $state([]);   // [{ short_name, long_name, is_scatter }]
  $effect(() => {
    const folder = $fcsFolder;
    const fi = $metadata.file_data.headers.indexOf("file_name");
    const first = $metadata.file_data.rows[0]?.[fi];
    if (!folder || !first) return;
    invoke("peek_fcs_markers", { path: `${folder}/${first}` }).then((p) => (peeked = p || [])).catch(() => (peeked = []));
  });
  const nameOf = (p) => (p.long_name && p.long_name.trim()) || p.short_name.trim();
  let channelOf = $derived(Object.fromEntries(peeked.map((p) => [nameOf(p), p.short_name])));
  let whyOf = $derived(Object.fromEntries(peeked.filter((p) => p.is_scatter).map((p) => [nameOf(p), p.why || "scatter or time"])));
  const VIABILITY = /zombie|live[ \/_-]?dead|viab|fixable|7-?aad|\bdapi\b|^pi$|propidium|l\/d|livedead/i;
  const isViability = (name, ch) => VIABILITY.test(name) || VIABILITY.test(ch || "");
  // Mass cytometry channels look like Nd142Di, or carry a metal or mass in
  // brackets, e.g. pNFkB(Nd142)Dd or CD3(110:114)Dd. Most must, not all.
  let massCytometry = $derived.by(() => {
    const ch = peeked.filter((p) => !p.is_scatter);
    const hits = ch.filter((p) => /^[A-Z][a-z]?\d{2,3}(Di|Dd)$|\(([A-Z][a-z]?)?\d{2,3}(:\d{2,3})?\)(Di|Dd)?$/.test(p.short_name.trim()));
    return ch.length > 0 && hits.length >= 0.8 * ch.length;
  });
  let defaultCofactor = $derived(massCytometry ? "5" : "2500");

  // ── The table, read from the sheet ───────────────────────────────────
  let rows = $derived.by(() => {
    // Each marker with the type, cofactor and display name on its own row, as
    // the pipeline reads them (a row with no marker name is not a marker)
    const inc = studyRowsBy($metadata, STUDY.include, [STUDY.type, STUDY.cofactor, STUDY.display]);
    const names = inc.map((r) => r[0]);
    const exc = studyList($metadata, STUDY.exclude);
    const all = [
      ...inc.map(([name, type, cof, shown]) => ({ name, use: markerUse(type) || "neither", cof, shown })),
      ...exc.filter((x) => !names.includes(x)).map((name) => ({ name, use: "ignore", cof: "", shown: "" })),
    ];
    // Show them in the files' channel order when we know it
    const pos = Object.fromEntries(peeked.map((p, i) => [nameOf(p), i]));
    all.sort((a, b) => (pos[a.name] ?? 1e6) - (pos[b.name] ?? 1e6));
    return all.map((r) => ({ ...r, channel: channelOf[r.name] || "",
      why: whyOf[r.name] || (isViability(r.name, channelOf[r.name]) ? "looks like a viability dye" : "") }));
  });

  function write(next) {
    const keep = next.filter((r) => r.use !== "ignore");
    setStudyColumns({
      [STUDY.include]: keep.map((r) => r.name),
      [STUDY.type]: keep.map((r) => (r.use === "neither" ? "" : r.use)),
      [STUDY.cofactor]: keep.map((r) => r.cof),
      [STUDY.display]: keep.map((r) => (r.shown && r.shown !== r.name ? r.shown : "")),
      [STUDY.exclude]: next.filter((r) => r.use === "ignore").map((r) => r.name),
    });
  }

  // First visit after the marmots filled the markers from the files: no
  // types and no cofactors yet. Make a sensible start, never overwriting.
  let started = false;
  $effect(() => {
    if (started || !peeked.length || !rows.length) return;
    started = true;
    const fresh = rows.every((r) => r.use === "neither" || r.use === "ignore") && rows.every((r) => !r.cof);
    if (!fresh) return;
    write(rows.map((r) => ({ ...r,
      use: r.why ? "ignore" : r.use,   // types are the user's call: left as "neither"
      cof: r.why ? "" : defaultCofactor })));
  });

  // ── Selection, by name, across both tables ────────────────────────────
  // A click adds a row to the selection or takes it out; Shift-click adds the
  // run of rows from the last one clicked, in the same table.
  let sel = $state([]);
  let anchor = $state(null);   // { table, i }
  let markers = $derived(rows.filter((r) => r.use !== "ignore"));
  // Raw detectors, imaging features and instrument flags are never markers.
  // They stay left out of the analysis and are kept off the screen, so the
  // table below shows only what someone might want back (scatter, light
  // loss, time...). The kinds are those of inst/extdata/instrument_channels.json.
  const TUCKED = ["raw detector", "imaging feature", "instrument flag"];
  let others = $derived(rows.filter((r) => r.use === "ignore" && !TUCKED.includes(r.why)));
  let tucked = $derived(rows.filter((r) => r.use === "ignore" && TUCKED.includes(r.why)).length);
  function pick(table, i, e) {
    const list = table === "marker" ? markers : others;
    const name = list[i].name;
    if (e.shiftKey && anchor && anchor.table === table) {
      const [a, b] = [Math.min(anchor.i, i), Math.max(anchor.i, i)];
      sel = [...new Set([...sel, ...list.slice(a, b + 1).map((r) => r.name)])];
      return;
    }
    sel = sel.includes(name) ? sel.filter((k) => k !== name) : [...sel, name];
    anchor = { table, i };
  }
  function keyPick(table, i, e) { if (e.key === " " || e.key === "Enter") { e.preventDefault(); pick(table, i, e); } }
  let selMarkers = $derived(markers.filter((r) => sel.includes(r.name)).length);
  let selOthers = $derived(others.filter((r) => sel.includes(r.name)).length);

  function setUse(use, names = sel) {
    write(rows.map((r) => (names.includes(r.name)
      ? { ...r, use: use === "marker" ? (r.use === "ignore" ? "neither" : r.use) : use, cof: use === "ignore" ? "" : r.cof || defaultCofactor }
      : r)));
    sel = sel.filter((n) => !names.includes(n));
    anchor = null;
  }

  // ── Dragging rows between the tables (several at once if selected) ─────
  let dragging = $state(null);   // { names, to }
  let overTable = $state("");
  function dragStart(r, e) {
    const names = sel.includes(r.name) ? rows.filter((x) => sel.includes(x.name) && (x.use === "ignore") === (r.use === "ignore")).map((x) => x.name) : [r.name];
    dragging = { names, to: r.use === "ignore" ? "marker" : "ignore" };
    e.dataTransfer.effectAllowed = "move";
    e.dataTransfer.setData("text/plain", names.join("\n"));
    if (names.length > 1) {
      const ghost = document.createElement("div");
      ghost.textContent = `${names.length} channels`;
      ghost.style.cssText = "position:absolute;top:-1000px;padding:6px 12px;border-radius:8px;background:#2E7D79;color:#fff;font:600 13px Inter,sans-serif";
      document.body.appendChild(ghost);
      e.dataTransfer.setDragImage(ghost, 10, 10);
      setTimeout(() => ghost.remove(), 0);
    }
  }
  function dragOver(table, e) {
    if (!dragging || dragging.to !== table) return;
    e.preventDefault(); e.dataTransfer.dropEffect = "move"; overTable = table;
  }
  function dropOn(table, e) {
    e.preventDefault(); e.marmotHandled = true;
    if (dragging && dragging.to === table) setUse(table, dragging.names);
    dragging = null; overTable = "";
  }
  function dragEnd() { dragging = null; overTable = ""; }

  let cofSel = $state("");
  let cofAll = $state("");
  let cofAllTouched = false;
  $effect(() => { const d = defaultCofactor; if (!cofAllTouched) cofAll = d; });
  const okCof = (v) => /^\d+(\.\d+)?$/.test(String(v).trim()) && Number(v) > 0;
  function applyCof(names, v) {
    if (!okCof(v)) return;
    write(rows.map((r) => (names.includes(r.name) && r.use !== "ignore" ? { ...r, cof: String(v).trim() } : r)));
  }
  function setShown(i, v) { write(rows.map((r, k) => (k === i ? { ...r, shown: v } : r))); }
  function setCof(i, v) { write(rows.map((r, k) => (k === i ? { ...r, cof: v } : r))); }

  let focusRow = $state(-1);
  function typeGreek(ch) {
    if (focusRow < 0) return;
    const r = rows[focusRow];
    const el = document.getElementById(`shown-${focusRow}`);
    const v = r.shown || r.name;
    const at = el?.selectionStart ?? v.length, end = el?.selectionEnd ?? at;
    setShown(focusRow, v.slice(0, at) + ch + v.slice(end));
    const row = focusRow;
    queueMicrotask(() => { const e2 = document.getElementById(`shown-${row}`); if (e2) { e2.focus(); e2.setSelectionRange(at + 1, at + 1); } });
  }

  const count = (u) => rows.filter((r) => r.use === u).length;
  let junk = $derived(markers.filter((r) => r.why).map((r) => r.name));
  let junkAllViability = $derived(markers.filter((r) => r.why).every((r) => r.why === "looks like a viability dye"));
  let badCof = $derived(rows.filter((r) => r.use !== "ignore" && !okCof(r.cof)).length);
  let canGo = $derived(rows.length > 0 && count("type") + count("state") + count("neither") > 0 && badCof === 0);

  const LOOK = {
    type: ["var(--teal-bg)", "var(--teal-dk)", "type"],
    state: ["var(--amber-bg)", "var(--amber)", "state"],
    neither: ["#F0EAE1", "var(--brown)", "neither"],
    ignore: ["var(--soft)", "var(--faint)", "ignore"],
  };
</script>

<div class="top">
  <div>
    <h1>Markers</h1>
    <p class="lede">Sniffed out of your files by the marmots. Select rows, then set them all at once, or drag them between the two tables.</p>
  </div>
  <span class="counts">
    <span class="pill" style="background: var(--teal-bg); color: var(--teal-dk)">{count("type")} type</span>
    <span class="pill" style="background: var(--amber-bg); color: var(--amber)">{count("state")} state</span>
    {#if count("neither")}<span class="pill" style="background: #F0EAE1; color: var(--brown)">{count("neither")} neither</span>{/if}
    <span class="pill" style="background: var(--soft); color: var(--brown)">{others.length} other channels</span>
  </span>
</div>

<section class="card row">
  <label for="cofAll" style="font-size: 14px; font-weight: 500">Cofactor for every marker</label>
  <input id="cofAll" type="text" bind:value={cofAll} oninput={() => (cofAllTouched = true)} style="width: 90px">
  <button type="button" class="btn" disabled={!okCof(cofAll)} onclick={() => applyCof(rows.map((r) => r.name), cofAll)}>Apply to all</button>
  <span class="hint">{massCytometry ? "This looks like mass cytometry, so the marmots started at 5." : "Spectral flow, so the marmots started at 2,500."} Change single markers in the table.</span>
</section>

<CofactorPicker markers={markers.map((r) => ({ name: r.name, channel: r.channel, cof: r.cof }))}
                setCof={(name, v) => write(rows.map((r) => (r.name === name ? { ...r, cof: v } : r)))}
                setAll={(v) => applyCof(markers.map((r) => r.name), v)} />

<section class="card bar" class:active={sel.length > 0}>
  {#if sel.length}
    <span class="seln">{sel.length} selected</span>
    {#if selMarkers}
      <span class="hint">Make {selOthers ? "the markers" : "them"}</span>
      <span class="seg">
        <button type="button" onclick={() => setUse("type", markers.filter((r) => sel.includes(r.name)).map((r) => r.name))}>Type</button>
        <button type="button" onclick={() => setUse("state", markers.filter((r) => sel.includes(r.name)).map((r) => r.name))}>State</button>
        <button type="button" onclick={() => setUse("neither", markers.filter((r) => sel.includes(r.name)).map((r) => r.name))}>Neither</button>
      </span>
      <button type="button" class="btn sm" onclick={() => setUse("ignore", markers.filter((r) => sel.includes(r.name)).map((r) => r.name))}>Move to other channels ↓</button>
      <label for="cofSel" class="hint" style="margin-left: 6px">Cofactor</label>
      <input id="cofSel" type="text" bind:value={cofSel} style="width: 80px; font-size: 13px; padding: 4px 8px">
      <button type="button" class="btn sm" disabled={!okCof(cofSel)} onclick={() => applyCof(sel, cofSel)}>Set</button>
    {/if}
    {#if selOthers}
      <button type="button" class="btn sm" onclick={() => setUse("marker", others.filter((r) => sel.includes(r.name)).map((r) => r.name))}>Move {selMarkers ? `the ${selOthers} other${selOthers === 1 ? "" : "s"}` : "them"} to markers ↑</button>
    {/if}
    <button type="button" class="btn sm" style="margin-left: auto" onclick={() => { sel = []; anchor = null; }}>Clear selection</button>
  {:else}
    <span class="seln">Nothing selected</span>
    <span class="hint">Click rows to select them, Shift-click for a run. Drag them to the other table, or set them all at once.</span>
    <span style="margin-left: auto; display: flex; gap: 6px; flex-wrap: wrap">
      {#if junk.length}<button type="button" class="btn sm" onclick={() => (sel = junk)}>{junkAllViability ? (junk.length === 1 ? "Select the viability dye" : "Select the viability dyes") : "Select the flagged markers"}</button>{/if}
      <button type="button" class="btn sm" onclick={() => (sel = markers.map((r) => r.name))}>Select all markers</button>
    </span>
  {/if}
</section>

<section class="card tablecard" class:target={dragging?.to === "marker"} class:over={overTable === "marker"} aria-label="Markers"
         ondragover={(e) => dragOver("marker", e)} ondragleave={() => (overTable = "")} ondrop={(e) => dropOn("marker", e)}>
  <div class="thead"><h2>Markers</h2><span class="hint">{markers.length} in the analysis</span></div>
  <div class="scroll">
    <table>
      <thead><tr><th style="width: 30px"></th><th>Channel</th><th>Marker</th><th style="width: 220px">Shown in figures as</th><th>Use</th><th style="width: 100px">Cofactor</th></tr></thead>
      <tbody>
        {#each markers as r, i (r.name)}
          {@const on = sel.includes(r.name)}
          {@const k = rows.indexOf(r)}
          {@const [bg, fg, label] = LOOK[r.use]}
          <tr class:on draggable="true" ondragstart={(e) => dragStart(r, e)} ondragend={dragEnd}
              onclick={(e) => pick("marker", i, e)} onkeydown={(e) => keyPick("marker", i, e)} tabindex="0" aria-selected={on}>
            <td><span class="box" class:on>{on ? "✓" : ""}</span></td>
            <td class="ch">{r.channel}</td>
            <td class="mk">{r.name}{#if r.why}<span class="why">{r.why}</span>{/if}</td>
            <td><input type="text" id="shown-{k}" aria-label="{r.name} is shown in figures as" value={r.shown || r.name} draggable="false"
                       onclick={(e) => e.stopPropagation()} onfocus={() => (focusRow = k)} oninput={(e) => setShown(k, e.target.value)}></td>
            <td><span class="pill" style="background: {bg}; color: {fg}">{label}</span></td>
            <td><input type="text" aria-label="Cofactor for {r.name}" value={r.cof} class:bad={!okCof(r.cof)} draggable="false"
                       onclick={(e) => e.stopPropagation()} oninput={(e) => setCof(k, e.target.value)}></td>
          </tr>
        {:else}
          <tr><td colspan="6" class="empty">No markers. Drag channels here from the table below.</td></tr>
        {/each}
      </tbody>
    </table>
  </div>
</section>

<section class="card tablecard" class:target={dragging?.to === "ignore"} class:over={overTable === "ignore"} aria-label="Other channels"
         ondragover={(e) => dragOver("ignore", e)} ondragleave={() => (overTable = "")} ondrop={(e) => dropOn("ignore", e)}>
  <div class="thead"><h2>Other channels</h2><span class="hint">{others.length} left out of the analysis, such as scatter and time. Drag one up if you want it back.{#if tucked}{" "}Another {tucked} never hold a marker (raw detectors, imaging features, instrument flags), so the marmots keep them out of sight.{/if}</span></div>
  <div class="scroll short">
    <table>
      <thead><tr><th style="width: 30px"></th><th>Channel</th><th>Name</th><th>Why it's here</th></tr></thead>
      <tbody>
        {#each others as r, i (r.name)}
          {@const on = sel.includes(r.name)}
          <tr class:on class="ignored" draggable="true" ondragstart={(e) => dragStart(r, e)} ondragend={dragEnd}
              onclick={(e) => pick("ignore", i, e)} onkeydown={(e) => keyPick("ignore", i, e)} tabindex="0" aria-selected={on}>
            <td><span class="box" class:on>{on ? "✓" : ""}</span></td>
            <td class="ch">{r.channel}</td>
            <td class="mk">{r.name === r.channel ? "" : r.name}</td>
            <td class="hint">{r.why || "moved here by you"}</td>
          </tr>
        {:else}
          <tr><td colspan="4" class="empty">Nothing here. Drag channels here to leave them out.</td></tr>
        {/each}
      </tbody>
    </table>
  </div>
</section>

<GreekKeys label={focusRow < 0 ? 'For Greek letters, click into a "Shown in figures as" box first.' : `Add to ${rows[focusRow]?.name}`}
           disabled={focusRow < 0} onpick={typeGreek} />

<div class="legend hint">
  <span><b style="color: var(--teal-dk)">Type</b> markers say what a cell is (lineage).</span>
  <span><b style="color: var(--amber)">State</b> markers say what it is doing; they are tested in differential state.</span>
  <span><b style="color: var(--brown)">Neither</b> keeps the marker in the data without a role.</span>
  <span><b>Other channels</b> are left out altogether.</span>
  <span>Which markers drive clustering and the maps is set on the next screen. It can be all of them, or only type or state.</span>
</div>

{#if badCof}<p class="warn">{badCof} {badCof === 1 ? "marker needs" : "markers need"} a cofactor, a number above 0.</p>{/if}

<div class="footer">
  <button type="button" class="back" onclick={() => go(2)}>Back</button>
  <button type="button" class="primary" disabled={!canGo} onclick={() => go(4)}>Next, analysis</button>
</div>

<style>
  .top { display: flex; align-items: flex-end; gap: 16px; flex-wrap: wrap; }
  .counts { margin-left: auto; display: flex; gap: 8px; flex-wrap: wrap; }
  .row { display: flex; align-items: center; gap: 12px; flex-wrap: wrap; padding: 14px 16px; }
  .bar { display: flex; align-items: center; gap: 10px; flex-wrap: wrap; padding: 10px 14px; min-height: 38px; }
  .bar.active { background: var(--teal-tint); border-color: var(--teal-line); }
  .seln { font-size: 14px; font-weight: 600; min-width: 110px; }
  .seg { display: inline-flex; }
  .seg button { font: inherit; font-size: 12px; padding: 5px 12px; border: 1px solid var(--line2); background: #fff; color: var(--brown); cursor: pointer; }
  .seg button:hover { background: var(--teal-bg); }
  .seg button:first-child { border-radius: 999px 0 0 999px; }
  .seg button:last-child { border-radius: 0 999px 999px 0; }
  .seg button + button { border-left: none; }
  .tablecard { padding: 0; overflow: hidden; transition: border-color .15s, box-shadow .15s; }
  .tablecard.target { border-style: dashed; border-color: var(--teal-line); }
  .tablecard.over { border-color: var(--teal); box-shadow: 0 0 0 3px var(--teal-tint); }
  .thead { display: flex; align-items: baseline; gap: 12px; flex-wrap: wrap; padding: 16px 18px 10px; }
  .thead h2 { margin: 0; }
  .scroll { overflow: auto; max-height: min(62vh, 720px); }
  .scroll.short { max-height: min(42vh, 480px); }
  .empty { color: var(--faint); font-size: 13px; padding: 18px 10px; text-align: center; cursor: default; }
  table { width: 100%; border-collapse: collapse; font-size: 14px; }
  th { text-align: left; font-size: 12px; font-weight: 600; color: var(--muted); padding: 10px 12px; border-bottom: 1px solid var(--line);
    position: sticky; top: 0; background: #fff; z-index: 1; }
  td { padding: 7px 12px; border-bottom: 1px solid #F0EAE1; user-select: none; }
  tr { cursor: pointer; }
  tr:hover td { background: #FAF7F2; }
  tr.on td { background: #E4F1EF; }
  tr.ignored .mk, tr.ignored .ch { color: var(--faint); }
  tr:focus-visible { outline: 2px solid var(--teal-line); outline-offset: -2px; }
  .box { display: inline-flex; width: 16px; height: 16px; border-radius: 4px; border: 1px solid var(--line2); background: #fff;
    color: #fff; font-size: 11px; align-items: center; justify-content: center; }
  .box.on { background: var(--teal); border-color: var(--teal); }
  .ch { font-size: 13px; color: var(--muted); font-variant-numeric: tabular-nums; white-space: nowrap; }
  .mk { font-weight: 500; white-space: nowrap; }
  .why { font-size: 11px; color: var(--faint); font-weight: 400; margin-left: 8px; }
  td input { width: 100%; box-sizing: border-box; font-size: 13px; padding: 4px 8px; }
  td input:disabled { background: var(--soft); color: var(--faint); }
  td input.bad { border-color: var(--red); background: var(--red-bg); }
  .legend { display: flex; gap: 6px 18px; flex-wrap: wrap; }
  .warn { margin: 0; font-size: 13px; padding: 8px 12px; border-radius: 8px; background: var(--amber-bg); color: var(--amber); }
</style>
