<script>
  // Step 1: your data. Drop the FCS files (and a filled sheet, if there is
  // one); then say which condition each file belongs to.
  import { metadata, fcsFolder } from "../stores/metadata.js";
  import { pickFiles, invoke, isLocal } from "../platform.js";
  import { ask, tell } from "./dialogs.js";
  import { pipelineState } from "../stores/pipeline.js";
  import { uploading, uploadNote, uploadedFcs, pending, progress, addPending, removePending, clearPending, uploadAll, cancelUpload, BIG_BYTES, limits, refreshLimits, gateRecord, applyGated, clearedOut } from "../utils/web-upload.js";
  import { isDirty } from "../stores/metadata.js";
  import { conditionColours, chipTone } from "./colours.js";
  import { setFileCell, addFileColumn, syncConditionsOrder } from "./sheet.js";
  import GreekKeys from "./GreekKeys.svelte";
  import GateFirst from "./GateFirst.svelte";

  let { go } = $props();

  let fd = $derived($metadata.file_data);
  let hasFiles = $derived(fd.rows.length > 0);
  let ci = $derived(fd.headers.indexOf("condition"));
  let colours = $derived(conditionColours($metadata));
  let extra = $derived(fd.headers.filter((h) => !["file_name", "sample_id", "condition"].includes(h)));
  let blanks = $derived(ci < 0 ? fd.rows.length : fd.rows.filter((r) => !(r[ci] || "").trim()).length);
  let conds = $derived(Object.keys(colours));
  let sheetRead = $derived(($uploadNote?.text || "").startsWith("Read your metadata sheet"));

  // Conditions that differ only in capitals are almost always a typo
  let caseClash = $derived.by(() => {
    const seen = new Map(), out = [];
    for (const c of conds) {
      const k = c.toLowerCase();
      if (seen.has(k)) out.push([seen.get(k), c]); else seen.set(k, c);
    }
    return out;
  });

  async function choose() {
    if ($uploading) return;
    const files = await pickFiles({ accept: ".fcs,.xlsx" });
    if (files.length) addPending(files);
  }

  let over = $state(false);
  function drop(e) {
    // Let the event reach the page too, so its drop overlay clears; mark it
    // so the page doesn't upload the same files a second time
    e.preventDefault(); e.marmotHandled = true; over = false;
    const files = Array.from(e.dataTransfer?.files || []);
    if (files.length && !$uploading) addPending(files);
  }

  // The waiting list and the upload's progress
  const isSheet = (f) => /\.xlsx$/i.test(f.name);
  const mb = (b) => b >= 1024 ** 3 ? `${(b / 1024 ** 3).toFixed(1)} GB` : `${Math.max(0.1, b / 1024 ** 2).toFixed(1)} MB`;
  let pendingBytes = $derived($pending.reduce((n, f) => n + f.size, 0));
  $effect(() => { $fcsFolder; refreshLimits(); });
  // Over the server's limit: what is here already plus what is waiting (a file
  // of the same name replaces one already uploaded, so this errs on the safe side)
  let tooBig = $derived($limits.max !== null && $limits.used + pendingBytes > $limits.max);
  let big = $derived(pendingBytes >= BIG_BYTES || ($progress && $progress.total >= BIG_BYTES));
  let now = $state(Date.now());
  $effect(() => { if (!$progress) return; const t = setInterval(() => (now = Date.now()), 1000); return () => clearInterval(t); });
  let rate = $derived($progress && now > $progress.started + 1500 ? $progress.sent / ((now - $progress.started) / 1000) : 0);
  let left = $derived.by(() => {
    if (!$progress || !rate) return "";
    const s = Math.round(($progress.total - $progress.sent) / rate);
    return s >= 3600 ? `about ${Math.floor(s / 3600)} h ${Math.round((s % 3600) / 60)} min left`
      : s >= 60 ? `about ${Math.round(s / 60)} min left` : `about ${s} s left`;
  });

  // Gate first (beta): gate the waiting FCS files in the browser before they are uploaded
  let gating = $state(false);
  let pendingFcs = $derived($pending.filter((f) => !isSheet(f)));
  // What Gate first opens with: the waiting files; once files were gated, the
  // originals of those and any ungated ones added since, with the gates as left
  let toGate = $derived($gateRecord
    ? [...new Map([...$gateRecord.originals, ...pendingFcs.filter((f) => !$gateRecord.names.includes(f.name))].map((f) => [f.name, f])).values()]
    : pendingFcs);
  let regatable = $derived(!$progress && $pipelineState !== "running");
  async function gated(result) {
    try { await applyGated(result); }
    catch (e) { tell("The marmots couldn't replace the files gated earlier: " + (e.message || e)); }
    gating = false;
  }
  // Gate first holds every file in the browser's memory, and several times
  // over while it works, so a lot of data can run the tab out of memory
  const GATE_BYTES = 1.5 * 1024 ** 3;
  async function openGate() {
    const bytes = toGate.reduce((n, f) => n + f.size, 0);
    const where = isLocal ? "into memory, and above about 1.5 GB the app" : "into your browser's memory, and above about 1.5 GB the tab";
    if (bytes > GATE_BYTES && !(await ask(`These files come to ${mb(bytes)}. Gate first reads them all ${where} can run out of memory and stop. Gating fewer files at a time is safer. Open Gate first with all of them anyway?`))) return;
    if ($gateRecord?.names.some((n) => $uploadedFcs.includes(n))
      && !(await ask("Change the gates? When you press Gate and carry on, the gated files you uploaded are replaced, and the new ones need uploading again. What you filled in is kept. Going back without gating changes nothing."))) return;
    gating = true;
  }
  // After gating, the waiting FCS files that are not gated ones (Gate first
  // could not use them, or they were added later), named so that gated and
  // ungated files are never uploaded together unawares
  let ungated = $derived($gateRecord
    ? pendingFcs.map((f) => f.name).filter((n) => !$gateRecord.names.includes(n)) : []);
  const list = (names) => names.length > 1 ? `${names.slice(0, -1).join(", ")} and ${names[names.length - 1]}` : names.join("");
  // (local: the app's window has no downloads, so the file is saved in the
  // MARMOT folder and shown in the Finder)
  function saveText(name, text) {
    if (isLocal) {
      invoke("save_text", { name, text }).catch((e) => tell("The marmots couldn't save it: " + (e.message || e)));
      return;
    }
    const a = document.createElement("a");
    a.href = URL.createObjectURL(new Blob([text]));
    a.download = name;
    a.click();
    setTimeout(() => URL.revokeObjectURL(a.href), 60000);
  }

  // Rows from a sheet whose FCS file hasn't been uploaded
  let fi = $derived(fd.headers.indexOf("file_name"));
  // (after the nightly clear-out that is every row, until the files are uploaded again)
  let absent = $derived(new Set(fd.rows.map((r) => r[fi]).filter((f) => ($uploadedFcs.length || $clearedOut) && !$uploadedFcs.includes(f))));
  function dropAbsent() {
    metadata.update((m) => ({ ...m, file_data: { headers: m.file_data.headers, rows: m.file_data.rows.filter((r) => !absent.has(r[fi])) } }));
    isDirty.set(true);
  }

  // Remove one uploaded file: from the server and from the sheet
  let removing = $state("");
  async function removeFile(r) {
    const name = fd.rows[r][fi];
    if (!(await ask(isLocal
      ? `Remove ${name} from this analysis, and its row? Only the copy in your MARMOT folder is deleted, never your original file.`
      : `Delete ${name} from the server, and its row?`))) return;
    removing = name;
    try {
      await invoke("delete_upload_file", { path: $fcsFolder + "/" + name });
      metadata.update((m) => ({ ...m, file_data: { headers: m.file_data.headers, rows: m.file_data.rows.filter((row) => row[fi] !== name) } }));
      uploadedFcs.update((l) => l.filter((f) => f !== name));
      if ($uploadNote?.text?.includes(name)) uploadNote.set(null);
      isDirty.set(true);
      refreshLimits();
      if (target?.row === r) target = null;
    } catch (e) { tell("The marmots couldn't remove it: " + (e.message || e)); }
    finally { removing = ""; }
  }

  // The blank sheet (local: saved in the MARMOT folder and shown in the Finder)
  async function saveTemplate() {
    try { await invoke("save_template"); }
    catch (e) { tell("The marmots couldn't save the sheet: " + (e.message || e)); }
  }

  // Fill a whole column from the first row, or copy a value down
  function setCell(r, h, v) { setFileCell(r, h, v); }

  let newCol = $state("");
  function addCol() {
    const h = newCol.trim().replace(/\s+/g, "_");
    if (!h) return;
    addFileColumn(h);
    newCol = "";
  }

  function next() {
    syncConditionsOrder($metadata);
    go(2);
  }

  // Greek keys act on whichever condition box was last focused
  let target = $state(null);   // { row, header }
  function typeGreek(ch) {
    if (!target) return;
    const el = document.getElementById(`cell-${target.row}-${target.header}`);
    const v = fd.rows[target.row][fd.headers.indexOf(target.header)] || "";
    const at = el ? el.selectionStart ?? v.length : v.length;
    const end = el ? el.selectionEnd ?? at : at;
    setCell(target.row, target.header, v.slice(0, at) + ch + v.slice(end));
    queueMicrotask(() => { if (el) { el.focus(); el.setSelectionRange(at + ch.length, at + ch.length); } });
  }
</script>

<div>
  <h1>Your data</h1>
  <p class="lede">Drop your FCS files, and your metadata sheet if you have filled one in. The marmots read the rest straight from the files.</p>
  {#if hasFiles}
  <p class="hint brief">{isLocal
    ? "Everything stays on this computer, in the MARMOT folder in your home folder."
    : "The marmots tidy their burrow every night. Your files and results are deleted at midnight, so download what you want to keep."}</p>
  {:else if isLocal}
  <div class="welcome local">
    <b>Welcome!</b> Everything here runs on this computer, and nothing leaves it. Uploading copies your files into the
    MARMOT folder in your home folder, and your results are kept there too. Nothing in it is ever deleted for you.
  </div>
  {:else}
  <div class="welcome">
    <b>Welcome!</b> This is a beta, here so you can explore MARMOT. For your real analyses, please
    <a href="https://github.com/peterleary/MARMOT" target="_blank" rel="noopener">download MARMOT</a> and run it on your own computer.
    Please don't upload anything especially sensitive.
    The marmots tidy their burrow every night. Your files and results are deleted at midnight, so download what you want to keep.
  </div>
  {/if}
</div>

<div class="drop" class:over class:small={hasFiles} role="button" tabindex="0"
     onclick={choose} onkeydown={(e) => (e.key === "Enter" || e.key === " ") && choose()}
     ondragover={(e) => { e.preventDefault(); over = true; }} ondragleave={() => (over = false)} ondrop={drop}>
  {#if $uploading}
    <span class="big">The marmots are stashing your files in their burrows for analysis!</span>
  {:else if $pending.length}
    <span class="big">Drop more files here, or click to choose</span>
    <span class="hint">Nothing is uploaded until you press Upload all.</span>
  {:else if hasFiles}
    <span class="big">Drop more files here, or click to choose</span>
    <span class="hint">{$clearedOut ? (isLocal ? "Your files are no longer in your MARMOT folder, so please upload them again." : "Your files were cleared out overnight, so please upload them again.") : `${$uploadedFcs.length} FCS ${$uploadedFcs.length === 1 ? "file" : "files"}${sheetRead ? " and your sheet" : ""} uploaded`}</span>
  {:else}
    <span class="big">Drop your FCS files here, or click to choose</span>
    <span class="hint">Add your MARMOT metadata sheet (.xlsx) too, if you have filled one in.</span>
  {/if}
</div>

{#if tooBig && !$progress}
  <div class="bigwarn stop">
    <b>That's more than our little server can take.</b>
    <span>It takes up to {mb($limits.max)} in all{$limits.used ? `, and ${mb($limits.used)} is already here` : ""}; these files come to {mb(pendingBytes)}. For data this size, please run MARMOT on your own computer. It's free, and the instructions are on <a href="https://github.com/peterleary/marmot" target="_blank" rel="noopener">GitHub</a>. Or remove some files from the list.</span>
  </div>
{:else if big && !isLocal}
  <div class="bigwarn">
    <b>That's a lot of data for our little server.</b>
    <span>{mb($progress ? $progress.total : pendingBytes)} will be slow to upload and slow to analyse here, and everything is deleted at midnight. For data this size, the marmots recommend running MARMOT on your own computer. It's free, and the instructions are on <a href="https://github.com/peterleary/marmot" target="_blank" rel="noopener">GitHub</a>.</span>
  </div>
{/if}

{#if $progress}
  <section class="card upl" aria-live="polite">
    <div class="uhead">
      <b>{$progress.reading ? "Reading your files…" : `Uploading ${$progress.index + 1} of ${$progress.count}`}</b>
      <span class="hint">{$progress.file}</span>
      {#if !$progress.reading}<button type="button" class="btn sm" style="margin-left: auto" onclick={cancelUpload}>Cancel</button>{/if}
    </div>
    <div class="track" role="progressbar" aria-valuemin="0" aria-valuemax={$progress.total} aria-valuenow={$progress.sent}>
      <div class="fill" style="width: {($progress.sent / $progress.total) * 100}%"></div>
    </div>
    <span class="hint">{mb($progress.sent)} of {mb($progress.total)}{rate ? ` · ${mb(rate)}/s · ${left}` : ""}</span>
  </section>
{:else if $pending.length}
  <section class="card">
    <div class="head">
      <div>
        <h2>Ready to upload</h2>
        <p class="hint">Check the list, then upload. {$pending.length} {$pending.length === 1 ? "file" : "files"}, {mb(pendingBytes)} in all.</p>
      </div>
      <span class="counts">
        <button type="button" class="btn" onclick={clearPending}>Clear</button>
        {#if pendingFcs.length && !$gateRecord}<button type="button" class="btn" onclick={openGate}>Gate first <span class="beta">beta</span></button>{/if}
        <button type="button" class="primary" disabled={tooBig} onclick={uploadAll}>Upload all</button>
      </span>
    </div>
    {#if pendingFcs.length && !$gateRecord}
      <p class="hint gatehint"><b>Not gated yet?</b> If these are unmixed files straight from the cytometer, <b>Gate first</b> lets you draw singlet, live and any other gates {isLocal ? "right here" : "here in your browser"}, and only the gated cells are uploaded.</p>
    {/if}
    <div class="scroll small-list">
      <table>
        <thead><tr><th>File</th><th>Kind</th><th style="text-align: right">Size</th><th></th></tr></thead>
        <tbody>
          {#each $pending as f (f.name)}
            <tr>
              <td class="file">{f.name}</td>
              <td class="hint">{isSheet(f) ? "metadata sheet" : "FCS file"}</td>
              <td class="hint" style="text-align: right; font-variant-numeric: tabular-nums">{mb(f.size)}</td>
              <td style="text-align: right"><button type="button" class="lnk" aria-label="Remove {f.name}" onclick={() => removePending(f.name)}>Remove</button></td>
            </tr>
          {/each}
        </tbody>
      </table>
    </div>
  </section>
{/if}

{#if $gateRecord || $uploadNote}
  <section class="card news" aria-live="polite">
    {#if $gateRecord}
      <div class="item">
        <b>Gates</b>
        <span>{$gateRecord.gates.join(", ")}. {$gateRecord.kept.toLocaleString("en-GB")} of {$gateRecord.of.toLocaleString("en-GB")} cells kept, in {$gateRecord.files} {$gateRecord.files === 1 ? "file" : "files"}.{$gateRecord.skipped.length ? ` No cells were left in ${$gateRecord.skipped.join(", ")}, so ${$gateRecord.skipped.length === 1 ? "it was" : "they were"} left out.` : ""}{$gateRecord.compensation ? ` Compensated. ${$gateRecord.compensation}.` : ""} Keep the record of your gates with your results.</span>
        <span class="btns">
          <button type="button" class="btn sm" disabled={!regatable} onclick={openGate}>Change the gates</button>
          <button type="button" class="btn sm" onclick={() => saveText("gates.json", $gateRecord.json)}>{isLocal ? "Save the gates" : "Download the gates"}</button>
          <button type="button" class="btn sm" onclick={() => saveText("gates.xml", $gateRecord.xml)}>As Gating-ML</button>
        </span>
      </div>
      {#if ungated.length}
        {@const unread = ungated.filter((n) => $gateRecord.failed.includes(n))}
        <div class="item warn">
          <b>Not gated</b>
          <span>{list(ungated)} {ungated.length === 1 ? "is" : "are"} not gated.{unread.length ? ` Gate first could not use ${unread.length === ungated.length ? (unread.length === 1 ? "it" : "them") : list(unread)}.` : ""} {ungated.length === 1 ? "It is" : "They are"} still in the list as {ungated.length === 1 ? "it" : "they"} came, beside the gated files. Remove {ungated.length === 1 ? "it" : "them"}, or {unread.length ? `gate ${ungated.length === 1 ? "it" : "them"} elsewhere` : `press Change the gates to gate ${ungated.length === 1 ? "it" : "them"} too`}, before you upload, so that gated and ungated files don't end up in one analysis.</span>
        </div>
      {/if}
    {/if}
    {#if $uploadNote}
      <div class="item" class:warn={$uploadNote.kind === "warn"}>
        <b>{sheetRead ? "Your sheet" : "Your files"}</b>
        <span>{sheetRead ? $uploadNote.text.replace("Read your metadata sheet, ", "") : $uploadNote.text}</span>
      </div>
    {/if}
  </section>
{/if}

{#if gating}
  <GateFirst files={toGate} state={$gateRecord?.state} ondone={gated} oncancel={() => (gating = false)} />
{/if}

{#if !hasFiles && !$pending.length && !$progress}
  <div class="card">
    <h2>No sheet? No problem.</h2>
    <p class="hint">Drop just the FCS files. The marmots find the markers in them, and you fill in the rest on the next screens. The sheet is made for you, and you can {isLocal ? "save" : "download"} it at the end to reuse.</p>
    <div class="blank">
      {#if isLocal}<button type="button" class="btn" onclick={saveTemplate}>Get the blank sheet</button>
      {:else}<a class="btn" href="./MARMOT_Metadata.xlsx" download="MARMOT_Metadata.xlsx">Download the sheet here</a>{/if}
      <span class="hint">Prefer a spreadsheet? Fill in the blank sheet, then drop it here with your FCS files.{isLocal ? " It is saved in your MARMOT folder and shown in the Finder." : ""}</span>
    </div>
  </div>
{:else if hasFiles}
  <section class="card">
    <div class="head">
      <div>
        <h2>Samples</h2>
        <p class="hint">Type a condition for each file. Greek letters work too; they are drawn properly in the figures.</p>
      </div>
      <span class="counts">
        <span class="pill" style="background: var(--soft); color: var(--brown)">{fd.rows.length} files</span>
        <span class="pill" style="background: var(--soft); color: var(--brown)">{conds.length} {conds.length === 1 ? "condition" : "conditions"}</span>
      </span>
    </div>

    <div class="scroll">
      <table>
        <thead>
          <tr>
            <th>File</th>
            <th>Sample name</th>
            <th>Condition</th>
            {#each extra as h}<th>{h}</th>{/each}
            <th></th>
          </tr>
        </thead>
        <tbody>
          {#each fd.rows as row, r}
            {@const cond = (row[ci] || "").trim()}
            {@const tone = cond && colours[cond] ? chipTone(colours[cond]) : null}
            <tr>
              <td class="file">{row[fi]}{#if absent.has(row[fi])}<span class="absent">not uploaded</span>{/if}</td>
              <td><input type="text" aria-label="Sample name, row {r + 1}" value={row[fd.headers.indexOf("sample_id")] || ""}
                         oninput={(e) => setCell(r, "sample_id", e.target.value)}></td>
              <td>
                <input type="text" id="cell-{r}-condition" aria-label="Condition, row {r + 1}" value={row[ci] || ""}
                       class="cond" class:empty={!cond}
                       style={tone ? `background:${tone.bg};color:${tone.fg};border-color:${tone.border}` : ""}
                       onfocus={() => (target = { row: r, header: "condition" })}
                       oninput={(e) => setCell(r, "condition", e.target.value)}>
              </td>
              {#each extra as h}
                <td><input type="text" aria-label="{h}, row {r + 1}" value={row[fd.headers.indexOf(h)] || ""}
                           oninput={(e) => setCell(r, h, e.target.value)}></td>
              {/each}
              <td style="text-align: right">
                {#if !absent.has(row[fi])}
                  <button type="button" class="lnk" aria-label="Remove {row[fi]}" disabled={!!removing || $pipelineState === "running"}
                          onclick={() => removeFile(r)}>{removing === row[fi] ? "Removing…" : "Remove"}</button>
                {/if}
              </td>
            </tr>
          {/each}
        </tbody>
      </table>
    </div>

    <div class="tools">
      <GreekKeys label={target ? `Add to the condition in row ${target.row + 1}` : "For Greek letters, click into a condition first."}
                 disabled={!target} onpick={typeGreek} />
    </div>

    <div class="optional">
      <span class="hint"><b>Optional columns.</b> Only file, sample name and condition are needed. Extra columns travel with your results, so the Explorer can colour by them; a batch column can also be used for batch correction.</span>
      <span class="addcol">
        {#each ["patient_id", "batch"].filter((h) => !fd.headers.includes(h)) as h}
          <button type="button" class="btn sm" onclick={() => addFileColumn(h)}>Add {h}</button>
        {/each}
        <input id="newcol" type="text" aria-label="Name of another column" bind:value={newCol} placeholder="or another column" style="width: 150px; font-size: 13px; padding: 5px 8px"
               onkeydown={(e) => e.key === "Enter" && addCol()}>
        <button type="button" class="btn sm" onclick={addCol} disabled={!newCol.trim()}>Add</button>
      </span>
    </div>
  </section>

  {#if absent.size}
    <p class="note warn absentbar">
      <span>{absent.size} {absent.size === 1 ? "row is" : "rows are"} for files that aren't uploaded. Drop those files, or remove the rows.</span>
      <button type="button" class="btn sm" onclick={dropAbsent}>Remove {absent.size === 1 ? "that row" : "those rows"}</button>
    </p>
  {/if}
  {#if blanks || caseClash.length}
    <div class="checks">
      {#if blanks}<p class="note warn">{blanks} {blanks === 1 ? "file has" : "files have"} no condition yet.</p>{/if}
      {#each caseClash as [a, b]}<p class="note warn">"{a}" and "{b}" differ only in capitals. The marmots will treat them as two conditions.</p>{/each}
    </div>
  {/if}
{/if}

<div class="footer">
  {#if $pending.length && hasFiles}<span class="hint">Upload the files in the list first.</span>{/if}
  <button type="button" class="primary" disabled={!hasFiles || blanks > 0 || $pending.length > 0 || $uploading} onclick={next}>Next, groups and comparisons</button>
</div>

<style>
  .welcome { margin-top: 14px; padding: 12px 16px; border-radius: 10px; background: var(--amber-bg); color: var(--amber); font-size: 14px; line-height: 1.5; }
  .welcome a { color: inherit; font-weight: 600; }
  .welcome.local { background: var(--teal-tint); color: var(--teal-dk); }
  .blank { display: flex; align-items: center; gap: 12px; flex-wrap: wrap; margin-top: 12px; }
  .blank a.btn { text-decoration: none; }
  .drop { border: 2px dashed var(--teal-line); background: var(--teal-tint); border-radius: 14px; padding: 36px 20px;
    display: flex; flex-direction: column; align-items: center; gap: 6px; text-align: center; cursor: pointer; }
  .drop.small { padding: 16px 20px; flex-direction: row; justify-content: space-between; flex-wrap: wrap; }
  .drop.over { background: var(--teal-bg); border-color: var(--teal); }
  .big { font-size: 16px; font-weight: 600; color: var(--teal-dk); }
  .bigwarn { display: flex; flex-direction: column; gap: 4px; padding: 12px 16px; border-radius: 10px; background: var(--amber-bg); color: var(--amber); font-size: 14px; }
  .bigwarn a { color: var(--amber); font-weight: 600; }
  .bigwarn.stop { background: var(--red-bg); color: #7A1712; border: 1px solid var(--red-line); }
  .bigwarn.stop a { color: #7A1712; }
  .upl { display: flex; flex-direction: column; gap: 10px; }
  .uhead { display: flex; align-items: center; gap: 12px; flex-wrap: wrap; }
  .track { height: 10px; border-radius: 999px; background: var(--line); overflow: hidden; }
  .fill { height: 10px; background: var(--teal); transition: width .3s; }
  .small-list { max-height: 260px; }
  .note { margin: 0; font-size: 13px; padding: 8px 12px; border-radius: 8px; background: var(--teal-tint); color: var(--teal-dk); }
  .note.warn { background: var(--amber-bg); color: var(--amber); }
  .beta { margin-left: 4px; font-size: 11px; padding: 1px 7px; border-radius: 999px; background: var(--amber-bg); color: var(--amber); }
  .gatehint { margin: 0 0 12px; max-width: 90ch; }
  .brief { margin: 6px 0 0; }
  .card.news { padding: 0 clamp(18px, 1.6vw, 24px); font-size: 13px; line-height: 1.5; }
  .item { display: grid; grid-template-columns: 84px minmax(0, 1fr); gap: 8px 16px; padding: 12px 0; }
  .item + .item { border-top: 1px solid var(--line); }
  .item > b { font-weight: 600; }
  .item > span:not(.btns) { color: var(--muted); overflow-wrap: anywhere; }
  .item.warn > b, .item.warn > span { color: var(--amber); }
  .btns { grid-column: 2; display: flex; gap: 8px; flex-wrap: wrap; }
  .checks { display: flex; flex-direction: column; gap: 6px; }
  .head { display: flex; align-items: flex-start; gap: 12px; flex-wrap: wrap; margin-bottom: 12px; }
  .counts { margin-left: auto; display: flex; gap: 6px; }
  .scroll { overflow: auto; max-height: 460px; border: 1px solid var(--line); border-radius: 10px; }
  table { width: 100%; border-collapse: collapse; font-size: 14px; }
  th { text-align: left; font-size: 12px; font-weight: 600; color: var(--muted); padding: 10px 10px; background: #fff;
    border-bottom: 1px solid var(--line); position: sticky; top: 0; z-index: 1; }
  td { padding: 7px 10px; border-bottom: 1px solid #F0EAE1; }
  td.file { font-size: 13px; color: var(--muted); white-space: nowrap; }
  .absent { margin-left: 8px; font-size: 11px; padding: 1px 8px; border-radius: 999px; background: var(--amber-bg); color: var(--amber); }
  .absentbar { display: flex; align-items: center; gap: 12px; flex-wrap: wrap; }
  .absentbar .btn { margin-left: auto; }
  td input { width: 100%; min-width: 110px; box-sizing: border-box; font-size: 13px; padding: 5px 8px; }
  .cond { font-weight: 500; }
  .cond.empty { border-style: dashed; border-color: #D9A47E; }
  .tools { display: flex; align-items: center; gap: 16px; flex-wrap: wrap; margin-top: 12px; }
  .optional { display: flex; align-items: center; gap: 12px 20px; flex-wrap: wrap; margin-top: 14px; padding-top: 12px; border-top: 1px solid var(--line); }
  .optional .hint { flex: 1 1 320px; }
  .addcol { display: flex; align-items: center; gap: 8px; flex-wrap: wrap; }
</style>
