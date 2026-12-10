# Gate first (beta)

A page of its own, shown in a frame by the web app's "Your data" step
(`src/lib/web/GateFirst.svelte`). It gates unmixed, ungated FCS files in the
browser before they are uploaded. Plain files, not bundled: the build copies
this folder as it is.

- `index.html`, `app.css`, `app.js`: the screen.
- `cyto.js`: files, scales, the cascade of gates, suggestions, writing the
  gated files. The only place the gating engine is driven.
- `plot.js`: drawing only.
- `vendor/kestrel/`: the gating engine, Kestrel
  (https://github.com/maxjcarlino/Kestrel, MIT, licence beside it), `src/core`
  at commit 05f0c7b, **unchanged**. Do not edit it; to update, replace the
  folder with a newer commit and re-run the checks below.

The hand-over: the web app sets `window.marmotGate = { files, done, cancel }`
before the frame loads. `files` are the waiting File objects; `done` gets the
gated files (bytes), the gate names, `gates.json` and `gates.xml`, and the
names of files that were not gated (`failed`). Nothing is
sent to the server by this page.

Rules it keeps:

- Only files Kestrel reads exactly are gated. Kestrel holds every value as a
  32-bit decimal, which is exact for single-precision files (`$DATATYPE` F)
  and for whole numbers of up to 24 bits. A file in double precision
  (`$DATATYPE` D), with integer channels of more than 24 bits, or with
  log-amplified integer channels (`$PnE`) is turned away when it is loaded,
  with a note saying it has to be gated elsewhere.
- Every gated file is read back and compared, value for value, with the
  events it should hold **as they were read into memory**, before it is
  handed on. A mismatch stops the hand-over. This proves that the right
  events were written and that writing changed nothing. It does not compare
  with the bytes of the original file on disk: that the values in memory are
  the original's rests on the rule above, and was checked separately for
  single-precision files (see the end of this page).
- A file that could not be read, or was turned away, is not gated. Its name
  goes back in the hand-over (`failed`), and step 1 names it as ungated.
- Gating a file a second time keeps its `MARMOT_GATED_FROM` and
  `MARMOT_EVENTS_BEFORE_GATING`, and adds the new gate names to
  `MARMOT_GATES`.
- A gate the marmots cannot suggest keeps every cell until the user draws it.
- Events beyond the end of an axis count as sitting on its edge (Kestrel's
  rule; agreed 2026-11-27).
- `$SPILLOVER` is carried over untouched and never applied.

Checked by running, 2026-11-27, on public unmixed Aurora files (Zenodo
17568671): four files, 2.3 million events, gated and uploaded through the web
app; the files that reached the server are exact subsets of their originals
(same values on every channel, original order, no keyword lost). A full MARMOT run
(Quick look, two samples against two) then finished on those gated files.
