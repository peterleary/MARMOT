# Gate first (beta)

A page of its own, shown in a frame by the web app's "Your data" step
(`src/lib/web/GateFirst.svelte`). It gates unmixed, ungated FCS files in the
browser before they are uploaded. Plain files, not bundled: the build copies
this folder as it is.

- `index.html`, `app.css`, `app.js`: the screen.
- `cyto.js`: files, scales, the cascade of gates, suggestions, putting the
  gated files together. The only place the gating engine is driven.
- `compensate.js`: which matrices can be used, and the sums.
- `bytecopy.js`: writes each gated file by copying the kept events' bytes
  out of the original file, and checks it. No screen code, so it also runs
  in Node.
- `history.js`: Undo, and the list of changes beside it.
- `plot.js`: drawing only.
- `test/byte-copy.test.mjs`: tests for the writer, run with
  `node tauri-app/public/gate/test/byte-copy.test.mjs`.
- `vendor/kestrel/`: the gating engine, Kestrel
  (https://github.com/maxjcarlino/Kestrel, MIT, licence beside it), `src/core`
  at commit 05f0c7b, **unchanged**. Do not edit it; to update, replace the
  folder with a newer commit and re-run the checks below.

The hand-over: the web app sets `window.marmotGate = { files, state, done, cancel }`
before the frame loads. `files` are the waiting File objects; `done` gets the
gated files (bytes), the gate names, `gates.json` and `gates.xml`, and the
names of files that were not gated (`failed`). Nothing is
sent to the server by this page.

Rules it keeps:

- A gated file is not written from the values Kestrel holds. Kestrel decides
  which events are in each gate; then each kept event's row of bytes is
  copied, unchanged and in the original order, from the original file. So
  every value in a gated file is the original's, whatever the channel type
  (single or double precision, integers of any width, log-amplified).
- The TEXT is kept word for word, with the same delimiter, the same
  keywords in the same order and the same FCS version in the header. Only
  `$TOT`, `$BEGINDATA`, `$ENDDATA`, `$NEXTDATA`, `$BEGINANALYSIS`,
  `$ENDANALYSIS`, `$BEGINSTEXT` and `$ENDSTEXT` change (the analysis segment
  is dropped, and a supplemental TEXT is folded into the main one), and the
  `MARMOT_*` keywords are set. Offsets past 99,999,999 bytes go in the TEXT
  only, as the standard says.
- The original file is read again when the gated files are written, so
  its bytes are not held in memory while you gate. A file changed on disk
  in between is noticed, and nothing is handed on.
- A file is turned away when it is loaded, with a note saying it has to be
  gated elsewhere, if its events cannot be copied with certainty. That is
  a file not in list mode, with a channel that is not a whole number of
  bytes wide, with text values (`$DATATYPE` A), whose data segment is not
  the size `$TOT` says (one byte either way is allowed, for the two usual
  ways of writing `$ENDDATA`), or that Kestrel reads differently from the
  layout its header and TEXT describe.
- Kestrel draws and gates on 32-bit decimals, about seven significant
  figures. Double precision, and whole numbers above 2^24, are rounded for
  that, and log-amplified channels are worked out into linear values. A
  file with such channels gets a note saying so. It matters only for the
  plots and for an event lying within that rounding of a gate's edge, never
  for the values in the gated file.
- Every gated file is checked against the original file on disk before it
  is handed on. Every kept event's bytes must be identical to the
  original's; Kestrel must read the gated file with the expected number of
  events, the same channel names and the same values it read from the
  original; and every keyword of the original must be there with the same
  value, apart from those listed above, with nothing else added. A failure
  stops the hand-over.
- A file that could not be read, or was turned away, is not gated. Its name
  goes back in the hand-over (`failed`), and step 1 names it as ungated.
- Gating a file a second time keeps its `MARMOT_GATED_FROM` and
  `MARMOT_EVENTS_BEFORE_GATING`, and adds the new gate names to
  `MARMOT_GATES`.
- A gate the marmots cannot suggest keeps every cell until the user draws it.
- Events beyond the end of an axis count as sitting on its edge (Kestrel's
  rule; agreed 2026-11-27).
- Each sample's gate is tested on the scale it was drawn on, or on the
  automatic scale if the marmots made it. Changing an axis changes the view
  only. On other axes the outline is drawn bent, so it still shows what is in.
- Files that give 2^30 or more as a channel's range (the BD S8 gives 2^31) get
  a top from their cells. The singlet finder looks at height / area from 0.03
  to 10, so heights on another footing are multiplied for it and the gate
  divided back.
- Compensation is off until the user switches it on. Off, `$SPILLOVER` is
  carried over untouched and the rows are copied byte for byte.
- On, the stored values are multiplied by the inverse of the spillover matrix
  (inverted by Kestrel, multiplied in double precision) and the gated file
  holds the result, in the matrix's channels only. The same numbers are drawn,
  gated and written. The check works them out again from the original's bytes
  and wants an exact match, and every other channel byte-identical. The
  matrix keywords are left out and the matrix goes in `MARMOT_COMPENSATION`,
  so that no program applies it a second time.
- It is refused, with the reason, for files already compensated (channels
  marked `Comp-` or `FJComp-`, or `MARMOT_COMPENSATION`), for channels that are
  not 32-bit decimals, and for channels with different gains. A file's own
  matrix is refused if it names channels the file lacks, if its diagonal is
  not 1, or if it is a BD spectral unmixing matrix. All files get it or none.
- SpectroFlo saves its last touch-ups in `$SPILLOVER` without applying them to
  the values (seen in the Zenodo files below, 2026-12-16: colours with a
  negative entry dip below zero as stored, and level out once compensated).

Checked by running, 2026-11-27, on public unmixed Aurora files (Zenodo
17568671): four files, 2.3 million events, gated and uploaded through the web
app; the files that reached the server are exact subsets of their originals
(same values on every channel, original order, no keyword lost). A full MARMOT run
(Quick look, two samples against two) then finished on those gated files.
That was with the earlier writer, which wrote Kestrel's 32-bit values.

The byte copy was checked by running, 2026-12-11, in Node, not in a browser.
The tests in `test/` build small files (single precision, FCS 3.2 with
mixed channel types and 32-bit integers above 2^24, double precision, a
delimiter doubled inside values, data offsets only in the TEXT with a
supplemental TEXT) and pass. On one BD FACSDiscover S8 file (FCS 3.2, about
a million events, 250 channels, five of them 32-bit integers), every third
event was kept. The check passed, a separate row-by-row comparison found no
difference, and flowCore 2.24.0 read the gated file with the same values as
the matching rows of the original. The page itself, with its buttons and
the hand-over, was not run in a browser after this change.

Compensation was checked by running, 2026-12-16, on two of the Zenodo files,
each with its own matrix. All 216,786 gated events agree with flowCore's
`compensate()` to the precision of a 32-bit decimal.
