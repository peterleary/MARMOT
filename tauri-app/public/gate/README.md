# Gate first (beta)

A page of its own, shown in a frame by the web app's "Your data" step
(`src/lib/web/GateFirst.svelte`). It gates unmixed, ungated FCS files in the
browser before they are uploaded. Plain files, not bundled: the build copies
this folder as it is.

- `index.html`, `app.css`, `app.js`: the screen.
- `cyto.js`: files, scales, the cascade of gates, suggestions, putting the
  gated files together. The only place the gating engine is driven.
- `bytecopy.js`: writes each gated file by copying the kept events' bytes
  out of the original file, and checks it. No screen code, so it also runs
  in Node.
- `plot.js`: drawing only.
- `test/byte-copy.test.mjs`: tests for the writer, run with
  `node tauri-app/public/gate/test/byte-copy.test.mjs`.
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
- `$SPILLOVER` is carried over untouched and never applied.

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
