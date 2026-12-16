# Gate first (beta)

Files straight from the cytometer still hold doublets, debris and dead cells. **Gate first** lets you gate those out inside MARMOT, so you don't need FlowJo for it. The marmots suggest the first gates, you check and change them, and only the gated cells go on to the analysis.

It is a beta. **Please look at every gate in every sample before you carry on.**

*The pictures on this page show made-up cells.*

- [In five steps](#in-five-steps)
- [Keyboard shortcuts](#keyboard-shortcuts)
- [Working with gates](#working-with-gates)
- [Looking around](#looking-around)
- [Compensation](#compensation)
- [Review and finish](#review-and-finish)
- [Good to know](#good-to-know)
- [If something looks wrong](#if-something-looks-wrong)

## In five steps

1. On **Your data**, drop your unmixed FCS files on the window, then press **Gate first** *before* you press Upload all.
2. Look at the gates the marmots suggest. These are Singlets, Live and CD45+, as far as your files have the channels for them.
3. Go through the samples on the left. An orange dot means the marmots are unsure, so please look.
4. Change any gate you don't like, and add your own with **+ Add a gate**.
5. Press **Review and finish**, check the numbers, then **Gate and carry on to MARMOT**. Back on Your data, press **Upload all**.

![The Live gate. Samples on the left, the plot on the right, the gates along the top.](images/gate-first-plot.png)

Each gate works on the cells the one before it kept. If you change a gate, every gate after it follows.

## Keyboard shortcuts

| Mac | Windows, Linux | What it does |
|---|---|---|
| ⌘J, ⌘K | Ctrl+J, Ctrl+K | Look at the next or the previous marker |
| ⌘⇧J, ⌘⇧K | Ctrl+Shift+J, Ctrl+Shift+K | The same, on the other axis |
| ⌘Z | Ctrl+Z | Undo. While you draw, it takes back your last corner |
| ⌘⇧Z | Ctrl+Shift+Z or Ctrl+Y | Redo |
| Esc | Esc | Cancel, close, or go back to your gate |

## Working with gates

| To | Do this |
|---|---|
| Draw a gate | **Draw my own gate**, click to place each corner, then click the first corner again (or double-click) to close it |
| Move a gate | Drag inside it |
| Reshape it | Drag a corner |
| Add a corner | Drag the faint dot that appears on the edge, or double-click the edge |
| Remove a corner | Double-click it, or right-click it |
| Remove a gate | **Remove this gate**, or right-click the gate or its button at the top |
| Rename a gate | Click its name above the plot |
| Gate on other channels | Choose them under **Up** and **Across**. This starts the gate afresh |
| Keep the cells on the other side | **Keep the other side** |
| Go back to the suggestion | **Back to the marmots' gate** |

### The same gate in every sample

Each sample has its own gate, because the marmots suggest one for each. Switch on **Apply to every sample** and whatever you draw, move or put back changes in all of them. It stays on until you switch it off, and files you add later get the gates your samples share.

Switching it on gives the gate in view to every sample straight away, if you have changed it yourself. Undo brings the others back.

### Undo

**Undo** takes back the last thing you did. The arrow beside it lists everything you did to the gates and the compensation. Click a line to go to that point.

![The list beside Undo, with the latest change on top.](images/gate-first-undo.png)

The list starts again when you add files, or when you open the gates again later.

## Looking around

Nothing in this section changes a gate or a count.

**Fly through the markers.** ⌘J and ⌘K show the gate's cells on one marker after another. Your gate waits where it was. If you find a better pair, draw on it, or press **Use this pair**, and the gate moves there. **Back to my gate** or Esc returns.

**Colour by a third marker.** Each cell takes its colour from how bright it is for the marker you pick, from grey (dim) to dark purple (bright). The colours mean the same in every sample. Choose *How crowded it is* for the usual colours.

![T cells coloured by CD8. Grey cells are negative, dark purple ones bright.](images/gate-first-colour.png)

**Change an axis.** Press **Axis** beside a channel to set its top, the room round and below zero, and biexponential or linear. It counts for every sample. **Apply to every marker** gives all your markers the same axis, and **Fit every marker to its cells** goes back to automatic.

![The axis box.](images/gate-first-axis.png)

## Compensation

Many instruments save their last touch-ups as a matrix beside the data, without applying them. SpectroFlo does this, for example. An orange dot on **Compensation** means your files carry such a matrix. **It is off until you switch it on.**

![What spills into the two channels of this gate.](images/gate-first-compensation.png)

The list beside the plot shows what spills into the two channels you are looking at.

- **Off** leaves the values as they are in the file.
- **File's** applies the matrix saved in each file.
- **Mine** applies your own matrix to every sample. Change any number and the marmots start one for you.

**Open the whole matrix** shows every number at once, with any pair of channels before and after.

With compensation on, the gated files hold the compensated values, so nothing needs applying afterwards. Files that are already compensated are not compensated twice.

## Review and finish

![What each gate leaves in each sample.](images/gate-first-review.png)

The table shows how much each gate keeps, sample by sample. A sample that stands out is worth another look. Click a gate at the top to go back to it.

**Gate and carry on to MARMOT** makes one new file per sample, such as `Control_1_gated.fcs`, which takes the place of the original in the upload list. Your original files are never changed. If you had already filled in a metadata sheet, its rows follow their files to the new names.

Back on Your data you can

- **Change the gates**, which opens everything again as you left it, until you close or reload MARMOT
- save the gates, as `gates.json` or as Gating-ML (`gates.xml`), to keep with your results.

## Good to know

- **Where your files go.** They are read on your own computer. If you use MARMOT on a server, nothing is uploaded until you press Upload all, and then only the gated files.
- **How much fits.** Every file is held in memory. Above about 1.5 GB in all, MARMOT asks first. Gating fewer files at a time is safer.
- **The values are the original's.** Each kept cell is copied byte for byte from your file, and every gated file is checked against its original before it goes on. Only compensation changes values, and only if you switch it on.
- **Cells beyond the end of an axis** are drawn on its edge. A gate that reaches the edge takes them in.
- **The plot shows up to 50,000 cells.** The percentages always count every cell.
- **Who does the maths.** The gating is [Kestrel](https://github.com/maxjcarlino/Kestrel) (MIT), used unchanged.

## If something looks wrong

| You see | What to do |
|---|---|
| *The marmots see only one cloud* | There is no gap to put the gate in. Draw the gate yourself |
| *The line of single cells is very broad* | The Singlets gate may let doublets through. Draw it tighter |
| No Live or CD45+ gate | No viability dye or CD45 was found among the marker names. Add one with **+ Add a gate** |
| Cells squashed into a corner | Press **Axis**, then **Fit to the cells** |
| A file is turned away | The note on the page says why. Gate that file elsewhere, such as in FlowJo |
| The percentage shows … while you drag | The sample is large. Let go of the mouse to see it |

Anything else? Please tell us in the [issues](https://github.com/peterleary/MARMOT/issues). The marmots read them all.
