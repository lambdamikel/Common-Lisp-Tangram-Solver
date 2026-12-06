# The Tangram Solver on Genera: Porting Notes

These notes record what it took to run the Tangram solver on a Symbolics Lisp
machine (Genera 8.3 with CLIM 2.0) in December 2026. The machine was the
[Symbolics XL1200 core](https://github.com/MiSTer-devel/Symbolics-XL1200_MiSTer)
for the MiSTer FPGA. The port was done with Claude Code (Claude Opus 5.5), which
drove the machine over the network.

Tangram shares its geometry and persistence layers with VISCO and DLMAPS, which
were ported before it
([VISCO's notes](https://github.com/lambdamikel/VISCO/blob/main/GENERA.md),
[DLMAPS's notes](https://github.com/lambdamikel/DLMAPS/blob/main/GENERA.md)), so
most of what Genera needed was known. This file describes what Tangram needed.

All Genera changes are behind `#+genera`, or in the Genera loader and
`src/genera-patches.lisp`, so LispWorks and the other Lisps see the original
code. The exceptions are the attribute lines and the fixes for all Lisps
(below), among them two bugs in the solver, one in the problem editor, and a
faster search.

## Running It

Put Tangram on the machine: restore the distribution of
[Symbolics-XL1200-Programs](https://github.com/lambdamikel/Symbolics-XL1200-Programs),
or copy the sources with `src/genera-upload.sh ADDRESS`. Then, in a Lisp
Listener:

    Load File SYS:CONTRIBUTED;TANGRAM;TANGRAM-GENERA-SYSDCL.LISP
    (fcl-user::load-tangram)

(or the loader in `XL1200:>lispm>tangram>`, where `genera-upload.sh` puts it).
The loader compiles what is newer than its binary and loads the files in the
order of `tangram-sysdcl.lisp`. Select 7 starts Tangram (Genera's letters are
all taken; T is the Terminal). Making the tile set takes about four minutes on
the XL1200: Tangram compares the seven tiles pairwise for congruence with the
solver's own alignment code. A notification says so, and Select 7 pressed again
meanwhile waits instead of starting a second Tangram.

Load offers a menu of the problem files in `PROBLEMS;` (the four `.tan` files
from `src/problems/windows/`). Save asks for a file name there.

To make a problem of your own, arrange tiles in the Construction view and press
Problem. On the XL1200 this takes about a minute, with no sign of progress:
Tangram first checks every pair of tiles for overlap, then computes the outline,
which becomes the new problem in the problems pane.

## What Changed

- **Attribute lines.** `main/covering4.lisp` and `gui/gui3.lisp` said
  `Syntax: Common-Lisp`, which Genera reads as Common Lisp the Language, 1st
  edition (CLtL1), with its own packages and functions: they say
  `ANSI-Common-Lisp` now. `persistence/persistence2.lisp` named the package
  `PERSISTENCE-MANAGER`; Genera reads a file in the package of its attribute
  line and stops when there is none, so it names `TANGRAM-PERSISTENCE-MANAGER`,
  the package of its `in-package`.
- **Packages.** On Genera, `CLIM-LISP` has CLIM's own stream functions (`close`,
  `streamp`, `open-stream-p` and others), which work on Lisp streams too. The
  `TANGRAM` package uses both `COMMON-LISP` and `CLIM-LISP`, so their symbols
  conflicted; it takes CLIM's on Genera (`:shadowing-import-from clim-lisp`).
  VISCO's packages do the same, for Allegro's CLIM; LispWorks's CLIM uses the
  Lisp's own stream functions.
- **Persistence.** `bvref` and `(setf bvref)` are not inline on Genera: Genera's
  SETF expanded the inline `bvref` instead of calling `(setf bvref)`, and then
  failed on the `multiple-value-call` it found.
- **File selector.** Genera's CLIM 2.0 has no `select-file`. Loading offers a
  menu of the `.tan` files in `PROBLEMS;`, saving asks for a pathname in a
  dialog.
- **Frame.** The options are textual dialogs instead of option panes, as in
  VISCO's port: in Genera's CLIM 66, `make-list/option-pane-for-ptype` calls
  the macro `make-pane-from-view` as a function. The commands of
  `accept-values-pane` make the choices clickable. The layout gives the small panes fixed sizes, because
  Genera's CLIM shares space by the panes' sizes, not by fractions; the arrow
  buttons join the row of buttons, since push buttons don't stretch. No menu
  bar (Tangram has no menus). The frame fills the screen.
- **Processes.** Tangram and its solver run in processes of their own, as on
  the other Lisps, started with Genera's `process:process-run-function`; Stop
  kills the solver. The solver's output goes nowhere: a process without a
  window that prints waits until someone selects its background window.
- **Select 7**, described above.
- **New problems.** The Problem button made a "problem" of the seven tiles
  themselves, not of their outline: `polygon-set-union` in
  `main/covering4.lisp` merged no tiles. It found the next pair of polygons to
  merge with a `find-if` whose value it didn't use: the predicate `setf`ed a
  variable outside, `pair`. Genera's compiler drops a call of `find-if` whose
  value is not used, as if it had no side effects, and with it the
  assignments in the predicate, so `pair` stayed `nil`. Interpreted, the same
  code works. Compiled, `(let ((res nil)) (find-if #'(lambda (a) (setq res a))
  (list 'a1)) res)` returns `NIL`, while the same with the value of the
  `find-if` used returns `A1`, and so do `mapc` and `some` in place of
  `find-if`. The pair is now the return value of a function of its own,
  `union-pair`. This change is in the code for all Lisps; it behaves as
  before on the others.
- **Save.** Saving wrote a file with nothing but its 23-byte header. The
  persistence layer (`persistence/persistence2.lisp`) writes a file, then opens
  it again with `:if-exists :overwrite` to put the number of objects into the
  header. Genera's file system doesn't overwrite a file in place, so afterwards
  the file had only what the second pass wrote. On Genera, the second pass now
  writes a new file: the header, then the rest of the first file. The files
  have 8-bit bytes, like those of LispWorks: Genera makes `unsigned-byte` 16
  bits, and its FTP server doesn't send files of 16-bit bytes. A file saved on
  the XL1200 loads there and in LispWorks.
- `genera-patches.lisp` has the two work-arounds of the earlier ports that
  Tangram needs: a `lambda` macro for ANSI Common Lisp, and dropping events for
  windows that are gone.

Fixed for all Lisps:

- `with-correct-clipping` for Lisps other than LispWorks expanded into its
  body as a list, `((case ...))`, which is not a form. It is a `progn` now.
- After Load, the problems pane shows the loaded problems. Before, they showed
  up only after the next command.
- Load keeps the options that the options pane shows. Load used to restore
  the options saved in the file, but the pane is not redrawn from Load's
  callback (on Genera and on LispWorks), so it went on showing the old options
  while the file's were used. The problem files have Show Thinking and All
  Solutions on, which makes a search crawl on the XL1200.
- "All Solutions: No" stops the search at the first solution. Before, the
  search went on: `(return-from do-it nil)` in `find-covering` left only the
  branch that had found the solution. When a search ends with solutions, the
  display shows the (last) solution instead of the empty construction.
- The solver lost placements. `find-covering` sorted the placements of a step
  with `(subseq (sort alignments ...) 0 (length alignments))`, which takes the
  length after the destructive `sort`, from wherever the old first element
  ended up in the list: `subseq` dropped a part of the placements, and which part
  depended on the Lisp's `sort`. So the search could miss solutions, and it went
  differently on every Lisp. The length is taken before sorting now.
- The polygon difference and union could scramble their own result.
  `polygon-difference` and `polygon-union` in `main/covering4.lisp` collect the
  edges of the result as `(append good-x-segments good-y-segments)`, where
  `good-y-segments` is `(remove-if ... (segments y))`. Common Lisp allows
  `remove-if` to return a list that shares its tail with its argument, and
  `append` doesn't copy its last argument; Genera's `remove-if` shares the tail.
  When `y` was then turned to the other orientation, `change-orientation`
  reversed `(segments y)` with `nreverse`, which rewired the shared tail of the
  collected edges. On the XL1200, a placement then left the remaining area
  twice, or no remaining area at all; the search scored such placements wrongly
  or lost them, so it took another path than on LispWorks and missed
  solutions. A problem that LispWorks solves in 19 search nodes went unsolved
  on the XL1200 for two hours (370 nodes); with the fix, the XL1200 takes the
  same 19 nodes, in about ten minutes. The edges are copied now (`copy-list`),
  and two `nconc`s onto lists from `remove-if-not` are `append`s. On LispWorks,
  whose `remove-if` copies, nothing changes.
- The Problem button rejected some arrangements whose tiles don't overlap (it
  beeps). Its overlap test, `one-part-is-inside-p*` in
  `geometry/predicates.lisp`, checks midpoints along a tile's edges and rounded
  them to floating point numbers; where an edge shares a part with an edge of
  another tile, a rounded midpoint could land just inside that tile. The
  midpoints are exact rationals now, like the coordinates.

The search is faster for all Lisps: it fills the sharpest corner of the
remaining area first, which loses no solution. The README's
[Solver Improvements](README.md#solver-improvements-2026) explain it and give
the timings.

## Notes

- The problem files are portable: the `.tan` files that LispWorks wrote on
  Windows load on Genera, including the tiles' colours, which the persistence
  layer stores as CLIM colour objects (`clim-utils:rgb-color`; Genera's CLIM has
  the same classes and slots).
- On the black and white console, the tiles' colours are stipples; the yellow
  grid lines are dotted.
- The XL1200 is slow for this program, roughly 1000 to 3000 times slower than
  SBCL on a current PC. Making the tile set takes four minutes, making a
  problem from an arrangement of seven tiles about a minute. With corner
  first, the first problem of `megaproblem.tan` (seven tiles) takes about 15
  minutes, a four-tile problem one minute; before, the solver found no
  solution to a five-tile problem in 70 minutes. Turn "Show Thinking" and
  "All Solutions" off.
- After a search, the view selector in the options pane goes on showing the
  view before the search, though the display shows the solution: Genera's
  CLIM doesn't redraw the pane from the solver's process. (On LispWorks it
  is redrawn now; see the README.)
- Clicking a push button needs the pointer to have entered the button first;
  a pointer that jumps onto a button and clicks only arms it. (This mattered
  for the remote keyboard and mouse used for testing, not for a person.)
