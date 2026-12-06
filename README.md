# Common-Lisp-Tangram-Solver

#### Project Page: [www.michael-wessel.info/software.html](https://www.michael-wessel.info/software.html#tangram-puzzle-solver)

A Tangram Puzzle Solver in Common Lisp that is capable of solving arbitrary geometric tiling problems, utilizing CLIM (Common Lisp Interface Manager) for its GUI. 

![tiles](pics/tiles.png)

## About 

This was written in Common Lisp in 2003, using CLIM (Common Lisp
Interface Manager) for its GUI. It compiles with LispWorks 6.1 and 7.1
with CLIM, on Windows, Linux, and Mac. I can only support Windows and
Linux, but it is known to run on a M1 Silicon Mac as well (see below).

Here is a [2003 poster about the project, in
German](tangram-poster.pdf), and here my [European Lisp Symposium '21
paper](tangram-paper.pdf), as well as the [slides of the talk.](tangram-talk.pdf)
The paper is an extended, revised version from December 2026: an addendum
describes the [solver improvements](#solver-improvements-2026) below and
summarizes related work. Its
LaTeX source is in [`paper/`](paper/). [`RELATED-WORK.md`](RELATED-WORK.md)
is a survey of what others have done on solving Tangrams by computer, from
1972 to 2026, and of how this solver relates to it (compiled with Claude in
December 2026). It includes a survey of public Tangram solver
implementations, about 60 of which were read. None of them is complete,
works without a grid and takes arbitrary tile sets, as this solver does;
the closest ones stop at the first solution, use floating point with
tolerances, or are limited to the seven standard tans on a 45° lattice. As
far as the survey could find, no other implementation branches only on the
sharpest corner of the remaining area (corner first), or uses qualitative
spatial relations (RCC8).

![poster](pics/poster.jpg)

Please check out [the YouTube video to see it in
action!](https://youtu.be/rnZzXUbuSi4), or try one of the supplied
executables to run on your own machine!

On my 2012 iCore 7 2.4 GZ 8 GB Ubuntu Xenial PC, thanks to its
geometric search heuristics, it takes ~ 10 seconds to solve the
following problem:

![editor1](pics/editor1.png)
![editor2](pics/editor2.png)
![thinking](pics/showthinking.png)
![solutions](pics/editor.jpg)

The solver uses geometric search: 

![search](pics/search.jpg)

This is work in progress. The heuristics are being changed from time
to time. Currently, with the above machine configuration, it takes
about ~3 minutes and 50 seconds for it to solve the standard Tangram problem
if "Show Thinking" is unchecked, and ~6 minutes and 30 seconds with 
"Show Thinking" enabled: 


![Standard Solution 1](src/problems/standard1.jpg)
![Standard Solution 2](src/problems/standard2.jpg) 

(2026: with the "corner first" search, the standard problem takes about two
seconds, see [Solver Improvements](#solver-improvements-2026) below.)

 Other problems are much faster. The solver frequently finds
innovative solutions. Problems in `.tan` format are
[`src/problems`](./src/problems) folder.

![Ignat](./pics/house.png) 
![Ignat 2](./pics/house2.png) 

## History 

The program was written in 2003. I resurrected the code in March 2021
and fixed some major bugs that were responsible for severe 
incompleteness. It is performing much better by now!

The geometric substrate support functions were written by the author
during his computer science master and PhD endeavors, from 1996 to
2003.

## Solver Improvements (2026)

In December 2026, while porting the solver to a Symbolics Lisp machine
([below](#the-tangram-solver-on-a-symbolics-lisp-machine-2026)), Claude Code
found two bugs in the search and one in the problem editor, and made the
search much faster. The changes are in
[`src/main/covering4.lisp`](src/main/covering4.lisp) and
[`src/geometry/predicates.lisp`](src/geometry/predicates.lisp) and apply to
all Lisps.

**Corner first.** At every step, the search used to try every remaining tile,
in every orientation, along every edge of the area still to be covered. Now it
picks the sharpest convex corner of that area, say a 45 degree tip, and tries
only the tiles that can fill that corner:

- Every solution has to fill that corner with some tile, and that tile has a
  corner of its own exactly there (a straight tile edge cannot bend around a
  tip), with an edge along the border. So trying all the ways to fill this one
  corner loses no solution.
- What goes away is redundancy. The old search could build the same covering
  in many orders (up to 7! = 5040 for seven tiles), each of them a branch of
  its own, and it tried placements all along the border. Now the corners
  dictate the order, and each step has few candidates: no square fits into a
  45 degree tip.
- The sharpest corner is the most constrained place, so it has the fewest
  candidates. This is the "most constrained first" rule of exact cover solvers
  (and of people solving Sudokus).

The geometric heuristics stay as they were: placements that leave a fragment
too small for every remaining tile are discarded, and the compactness ranking
orders the candidates at the corner. `*corner-first-p*` set to `nil` gives the
old search.

In SBCL 2.2.9 on an Intel i7-9700, with "Show Thinking" off:

| Problem | Old search | Corner first |
|---|---|---|
| Standard problem (the square of all seven tiles) | no solution after 15 minutes | 2.0 s |
| `bookproblem.tan` | no solution after 2 minutes | 2.1 s |
| `standard.tan` (its problem) | no solution after 2 minutes | 2.1 s |
| `megaproblem.tan`, its three problems | no solution after 2 minutes | 0.3, 2.1 and 2.1 s |
| 150 random seven-tile figures | 35 solved within 3 s each | all solved, 1.4 s on average, 16 s at most |

The old search's times depended on the Lisp: in LispWorks it solved the
standard problem in about four minutes (see above), in SBCL not in fifteen.
The first bug below is one reason.

**Bugs fixed.**

- The search lost placements. `find-covering` sorted the candidate placements
  of a step with `(subseq (sort alignments ...) 0 (length alignments))`.
  `sort` is destructive, so after it the variable `alignments` points to the
  cons that used to be first, somewhere inside the sorted list, and `length`
  counted only from there to the end. So `subseq` dropped a random part of the
  lower ranked placements at every step, which part depending on the Lisp's
  `sort`. The search could miss solutions and report that there were none.
  The length is taken before sorting now.
- "All Solutions" unchecked did not stop the search at the first solution:
  `(return-from do-it nil)` left only the branch that had found it. Now the
  first solution ends the search, and the display shows it.
- The Problem button rejected some arrangements whose tiles don't overlap,
  with a beep. It accepts an arrangement only if no two tiles overlap, and the
  overlap test checks points along a tile's edges (`one-part-is-inside-p*`),
  at midpoints that it rounded to floating point numbers. The coordinates are
  exact rationals, so where an edge shares a part with an edge of another
  tile (a small triangle with a leg along half the leg of a large one, say), a
  rounded midpoint could land just inside the other tile, and the two tiles
  counted as overlapping. The midpoints are exact now. The search is
  unaffected: on all test problems, it visits the same nodes as before.
- Four small GUI fixes: after Load, the problems pane shows the loaded
  problems; Load keeps the options shown in the options pane (it used to
  apply the file's options while the pane went on showing the old ones);
  after a search, the view selector shows the view the search switched to,
  the solution (on LispWorks; on Genera it isn't redrawn, see
  [GENERA.md](GENERA.md)); and `with-correct-clipping` for Lisps other than
  LispWorks expanded into its body as a list, which is not a form.
- On Genera, a new problem consisted of the tiles themselves instead of their
  outline: Genera's compiler dropped the `find-if` with which
  `polygon-set-union` found the tiles to merge, because its value was not
  used. The union gets the pair as a return value now
  ([GENERA.md](GENERA.md) has the details).
- On Genera, Save wrote only the header of the file: the persistence layer
  completes the header by opening the file again to overwrite it, and Genera's
  file system doesn't overwrite in place. On Genera it writes the file anew
  now, with 8-bit bytes like the other Lisps, so that the file can be copied to
  a PC.
- On Genera, the search missed solutions: the polygon difference and union
  collected the edges of their result in a list that could share its tail with
  a polygon's own list of edges (Common Lisp allows `remove-if` to return such
  a list, and Genera's does), and then reversed that polygon's edges with
  `nreverse`. Placements left the remaining area twice or not at all, and a
  problem that LispWorks solves in 19 search nodes went unsolved on the XL1200
  for two hours. The edges are copied now; the XL1200 takes the same 19 nodes
  ([GENERA.md](GENERA.md) has the details).
- `src/tangram-sysdcl.lisp` and `src/deliver.lisp` take their paths from
  where they are, instead of the directories they were written in.

## Installation (Windows, Linux, Mac)

You will need LispWorks (6.1, 7.1) with CLIM if you want to run it from
source, or even build the application. Else, executables are provided
for Linux32 and Windows (see below).

On Linux, I needed to install a number of (in my case, 32bit) legacy
libraries, like (32bit) Motif etc. in order to get is going. It is
much more straightforward with Windows (tested on 64bit Windows 10).

The well-known Lisp hacker `Lispm` (Rainer Joswig) reported that [it
runs fine on an Apple Silicon Mac with M1 processor under 64bit ARM
Linux.](https://twitter.com/RainerJoswig/status/1369401013308973060).

## Executables 

Here are the [provided executables for Linux32 and
Windows.](./builds/)

The executables `builds/linux32/tangram` and `builds/windows/tangram.exe`
were rebuilt in December 2026 with LispWorks 6.1.1 and have the [solver
improvements](#solver-improvements-2026) and the bug fixes; the Windows one
was built under Wine and tested on Windows. `builds/windows/tangram-ignat.exe` is still
the build from 2021, without them. To build the application yourself,
run `src/deliver.lisp` in LispWorks (`build-tangram-lw61.sh` or `.bat`): it
puts the application into `builds/linux32/` or `builds/windows/`.

The Linux executable is a 32-bit X11/Motif program. On a current 64-bit
Linux it needs the 32-bit libraries (on Ubuntu 26.04: `libc6:i386
libx11-6:i386 libxext6:i386 libxt6t64:i386 libxmu6:i386 libxpm4:i386
libxm4:i386`) and the bitmap fonts `xfonts-75dpi` and `xfonts-100dpi`. It was
built against Motif 2.2: put a link `libXm.so.3` to the system's
`libXm.so.4`, and an empty `libXp.so.6` (the X Print library, which is no
longer packaged and which Tangram doesn't use), into a directory on
`LD_LIBRARY_PATH`.

## Loading / Usage 

If you want to build it from source, check out the
[`src/tangram-sysdcl.lisp`](./src/tangram-sysdcl.lisp).  Adjust the
logical `"tangram"` pathname to match your environment. Then, as shown
at the end of the file, do a

```
(compile-system "tangram")
(load-system "tangram")
(tangram::tangram)

``` 

There are also [`deliver.lisp`](src/deliver.lisp) scripts provided for
[Linux32](build-tangram-lw61.sh) and
[Windows](build-tangram-lw61.bat).

For the Mac, you'll probably have to collect the "FLI Templates", and
then change the [`tangram-sysdcl.lisp`](./src/tangram-sysdcl.lisp)
accordingly: 

```
(define-system tangram
    (:default-pathname "tangram:")
    (:serial "tangram-packages"
   #+:linux
   "tangram-templates"
   tangram-aux tangram-persistence tangram-geometry
   tangram-main tangram-gui))
```

The process of "FLI template collection" is described [in the
LispWorks
manual.](http://www.lispworks.com/documentation/lw71/DV/html/delivery-167.htm)

Lisp hacker `Lispm` (Rainer Joswig) has [successfully delivered the
application with his Apple Silicon Mac with M1 processor under 64bit ARM
Linux.](https://twitter.com/RainerJoswig/status/1369401013308973060).

## The Tangram Solver on a Symbolics Lisp Machine (2026)

![The Tangram solver on Genera 8.3: a solution of the first problem of megaproblem.tan, found in about 15 minutes](pics/genera-1.png)

The solver also runs on Genera 8.3 and its CLIM 2.0 on a Symbolics XL1200, here
the [Symbolics XL1200 core](https://github.com/MiSTer-devel/Symbolics-XL1200_MiSTer)
for the MiSTer FPGA. The problem files are portable: the `.tan` files saved by
LispWorks on Windows load on the Lisp machine. On the black and white console
the tiles' colours become stipples. The XL1200 is much slower than a PC: the
seven-tile problem in the picture, the first of `megaproblem.tan`, took about
15 minutes (with "Show Thinking" and "All Solutions" off).

![The Tangram solver on Genera 8.3: a problem made on the XL1200, solved there in about 10 minutes](pics/genera-2.png)

A problem made and saved on the XL1200, solved there in about 10 minutes: the
search takes 19 steps, the same as in LispWorks, where it takes under a second.

![The Tangram solver on Genera 8.3: the bat problem of standard.tan, one of its solutions, and its known solutions](pics/genera-3.png)

The bat problem of `standard.tan` with one of its solutions; the Known
Solutions pane lists the solutions stored with the problem. The bat has two
different tilings, since the trapezoid at the bottom can be split in two ways;
its other solutions exchange the two large or the two small triangles, which
look different on the black and white screen.

To run it, restore the distribution of
[Symbolics-XL1200-Programs](https://github.com/lambdamikel/Symbolics-XL1200-Programs)
(or copy the sources with [`src/genera-upload.sh`](src/genera-upload.sh)), then
in a Lisp Listener:

```
Load File SYS:CONTRIBUTED;TANGRAM;TANGRAM-GENERA-SYSDCL.LISP
(fcl-user::load-tangram)
```

Select 7 starts Tangram (making the tile set takes a few minutes). Load offers
the problems of [`src/problems/windows`](src/problems/windows). To make a
problem, arrange tiles in the Construction view and press Problem: on the
XL1200 this takes about a minute, without a sign of progress (the overlap
check of all pairs of tiles, then the outline).
[GENERA.md](GENERA.md) describes what the port changed.

The port also led to the [solver improvements](#solver-improvements-2026)
above, for all Lisps.

# Acknowledgements

Thanks to Rainer Joswig (`Lispm`) for checking it out with the new
Silicon Macs and LispWorks 7.1 (I only have 6.1), for spreading the
word, and for tips regarding the application delivery process (FLI
template collection).

Enjoy! 

