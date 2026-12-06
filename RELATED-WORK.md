# Related Work: Computer Solving of Tangram Puzzles

*A literature survey compiled on 2026-12-06 by Claude (Anthropic's AI model)
from web research, at the request of Michael Wessel, the author of this
solver, who is called "the author" below. Its statements about the solver
were checked against the code in [`src/`](src/); the rest is not peer
reviewed. The reference table at the end marks what could not be verified.
The paper is [`tangram-paper.pdf`](tangram-paper.pdf).*

*Some history, to read it by: the solver was written in 2003–2004 without a
literature search, as a fun project. The ELS'21 paper described it years
later, also for fun, with the hope that the PCs of 2021 would let it solve
many more problems; for the paper, the author experimented further with the
heuristics. Faster hardware and those heuristics helped less than the search
order did:
with the old successor generation, the standard square took about four
minutes in LispWorks and more than 15 minutes in SBCL on a 2020s PC, while
corner first, added in 2026, solves it in 2 seconds (Table 1 of the paper).
This survey came afterwards, in December 2026, to see what others had done.*

## Summary: corner-first Tangram search applies old principles exactly

Knuth gives no Tangram algorithm in any source searched. The Art of Computer Programming §7.2.2.1 names tangrams in one sentence, in the answer to exercise 319, to explain why polyaboloes are "often called 'polytans'". Its exercises 319–321 pack polyaboloes on a square grid, not tangram silhouettes. Citing his 2000 "Dancing Links" paper for the fewest-options column choice is correct, but Knuth credits that idea to Golomb and Baumert (1965), so the author's paper should cite both. The rest of the algorithmic Tangram literature is thin and comes in bursts:

- a rule-based, incomplete program in 1972;
- a Boltzmann machine restricted to grid figures in 1993;
- answer-set programming and enumeration work tied to lattices;
- raster heuristics since 2019;
- since 2024, generative networks, robot policies and LLM benchmarks. On the LLM benchmarks the best frontier multimodal model produces valid assemblies for less than a quarter of figures.

Every ingredient of the author's solver has precedent: most-constrained-first branching, placement anchored at corners, edge matching, and topological containment tests. But no published description was found of branching only on the sharpest convex vertex of an exact polygonal remaining region, with a completeness argument for continuous polygons. Nor was any use of RCC8 vocabulary found in a puzzle solver. That supports the author's own reading: a straightforward application of search and heuristics. What sets it apart is an unusual combination and a geometric generality that lattice solvers lack: 31 of the 53 tangram pentagons mix √2 lattices. Its per-node geometry is the "direct" method, which packing researchers rate most precise and robust but slowest. Four cheap improvements keep that generality:

- integer Z[√2] coordinates;
- incremental boundary splicing instead of Boolean difference;
- a validity test aimed at the two accepted outcomes instead of the full RCC8 relation;
- local pre-filters on angles, edge lengths and areas.

## Knuth names tangrams once, to explain the word "polytans"

The draft of §7.2.2.1 searched is Pre-Fascicle 5C, dated 11 September 2019, the last draft before Volume 4B. The word "tangram" occurs there only in the answer to exercise 319: **"Nowadays, polyaboloes are often called 'polytans,' based on their connection to classical tangram puzzles from 18th-century China. T. H. O'Beirne introduced polyaboloes in New Scientist 13 (18 January 1962), 158–159."** The draft's index entries "Tangrams, 207" and "Polytans, 207" both point to that answer page ([Knuth, Pre-Fascicle 5C](https://www-cs-faculty.stanford.edu/~knuth/fasc5c.ps.gz)).

The algorithmic material around that sentence is about polyaboloes:

- **Exercise 319** asks the reader to reduce polyaboloes (shapes of isosceles right triangles joined at edges) to "slightly generalized" polyominoes. The answer maps each quarter-cell triangle to a pixel of an "H-grid", so n-aboloes become 2n-ominoes that any exact-cover solver can pack. Knuth demonstrates this by packing the fourteen tetraboloes into two layers of a frame, with **305·8 solutions found by Algorithm X in 10 Gμ**.
- **Exercise 320** enumerates convex polyaboloes by cutting corner triangles off an m×n rectangle. There are 63 convex 56-aboloes. O'Beirne's parity rule on "unmatched √2 sides" leaves ten, and eight of those can be packed by the tetraboloes.
- **Exercise 321** counts O'Beirne's tetrabolo squares.

The answer to 320 cites Wang and Hsiung (1942) **only for the 20 convex 16-aboloes, not for the 13 convex tangrams**, and does not give the paper's title ([Pre-Fascicle 5C](https://www-cs-faculty.stanford.edu/~knuth/fasc5c.ps.gz); [OEIS A245676](https://oeis.org/A245676)). The Volume 4B errata put answer 319 on printed p. 503 and add an index entry "Tetraboloes, 163". Neither errata file contains "tangram" ([Vol. 4B errata](https://www-cs-faculty.stanford.edu/~knuth/err4b.textxt); [Fascicle 5 errata](https://www-cs-faculty.stanford.edu/~knuth/err4f5.textxt)). The printed 4B page itself was not seen, so its wording is inferred from the draft plus the errata.

Nothing else by Knuth treats tangrams:

- **Pre-fascicles.** All posted Volume 4 pre-fascicles up to November 2026 (5B, 7A, 8A, 9B, 9C, 12A) were grepped. None mentions tangrams, the Stomachion or Sei Shōnagon's Chie no Ita.
- **Dissections.** His newest dissection material, the "discrete dissections" of draft §7.2.2.8, treats the plane as "an infinite grid of unit squares" ([Pre-Fascicle 9B](https://www-cs-faculty.stanford.edu/~knuth/fasc9b.ps.gz)). His BACK-DISSECT program states that **"Everything is done pixelwise, without 'diagonal cuts'"** ([back-dissect.w](https://www-cs-faculty.stanford.edu/~knuth/programs/back-dissect.w)).
- **Programs.** The program index lists DLX1–DLX6, SSXCC and polyomino, polyiamond and polycube data generators, but no tangram or polyabolo generator ([Knuth, programs](https://www-cs-faculty.stanford.edu/~knuth/programs.html)).
- **Christmas lectures.** The drafts behind the "Dancing Links" (2018) and "Dancing Cells" (2023) lectures were searched ([Knuth, Computer Musings](https://www-cs-faculty.stanford.edu/~knuth/musings.html)). The videos were not watched, and the 3 December 2026 lecture has no posted draft.
- **Not checked:** Volume 4A and *Selected Papers on Fun and Games* (2011).

One geometric observation is this survey's own, not Knuth's. The seven tans are themselves polyaboloes: the small triangles are monaboloes; the square, parallelogram and medium triangle are diaboloes; the large triangles are tetraboloes. So the H-grid method covers any tangram figure whose pieces share one lattice. A piece turned 45° relative to the others lands on a √2-scaled lattice, outside the formulation. No Knuth tangram experiments or timings were found.

The accurate citation is: "Knuth (TAOCP 4B, §7.2.2.1, exercises 319–321) reduces polyaboloes (polytans) to polyominoes on a grid for exact-cover packing and enumerates the convex polyaboloes." Saying "Knuth gives a tangram solver" or "Knuth counts the 13 convex tangrams" would be wrong.

The 2000 "Dancing Links" paper covers pentominoes, hexiamonds, tetrasticks and N queens. It has no tangrams, polyaboloes or 45° pieces ([Knuth, "Dancing Links", arXiv cs/0011047](https://arxiv.org/abs/cs/0011047)). It does describe the column choice the author cites: **"Golomb and Baumert [16] suggested choosing, at each stage of a backtrack procedure, a subproblem that leads to the fewest branches … this means that we want to choose at each stage a column with fewest 1s."** It also shows what ordering buys on Scott's 1958 pentomino problem:

| Branching rule | Search tree |
|---|---|
| Pieces placed in a fixed order | roughly 2×10^12 nodes |
| Lexicographically first uncovered cell | 9,015,751 nodes |
| Fewest-1s column | about 10–14 thousand nodes per case, versus about 100 thousand |

The name "MRV" is TAOCP's later label. Algorithm X step X3 says "The MRV heuristic of exercise 9 often works well in practice". The history in §7.2.2 credits Golomb and Baumert with "dynamic ordering by branching on variables with the fewest remaining choices" ([Pre-Fascicle 5C](https://www-cs-faculty.stanford.edu/~knuth/fasc5c.ps.gz); [Pre-Fascicle 5B](https://www-cs-faculty.stanford.edu/~knuth/fasc5b.ps.gz)).

So citing the 2000 paper for this column choice is correct. Safer wording is "the minimum-remaining-values choice (Golomb & Baumert 1965), as used in Algorithm X/DLX (Knuth 2000; TAOCP 4B §7.2.2.1)". Citing the 2000 paper as Tangram prior work would misstate it. The commonly quoted page range for *Millennial Perspectives in Computer Science* (Palgrave 2000, pp. 187–214) was not verified.

## Five decades of solvers traded generality for tractability

### Deutsch and Hayes (1972): a ranked rule system, not a search

The first published solver is **Deutsch and Hayes, "A heuristic solution to the tangram puzzle" (Machine Intelligence 7, 1972, pp. 205–240)** ([MI7 contents](https://www.doc.ic.ac.uk/~shm/MI/mi7.html)). It is a ranked production system, not a search:

- The figure is a vertex list traced onto a raster of picture points.
- The program splits it at point contacts into sub-puzzles.
- Edges at concave vertices are extended inward as "extension lines" that mark likely piece boundaries.
- Ten extraction rules for pieces and for 21 multi-piece "composites" are ranked by how many sides of a candidate coincide with real edges.

Its central heuristic anticipates corner-driven placement: **"The corner formed by a convex-type vertex strongly indicates a possible puzzle piece fit, whereas a concave type vertex is identified with the location of a line … along which two or more puzzle pieces meet"** ([MI7 OCR text](https://archive.org/download/mi7_20200519/mi7_djvu.txt)). When progress stops, the program restarts with the second-ranked rule first. The authors call backtracking desirable but do not implement it. They show a figure the program fails on, and they accept only filled figures without holes, with at least eleven corners and all edges at multiples of 45°.

Two widely repeated secondary descriptions misstate this. A blog summary says the program "backtracks" ([Bell 2009](https://bjbell.wordpress.com/2009/08/20/a-heuristic-solution-to-the-tangram-puzzle/)). Yamada's review places the extension lines at convex corners ([Yamada thesis §4.1](https://uec.repo.nii.ac.jp/record/2000400/files/2140014_Thesis.pdf)). The chapter text itself puts them at concave vertices, and the author should not repeat either error. The often-quoted success rate of 9 of 10 test puzzles comes only from Yamada's review; it could not be found in the chapter's OCR.

### Oflazer (1991–1993): a grid-only Boltzmann machine

Kemal Oflazer's 1993 paper notes that "Our previous work has used traditional artificial intelligence and computational geometry techniques". It cites **Güngördü and Oflazer, "Solving Tangram puzzles", ISCIS VI (1991), vol. 2, pp. 691–702** ([Oflazer 1993](https://repository.bilkent.edu.tr/bitstreams/b049cc8b-92a0-41e6-bd27-df4e4adf4981/download)). That paper's content could not be obtained. It is the likeliest place for a close precedent to the author's polygon approach.

The 1993 paper itself (Int. J. Intelligent Systems 8(5):603–616) solves only **"grid Tangrams", in which every piece vertex lies on a unit square lattice**. It uses a hand-wired Boltzmann machine:

- one stochastic unit per legal placement;
- inhibition between overlapping placements and within each piece class;
- annealing until seven units are on and none receives inhibition.

All ten test figures converged, in roughly 70 to 2,250 cycles depending on the cooling schedule. The grid allows holes and covers both parallelogram chiralities. It excludes a "diamond" square or a large triangle standing on its hypotenuse. Being stochastic, the method can never report a figure as unsolvable.

### 1993–2015: Tangram as a demo for general methods

For two decades the Tangram served mainly as a demonstration:

- **Bartoněk (2005):** a genetic algorithm for polygonal puzzles that mentions Tangram but runs no Tangram experiments.
- **Domokos and Kato (polynomial-system realignment):** solve seven Tangrams, but start from shuffled true solutions and need the parallelogram pre-reflected ([Yamada thesis §4.1](https://uec.repo.nii.ac.jp/record/2000400/files/2140014_Thesis.pdf)).
- **Kovalsky, Glasner and Basri (convex-relaxation edge matching):** show two Tangram examples with fixed orientations and no guarantee of a global optimum ([Kovalsky et al., arXiv:1409.5957](https://arxiv.org/abs/1409.5957)).
- **ASP Competition 2011:** a "Tangram" problem by Dovier, Formisano and Pontelli, with integer target coordinates in 0..8 × 0..6 and rotations r ∈ 0..7 in 45° steps. It is searched exhaustively, but only within that lattice ([ASP Competition 2011](https://www.mat.unical.it/aspcomp2011/FinalProblemDescriptions/Tangram)).

Yamada's 2024 dissertation is the most complete review found. It lists only these and Deutsch & Hayes and Oflazer as non-learning solvers. No work applying RCC8 or another qualitative calculus to Tangram solving turned up.

| System | Figure representation | Method | Rotations | Complete? |
|---|---|---|---|---|
| Deutsch & Hayes 1972 | Vertex list on picture-point raster | 10 ranked extraction rules, restarts | 45° multiples | No (failure shown) |
| Güngördü & Oflazer 1991 | "AI and computational geometry" | Unknown | Unknown | Unknown |
| Oflazer 1993 | Unit-grid points × 8 direction units | Boltzmann machine, annealing | Grid only (stricter than 45°) | No (stochastic) |
| ASP Competition 2011 | Integer coordinates 0..8 × 0..6 | Answer-set programming | 45° steps | Within the lattice |
| Domokos & Kato 2010/16 | Binary shapes, polynomial system | Numerical solve | Continuous | No (starts near solution) |
| Kovalsky et al. 2015 | Algebraic edge representation | Convex relaxation | Fixed in demos | No |
| Yamada et al. 2019/2024 | Binary raster | Morphology + backtracking, largest first | 1° steps | No (timeouts) |
| TANGAN 2025 | Grayscale image | VAE-GAN | Learned | No (visual judgment) |
| Daniel & Kugler 2026 | 1/28 lattice, placement dictionary | MI-SOCP (Gurobi) | 45° steps | Approximate |
| The author's solver, 2003/2026 | Exact polygons | Corner-first DFS, RCC8 checks | Any angle taken from figure edges | Yes for exact tilings, given exact arithmetic (see below) |

### Exact computation: counting, not solving

**Convex tangrams.** Wang and Hsiung proved in 1942 that the tans form **exactly 13 convex shapes, out of the 20 convex polygons that 16 unit right isosceles triangles can form**. Their Lemma 1 says the triangles' bases are pairwise collinear, parallel or perpendicular. Every convex configuration therefore lives on one integer lattice ([Fox-Epstein & Uehara, arXiv:1407.1923](https://arxiv.org/abs/1407.1923)). That lemma is what licenses grid methods for convex targets.

**Exact enumerations:**

- **Fox-Epstein and Uehara (CCCG 2014)** showed by computer that Sei Shōnagon's Chie no Ita forms 16 convex shapes, and that 11 pieces are needed to form all 20 ([arXiv:1407.1923](https://arxiv.org/abs/1407.1923)).
- **Horiyama, Uehara and Hosoya (FUN 2016)** stored edge lengths as integer tuples in an algebraic ring, so that "all computations can be done over integer operations". They enumerated the 62 convex Nana-kin-san shapes in 675 s, and all convex tangram configurations (13 with all pieces, 93 with subsets) in **65 s** ([Horiyama et al.](https://drops.dagstuhl.de/entities/document/10.4230/LIPIcs.FUN.2016.20)).
- **Beelen and Verhoeff (2018)** enumerated the essentially different tilings of the 16 convex Chie no Ita shapes. They backtrack over square cells split into four triangles, which is exact cover in all but name ([arXiv:1812.00746](https://arxiv.org/abs/1812.00746)).
- **H. Wang (CISAI 2021)** found all solutions of the 13 convex tangrams by depth-first search ([Crossref](https://api.crossref.org/works/10.1109/cisai54367.2021.00103)).
- **Iwai's JAIST thesis** reports that piece ordering "significantly affects the computation time" in such enumerations, with area-increasing order the best ([Iwai 2016](https://dspace.jaist.ac.jp/dspace/bitstream/10119/13839/4/abstract.pdf)).
- **Stomachion:** 268 tilings of the square up to symmetry, and 17,152 when all variants are distinguished ([Chung & Graham, Stomachion](https://fanchung.ucsd.edu/stomach/tour/stomach.html)).

**The lattice licence is narrow.** **Pohl and Richter (2020) proved there are exactly 53 tangram pentagons, 31 of which have vertices not on a common orthogonal lattice. For n ≥ 6 the n-gon families are infinite or empty** ([arXiv:2006.09698](https://arxiv.org/abs/2006.09698)). Most non-convex silhouettes therefore need mixed coordinates in Z[√2], and some need continuous offsets. That is the territory a polygon solver covers and a grid solver cannot.

### Complexity: hardness applies only to generalizations

Seven-piece Tangram is a constant-size problem, so hardness results apply only to generalized versions:

- **Demaine and Demaine (2007)** proved jigsaw, edge-matching and polyomino-packing puzzles NP-complete ([Demaine & Demaine](https://erikdemaine.org/papers/Jigsaw_GC/)).
- **Banbara, Minato, Ono and Uehara** note that dissection into a fixed target "is equivalent to the classic puzzle Tangram". It is NP-complete even when all pieces are rectangles ([arXiv:2305.10749](https://arxiv.org/abs/2305.10749)).
- **Abrahamsen, Miltzow and Seiferth** show that with free rotations inside a container with slack, packing becomes ∃ℝ-complete, even for convex polygons with at most seven corners ([arXiv:2004.07558](https://arxiv.org/abs/2004.07558)).

No hardness proof specific to tan-shaped pieces was found. Applied papers that call Tangram "NP-hard" are leaning on these general results. For the author, this means exponential search is unavoidable for the general problem. "Pretty terrible complexity" is mostly a statement about constant factors per node.

## Learned solvers and LLMs still lose to explicit search

### The Yamada line: raster heuristics and a GAN

The only sustained research line is that of Yamada, Gois, Batagelo and Takahashi (2017–2025). Their raster solver (SIBGRAPI 2019):

- finds collision-free areas by morphological dilation;
- scores placements with a distance transform;
- places pieces largest first, with backtracking and 1° rotation steps.

In Yamada's 2024 dissertation it solved **46.67% of 30 literature puzzles (average 51.0 s, 360 s limit) and 24% of 100 test patterns** ([Yamada thesis](https://uec.repo.nii.ac.jp/record/2000400/files/2140014_Thesis.pdf)). An FFT-based re-implementation solved 10 of 30 figures restricted to 45° in 3.2–3.7 s on average, but only 4–12 of 30 with free rotations ([Pedersoli Jr & Belém](https://bib.pucminas.br/pergamumweb/vinculos/0000bf/0000bf89.pdf)).

TANGAN (Applied Intelligence 2025) is a VAE-GAN that outputs a grayscale image with one tone per piece. On 100 test figures it produced 70 high-quality, 17 medium and 13 poor sectionings, at 0.003 s each. The raster heuristic managed 7–30% on "complex" figures, at about 184 s ([TANGAN](https://d-nb.info/1369375093/34)). The comparison is uneven: the heuristic returns exact placements, while TANGAN's images are judged by eye.

### KILOGRAM and the LLM benchmarks

KILOGRAM (Ji et al., EMNLP 2022) is the main modern dataset, but it was built for reference games, not for solving. It holds **1,016 tangrams, 1,004 of them scanned to SVG from Jerry Slocum's 2003 tangram book, with 13,404 annotations** ([KILOGRAM](https://aclanthology.org/2022.emnlp-main.38.pdf)). In 2026 its silhouettes became assembly targets (all of the following are preprints):

- **TangramPuzzle** (668 configurations, machine-verified): **Gemini 3 Pro assembled 21.56% of instances validly (24.85% with in-context examples). GPT-5.2 and Claude Sonnet 4.5 scored 0%.** Models matched the silhouette by distorting pieces ([TangramPuzzle](https://arxiv.org/html/2601.16520v3)).
- **Thinking in Frames:** fine-tuned image and video models do better when the pieces are supplied. Qwen-Image-Edit reached 76.0% strict completion when pieces only need translating, and 32.0% in the "Fade-In" variant, which is closest to the classical puzzle ([Thinking in Frames](https://arxiv.org/html/2601.21037v1)).
- **TangramSR:** vision-language models reach a position IoU of about 0.41 for one piece and 0.23 for two ([TangramSR](https://arxiv.org/html/2602.05570v1)).

### Robotics, text-to-tangram and a new MIP solver

Robotics and generation point the same way:

- **MRChaos (ICRA 2025)** learns tangram assembly by reinforcement learning in simulation. It reaches **62–84% silhouette coverage on a real UR arm** and reports no exact-solve rate ([MRChaos](https://arxiv.org/html/2505.11818v1)).
- **TangramBench (target poses given):** a joint-space RRT planner with replanning succeeds on 98% (Cluster) and 88% (Puzzle) of instances, against 75% and 41% for the multi-agent RL policy GOMA ([GOMA](https://arxiv.org/html/2611.08814v1)).
- **Text-to-tangram generation:** diffusion models produce valid seven-piece layouts at most 4.3% of the time, while masked PPO and Gumbel-MCTS reach 99.3% ([GAG-MCTS](https://arxiv.org/html/2512.01242v3)).

Daniel and Kugler's MI-SOCP preprint (3 December 2026) is the newest work aiming at exact solutions:

- It precomputes a dictionary of placements on a lattice of 1/28 of the square's edge, with 45° rotations.
- With Gurobi it **solves 49 of 50 instances (0.11 s to over 30 min), against 0/50 for a genetic algorithm and 3/50 for simulated annealing**.
- Non-overlap constraints were disabled in the reported runs, and 783/784 coverage counts as solved.
- SAT/SMT for exact solutions is listed as future work.

([Daniel & Kugler, arXiv:2612.06175](https://arxiv.org/html/2612.06175v1)). On lattice packing puzzles in general, a Japanese comparison found SAT solvers strongest and a classic puzzle solver weakest, with dancing-links and MIP solvers in between ([Banbara et al. 2021](https://arxiv.org/abs/2110.05184)).

### Two gaps the author can fill

No paper found compares a complete, exact Tangram solver with learned methods on a standard figure set. The only classical baseline in the ML comparisons is the incomplete 2019 raster heuristic. No paper found reports per-figure solve times for an exact solver on a classic book collection either. KILOGRAM's Slocum-derived SVGs, each with a known seven-piece solution, are a ready-made benchmark. On it the author's solver could report solve rate, node counts and time, with and without corner-first.

## Corner-first lifts "fill the first empty cell" to exact polygons

### Precedents for the state and successor function

The author's state and successor function have clear ancestors:

- **Deutsch and Hayes** made edge matching against the figure's outline their core mechanism. Their ranking by how many of a candidate's sides coincide with real edges is an early compactness heuristic.
- **Yamada's raster solver** uses corners of the collision-free area as candidate positions, with a largest-first piece order ([Yamada thesis, Ch. 6](https://uec.repo.nii.ac.jp/record/2000400/files/2140014_Thesis.pdf)).
- **Packing:** corner anchoring is standard. Examples are bottom-left-fill ([Burke et al. 2006](https://ideas.repec.org/a/inm/oropre/v54y2006i3p587-601.html)) and the "corner-occupying actions" of rectangle packers that prefer a large "caving degree", i.e. compactness. The caving-degree work is known only from aggregator abstracts ([abstract](https://www.bohrium.com/paper-details/an-efficient-heuristic-algorithm-for-rectangle-packing-problem/811964194210447363-2560)).
- **Feature-based nesting** matches parts to complementary regions of the remaining stock ([Lamousin & Waggenspack, LSU dissertation](https://repository.lsu.edu/gradschool_disstheses/6351)). The detail that convex part features are matched to concave stock features is from a secondary source.
- **Jigsaw solvers** assemble the frame first ([Chung, Fleck & Forsyth 1998](https://people.csail.mit.edu/mtsezgin/foru/jigsaw.pdf)).

The closest architectural match is a hobby solver Brian Bell described in 2009–2012. In it each piece **"is translated to a vertex, v, of s and one of the edges of p is aligned with an edge, e"**. Containment is tested with the Java Topology Suite on a buffered silhouette, and the silhouette is updated by polygon difference with "successively larger snapping tolerances" ([Bell, tangram posts](https://bjbell.wordpress.com/tag/tangram/)). Bell's solver postdates the 2003 Lisp solver, so it is an independent reinvention, not a precedent. Its tolerance hacks show the floating-point fragility that exact arithmetic avoids.

### Precedents for corner-first branching

The branching rule descends from the earliest puzzle programs:

- Scott's 1958 pentomino program branched on "the lexicographically first uncovered column". Golomb and Baumert's fewest-branches rule improved on it ([Knuth 2000](https://arxiv.org/abs/cs/0011047)).
- In constraint satisfaction the same idea is Haralick and Elliott's (1980) fail-first principle, "to succeed, try first where you are most likely to fail" ([dblp](https://dblp.org/rec/journals/ai/HaralickE80)). This quote was seen only in a search summary.

One connection is not stated in any source found. On a grid, the lexicographically first empty cell is always a convex 90° corner of the uncovered region, so "first empty cell" is already a convex-corner rule. The author's rule lifts it from cells to exact polygons. It replaces the arbitrary lexicographic order with corner sharpness, a cheap proxy for "fewest piece corners fit here".

**No description of branching only on the sharpest convex vertex was found** in any of these:

- Tangram solvers from 1972 to 2026;
- jigsaw and nesting heuristics;
- GitHub solvers searched for "smallest angle" or "sharpest corner". The dancing-links Tangram solvers found there work on grids ([JozefJarosciak/TangramPuzzleSolver](https://github.com/JozefJarosciak/TangramPuzzleSolver)).

Three possible precedents could not be read in full:

- **Güngördü & Oflazer (1991).**
- **Goldberg, Malon and Bern's** global jigsaw method (SoCG 2002). It reportedly fills "pockets" bounded by placed pieces; this is unverified.
- **The figures of Deutsch & Hayes.** The rule text ranks rules by edge evidence, not by angle, but the figures were not checked.

Fail-first also does not guarantee less search ([Beck, Prosser & Wallace 2004](https://link.springer.com/doi/10.1007/11402763_4)), so the rule's benefit should be measured rather than assumed.

### The completeness argument

On grids, completeness is standard and stated. Knuth writes that in Algorithm X **"Any systematic rule for choosing column c in this procedure will find all solutions, but some rules work much better than others"** ([Knuth 2000](https://arxiv.org/abs/cs/0011047)). This holds because every cell must be covered by exactly one placement. For continuous polygon tilings no published statement was found, so the paper should state the argument rather than cite it.

A sketch of it (an inference the author should check):

1. Let v be a convex vertex of the remaining region R, with interior angle α < 180°.
2. Consider the tile that covers points of R near v, inside the angle. v cannot lie in that tile's interior or inside one of its edges, because either would need a neighbourhood of at least 180°. So v is a vertex of that tile, with angle β ≤ α.
3. The tiles meeting at v fill the angle as a fan. The tile next to edge e₁ of R has an edge along e₁.

Three corollaries follow:

- **One edge is enough.** Aligning with one fixed edge at v is already complete. Generating alignments with both edges at v would reach the same solution along two paths, unless β = α. The solver's corner-first rule already aligns with one edge only: the segment s_v that starts at v.
- **Convex vertices always exist.** The argument fails at reflex vertices. But every polygon, even one with holes, has at least three convex vertices, so a sharpest convex vertex always exists and has α < 180°.
- **No lattice is assumed.** Placements take their orientation from region edges, so the argument does not depend on 45° steps or lattice offsets.

Given exact arithmetic, corner-first edge alignment therefore finds every exact tiling. That includes the mixed-lattice and non-45° figures that grid solvers exclude and raster solvers approximate at 1° steps. If the argument holds as stated, this is the solver's strongest distinguishing property: Yamada's "unconstrained rotation" category, with completeness.

### RCC8 in puzzle solving

No use of RCC8, RCC5 or the 9-intersection model as the validity test inside a Tangram, jigsaw or packing search was found. The nearest work:

- **Falomir and colleagues** compose qualitatively described shapes in Prolog, using qualitative angle and connection labels rather than RCC8 ([Pich & Falomir 2017](https://ceur-ws.org/Vol-1869/paper-5.pdf); [Falomir, Pich & Costa 2020](https://link.springer.com/article/10.1007/s10472-019-09637-7)). Tangram appears among the keywords of their 2018 journal paper, according to an aggregator record only.
- **Wolter and Zakharyaschev's BRCC-8** (RCC8 with Boolean region terms) is the formal counterpart of "RCC8 relations plus polygon difference". But it is a satisfiability logic, not a geometry engine ([BRCC-8, ECAI 2000](https://eprints.bbk.ac.uk/id/eprint/46638)).

The solver makes one test per candidate placement: the relation between the component of the remaining area and the tile must be TPPi (the tile is a tangential proper part of the component) or EQ (the tile fills it). EC/DC tests between tiles appear only in the problem editor, which checks that an arrangement of tiles doesn't overlap before it makes a problem of it. These tests are model checking of RCC8 relations on concrete polygons, equivalent to the GIS DE-9IM predicates covers/within and touches/disjoint ([DE-9IM](https://en.wikipedia.org/wiki/DE-9IM)). They use no composition tables or path consistency, so the paper should not imply that RCC8 adds reasoning power.

Because the remaining area is maintained by difference, "tile ⊆ remaining area" already implies that the tile is interior-disjoint from every placed tile, so the solver needs no tests between tiles, and it has none.

## Exact geometry costs orders of magnitude more per node than bit tests

### Where the solver sits among packing methods

The solver's per-node work is segment intersections, point-in-polygon tests and polygon Boolean difference. The irregular-packing literature calls this the "trigonometry" or direct approach. Gardeyn, Vanden Berghe and Wauters's 2025 study ranks it highest for precision and robustness: **"Trigonometry is the only approach which does not compromise with respect [to] these two properties."** But it "is slow and highly sensitive to the number of edges in a polygon and therefore seldom employed", so state-of-the-art packers use rasters or no-fit polygons ([Gardeyn et al., arXiv:2508.08341](https://arxiv.org/abs/2508.08341)). They also quote Bennell and Oliveira's tutorial: constructive algorithms that build solutions piece by piece "may quite efficiently use" it ([Bennell & Oliveira 2008](https://ideas.repec.org/a/eee/ejores/v184y2008i2p397-415.html)). A seven-piece tree search is exactly such an algorithm.

Grid solvers sit at the other extreme. Fletcher's 1965 pentomino program needed **about 15 clock cycles per node**, and Scott and Trotter's MANIAC code about 140 instructions ([Knuth 2000](https://arxiv.org/abs/cs/0011047)). Against such solvers the author's nodes are several orders of magnitude more expensive. This is an inference: no benchmark compares the two on the same figures.

| Approach | Per-node work | Touching boundaries | Mixed √2 lattices / off-grid | Examples |
|---|---|---|---|---|
| Direct polygon tests + Boolean difference | Segment intersections, point-in-polygon, clipping over tens of edges | Exact only with exact arithmetic; floats need buffers and snapping | Yes | Author's solver; Bell's JTS solver |
| Lattice exact cover / bitmasks | A few pointer or word operations | Exact | No: one lattice per figure | Knuth's H-grid; Beelen & Verhoeff; ASP 2011; Oflazer |
| Raster morphology / FFT | Dilation O(N·M) or FFT O(N log N) per node | Approximate: items inflated, containers deflated | Approximate (e.g., 1° steps) | Yamada 2019/2024; Pedersoli & Belém |
| No-fit polygons | One point-in-polygon test per placed piece after precomputation | NFP boundary encodes contact | Needs one NFP per pair and angle | Nesting heuristics and MIPs |
| Placement dictionary + MIP | Offline clipping; online branch-and-bound | Approximate (783/784 coverage) | Approximate (1/28 lattice) | Daniel & Kugler 2026 |
| Integer ring + boundary splicing | List splicing, integer comparisons | Exact | Exact within the ring | Horiyama, Uehara & Hosoya 2016 (Z[φ]) |

Two facts put "pretty terrible" in proportion. The generalized problem is NP-complete, so no method avoids exponential search. And the seven-piece tree is shallow: with corner-first branching there are perhaps tens of candidates per node (an estimate, unmeasured). The waste is in constant factors and redundant work.

### Changes that keep exact polygons

The following changes are ordered from least to most disruptive.

**1. Test only for what is accepted.** For each candidate the solver computes the full RCC8 relation between the component and the tile, by a chain of predicate tests (equality, intersection, covering, touching), and then accepts only TPPi and EQ. A test aimed at exactly these two outcomes could stop at the first violation. (The solver already has no tests between tiles and aligns with one edge per vertex.)

**2. Prune with cheap local tests before any global geometry.**
- The chosen vertex's angle α must be a sum of corner angles of the remaining tiles. For the standard set these are all multiples of 45°.
- A 45° corner can only take a triangle tip or a parallelogram tip.
- Each boundary edge length must decompose into remaining tan edge lengths (1, √2, 2 and 2√2 in units of the small leg).
- Each connected component's area must equal a sum of remaining piece areas: an integer in units of the 16 small triangles.

Applied to every vertex and component of the new region, these tests flag dead ends before any further pieces are placed. Bell used a similar filter: skip a vertex when the next edge turns left and is shorter than every edge of the piece ([Bell](https://bjbell.wordpress.com/2009/08/30/quick-heuristic/)).

**3. Make arithmetic exact and cheap.** A piece turned by 45° has irrational coordinates, which Common Lisp's rationals cannot hold. The solver rounds transformed coordinates to tenths, so its relations are exact for the rounded polygons, and the rounding acts as a tolerance; Bell's floating-point solver needed buffers and snapping for the same reason. The fix:
- store each coordinate as (a + b√2)/2 with integer a and b;
- store each direction as an integer 0–7;
- equality, collinearity and orientation tests then become integer operations. The sign of p + q√2 follows from comparing p² with 2q².

This is the Z[√2] analogue of the exact integer tuples Horiyama, Uehara and Hosoya used for golden-ratio puzzles ([Horiyama et al.](https://drops.dagstuhl.de/entities/document/10.4230/LIPIcs.FUN.2016.20)). It makes the RCC distinctions EC versus PO and TPP versus NTPP exact.

**4. Replace Boolean difference with an incremental boundary update.** Each placed tile shares a corner and an edge with the region boundary, so removing it is a local splice:
- splice the tile's edges into the boundary's cyclic list of (length, turn) pairs;
- cancel 360° vertices and merge collinear 180° vertices. This is Horiyama et al.'s gluing step run in reverse.
- keep an undo log that restores the boundary on backtracking, as dancing links does.

Containment then needs only the boundary edges near the tile, which a bounding-box filter finds.

### Larger options that trade generality for speed

**Exact cover for single-lattice figures.** For figures known to lie on one lattice (all convex tangrams, by Wang and Hsiung's lemma):
- rasterize the target into unit triangles;
- precompute every legal placement as a bitmask;
- run DLX, a bitboard backtracker or a SAT model.

Each node then costs a few word operations, and corner-first becomes "cover the cell with fewest candidate placements". Keeping the polygon search as the fallback for mixed-lattice figures gives a hybrid that loses no figure.

**No-fit polygons help less here; there are arguments both ways.** For them: the tans are convex, so pairwise NFPs are small convex polygons. They can be tabulated once, turning each tile-to-tile overlap test into one point-in-convex-polygon test. Against them:
- the solver needs no tests between tiles, because it maintains the remaining area;
- inner-fit regions for a non-convex remaining area would have to be rebuilt at every node.

NFPs pay off only if the solver stops maintaining the remaining area and instead tracks the target and the placed pieces.

**Figures with non-45° angles** need algebraic numbers beyond Q(√2) to stay exact; the ∃ℝ results are the warning here. The realistic options are:
- a richer number field per figure;
- MIP formulations with NFP disjunctions in the Fischetti–Luzzi style ([Fischetti & Luzzi](https://portal.mardi4nfdi.de/wiki/Publication:2271127));
- tolerances followed by a final exact check.

## Conclusion

The author's self-assessment holds up. These parts are standard:

- most-constrained-first branching, and the completeness of branching on one location (on grids);
- placement anchored at corners;
- edge and feature matching;
- ordering by compactness;
- topological predicates as geometric tests, which the packing literature knows as the direct method.

No precedent was found for:

- the sharpest-convex-vertex rule with its corner-angle filter, on exact polygons;
- a completeness argument for continuous polygon tilings;
- RCC8 terminology in a puzzle solver.

What sets the solver apart is less any single idea than where it sits. No other described Tangram solver was found that is both complete and grid-free. That regime (mixed lattices, sliding pieces, non-45° tilts) is exactly what Knuth's polyabolo reduction, Oflazer's grid Tangrams, the ASP encoding and the 2026 MIP leave out. Güngördü and Oflazer (1991) remains the one unread paper that could change this picture.

Rather than priority claims, which the paper doesn't make, measurements would add the most. The paper could report node counts with and without corner-first on KILOGRAM's Slocum figures, separating single-lattice from mixed-lattice figures. That would supply the per-figure timings and the complete-solver baseline that the literature, including the 2025–2026 ML benchmarks, lacks. The completeness claim is only fully secure once coordinates are exact.

### Draft related-work paragraph for the paper

Written in the paper's voice for the author to adapt:

> Computer solving of Tangrams began with Deutsch and Hayes (1972), whose rule-based program treats convex corners of the silhouette as strong evidence of a piece fit, extends edges at concave corners into the figure as likely piece boundaries, and ranks ten extraction rules by how many of a candidate's sides coincide with known edges; it restarts rather than backtracks and is not complete. Güngördü and Oflazer (1991) applied symbolic AI and computational-geometry techniques, and Oflazer (1993) solved "grid Tangrams", whose piece vertices all lie on a unit square lattice, with a Boltzmann machine. Later solvers likewise discretize: an answer-set-programming encoding with integer coordinates and 45° rotations (Dovier, Formisano and Pontelli, ASP Competition 2011), raster morphology with backtracking (Yamada, Gois and Batagelo 2019; Yamada 2024), and a mixed-integer model over precomputed lattice placements (Daniel and Kugler 2026); generative networks (Yamada et al. 2025) and multimodal language models (Liu et al. 2026) yield approximate or mostly invalid layouts. Exact enumerations exist for convex figures, whose pieces all lie on one lattice (Wang and Hsiung 1942; Fox-Epstein and Uehara 2014; Horiyama, Uehara and Hosoya 2016; Beelen and Verhoeff 2018), and Knuth's exact-cover treatment of polyaboloes ("polytans") is likewise grid-based (Knuth 2022, §7.2.2.1, exercises 319–321). Grids do not suffice in general: 31 of the 53 tangram pentagons have vertices on different lattices (Pohl and Richter 2020). The solver presented here, written in 2003–2004 without a survey of this work, works on exact polygons and is not restricted to one lattice. Its corner-first branching rule, added in 2026, transfers the classical principle of filling the most constrained place first (Scott's first uncovered cell, 1958; Golomb and Baumert's fewest-alternatives rule, 1965; Haralick and Elliott's fail-first principle, 1980; the minimum-remaining-values column choice of Algorithm X, Knuth 2000) from grid cells to vertices of the remaining region: it branches only on the convex vertex with the smallest interior angle, where the fewest piece corners fit. As in Algorithm X, where "any systematic rule for choosing column c … will find all solutions" (Knuth 2000), restricting branching to one location preserves completeness; we are not aware of an earlier statement of this argument for continuous polygon tilings. Anchoring placements at corners of the free space is also standard in packing (bottom-left-fill; Burke et al. 2006), and a later floating-point Tangram solver that aligns piece edges at silhouette vertices and maintains the silhouette by polygon difference needed buffering and snapping tolerances (Bell 2009). Placement validity is expressed as RCC8 relations (Randell, Cui and Cohn 1992) evaluated on concrete polygons; computationally this is the direct geometric test that the nesting literature rates most precise and robust but slowest (Bennell and Oliveira 2008; Gardeyn, Vanden Berghe and Wauters 2025), and which faster solvers replace with lattices or no-fit polygons. We know of no earlier use of RCC8 in puzzle solving; the closest work composes qualitatively described shapes to solve spatial-reasoning tests (Pich and Falomir 2017; Falomir, Pich and Costa 2020).

| Cited as | Reference | Status |
|---|---|---|
| Deutsch & Hayes 1972 | E. S. Deutsch, K. C. Hayes Jr., "A heuristic solution to the tangram puzzle", *Machine Intelligence 7*, Edinburgh UP, 1972, pp. 205–240 ([OCR](https://archive.org/download/mi7_20200519/mi7_djvu.txt)) | Verified from chapter OCR; "9 of 10" figure not found there |
| Güngördü & Oflazer 1991 | Z. Güngördü, K. Oflazer, "Solving Tangram puzzles", Proc. ISCIS VI, Elsevier, vol. 2, pp. 691–702 | Citation via Oflazer 1993; content not seen |
| Oflazer 1993 | K. Oflazer, "Solving tangram puzzles: A connectionist approach", *Int. J. Intelligent Systems* 8(5):603–616 ([PDF](https://repository.bilkent.edu.tr/bitstreams/b049cc8b-92a0-41e6-bd27-df4e4adf4981/download)) | Verified |
| Dovier, Formisano & Pontelli 2011 | ASP Competition 2011, problem "Tangram" ([page](https://www.mat.unical.it/aspcomp2011/FinalProblemDescriptions/Tangram)) | Verified; parallelogram flip not mentioned |
| Yamada, Gois & Batagelo 2019 | "Solving Tangram Puzzles Using Raster-Based Mathematical Morphology", SIBGRAPI 2019, pp. 116–123 ([Crossref](https://api.crossref.org/works/10.1109/SIBGRAPI.2019.00024)) | Verified |
| Yamada 2024 | F. M. Yamada, *Solving the Tangram Puzzle: Mathematical Morphology and Deep Learning Approaches*, PhD, UEC Tokyo ([PDF](https://uec.repo.nii.ac.jp/record/2000400/files/2140014_Thesis.pdf)) | Verified |
| Yamada et al. 2025 | "TANGAN: solving Tangram puzzles using generative adversarial network", *Applied Intelligence* 55:511 ([text](https://d-nb.info/1369375093/34)) | Verified |
| Liu et al. 2026 | "TangramPuzzle: Evaluating Multimodal Large Language Models with Compositional Spatial Reasoning", arXiv:2601.16520 ([HTML](https://arxiv.org/html/2601.16520v3)) | Preprint |
| Daniel & Kugler 2026 | "A Mixed-Integer Optimization Approach for Finite 2D Tiling Problems", arXiv:2612.06175 ([HTML](https://arxiv.org/html/2612.06175v1)) | Preprint dated 3 Dec 2026; read through a summarizing fetch |
| Wang & Hsiung 1942 | "A Theorem on the Tangram", *Amer. Math. Monthly* 49(9):596–599 | Content verified via secondary sources |
| Fox-Epstein & Uehara 2014 | "The Convex Configurations of 'Sei Shonagon Chie no Ita' and Other Dissection Puzzles", CCCG 2014, pp. 386–389 ([arXiv](https://arxiv.org/abs/1407.1923)) | Verified |
| Horiyama, Uehara & Hosoya 2016 | FUN 2016, LIPIcs 49, 20:1–20:14 ([DROPS](https://drops.dagstuhl.de/entities/document/10.4230/LIPIcs.FUN.2016.20)) | Verified |
| Beelen & Verhoeff 2018 | "Determining the essentially different partitions of all Japanese convex tangrams", arXiv:1812.00746 ([arXiv](https://arxiv.org/abs/1812.00746)) | Verified |
| Pohl & Richter 2020 | "The complete characterization of tangram pentagons", arXiv:2006.09698 ([arXiv](https://arxiv.org/abs/2006.09698)) | Verified |
| Knuth 2022 | TAOCP Vol. 4B, §7.2.2.1, exercises 319–321 (answer 319 on p. 503) | Page from errata; printed text not seen |
| Knuth 2000 | "Dancing Links", *Millennial Perspectives in Computer Science*, Palgrave ([arXiv cs/0011047](https://arxiv.org/abs/cs/0011047)) | Content verified; pp. 187–214 unverified |
| Golomb & Baumert 1965; Scott 1958 | "Backtrack programming", *JACM* 12:516–524; Princeton EE Tech. Rep. No. 1 | Via Knuth 2000 |
| Haralick & Elliott 1980 | "Increasing tree search efficiency for constraint satisfaction problems", *Artificial Intelligence* 14:263–313 ([dblp](https://dblp.org/rec/journals/ai/HaralickE80)) | Citation verified; quote from search summary |
| Burke et al. 2006 | "A new bottom-left-fill heuristic algorithm for the two-dimensional irregular packing problem", *Operations Research* 54(3):587–601 ([RePEc](https://ideas.repec.org/a/inm/oropre/v54y2006i3p587-601.html)) | Citation verified |
| Bell 2009 | B. Bell, Tangram posts using JTS, 2009–2012 ([blog](https://bjbell.wordpress.com/tag/tangram/)) | Verified; hobby source |
| Randell, Cui & Cohn 1992 | "A spatial logic based on regions and connection", KR'92, pp. 165–176 | From memory; re-check |
| Bennell & Oliveira 2008 | "The geometry of nesting problems: A tutorial", *EJOR* 184(2):397–415 ([RePEc](https://ideas.repec.org/a/eee/ejores/v184y2008i2p397-415.html)) | Verified (quoted via Gardeyn et al.) |
| Gardeyn, Vanden Berghe & Wauters 2025 | "Decoupling Geometry from Optimization in 2D Irregular Cutting and Packing Problems", arXiv:2508.08341 ([arXiv](https://arxiv.org/abs/2508.08341)) | Verified |
| Pich & Falomir 2017; Falomir, Pich & Costa 2020 | CEUR-WS Vol. 1869 paper 5 ([PDF](https://ceur-ws.org/Vol-1869/paper-5.pdf)); *Annals of Math. and AI* ([Springer](https://link.springer.com/article/10.1007/s10472-019-09637-7)) | 2017 verified; 2020 full text not read |
