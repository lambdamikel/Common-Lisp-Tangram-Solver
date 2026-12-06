# The Paper's LaTeX Source

The source of [`tangram-paper.pdf`](../tangram-paper.pdf), "A Tangram Puzzle
Solver in Common Lisp", from the 14th European Lisp Symposium (ELS'21,
[doi:10.5281/zenodo.4711456](https://doi.org/10.5281/zenodo.4711456)), in its
extended, revised version of December 2026: an addendum about the solver
improvements of 2026 and related work follows the original paper.

It uses ACM's `acmart` class, which TeX Live and MiKTeX include. To build it:

    pdflatex tangram-paper
    bibtex tangram-paper
    pdflatex tangram-paper
    pdflatex tangram-paper
