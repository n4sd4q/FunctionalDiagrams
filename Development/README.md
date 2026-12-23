# Development

The package `../FunctionalDiagrams.wl` is assembled from the sources in `src/`, one file per part:

| file | |
|---|---|
| `00_header.wl` | package header, usage messages |
| `01_notation_declarations.wl` | notation (`IntegralOver`, `DeltaFunction`, Grassmann products), declarations |
| `02_terms_derivative_canonical.wl` | terms, functional derivatives, canonical form of diagrams |
| `03_wick_perturbation.wl` | Wick's theorem, perturbation theory |
| `04_classes_vertices.wl` | classes of diagrams, Luttinger–Ward functional, vertices, parquet decomposition |
| `05_drawing.wl` | layout and pictures (the general layout, the unit layout of fermion lines and loops, trees of vertex functions) |
| `06_tikz_footer.wl` | TikZ export, formulas in LaTeX |
| `07_matsubara.wl` | evaluation in momentum and Matsubara frequency: frequency sums, analytic continuation, cutting rules |
| `09_dimreg.wl` | Feynman integrals in dimensional regularization: loop integrals, Laurent expansion in ε, renormalization-group functions |
| `10_qed.wl` | QED at one loop: Dirac algebra in d dimensions, `QEDIntegrand`, Feynman-parameter integrals, form factors |
| `11_effective_actions.wl` | effective actions as objects: operator traces, the 1PI and 2PI actions, Potthoff's functionals, superfields, zero-dimensional values |
| `08_footer.wl` | `$publicNames`, load-time check of the public names, end of the package |

Edit the sources, then run `./build.sh`, which writes `../FunctionalDiagrams.wl`: it concatenates 00 to 07, then 09, 10
and 11, and 08 last.

The guided tour is written as a script, `../Examples.wl`; the notebook is generated from it:

```
python3 make_notebook.py ../Examples.wl ../Examples.nb
```

The logo (`../Logo/`) is drawn by `python3 make_logo.py ../Logo` (it needs `cairosvg` or `rsvg-convert` for the PDF files).

The pictures of `../README.md`, `../Documentation/readme_1.svg`, `readme_2.svg`, ... (`readme_gallery.tex`, one panel per
page; the outputs of `DiagramPlot` have a second version for narrow windows, `readme_N_narrow.svg`), and the social preview of the
repository, `../Logo/social_preview.png` (`social_preview.tex`, with a panel that `readme_gallery.tex` gives when
`\socialpreviewpanel` is defined), are drawn from the figures and formulas of the showcase
by `./make_readme_figure.sh` (after `Showcase/make_figures.wl`, `Showcase/assemble.py` and `make_logo.py`; it needs
pdflatex, perl and pdftocairo). Their ink follows the light and the dark theme (`readme_pictures.py --theme`).
The README uses plain `<img>` elements, one file per picture: the GitHub mobile apps do not show `<picture>`.
`wolfram -script check_readme.wl` runs the code of the README, the opening and the first example, in a fresh kernel and checks
that it gives what is shown after it: every `DiagramPlot` the same orders as the rows of its panel and, in each, the same weights
and TikZ code as the figures of the showcase that the row shows; the formula and the number of the evaluated examples.

`wolfram -script check_showcase.wl` (about two minutes, after `Showcase/make_figures.wl`) does the same for the whole
showcase: it runs every code block of `../Showcase/FunctionalDiagrams_Showcase.tex` in order, in one fresh kernel, one
statement per complete line as a notebook reads it, and compares each output with what the page shows after the block,
read by `showcase_blocks.py` (python3, standard library): the pictures of a sum, band by band, with `figures/NAME.terms`;
a formula with `figures/formula_NAME.tex`, as `ExpressionToLaTeX` writes it with the options `make_figures.wl` gives
it; a value with `figures/values.txt`, through the `\outval{Key}` after the block, one to one and in order (`\val`, a
value quoted in the text, is never an output). A statement that gives a message fails; a block after the line
`% not run` is only read; the outputs shown in part (some orders, said in the text) are listed. The comment at the top
of `check_showcase.wl` gives the rules.

The demo video, `../Media/demo.mp4`, its looping preview at the top of the README, `../Media/demo_preview.webp` (an
animated WebP at 60 fps), and its
poster (the title card, its first frame), `../Media/demo_poster.png`, are made by `python3 make_demo_video.py` (after `Showcase/make_figures.wl`;
it needs pdflatex, pdftocairo, PIL and ffmpeg): the code typed is the first example of the README, the diagrams and
formulas are the figures of the showcase, typeset one element per page and put together frame by frame.

The map of the functions in the README is drawn in two steps: `wolfram -script make_function_map.wl` reads the group,
kind, usage message and dependencies of every public name into `../Documentation/function_map.json`, and
`python3 make_function_map.py` (numpy, matplotlib) draws `function_map.svg` (the names by their role in a calculation,
in six stages around `FunctionalDerivative`) and the interactive `function_map.html` (the same layout, light and dark,
with every dependency). `latex_lines.py` breaks long formulas into lines, for the manual (`make_index.py`) and the
showcase (`assemble.py`).

`python3 check_consistency.py` checks, without Mathematica, that `../FunctionalDiagrams.wl` is the concatenation of the
sources, that `../Examples.nb` is generated from `../Examples.wl`, that every public function has a usage message
and an entry in the manual, that the version is the same everywhere, that the README states the tests of the last run, that the map of the functions is drawn from the current public names and version, that every version
x.y.z written in the README, `../index.html`, the manual, the showcase (its title: x.y) and the guided tour is that
version (numbers of that form that are not versions of the package go in its list `not_versions`), that the pages of
the wiki state that version, use only names of the package that exist and link pages, images and files that exist,
that the links of the README, `../index.html`, `../SECURITY.md`, `../CONTRIBUTING.md` and the issue forms reach a page
and a heading of the wiki, a file of the repository or a heading of the README, and that the pictures and formulas shown
after the code blocks of the showcase are in `../Showcase/figures`. GitHub runs it on every push
(`../.github/workflows/consistency.yml`).

The pages of the GitHub wiki are written in `../wiki/` (`Home.md`, `_Sidebar.md`, `_Footer.md`, one `Page-Name.md` per
page, pictures in `images/`) and published by `../.github/workflows/wiki.yml`, which mirrors the folder into the wiki
repository on every push to main that changes it. `wolfram -script check_wiki.wl` runs the code of every page, each in
a fresh kernel (the pages at the same time): every block must give exactly what the page shows after it, a text block
or a picture; `--images` redraws the pictures whose code changed (pdflatex, pdftocairo), as SVG on a white card. The
comment at the top of `check_wiki.wl` gives the rules of a page.

`PacletInfo.wl` (at the root) makes the repository a paclet; `wolfram -script build_paclet.wl` builds
`../build/FunctionalDiagrams-<version>.paclet` (the package, the showcase, the manual, the guided tour, the license
with its `NOTICE`, the changelog), the
file attached to a GitHub release. The version is the same in `PacletInfo.wl`, `CITATION.cff` and `$FunctionalDiagramsVersion`
(`check_consistency.py` checks it).
