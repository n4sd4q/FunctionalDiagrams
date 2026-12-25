# Guides

> These pages are easier to read on the [website](https://n4sd4q.github.io/FunctionalDiagrams/guides/), with a search, the manual and the list of the functions.

Practical guides, one subject each, and a FAQ for FunctionalDiagrams, a Mathematica package that derives Feynman diagrams by functional
derivatives. To start, open the [guided tour](https://n4sd4q.github.io/FunctionalDiagrams/Examples.nb), a notebook to run cell by cell; the
[manual](https://n4sd4q.github.io/FunctionalDiagrams/manual/) has every function, with its options and the conventions, and the
[showcase](https://n4sd4q.github.io/FunctionalDiagrams/guides/showcase.html) the physics step by step.

## Pages

- Start
  - [Installation](Installation.md): installing, updating, and what to do when loading fails
  - [Declaring a theory](Declaring-a-Theory.md): fields, sources, propagators, interaction lines, couplings
  - [Reading the weights](Reading-the-Weights.md): what the number in front of a picture means
  - [FAQ](FAQ.md): which function gives the object you need, names that fail, zero derivatives, dark notebooks
- Recipes
  - [Orders and simplification](Orders-and-Simplification.md): third order and beyond, one order at a time, counting and comparing diagrams
  - [Exact equations](Exact-Equations.md): drawing an equation with blobs and checking it order by order
  - [Particle–particle diagrams](Particle-Particle-Diagrams.md): channels, and the order of the external points
  - [Evaluating diagrams](Evaluating-Diagrams.md): Matsubara sums and dimensional regularisation
  - [From diagrams to numbers](From-Diagrams-to-Numbers.md): a conserving approximation solved on a ring, with Summa, and the exact answer, with FermiWick
  - [Disorder](Disorder.md): electrons in a random potential: the averaged Green function, the scattering rate, diffuson and Cooperon, strong impurities
  - [Other theories](Other-Theories.md): a table of problems with their fields and lines; the condensed Bose gas, magnons, anharmonic phonons, flow equations
  - [Pictures in LaTeX](Pictures-in-LaTeX.md): TikZ code for a paper, and formulas
  - [Working in scripts](Working-in-Scripts.md): running the package without a notebook
- Reference
  - [Conventions](Conventions.md): signs, propagators, weights, channels, effective actions and units, in one place

The code on these pages is run, and gives what is shown after it. Outputs are printed as a terminal prints them; a
notebook shows the same in compact form, with the integrals as ∫ and the delta functions as δ.
