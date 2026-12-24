# Functional&#8203;Diagrams

Practical guides and a FAQ for FunctionalDiagrams, a Mathematica package that derives Feynman diagrams by functional
derivatives. The [website](https://n4sd4q.github.io/FunctionalDiagrams/) gives the overview and a first example, the
[showcase](https://n4sd4q.github.io/FunctionalDiagrams/Showcase/FunctionalDiagrams_Showcase.pdf) the physics step by
step and the [manual](https://n4sd4q.github.io/FunctionalDiagrams/Documentation/FunctionalDiagrams_Manual.pdf) every
function.

## Pages

- Start
  - [Installation](Installation): installing, updating, and what to do when loading fails
  - [Declaring a theory](Declaring-a-Theory): fields, sources, propagators, interaction lines, couplings
  - [Reading the weights](Reading-the-Weights): what the number in front of a picture means
  - [FAQ](FAQ): which function gives the object you need, names that fail, zero derivatives, dark notebooks
- Recipes
  - [Orders and simplification](Orders-and-Simplification): selecting orders, counting and comparing diagrams
  - [Exact equations](Exact-Equations): drawing an equation with blobs and checking it order by order
  - [Particle–particle diagrams](Particle-Particle-Diagrams): channels, and the order of the external points
  - [Evaluating diagrams](Evaluating-Diagrams): Matsubara sums and dimensional regularization
  - [Disorder](Disorder): electrons in a random potential: the averaged Green function, the scattering rate, diffuson and Cooperon, strong impurities
  - [Other theories](Other-Theories): a table of problems with their fields and lines; the condensed Bose gas, magnons, anharmonic phonons, flow equations
  - [Pictures in LaTeX](Pictures-in-LaTeX): TikZ code for a paper, and formulas
  - [Working in scripts](Working-in-Scripts): running the package without a notebook
- Reference
  - [Conventions](Conventions): signs, propagators, weights, channels, effective actions and units, in one place

The code on these pages is run, and gives what is shown after it. Outputs are printed as a terminal prints them; a
notebook shows the same in compact form, with the integrals as ∫ and the delta functions as δ.
