<p align="center">
  <img src="Logo/FunctionalDiagrams_logo.svg" width="120" alt="FunctionalDiagrams logo: the exchange vacuum diagram">
</p>

<h1 align="center">Functional&#8203;Diagrams</h1>

<p align="center">
  <b>Feynman diagrams for condensed-matter theory, from functional derivatives</b><br>
  a Mathematica package for the Luttinger–Ward functional, self-energies, vertices and response functions
</p>

<p align="center">
  <a href="https://github.com/n4sd4q/FunctionalDiagrams/releases/latest"><img src="https://img.shields.io/github/v/release/n4sd4q/FunctionalDiagrams?label=release&color=18587E" alt="latest release"></a>
  <img src="https://img.shields.io/badge/Mathematica-12.1%2B-18587E" alt="Mathematica 12.1 or later">
  <a href="Tests/RunTests.out"><img src="https://img.shields.io/badge/tests-893%20passed-2E7D32" alt="893 tests passed"></a>
  <a href="https://github.com/n4sd4q/FunctionalDiagrams/actions/workflows/consistency.yml"><img src="https://github.com/n4sd4q/FunctionalDiagrams/actions/workflows/consistency.yml/badge.svg" alt="consistency check"></a>
  <img src="https://img.shields.io/badge/license-GPL--3.0--or--later-18587E" alt="GNU GPL v3 or later">
</p>

<p align="center">
  <a href="#installation"><b>Installation</b></a>&nbsp;·
  <a href="https://n4sd4q.github.io/FunctionalDiagrams/"><b>Website</b></a>&nbsp;·
  <a href="https://n4sd4q.github.io/FunctionalDiagrams/guides/"><b>Guides</b></a>&nbsp;·
  <a href="https://n4sd4q.github.io/FunctionalDiagrams/guides/functions.html"><b>Functions</b></a>&nbsp;·
  <a href="https://n4sd4q.github.io/FunctionalDiagrams/Documentation/FunctionalDiagrams_Manual.pdf"><b>Manual</b></a>&nbsp;·
  <a href="https://n4sd4q.github.io/FunctionalDiagrams/Showcase/FunctionalDiagrams_Showcase.pdf"><b>Showcase</b></a>&nbsp;·
  <a href="Examples.wl"><b>Guided&nbsp;tour</b></a>
</p>

FunctionalDiagrams is a Mathematica package that derives Feynman diagrams from a generating functional and an interaction, by functional derivatives with respect to the
sources and the propagators: the fermion signs and the symmetry factors come from the algebra and not from counting rules. It is meant for many-body physics: the
Luttinger–Ward functional Φ[*G*], the self-energy Σ = δΦ/δ*G* and the irreducible vertex Γ⁰ = δΣ/δ*G*, the equations for two particles, screening, phonons, superconductivity,
disorder.

A diagram is an expression, with symbols for its labels: two sums of diagrams can be compared, sorted into classes, differentiated again, tested in an exact equation,
evaluated in the simplest cases, and drawn, in a notebook or as TikZ. A label stands for position, time, spin and any other index (also the branch of the Keldysh contour), so
that the same diagrams serve for the electron gas and for a Hubbard model, at zero and at finite temperature.

## Installation

The package needs Mathematica 12.1 or later. Install the paclet of the latest
[release](https://github.com/n4sd4q/FunctionalDiagrams/releases) once:

```mathematica
PacletInstall["https://github.com/n4sd4q/FunctionalDiagrams/releases/download/v2.7.1/FunctionalDiagrams-2.7.1.paclet"]
```

then load it in every session:

```mathematica
Needs["FunctionalDiagrams`"]
```

The guided tour, a notebook to run cell by cell, comes with the paclet:

```mathematica
NotebookOpen[PacletObject["FunctionalDiagrams"]["AssetLocation", "Examples"]]
```

In a notebook the package looks for a newer release on GitHub once a day; `$FunctionalDiagramsUpdateCheck = False`
before `Needs` turns this off ([`SECURITY.md`](SECURITY.md) says more). Other ways to install, updating and the usual
problems: the guide on [Installation](https://n4sd4q.github.io/FunctionalDiagrams/guides/installation.html).

## Documentation

| Document | Contents |
|---|---|
| [Guided tour](Examples.wl) | where to start: a notebook to run, in the paclet or [to download](https://n4sd4q.github.io/FunctionalDiagrams/Examples.nb) |
| [Guides](https://n4sd4q.github.io/FunctionalDiagrams/guides/) | one subject each: declaring a theory, reading the weights, exact equations, evaluation, disorder, other theories (Bose gas, magnons, anharmonic phonons, flow equations), pictures, the conventions; a FAQ (also as a [wiki](https://github.com/n4sd4q/FunctionalDiagrams/wiki)) |
| [Manual](https://n4sd4q.github.io/FunctionalDiagrams/Documentation/FunctionalDiagrams_Manual.pdf) (PDF) | every function, option and convention |
| [Functions](https://n4sd4q.github.io/FunctionalDiagrams/guides/functions.html) | the list of the functions, by task, with a search; their [map](https://n4sd4q.github.io/FunctionalDiagrams/Documentation/function_map.html) by role in a calculation |
| [Showcase](https://n4sd4q.github.io/FunctionalDiagrams/Showcase/FunctionalDiagrams_Showcase.pdf) (PDF) | many-body theory step by step, from Wick's theorem to the parquet and Hedin equations, with superconductivity, phonons and disorder; φ⁴ theory and QED in the second part |
| [Website](https://n4sd4q.github.io/FunctionalDiagrams/) | the package on one page, with more examples |
| [Changelog](CHANGELOG.md) | what changed in each version |

## A first example

```mathematica
Needs["FunctionalDiagrams`"]
```

**The Luttinger–Ward functional, the self-energy and the irreducible vertex** of fermions with a two-body interaction, to second order:

```mathematica
(* fermions with a two-body interaction V between densities *)
DeclareGrassmannSource[eta, etabar]; DeclareField[psi, etabar]; DeclareField[psibar, eta, -1];
DeclareSymmetric[V]; DeclareInteractionLine[V]; DeclareDirectedPropagator[G0, G];
Z0 = Exp[-IntegralOver[G0[x, y] etabar[x] ** eta[y], {x, y}]];
interaction = 1/2 IntegralOver[V[x, y] psibar[x] ** psibar[y] ** psi[y] ** psi[x], {x, y}];

(* the Luttinger–Ward functional, the self-energy and the irreducible vertex *)
Phi = LuttingerWardFunctional[Z0, interaction, 2, G0 -> G];
Sigma = FunctionalDerivative[Phi, G[y, x]];
Gamma0 = FunctionalDerivative[Sigma, G[x4, x3]] /. {x -> x1, y -> x2};
DiagramPlot[Phi]
DiagramPlot[Sigma, {x, y}]
DiagramPlot[Gamma0, {x1, x2, x3, x4}]
```

<img src="Documentation/readme_2.svg" width="880" alt="The Luttinger–Ward functional Phi[G] to second order in the interaction,
its derivative Sigma, the self-energy, and the derivative of Sigma, the irreducible vertex Gamma0: two diagrams per order for Phi
and Sigma, two and six for Gamma0">

*G* is the dressed propagator, and Γ⁰ is irreducible in the particle–hole channel: it is the kernel of the Bethe–Salpeter equation (often written Γ_ph; the superscript does not mean bare). The pictures are those of `DiagramPlot`, one row per
order. A wavy line [stands for −*V*](https://n4sd4q.github.io/FunctionalDiagrams/guides/reading-the-weights.html), so that the number in front of a picture times the values of its lines is the term.

**The Green function.** To second order there are 1, 2 and 10 diagrams, Hartree insertions included; the vacuum diagrams cancel against the normalisation:

```mathematica
DiagramPlot[-PerturbativeCorrelationFunction[Z0, {psi[x], psibar[y]}, interaction, 2], {x, y}]
```

<img src="Documentation/readme_1.svg" width="880" alt="The Green function to second order in the interaction: one, two and ten
diagrams, one row per order">

**A diagram evaluated.** The second-order part of the same Σ, for a local repulsion *U* and spin ½, as in the Hubbard model, in momentum and Matsubara frequency, with the
sums over the frequencies done and the result written by `ExpressionToLaTeX`:

```mathematica
DeclareMatsubaraFrequency[omega, "Fermion"];
Sigma2 = EvaluateMatsubara[OrderPart[Sigma, V, 2], {y -> {k, I omega}, x -> {-k, -I omega}},
    {G -> {"Fermion", xi}, V -> {"Instantaneous", U &}},
    "SpinDegeneracy" -> 2, "LoopMomenta" -> {p, q}];
ExpressionToLaTeX[Sigma2, "Subscripts" -> {xi}]
```

<img src="Documentation/readme_3.svg" width="600" alt="U squared times the sum over p and q of (1 - n(xi p)) n(xi q) (1 - n(xi k-p+q)) +
n(xi p) (1 - n(xi q)) n(xi k-p+q), over i omega - xi p + xi q - xi k-p+q">

**Another theory**, here electrons and phonons, needs its own line and its own vertex: the phonon, dashed, coupled to the density. The functional is now
Φ[*G*, *D*]; the first diagram of Σ is Migdal's, the second its first vertex correction:

```mathematica
DeclareSource[Jphi]; DeclareField[phi, Jphi]; DeclareSymmetric[Phonon0, Phonon];
DeclareLineStyle[Phonon0, "Dashed"]; DeclareLineStyle[Phonon, "Dashed"];
Zph = Z0 Exp[1/2 IntegralOver[Jphi[x] Phonon0[x, y] Jphi[y], {x, y}]];
coupling = g IntegralOver[phi[z] psibar[z] ** psi[z], {z}];
PhiPhonons = LuttingerWardFunctional[Zph, coupling, 4, {G0 -> G, Phonon0 -> Phonon}];
SigmaPhonons = FunctionalDerivative[PhiPhonons, G[y, x]];
DiagramPlot[PhiPhonons, "Couplings" -> {g}]
DiagramPlot[SigmaPhonons, {x, y}, "Couplings" -> {g}]
```

<img src="Documentation/readme_8.svg" width="880" alt="The functional Phi[G, D] of electrons and phonons to fourth order in the
coupling, one diagram per order, and its derivative, the self-energy: Migdal's diagram and its first vertex correction">

With the sum over the frequencies done, Migdal's diagram is the emission and the absorption of a phonon of energy Ω:

```mathematica
Migdal = EvaluateMatsubara[OrderPart[SigmaPhonons, g, 2], {y -> {k, I omega}, x -> {-k, -I omega}},
    {G -> {"Fermion", xi}, Phonon -> {"Boson", Function[{q, z}, 2 Om[q]/(Om[q]^2 - z^2)]}},
    "LoopMomenta" -> {p}];
ExpressionToLaTeX[Migdal, "Names" -> {Om -> "\\Omega"}, "Subscripts" -> {xi, Om}]
```

<img src="Documentation/readme_9.svg" width="600" alt="g squared times the sum over p of (1 + n_B - n_F) over i omega - Omega - xi
plus (n_B + n_F) over i omega + Omega - xi">

**More examples**, with their complete inputs, are on the website: [channels of the Hubbard vertex](https://n4sd4q.github.io/FunctionalDiagrams/#density-and-magnetic-channels-of-the-hubbard-model), [random-phase approximation](https://n4sd4q.github.io/FunctionalDiagrams/#random-phase-approximation), [the Bethe–Salpeter equation, tested](https://n4sd4q.github.io/FunctionalDiagrams/#the-bethe-salpeter-equation-tested), [channels of the vertex](https://n4sd4q.github.io/FunctionalDiagrams/#channels-of-the-vertex), [*GW* and its vertex corrections](https://n4sd4q.github.io/FunctionalDiagrams/#gw-and-its-vertex-corrections), [the gap and the pairing vertex](https://n4sd4q.github.io/FunctionalDiagrams/#superconductivity-the-gap-and-the-pairing-vertex), [superconducting fluctuations](https://n4sd4q.github.io/FunctionalDiagrams/#superconducting-fluctuations).

## Gallery

Drawn by the package; the [showcase](https://n4sd4q.github.io/FunctionalDiagrams/Showcase/FunctionalDiagrams_Showcase.pdf) derives
and checks each one.

**Exact equations.** Dyson, Bethe–Salpeter, the vertex Λ of the density and the parquet decomposition of the full vertex *F*,
drawn with blobs and checked order by order.

<img src="Documentation/readme_4.svg" width="496" alt="Exact equations of many-body theory drawn by the package: the Dyson
equation, the Bethe–Salpeter equation, the equation of the vertex of the density and the parquet decomposition of the full
vertex">

**Screening.** Hedin's equations, and the functional Φ[*G*, *W*] of the dressed lines with its derivatives: the *GW*
approximation and its vertex corrections.

<img src="Documentation/readme_5.svg" width="496" alt="Hedin's equations for Sigma, W, P and the vertex, and the functional
Phi[G, W] with its derivatives, the GW self-energy and the polarization">

**Superconductivity.** Φ as a functional of the normal and of the anomalous propagators (two arrows), the Gor'kov equations,
Hartree–Fock and the BCS gap Δ.

<img src="Documentation/readme_6.svg" width="496" alt="Superconductivity with the Nambu propagator: the first order of Phi in the
normal and anomalous propagators, the Gor'kov equations, the Hartree–Fock self-energy and the BCS gap">

**Disorder.** The Green function averaged over a random potential, and the functional of the averaged propagator: the
self-consistent Born approximation and the first crossed diagram.

<img src="Documentation/readme_7.svg" width="496" alt="Electrons in a random potential: the averaged Green function to second order
in the correlator of the disorder, drawn as a dashed line with a cross, the functional Phi of the averaged propagator, and the
self-energy, the Born diagram and the crossed one">

## What it does

- Perturbation theory: correlation functions, *Z* and log *Z* order by order, and the classes of diagrams: connected, one- and
  two-particle irreducible, skeleton, reducible in a channel.
- Φ[*G*] and its derivatives, Σ and Γ⁰; Φ[*G*, *W*], whose first diagram is the *GW* approximation, and Φ[*G*, *D*] for electrons and
  phonons; with the Nambu propagator as the variable, the gap and the particle–particle kernel; Potthoff's self-energy functional.
- Exact equations: Dyson, Bethe–Salpeter, parquet, Schwinger–Dyson and Hedin's equations, drawn with blobs and tested order by order
  against perturbation theory.
- Response functions: the density response with its vertex corrections, conserving approximations, the Ward identity.
- Matsubara sums in closed form, analytic continuation, imaginary parts; the integrals over the momenta are left.
- Pictures in the style of many-body papers, in a notebook or as TikZ, and formulas as LaTeX.

A theory is declared by its fields, its propagators and its vertices: real and complex bosons, fermions, phonons, disorder. The second
part of the showcase applies the same functions to field theory: φ⁴ theory to two loops in dimensional regularisation, up to the critical
exponents, QED at one loop, and the diagrams of QCD.

<details>
<summary>The functions, by task</summary>

**Diagrams from a generating functional**
- functional derivatives with bosonic and Grassmann sources, chain rule, implicit dependence; a canonical form in which
  equal diagrams are recognized (`FunctionalDerivative`, `SimplifyDiagrams`)
- Wick's theorem; Z[J] and W = log Z order by order, at zero or non-zero source; vacuum bubbles and the linked-cluster
  theorem (`PerturbativeCorrelationFunction`, `ConnectedCorrelationFunction`, `ConnectedVacuumDiagrams`)
- classes of diagrams: connected, one- and two-particle irreducible, skeleton, reducible in a channel; amputation;
  Dyson series (`ParticleIrreducibleDiagrams`, `SkeletonDiagrams`, `IrreducibleDiagrams`, `AmputateExternalLegs`)

**Effective actions and exact equations**
- 1PI vertices as derivatives of the 1PI action, and connected functions as trees of propagators and vertices, for
  bosons and fermions (`ConnectedFunctionFromVertices`; the shortcut `PerturbativeFullVertex` computes the vertices from
  the connected functions)
- the Luttinger–Ward functional Φ[G], with Σ = δΦ/δG and Γ⁰ = δΣ/δG taken by `FunctionalDerivative`, also for several
  propagators (`LuttingerWardFunctional`; the shortcuts `SelfEnergy`, `IrreducibleVertex`)
- the 2PI effective action Γ[G] and Γ[φ̄, G], the 1PI effective action Γ[φ̄] and Potthoff's self-energy functional as
  objects, with traces of operators, derivatives with respect to two-index objects, the grand potential and conserving
  responses evaluated in Matsubara frequency, and exact zero-dimensional checks (`EffectiveAction2PI`,
  `EffectiveAction1PI`, `SelfEnergyFunctional`, `TraceLog`, `ZeroDimensionalValue`)
- Bethe–Salpeter ladders and the parquet decomposition, for fermions (ph, ph̄, pp) and bosons (s, t, u): the fully
  irreducible vertex and the kernels of the channels as derivatives of the 2PI action, the classification by cutting
  lines as the check (`BetheSalpeterLadder`, `ParquetDecomposition`)
- superconductivity: the Nambu propagator of (ψ, ψ̄), anomalous parts included, as the variable of the 2PI functional, which gives
  the kernels of all three channels and, at first order, Hartree–Fock–Bogoliubov and the BCS gap equation
  (`"Statistics" -> "Superfield"`, `SuperfieldComponents`)
- Dyson, Bethe–Salpeter, parquet, Schwinger–Dyson and Hedin's equations and the vertex of a one-body operator, drawn
  with blobs or checked order by order against perturbation theory (`ExactEquation`, `CheckEquation`, `DeclareBlob`)
- Hubbard–Stratonovich fields in both directions, and the functional Φ[G, W] whose first diagram is the *GW*
  approximation (`HubbardStratonovich`, `IntegrateOutField`)

**Evaluating diagrams**
- momenta and Matsubara frequencies routed through a diagram, frequency sums by residues with Fermi and Bose
  functions, analytic continuation, and the cutting rules at finite temperature (`EvaluateMatsubara`, `MatsubaraSum`,
  `CheckCuttingRules`)
- loop integrals in dimensional regularization, done one loop after the other (tadpoles, bubbles, G-functions), with
  the Laurent expansion in ε, MS-bar Z factors and renormalization-group functions; φ⁴ theory to two loops
  (`DiagramLoopIntegral`, `IntegrateLoops`, `EpsilonExpand`, `BetaFunctionFromZ`)
- QED at one loop: Dirac algebra in d dimensions, Feynman parameters and tensor reduction, the electron self-energy, the
  vacuum polarization and the vertex, with their renormalization constants and β(e) (`QEDIntegrand`, `DiracSimplify`, `IntegrateOneLoop`,
  `VertexFormFactors`)

**Pictures and formulas**
- diagrams in the usual style of many-body papers (fermion lines straight, loops as circles, ladders as ladders,
  symmetric diagrams drawn symmetric), exact equations with blobs, and formulas as LaTeX (`DiagramPlot`,
  `DiagramToTikZ`, `ExpressionToLaTeX`); in a notebook, from Mathematica 14.3, the pictures follow its light or dark
  appearance

</details>

**Scope.** The package computes exact symbolic sums of diagrams; it is not a program for the numerical evaluation of
Feynman integrals. It does the frequency sums at finite temperature (the momentum integrals stay symbolic), the loop
integrals that reduce to nested one-loop ones in dimensional regularization, and one-loop QED. The sums over the frequencies
are for normal propagators and for vertices that do not depend on the momenta: diagrams with anomalous lines are derived and
drawn but not evaluated, and a current vertex, or a coupling that depends on the momentum of the electron, is put into the
integrand by hand. The number of diagrams
grows factorially with the order: for fermions with a two-body interaction the Green function has 706 at fourth order and
8162 at fifth ([how far to go](https://n4sd4q.github.io/FunctionalDiagrams/guides/faq.html#how-high-an-order-can-i-compute)). The pictures
follow rules made for many-body diagrams and trees of vertex functions; other diagrams get a general layout, readable
but not always as in a textbook.

## Map of the functions

<p align="center"><a href="https://n4sd4q.github.io/FunctionalDiagrams/Documentation/function_map.html"><img
src="Documentation/function_map.svg" width="400" alt="Map of the public functions of FunctionalDiagrams in six stages
of a calculation: declare the symbols, write a functional, differentiate it with FunctionalDerivative (the hub, with
the functions built on it hanging from it), then classify and check, draw and evaluate the diagrams. Click to open the
interactive map"></a></p>

The public functions by their role in a calculation: declare the symbols, write a functional, differentiate it, then
classify, draw and evaluate the diagrams. Click the map for the
[interactive version](https://n4sd4q.github.io/FunctionalDiagrams/Documentation/function_map.html): select a name to read
its usage message and to see what it uses and what uses it.

<details>
<summary>Conventions in brief</summary>

All of them, with the effective actions and the units, are in the guide
[Conventions](https://n4sd4q.github.io/FunctionalDiagrams/guides/conventions.html).

* `IntegralOver[f, {x, y, ...}]` is the integral (or sum) over the labels `x, y, ...`, which stand for position, time,
  spin and any other index; `DeltaFunction[x, y]` is the delta function. Labels are symbols.
* Grassmann-odd factors are multiplied with `**`; `FunctionalDerivative[F, s1, ..., sn]` is the left derivative
  δ/δs1 … δ/δsn F, the rightmost acting first.
* Results are in canonical form: the integration variables are renamed `z1, z2, ...`, so that equal diagrams are
  recognized and `SimplifyDiagrams[a - b]` is 0 exactly when `a` and `b` are equal.
* Fermions: `G0 = -<psi psibar>`, the free generating functional is `Exp[-IntegralOver[G0[x, y] etabar[x] ** eta[y], {x, y}]]`,
  `psi` ↔ δ/δ`etabar`, `psibar` ↔ −δ/δ`eta`; `G[x, y]` is drawn as an arrow from `y` to `x`. The interaction is
  `1/2 ∫ V(x, y) psibar(x) psibar(y) psi(y) psi(x)`.

</details>

## Checks

The same object is computed in independent ways, and the two results are subtracted order by order: the irreducible vertex, for
example, as the second derivative of Φ[*G*] and as the part of the full vertex that is irreducible in the particle–hole channel. The
Dyson, Bethe–Salpeter, parquet, Schwinger–Dyson and Hedin equations, the linked-cluster theorem and the Ward identity are verified to
third order in the interaction, for fermions with a two-body interaction and for φ⁴ theory; the showcase gives the details. The Matsubara
sums are compared with a direct summation over the frequencies and with the cutting rules, the loop integrals with a numerical
integration in non-integer dimension, and both with textbook results. The code printed in the showcase, in the guides and on this page
gives what is shown after it; the test suite (`Tests/RunTests.wl`, 893 tests) passes.

## Related software

FunctionalDiagrams comes before the numerical codes of many-body theory: it derives the diagrams and the equations, with their signs
and factors. For the Matsubara sums of diagrams of high order there is algorithmic Matsubara integration
([AMI](https://arxiv.org/abs/1808.05188)), and for numbers the *GW*, DMFT, parquet and diagrammatic Monte Carlo codes.
[DoFun](https://github.com/markusqh/DoFun) and [QMeS-Derivation](https://github.com/QMeS-toolbox/QMeS-Derivation) derive
Dyson–Schwinger and functional renormalisation group equations, the first from an action, the second from a master equation, also by
functional derivatives. Those are equations for the full propagators and vertices; here the functional is expanded in diagrams, which can be
differentiated again, from Φ to Σ to Γ⁰, and subtracted from one another, so that an equation is tested order by order. For the processes of particle physics [FeynArts](https://feynarts.de) and QGRAF
([Nogueira 1993](https://doi.org/10.1006/jcph.1993.1074)) generate the diagrams, and [FeynCalc](https://feyncalc.github.io) does their
Dirac and colour algebra and reduces the loop integrals: this package does not go beyond one loop in QED, and leaves the colour
factors and the integrals of QCD symbolic. Its evaluation tools
are much more limited than FeynCalc's, and for real loop calculations the two are better used together.

## Questions and problems

Start with the [FAQ](https://n4sd4q.github.io/FunctionalDiagrams/guides/faq.html). Problems, questions and suggestions
are welcome as [issues](https://github.com/n4sd4q/FunctionalDiagrams/issues/new/choose);
[`CONTRIBUTING.md`](CONTRIBUTING.md) says what helps.

## Citing

If you use FunctionalDiagrams in published work, please cite it as described in [`CITATION.cff`](CITATION.cff)
(GitHub shows a *Cite this repository* button), for example

```bibtex
@software{Africani_FunctionalDiagrams,
  author = {Africani, Nazzareno},
  title  = {{FunctionalDiagrams}: functional derivatives and {Feynman}
            diagrams in {Mathematica}},
  year   = {2026},
  url    = {https://github.com/n4sd4q/FunctionalDiagrams}
}
```

## License

Released under the [GNU General Public License, version 3 or later](LICENSE), with two additional terms
([`NOTICE`](NOTICE)): the attribution to the author must be kept, and modified versions must say that they are modified,
by whom and when. Author: Nazzareno Africani (SISSA).

## Star history

<p align="center"><a href="https://star-history.com/#n4sd4q/FunctionalDiagrams&amp;Date"><img
src="https://api.star-history.com/svg?repos=n4sd4q/functionaldiagrams&amp;type=Date" width="400" alt="Star history
of FunctionalDiagrams: the number of stars of the repository over time"></a></p>
