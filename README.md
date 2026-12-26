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
  <a href="Tests/RunTests.out"><img src="https://img.shields.io/badge/tests-917%20passed-2E7D32" alt="917 tests passed"></a>
  <a href="https://github.com/n4sd4q/FunctionalDiagrams/actions/workflows/consistency.yml"><img src="https://github.com/n4sd4q/FunctionalDiagrams/actions/workflows/consistency.yml/badge.svg" alt="consistency check"></a>
  <img src="https://img.shields.io/badge/license-GPL--3.0--or--later-18587E" alt="GNU GPL v3 or later">
</p>

<p align="center">
  <a href="#installation"><b>Installation</b></a>&nbsp;·
  <a href="https://n4sd4q.github.io/FunctionalDiagrams/"><b>Website</b></a>&nbsp;·
  <a href="https://n4sd4q.github.io/FunctionalDiagrams/guides/"><b>Guides</b></a>&nbsp;·
  <a href="https://n4sd4q.github.io/FunctionalDiagrams/manual/"><b>Manual</b></a>&nbsp;·
  <a href="https://n4sd4q.github.io/FunctionalDiagrams/guides/functions.html"><b>Functions</b></a>&nbsp;·
  <a href="https://n4sd4q.github.io/FunctionalDiagrams/Showcase/FunctionalDiagrams_Showcase.pdf"><b>Showcase</b></a>&nbsp;·
  <a href="Examples.wl"><b>Guided&nbsp;tour</b></a>
</p>

FunctionalDiagrams is a Mathematica package that derives Feynman diagrams from a generating functional and an interaction, by functional derivatives with respect to the
sources and the propagators: the fermion signs and the symmetry factors come from the algebra and not from counting rules. It is meant for many-body physics: the
Luttinger–Ward functional Φ[*G*], the self-energy Σ = δΦ/δ*G* and the irreducible vertex Γ⁰ = δΣ/δ*G*, the equations for two particles, screening, phonons, superconductivity,
disorder. The fields can be fermionic or bosonic, of one or more species, the interaction is a polynomial in them, and the expansion goes to the order one asks for, as long as the
number of diagrams, which grows factorially, allows it.

A diagram is an expression, with symbols for its labels: it can be differentiated again, sorted into classes and by channel, evaluated in the simplest cases,
and drawn, in a notebook or as TikZ. A label stands for position, time, spin and any other index (also the branch of the Keldysh contour), so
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
| [Guides](https://n4sd4q.github.io/FunctionalDiagrams/guides/) | one subject each: declaring a theory, reading the weights, exact equations, evaluation, disorder, other theories (Bose gas, magnons, anharmonic phonons, flow equations), pictures, the conventions; a FAQ |
| [Manual](https://n4sd4q.github.io/FunctionalDiagrams/manual/) | every function, option and convention, with examples; also in one file, a [PDF](https://n4sd4q.github.io/FunctionalDiagrams/Documentation/FunctionalDiagrams_Manual.pdf) |
| [Functions](https://n4sd4q.github.io/FunctionalDiagrams/guides/functions.html) | the list of the functions, by task, with a search; their [map](https://n4sd4q.github.io/FunctionalDiagrams/Documentation/function_map.html) by role in a calculation |
| [Showcase](https://n4sd4q.github.io/FunctionalDiagrams/Showcase/FunctionalDiagrams_Showcase.pdf) | a PDF of 107 pages, with its [chapters](https://n4sd4q.github.io/FunctionalDiagrams/guides/showcase.html): many-body theory step by step, from Wick's theorem to the parquet and Hedin equations, with superconductivity, phonons and disorder; φ⁴ theory and QED in the second part |
| [Website](https://n4sd4q.github.io/FunctionalDiagrams/) | the package on one page, with more examples |
| [Changelog](CHANGELOG.md) | what changed in each version |

## What it does

- **Perturbation theory.** Correlation functions, *Z* and log *Z* to a given order, and the classes of diagrams: connected, one- and two-particle irreducible,
  skeleton, reducible in a channel.
- **Functionals of the propagators.** Φ[*G*] and its derivatives, Σ and Γ⁰; Φ[*G*, *W*], whose first diagram is the *GW* approximation, and Φ[*G*, *D*] for electrons
  and phonons; with the Nambu propagator as the variable, the gap and the particle–particle kernel; Potthoff's self-energy functional.
- **Exact equations.** Dyson, Bethe–Salpeter, parquet, Schwinger–Dyson and Hedin's equations, drawn with blobs and compared order by order with perturbation theory.
- **Response functions.** The density response with its vertex corrections, conserving approximations, the Ward identity.
- **Matsubara sums.** In closed form, with the analytic continuation and the imaginary part; the integrals over the momenta are left. On a small cluster or a grid of times, each diagram is written as an Einstein sum, a contraction of arrays, ready to be evaluated.
- **Pictures and formulas.** Diagrams in the style of many-body papers, in a notebook or as TikZ, and formulas as LaTeX.
- **Other theories.** A theory is declared by its fields, its propagators and its vertices: real and complex bosons, fermions, phonons, disorder. The second part of the
  showcase treats φ⁴ theory to two loops, QED at one loop and the diagrams of QCD.

The functions that do this are listed by task in [Functions](https://n4sd4q.github.io/FunctionalDiagrams/guides/functions.html).

**Scope.** The package derives sums of diagrams as symbolic expressions; it is not a program for the numerical evaluation of Feynman integrals. What limits the order is the number of
diagrams ([how far to go](https://n4sd4q.github.io/FunctionalDiagrams/guides/faq.html#how-high-an-order-can-i-compute)). The sums over the frequencies are done for electron
lines with one pole, 1/(*i*ω − ξ), with interaction and phonon lines that may depend on the momentum and on the frequency they carry, and the integrals over the momenta are left; diagrams with anomalous lines are derived and drawn but not evaluated. Loop integrals
are done when they reduce to nested one-loop ones, in dimensional regularisation, and in QED at one loop. The pictures follow rules made for many-body diagrams; other diagrams get a
general layout, readable but not always as in a textbook.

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

*G* is the dressed propagator, and Γ⁰ is irreducible in the particle–hole channel: it is the kernel of the Bethe–Salpeter equation (often written Γ<sub>ph</sub>; the superscript does not mean bare). The pictures are those of `DiagramPlot`, one row per
order. A wavy line [stands for −*V*](https://n4sd4q.github.io/FunctionalDiagrams/guides/reading-the-weights.html), so that the number in front of a picture times the values of its lines is the term.

**Higher orders.** The third argument of `LuttingerWardFunctional` is the order, 3 for all the orders up to the third, `{3}` for the third alone. Φ, Σ and Γ⁰ have there 6, 10 and 50 diagrams:

```mathematica
Phi3 = LuttingerWardFunctional[Z0, interaction, {3}, G0 -> G];
Sigma3 = FunctionalDerivative[Phi3, G[y, x]];
Gamma3 = FunctionalDerivative[Sigma3, G[x4, x3]] /. {x -> x1, y -> x2};
DiagramPlot[Phi3]
DiagramPlot[Sigma3, {x, y}, "VertexLabels" -> None]
DiagramPlot[Gamma3, {x1, x2, x3, x4}, "VertexLabels" -> None]
```

<img src="Documentation/readme_1.svg" width="880" alt="All the diagrams of third order: the six of the Luttinger–Ward functional Phi, the ten of the self-energy
Sigma and the fifty of the irreducible vertex Gamma0">

At fourth order there are 20, 82 and 574.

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


**More examples**, with their complete inputs, are on the website: [second-order self-energy](https://n4sd4q.github.io/FunctionalDiagrams/#second-order-self-energy), [the random-phase approximation and the plasmon](https://n4sd4q.github.io/FunctionalDiagrams/#random-phase-approximation), [*GW* and its vertex corrections](https://n4sd4q.github.io/FunctionalDiagrams/#gw-and-its-vertex-corrections), [from *GW* to the Bethe–Salpeter equation](https://n4sd4q.github.io/FunctionalDiagrams/#from-gw-to-the-bethe-salpeter-equation), [electrons and phonons](https://n4sd4q.github.io/FunctionalDiagrams/#electrons-and-phonons), [density and magnetic channels of the Hubbard model](https://n4sd4q.github.io/FunctionalDiagrams/#density-and-magnetic-channels-of-the-hubbard-model), [pairing from a repulsion](https://n4sd4q.github.io/FunctionalDiagrams/#pairing-from-a-repulsion), [channels of the vertex](https://n4sd4q.github.io/FunctionalDiagrams/#channels-of-the-vertex) and [diffuson and Cooperon](https://n4sd4q.github.io/FunctionalDiagrams/#diffuson-and-cooperon).

<details>
<summary>More pictures: exact equations, screening, superconductivity, disorder</summary>

Drawn by the package; the [showcase](https://n4sd4q.github.io/FunctionalDiagrams/Showcase/FunctionalDiagrams_Showcase.pdf) derives each of them.

**Exact equations.** Dyson, Bethe–Salpeter, the vertex Λ of the density and the parquet decomposition of the full vertex *F*,
drawn with blobs and checked order by order.

<img src="Documentation/readme_4.svg" width="496" alt="Exact equations of many-body theory drawn by the package: the Dyson
equation, the Bethe–Salpeter equation, the equation of the vertex of the density and the parquet decomposition of the full
vertex">

**Screening.** Hedin's equations, and the functional Φ[*G*, *W*] of the dressed lines with its derivatives: the *GW*
approximation and its vertex corrections.

<img src="Documentation/readme_5.svg" width="496" alt="Hedin's equations for Sigma, W, P and the vertex, and the functional
Phi[G, W] with its derivatives, the GW self-energy and the polarisation">

**Superconductivity.** Φ as a functional of the normal and of the anomalous propagators (two arrows), the Gor'kov equations,
Hartree–Fock and the BCS gap Δ.

<img src="Documentation/readme_6.svg" width="496" alt="Superconductivity with the Nambu propagator: the first order of Phi in the
normal and anomalous propagators, the Gor'kov equations, the Hartree–Fock self-energy and the BCS gap">

**Disorder.** The Green function averaged over a random potential, and the functional of the averaged propagator: the
self-consistent Born approximation and the first crossed diagram.

<img src="Documentation/readme_7.svg" width="496" alt="Electrons in a random potential: the averaged Green function to second order
in the correlator of the disorder, drawn as a dashed line with a cross, the functional Phi of the averaged propagator, and the
self-energy, the Born diagram and the crossed one">

</details>

<details>
<summary>Conventions in brief</summary>

All of them, with the effective actions and the units, are in the guide
[Conventions](https://n4sd4q.github.io/FunctionalDiagrams/guides/conventions.html).

* `IntegralOver[f, {x, y, ...}]` is the integral (or sum) over the labels `x, y, ...`, which stand for position, time,
  spin and any other index; `DeltaFunction[x, y]` is the delta function. Labels are symbols.
* Grassmann-odd factors are multiplied with `**`; `FunctionalDerivative[F, s1, ..., sn]` is the left derivative
  δ/δs1 … δ/δsn F, the rightmost acting first.
* Results are in canonical form: the integration variables are renamed `z1, z2, ...`, so that equal diagrams are
  recognised and `SimplifyDiagrams[a - b]` is 0 exactly when `a` and `b` are equal.
* Fermions: `G0 = -<psi psibar>`, the free generating functional is `Exp[-IntegralOver[G0[x, y] etabar[x] ** eta[y], {x, y}]]`,
  `psi` ↔ δ/δ`etabar`, `psibar` ↔ −δ/δ`eta`; `G[x, y]` is drawn as an arrow from `y` to `x`. The interaction is
  `1/2 ∫ V(x, y) psibar(x) psibar(y) psi(y) psi(x)`.

</details>

## Checks

The same object is computed in independent ways, and the two results are subtracted order by order: the irreducible vertex, for
example, as the second derivative of Φ[*G*] and as the part of the full vertex that is irreducible in the particle–hole channel. The
Dyson, Bethe–Salpeter, parquet, Schwinger–Dyson and Hedin equations, the linked-cluster theorem and the Ward identity are verified to
third order in the interaction for fermions with a two-body interaction (Hedin's equation for *P* to second), and for φ⁴ theory all but
Hedin's equations and the Ward identity; the showcase gives the details. The Matsubara
sums are compared with a direct summation over the frequencies and with the cutting rules, the loop integrals with a numerical
integration in non-integer dimension, and both with textbook results; the density response to second order in *U*, from the forty-five
diagrams of its proper part and their frequency sums, with the exact diagonalisation of the Hubbard model on two sites. To fifth order the self-energy has as many diagrams as
their enumeration requires ([Kugler, 2018](https://doi.org/10.1103/PhysRevE.98.023303)). The code printed in the showcase, in the guides and on
this page gives what is shown after it; the test suite (`Tests/RunTests.wl`, 922 tests) passes.

## Related software

FunctionalDiagrams comes before the numerical codes of many-body theory: it derives the diagrams and the equations, with their signs
and factors. For the Matsubara sums of diagrams of high order there is algorithmic Matsubara integration
([AMI](https://arxiv.org/abs/1808.05188)), and for numbers the *GW*, DMFT, parquet and diagrammatic Monte Carlo codes.
[DoFun](https://github.com/markusqh/DoFun) and [QMeS-Derivation](https://github.com/QMeS-toolbox/QMeS-Derivation) derive
Dyson–Schwinger and functional renormalisation group equations, the first from an action, the second from a master equation, also by
functional derivatives. Those are equations for the full propagators and vertices; here the functional is expanded in diagrams, which can be
differentiated again, from Φ to Σ to Γ⁰. For the processes of particle physics [FeynArts](https://feynarts.de) and QGRAF
([Nogueira 1993](https://doi.org/10.1006/jcph.1993.1074)) generate the diagrams, and [FeynCalc](https://feyncalc.github.io) does their
Dirac and colour algebra and reduces the loop integrals: this package does not go beyond one loop in QED, and leaves the colour
factors and the integrals of QCD symbolic. Its evaluation tools
are much more limited than FeynCalc's, and for real loop calculations the two are better used together.

## Questions and problems

Start with the [FAQ](https://n4sd4q.github.io/FunctionalDiagrams/guides/faq.html). Problems, questions and suggestions
are welcome as [issues](https://github.com/n4sd4q/FunctionalDiagrams/issues/new/choose);
[`CONTRIBUTING.md`](CONTRIBUTING.md) says what helps.

## Citing

If you use FunctionalDiagrams in published work, please cite it as described in [`CITATION.cff`](CITATION.cff). The BibTeX entry is on the
[website](https://n4sd4q.github.io/FunctionalDiagrams/#how-to-cite).

## License

Released under the [GNU General Public License, version 3 or later](LICENSE), with two additional terms
([`NOTICE`](NOTICE)): the attribution to the author must be kept, and modified versions must say that they are modified,
by whom and when. Author: Nazzareno Africani (SISSA).
