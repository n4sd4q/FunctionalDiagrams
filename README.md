<img src="Logo/FunctionalDiagrams_logo.svg" align="right" width="88" alt="FunctionalDiagrams logo: the exchange vacuum diagram, a fermion loop crossed by a wavy interaction line">

# FunctionalDiagrams

Feynman diagrams from functional derivatives: perturbation theory, effective actions and many-body physics, in Mathematica.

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

Every diagram, sign and symmetry factor comes from a functional derivative. The pictures are those of `DiagramPlot`, one row per
order; a wavy line [stands for −*V*](https://github.com/n4sd4q/FunctionalDiagrams/wiki/Reading-the-Weights), so that the number in
front of a picture times the values of its lines is the term.

FunctionalDiagrams derives Feynman diagrams the way one does on paper: from a generating functional and an interaction, by
functional derivatives with respect to the sources and the propagators. The diagrams are expressions, with labels as symbols:
they can be compared up to relabelling, sorted into classes, differentiated again, checked against exact equations, evaluated in
a few common cases, and drawn in Mathematica or exported as TikZ. A label stands for position, time and any other index (also the
branch of the Keldysh contour), so that the same diagrams serve at zero and at finite temperature.

The [website](https://n4sd4q.github.io/FunctionalDiagrams/) shows the package on one page. The
[showcase](https://n4sd4q.github.io/FunctionalDiagrams/Showcase/FunctionalDiagrams_Showcase.pdf) goes through the physics and the
[manual](https://n4sd4q.github.io/FunctionalDiagrams/Documentation/FunctionalDiagrams_Manual.pdf) describes every function (both
PDF); the [guided tour](Examples.wl) is a notebook, the [wiki](https://github.com/n4sd4q/FunctionalDiagrams/wiki) has the recipes
and the conventions, and one line [installs it](#installation).

<a href="https://n4sd4q.github.io/FunctionalDiagrams/Media/demo.mp4"><img src="Media/demo_preview.webp" width="760" alt="Preview of the
demo video: the Luttinger–Ward functional and its derivatives Σ and Γ⁰, the Green function to second order, the self-energy
of a local interaction in closed form, the anomalous magnetic moment of the electron"></a>

## What it does

- Perturbation theory: Wick's theorem, *Z* and log *Z* order by order, and the classes of diagrams: connected, one- and
  two-particle irreducible, skeleton, reducible in a channel.
- Effective actions: the 1PI and 2PI actions, Φ[*G*] and its derivatives, with superfields for pairing.
- Exact equations: Dyson, Bethe–Salpeter, parquet, Schwinger–Dyson and Hedin's equations, drawn with blobs or checked order by
  order against perturbation theory.
- Evaluation: Matsubara sums, loop integrals in dimensional regularization, one-loop QED.
- Pictures: diagrams drawn as in many-body papers, in a notebook or as TikZ, and formulas as LaTeX.

The theories are written in condensed notation, so the same functions serve real and complex bosons, fermions, phonons,
disorder and QCD (quarks, gluons, ghosts).

<details>
<summary>Everything it does, with the names of the functions</summary>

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
- superfields: the Nambu propagator of (ψ, ψ̄), anomalous parts included, as the variable of the 2PI functional, which
  gives the kernels of all three channels, is exact at finite means and yields Hartree–Fock–Bogoliubov and the BCS gap
  equation at first order (`"Statistics" -> "Superfield"`, `SuperfieldComponents`)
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
integrals that reduce to nested one-loop ones in dimensional regularization, and one-loop QED. The number of diagrams
grows factorially with the order: for fermions with a two-body interaction the Green function has 706 at fourth order and
8162 at fifth ([how far to go](https://github.com/n4sd4q/FunctionalDiagrams/wiki/FAQ#how-high-an-order-can-i-compute)). The pictures
follow rules made for many-body diagrams and trees of vertex functions; other diagrams get a general layout, readable
but not always as in a textbook.

## A first example

The session of the opening goes on. The Green function to second order has 1, 2 and 10 diagrams; the vacuum bubbles are gone:

```mathematica
DiagramPlot[-PerturbativeCorrelationFunction[Z0, {psi[x], psibar[y]}, interaction, 2], {x, y}]
```

<img src="Documentation/readme_1.svg" width="880" alt="The Green function to second order in the interaction: one, two and ten
diagrams, one row per order">

A diagram can be evaluated. This is the second-order part of Σ for a local repulsion *U* and spin ½, in momentum and Matsubara
frequency, with the frequency sums done and the result written by `ExpressionToLaTeX`:

```mathematica
DeclareMatsubaraFrequency[omega, "Fermion"];
Sigma2 = EvaluateMatsubara[OrderPart[Sigma, V, 2], {y -> {k, I omega}, x -> {-k, -I omega}},
    {G -> {"Fermion", xi}, V -> {"Instantaneous", U &}},
    "SpinDegeneracy" -> 2, "LoopMomenta" -> {p, q}];
ExpressionToLaTeX[Sigma2, "Subscripts" -> {xi}]
```

<img src="Documentation/readme_3.svg" width="600" alt="U squared times the sum over p and q of (1 - n(xi p)) n(xi q) (1 - n(xi k-p+q)) +
n(xi p) (1 - n(xi q)) n(xi k-p+q), over i omega - xi p + xi q - xi k-p+q">

Another theory needs its own lines and its own vertex. In QED the vertex correction has one diagram at one loop, and its form
factor *F*₂ at zero momentum transfer is the anomalous magnetic moment of the electron:

```mathematica
DeclareSource[J]; DeclareField[A, J]; DeclareSymmetric[photon]; DeclareLocalVertex[gamma];
ZQED = Exp[1/2 IntegralOver[J[x] photon[x, y] J[y], {x, y}]
    + IntegralOver[electron[x, y] etabar[x] ** eta[y], {x, y}]];
coupling = e IntegralOver[gamma[x, y, z] psibar[x] ** psi[y] A[z], {x, y, z}];
lines = {photon, electron};
vertex = ParticleIrreducibleDiagrams[AmputateExternalLegs[ConnectedCorrelationFunction[ZQED,
    {psi[x], psibar[y], A[z]}, coupling, {3}], {x, y, z}, lines], 1, {x, y, z}, lines];

loop = IntegrateOneLoop[QEDIntegrand[vertex, {y -> p1, z -> p2 - p1, x -> -p2},
    {electron -> {"Fermion", m}, photon -> {"Photon", xi}, gamma -> {"Vertex", -I}},
    "Indices" -> {z -> mu}], eps];
F = VertexFormFactors[DiracSimplify[SpinorChain[{p2, m}, -I/e loop, {p1, m}]]
    /. ScalarProduct[p1, p2] -> m^2 - q2/2, mu, {p1, p2, m}];
ExpandParameterIntegrals[F[[2]] /. q2 -> 0, eps, 0]
```

```text
e^2/(8*Pi^2)
```

This is Schwinger's *α*/2π, the same in every gauge *ξ* of the photon.

The [guided tour](Examples.wl) ([notebook](https://n4sd4q.github.io/FunctionalDiagrams/Examples.nb)) goes on from here in thirteen
short sections, up to QCD. The wiki shows how to
[declare a theory](https://github.com/n4sd4q/FunctionalDiagrams/wiki/Declaring-a-Theory) of your own and
[which function gives](https://github.com/n4sd4q/FunctionalDiagrams/wiki/FAQ#which-function-gives-the-object-i-need) the object you
need; ``?FunctionalDiagrams`*`` lists the functions and `?Name` explains each one.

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

**Pairing.** The Nambu superfield (ψ, ψ̄): Φ in the normal and anomalous propagators (two arrows), the Gor'kov equations,
Hartree–Fock and the BCS gap Δ.

<img src="Documentation/readme_6.svg" width="496" alt="Pairing with the Nambu superfield: the first order of Phi in the
normal and anomalous propagators, the Gor'kov equations, the Hartree–Fock self-energy and the BCS gap">

**Field theory.** φ⁴ theory to two loops in dimensional regularization, one-loop QED up to the anomalous magnetic moment, and
the gluon self-energy of QCD.

<img src="Documentation/readme_7.svg" width="496" alt="Field theory: the second-order self-energy of phi^4 theory in
dimensional regularization with its pole and the two-loop beta function; the one-loop electron self-energy, vacuum
polarization and vertex of QED with delta2, beta(e) and F2(0) = alpha/2pi; the one-loop gluon self-energy of QCD">

## Installation

The package needs Mathematica 12.1 or later. Install the paclet of the latest
[release](https://github.com/n4sd4q/FunctionalDiagrams/releases) once:

```mathematica
PacletInstall["https://github.com/n4sd4q/FunctionalDiagrams/releases/download/v2.6.1/FunctionalDiagrams-2.6.1.paclet"]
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
problems: the wiki's [Installation](https://github.com/n4sd4q/FunctionalDiagrams/wiki/Installation) page.

## Documentation

| Document | Contents |
|---|---|
| [Website](https://n4sd4q.github.io/FunctionalDiagrams/) | the package on one page: examples, what it does, installation, the documents |
| [Showcase](https://n4sd4q.github.io/FunctionalDiagrams/Showcase/FunctionalDiagrams_Showcase.pdf) (PDF) | the physics step by step, for the electron gas and φ⁴ theory |
| [Manual](https://n4sd4q.github.io/FunctionalDiagrams/Documentation/FunctionalDiagrams_Manual.pdf) (PDF) | every function, option and convention |
| [Functions](https://n4sd4q.github.io/FunctionalDiagrams/guides/functions.html) | what each function does, by task and in groups, with an example and a search |
| [Guided tour](Examples.wl) | a notebook to run: in the paclet, or [to download](https://n4sd4q.github.io/FunctionalDiagrams/Examples.nb) |
| [Map of the functions](https://n4sd4q.github.io/FunctionalDiagrams/Documentation/function_map.html) | the public functions by their role in a calculation; select one to read its usage message and to see what it uses |
| [Guides](https://n4sd4q.github.io/FunctionalDiagrams/guides/) | declaring a theory, reading the weights, exact equations, evaluation, pictures, the conventions; a FAQ (also as a [wiki](https://github.com/n4sd4q/FunctionalDiagrams/wiki)) |
| [Changelog](CHANGELOG.md) | what changed in each version |

<details>
<summary>Conventions in brief</summary>

All of them, with the effective actions and the units, are on the wiki's
[Conventions](https://github.com/n4sd4q/FunctionalDiagrams/wiki/Conventions) page.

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

The results are checked against each other, order by order, and the showcase reports every residual: for the electron
gas and φ⁴ theory to third order, the Dyson equation and the linked-cluster theorem, Σ[G] against the skeleton part of
the perturbative Σ, the Ward identity, the Bethe–Salpeter, parquet, Schwinger–Dyson and Hedin equations. The evaluation
is checked against numbers (brute-force frequency sums, the cutting rules, numerical integration in non-integer
dimension) and against textbook results (β functions, the Ising exponents at the Wilson–Fisher fixed point, Z₁ = Z₂,
the anomalous magnetic moment). The code printed in the showcase, in the wiki and on this page is run, and gives what
is shown after it; the test suite (`Tests/RunTests.wl`, 875 tests) passes.

## Related software

[FeynArts](https://feynarts.de) and QGRAF ([Nogueira 1993](https://doi.org/10.1006/jcph.1993.1074)) generate the
Feynman diagrams of a process from the fields and couplings of a model, and [FeynCalc](https://feyncalc.github.io) does
their Dirac and colour algebra and reduces one-loop integrals to scalar ones. [DoFun](https://github.com/markusqh/DoFun)
and [QMeS-Derivation](https://github.com/QMeS-toolbox/QMeS-Derivation) derive Dyson–Schwinger and functional
renormalization group equations, the first from an action, the second from a master equation, also by functional
derivatives. FunctionalDiagrams works order by order with the objects of many-body theory and effective actions:
correlation and vertex functions, Φ[G] and its derivatives, channels and parquet equations, self-consistent
approximations; and it checks its exact equations against the perturbative series. Its evaluation tools are much more
limited than FeynCalc's, so for real loop calculations the two are better used together.

## Questions and problems

Start with the wiki's [FAQ](https://github.com/n4sd4q/FunctionalDiagrams/wiki/FAQ). Problems, questions and suggestions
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
