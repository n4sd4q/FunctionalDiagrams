The diagrams of the package are functions of labels. Two families of evaluations turn them into formulas: in momentum
and Matsubara frequency at finite temperature, and loop integrals in dimensional regularisation at zero temperature.
Both route the momenta through the lines; for general loop calculations, pass the integrands to a program made for
them.

## Matsubara sums

The electron gas, and its self-energy at first order:

```mathematica
Needs["FunctionalDiagrams`"]
DeclareGrassmannSource[eta, etabar];
DeclareField[psi, etabar]; DeclareField[psibar, eta, -1];
Z0 = Exp[-IntegralOver[G0[x, y] etabar[x] ** eta[y], {x, y}]];
DeclareSymmetric[V]; DeclareInteractionLine[V]; DeclareDirectedPropagator[G0];
interaction =
  1/2 IntegralOver[V[x, y] psibar[x] ** psibar[y] ** psi[y] ** psi[x], {x, y}];
green = -PerturbativeCorrelationFunction[Z0, {psi[x], psibar[y]}, interaction, {1}];
sigma = AmputateExternalLegs[green, {x, y}, {G0}];
```

The rules say what each line is: `G0` a fermion line with the dispersion ξ, G₀(k, iω) = 1/(iω − ξ_k), and `V` an
instantaneous interaction v(q). The external momentum and frequency enter at `y` and leave at `x`:

```mathematica
rules = {G0 -> {"Fermion", xi}, V -> {"Instantaneous", v}};
DeclareMatsubaraFrequency[w, "Fermion"];
EvaluateMatsubara[sigma, {y -> {k, I w}, x -> {-k, -I w}}, rules,
  "SpinDegeneracy" -> 2, "LoopMomenta" -> {p}]
```

```text
-MomentumSum[FermiFunction[xi[p]] v[k - p], {p}] + 2 MomentumSum[FermiFunction[xi[p]], {p}] v[0]
```

The names in `"LoopMomenta"` must be symbols without a value. The result is the Fock term, and the Hartree term with the factor 2 of the spin of its closed loop: the frequency sums are done (by
residues), the momentum integrals stay as `MomentumSum[f, {p}]`, the integral $\int d^dp/(2\pi)^d$ of $f$ (on a lattice, its average over the Brillouin zone). The density correlation function at zero order is the bubble:

```mathematica
DeclareMatsubaraFrequency[nu, "Boson"];
bubble = ConnectedCorrelationFunction[Z0, {psibar[a], psi[a], psibar[b], psi[b]},
   interaction, {0}];
EvaluateMatsubara[bubble, {b -> {q, I nu}, a -> {-q, -I nu}}, rules,
  "SpinDegeneracy" -> 2, "LoopMomenta" -> {p}]
```

```text
               FermiFunction[xi[p]] - FermiFunction[xi[p + q]]
-2 MomentumSum[-----------------------------------------------, {p}]
                          I nu + xi[p] - xi[p + q]
```

This is **minus** the Lindhard function *P* of the textbooks, the response of the density to a potential: the package's ⟨ρρ⟩_c has the sign of a correlation
function ([Conventions](Conventions.md#matsubara-frequencies)). `AnalyticContinuation`, `RetardedImaginaryPart` and
`ZeroTemperatureLimit` continue the result to real frequency and take its limits; `CheckCuttingRules` compares the
imaginary part with the cutting rules at finite temperature. The manual, section *Evaluation: Matsubara sums*, has the
second-order self-energy, phonons, and the grand potential of the 2PI effective action.

### The random-phase approximation

At first order the correlation of the densities has six diagrams. In one of them, two bubbles joined by `V`, a cut of the
interaction line separates `a` from `b`; `IrreducibleDiagrams` keeps the other five:

```mathematica
first = ConnectedCorrelationFunction[Z0, {psibar[a], psi[a], psibar[b], psi[b]},
   interaction, {1}];
chain = SimplifyDiagrams[first - IrreducibleDiagrams[first, {{a}, {b}}, 1, {V}]];
DiagramPlot[chain, {a, b}]
```

![Two bubbles between the points a and b, joined by an interaction line](images/evaluating_rpa.svg)

Evaluated, it is the product of two bubbles and of −v(q):

```mathematica
EvaluateMatsubara[chain, {b -> {q, I nu}, a -> {-q, -I nu}}, rules,
  "SpinDegeneracy" -> 2, "LoopMomenta" -> {p, k}]
```

```text
               (-FermiFunction[xi[k]] + FermiFunction[xi[k - q]]) (FermiFunction[xi[p]] - FermiFunction[xi[p + q]])
-4 MomentumSum[----------------------------------------------------------------------------------------------------, {p, k}] v[q]
                                      (I nu - xi[k] + xi[k - q]) (I nu + xi[p] - xi[p + q])
```

With *P* for minus the bubble, the response is $P+Pv_qP+\cdots$. The chains of all orders are the geometric
series of the random-phase approximation, $\chi=P/(1-v_qP)$, and $\varepsilon=1-v_qP$ is the dielectric
function. In three dimensions at zero temperature, with the momenta in units of $k_F$, the energies in units of the Fermi
energy and *P* in units of the density of states, what is left of the sum over p is an integral over its component along q:

```mathematica
primitive[s_] = Integrate[(1 - s^2) (1/(z - q^2 - 2 q s) - 1/(z + q^2 - 2 q s)), s];
lindhard[q_, z_] = (primitive[1] - primitive[-1])/2;
loss[q_, omega_, rs_] := -Im[1/(1 - 4 rs/(Pi (9 Pi/4)^(1/3))/q^2 lindhard[q, omega + 0.03 I])];
```

The loss function −Im 1/ε, here for $r_s=3$, shows the particle–hole continuum and, above it, the plasmon:

![Loss function in the plane of momentum and energy: a bright line, the plasmon, above the particle-hole continuum, which it meets near the Fermi momentum](images/plasmon.svg)

### Beyond the bubble

The formula $\chi=P/(1-v_qP)$ is exact when *P* is the whole proper part of the response, the diagrams in which no cut of one interaction line separates `a` from `b`. The random-phase approximation keeps
its first term, the bubble; at $\nu=0$ and small q this is minus the density of states at the Fermi level, and $\varepsilon=1+k_{\rm TF}^2/q^2$ is the screening of Thomas and Fermi. The next
orders have the self-energies on the lines of the bubble and the vertex corrections:

```mathematica
proper[n_] := IrreducibleDiagrams[
   -ConnectedCorrelationFunction[Z0, {psibar[a], psi[a], psibar[b], psi[b]},
     interaction, {n}], {{a}, {b}}, 1, {V}];
Table[Length[DiagramTerms[proper[n]]], {n, 0, 2}]
```

```text
{1, 5, 39}
```

For an instantaneous interaction the sums over the frequencies are done at these orders too, by the same call. At first order the vertex correction is the only diagram without a self-energy:

```mathematica
vertex = EvaluateMatsubara[SkeletonDiagrams[proper[1], {a, b}, {G0}],
   {b -> {q, I nu}, a -> {-q, -I nu}}, rules,
   "SpinDegeneracy" -> 2, "LoopMomenta" -> {p, k}];
vertex /. MomentumSum[f_, loops_] :> MomentumSum[Factor[f], loops]
```

```text
               (FermiFunction[xi[p]] - FermiFunction[xi[p - q]]) (FermiFunction[xi[k]] - FermiFunction[xi[k + q]]) v[k - p + q]
-2 MomentumSum[----------------------------------------------------------------------------------------------------------------, {p, k}]
                                          (nu + I xi[p] - I xi[p - q]) (nu - I xi[k] + I xi[k + q])
```

The particle and the hole created at one vertex of the density interact once before they meet again at the other. All the 39 diagrams of the second order come out in the same way; in four of them, the
bubble with a skeleton self-energy of second order, direct or exchange, on one of its lines, the occupation factors have the Bose function of a particle–hole pair. What the bubble $P_0$ leaves out is often written as a local-field factor $G(q,\nu)$, defined by $1/P=1/P_0+v_qG$.

### Exchange in the electron gas

In the electron gas the background cancels the two Hartree terms among the five diagrams of first order. The other three, the Fock self-energy on each line and the vertex correction, add up at $T=0$, $\nu=0$ and
fixed density to one expression. With $f_p=n_p-n_{p+q}$ and $D_p=\xi_p-\xi_{p+q}$,

$P_1(q)=\sum_{p,k}f_p\,f_k\,v_{p-k}(1/D_p-1/D_k)^2.$

The sums are over the momenta, and both directions of the spin are counted. The square removes the singularity of the Coulomb interaction at *p* = *k*. The local-field factor of first order, $G=-P_1/(v_qP_0^2)$, is a function of $q/k_{\rm F}$ alone, the same at every density
([Engel and Vosko, 1990](https://doi.org/10.1103/PhysRevB.42.4940); [Qian, 2015](https://arxiv.org/abs/1506.08342), writes $P_1$ as one integral). At small *q* it is $q^2/4k_{\rm F}^2$, the correction of the
exchange to the compressibility, $\kappa_0/\kappa=1-\alpha r_s/\pi$ with $\alpha=(4/9\pi)^{1/3}$; at large *q* it tends to 1/3. The dielectric function is then $\varepsilon=1-v_qP_0/(1+v_qGP_0)$, and $1/\varepsilon$
is the fraction of a static potential that is left after screening:

![Three panels against the momentum. The local-field factor of first order follows the Monte Carlo one up to the Fermi momentum, has a sharp peak just below twice the Fermi momentum and falls to one third. The inverse dielectric function at two densities: the first order lies below the random-phase approximation, and on the Monte Carlo curve up to about the Fermi momentum](images/evaluating_local_field.svg)

The dashed lines have the *G* of quantum Monte Carlo ([Moroni, Ceperley and Senatore, 1995](https://doi.org/10.1103/PhysRevLett.75.689), in the fit of [Corradini et al., 1998](https://doi.org/10.1103/PhysRevB.57.14569)).
Up to about $k_{\rm F}$ the exchange is nearly all that the random-phase approximation lacks: electrons of the same spin avoid each other, and the gas screens a static charge better. Just below $2k_{\rm F}$
the first order has a sharp peak that the Monte Carlo data do not show. It matters more as the density decreases, and near $r_s=5$ it makes $\varepsilon$ diverge at a finite *q*: the first order is a theory of the screening at small $r_s$.

### The Stoner criterion

In the Hubbard model the kernel of the magnetic channel is −*U* at first order: the derivative of the self-energy with respect to the propagator of the same spin, minus that with respect to the other one.
`BetheSalpeterLadder` joins two kernels by a pair of propagators, which carries the momentum q and the frequency ν:

```mathematica
DeclareGrassmannSource[etaUp, etabarUp, etaDn, etabarDn];
DeclareField[up, etabarUp]; DeclareField[upbar, etaUp, -1];
DeclareField[dn, etabarDn]; DeclareField[dnbar, etaDn, -1];
DeclareDirectedPropagator[Gup, Gdn, G]; DeclareCoupling[U];
Zspin = Exp[-IntegralOver[Gup[x, y] etabarUp[x] ** etaUp[y] +
     Gdn[x, y] etabarDn[x] ** etaDn[y], {x, y}]];
hubbard = U IntegralOver[upbar[z] ** up[z] ** dnbar[z] ** dn[z], {z}];
SigmaUp = FunctionalDerivative[
   LuttingerWardFunctional[Zspin, hubbard, 1, {Gup -> Gup, Gdn -> Gdn}], Gup[x2, x1]];
GammaM = FunctionalDerivative[SigmaUp, Gup[x4, x3]] - FunctionalDerivative[SigmaUp, Gdn[x4, x3]];
rung = BetheSalpeterLadder[GammaM, GammaM, {x1, x2, x3, x4}, "ParticleHole", G];
DeclareMatsubaraFrequency[{w1, w2}, "Fermion"];
pair = {x2 -> {k, I w1}, x1 -> {-k - q, -I w1 - I nu},
   x4 -> {kp + q, I w2 + I nu}, x3 -> {-kp, -I w2}};
EvaluateMatsubara[rung, pair, {G -> {"Fermion", xi}}, "LoopMomenta" -> {p}]
```

```text
 2             FermiFunction[xi[p]] - FermiFunction[xi[p + q]]
U  MomentumSum[-----------------------------------------------, {p}]
                          I nu + xi[p] - xi[p + q]
```

It is $-U^2\chi_0(q,i\nu)$, with $\chi_0=\sum_p(n_p-n_{p+q})/(\xi_{p+q}-\xi_p-i\nu)$ the susceptibility of the free electrons for one spin. The ladder is again a geometric series, and the susceptibility of the
spin is enhanced, $\chi_0/(1-U\chi_0)$: it diverges where $U\chi_0(q,0)=1$, the criterion of Stoner. Close to that point its spectrum gathers at low frequency, in overdamped fluctuations of the spin, the paramagnons
([Doniach and Engelsberg, 1966](https://doi.org/10.1103/PhysRevLett.17.750)).

## Dimensional regularisation

φ⁴ theory with a mass m, and its self-energy at first order, the tadpole:

```mathematica
DeclareSource[J]; DeclareField[phi, J]; DeclareSymmetric[D0];
Zb = Exp[1/2 IntegralOver[J[x] D0[x, y] J[y], {x, y}]];
phi4 = lambda/24 IntegralOver[phi[z]^4, {z}];
propagator = PerturbativeCorrelationFunction[Zb, {phi[a], phi[b]}, phi4, {1}];
tadpole = AmputateExternalLegs[propagator, {a, b}, {D0}]
```

```text
  1
-(-) (lambda D0[a, a] DeltaFunction[a, b])
  2
```

`DiagramLoopIntegral` writes it in momentum space, with the line `D0` a scalar propagator 1/(q² + m²), and
`IntegrateLoops` does the loop integral in d = 4 − 2ε:

```mathematica
loop = DiagramLoopIntegral[tadpole, {a -> p, b -> -p}, {D0 -> {"Scalar", m}},
  "LoopMomenta" -> {k}]
```

```text
  1
-(-) (lambda LoopIntegral[ScalarPropagator[k, m], {k}])
  2
```

```mathematica
EpsilonExpand[IntegrateLoops[loop, eps], eps, 0]
```

```text
                                                 2
                                 2              m
                         lambda m  Log[---------------------]
        2           2                                      2
lambda m    lambda m                   RenormalizationScale
--------- + ---------- - ------------------------------------
      2              2                       2
 32 Pi      32 eps Pi                   32 Pi
```

Every loop carries the MS-bar measure μ^(2ε) (e^γE/4π)^ε ∫d^dk/(2π)^d (`RenormalizationScale` is μ), so no γE or ln 4π
appears, and the pole is the MS-bar counterterm (`PolePart`). The manual, section *Evaluation: dimensional
regularization*, goes on to two loops, the infrared rearrangement and the β function of φ⁴ theory; section *Evaluation:
QED at one loop* does the Dirac algebra, the one-loop integrals with Feynman parameters, and the self-energy, vacuum
polarisation and vertex of QED.
