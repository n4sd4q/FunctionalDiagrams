A theory enters the package through its Gaussian part, one propagator for each field, and an interaction that is a
polynomial in the fields. The table lists problems of this form, each with a first result and where it is derived;
the sections below work out the last four.

| problem | fields | propagators | interaction | first result | where |
|---|---|---|---|---|---|
| electrons with a two-body interaction | ψ, ψ̄ | G₀, directed | ½ ∫ V ψ̄ψ̄ψψ | the Hartree and Fock self-energies, the bubble | [Evaluating diagrams](Evaluating-Diagrams#matsubara-sums) |
| Hubbard model, a field for each spin | ψ↑, ψ̄↑, ψ↓, ψ̄↓ | G↑, G↓ | U ∫ ψ̄↑ψ↑ψ̄↓ψ↓ | the irreducible vertex in the density and magnetic channels | [website](https://n4sd4q.github.io/FunctionalDiagrams/#density-and-magnetic-channels-of-the-hubbard-model) |
| electrons and phonons | ψ, ψ̄, a real φ | G₀, and D₀, symmetric | g ∫ φψ̄ψ | Migdal's self-energy | [Declaring a theory](Declaring-a-Theory), [website](https://n4sd4q.github.io/FunctionalDiagrams/#electrons-and-phonons) |
| static disorder | ψ, ψ̄, a random potential U | G₀, and the correlator W of U | ∫ Uψ̄ψ, closed loops dropped | the Born self-energy and the crossed diagram | [Disorder](Disorder) |
| superconductors | the Nambu field (ψ, ψ̄) | one antisymmetric propagator, with the blocks G, F, F̄ | ½ ∫ V ψ̄ψ̄ψψ | the gap Δ and the pairing vertex | [website](https://n4sd4q.github.io/FunctionalDiagrams/#superconductivity-the-gap-and-the-pairing-vertex) |
| Bose gas with a condensate | a complex φ around the condensate Ψ | G₀, directed | ½ ∫ V ψ̄ψ̄ψψ with ψ = Ψ + φ | Beliaev's self-energies | [below](#the-bose-gas-with-a-condensate) |
| magnons of a ferromagnet | a complex a | G₀, directed | Dyson's, −½ ∑ Jᵢⱼ (āᵢāⱼaⱼaᵢ − āᵢāⱼaⱼaⱼ) | the magnon energies at finite temperature | [below](#magnons-of-a-ferromagnet) |
| anharmonic phonons | a real displacement u | D₀, symmetric | ∫ (g₃u³/3! + g₄u⁴/4!) | the decay rate and the shift of a phonon | [below](#an-anharmonic-phonon) |
| flow equations | the mean field φ̄ | the full G in the presence of a regulator | the vertices Γ⁽ⁿ⁾ | the flow of Γ⁽²⁾ and Γ⁽⁴⁾ | [below](#flow-equations-of-the-renormalisation-group) |

Once the package is loaded the sections are independent: `ResetDeclarations[]` forgets the declarations of the one
before.

## The Bose gas with a condensate

Below the condensation temperature the field ψ of the atoms has a mean, the condensate wave function Ψ = ⟨ψ⟩. An atom
then has two self-energies: the normal one, Σ₁₁, and the anomalous one, Σ₁₂, in which two atoms leave the condensate.
Beliaev (Sov. Phys. JETP 7, 289 (1958); [reprint](https://doi.org/10.4324/9780429494116-15)) introduced them at zero temperature. Both are
second derivatives of one functional, the part Γ_int[Ψ̄, Ψ] of the 1PI effective action that comes from the interaction:

$$\Sigma_{11}(a,b)=\frac{\delta^2\Gamma_{\rm int}}{\delta\bar\Psi(a)\delta\Psi(b)},\qquad \Sigma_{12}(a,b)=\frac{\delta^2\Gamma_{\rm int}}{\delta\bar\Psi(a)\delta\bar\Psi(b)}.$$

With ψ = Ψ + φ the interaction has terms with zero to four fluctuations φ. Γ_int is the term with none, minus the
one-particle-irreducible vacuum diagrams of the terms with two, three and four (the linear term does not enter a 1PI
action). To second order in V:

```mathematica
Needs["FunctionalDiagrams`"]
DeclareSource[J, Jbar, Psi, Psibar];
DeclareField[phi, Jbar]; DeclareField[phibar, J];
DeclareDirectedPropagator[G0]; DeclareSymmetric[V]; DeclareInteractionLine[V];
Z0 = Exp[IntegralOver[Jbar[x] G0[x, y] J[y], {x, y}]];
(* the powers of s count the fluctuations *)
density[x_] := (Psibar[x] + s phibar[x]) (Psi[x] + s phi[x]);
term[k_] := IntegralOver[Coefficient[Expand[V[x, y] density[x] density[y]/2], s, k], {x, y}];
vacuum = ConnectedVacuumDiagrams[Z0, term[2] + term[3] + term[4], 2];
gammaInt = term[0] - ParticleIrreducibleDiagrams[vacuum, 1, {}, {G0}];
normal = FunctionalDerivative[gammaInt, Psibar[a], Psi[b]];
anomalous = FunctionalDerivative[gammaInt, Psibar[a], Psibar[b]];
DiagramPlot[OrderPart[normal, V, 1], {a, b}]
```

![The normal self-energy at first order: the exchange and the Hartree diagrams of the atoms out of the condensate, and the same two with the condensate, drawn as crossed circles](images/theories_beliaev.svg)

A crossed circle is a factor Ψ or Ψ̄, and the weights are −1 because a wavy line stands for −V. The first and the third
diagram are the exchange and the Hartree term of the atoms out of the condensate, the other two those of the condensate.
In a uniform gas Ψ = √n₀, with n₀ the density of the condensate, and at first order the two self-energies are

```mathematica
DeclareMatsubaraFrequency[nu, "Boson"];
uniform = {normal, anomalous} /. (Psi | Psibar)[_] -> Sqrt[n0];
EvaluateMatsubara[OrderPart[#, V, 1], {b -> {k, I nu}, a -> {-k, -I nu}},
   {G0 -> {"ComplexBoson", xi}, V -> {"Instantaneous", v}}, "LoopMomenta" -> {q}] & /@ uniform
```

```text
{MomentumSum[BoseFunction[xi[q]] v[k - q], {q}] + n0 v[0] + MomentumSum[BoseFunction[xi[q]], {q}] v[0] + n0 v[k], n0 v[k]}
```

where `BoseFunction` is the Bose function n_B, `MomentumSum` the integral over the loop momentum, `v` the Fourier
transform of V and `xi` the energy ξ of a free atom measured from the chemical potential μ. The lines are those of the
free gas: Bogoliubov's propagators follow from inserting the condensate terms of these self-energies to all orders.

A change of phase of Ψ does not change Γ_int. The derivative of this statement with respect to Ψ̄(a) is a relation
between the self-energies and the equation for the condensate,

$$\int_b\left[\Sigma_{11}(a,b)\Psi(b)-\Sigma_{12}(a,b)\bar\Psi(b)\right]=\frac{\delta\Gamma_{\rm int}}{\delta\bar\Psi(a)},$$

whose right-hand side is μΨ in a uniform gas at equilibrium. Hence μ = Σ₁₁ − Σ₁₂ at zero momentum and frequency, the
theorem that [Hugenholtz and Pines (1959)](https://doi.org/10.1103/PhysRev.116.489) proved for the ground state, by
which the excitations have no gap. The diagrams satisfy the relation before any integral is done, here to second order:

```mathematica
SimplifyDiagrams[IntegralOver[normal Psi[b] - anomalous Psibar[b], {b}] -
  FunctionalDerivative[gammaInt, Psibar[a]]]
```

```text
0
```

## Magnons of a ferromagnet

The spin waves of the Heisenberg ferromagnet, −½ ∑ Jᵢⱼ **S**ᵢ·**S**ⱼ with spins of length S, are bosons a with the
energy e(k) = S [J(0) − J(k)], where J(k) is the Fourier transform of the exchange Jᵢⱼ. They interact
([Dyson 1956](https://doi.org/10.1103/PhysRev.102.1217)): in the first term below, from the z components of the spins,
two spin deviations on neighbouring sites attract each other; the second, from the transverse components, corrects the
hopping of a deviation away from a site that has two. The rule `{"ComplexBoson", e}` of `EvaluateMatsubara` is the line
⟨aā⟩ = 1/(e(k) − iν); the interaction changes e(k) into e(k) + δe(k), where δe is minus the amputated diagrams:

```mathematica
ResetDeclarations[];
DeclareSource[h, hbar]; DeclareField[a, hbar]; DeclareField[abar, h];
DeclareDirectedPropagator[G0]; DeclareSymmetric[J]; DeclareInteractionLine[J];
Z0 = Exp[IntegralOver[hbar[x] G0[x, y] h[y], {x, y}]];
dyson = -1/2 IntegralOver[
    J[x, y] (abar[x] abar[y] a[y] a[x] - abar[x] abar[y] a[y]^2), {x, y}];
green = PerturbativeCorrelationFunction[Z0, {a[x], abar[y]}, dyson, {1}];
DeclareMatsubaraFrequency[nu, "Boson"];
j[-q_] := j[q];
shift = EvaluateMatsubara[-AmputateExternalLegs[green, {x, y}, {G0}],
  {y -> {k, I nu}, x -> {-k, -I nu}},
  {G0 -> {"ComplexBoson", e}, J -> {"Instantaneous", j}}, "LoopMomenta" -> {p}]
```

```text
-(j[0] MomentumSum[BoseFunction[e[p]], {p}]) + j[k] MomentumSum[BoseFunction[e[p]], {p}] - MomentumSum[BoseFunction[e[p]] j[k - p], {p}] + MomentumSum[BoseFunction[e[p]] j[p], {p}]
```

that is, with the sum over p an average over the Brillouin zone,

$$\delta e(k)=-\sum_p n_B(e(p))\left[J(0)+J(k-p)-J(k)-J(p)\right].$$

The sum of the four terms vanishes at k = 0, since a magnon with zero momentum is a rotation of all the spins:

```mathematica
shift /. k -> 0
```

```text
0
```

For nearest neighbours on a cubic lattice the sum over p makes δe(k) proportional to −e(k): all the energies decrease by
the same factor as the temperature rises. With the decreased energies in n_B as well, this is the self-consistent
renormalisation of [Bloch (1962)](https://doi.org/10.1103/PhysRevLett.9.286).

## An anharmonic phonon

In a crystal the cubic and the quartic terms of the potential give a phonon a finite lifetime and shift its frequency
Ω(q). Take a displacement u with a unit mass and the local potential g₃u³/3! + g₄u⁴/4!. The line ⟨uu⟩ is 1/(Ω² − z²) at
the frequency z = iν, and the self-energy Σ to order g₃² and g₄ is

```mathematica
ResetDeclarations[];
DeclareSource[J]; DeclareField[u, J]; DeclareCoupling[g3, g4];
DeclareSymmetric[D0]; DeclareLineStyle[D0, "Dashed"];
Z0 = Exp[1/2 IntegralOver[J[x] D0[x, y] J[y], {x, y}]];
cubic = g3/6 IntegralOver[u[z]^3, {z}]; quartic = g4/24 IntegralOver[u[z]^4, {z}];
corrections = ConnectedCorrelationFunction[Z0, {u[a], u[b]}, cubic, {2}] +
   ConnectedCorrelationFunction[Z0, {u[a], u[b]}, quartic, {1}];
sigma = AmputateExternalLegs[corrections, {a, b}, {D0}];
DiagramPlot[sigma, {a, b}]
```

![The self-energy of the phonon: the bubble of two cubic vertices, the loop of the quartic vertex, and the tadpole](images/theories_phonon.svg)

The third diagram, the tadpole, comes from the displacement of the mean position ⟨u⟩, the origin of thermal expansion.
The frequencies solve ω² = Ω² − Σ(ω): the shift is −Re Σ(Ω)/2Ω, and the amplitude decays at the rate Im Σ(Ω)/2Ω. Only
the bubble has an imaginary part, found by continuing iν to the real frequency ω, `w` in the code:

```mathematica
DeclareMatsubaraFrequency[nu, "Boson"];
selfEnergy = EvaluateMatsubara[sigma, {b -> {q, I nu}, a -> {-q, -I nu}},
   {D0 -> {"Boson", Function[{k, z}, 1/(omega[k]^2 - z^2)]}}, "LoopMomenta" -> {k}];
imaginary = RetardedImaginaryPart[AnalyticContinuation[selfEnergy, nu -> w], w];
```

With Ω₁ = Ω(k), Ω₂ = Ω(k − q) and their Bose functions n₁, n₂, it is

$$\frac{\pi g_3^2}{8}\sum_k\frac{(1+n_1+n_2)\left[\delta(\omega-\Omega_1-\Omega_2)-\delta(\omega+\Omega_1+\Omega_2)\right]+(n_2-n_1)\left[\delta(\omega-\Omega_1+\Omega_2)-\delta(\omega+\Omega_1-\Omega_2)\right]}{\Omega_1\Omega_2},$$

the formula of [Maradudin and Fein (1962)](https://doi.org/10.1103/PhysRev.128.2589) for a local coupling: the decay of
the phonon into two others, and its fusion with a thermal one. The difference from `imaginary`:

```mathematica
{w1, w2} = {omega[k], omega[k - q]}; {n1, n2} = BoseFunction /@ {w1, w2};
known = Pi g3^2/8 ((1 + n1 + n2) (EnergyDelta[w - w1 - w2] - EnergyDelta[w + w1 + w2]) +
     (n2 - n1) (EnergyDelta[w - w1 + w2] - EnergyDelta[w + w1 - w2]))/(w1 w2);
Simplify[(imaginary /. MomentumSum[f_, _] :> f) - known]
```

```text
0
```

A single oscillator, with one mode in place of the sum, tests the real part. At zero temperature the shift is that of
the distance between its first two levels, g₄/8Ω² − 5g₃²/24Ω⁴ with ħ = 1
([Landau and Lifshitz, chapter VI](https://doi.org/10.1016/b978-0-08-020940-1.50013-x)). The difference:

```mathematica
oscillator = selfEnergy /. MomentumSum[f_, _] :> f /.
   {BoseFunction[_] -> 0, omega[_] -> W};
Simplify[-(oscillator /. nu -> -I W)/(2 W) - (g4/(8 W^2) - 5 g3^2/(24 W^4))]
```

```text
0
```

Without the tadpole, which is not one-particle irreducible, a part of the term in g₃² would be missing.

## Flow equations of the renormalisation group

In the functional renormalisation group a regulator R_k suppresses the fluctuations with momenta below k, and the
effective action Γ_k[φ̄], a functional of the mean field φ̄, goes from the classical action to the full one as k
decreases ([Wetterich 1993](https://doi.org/10.1016/0370-2693%2893%2990726-X);
[Berges, Tetradis and Wetterich 2002](https://doi.org/10.1016/S0370-1573%2801%2900098-9); for electrons
[Metzner et al. 2012](https://doi.org/10.1103/RevModPhys.84.299)). For a real field, with t = ln k,

$$\partial_t\Gamma_k=\frac12{\rm Tr}\left[\partial_tR_kG_k\right],\qquad G_k=\left(\Gamma_k^{(2)}+R_k\right)^{-1}.$$

The vertices Γ⁽ⁿ⁾ are the derivatives of Γ_k with respect to φ̄, and their flows those of this equation, by two rules: a
derivative adds a leg to a vertex, and acts on the propagator as δG/δφ̄ = −GΓ⁽³⁾G.

```mathematica
ResetDeclarations[];
DeclareSource[phiBar]; DeclareSymmetric[G, Gam, Rdot];
DeclareFunctionalDerivative[Gam[legs__], phiBar[z_], Gam[legs, z]];
DeclareFunctionalDerivative[G[x_, y_], phiBar[z_],
  -IntegralOver[G[x, u] Gam[u, v, z] G[v, y], {u, v}]];
DeclareBlob[Gam, "\\Gamma", "Fill" -> "CrossHatched"];
DeclareBlob[Rdot, "\\dot R", "Fill" -> "White"];
flow = 1/2 IntegralOver[Rdot[x, y] G[y, x], {x, y}];
flow2 = FunctionalDerivative[flow, phiBar[a], phiBar[b]];
DiagramPlot[flow2, {a, b}]
```

![The flow of the two-point vertex: the four-point vertex closed on the regulator insertion, with the weight minus one half, and the loop with two three-point vertices](images/theories_flow2.svg)

The white blob is ∂ₜR_k. At φ̄ = 0 the vertices with an odd number of legs vanish by the symmetry φ → −φ, and the flow
of Γ⁽⁴⁾ has four diagrams:

```mathematica
flow4 = FunctionalDerivative[flow, phiBar[a], phiBar[b], phiBar[c], phiBar[d]];
symmetric = SimplifyDiagrams[flow4 /. Gam[legs__] /; OddQ[Length[{legs}]] -> 0];
DiagramPlot[symmetric, {a, b, c, d}]
```

![The flow of the four-point vertex in the symmetric phase: the six-point vertex, and three loops with two four-point vertices](images/theories_flow4.svg)

At zero external momenta the three loops, one for each channel, are equal: hence the factor 3 in the one-loop β function
3λ²/16π² of the coupling λφ⁴/4! in four dimensions.

The local potential approximation checks the weights of all the terms, the odd vertices included. For a constant field
φ̄, `m` in the code, the vertices are the derivatives of a potential U(φ̄). At a given loop momentum, with r the
regulator plus the kinetic energy and ṙ = ∂ₜr, the propagator is 1/(U″ + r) and the flow of U is ½ ṙ/(U″ + r). Its
second and fourth derivatives with respect to φ̄ are the two flows:

```mathematica
local[f_] := f /. IntegralOver[g_, _] :> g /. {Gam[legs__] :> Derivative[Length[{legs}]][U][m],
    G[__] -> 1/(U''[m] + r), Rdot[__] -> rdot};
Simplify[{local[flow2] - D[local[flow], {m, 2}], local[flow4] - D[local[flow], {m, 4}]}]
```

```text
{0, 0}
```

## What needs more

- **Fields with N components.** The diagrams of the O(N) model are those of one component, each times a polynomial in N:
  the sums over the indices are to be done term by term, on the list given by `DiagramTerms`.
- **Classical stochastic dynamics.** A Langevin equation becomes a theory with a response field, a directed line for the
  response and a symmetric one for the correlation; the integrals over the times are to be done by hand.
- **Vertices that depend on the momenta.** The rules of `EvaluateMatsubara` are for lines and local couplings: a cubic
  vertex that is a function of its three momenta must be put into the integrand by hand.
