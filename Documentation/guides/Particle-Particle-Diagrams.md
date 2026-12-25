A four-point function is drawn with its labels at the corners, counterclockwise from the top left. For Γ⁰ the default
order suits the particle–hole channels; in a particle–particle diagram the two particles then enter on opposite sides
and the interaction lines cross. `"ExternalOrder"` changes the order, and `"Uncrossed"` uncrosses the legs of each
diagram that needs it.

## Sorting the diagrams by channel

The irreducible vertex of the electron gas to second order, Γ⁰ = δ²Φ/δG(x₄, x₃)δG(x₂, x₁), and its diagrams by channel:

```mathematica
Needs["FunctionalDiagrams`"]
DeclareGrassmannSource[eta, etabar];
DeclareField[psi, etabar]; DeclareField[psibar, eta, -1];
Z0 = Exp[-IntegralOver[G0[x, y] etabar[x] ** eta[y], {x, y}]];
DeclareSymmetric[V]; DeclareInteractionLine[V]; DeclareDirectedPropagator[G0, G];
interaction =
  1/2 IntegralOver[V[x, y] psibar[x] ** psibar[y] ** psi[y] ** psi[x], {x, y}];
Phi = LuttingerWardFunctional[Z0, interaction, 2, G0 -> G];
gamma0 = FunctionalDerivative[Phi, G[x4, x3], G[x2, x1]];
channels = ParquetDecomposition[gamma0, {x1, x2, x3, x4}, {G}];
Length[DiagramTerms[#]] & /@ channels
```

```text
<|FullyIrreducible -> 2, ParticleHole -> 0, TransverseParticleHole -> 4, ParticleParticle -> 2, SeveralChannels -> 0|>
```

Γ⁰ is irreducible in the particle–hole channel, as it should be; `"SeveralChannels"` would collect the diagrams reducible
in more than one channel, which the parquet theorem excludes. The two particle–particle diagrams, in the default order:

```mathematica
DiagramPlot[channels["ParticleParticle"], {x1, x2, x3, x4}]
```

![The particle-particle diagrams of the second-order irreducible vertex in the default order of the external points](images/pp_default_order.svg)

With the incoming legs on the left, `"ExternalOrder" -> {"Uncrossed", {x4, x2, x3, x1}}`, the two particles propagate
from left to right and the diagrams are ladders: the corners go x₄, x₂, x₃, x₁, with x₁ and x₃ exchanged where needed so
the lines stay parallel:

```mathematica
DiagramPlot[channels["ParticleParticle"], {x1, x2, x3, x4},
  "ExternalOrder" -> {"Uncrossed", {x4, x2, x3, x1}}]
```

![The same diagrams with the incoming legs on the left: two ladders](images/pp_external_order.svg)

The two pictures are the same diagrams: only the corners differ. The labels keep their meaning, so the weights do not
change.

For two particles of opposite spins, one going from x₂ to x₃ and the other from x₄ to x₁, only the first diagram is
left. Here is its sum over the frequencies, for a constant interaction `u` and the total momentum `Q`:

```mathematica
DeclareMatsubaraFrequency[{w1, w2, w3}, "Fermion"];
EvaluateMatsubara[First[DiagramTerms[channels["ParticleParticle"]]],
  {x2 -> {k, I w1}, x4 -> {Q - k, I w2}, x3 -> {-kp, -I w3}, x1 -> {kp - Q, I (w3 - w1 - w2)}},
  {G -> {"Fermion", xi}, V -> {"Instantaneous", u &}}, "LoopMomenta" -> {p}]
```

```text
 2             -1 + FermiFunction[xi[p]] + FermiFunction[xi[-p + Q]]
u  MomentumSum[-----------------------------------------------------, {p}]
                         I w1 + I w2 - xi[p] - xi[-p + Q]
```

At first order the same component is the exchange line, −u. With Π the sum above, positive at low frequency, the two terms −u + u²Π are the beginning of −u/(1 + uΠ), the T-matrix. At Q = 0 and zero total
frequency the summand is tanh(ξ/2T)/2ξ, and Π grows as the logarithm of 1/T when the temperature goes to zero: for an attraction, u < 0, the denominator vanishes at a finite temperature, the Cooper instability.

## Superconducting fluctuations

Above the critical temperature of a superconductor the Cooper pairs fluctuate, and contribute to the response of the metal. With an attraction g the propagator of a pair is the sum of the ladder,
L = 1/(1/g − G↑G↓), and the contribution to the free energy is Tr ln(1/g − G↑G↓). Its second derivative with respect to a potential that acts on the electrons is the response; the
derivative of L, which is L times that of G↑G↓ times L, is declared once:

```mathematica
DeclareDirectedPropagator[Gup, Gdn, G]; DeclareLineStyle[L, "Wavy"]; DeclareSource[Aup, Adn];
DeclareFunctionalDerivative[Gup[x_, y_], Aup[z_], Gup[x, z] Gup[z, y]];
DeclareFunctionalDerivative[Gdn[x_, y_], Adn[z_], Gdn[x, z] Gdn[z, y]];
DeclareFunctionalDerivative[L[x_, y_], Aup[z_],
  IntegralOver[L[x, u] Gup[u, z] Gup[z, v] Gdn[u, v] L[v, y], {u, v}]];
DeclareFunctionalDerivative[L[x_, y_], Adn[z_],
  IntegralOver[L[x, u] Gup[u, v] Gdn[u, z] Gdn[z, v] L[v, y], {u, v}]];
first = -IntegralOver[L[y, x] FunctionalDerivative[Gup[x, y] Gdn[x, y], Aup[a]], {x, y}];
{same, other} = FunctionalDerivative[first, #[b]] & /@ {Aup, Adn} /. {Gup -> G, Gdn -> G};
DiagramPlot[SimplifyDiagrams[same + other], {a, b}]
```

![Four diagrams with wavy pair propagators: one of Maki and Thompson, two of the density of states, one of Aslamazov and Larkin with weight two](images/pp_fluctuations.svg)

The response of the density: the diagrams of Maki and Thompson, of the density of states and of Aslamazov and Larkin, with their weights. In the response of the spin, `same - other`, the last ones cancel and the first
changes sign ([Randeria and Varlamov, 1994](https://doi.org/10.1103/PhysRevB.50.10401)). With the velocity at the points a and b these are the diagrams of the fluctuation conductivity.

## Bosons

The channels of a real boson are s (a b | c d), t (a c | b d) and u (a d | b c), with a, b, c, d at the corners in this
order: the diagrams of t join opposite corners. The four-point vertex of φ⁴ theory to second order, the fourth
derivative of the 1PI effective action Γ[φ̄] at φ̄ = 0 (here computed with bare lines, see
[Conventions](Conventions.md#effective-actions)):

```mathematica
DeclareSource[J]; DeclareField[phi, J]; DeclareSymmetric[D0]; DeclareCoupling[lambda];
Zb = Exp[1/2 IntegralOver[J[x] D0[x, y] J[y], {x, y}]];
phi4 = lambda/24 IntegralOver[phi[z]^4, {z}];
gamma1PI = EffectiveAction1PI[Zb, phi4, 2, phi -> phiMean, D0 -> D0];
gamma4 = SetSourcesToZero[FunctionalDerivative[gamma1PI,
    phiMean[a], phiMean[b], phiMean[c], phiMean[d]]];
DiagramPlot[gamma4, {a, b, c, d}]
```

![The four-point vertex of phi^4 theory to second order: the point vertex and three bubbles, the one of the channel t with its legs c and d crossing](images/phi4_vertex_default.svg)

The point vertex, and one bubble in each of the channels u, t and s; Γ⁽⁴⁾ is minus the amputated 1PI four-point
function, hence the weights −1 and −½. The bubble of t keeps the corners in the order given, and its legs c and d
cross as an X just outside it. With `"Uncrossed"` these two legs are exchanged, the labels moving with them:

```mathematica
DiagramPlot[gamma4, {a, b, c, d}, "ExternalOrder" -> "Uncrossed"]
```

![The same vertex with the legs c and d of the bubble of the channel t exchanged: three planar bubbles](images/phi4_vertex_uncrossed.svg)

## Notes

- `"ExternalOrder"` takes any order of the external labels, also for other functions (a three-point vertex, a
  correlation function with its points at the corners); `"Uncrossed"` acts on the diagrams with four external points.
- `"ExternalOrder" -> {x4, x2, x3, x1}` alone keeps that order in every diagram (the legs x₁ and x₃ of the second
  particle–particle diagram cross); `"Uncrossed"` alone starts from x₁, x₂, x₃, x₄ and draws one ladder upright.
- `BetheSalpeterLadder[L, R, {x1, x2, x3, x4}, "ParticleParticle", G]` joins two vertices by the pair of propagators of
  the channel, −½ L(x₁, 5; x₃, 6) G(5, 7) G(6, 8) R(7, x₂; 8, x₄): the ladders of the T-matrix.
- The kernel irreducible in the particle–particle channel is a derivative with respect to the anomalous propagators:
  `IrreducibleVertex[..., "Channel" -> "ParticleParticle"]` gives the message `ppkernel`. It is the channel t of the
  superfield (ψ, ψ̄), projected with `SuperfieldComponents` (manual: *Superfields*).
- [Conventions](Conventions.md#channels) lists the channels; the showcase draws Γ⁰, F and the parquet decomposition to
  third order.
