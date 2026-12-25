Every result of the package is a sum of terms in canonical form: one term per diagram, with its coefficient. Fermions with
a two-body interaction *V*, as in the README:

```mathematica
Needs["FunctionalDiagrams`"]
DeclareGrassmannSource[eta, etabar];
DeclareField[psi, etabar]; DeclareField[psibar, eta, -1];
Z0 = Exp[-IntegralOver[G0[x, y] etabar[x] ** eta[y], {x, y}]];
DeclareSymmetric[V]; DeclareInteractionLine[V]; DeclareDirectedPropagator[G0, G];
interaction =
  1/2 IntegralOver[V[x, y] psibar[x] ** psibar[y] ** psi[y] ** psi[x], {x, y}];
green = -PerturbativeCorrelationFunction[Z0, {psi[x], psibar[y]}, interaction, 2];
```

## Higher orders

The order in the interaction is an argument, and the lines that take the derivatives are the same at every order. The Luttinger–Ward functional to fourth order,
the self-energy and the irreducible vertex, with the number of their diagrams at each order from the first to the fourth:

```mathematica
Phi4 = LuttingerWardFunctional[Z0, interaction, 4, G0 -> G];
Sigma4 = FunctionalDerivative[Phi4, G[y, x]];
Gamma4 = FunctionalDerivative[Sigma4, G[x4, x3]];
Table[Length[DiagramTerms[OrderPart[f, V, k]]], {f, {Phi4, Sigma4, Gamma4}}, {k, 4}]
```

```text
{{2, 2, 6, 20}, {2, 2, 10, 82}, {2, 6, 50, 574}}
```

These are the skeleton diagrams, with the full propagator *G*, each with its sign and its symmetry factor;
`DiagramPlot[OrderPart[Sigma4, V, 3], {x, y}]` draws the ten of the self-energy at third order. With `{3}` in place of 4 the functional
has the third order alone, and so have its derivatives. A single diagram, or a class of
them, is an expression like any other: its derivative is the vertex consistent with it.

The number of diagrams grows factorially, and sets the limit in practice: at fifth order Φ, Σ and Γ⁰ have 118, 898 and 8082. For the self-energy these are the
numbers found by counting alone ([Molinari and Manini, 2006](https://doi.org/10.1140/epjb/e2006-00223-9), who leave out the Hartree diagram; [Kugler, 2018](https://doi.org/10.1103/PhysRevE.98.023303), Table II, where they are divided by $2^n$). The
pictures are easy to read up to the third order; from the fourth on some lines overlap. The same lines serve for any theory declared as in
[Declaring a theory](Declaring-a-Theory.md); [Other theories](Other-Theories.md) has a table of them.

## Selecting and counting orders

`OrderPart[expr, V, k]` keeps the terms with k factors of the head `V` (for a coupling constant, the terms
proportional to its k-th power); `DiagramTerms` lists the terms:

```mathematica
Table[Length[DiagramTerms[OrderPart[green, V, k]]], {k, 0, 2}]
```

```text
{1, 2, 10}
```

`OrderPart[expr, V, {1, 2}]` keeps several orders. It is often faster not to compute the orders you do not need:

- `PerturbativeCorrelationFunction[Z0, fields, interaction, n]` takes `n`, `{k}` (order k only) or `{kmin, kmax}`;
- `ConnectedCorrelationFunction` and `ConnectedVacuumDiagrams` take `"CouplingOrder" -> {g, k}` (the same as
  `OrderPart[..., g, k]`, faster);
- `FunctionalDerivative[F, s1, ..., "MaximumOrder" -> {V, n}]` drops the terms above order n after each derivative;
- `ExactEquation`, `ExpandTrace`, `BetheSalpeterLadder` and `DysonSeries` take `"MaximumOrder"` as well.

## Comparing results

Two results are equal when their difference simplifies to zero:

```mathematica
Phi = LuttingerWardFunctional[Z0, interaction, 2, G0 -> G];
SimplifyDiagrams[SelfEnergy[Phi, G, {x, y}] - FunctionalDerivative[Phi, G[y, x]]]
```

```text
0
```

The self-energy Σ[G] of the Luttinger–Ward functional is the skeleton part of the perturbative self-energy, with
G₀ → G:

```mathematica
sigmaPerturbative = AmputateExternalLegs[
   ParticleIrreducibleDiagrams[green, 1, {x, y}, {G0}], {x, y}, {G0}];
SimplifyDiagrams[(FunctionalDerivative[Phi, G[y, x]] /. G -> G0) -
  SkeletonDiagrams[sigmaPerturbative, {x, y}, {G0}]]
```

```text
0
```

Compare with `SimplifyDiagrams[a - b] === 0`, never by the look of the expressions: the integration variables are
renamed `z1, z2, ...` in the order of a canonical labelling, not in the order in which you wrote them.

## When to call SimplifyDiagrams

The functions of the package return their results in canonical form. An expression you write or change yourself (a
substitution, a product, a sum of results) is not: two integrals that differ only by the names of their variables stay
apart,

```mathematica
a = IntegralOver[G[x, u] V[u, v] G[v, y], {u, v}];
b = IntegralOver[G[x, s] V[t, s] G[t, y], {s, t}];
a + b
```

```text
IntegralOver[G[t, y] G[x, s] V[s, t], {s, t}] + IntegralOver[G[v, y] G[x, u] V[u, v], {u, v}]
```

until `SimplifyDiagrams` brings them to canonical form and adds them up:

```mathematica
SimplifyDiagrams[a + b]
```

```text
2 IntegralOver[G[x, z2] G[z1, y] V[z1, z2], {z1, z2}]
```

A substitution needs the new head declared like the old one: with `G0` symmetric and `G` not, the terms of `G` with
their labels exchanged are not recognised as equal. The rule `G0 -> G` of `LuttingerWardFunctional` and
`PerturbativeFullVertex` gives the message `FunctionalDiagrams::rulesymmetry` then; a substitution of your own,
`expr /. G0 -> G`, is not checked.

## Classes of diagrams

`ConnectedDiagrams`, `DropVacuumBubbles`, `ParticleIrreducibleDiagrams`, `SkeletonDiagrams`, `ReducibleDiagrams`,
`IrreducibleDiagrams`, `DropClosedLoops` and `AmputateExternalLegs` select diagrams by cutting lines; each takes the
external labels and the heads of the lines that may be cut. The manual, section *Classes of diagrams*, has them all.
