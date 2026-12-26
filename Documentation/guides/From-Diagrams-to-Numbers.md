A conserving approximation takes some of the diagrams of a functional Φ[G], for instance those up to some order: the self-energy is the derivative, Σ = δΦ/δG, and Dyson's equation is solved together with it
([Baym, 1962](https://doi.org/10.1103/PhysRev.127.1391)). The functional and the derivative are the work of this package. What is left is arithmetic: every diagram is a sum, over its internal points, of a product of matrices G, that is an Einstein sum, and
[Summa](https://n4sd4q.github.io/Summa/) evaluates it, contracting the lines in a good order. On a small cluster there is also the exact answer to compare with, by [FermiWick](https://n4sd4q.github.io/FermiWick/).

The example is the Hubbard model on a ring of six sites, at half filling and at the temperature *T* = *t*/2: how far do the second and the fourth order go? The three packages are independent, and are installed apart.

### The self-energy to fourth order

A field for each spin, and a local interaction:

```mathematica
Needs["FunctionalDiagrams`"]
DeclareGrassmannSource[eu, eub, ed, edb]; DeclareDirectedPropagator[Gup, Gdn];
DeclareField[up, eub]; DeclareField[upbar, eu, -1];
DeclareField[dn, edb]; DeclareField[dnbar, ed, -1];
Z0 = Exp[-IntegralOver[Gup[x, y] eub[x] ** eu[y], {x, y}] -
    IntegralOver[Gdn[x, y] edb[x] ** ed[y], {x, y}]];
hubbard = U IntegralOver[upbar[z] ** up[z] ** dnbar[z] ** dn[z], {z}];
phi = LuttingerWardFunctional[Z0, hubbard, 4, {Gup -> Gup, Gdn -> Gdn}];
sigma = Table[OrderPart[SelfEnergy[phi, Gup, {x, y}], U, n], {n, 2, 4}];
Length /@ DiagramTerms[sigma]
```

```text
{1, 2, 9}
```

The first order is the Hartree term, a shift of the levels that at half filling cancels with the chemical potential.

### A diagram is an Einstein sum

The points of a diagram are the indices, and its lines the tensors, matrices in site and time. `DiagramEinsum` writes each diagram in this form, given the external labels:

```mathematica
rules = DiagramEinsum[sigma, {x, y}];
Column[InputForm /@ Normal[rules[[1, 1]]]]
```

```text
"Weight" -> -U^2
"Rule" -> {{x, y}, {y, x}, {x, y}} -> {x, y}
"Lines" -> {Gdn, Gdn, Gup}
"Internal" -> {}
```

`"Rule"` has the labels of each line, in the order of its arguments, and those of the result; `"Lines"` the propagators in the same order; `"Internal"` the integrated labels, of which the second order has none; `"Weight"` the coefficient, with the power of *U*.

[Summa](https://n4sd4q.github.io/Summa/) takes such a rule as it is, with a matrix for each line. The two spins have the same propagator, a matrix `g`.
The ring and the time are uniform, and it is enough to have the point `y` at the first site and at the time zero: the lines that reach it become vectors. Every internal point has a sum over the sites and an integral over the time, here a sum with the step `step`:

```mathematica
Needs["Summa`"]
column[d_, g_, step_, u_] := With[{lines = d["Rule"][[1]]},
   (d["Weight"] /. U -> u) step^Length[d["Internal"]] Einsum[
     (DeleteCases[#, y] & /@ lines) -> {x},
     Sequence @@ (Which[Last[#] === y, g[[All, 1]], First[#] === y, g[[1]],
          True, g] & /@ lines)]];
```

### Dyson's equation on the ring

The self-energy and the propagator are found together, by iteration. At half filling the interaction is written with *n* − 1/2, and the diagonal of G at equal times is the mean of its two sides. The result is the double occupancy *D* of a site, since
*U*(*D* − 1/4) is the trace of ΣG for one spin and one site:

```mathematica
sites = 6; beta = 2; k = 2. Pi Range[0, sites - 1]/sites; energy = -2 Cos[k];
(* a function of the distance and of the time, as a matrix in site and time *)
uniform[f_, times_] := ArrayFlatten[Table[
    Table[f[Mod[i - j, sites] + 1, a - b], {a, times}, {b, times}],
    {i, sites}, {j, sites}]];
double[u_, order_, times_] := Module[
   {step = N[beta/times], fill, g0k, table, g0, g, new, s, change = 1.},
   fill[v_] := With[{w = Partition[v, times]}, uniform[
      If[#2 >= 0, w[[#1, #2 + 1]], -w[[#1, #2 + times + 1]]] &, times]];
   g0k[e_, m_] := Which[m == 0, 1/(1 + Exp[beta e]) - 1/2,
     m > 0, -Exp[-e m step]/(1 + Exp[-beta e]),
     True, Exp[-e (m + times) step]/(1 + Exp[-beta e])];
   table = Table[Re[Mean[Table[
        Exp[I k[[q]] r] g0k[energy[[q]], m], {q, sites}]]],
     {r, 0, sites - 1}, {m, 1 - times, times - 1}];
   g = g0 = uniform[table[[#1, #2 + times]] &, times];
   While[change > 10^-7,
    s = fill[Total[column[#, g, step, u] & /@
        Flatten[Take[rules, order - 1]]]];
    new = LinearSolve[IdentityMatrix[sites times] - step^2 g0 . s, g0];
    change = Max[Abs[new - g]]; g = (new + g)/2];
   1/4 + step Total[s[[1]] g[[All, 1]]]/u];
occupancy[u_, order_] := ({1, -6, 8}/3) . (double[u, order, #] & /@ {12, 24, 48});
Table[Round[occupancy[u, order], 0.001], {order, {2, 4}}, {u, {1., 2., 4.}}]
```

```text
{{0.215, 0.186, 0.149}, {0.214, 0.179, 0.132}}
```

(The points at equal times give errors in powers of the step, from the first on; `occupancy` takes away the first two, with three steps. The third order gives nothing at half filling, where Σ is even in *U*.)

### The exact answer

The ring has 4096 states, and FermiWick finds all its levels:

```mathematica
Quiet[Needs["FermiWick`"], General::shdw]
ring[U_] := U/2 Sum[(nTotOp[i] - 1)^2, {i, 6}] -
   Sum[PlusHC[cDag[Mod[i, 6] + 1, s] ** c[i, s]], {i, 6}, {s, $Spins}];
Round[Table[ThermalExpectation[DOp[1], ring[u], FockSpace[Range[6]], 1/2],
  {u, {1., 2., 4.}}], 0.001]
```

```text
{0.214, 0.176, 0.099}
```

(FermiWick and FunctionalDiagrams both have a function `MeanField`, and `Quiet` silences the message about it.)

![Double occupancy of a site against U: the second and the fourth order leave the exact curve one after the other, and at strong coupling both stay far above it](images/conserving.svg)

The fourth order takes away nine tenths of the error of the second at *U* = *t*, two thirds at 2*t*, half at 3*t*. Beyond that both stay far above the exact curve: the electrons localise, one on each site, and these orders do not describe it. At strong coupling the
expansion in G can even converge to a solution that is not the physical one ([Kozik, Ferrero and Georges, 2015](https://doi.org/10.1103/PhysRevLett.114.156402)).
