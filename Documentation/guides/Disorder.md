Electrons in a metal scatter elastically off impurities, whose positions change from sample to sample. When the impurities
are weak and many, their potential is Gaussian: the average over the samples is given by Wick's theorem, and has diagrams
like those of an interaction. The last section treats impurities of any strength.

## The averaged Green function

The electrons, otherwise free, with the Green function G₀ = −⟨ψψ̄⟩, move in a static random potential U(x) with a Gaussian
distribution, zero mean and the correlator $\overline{U(x)U(y)}=W(x,y)$; the bar is the average over the disorder. Such a
potential is one more Gaussian field, with the source `J` and the propagator `W`, and its averages pair the potentials in
all possible ways:

```mathematica
Needs["FunctionalDiagrams`"]
DeclareGrassmannSource[eta, etabar]; DeclareSource[J];
DeclareField[psi, etabar]; DeclareField[psibar, eta, -1]; DeclareField[U, J];
DeclareDirectedPropagator[G0, G]; DeclareSymmetric[W]; DeclareLineStyle[W, "Impurity"];
Z0 = Exp[-IntegralOver[G0[x, y] etabar[x] ** eta[y], {x, y}] +
    1/2 IntegralOver[J[x] W[x, y] J[y], {x, y}]];
GaussianExpectationValue[Z0, {U[a], U[b], U[c], U[d]}]
```

```text
W[a, d] W[b, c] + W[a, c] W[b, d] + W[a, b] W[c, d]
```

Each pair is an impurity line `W`, drawn dashed with a cross; this diagrammatic average was introduced by
[Edwards (1958)](https://doi.org/10.1080/14786435808243244). The potential acts on the density ψ̄ψ, and the second order in
`W` is the fourth in U:

```mathematica
potential = IntegralOver[U[z] psibar[z] ** psi[z], {z}];
green = DropClosedLoops[-PerturbativeCorrelationFunction[Z0, {psi[x], psibar[y]}, potential, 4], {G0}];
DiagramPlot[green, {x, y}]
```

![The averaged Green function to second order: the bare line, the line with one impurity line, and three diagrams with two impurity lines, crossed, reducible and nested](images/disorder_green.svg)

`PerturbativeCorrelationFunction` averages the numerator and the denominator of ⟨ψψ̄⟩ separately (the *annealed* average).
Impurities do not move, and what is averaged is the Green function of each sample, $\overline{(G_0^{-1}-U)^{-1}}$ (the
*quenched* average): one open line with insertions of U. The closed fermion loops belong to the partition function of the
electrons in the potential, which cancels sample by sample, and `DropClosedLoops` removes them. The replica trick
([Edwards and Anderson 1975](https://doi.org/10.1088/0305-4608/5/5/017)) leads to the same rule.

## The self-energy and the scattering rate

The scattering gives an electron of momentum k a finite lifetime τ, which is read off the self-energy Σ: the sum of the
diagrams that do not fall apart when one line G₀ is cut, without their external legs. In its evaluation the rule
`{"Static", w}` says that `W` is the correlator of a static potential, with the Fourier transform w(q): the scattering is
elastic, so the line carries a momentum and no frequency, and there is no frequency sum. The momentum k and the frequency ω
enter at y and leave at x; ξ is the energy of the electrons from the Fermi level:

```mathematica
sigma = AmputateExternalLegs[ParticleIrreducibleDiagrams[green, 1, {x, y}, {G0}],
   {x, y}, {G0}];
DeclareMatsubaraFrequency[omega, "Fermion"];
external = {y -> {k, I omega}, x -> {-k, -I omega}};
ExpressionToLaTeX[EvaluateMatsubara[sigma, external,
  {G0 -> {"Fermion", xi}, W -> {"Static", w}}, "LoopMomenta" -> {p, q}], "Subscripts" -> {xi}]
```

```latex
\sum_{p}\frac{w(p)}{i\,\omega - \xi_{k - p}} + \sum_{p,q}\frac{w(p)\,w(q)}{\left(i\,\omega - \xi_{k - p}\right)^{2}\,\left(i\,\omega - \xi_{k - p + q}\right)} + \sum_{p,q}\frac{w(p)\,w(q)}{\left(i\,\omega - \xi_{k - p}\right)\,\left(i\,\omega - \xi_{k + q}\right)\,\left(i\,\omega - \xi_{k - p + q}\right)}
```

The three terms are the Born diagram, the nested one (the rainbow) and the crossed one:

$$\Sigma(k,i\omega)=\sum_p\frac{w(p)}{i\omega-\xi_{k-p}}+\sum_{p,q}\frac{w(p)\thinspace w(q)}{(i\omega-\xi_{k-p})^2\thinspace(i\omega-\xi_{k-p+q})}+\sum_{p,q}\frac{w(p)\thinspace w(q)}{(i\omega-\xi_{k-p})(i\omega-\xi_{k+q})(i\omega-\xi_{k-p+q})}$$

In the simplest case the impurities have the density n and a short-range potential of strength u₀, so that
$W(x,y)=n\thinspace u_0^2\thinspace\delta(x-y)$ and w is a constant. The imaginary part of the Born diagram, continued to
the real energy e, then contains only the density of states per spin, $\nu=\sum_p\delta(e-\xi_p)$, and gives the scattering rate
$1/\tau=-2\thinspace\mathrm{Im}\thinspace\Sigma^R$:

```mathematica
born = EvaluateMatsubara[OrderPart[sigma, W, 1], external,
   {G0 -> {"Fermion", xi}, W -> {"Static", n u0^2 &}}, "LoopMomenta" -> {p}];
-2 RetardedImaginaryPart[AnalyticContinuation[born, omega -> e], e] /. MomentumSum[EnergyDelta[_], _] -> nu
```

```text
            2
2 n nu Pi u0
```

This is the elastic rate of Fermi's golden rule, $1/\tau=2\pi\nu\thinspace n u_0^2$.

## The self-consistent Born approximation

Diagrams of all orders are resummed by a self-energy that contains the averaged propagator $\overline G$, here `G`, and is
the derivative of a functional of it, $\Sigma(x,y)=\delta\Phi/\delta\overline G(y,x)$. `LuttingerWardFunctional` keeps the
vacuum diagrams that do not fall apart when two lines `G` are cut. The impurity line stays `W`, since its self-energy would
be a closed loop:

```mathematica
Phi = LuttingerWardFunctional[Z0, potential, 4, {G0 -> G}];
sigmaG = DropClosedLoops[FunctionalDerivative[Phi, G[y, x]], {G}];
DiagramPlot[sigmaG, {x, y}]
```

![The self-energy as a functional of the averaged propagator: the Born diagram and the crossed diagram](images/disorder_sigma_g.svg)

The nested diagram is contained in the first one, through $\overline G$. With the Fermi momentum $k_F$ and velocity
$v_F$ and the mean free path $\ell=v_F\tau$, the crossed diagram is smaller than the first by a factor of order
$1/k_F\ell$ in two and three dimensions ([Altland and Simons 2010](https://doi.org/10.1017/CBO9780511789984)): its three
denominators are small together only in a small part of the momentum space.

Without the crossed diagram, Σ is the self-consistent Born approximation. The rule `G -> {"Fermion", xi[#] + Sigma &}` gives the
averaged propagator the dispersion ξ + Σ, and for a constant w = w₀ the diagram becomes the equation
$\Sigma=w_0\sum_p(i\omega-\xi_p-\Sigma)^{-1}$. For a wide band with a constant density of states its solution is
$\Sigma=-(i/2\tau)\thinspace\mathrm{sgn}\thinspace\omega$, with the τ of the Born diagram; self-consistency matters near
a band edge or in a narrow level, such as a Landau level ([Ando and Uemura 1974](https://doi.org/10.1143/JPSJ.36.959)).
The approximation is conserving ([Baym 1962](https://doi.org/10.1103/PhysRev.127.1391)) if the two-particle functions
are computed with the kernel $\delta\Sigma/\delta\overline G$, a single impurity line, whose iteration is the ladder of
the next section.

## Diffuson and Cooperon

Transport depends on the average of a product of two Green functions of the same sample, a retarded one, `GR`, and an
advanced one, `GA`, joined by impurity lines. The average over U gives the effective interaction −½∫W ρρ, and its part
between the two lines is −∫W ρ_R ρ_A, with ρ = ψ̄ψ. The impurity lines with both ends on the same propagator are left out:
`GR` and `GA` are averaged propagators, which contain the self-energy, and the rest are corrections in $1/k_F\ell$. The
vertex F is the part of the average in which impurity lines join the two electrons, without its legs; to third order:

```mathematica
DeclareGrassmannSource[etaR, etabarR, etaA, etabarA];
DeclareField[psiR, etabarR]; DeclareField[psibarR, etaR, -1];
DeclareField[psiA, etabarA]; DeclareField[psibarA, etaA, -1];
DeclareDirectedPropagator[GR, GA];
ZRA = Exp[-IntegralOver[GR[x, y] etabarR[x] ** etaR[y] +
      GA[x, y] etabarA[x] ** etaA[y], {x, y}]];
between = -IntegralOver[W[x, y] psibarR[x] ** psiR[x] ** psibarA[y] ** psiA[y], {x, y}];
legs = {x1, x2, x3, x4};
four = ConnectedCorrelationFunction[ZRA, {psiR[x1], psibarR[x2], psiA[x3], psibarA[x4]}, between, 3];
F = AmputateExternalLegs[DropClosedLoops[four, {GR, GA}], legs, {GR, GA}];
channels = ParquetDecomposition[F, legs, {GR, GA}];
diffuson = channels["TransverseParticleHole"]; cooperon = channels["ParticleParticle"];
DiagramPlot[OrderPart[diffuson, W, 2] + OrderPart[cooperon, W, 2], legs]
```

![The second order of the retarded-advanced vertex: the ladder with two impurity lines, and the diagram with the two impurity lines crossed](images/disorder_channels.svg)

The retarded electron runs from x₂ to x₁, on the left, and the advanced one from x₄ to x₃. The diagrams that fall apart
when a retarded and an advanced line are cut belong to two channels. The transverse particle–hole channel is the
**diffuson**, whose main diagrams are the ladders of parallel impurity lines; the particle–particle channel is the
**Cooperon**, whose main diagrams are the maximally crossed ones
([Langer and Neal 1966](https://doi.org/10.1103/PhysRevLett.16.984)).

Without a magnetic field, and for spinless electrons, the Hamiltonian of each sample is real and G(x, y) = G(y, x). The
advanced line can then be reversed, exchanging its ends x₃ and x₄, and the Cooperon becomes the diffuson, here to third
order:

```mathematica
SimplifyDiagrams[(cooperon /. {GA[a_, b_] :> GA[b, a]} /. {x3 -> x4, x4 -> x3}) - diffuson]
```

```text
0
```

To evaluate the two diagrams of the picture, let the retarded electron go from k to k′ (`kp`) and the advanced one from
k′ − q to k − q, with the frequencies ω₁ > 0 and ω₂ < 0, constant along the lines:

```mathematica
DeclareMatsubaraFrequency[{w1, w2}, "Fermion"];
momenta = {x2 -> {k, I w1}, x1 -> {-kp, -I w1}, x4 -> {kp - q, I w2}, x3 -> {q - k, -I w2}};
rules = {GR -> {"Fermion", xi}, GA -> {"Fermion", xi}, W -> {"Static", w0 &}};
EvaluateMatsubara[OrderPart[diffuson, W, 2], momenta, rules, "LoopMomenta" -> {p}]
EvaluateMatsubara[OrderPart[cooperon, W, 2], momenta, rules, "LoopMomenta" -> {p}]
```

```text
  2                                 1
w0  MomentumSum[-----------------------------------------, {p}]
                (I w1 - xi[k + p]) (I w2 - xi[k + p - q])
  2                                 1
w0  MomentumSum[------------------------------------------, {p}]
                (I w1 - xi[k + p]) (I w2 - xi[kp - p - q])
```

The first is $w_0^2\thinspace P(q)$, with $P(q)=\sum_pG^R_p\thinspace G^A_{p-q}$; the second, with ξ even, is the same
function of the total momentum, $w_0^2\thinspace P(k+k'-q)$. Each further rung multiplies the ladder by w₀P. The
self-energy of the averaged propagators shifts ω₁ and ω₂ by ±1/2τ; with a constant density of states, for which
$w_0=1/2\pi\nu\tau$, and $\xi_{p-q}\simeq\xi_p-v\cdot q$, with v the velocity, the integral over ξ gives
$w_0P=1/(1+\Omega\tau+i\tau\thinspace v\cdot q)$, where $\Omega=\omega_1-\omega_2$. Averaged over the directions of v
this is $1-\tau(\Omega+Dq^2)$ for small Ωτ and qℓ, with the diffusion constant $D=v_F^2\tau/d$ in d dimensions, and the
ladder sums to

$$\frac{w_0}{1-w_0P(q)}\simeq\frac{1}{2\pi\nu\tau^2}\thinspace\frac{1}{\Omega+Dq^2}.$$

This is the diffusion pole of the density. The Cooperon has the same pole in the total momentum: it is large for k′
close to −k, where a path interferes with its time reverse, and the enhanced backscattering lowers the conductivity, which
is weak localisation ([Vollhardt and Wölfle 1980](https://doi.org/10.1103/PhysRevB.22.4666); review:
[Lee and Ramakrishnan 1985](https://doi.org/10.1103/RevModPhys.57.287)). A magnetic field breaks G(x, y) = G(y, x) and
cuts off the pole of the Cooperon, not that of the diffuson.

## Impurities of finite strength

When a single impurity scatters strongly, the higher moments of the potential count, and the Gaussian distribution is not
enough. Let the impurities have a potential u(x − R) of any strength and independent random positions R with the density n,
so that their number in a region has the Poisson distribution. The average of $e^{-\int U\rho}$ is

$$\exp\Bigl(n\int dR\thinspace\bigl[e^{-\int dx\thinspace u(x-R)\rho(x)}-1\bigr]\Bigr).$$

Minus the exponent is an interaction, with one vertex for each number of scatterings off the same impurity. Below are the
first three, with a factor s for each scattering, and a check on a space of a single point: there G₀ is a number g, the
potential is N u₀ with N a Poisson variable of mean n, and the term of order j in the average of $1/(g^{-1}-Nu_0)$ is
$g^{j+1}u_0^j$ times the moment of order j of the distribution.

```mathematica
DeclareLineStyle[u, "Dashed"];
rho[x_] := psibar[x] ** psi[x];
impurities = n (s IntegralOver[u[a, R] rho[a], {a, R}] -
     s^2/2 IntegralOver[u[a, R] u[b, R] rho[a] ** rho[b], {a, b, R}] +
     s^3/6 IntegralOver[u[a, R] u[b, R] u[c, R] rho[a] ** rho[b] ** rho[c], {a, b, c, R}]);
greenPoisson = Sum[DropClosedLoops[-PerturbativeCorrelationFunction[Z0,
      {psi[x], psibar[y]}, impurities, j, "CouplingOrder" -> {s, j}], {G0}], {j, 3}];
Table[Expand[ZeroDimensionalValue[OrderPart[greenPoisson, s, j], {G0 -> g, u -> u0}] -
   s^j g^(j + 1) u0^j Moment[PoissonDistribution[n], j]], {j, 3}]
```

```text
{0, 0, 0}
```

At low density the self-energy is its part of first order in n, all the scatterings off one impurity:

```mathematica
sigmaPoisson = AmputateExternalLegs[ParticleIrreducibleDiagrams[greenPoisson, 1, {x, y}, {G0}], {x, y}, {G0}];
DiagramPlot[OrderPart[sigmaPoisson, n, 1], {x, y}]
```

![The self-energy of one impurity: one, two and three dashed lines that meet at the position of the impurity](images/disorder_t_matrix.svg)

The dashed lines are static too. For a short-range potential, `u -> {"Static", u0 &}`, the loop momenta are independent;
with s = 1 and g now the sum $g(i\omega)=\sum_pG_0(p,i\omega)$, these are the first terms of the T-matrix series,

$$\Sigma=n\thinspace(u_0+u_0^2\thinspace g+u_0^3\thinspace g^2+\dots)=\frac{n\thinspace u_0}{1-u_0\thinspace g}=n\thinspace T(i\omega).$$

The first term shifts the chemical potential and the second is the Born diagram. The third comes from the third moment of
the potential, which is zero for the Gaussian distribution; with spin–orbit coupling it gives the skew
scattering of the anomalous Hall effect ([Nagaosa et al. 2010](https://doi.org/10.1103/RevModPhys.82.1539)).
