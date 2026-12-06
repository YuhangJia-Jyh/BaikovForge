# BaikovForge

A Mathematica package for Baikov representations and minimal ISP construction.
Developed by **Hjalte Frellesvig** and **Yuhang Jia**.

[Quick start](QuickStart.nb) · [Function reference](Usage.nb) ·
[Examples](Examples) · [Releases](https://github.com/YuhangJia-Jyh/BaikovForge/releases)

## Installation

Download and extract a [release](https://github.com/YuhangJia-Jyh/BaikovForge/releases),
or clone this repository. Open `QuickStart.nb` and evaluate its first cell.
Keep `BaikovForge.wl` and `Kernel/` together. There are no additional package
or Internet dependencies.

To load from another notebook, use the path to the extracted package:

```wl
Get[FileNameJoin[{packageDirectory, "BaikovForge.wl"}]];
```

Alternatively, place the `BaikovForge` folder in
`FileNameJoin[{$UserBaseDirectory, "Applications"}]` and load it with
`Needs["BaikovForge`"]`.

Tested with Wolfram Language 15.0 on macOS ARM64. Other versions and platforms
have not yet been verified. The current release is a prerelease.

## Example

The external legs below are massless, with
`s = (p1+p2)^2`, `t = (p1+p4)^2`, and `u = -s-t`.

```wl
internal = {k1, k2};
external = {p1, p2, p4, -p1-p2-p4};
propagators = {k1^2-m^2, (k1-p1)^2-m^2,
  (k2-p1-p2)^2-m^2, (k2+p4)^2-m^2,
  k2^2-m^2, (k1-k2)^2};
replacements = {p1^2->0, p2^2->0, p4^2->0,
  p1*p2->s/2, p1*p4->t/2, p2*p4->(-s-t)/2};

ispData = BaikovLBLISPs[internal, external, propagators, replacements];
integral = LbLBaikov @@ Last[ispData];
```

`integral` is the expression in Baikov variables with Gram determinants
substituted, without an extra simplification pass. Use `Factor` or `Simplify`
separately if desired. For Standard Baikov, replace the last two lines with:

```wl
ispData = BaikovStdISPs[internal, external, propagators, replacements];
integral = StandardBaikov @@ Last[ispData];
```

Supply every physical edge as `Q^2-m^2` and every incoming external leg.
Kinematic rules belong in `replacements`. Searches take four input lists;
representations take five, with ISPs as the fifth list. Factorized graphs are
handled internally using the same calls.

## Inspecting results

ISP searches return
`{isps,count,graph,propagators,loopOrder,transformation,extra,arguments}`.
Use `ispData[[1]]` for the ISPs, `ispData[[3]]` for the graph, and
`Last[ispData]` for the five representation input lists.

`CompleteLBLISPs[internal,external,propagators,replacements]` completes the
specified propagators and left-to-right loop order without searching other bases
or orders. Necessary initial shifting still applies; LbL tries to preserve the
input basis and announces graph-based basis changes.

```wl
details = LbLBaikovDetails @@ Last[ispData];
```

Details returns `{graph,namedExpression,grams,prefactor,variables,
matrixEquation,definitions}`. Standard uses `StandardBaikovDetails`.
The default Gram view groups `{Gram,power}` entries by stage.
`"GramForm"` selects `"Names"`, `"Matrices"`, `"Polynomials"`, `"Rules"`, or
`"Powers"` for the third item. Named and matrix views avoid determinants.
See [List positions](Documentation/ListAPI.md) and [Usage](Usage.nb) for options.

## Other features

- Mass-assigned ISPs: `"ISPMassMode" -> "Massive"`. Standard automatically uses
  propagator-like ISPs when `"ISPRepresentation"` is omitted or `Automatic`.
  Notebook output writes each massive
  propagator-like ISP as momentum squared minus mass squared.
  Quadratic ISP momenta are displayed using the overall sign with fewer negative terms.
  Standard propagator-like completion pools rank-increasing candidates and prefers
  fewer loop momenta before fewer momentum terms; mass assignment is unchanged.
- Linear propagators: enable `"LinearPropagators" -> True` on both search and
  representation. See [the linear-propagator example](Examples/LinearPropagators.nb).
- Naive residues: `BaikovCut[integral,{x[1]}]` and
  `BaikovMaximalCut[integral]`. See [Cuts](Examples/Cuts.nb). No `2 Pi I` is added. A saved Gram
  that vanishes on a cut reports `BaikovCut::zerogram`; the naive result is retained.

## Tests and feedback

Run `wolframscript -file SelfTest.wls` for a short environment check.
See [Tests](Tests/README.md) for the regression commands and the scope of CI.
Large searches and explicit determinants in the gallery are optional and may
be expensive.

Report reproducible problems through [Issues](https://github.com/YuhangJia-Jyh/BaikovForge/issues).
See [CONTRIBUTING](CONTRIBUTING.md) for contribution instructions and
[CHANGELOG](CHANGELOG.md) for changes.

## Citation and license

Please cite **Hjalte Frellesvig and Yuhang Jia, BaikovForge**, including the
version used and [repository URL](https://github.com/YuhangJia-Jyh/BaikovForge).
[CITATION.cff](CITATION.cff) provides software citation metadata.

Distributed under the [MIT license](LICENSE).
Bundled ISP algorithm provenance is retained in
[Kernel/ISP/PROVENANCE.md](Kernel/ISP/PROVENANCE.md).
