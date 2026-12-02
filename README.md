# BaikovForge

A Mathematica package for Baikov representations and minimal ISP construction.
Developed by Yuhang Jia and Hjalte Frellesvig.

Open `QuickStart.nb` in a fresh kernel. Keep `BaikovForge.wl` and `Kernel/`
together. No original source package or Internet connection is needed.

```wl
Get[FileNameJoin[{NotebookDirectory[], "BaikovForge.wl"}]];
ispData = BaikovLBLISPs[internal, external, propagators, replacements];
integral = LbLBaikov @@ Last[ispData];
details = LbLBaikovDetails @@ Last[ispData];
```

Supply every physical edge as `Q^2-m^2` and every incoming external leg.
Specify scalar kinematics in `replacements`. Searches take four input lists;
representations take five, with ISPs as the fifth list.

## ISP search results

All searches and aliases return the same eight-item List:

| Position | Content |
| --- | --- |
| 1 | Selected ISPs |
| 2 | ISP count |
| 3 | Feynman graph with layout menu |
| 4 | Selected physical propagators |
| 5 | Loop momenta / LbL order |
| 6 | Input-to-selected momentum rules |
| 7 | Additional information |
| 8 (Last) | Five input lists for the representation |

`BaikovLBLISPs` searches loop bases and orders. `CompleteLBLISPs` constructs
ISPs for the specified propagators and left-to-right loop order without that
optimization scan. Necessary shifting can still change the routing; LbL tries
to preserve the input basis and announces graph-based basis changes.
`BaikovStdISPs` completes the Standard scalar-product basis.

```wl
stdISPData = BaikovStdISPs[internal, external, propagators, replacements];
standardIntegral = StandardBaikov @@ Last[stdISPData];
```

Use `Last[ispData]` to pass the final five-list input bundle to a representation function. Factorized subgraphs use the same calls and are combined internally.

## Representations and Details

`LbLBaikov` and `StandardBaikov` return expressions in Baikov variables with
evaluated Gram determinants and no extra simplification. Their Details functions
return `{graph, namedExpression, grams, prefactor, variables, matrixEquation,
definitions}`. Item 7 retains all physical/ISP definitions in original `x[i]` order.

`"GramForm"` changes Details item 3: `"Names"` (default), `"Matrices"`,
`"Polynomials"`, `"Rules"`, or `"Powers"`. Named and matrix views do not
compute determinants. Use `Factor` or `Simplify` separately if desired.

## ISP masses and linear propagators

Use `"ISPMassMode" -> "Massive"` for mass-assigned propagator-like ISPs;
the default is `"Massless"`. Standard also requires
`"ISPRepresentation" -> "Propagator"`. Physical masses are unchanged.
Standard inherits the unique mass of a homogeneous completed cycle. LbL uses
the next loop after removing processed-loop original edges and includes earlier
ISPs. Zero is a mass value; ambiguity gives an independent auxiliary mass.

Enable `"LinearPropagators" -> True` on both the search and representation.
This mode supports at most two velocity directions and one transfer direction.
Standard generates dot-product ISPs; LbL uses quadratic polygon and velocity
ISPs. Only the quadratic graph is drawn. Massive ISP assignment is unavailable
in this mode. `Examples/LinearPropagators.nb` includes a four-loop example.

## Cuts and checks

```wl
BaikovCut[integral, {x[1]}, "PropagatorPowers" -> {x[1] -> 2}]
BaikovMaximalCut[integral]
```

Cut powers default to 1. Maximal Cut excludes ISPs using saved metadata. For
handwritten expressions, supply its physical-variable list or count explicitly.
Only naive residues are implemented; no `2 Pi I` is inserted.

`CheckLBLBaikov` and `CheckStandardBaikov` check exact Gram substitution without
determinants. Invalid graph inputs ask for every edge and external leg; other
construction failures report `The Baikov representation could not be constructed.`

See `Usage.nb` and `Examples/AdditionalExamples.nb`. Large gallery searches and
explicit determinants are optional. The package is tested on Wolfram Language
15.0 on macOS ARM64; other platforms have not been verified. `SelfTest.wls` is a
short environment check. The bundled ISP algorithms retain their provenance in
`Kernel/ISP/PROVENANCE.md`.
