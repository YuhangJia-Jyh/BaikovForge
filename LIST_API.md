# Public List interfaces

`LbLBaikov[internal,external,propagators,replacements,isps,options]` and
`StandardBaikov[...]` return the complete expression directly, without extra
simplification. Their Details functions return seven List items:

| Position | Details result |
| --- | --- |
| 1 | Feynman graph |
| 2 | Named-Gram expression |
| 3 | Gram pairs |
| 4 | Prefactor |
| 5 | Independent Baikov variables |
| 6 | Affine scalar-product matrix equation |
| 7 | Current propagator and ISP definitions |

`"GramForm"` selects Names, Matrices, Polynomials, Rules or Powers for item 3.

## ISP searches

`BaikovLBLISPs`, `CompleteLBLISPs`, `BaikovStdISPs` and their aliases take
`[internal,external,propagators,replacements,options]`, with no empty ISP argument.
All return `{isps,count,graph,propagators,loopOrder,transformation,extra,arguments}`.
Pass `Last[ispData]` to the representation function. Item 7 contains the additional information.

`CompleteLBLISPs` completes the specified propagators and left-to-right loop
order. It does not optimize over bases or orders. Required initial shifting
still applies, with an announced graph-based fallback if necessary.

`extra` is `{basis,components,validation,search,treeFactor,
{masslessISPs,massAssignedISPs},incidence,missingGramProducts}`.
`basis` is `{loops,externalBasis,scalarProducts}`. Components retain
`{name,basis,globalISPs,definitions,edgeIndices,productRules,arguments}`.
Validation and search diagnostics are List rows. Runtime records and caches
are tagged Lists; no System data container is redefined.

`"ISPMassMode" -> "Massive"` enables masses on propagator-like ISPs. Standard
also requires `"ISPRepresentation" -> "Propagator"`.
`"LinearPropagators" -> True` is opt-in on searches, constructors and checkers;
Standard generates dot-product ISPs, and Massive mode is unavailable.

Use `QuickStart.nb`, `Usage.nb` and `Examples/AdditionalExamples.nb`. Development
sources use `QuickStartLists.nb` and `UsageLists.nb`; releases use canonical names.
The private legacy flag exists only for mathematical regression tests.

Massive ISP assignment follows the article's cycle rule for Standard and its
ordered next-loop rule for LbL, including earlier ISPs. Zero masses are retained;
nonunique or unavailable mass evidence gives an independent auxiliary mass.
