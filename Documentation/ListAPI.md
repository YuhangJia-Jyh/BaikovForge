# Public List interfaces

`LbLBaikov[internal,external,propagators,replacements,isps,options]` and
`StandardBaikov[...]` return the complete expression directly, without extra
simplification. Their Details functions return seven List items:

| Position | Details result |
| --- | --- |
| 1 | Feynman graph |
| 2 | Named-Gram expression |
| 3 | Per-stage `{Gram, power}` pairs |
| 4 | Prefactor |
| 5 | Independent Baikov variables |
| 6 | Affine scalar-product matrix equation |
| 7 | Current propagator and ISP definitions |

`"GramForm"` selects Names, Matrices, Polynomials, Rules or Powers for item 3.
The default Names form is `{{{referenceGram,power},{loopGram,power}},...}`.
Powers are read from the saved representation, including zero exponents; no
determinants are evaluated. The other forms retain their existing layouts.
A surviving saved Gram that becomes zero on a nonempty Cut reports
`BaikovCut::zerogram` and retains the naive result.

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
automatically selects `"Propagator"` when `"ISPRepresentation"` is omitted or
`Automatic`; an explicit `"DotProduct"` conflicts with Massive mode.
Standard propagator-like completion collects valid removable-edge candidates and
minimizes `{maximum loop support,total loop support,total momentum terms}`.
The search rows in item 7 report `CoordinateSelectionCost` and
`CoordinateSelectionOptimal`. Existing `SearchOptions` limits, including
`MaxPhysicalCandidateTests`, bound graph validation; a budget-limited valid
result can retain an unproven coordinate optimum. ISP counts still follow exact
rank deficiency, and mass assignment uses the saved completion graphs.
`"LinearPropagators" -> True` is opt-in on searches, constructors and checkers;
Standard generates dot-product ISPs, and Massive mode is unavailable.
Automatic LbL search assigns loop names to chords in natural name order
(`k2` before `k10`). It minimizes the ISP count, then compares chord supports
by loop and external momenta in name order and compares integration orders.
Physical edge indices break ties between equal chord supports and remain
attached to the original propagators. The search rows include
`SelectedChordIndices`. Rearranging the input loop list gives the same
selected routing and ISPs. `CompleteLBLISPs` follows the supplied loop order,
and an explicit `"LoopOrders"` option restricts the automatic search.

See [QuickStart](../QuickStart.nb), [Usage](../Usage.nb) and
[additional examples](../Examples/AdditionalExamples.nb).

Massive ISP assignment follows the article's cycle rule for Standard and its
ordered next-loop rule for LbL, including earlier ISPs. Zero masses are retained;
nonunique or unavailable mass evidence gives an independent auxiliary mass.
