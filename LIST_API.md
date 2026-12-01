# BaikovForge 0.2 List API

```wl
integral = LbLBaikov[internal, external, propagators, replacements, isps];
details = LbLBaikovDetails[internal, external, propagators, replacements, isps];
```

`integral` is the former `result[1,2]`: the full expression in Baikov variables,
with raw Gram determinant values substituted and no extra simplification.
`StandardBaikov` and `StandardBaikovDetails` follow the same convention.

| Position | Details entry |
| --- | --- |
| `[[1]]` | Feynman graph with the layout menu |
| `[[2]]` | Complete expression with named Gram determinants |
| `[[3]]` | Gram pairs, reference before loop/full |
| `[[4]]` | Prefactor |
| `[[5]]` | Independent Baikov integration variables |
| `[[6]]` | Affine scalar-product matrix equation |
| `[[7]]` | All physical propagator and ISP definitions |

Details defaults to named Grams without computing their determinants. Its
`"GramForm"` option changes entry 3 to `"Polynomials"`, `"Matrices"`, `"Rules"`
or `"Powers"`. For example:

```wl
gramDetails = LbLBaikovDetails[internal, external, propagators, replacements,
  isps, "GramForm" -> "Polynomials"];
gramDetails[[3, 1, 2]]  (* First loop Gram polynomial. *)
```

## ISP results

```wl
ispData = BaikovLBLISPs[internal, external, propagators, replacements];
integral = LbLBaikov @@ Last[ispData];
```

LBL/fixed search returns 11 entries: the former nine numbered views, additional
information, then the five representation input lists. Standard search returns
5 entries: count, ISPs, graph, additional information, then input lists.
Use `Last[ispData]` instead of the old `ispData["Arguments"]`.

Ordinary and factorized graphs use the same calls:

```wl
stdISPData = BaikovStdISPs[internal, external, propagators, replacements];
integral = StandardBaikov @@ Last[stdISPData];
```

Subgraph detection, boundary completion, per-subgraph ISP searches and the
combination of results are internal. Users do not need to extract components,
relabel coordinates or multiply separate results. The same applies to direct
`LbLBaikov` / `StandardBaikov` calls with user-supplied ISPs. The usual Details
functions and seven List positions work for both cases; item 3 lists the Grams.
Original x[i] indices, masses and physical denominator powers are retained.

The second-last ISP item retains optional diagnostics as
`{basis, components, validation, search, treeFactor}` for compatibility.
A basis is `{loopOrder, independentExternalMomenta, commonScalarProducts}`;
a component is `{name, basis, globalISPs, globalDefinitions, physicalEdgeIDs,
productRules, localArguments}`. Reading these fields is not part of construction.
A powered ISP or numerator outside the product Gram coordinates fails rather
than being silently omitted.
Validation/search records and public checker reports are `{key, value}` rows.
Failures emit an English message and return `$Failed`.

## Cuts

```wl
details[[7]]
BaikovCut[integral, {x[1]}, "PropagatorPowers" -> {x[1] -> 2}]
BaikovMaximalCut[integral]
```

Main expression constructors store physical-propagator provenance separately
in a List cache. Maximal Cut uses this metadata and excludes ISPs. Handwritten,
modified, or ambiguously classified expressions require an explicit physical
variable list or count. No physical labels are inferred by scanning `x[i]`.
The derivative prescription and absence of `2 Pi I` are unchanged.

## Implementation

Runtime records, validation state, caches and the bundled ISP engine use actual
Lists rather than native Associations. A record stores a tag, its key list and
its value list; this distinguishes empty records from empty vectors without
changing system `List` or `Association` definitions. Key access is implemented
by local functions. No formatting disguise or external original package is used.
The mathematical algorithms retain exact scalar-product linear algebra and the
shared determinant-free ISP acceptance checks.

The 0.1 notebooks remain in the development tree with their manual content
unchanged. Use `QuickStartLists.nb` and `UsageLists.nb` in that tree. Distributions
ship these current notebooks as `QuickStart.nb` and `Usage.nb`.

## Loop shifts and graph orientation

LbL first checks for a physical propagator with momentum `+k` or `-k` for
each loop, after graph validation. Mass offsets are allowed. Missing squares
first use external-only translations, preserving the previous behavior.

If that is insufficient, LbL retains the first corresponding physical edge for each existing pure
loop square as a chord, completes the remaining chords from the physical graph,
and verifies that their complement is a spanning forest. The resulting exact
unimodular loop-basis change can mix loops and include external offsets. It is
applied simultaneously to propagators, ISPs and an optional numerator. Existing
pure-loop origins, edge identities, masses, x[i] indices and loop-list order are
retained. Caller inputs are not modified; exact inverse and all-edge round trips
are verified. The successful public call prints:

> Loop-momentum shifting was applied using a graph-based chord selection.

For example, `{k1^2-mm,(k1-k2)^2-mm}` is normalized with
`k1Old=k1New`, `k2Old=k1New+k2New`, yielding `{k1^2-mm,k2^2-mm}`.
Read `details[[7]]` for the actual definitions. No extra function or option is
required. LBL ISP searches apply required normalization before counting/searching
and return the actual selected five-list bundle; `CompleteLBLISPs` still uses
one ordered configuration after normalization.

If a valid unimodular chord routing cannot be found, the `::shift` error is:

> A spanning-tree loop-momentum routing could not be constructed. Please adjust the momentum assignments of the propagators.

Graph-input errors retain precedence. Other construction failures remain generic.
Standard does not require this LbL preprocessing.

All public graph views use the same presentation helper. Planar cores are
rotated toward the coordinate axes. A complete single four-cycle core is drawn
as an exact square, with external leaves extending outward from its corners.
The saved raw graph, edge identities, colors, arrows and tooltips are retained.
Other planar cores receive only a rigid rotation; nonplanar components retain
their chosen layout coordinates. This does not promise an orthogonal embedding
for every planar topology. The existing layout menu remains available.

ISP searches take four input lists and reject the former empty fifth placeholder.
The returned argument bundle still has five lists for the representation functions.
QuickStart contains the essential calls. Examples/UserExamples.nb retains the fifteen examples from the test notebook. Expensive
large-graph searches and explicit determinant substitutions are marked optional.

Scattering examples use massless on-shell external legs. For four legs,
s=(a+b)^2 and t=(a+c)^2 for the displayed independent momenta a,b,c, with
u=(b+c)^2=-s-t. Five- and six-leg examples use pair invariants and eliminate
the final pair so that the negative-sum external leg is also null. Two-point
functions retain p^2=s. Internal masses and physical propagator signs are unchanged.
LbL applies necessary shifts while trying to preserve the input loop basis.
CompleteLBLISPs also performs required routing normalization. QuickStart and
Usage include Massive ISP examples; Standard requires propagator-like ISPs.
Physical propagator inputs retain the Q^2-m^2 convention.

## Baikov representations with linear propagators

Enable `"LinearPropagators" -> True` on the ISP search and representation call:

```wl
ispData = BaikovLBLISPs[internal, external, propagators, replacements,
  "LinearPropagators" -> True];
integral = LbLBaikov[Sequence @@ Last[ispData], "LinearPropagators" -> True];
details = LbLBaikovDetails[Sequence @@ Last[ispData], "LinearPropagators" -> True];

stdISPData = BaikovStdISPs[internal, external, propagators, replacements,
  "LinearPropagators" -> True];
stdIntegral = StandardBaikov[Sequence @@ Last[stdISPData], "LinearPropagators" -> True];
stdDetails = StandardBaikovDetails[Sequence @@ Last[stdISPData],
  "LinearPropagators" -> True, "GramForm" -> "Matrices"];
```

Searches keep four positional lists; no reference ISP list is supplied.
`CompleteLBLISPs` completes the supplied routing/order after required
normalization. Standard completes the full internal/external scalar-product
basis and returns **dot-product ISPs only**, without momentum polygons or
propagator-like representatives. Its `"ISPRepresentation"` is `Automatic` or
`"DotProduct"`. LBL retains massless quadratic polygon representatives plus
velocity dot products (`Automatic` or `"Propagator"`). Physical masses remain.

Velocities (at most two) are inferred from linear matter denominators, with one
transfer direction. A missing opposite transfer leg is added. Only the quadratic
propagators and transfer legs form the displayed Feynman graph. Every physical
quadratic and linear denominator is retained in original x[i] order and is
transformed together under routing changes. Velocity kinematic rules are kept
separate from the quadratic graph parser.

LBL includes direct and inherited velocities in its ordered Grams. The automatic
search minimizes their total rank deficiency over labelled chord bases and loop
orders. Standard uses the full Gram of all loops and independent external vectors,
including the velocities. Both constructors apply the same signed ordinary-SP
Jacobian, Pi/Gamma normalization, original physical powers, ISP powers and
numerator conventions as the ordinary representation. No additional measure
phase is inserted and fractional powers are not split or simplified.

The main functions return the complete expression with evaluated Gram determinants,
without extra simplification. Details preserves seven List items: graph, named
expression, Grams, prefactor, independent variables, affine substitution matrix,
and all physical/ISP definitions. Named and matrix Details queries do not evaluate
Gram determinants. GramForm also accepts Polynomials, Rules and Powers. All
physical quadratic and linear powers retain their original indices; ISP powers
default to zero. Cut provenance distinguishes physical denominators from ISPs.

Search List positions are unchanged. Additional information remains
`{basis, components, validation, search, treeFactor}`. Search rows include
QuadraticGrams, CompleteGrams, DirectVelocities, VelocitySets, InheritanceParents,
Ranks, StageISPCounts, QuadraticISPs and VelocityISPs. CheckLBLBaikov and
CheckStandardBaikov accept the same LinearPropagators option and validate exact
Gram-entry substitution without computing Gram determinants or assembling an
integral. Representation construction reads the selected routing directly and
does not repeat the basis search. See `Examples/LinearPropagators.nb`.

## Zero total Gram powers in cuts

Before a nonempty Cut, identical saved Gram factors are grouped using their
unexpanded matrix data. A zero total affine exponent is removed before any
required determinant evaluation or zero substitution. This avoids removable
`0^0` artifacts without simplifying Gram polynomials or the complete expression.
The main returned expression and uncancelled powers are unchanged. Handwritten
products without metadata receive only outer-factor affine zero-power cleanup;
no recursive polynomial simplification or `PowerExpand` is introduced. Empty
Cut lists retain the exact original expression. Noncancelling Grams that degenerate only on a cut retain the naive behavior.

## Affine Cut constraints and repeated propagators

Cuts of package-generated expressions use the saved affine map from original
physical/ISP labels to the independent Baikov coordinates. All physical
propagators at the same pole contribute once to its total pole order, including
unselected duplicate aliases. Sparse power overrides still refer to labels in
the requested Cut list; construction powers retain the unit physical baseline.
For example, two identical denominators give a double-pole residue.

If x[2]=x[1]+m1^2-m2^2, cutting x[2] uses x[1]=m2^2-m1^2. Cutting both
with unequal masses reports `BaikovCut::incompatible`. Relations making masses
equal should be supplied before construction. General compatible independent
affine cuts retain the signed coordinate Jacobian and denominator scales.
Dependent nonparallel pole intersections report `BaikovCut::constraints`;
no automatic blow-up or residue-order analysis is introduced. Fresh constructors
retain the required provenance; arbitrary modified expressions cannot supply
missing affine metadata. Gram degeneracy arising only on a cut (N-004) is
unchanged and retains the existing naive prescription.
