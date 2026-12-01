# BaikovForge 0.2 — List API test release

Extract the ZIP and open `QuickStart.nb`. Start with a fresh Mathematica kernel.
No installation, Python, Internet connection, or original source package is
needed. Keep `BaikovForge.wl` and `Kernel/` together.

```wl
Get[FileNameJoin[{NotebookDirectory[], "BaikovForge.wl"}]];
integral = LbLBaikov[internal, external, propagators, replacements, isps];
details = LbLBaikovDetails[internal, external, propagators, replacements, isps];
```

`integral` is the full expression in Baikov variables. All Gram determinants
are substituted without an extra simplification step. Standard uses
`StandardBaikov` and `StandardBaikovDetails` with the same inputs.

| Details position | Content |
| --- | --- |
| `details[[1]]` | Feynman graph with the layout menu |
| `details[[2]]` | Expression with named Gram determinants |
| `details[[3]]` | Reference and loop/full Gram pairs |
| `details[[4]]` | Prefactor |
| `details[[5]]` | Independent Baikov variables |
| `details[[6]]` | Scalar-product matrix equation |
| `details[[7]]` | All current propagator and ISP definitions |

Details does not evaluate Gram determinants by default. Its `"GramForm"`
option can be `"Polynomials"`, `"Matrices"`, `"Rules"`, or `"Powers"` to change
item 3. See `Usage.nb` and `LIST_API.md` for examples.

## Automatic ISPs

```wl
ispData = BaikovLBLISPs[internal, external, propagators, replacements];
integral = LbLBaikov @@ Last[ispData];
details = LbLBaikovDetails @@ Last[ispData];
```

LBL returns eleven List items: the former nine numbered views, additional
information, then the representation inputs. Standard's `BaikovStdISPs`
returns five items: count, ISPs, graph, additional information, inputs.
`CompleteLBLISPs` uses the LBL layout and fixes the supplied routing/order.

Factorized graphs use exactly the same calls. The functions detect subgraphs,
complete their boundary momenta, search for ISPs and combine the representations
internally. No component extraction, coordinate relabeling or manual product
is required.

```wl
ispData = BaikovStdISPs[internal, external, propagators, replacements];
integral = StandardBaikov @@ Last[ispData];
```

If ISPs are supplied manually, use the ordinary five-list `LbLBaikov` or
`StandardBaikov` call. Details keeps the same seven positions. The original
x[i] indices and physical denominator powers are retained.
See `Examples/FactorizedISPs.nb` for both workflows.

## Cuts

```wl
details[[7]]
BaikovCut[integral, {x[1]}, "PropagatorPowers" -> {x[1] -> 2}]
BaikovMaximalCut[integral]
```

Main constructors retain physical-propagator metadata in a separate List cache.
Maximal Cut uses that metadata and excludes ISPs. For handwritten, modified,
or ambiguously classified expressions, supply the physical variable list or
count explicitly. No physical labels are inferred from all `x[i]` atoms.
Only the naive derivative residue prescription is implemented; no `2 Pi I`
is inserted. See `Examples/Cuts.nb`.

Before a nonempty Cut, identical saved Gram factors are grouped using their
unexpanded matrix data. A zero total affine exponent is removed before any
required determinant evaluation or zero substitution. This avoids removable
`0^0` artifacts without simplifying Gram polynomials or the complete expression.
The main returned expression and uncancelled powers are unchanged. Handwritten
products without metadata receive only outer-factor affine zero-power cleanup;
no recursive polynomial simplification or `PowerExpand` is introduced. Empty
Cut lists retain the exact original expression. Noncancelling Grams that degenerate only on a cut retain the naive behavior.

## Inputs and errors

Supply every physical propagator edge, including duplicates, as `Q^2-m^2` or
`Q^2`. List all incoming external legs using your independent momenta. Their
sum must vanish. Scalar kinematics go in `replacements`. LBL uses the supplied
left-to-right loop order; Standard uses the loop set. Automatic ISP searches
use four input lists and do not accept an empty ISP placeholder.

Successful constructors print brief factorization/dependence notices and, when
needed, a graph-chord shifting notice. LbL first tries external translations.
If insufficient, it retains existing pure-square physical chords and completes
the remaining chords using a spanning forest. The verified unimodular change
transforms all propagators, ISPs and an optional numerator, retaining x[i]
indices, masses and loop-list order. No extra function or option is required.
Graph errors ask to check all physical edges and external legs. If no admissible
chord routing can be found, the routing error asks users to adjust momentum
assignments. Other construction failures print `The Baikov representation could not be constructed.`
and return `$Failed`.

## Testing

```wl
Get[FileNameJoin[{NotebookDirectory[], "SelfTest.wls"}]]
```

The optional smoke test returns `{allPassed, passedCount, failedCount}`.
This snapshot was tested on Wolfram Language 15.0, macOS ARM64; other platforms
have not been verified. Report issues with all five inputs, the command, and
`$Version`.

Runtime records, caches and the ISP engine use actual Lists. No system data
container definitions are modified. This is a breaking interface change from
0.1: use `[[i]]` for Lists and `Last[ispData]` for the input bundle.

ISP searches take four input lists and reject the former empty fifth placeholder.
The returned argument bundle still has five lists for the representation functions.
QuickStart contains the essential calls. Examples/UserExamples.nb retains the fifteen examples from the test notebook. Expensive
large-graph searches and explicit determinant substitutions are marked optional.

## Kinematic conventions in examples

Four-leg scattering examples use massless on-shell legs, with s=(a+b)^2,
t=(a+c)^2 and u=(b+c)^2=-s-t for the displayed independent momenta a,b,c.
The negative-sum leg is also massless. Five- and six-leg examples impose the
corresponding pair-invariant sum relation. Two-point examples retain p^2=s;
vacuum graphs require no external kinematics. Internal masses are retained.
LbL applies necessary shifts while trying to preserve the input loop basis.
CompleteLBLISPs performs required routing normalization too; any graph-based
basis change is announced. QuickStart and Usage show Massive ISP assignment.
Physical propagator input text is kept in the Q^2-m^2 convention.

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
