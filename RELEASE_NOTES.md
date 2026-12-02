# BaikovForge 0.2.0-test.19 — 2026-12-02

- Restored the representation input bundle as the final item of every public
  ISP search and alias. The eight positions are now {isps,count,graph,propagators,
  loopOrder,transformation,additionalInformation,arguments}. Use Last[ispData];
  additional information is item 7. The seven-item Details layout is unchanged.
- Updated help, QuickStart, Usage, all current example notebooks, README,
  self-test and public regression scripts. Retained notebook cells and options.
- Retained the optimized List grouping and graph matching, mass prescriptions,
  fixed-routing scope, linear-propagator mode and mathematical algorithms.
- The article Usage files and PDF are carried forward unchanged.

# BaikovForge 0.2.0-test.18 — 2026-12-02

- Group List records once, preserving exact keys and first-occurrence order.
  Feynman-graph reconstruction uses a local index for matching canonical
  momentum keys instead of repeatedly scanning every group.
- Retained the candidate vertices, incidence constraints, routing, ISP counting,
  polygon selection and exact Gram checks. No Association containers were added.
- Added grouping regressions and a mandatory 180-second fixed-routing ISP
  completion check for the five-loop cube with five external legs. The three
  previously bounded large gallery cases now have 180-second workflow limits,
  recorded alongside their individual results.
- Public interfaces and notebook examples are unchanged. The article and its
  Usage copies are carried forward unchanged.

# BaikovForge 0.2.0-test.17 — 2026-12-01

- Aligned auxiliary ISP masses with article Section 5.1.2. Standard uses actual
  completed cycles and inherits only one compatible homogeneous-cycle mass.
  LbL uses the next loop after removing processed-loop original edges, including
  masses of previously introduced ISPs. Zero is retained as a mass value.
- Missing or nonunique mass evidence gives an independent auxiliary mass.
  Physical edge masses, ISP counts, selected momenta and public List positions
  are unchanged. Masses remain outside the rank and Gram-completion search.
- Added regressions for mixed/zero masses, parallel cycles, sequential ISP mass
  inheritance, introduction order and determinant-free mass-assigned searches.
- Updated Usage, QuickStart and package documentation. The article and its
  Usage copies are carried forward unchanged.

# BaikovForge 0.2.0-test.16 — 2026-12-01

- Loading prints the requested styled package description and developer names.
- All ISP searches now return {isps,count,graph,propagators,loopOrder,
  transformation,arguments,additionalInformation}. Use item 7 for representation
  inputs; Last now returns the additional information. Details remains unchanged.
- Clarified that CompleteLBLISPs completes the specified propagators and loop
  order, without an optimization scan, after any necessary shifting.
- QuickStart uses the three-loop triple-cross family. Usage and all examples
  use the new indices. Renamed the independent gallery to AdditionalExamples;
  examples no longer refer to a personal notebook.
- Added end-to-end mass-assignment regressions and exercised the gallery
  configurations with shared Gram checks. Linear-propagator regressions and the
  four-loop example retain their existing exact construction checks.
- The article Usage and PDF are carried forward unchanged.

# BaikovForge 0.2.0-test.15 — 2026-12-01

- Loading BaikovForge prints the package version and points to
  `?LbLBaikov` and `?FindBaikovISPs` for help.

# BaikovForge 0.2.0-test.14 — 2026-11-29

- Shortened QuickStart to the essential calls and moved the unchanged extended
  gallery to Examples/UserExamples.nb. Full reference material stays in Usage.
- Reduced shifting notes to the basis-preserving preference and clarified that
  CompleteLBLISPs can still require routing normalization.
- Added runnable Massive ISP options for LBL and Standard, including Standard's
  Propagator representation requirement. Physical masses are unchanged.
- Removed the zero-Gram-power cancellation documentation subsection. Cut
  computation, shifting and mass-assignment algorithms are unchanged.
- The article Usage and its PDF are retained unchanged.

# BaikovForge 0.2.0-test.13 — 2026-11-29

- Renamed the explicit opt-in switch to `"LinearPropagators" -> True` throughout
  ISP searches, Gram checkers, complete representations and Details functions.
  Its default remains False. Function names, argument lists, List positions,
  mathematical algorithms and Cut behavior are unchanged.
- Updated public help, Usage, QuickStart, README and the dedicated
  `Examples/LinearPropagators.nb` notebook. The feature scope remains at most
  two velocity directions and one transfer direction; this rename does not
  broaden the supported input class. The article Usage is retained unchanged.
- Updated runtime module names, diagnostics and regression/example scripts to
  the linear-propagator terminology. Calls must use the new option spelling.

# BaikovForge 0.2.0-test.12 — 2026-11-25

- Cut now maps original dependent propagator labels to saved independent Baikov
  coordinates. Repeated physical denominators give one pole whose order is the
  sum of all matching physical powers, with the existing unit baseline and
  sparse original-label overrides. Selecting any duplicate alias finds the same
  pole. All original edge definitions remain unchanged.
- Mass-shifted denominators are cut at their affine roots. Incompatible
  simultaneous conditions report ::incompatible before Gram evaluation.
  Compatible independent affine conditions retain the signed residue Jacobian
  and all denominator scales. Nonnormal dependent pole intersections report
  ::constraints instead of guessing an order of residues.
- Residues rebuild the regular density from saved numerator/normalization and
  Gram data, avoiding a whole-integrand algebraic cancellation. Independent
  ordinary cuts and handwritten-expression behavior remain unchanged. Fresh
  constructions refresh matching cached provenance after a package reload.
- Added duplicate-edge, mass-shift, higher-pole, scale, numerator, factorized,
  gravitational and constraint-error regressions. N-004 remains unchanged:
  Gram degeneration only on the cut follows the original naive prescription.
- Usage and QuickStart document the same interfaces and new dependent-label
  behavior. The article Usage and PDF remain unchanged.

# BaikovForge 0.2.0-test.11 — 2026-11-25

- Fixed BUG-001 in nonempty BaikovCut/BaikovMaximalCut: identical Gram factors
  with zero total affine exponent now cancel before determinant evaluation and
  zero substitution. Main scalar expressions retain their unsimplified form.
- Main-expression Cut provenance now retains a lightweight named-Gram source.
  Cuts use saved matrices and cached Gram values, with no polynomial comparison
  or whole-expression Together/Simplify step added for this cancellation.
  Simultaneous row/column permutations of a Gram share the same factor.
- Handwritten products without metadata receive only outer-factor affine
  zero-power cleanup. Complex powers are not split; uncancelled factors and
  normalization conventions are preserved. Empty cuts are unchanged.
- Added exact two-loop maximal/partial/higher-pole regressions and checks that
  cancelled determinants and polynomial simplifications are never evaluated.
  This change does not resolve dependent-coordinate cuts or noncancelling
  Gram degeneracies that arise only on the cut.
- Package Usage and QuickStart document the cancellation and include a minimal
  known-answer example. The article Usage and PDF are carried forward unchanged.

# BaikovForge 0.2.0-test.10 — 2026-11-25

- Gravitational mode now supports the complete LbLBaikov and StandardBaikov
  expressions and their seven-item Details Lists. Enable the same explicit
  Gravitational option on searches and representations. Ordinary defaults and
  output positions are unchanged.
- Standard gravitational ISP search completes the full common scalar-product
  basis using dot products only. It no longer constructs propagator-like ISPs
  or calls the momentum-polygon completion. LBL keeps quadratic polygon ISPs
  and velocity-dot-product ISPs.
- Integral construction reuses the augmented Gram reader, exact affine
  substitution, existing physical/ISP factor builders and normalization.
  Its signed Jacobian is derived from the actual ordinary scalar-product
  measure, retaining all coefficients of the linear propagators. All original
  physical powers, masses, coordinate indices, numerators and Cut provenance
  are preserved.
- Main expressions evaluate the saved Gram determinants without extra
  simplification. Named/matrix Details remain determinant-free; all existing
  GramForm choices are retained. ISP searches still use lightweight exact
  Gram-entry validation and do not assemble the integral during search.
- Usage, QuickStart and the gravitational example demonstrate the complete
  workflow. The four-loop example verifies both LBL and Standard expressions.
  The article Usage and PDF are retained unchanged.

# BaikovForge 0.2.0-test.9 — 2026-11-24

- Added the opt-in string option `"Gravitational" -> True` to ISP searches
  and the shared Gram checkers. The default remains ordinary quadratic graphs.
  Velocities are inferred from linear matter propagators, with one transfer
  direction and at most two velocity directions. A missing opposite transfer
  leg is completed automatically.
- The quadratic graph supplies the original ordered counting and closed momentum
  polygons. Direct and inherited velocities augment its Grams. Exact ranks of
  all quadratic and linear propagators determine the total extra ISP count.
  All labelled chord bases are retained because velocity insertions can break
  quadratic graph symmetries. Routing transforms every physical denominator.
- Quadratic ISP representatives remain massless and propagator-like; velocity
  ISPs use dot products. All physical edges, masses and coordinate indices are
  retained. Existing List positions and four-list search interfaces are unchanged.
- Search acceptance and CheckLBLBaikov/CheckStandardBaikov use the same exact
  augmented Gram substitution, with no Gram determinants or integral assembly.
  CompleteLBLISPs fixes the supplied order after required normalization.
- This release implements the gravitational ISP/checking stage only. Main
  integral and Details constructors still support ordinary quadratic families.
  Usage, QuickStart and a dedicated example explain this scope. The article
  Usage and PDF are carried forward unchanged.

# BaikovForge 0.2.0-test.8 — 2026-11-23

- LbL still tries external-only loop translations first. When insufficient, it
  fixes the existing pure-loop-square physical edges as chords and completes
  the remaining chords so the complement is a spanning forest. The exact loop
  redefinition is required to be unimodular and is checked in both directions.
- The fallback transforms all propagators, ISPs and an optional numerator,
  retaining physical edge multiplicities, masses, x[i] indices and loop-list
  order. Successful public calls print one English graph-chord shifting notice.
- LBL ISP searches normalize before their count/search and return the actual
  selected five-list input bundle. CompleteLBLISPs evaluates one ordered
  configuration after any required normalization. Routing maps compose back
  to every original physical edge; no extra public function or option is added.
- Graph errors retain precedence. If no admissible routing is found, the shift
  error asks users to adjust propagator momentum assignments. Other failures
  keep the generic representation error. Standard requires no LbL shifting.
- Package Usage and QuickStart include the reported two-loop example. The
  article Usage and PDF remain unchanged.

# BaikovForge 0.2.0-test.7 — 2026-11-20

- Simplified the factorized-graph examples to use the ordinary input variables
  and existing public functions. Automatic search returns the usual input
  bundle; direct representation accepts the usual user-supplied ISP list.
- Removed component extraction and intermediate factor-specific variables from
  the main notebook workflows. Decomposition, boundary completion, per-factor
  ISP construction and product assembly remain internal.
- QuickStart, Usage and the dedicated example show both LBL and Standard with
  the same calls as ordinary graphs. Runtime algorithms and List positions are
  unchanged. The article Usage and PDF are retained unchanged.

# BaikovForge 0.2.0-test.6 — 2026-11-19

- Factorized Standard ISP searches now return a verified ordinary five-list
  input bundle. Use StandardBaikov @@ Last[stdISPData] without manually
  constructing and relabeling component expressions.
- StandardBaikov and StandardBaikovDetails detect incidence factors for direct
  inputs as well, including manually supplied ISPs. They use each factor's
  own external/full Gram and form their product. Tree denominators, original
  x[i] indices, physical powers and Cut provenance are retained.
- Shared determinant-free validation checks the local Gram substitutions.
  Named and matrix Details remain determinant-free; the explicit constructor
  evaluates raw determinants without an extra simplification pass.
- Details and ISP List positions are unchanged. Component information remains
  available for inspection. QuickStart, Usage and factorized examples describe
  the unified workflow. The article Usage is retained unchanged.

# BaikovForge 0.2.0-test.5 — 2026-11-19

- Scattering examples now use massless on-shell external legs. Four-leg examples
  use s,t with u=-s-t; five- and six-leg inputs also impose the null condition
  on the negative-sum external leg. Two-point invariants and internal masses
  are retained. The runtime representation and ISP algorithms are unchanged.
- The shift tutorial now uses the requested two-loop family. Its third physical
  propagator supplies k2Old -> k2New-p1; the six shifted definitions are shown
  separately from the two dot-product ISPs.
- Generated physical propagator inputs are displayed as Q^2-m^2. A negative
  kinetic square is rejected by the documentation formatter instead of having
  its denominator sign silently changed.
- QuickStart, Usage and the article section use the same conventions.

# BaikovForge 0.2.0-test.4 — 2026-11-19

- All public ISP searches and aliases take four input lists. The old empty
  fifth ISP placeholder is rejected. Their final representation argument bundle
  still contains the five lists expected by the representation constructors.
- QuickStart includes fifteen distinct configurations from the supplied test
  notebook. Every external scalar product is assigned a kinematic replacement;
  supplied on-shell conditions are retained. Large fixed-routing searches and
  explicit Gram evaluation cells are clearly marked optional.
- The main automatic-search example and the article Usage now specify complete
  four-leg off-shell kinematics in terms of virtualities, s and t.
- The stable Latest folder contains the verified package, current notebooks,
  shareable archive and synchronized article Usage. Previous Latest contents
  are archived before a refresh.

# BaikovForge 0.2.0-test.3 — 2026-11-17

- LbL external-only shift failures now emit a dedicated routing error asking
  users to adjust the momentum assignments of their propagators. The Details
  and lightweight checking interfaces use the same diagnostic. An ISP failure
  with an explicit final shift cause retains it without exposing rejected trials.
- Physical graph errors retain precedence. ISP incompleteness and other
  unrelated construction failures retain the generic representation error.
- QuickStart and Usage describe the dedicated shift-failure message. The
  representation, ISP algorithms and List layouts remain unchanged.

# BaikovForge 0.2.0-test.2 — 2026-11-11

- All graph views now align planar cores. A single four-cycle is drawn as an
  exact upright square with outward external legs; other planar cores receive
  only a rigid rotation. Nonplanar coordinates are retained. Tagged edges,
  colors, arrows, tooltips and the layout menu remain unchanged.
- The seven-item Details and ISP List interfaces are unchanged.
- QuickStart and Usage explain automatic external-only LbL shifts, their
  restrictions and failure behavior, with a runnable shifted-propagator example
  and the resulting definitions in Details item 7.

## List API retained from test.1

- LbLBaikov and StandardBaikov return the previous explicit-Gram expression
  directly, without a subsequent simplification pass.
- LbLBaikovDetails and StandardBaikovDetails return seven ordinary List entries
  in the agreed order. GramForm selects names, polynomials, matrices, rules,
  or powers for the Gram entry.
- ISP results use Lists and place the representation input bundle last.
  Existing numeric views retain their order, with additional information before
  the final bundle. Factorized LBL inputs remain directly callable.
- Internal records, caches and all bundled ISP modules use actual Lists.
  Local key-access helpers distinguish records from vectors without modifying
  system data containers. Exact rank and Gram-validation algorithms are retained.
- Expression-only constructors retain Cut provenance in a separate List cache.
  Automatic Maximal Cut still excludes ISPs; conflicting provenance requires
  explicit physical labels or a count.
- Current Usage, QuickStart, factorization and Cut notebooks document the new
  interface. Earlier hand-edited source notebooks and previous distributions
  remain preserved separately.

This is a testing snapshot with breaking interface changes. No license or
cross-platform validation claim has been added.
