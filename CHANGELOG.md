# Changelog

## 0.2.0-test.28 — 2026-12-14

- Make automatic LbL ISP searches with linear propagators independent of the
  input loop list order. Resolve equal ISP counts using chord supports and
  integration orders based on natural momentum name order.
- Preserve the user's order for fixed LbL completion and respect explicitly
  allowed orders in automatic searches.

## 0.2.0-test.27 — 2026-12-06

- Pair each default Details Gram name with its exact saved exponent, preserving
  stage grouping, zero powers and all other GramForm layouts.
- Report one English `::zerogram` diagnostic when an uncancelled saved Gram
  vanishes on a nonempty cut. Retain the naive result and reuse cached values
  for ordinary and affine-coordinate cuts, without extra simplification.
- Synchronize Usage, QuickStart and regression examples.

## 0.2.0-test.26 — 2026-12-04

- Pool rank-increasing Standard propagator-like ISP candidates across removable
  edges and compare maximum loop support, total loop support and momentum terms.
- Retain alternative physical witnesses, exact rank bounds, ordered validation
  caches and the existing graph-test budget. Report coordinate selection costs
  and whether optimality was established.
- Replay selected completion sectors through the unchanged mass-assignment code.
  LbL polygon selection and the shared Gram-substitution checks are retained.

## 0.2.0-test.25 — 2026-12-04

- Ordinary Standard ISP searches automatically use propagator-like coordinates
  when Massive mode is selected and ISPRepresentation is omitted or Automatic.
  Explicit DotProduct/Massive conflicts and linear-mode restrictions are retained.
- Accept already-complete Standard families, including vacuum factors, through
  the shared graph/Gram checks without invoking the legacy completion backend.
- Keep nonzero-ISP selection, graph completion and mass rules unchanged.

## 0.2.0-test.24 — 2026-12-02

- Display quadratic ISPs using the overall momentum sign with fewer negative
  terms, with deterministic tie breaking. Cover massive and massless ISP views.
- Preserve stored expressions, edge directions, linear propagator signs,
  coordinate definitions and mass assignment. Add display round-trip regressions.

## 0.2.0-test.23 — 2026-12-02

- Use Georgia for the loading-banner title, retaining its 20-point bold style.

## 0.2.0-test.22 — 2026-12-02

- List Hjalte Frellesvig before Yuhang Jia in the loading banner, author credits,
  software citation and license. Runtime mathematics and interfaces are unchanged.

## 0.2.0-test.21 — 2026-12-02

- Display massive propagator-like ISPs as momentum squared minus mass
  squared in Notebook output. Explain the Loop-by-Loop processing order
  beside CompleteLBLISPs in QuickStart and Usage.
- Display independent auxiliary masses as indexed mu parameters and expose
  them as BaikovISPMass[i] for substitutions.

## 0.2.0-test.20 — 2026-12-02

- Prepare the public repository with an MIT license, software citation metadata,
  contribution instructions and issue templates.
- Add reproducible regression sources and a repository-structure CI check.
- Replace development-oriented release records with this concise changelog.
  Generated manifests remain in downloadable distributions; local verification
  reports and machine-specific paths are excluded from the public source tree.
- Preserve all runtime algorithms, function calls, List positions and notebook
  examples from 0.2.0-test.19. This remains a prerelease.

## 0.2.0-test.19 — 2026-12-02

- ISP search results use
  `{isps,count,graph,propagators,loopOrder,transformation,extra,arguments}`.
  Pass `Last[ispData]` to a representation function.
- Synchronize help, QuickStart, Usage, examples and public regressions.

## 0.2.0-test.18 — 2026-12-02

- Improve List grouping and Feynman-graph momentum matching.
- Add a bounded regression for fixed-routing five-loop cube ISP completion.

## 0.2.0-test.17 — 2026-12-01

- Align auxiliary ISP masses with the completed-cycle Standard rule and ordered
  next-loop LbL rule, including zero masses and previously introduced ISPs.

## Earlier 0.2 testing versions

- Introduce expression-only representation constructors, seven-item Details
  results, four-input ISP searches, and List-based records.
- Add factorized subgraphs, graph-based loop shifts, opt-in linear propagators,
  mass-assigned ISPs and cuts with dependent-propagator provenance.

For earlier changes, see the repository's commit history.
