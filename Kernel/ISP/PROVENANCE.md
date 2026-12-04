# Imported ISP construction algorithms

The original 25 Wolfram Language source files bundled under `Engine/` originate from the
project owner's `BaikovPackageIntegrated/ISPConstruction` source tree.
`ImportManifest.json` records the original and imported SHA-256 hash of every
file. The directory includes the canonical dispatcher, protected legacy
polygon implementation, exact Stage A graph counters and scans, algebraic
dependencies, external-infinity handling, and their relative-file dependencies.

Import transformations are limited to:

- Moving package contexts below `` BaikovForge`ISP`Engine` `` to isolate public names.
- Omitting non-English source comments and translating four legacy text strings.
- Preserving relative imports within the bundled directory.
- Removing the old `ValidateDPxLogic` and `ADPValidateDPxLogic` bodies, and
  redirecting their call protocol to shared current Gram-substitution checks.
- For fixed Stage A rows, using their supplied Gram boundaries directly without
  generating other topological loop bases or orders.

The original search algorithms are retained. `Interface.wl` in this
directory is a new adapter: it preserves edge/mass identity, converts the old
loop-order convention and supports canonical DP output. `CandidateBridge.wl`
only adapts result formats: all acceptance checks call `CheckLBLBaikov` or
`CheckStandardBaikov`, which share the current representation cores and stop
before Gram determinant evaluation. Identical reports are reused at the final
gate within each search.
`FixedRouting.wl` extracts the single ordered-count/polygon path used by
`CompleteLBLISPs`. The adapter does not import
`BaikovPackage.m` or its global-input interface.

To refresh the engine from the same original source tree, run the optional
maintenance importer with that source directory as its argument. This operation
does not modify the source directory and is not part of package installation.


Local extensions to the imported snapshot are retained in the release tree.
`OrderedLoopGramRankCounting.wl` now records complete oriented polygon boundary
ports alongside the independent Gram arguments. The Stage B entry point in
`BaikovISPConstruction.wl` calls the new adapter `PolygonRecovery.wl` after a
rejected rank completion. That adapter searches fixed-order consecutive
sides/diagonals, followed by protected cyclic reorderings, with acceptance
through `CheckLBLBaikov`. It does not change the Stage A count or scan a new
loop basis/order. The legacy unbounded subset allocation is not used by this
recovery. The backend marker forces an older loaded engine to refresh.

The maintenance importer predates these local graph-counting and recovery
extensions. Do not use it to refresh a release in place without porting and
retesting the local extensions. Runtime never invokes the importer. The
manifest retains original/imported hashes and records local-release hashes
separately for modified or additional engine sources.

Package-side `Factorization.wl` now splits incidence cycle-space factors before
calling the imported search. It completes each local boundary, adapts independent
external directions and global coordinate labels, and validates each completion
with the existing representation-core checker. The bundled engine sources and
their hashes are unchanged by this preprocessing module.

## List runtime (0.2)

The imported algorithms now store records and caches as tagged Lists, with
local access/mutation helpers in Kernel/ListData.wl. Native data containers
are not used by the runtime. Fully qualified dependency names keep the
original load contexts explicit. Original and imported hashes above remain
historical provenance; ImportManifest.json adds ListRuntimeSHA256 hashes.
The 0.1 source snapshot is preserved in the maintainer's Archives directory.

## Article-aligned auxiliary masses

Engine/MassAssignment.wl implements Section 5.1.2's completed-cycle Standard
prescription and next-loop LbL prescription, including earlier generated ISPs
and zero masses. BaikovISPConstruction.wl passes its accepted completion history
to that module after the momenta and rank target have been selected. Counting,
physical graph acceptance and Gram substitution remain the original algorithms.

## Standard candidate pools

`Engine/StandardCompletionPool.wl` collects rank-increasing candidates across
removable edges and admissible completion sectors. It orders solutions by
maximum loop support, total loop support, and momentum term count. Optimistic
linear-rank bounds, ordered physical-certificate caches and the existing graph
validation budget bound the search. Selected ISPs are replayed through their
completion sectors before the unchanged `MassAssignment.wl` assigns masses.
The momentum-polygon LbL implementation and the shared Gram checker are retained.
