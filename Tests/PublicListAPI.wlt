If[ !MemberQ[$Packages, "BaikovForge`"], Get[FileNameJoin[{DirectoryName[DirectoryName[$TestFileName]], "BaikovForge.wl"}]]]; ;
listArgs = {{k}, {p, -p}, {k^2 - m^2, (k + p)^2 - m^2}, {p^2 -> s}, {}}; ;
listLBL = LbLBaikov @@ listArgs; listSTD = StandardBaikov @@ listArgs; ;
listDetails = LbLBaikovDetails @@ listArgs; listStdDetails = StandardBaikovDetails @@ listArgs; ;
VerificationTest[{FreeQ[{listLBL, listSTD}, _Association | _LBLResult | _StandardResult | k], listLBL === listSTD}, {True, True}, TestID -> "main-functions-return-explicit-baikov-expressions"]; ;
VerificationTest[Block[{BaikovForge`LBL`Private`$legacyListAPI = True}, {listLBL === (LbLBaikov @@ listArgs)[1, 2], listSTD === (StandardBaikov @@ listArgs)[1, 2]}], {True, True}, TestID -> "main-expressions-match-previous-explicit-gram-query-exactly"]; ;
VerificationTest[{Head[listDetails], Length[listDetails], Head[First[listDetails]], listDetails[[5]], listDetails[[7]], Head[listDetails[[6]]], FreeQ[listDetails, _Association]}, {List, 7, FeynmanGraphView, {x[1], x[2]}, {x[1] -> k^2 - m^2, x[2] -> (k + p)^2 - m^2}, LBLMatrixEquation, True}, TestID -> "details-seven-positions-use-standard-list-part-access"]; ;
VerificationTest[{Length[listStdDetails], listStdDetails[[3]], listStdDetails[[4]] === listDetails[[4]]}, {7, {{{GExt[p], (2-D)/2}, {G[k, p], (D-3)/2}}}, True}, TestID -> "standard-details-follow-the-same-seven-position-layout"]; ;
VerificationTest[Module[{calls = 0, d}, Block[{BaikovForge`LBL`Private`intDet}, BaikovForge`LBL`Private`intDet[___] := (calls++; Throw["UnexpectedDet"]); d = LbLBaikovDetails @@ listArgs]; {calls, Length[d]}], {0, 7}, TestID -> "named-details-do-not-evaluate-gram-determinants"]; ;
VerificationTest[Module[{calls = 0, d}, Block[{BaikovForge`LBL`Private`intDet}, BaikovForge`LBL`Private`intDet[___] := (calls++; Throw["UnexpectedDet"]); d = StandardBaikovDetails[Sequence @@ listArgs, "GramForm" -> "Matrices"]]; {calls, Dimensions[d[[3,1,2]]]}], {0, {2, 2}}, TestID -> "matrix-details-reuse-stored-arrays-without-determinants"]; ;
VerificationTest[Module[{d = LbLBaikovDetails[Sequence @@ listArgs, "GramForm" -> "Polynomials"], r}, r = LbLBaikovDetails[Sequence @@ listArgs, "GramForm" -> "Rules"]; {Dimensions[d[[3]]], (listDetails[[2]] /. Flatten[r[[3]], 1]) === listLBL}], {{1, 2}, True}, TestID -> "polynomial-and-rule-details-reconstruct-the-explicit-expression"]; ;
VerificationTest[Module[{d = LbLBaikovDetails[Sequence @@ listArgs, "GramForm" -> "Powers"]}, Last /@ d[[3]]], {(2 - D)/2, (D - 3)/2}, TestID -> "gram-power-details-preserve-the-expression-exponents"]; ;
listISPs = BaikovLBLISPs @@ Take[ReplacePart[listArgs, 5 -> {}], UpTo[4]]; ;
VerificationTest[{Head[listISPs], Length[listISPs], Length[Last[listISPs]] === 5 && Length[Last[listISPs][[3]]] === 2, FreeQ[listISPs, _Association], LbLBaikov @@ Last[listISPs] === listLBL}, {List, 8, True, True, True}, TestID -> "lbl-isp-list-unified-eight-items-and-ends-with-input-bundle"]; ;
listStdISPs = BaikovStdISPs @@ Take[listArgs, UpTo[4]]; ;
VerificationTest[And@@Table[Module[{data=fn@@Take[listArgs,4]},
 Length[data]===8 && Last[data]===data[[8]] && Length[Last[data]]===5 &&
 Length[data[[7]]]===8 && data[[5]]===Last[data][[1]] &&
 Last[data][[2]]===listArgs[[2]] && Last[data][[4]]===listArgs[[4]] &&
 data[[1]]===Last[data][[5]] && data[[4]]===Last[data][[3]]],
 {fn,{BaikovLBLISPs,BaikovStdISPs,CompleteLBLISPs,BaikovLBLISPData,BaikovStdISPData}}],True,
 TestID->"all-public-isp-routines-and-aliases-keep-arguments-last-and-information-seventh"];
VerificationTest[And@@Table[With[{function=fn},StringContainsQ[ToString[MessageName[function,"usage"]],"Last[ispData]"]],
 {fn,{BaikovLBLISPs,BaikovStdISPs,CompleteLBLISPs,FindBaikovISPs}}],True,
 TestID->"public-isp-help-documents-last-input-bundle"];
VerificationTest[{Head[listStdISPs], Length[listStdISPs], Last[listStdISPs] === listArgs, StandardBaikov @@ Last[listStdISPs] === listSTD}, {List, 8, True, True}, TestID -> "standard-isp-list-unified-eight-items-and-ends-with-input-bundle"]; ;
VerificationTest[Module[{d = CompleteLBLISPs @@ Take[listArgs, UpTo[4]]}, {Length[d], d[[5]], Last[d][[1]]}], {8, {k}, {k}}, TestID -> "fixed-routing-isp-results-use-the-same-list-interface"]; ;
VerificationTest[Module[{d = BaikovLBLISPs[{k1, k2}, {}, {k1^2 - mm1, k2^2 - mm2}, {}], r}, r = LbLBaikov @@ Last[d]; {Length[d[[7,2]]], Length[Last[d]], FreeQ[r, _Association | k1 | k2], d[[7,2,1,2,1]], d[[7,2,2,3]]}], {2, 5, True, {k1}, {}}, TestID -> "factorized-lbl-components-return-list-bases-and-ready-to-use-arguments"]; ;
VerificationTest[Module[{d = BaikovStdISPs[{k1, k2}, {}, {k1^2 - mm1, k2^2 - mm2}, {}], c, r}, c = d[[7,2]]; r = (StandardBaikov @@ Last[#1] & ) /@ c; {Length[Last[d]]===5, Length[c], AllTrue[r, FreeQ[#1, _Association | k1 | k2] & ]}], {True, 2, True}, TestID -> "factorized-standard-retains-components-and-ready-to-use-parent-inputs"]; ;
VerificationTest[Module[{r = CheckLBLBaikov @@ listArgs, s = CheckStandardBaikov @@ listArgs}, {ListQ[r], ListQ[s], MemberQ[r, {"Verified", True}], FreeQ[{r, s}, _Association]}], {True, True, True, True}, TestID -> "public-checkers-return-key-value-rows-as-lists"]; ;
VerificationTest[Module[{setup = PrepareLBL @@ listArgs}, {Head[setup], FreeQ[setup, _Association], Head[BaikovForge`LBL`Private`$gramValueCache]}], {List, True, List}, TestID -> "internal-setup-and-gram-cache-store-lists"]; ;
VerificationTest[Module[{f = Sqrt[1 + x[3] + x[1]*x[6]]/(x[1]*x[2]*x[3]*x[6])}, {BaikovCut[f, {x[1], x[3], x[6]}, "PropagatorPowers" -> {x[3] -> 2}], BaikovMaximalCut[f, {x[1], x[2], x[3], x[6]}, "PropagatorPowers" -> {x[3] -> 2}]}], {1/(2*x[2]), 1/2}, TestID -> "scalar-expression-cuts-retain-both-required-regressions"]; ;
VerificationTest[BaikovMaximalCut[listLBL, 2] === BaikovMaximalCut[listSTD, 2], True, TestID -> "main-expression-maximal-cut-uses-explicit-physical-count"]; ;
VerificationTest[StandardBaikov[{k1, k2}, {p,-p}, {k1^2,k2^2,(k1+k2+p)^2}, {p^2->s}, {}], $Failed, {StandardBaikov::failed}, TestID -> "public-incomplete-standard-input-emits-generic-error-and-failed"]; ;
VerificationTest[LbLBaikov[{k}, {p}, {k^2}, {}, {}], $Failed, {LbLBaikov::graph}, TestID -> "public-invalid-graph-retains-the-dedicated-input-error"]; ;
VerificationTest[StandardBaikovDetails[{k}, {p, -p}, {k^2, (k + p)^2}, {}, {}, "GramForm" -> "Unknown"], $Failed, {StandardBaikovDetails::failed}, TestID -> "unknown-details-gram-form-is-rejected"]; ;
VerificationTest[GraphQ[Normal[listDetails[[1]]]], True, TestID -> "public-details-graph-retains-standard-normal-accessor"]; ;
VerificationTest[Block[{BaikovForge`LBL`Private`$legacyListAPI = True}, FreeQ[BaikovLBLISPs @@ Take[listArgs, UpTo[4]], _Association]], True, TestID -> "isp-engine-and-acceptance-records-contain-no-native-associations"]; ;
VerificationTest[{DownValues[List], UpValues[List], DownValues[Association]}, {{}, {}, {}}, TestID -> "list-backend-does-not-redefine-system-data-containers"]; ;
VerificationTest[BaikovMaximalCut[listLBL] === BaikovMaximalCut[listLBL, 2], True, TestID -> "expression-only-main-results-retain-automatic-maximal-cut-provenance"]; ;
VerificationTest[Module[{f = LbLBaikov[Sequence @@ listArgs, "PropagatorPowers" -> {2, 3}]}, BaikovCut[f, {x[1]}, "PropagatorPowers" -> {x[1] -> 2}] === BaikovCut[listLBL, {x[1]}, "PropagatorPowers" -> {x[1] -> 2}]], True, TestID -> "expression-only-cuts-normalize-configured-physical-powers-from-list-metadata"]; ;
VerificationTest[Module[{a, b, r}, a = StandardBaikov[Sequence @@ listArgs, "PropagatorPowers" -> {1, 1}]; b = StandardBaikov[{k}, {p, -p}, {k^2 - m^2}, {p^2 -> s}, {(k + p)^2 - m^2}, "PropagatorPowers" -> {1}, "ISPPowers" -> {1}]; r = Quiet[BaikovMaximalCut[a]]; {a === b, BaikovForge`ListData`rFailureQ[r], FreeQ[BaikovMaximalCut[a, 2], x[_Integer]]}], {True, True, True}, TestID -> "ambiguous-identical-expressions-require-explicit-cut-propagators"]; ;
Null;
uprightArgs = {{k}, {p1, p2, -p1, -p2}, {k^2, (k + p1)^2, (k + p1 + p2)^2, (k + p2)^2}, {}, {}}; ;
uprightDetails = LbLBaikovDetails @@ uprightArgs; ;
uprightRaw = Normal[uprightDetails[[1]]]; ;
uprightModes = First /@ BaikovForge`LBL`Private`graphLayoutChoices[uprightRaw]; ;
uprightAxisQ[g_Graph] := Module[{vs = VertexList[g], xy = GraphEmbedding[g], core, pairs}, core = BaikovForge`LBL`Private`graphCycleCore[SimpleGraph[UndirectedGraph[g]]]; pairs = List @@@ EdgeList[core]; AllTrue[pairs, Function[e, With[{v = xy[[First[FirstPosition[vs, e[[1]]]]]] - xy[[First[FirstPosition[vs, e[[2]]]]]]}, Min[Abs[v]] < 10^(-10) && Norm[v] > 10^(-8)]]]]; ;
VerificationTest[AllTrue[uprightModes, uprightAxisQ[BaikovForge`LBL`Private`graphWithLayout[uprightRaw, #1]] & ], True, TestID -> "box-core-is-exactly-axis-aligned-in-every-layout-mode"]; ;
VerificationTest[AllTrue[uprightModes, Function[mode, With[{g = BaikovForge`LBL`Private`graphWithLayout[uprightRaw, mode]}, VertexList[g] === VertexList[uprightRaw] && EdgeList[g] === EdgeList[uprightRaw] && Options[g, EdgeShapeFunction] === Options[uprightRaw, EdgeShapeFunction]]]], True, TestID -> "upright-layout-preserves-all-tagged-edges-and-custom-drawing-functions"]; ;
VerificationTest[AllTrue[uprightModes, Function[mode, Module[{g, vs, xy, core, center, outward}, g = BaikovForge`LBL`Private`graphWithLayout[uprightRaw, mode]; vs = VertexList[g]; xy = GraphEmbedding[g]; core = VertexList[BaikovForge`LBL`Private`graphCycleCore[SimpleGraph[UndirectedGraph[g]]]]; center = Mean[xy[[(First[FirstPosition[vs, #1]] & ) /@ core]]]; outward[v_] := Module[{a, i, j}, a = First[AdjacencyList[UndirectedGraph[g], v]]; i = First[FirstPosition[vs, v]]; j = First[FirstPosition[vs, a]]; Norm[xy[[i]] - center] > Norm[xy[[j]] - center]]; AllTrue[Complement[vs, core], outward]]]], True, TestID -> "box-external-legs-point-outward-after-square-alignment"]; ;
VerificationTest[Module[{g = CycleGraph[6], xy, z}, xy = (RotationMatrix[0.27] . #1 & ) /@ {{0, 0}, {2, 0}, {2, 1}, {2, 2}, {0, 2}, {0, 1}}; z = BaikovForge`LBL`Private`graphUprightCoordinates[g, xy]; Max[Abs[Flatten[Table[Norm[xy[[i]] - xy[[j]]] - Norm[z[[i]] - z[[j]]], {i, 6}, {j, 6}]]]] < 10^(-10)], True, TestID -> "general-planar-core-alignment-is-a-rigid-rotation"]; ;
VerificationTest[Module[{g = CompleteGraph[{3, 3}], xy}, xy = GraphEmbedding[g]; BaikovForge`LBL`Private`graphUprightCoordinates[g, xy] === xy], True, TestID -> "nonplanar-embeddings-are-not-forced-into-a-planar-orientation"]; ;
VerificationTest[Module[{std, lbl, fixed, views}, std = BaikovStdISPs @@ Take[uprightArgs, UpTo[4]]; lbl = BaikovLBLISPs @@ Take[uprightArgs, UpTo[4]]; fixed = CompleteLBLISPs @@ Take[uprightArgs, UpTo[4]]; views = {uprightDetails[[1]], (StandardBaikovDetails @@ uprightArgs)[[1]], std[[3]], lbl[[3]], fixed[[3]]}; AllTrue[views, Function[v, uprightAxisQ[BaikovForge`LBL`Private`graphWithLayout[Normal[v], "SpringElectricalEmbedding"]]]]], True, TestID -> "lbl-standard-and-all-isp-views-share-upright-box-coordinates"]; ;
Null;
unshiftableArgs = {{k, l}, {}, {(k + l)^2, (k - l)^2}, {}, {l^2}}; ;
VerificationTest[LbLBaikov @@ unshiftableArgs, $Failed, {LbLBaikov::shift}, TestID -> "unshiftable-lbl-routing-asks-for-propagator-momentum-reassignment"]; ;
VerificationTest[LbLBaikovDetails @@ unshiftableArgs, $Failed, {LbLBaikovDetails::shift}, TestID -> "unshiftable-details-use-the-same-dedicated-routing-error"]; ;
VerificationTest[CheckLBLBaikov @@ unshiftableArgs, $Failed, {CheckLBLBaikov::shift}, TestID -> "lightweight-lbl-check-preserves-the-unshiftable-routing-diagnostic"]; ;
VerificationTest[Module[{messages, r}, Block[{$MessageList = {}, $DiagnosticPrinting = False}, r = LbLBaikov @@ unshiftableArgs; messages = $MessageList; ]; {r, Length[messages]}], {$Failed, 1}, {LbLBaikov::shift}, TestID -> "routing-error-remains-visible-with-disabled-printing-and-a-semicolon"]; ;
VerificationTest[LbLBaikov[{k, l}, {p}, {k^2, (k + l)^2}, {}, {}], $Failed, {LbLBaikov::graph}, TestID -> "graph-input-error-retains-precedence-over-unshiftable-routing"]; ;
VerificationTest[Module[{r = StandardBaikovDetails[{k,l},{},{k^2,(k+l)^2},{},{l^2}]}, ListQ[r] && Length[r] === 7], True, TestID -> "standard-does-not-reject-a-routing-for-missing-pure-loop-squares"]; ;
VerificationTest[Module[{failure, wrapped}, failure = BaikovForge`ListData`rFailure["NotSpanningTreeRouting", BaikovForge`ListData`rMake[]]; wrapped = BaikovForge`ListData`rFailure["SearchRepresentationValidationFailed", BaikovForge`ListData`rMake["Cause" -> failure]]; BaikovForge`LBL`Private`representationFailureMessage[FindBaikovISPs, wrapped]], Null, {FindBaikovISPs::shift}, TestID -> "final-isp-failure-preserves-an-explicit-unshiftable-cause"]; ;

(* ISP searches accept four positional lists; expression constructors retain five. *)
VerificationTest[Length[BaikovLBLISPs[{k},{p,-p},{k^2,(k+p)^2},{p^2->s}]],8,
 TestID->"lbl-isp-search-takes-four-input-lists"];
VerificationTest[Length[BaikovStdISPs[{k},{p,-p},{k^2,(k+p)^2},{p^2->s}]],8,
 TestID->"standard-isp-search-takes-four-input-lists"];
VerificationTest[Length[CompleteLBLISPs[{k},{p,-p},{k^2,(k+p)^2},{p^2->s}]],8,
 TestID->"fixed-lbl-search-takes-four-input-lists"];
VerificationTest[BaikovLBLISPs[{k},{p,-p},{k^2,(k+p)^2},{p^2->s},{}],$Failed,
 {FindBaikovISPs::failed},TestID->"old-empty-isp-placeholder-is-rejected"];
VerificationTest[BaikovStdISPs[{k},{p,-p},{k^2,(k+p)^2},{p^2->s},{DP[k,p]}],$Failed,
 {FindBaikovISPs::failed},TestID->"removed-standard-isp-input-is-rejected"];
VerificationTest[CompleteLBLISPs[{k},{p,-p},{k^2,(k+p)^2},{p^2->s},{}],$Failed,
 {FindBaikovISPs::failed},TestID->"removed-fixed-routing-isp-placeholder-is-rejected"];
VerificationTest[Module[{d=BaikovLBLISPData[{k},{p,-p},{k^2,(k+p)^2},{p^2->s},
 "ISPRepresentation"->"DotProduct"]},Length[d]===8 && Length[Last[d]]===5],True,
 TestID->"four-input-alias-preserves-options-and-five-list-output-bundle"];
VerificationTest[Module[{d=BaikovStdISPData[{k},{p,-p},{k^2,(k+p)^2},{p^2->s},
 "ISPRepresentation"->"Propagator"]},Length[d]===8 && Length[Last[d]]===5],True,
 TestID->"four-input-standard-alias-preserves-options"];

VerificationTest[Module[{a,d,expected},
 a={{k1,k2},{p1,p2,p4,-p1-p2-p4},
 {k1^2,(k1+p1)^2,(k2+p1)^2,(k1-k2)^2,(k2+p1+p4)^2,(k1-p2)^2},
 {p1^2->0,p2^2->0,p4^2->0,p1 p2->s/2,p1 p4->t/2,p2 p4->-(s+t)/2},
 {k2 p1,k2 p2}};
 d=LbLBaikovDetails@@a;
 expected={x[1]->k1^2,x[2]->(k1+p1)^2,x[3]->k2^2,
 x[4]->(k1-k2+p1)^2,x[5]->(k2+p4)^2,x[6]->(k1-p2)^2};
 {Take[d[[7]],6]===expected,Length[d[[7]]]}],{True,8},
 TestID->"two-loop-tutorial-shifts-only-the-missing-loop-square"];
VerificationTest[Module[{cases,scatter},
 cases=Get[FileNameJoin[{DirectoryName[DirectoryName[$TestFileName]],"Examples","ExampleCases.wl"}]];
 scatter=Select[cases,Length[#[[3]]]>=4&];
 And@@Flatten[Table[Expand[Expand[leg^2]/.c[[5]]]===0,
  {c,scatter},{leg,c[[3]]}]]],True,
 TestID->"all-scattering-example-legs-including-the-dependent-leg-are-null"];
VerificationTest[Module[{root,good,bad},
 root=DirectoryName[DirectoryName[$TestFileName]];
 Get[FileNameJoin[{root,"Examples","ExampleGallery.wl"}]];
 good=examplePropagatorInputString[(k+p)^2-m^2,{k}];
 bad=examplePropagatorInputString[m^2-(k+p)^2,{k}];
 {ToExpression[good]===(k+p)^2-m^2,bad===$Failed}],{True,True},
 TestID->"example-formatting-keeps-the-kinetic-sign-and-rejects-a-negative-square"];

(* Factorized Standard inputs use one ordinary five-list bundle. *)
productArgs={{k1,k2},{},{k1^2-mm1,k2^2-mm2},{},{}};
productDetails=StandardBaikovDetails@@productArgs;
productExpression=StandardBaikov@@productArgs;
VerificationTest[{productDetails[[3]],productDetails[[5]],productDetails[[7]],
 Together[productExpression-((mm1+x[1])^((D-2)/2)(mm2+x[2])^((D-2)/2)/
 (Gamma[D/2]^2 x[1]^BaikovPower[1] x[2]^BaikovPower[2]))]===0},
 {{{{1,(1-D)/2},{G1[k1],(D-2)/2}},{{1,(1-D)/2},{G2[k2],(D-2)/2}}},{x[1],x[2]},
 {x[1]->k1^2-mm1,x[2]->k2^2-mm2},True},
 TestID->"standard-two-tadpoles-use-two-local-grams-and-no-cross-isp"];
VerificationTest[Module[{d=BaikovStdISPs@@Take[productArgs,4]},
 {d[[2]],Length[Last[d]],StandardBaikov@@Last[d]===productExpression,
  FreeQ[d,_Association]}],{0,5,True,True},
 TestID->"standard-factor-search-parent-bundle-is-directly-callable"];
VerificationTest[Module[{calls=0,d,c,search},
 Block[{BaikovForge`LBL`Private`intDet},
  BaikovForge`LBL`Private`intDet[___]:=(calls++;Throw["UnexpectedGramDeterminant"]);
  d=StandardBaikovDetails@@productArgs;c=CheckStandardBaikov@@productArgs;
  search=BaikovStdISPs@@Take[productArgs,4]];
 {calls,Length[d],MemberQ[c,{"Verified",True}],Length[Last[search]]}],{0,7,True,5},
 TestID->"standard-factor-details-check-and-search-do-not-evaluate-gram-determinants"];
VerificationTest[Module[{d=StandardBaikovDetails[Sequence@@productArgs,"GramForm"->"Matrices"],
 r=StandardBaikovDetails[Sequence@@productArgs,"GramForm"->"Rules"],p},
 p=StandardBaikovDetails[Sequence@@productArgs,"GramForm"->"Powers"];
 {d[[3]],(productDetails[[2]]/.Flatten[r[[3]],1])===productExpression,
 Last/@p[[3]]}],{{{{},{{mm1+x[1]}}},{{},{{mm2+x[2]}}}},True,{(D-2)/2,(D-2)/2}},
 TestID->"standard-factor-details-matrices-rules-and-powers-share-the-combined-state"];
VerificationTest[Module[{a=StandardBaikov[Sequence@@productArgs,"PropagatorPowers"->{1,1}],b},
 b=StandardBaikov[Sequence@@productArgs,"PropagatorPowers"->{2,3}];
 {Together[b x[1] x[2]^2-a]===0,
 BaikovMaximalCut[b]===BaikovMaximalCut[a,2]}],{True,True},
 TestID->"standard-factor-cuts-preserve-original-powers-and-physical-provenance"];
VerificationTest[Module[{a=StandardBaikov[Sequence@@productArgs,"PropagatorPowers"->{1,1}],b},
 b=StandardBaikov[Sequence@@productArgs,"PropagatorPowers"->{1,1},
 "NormalizationConvention"->"ExplicitPhase","PhaseConventionFactor"->I];
 Together[b-I a]===0],True,
 TestID->"standard-factor-phase-convention-is-applied-once-to-the-product"];
VerificationTest[Module[{d,f},
 d=StandardBaikovDetails[{k1,k2},{},{(k1+k2)^2-mm1,k2^2-mm2},{},{}];
 f=StandardBaikov[{k1,k2},{},{(k1+k2)^2-mm1,k2^2-mm2},{},{}];
 {Length[d[[3]]],d[[5]],d[[7]],f===productExpression}],
 {2,{x[1],x[2]},{x[1]->(k1+k2)^2-mm1,x[2]->k2^2-mm2},True},
 TestID->"standard-factor-construction-supports-mixed-unimodular-loop-routing"];
productManualArgs={{k1,k2,k3},{p,-p},
 {k1^2,k2^2,(k1+k2+p)^2,k3^2},{p^2->s},{k1 p,k2 p}};
VerificationTest[Module[{d=StandardBaikovDetails@@productManualArgs,c},
 c=CheckStandardBaikov@@productManualArgs;
 {d[[3]],d[[5]],d[[7]]===Thread[Array[x,6]->Join[productManualArgs[[3]],productManualArgs[[5]]]],
 MemberQ[c,{"Verified",True}]}],
 {{{{G1Ext[p],(2-D)/2},{G1[k1,k2,p],(D-4)/2}},{{1,(1-D)/2},{G2[k3],(D-2)/2}}},Array[x,6],True,True},
 TestID->"standard-manual-factor-isps-cover-local-grams-and-retain-global-coordinate-ids"];
VerificationTest[StandardBaikov@@ReplacePart[productManualArgs,5->{k1 p}],$Failed,
 {StandardBaikov::failed},TestID->"standard-factor-missing-local-isp-emits-only-the-generic-error"];
VerificationTest[Module[{d=BaikovStdISPs@@Take[productManualArgs,4],f},
 f=StandardBaikov@@Last[d];
 {d[[2]],Length[Last[d][[5]]],FreeQ[f,k1|k2|k3|_Association],
 Length[(StandardBaikovDetails@@Last[d])[[3]]]}],{2,2,True,2},
 TestID->"standard-factor-search-merges-nonzero-local-isps-into-the-ordinary-input-bundle"];
VerificationTest[Module[{d,f,eq},
 d=StandardBaikovDetails@@ReplacePart[productManualArgs,5->{k1 p+k2 p,k1 p-k2 p}];
 f=StandardBaikov@@ReplacePart[productManualArgs,5->{k1 p+k2 p,k1 p-k2 p}];eq=d[[6]];
 {Length[d[[5]]],FreeQ[f,k1|k2|k3],
 Together[DP[k1,p]/.Thread[eq[[1]]->(eq[[2]].eq[[3]]+eq[[4]])]] === (x[5]+x[6])/2}],
 {6,True,True},TestID->"standard-factor-coordinate-map-allows-affine-combinations-of-local-directions"];
VerificationTest[Module[{d=StandardBaikovDetails[{k1,k2},{p1,p2,-p1-p2},
 {k1^2,(k1+p1+p2)^2,k2^2},{p1^2->0,p2^2->0,p1 p2->s/2},{},"GramForm"->"Matrices"]},
 {Length[d[[3]]],Dimensions[d[[3,1,2]]],Dimensions[d[[3,2,2]]],d[[5]]}],
 {2,{2,2},{1,1},Array[x,3]},
 TestID->"standard-factors-use-the-independent-composite-boundary-not-all-parent-external-vectors"];
VerificationTest[Module[{d,f},
 d=StandardBaikovDetails[{k1,k2},{p,-p},
 {k1^2,(k1+p)^2,k2^2,(k2+p)^2,p^2},{p^2->s},{}];
 f=StandardBaikov[{k1,k2},{p,-p},
 {k1^2,(k1+p)^2,k2^2,(k2+p)^2,p^2},{p^2->s},{}];
 {d[[5]],Last[d[[7]]],!FreeQ[f,BaikovPower[5]],FreeQ[f,x[5]]}],
 {Array[x,4],x[5]->p^2,True,True},
 TestID->"standard-factor-tree-propagator-remains-a-physical-denominator-with-its-original-power"];
VerificationTest[Module[{d=StandardBaikovDetails[{k1,k2},{},
 {k1^2-mm1,k2^2-mm2,k1^2-mm1},{},{}],f},
 f=StandardBaikov[{k1,k2},{},{k1^2-mm1,k2^2-mm2,k1^2-mm1},{},{}];
 {d[[5]],Length[d[[7]]],!FreeQ[f,BaikovPower[3]],FreeQ[f,x[3]]}],
 {{x[1],x[2]},3,True,True},
 TestID->"standard-factor-dependent-physical-edges-keep-their-original-denominator-powers"];
VerificationTest[StandardBaikov@@ReplacePart[productManualArgs,2->{p}],$Failed,
 {StandardBaikov::graph},TestID->"standard-factor-graph-errors-precede-local-isp-validation"];
VerificationTest[Module[{d=StandardBaikovDetails[Sequence@@productArgs,"Dimension"->dim,
 "GramForm"->"Powers"]},Last/@d[[3]]],{(dim-2)/2,(dim-2)/2},
 TestID->"standard-factor-powers-respect-the-actual-dimension-option"];
VerificationTest[Module[{d=StandardBaikovDetails[Sequence@@productArgs,"Numerator"->k1^2+k2^2],f},
 f=StandardBaikov[Sequence@@productArgs,"Numerator"->k1^2+k2^2];
 Together[f-productExpression (mm1+mm2+x[1]+x[2])]===0],True,
 TestID->"standard-factor-general-numerator-uses-the-saved-affine-coordinate-map"];
VerificationTest[StandardBaikov[Sequence@@productArgs,"Numerator"->k1 k2],$Failed,
 {StandardBaikov::failed},TestID->"unrepresented-mixed-angular-numerators-are-not-silently-discarded"];
VerificationTest[Module[{a,d,f},
 a={{k1,k2,k3},{},{k1^2-mm1,k2^2-mm2,k3^2-mm3},{},{}};
 d=BaikovStdISPs@@Take[a,4];f=StandardBaikov@@Last[d];
 {d[[2]],Length[(StandardBaikovDetails@@Last[d])[[3]]],
 FreeQ[f,k1|k2|k3],Sort[DeleteDuplicates[Cases[f,BaikovPower[_],Infinity]]]}],
 {0,3,True,Array[BaikovPower,3]},
 TestID->"three-standard-tadpole-factors-retain-distinct-gram-and-power-indices"];
VerificationTest[StandardBaikov[{k1,k2},{},{k1^2-mm1,k2^2-mm2},{},{k1 k2},
 "ISPPowers"->{1}],$Failed,{StandardBaikov::failed},
 TestID->"nonzero-mixed-angular-isp-powers-cannot-be-silently-discarded"];
VerificationTest[Module[{a,d,raw},
 a={{k1,k2},{p1,p2,p3,-p1-p2-p3},
 {k1^2,(k1+p1)^2,(k1+p1+p2)^2,k2^2,(k2+p3)^2,(k2-p1-p2)^2},
 {p1^2->0,p2^2->0,p3^2->0,p1 p2->s/2,p1 p3->t/2,p2 p3->-(s+t)/2},{}};
 d=StandardBaikovDetails@@a;
 raw=StandardBaikovDetails[Sequence@@a,"GramForm"->"Matrices"];
 {Length[d[[3]]],d[[5]],Dimensions/@raw[[3,All,2]],FreeQ[StandardBaikov@@a,k1|k2]}],
 {2,Array[x,6],{{3,3},{3,3}},True},
 TestID->"factorized-triangles-use-their-own-local-external-planes"];

(* Graph-based LbL chord completion uses the existing public entry points. *)
publicChordArgs={{k1,k2},{p,-p},{k1^2-mm,(k1-k2)^2-mm},{p^2->s},{}};
VerificationTest[Module[{f=LbLBaikov@@publicChordArgs},
 {FreeQ[f,k1|k2|_LBLResult|_Association],
 Together[f-((mm+x[1])^((D-2)/2)(mm+x[2])^((D-2)/2)/
  (Gamma[D/2]^2 x[1]^BaikovPower[1] x[2]^BaikovPower[2]))]===0}],{True,True},
 TestID->"public-chord-fallback-constructs-the-reported-two-tadpole-density"];
VerificationTest[Module[{d=LbLBaikovDetails@@publicChordArgs},
 {Length[d],d[[3]],d[[5]],d[[7]]}],
 {7,{{{1,(1-D)/2},{G1[k1],(D-2)/2}},{{1,(1-D)/2},{G2[k2],(D-2)/2}}},{x[1],x[2]},
 {x[1]->k1^2-mm,x[2]->k2^2-mm}},
 TestID->"public-chord-details-retain-the-seven-list-positions-and-original-labels"];
VerificationTest[Module[{log={},d},Block[{Print=(AppendTo[log,{##}]&)},
 d=LbLBaikovDetails@@publicChordArgs];
 {Count[log,{"Loop-momentum shifting was applied using a graph-based chord selection."}],
 Count[log,{"Factorized subgraphs were detected."}]}],{1,1},
 TestID->"graph-chord-shifting-announcement-appears-once-per-public-construction"];
VerificationTest[Module[{d=BaikovLBLISPs@@Take[publicChordArgs,4]},
 {d[[2]],Length[d],Last[d][[3]],FreeQ[LbLBaikov@@Last[d],k1|k2]}],
 {0,8,{k1^2-mm,k2^2-mm},True},
 TestID->"public-minimum-isp-search-keeps-the-ordinary-workflow-after-chord-shifting"];
VerificationTest[Module[{d=CompleteLBLISPs@@Take[publicChordArgs,4]},
 {d[[2]],d[[5]],d[[6]],Last[d][[3]]}],
 {0,{k1,k2},{k1->k1,k2->k1+k2},{k1^2-mm,k2^2-mm}},
 TestID->"public-fixed-isp-search-exposes-the-actual-normalized-propagators-and-routing"];
VerificationTest[Module[{c=CheckLBLBaikov@@publicChordArgs},
 {MemberQ[c,{"Verified",True}],MemberQ[c,{"GraphChordShiftingApplied",True}]}],
 {True,True},TestID->"public-lightweight-checker-reports-successful-chord-normalization"];
VerificationTest[Module[{a=publicChordArgs,b=publicChordArgs,f},
 f=LbLBaikov@@a;{a===b,BaikovMaximalCut[f]===BaikovMaximalCut[f,2]}],{True,True},
 TestID->"chord-normalization-does-not-mutate-caller-inputs-or-lose-maximal-cut-metadata"];
VerificationTest[Module[{f=LbLBaikov@@publicChordArgs,n},
 n=LbLBaikov[Sequence@@publicChordArgs,"Numerator"->(k1-k2)^2];
 Together[n-(mm+x[2]) f]===0],True,
 TestID->"public-numerator-uses-the-original-momentum-routing-under-chord-shifting"];
