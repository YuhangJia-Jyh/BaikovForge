(* Hand-computed graph cycles and ordered mass-flow fixtures distinguish the
   article's prescription from the former pure-loop and all-future-loop rules. *)
BaikovForge`LBL`Private`ispLoadEngine[];
articleMassMD=BaikovForge`ISP`Engine`CanonicalMomentumData[{aa,bb,cc},{p1,p2,-p1-p2}];
articleMassParse[props_] := BaikovForge`ISP`Engine`Private`parsePropagatorList[props,articleMassMD];
articleMassRecord[keys___] := BaikovForge`ListData`rMake[keys];
articleMassGet[e_,key_] := BaikovForge`ListData`rGet[e,key];
articleCycleEvent[squares_,ends_] := articleMassRecord["CompletedSector"->squares,
 "PhysicalValidation"->articleMassRecord["SelectedGraphData"->articleMassRecord[
 "InternalEdges"->MapIndexed[articleMassRecord["RelativeIndex"->First[#2],"Ends"->#1]&,ends]]]];
articleStandardAssign[momenta_,props_,events_] := BaikovForge`ISP`Engine`Private`assignStandardCompletionMasses[
 momenta,articleMassParse[props],articleMassRecord["GeneratedPhysicalSectors"->events],"InheritLoopMassOrIndependent"];
articleMassValues[r_] := articleMassGet[#,"MassSquared"]& /@ articleMassGet[r,"Assignments"];
articleTriangle[mA_,mB_] := articleStandardAssign[{aa+bb+p1+p2},
 {aa^2-heavy^2,(aa+bb)^2-mA,(aa+bb+p1)^2-mB},
 {articleCycleEvent[{aa^2,(aa+bb)^2,(aa+bb+p1)^2,(aa+bb+p1+p2)^2},{{1,1},{1,2},{2,3},{3,1}}]}];
articleMu1=Symbol["BaikovForge`ISP`Engine`\[Mu]1"]^2;
articleMu2=Symbol["BaikovForge`ISP`Engine`\[Mu]2"]^2;
VerificationTest[articleMassValues[articleTriangle[m^2,m^2]],{m^2},
 TestID->"article-standard-mass-comes-from-completed-cycle-not-an-unrelated-loop"];
VerificationTest[articleMassValues[articleTriangle[0,0]],{0},
 TestID->"article-standard-inherits-a-homogeneous-massless-cycle"];
VerificationTest[articleMassValues[articleTriangle[m^2,0]],{articleMu1},
 TestID->"article-standard-mixed-zero-and-nonzero-cycle-masses-require-independent-mass"];
VerificationTest[articleMassValues[articleTriangle[m^2,n^2]],{articleMu1},
 TestID->"article-standard-mixed-mass-cycle-does-not-inherit-an-arbitrary-mass"];
VerificationTest[articleMassValues[articleStandardAssign[{aa+bb+p1},
 {aa^2-m^2,bb^2-n^2},
 {articleCycleEvent[{aa^2,bb^2,(aa+bb+p1)^2},{{1,2},{1,2},{1,2}}]}]],{articleMu1},
 TestID->"article-standard-conflicting-parallel-cycles-do-not-determine-a-unique-mass"];
VerificationTest[articleMassValues[articleStandardAssign[{aa+bb+p1},
 {aa^2-m^2,bb^2-m^2},
 {articleCycleEvent[{aa^2,bb^2,(aa+bb+p1)^2},{{1,2},{1,2},{1,2}}]}]],{m^2},
 TestID->"article-standard-equally-massed-parallel-cycles-give-one-compatible-mass"];
VerificationTest[articleMassValues[articleStandardAssign[{aa+p1,aa+p2},
 {aa^2-m^2,(aa+p1+p2)^2-heavy^2},
 {articleCycleEvent[{aa^2,(aa+p1)^2},{{1,2},{1,2}}],
  articleCycleEvent[{(aa+p1)^2,(aa+p2)^2},{{1,2},{1,2}}]}]],{m^2,m^2},
 TestID->"article-standard-later-completed-cycles-inherit-earlier-isp-masses"];
VerificationTest[articleMassValues[articleStandardAssign[{aa+p1+p2},
 {aa^2-m^2,aa^2-n^2,(aa+p1)^2-m^2},
 {articleCycleEvent[{aa^2,(aa+p1)^2,(aa+p1+p2)^2},{{1,2},{2,3},{3,1}}]}]],{articleMu1},
 TestID->"article-standard-does-not-guess-masses-for-ambiguous-original-flow-aliases"];
VerificationTest[Module[{a=articleTriangle[m^2,m^2],source},
 source=articleMassGet[First[articleMassGet[a,"Assignments"]],"MassSource"];
 {articleMassGet[source,"Mode"],Length[articleMassGet[source,"CycleChecks"]]}],
 {"InheritedCompletedCycle",1},TestID->"article-standard-retains-a-concrete-cycle-mass-certificate"];
VerificationTest[articleMassValues[BaikovForge`ISP`Engine`Private`assignStandardCompletionMasses[
 {aa+p1},articleMassParse[{aa^2-m^2}],articleMassRecord[],"Massless"]],{0},
 TestID->"article-standard-explicit-massless-policy-is-preserved"];

articleOrderedProps={aa^2-ma^2,bb^2-mb^2,cc^2-mc^2,(bb+cc)^2-mb^2};
articleOrderedValidation=articleMassRecord["MomentumData"->articleMassMD,"PropagatorData"->articleMassParse[articleOrderedProps]];
articleOrderedResult=articleMassRecord["ForwardLoopOrder"->{aa,bb,cc},
 "OptimalProps"->{aa^2,bb^2,cc^2,(bb+cc)^2},
 "MomentumPolygonReports"->{articleMassRecord["NewDiagonalSquares"->{(bb+cc+p1)^2}],
   articleMassRecord["NewDiagonalSquares"->{(cc+p1)^2}],articleMassRecord["NewDiagonalSquares"->{}]}];
articleOrdered=BaikovForge`ISP`Engine`Private`assignOrderedPolygonISPMasses[
 {bb+cc+p1,cc+p1},articleOrderedResult,articleOrderedValidation];
VerificationTest[articleMassValues[articleOrdered],{mb^2,articleMu2},
 TestID->"article-lbl-uses-the-next-loop-and-includes-earlier-generated-isps"];
VerificationTest[Module[{source},source=articleMassGet[Last[articleMassGet[articleOrdered,"Assignments"]],"MassSource"];
 {articleMassGet[source,"NextLoopMomentum"],articleMassGet[source,"PreviousISPIndices"],
 articleMassGet[source,"AvailableMassSquared"]}],{cc,{1},{mc^2,mb^2}},
 TestID->"article-lbl-records-the-previous-isp-that-prevents-ambiguous-inheritance"];
VerificationTest[Module[{e},e=BaikovForge`ISP`Engine`Private`orderedMassEvidence[
 articleMassParse[{aa^2-heavy^2,bb^2-m^2,cc^2-n^2,(aa+bb)^2-heavy^2}],{},
 {aa,bb,cc},1,{aa,bb,cc}];{articleMassGet[e,"Masses"],articleMassGet[e,"OriginalEdgeIndices"]}],
 {{m^2},{2}},TestID->"article-lbl-excludes-processed-edges-and-ignores-more-distant-future-loops"];
VerificationTest[Module[{r},r=BaikovForge`ISP`Engine`Private`assignOrderedPolygonISPMasses[
 {cc+p1,bb+cc+p1},articleOrderedResult,articleOrderedValidation];
 {articleMassValues[r],articleMassGet[#,"IntroductionStep"]& /@ articleMassGet[r,"Assignments"]}],
 {{articleMu1,mb^2},{2,1}},TestID->"article-lbl-processes-introduction-stages-before-restoring-original-isp-order"];
VerificationTest[Module[{v,r},v=articleMassRecord["MomentumData"->articleMassMD,
 "PropagatorData"->articleMassParse[articleOrderedProps/.{mb->0,mc->0}]];
 r=BaikovForge`ISP`Engine`Private`assignOrderedPolygonISPMasses[{bb+cc+p1,cc+p1},articleOrderedResult,v];articleMassValues[r]],
 {0,0},TestID->"article-lbl-inherits-zero-mass-and-carries-it-to-later-isps"];
VerificationTest[Module[{r,source,v},v=articleMassRecord["MomentumData"->articleMassMD,
 "PropagatorData"->articleMassParse[articleOrderedProps/.mc->0]];
 r=BaikovForge`ISP`Engine`Private`assignOrderedPolygonISPMasses[{bb+cc+p1,cc+p1},articleOrderedResult,v];
 source=articleMassGet[Last[articleMassGet[r,"Assignments"]],"MassSource"];
 {Last[articleMassValues[r]],articleMassGet[source,"AvailableMassSquared"]}],{articleMu2,{0,mb^2}},
 TestID->"article-lbl-does-not-drop-a-zero-mass-in-a-mixed-mass-set"];
VerificationTest[Module[{r},r=BaikovForge`ISP`Engine`Private`assignOrderedPolygonISPMasses[
 {cc+p2},articleMassRecord["ForwardLoopOrder"->{aa,bb,cc},
 "OptimalProps"->{aa^2,bb^2,cc^2,(bb+cc)^2}],articleOrderedValidation];articleMassValues[r]],{articleMu1},
 TestID->"article-lbl-uses-an-independent-mass-if-introduction-stage-is-unavailable"];
VerificationTest[FreeQ[articleOrdered,_Association],True,
 TestID->"article-mass-certificates-retain-tagged-list-runtime-records"];
VerificationTest[Module[{d=BaikovStdISPs[{aa,bb},{p,-p},
 {aa^2,bb^2,(aa+bb+p)^2},{p^2->s},"ISPRepresentation"->"Propagator","ISPMassMode"->"Massive"]},
 AllTrue[d[[1]],Function[e,Expand[e-Total[Cases[If[Head[e]===Plus,List@@e,{e}],q_^2 /; !FreeQ[q,aa|bb]]]]===0]]],True,
 TestID->"article-public-standard-massive-mode-does-not-add-masses-to-uniform-zero-mass-cycles"];
VerificationTest[Module[{calls=0,lblData,standardData},Block[{BaikovForge`LBL`Private`intDet},
 BaikovForge`LBL`Private`intDet[___]:=(calls++;Throw["UnexpectedGramDeterminant"]);
 lblData=CompleteLBLISPs[{aa,bb},{p,-p},{aa^2-m^2,bb^2-m^2,(aa+bb+p)^2-m^2},{p^2->s},"ISPMassMode"->"Massive"];
 standardData=BaikovStdISPs[{aa,bb},{p,-p},{aa^2-m^2,bb^2-m^2,(aa+bb+p)^2-m^2},{p^2->s},
 "ISPRepresentation"->"Propagator","ISPMassMode"->"Massive"]];
 {calls,Length[lblData],Length[standardData]}],{0,8,8},
 TestID->"article-mass-assignment-and-search-do-not-evaluate-gram-determinants"];
