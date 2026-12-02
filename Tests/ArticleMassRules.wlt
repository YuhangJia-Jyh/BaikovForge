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
articleMu1=BaikovISPMass[1]^2;
articleMu2=BaikovISPMass[2]^2;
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
VerificationTest[Module[{args,lbl,fixed,std,boxes,displays},
 args={{k1,k2},{p,-p},{k1^2-m1^2,k2^2-m2^2,(k1+k2+p)^2-m1^2},{p^2->s}};
 lbl=BaikovLBLISPs[Sequence@@args,"ISPMassMode"->"Massive"];
 fixed=CompleteLBLISPs[Sequence@@args,"ISPMassMode"->"Massive"];
 std=BaikovStdISPs[Sequence@@args,"ISPRepresentation"->"Propagator","ISPMassMode"->"Massive"];
 displays=Table[boxes=ToBoxes[BaikovISPForm[data],form];
  {Count[boxes,RowBox[{_SuperscriptBox,"-",_SuperscriptBox}],Infinity],
   ToExpression[boxes,form]===data[[1]],Last[data][[5]]===data[[1]]},
  {data,{lbl,fixed,std}},{form,{StandardForm,TraditionalForm}}];
 {lbl[[1]],displays}],
 {{(-k2-p)^2-m2^2},{{{1,True,True},{1,True,True}},
   {{1,True,True},{1,True,True}},{{2,True,True},{2,True,True}}}},
 TestID->"massive-isp-display-orders-kinetic-terms-first-and-round-trips"];
VerificationTest[Module[{args,lbl,defs,values,boxes,unrelated=(a+b)^2-c^2},
 Block[{$PrePrint=Identity,BaikovForge`LBL`Private`$ispDisplayInstalled=False},
  args={{k1,k2},{p,-p},{k1^2-m1^2,k2^2-m2^2,(k1+k2+p)^2-m1^2},{p^2->s}};
  lbl=BaikovLBLISPs[Sequence@@args,"ISPMassMode"->"Massive"];
  defs=LbLBaikovDetails@@Last[lbl];
  values={lbl[[1]],Last[lbl],lbl[[7,6,2]],defs[[7]]};
  Table[boxes=ToBoxes[$PrePrint[value],form];
   {Count[boxes,InterpretationBox[RowBox[{_SuperscriptBox,"-",_SuperscriptBox}],___],Infinity],
    ToExpression[boxes,form]===value,$PrePrint[unrelated]===unrelated},
   {value,values},{form,{StandardForm,TraditionalForm}}]]],
 ConstantArray[{1,True,True},{4,2}],
 TestID->"automatic-isp-display-covers-search-bundles-alternatives-and-coordinate-definitions"];
VerificationTest[Module[{args,massive,massless,boxes},
 args={{k2,k1},{p1,p2,p3,-p1-p2-p3},{k1^2,k2^2-m1^2,(k1+p1)^2,(k2+p2)^2-m^2,
   (k2-k1+p2+p3)^2-m^2,(k2+p1+p2+p3)^2-m^2},{}};
 massive=BaikovLBLISPs[Sequence@@args,"ISPMassMode"->"Massive"];
 massless=BaikovLBLISPs@@args;
 boxes=ToBoxes[$PrePrint[massive[[1]]],StandardForm];
 {massive[[1]],Expand[(massive[[1]]/.BaikovISPMass[1]->0)-massless[[1]]],
  Count[boxes,SubscriptBox["\[Mu]","1"],Infinity],
  ToExpression[boxes,StandardForm]===massive[[1]],
  (LbLBaikov@@Last[massive])=!=$Failed}],
 {{(-k1-p2-p3)^2-BaikovISPMass[1]^2},{0},1,True,True},
 TestID->"mixed-next-loop-masses-display-an-addressable-auxiliary-mass"];

(* Inspect visible momentum bases, independently of the preserved interpretation. *)
articleVisibleISPMomenta[boxes_,form_] := Cases[
 Cases[boxes,InterpretationBox[shown_,(_Plus|_Power),___]:>shown,Infinity] //.
  InterpretationBox[shown_,___] :> shown,
 SuperscriptBox[RowBox[{"(",body_RowBox,")"}],"2"] :> ToExpression[body,form],Infinity];
articleISPOrientationQ[q_] := With[{terms=If[Head[q]===Plus,List@@q,{q}]},
 Count[terms,t_ /; MatchQ[t,_?Negative|Times[_?Negative,___]]]<=Length[terms]/2];
VerificationTest[Module[{args,data,boxes},
 args={{k1,k2},{p,-p},{k1^2-m1^2,k2^2-m2^2,(k1+k2+p)^2-m1^2},{p^2->s}};
 data=BaikovLBLISPs[Sequence@@args,"ISPMassMode"->"Massive"];
 Table[boxes=ToBoxes[$PrePrint[data[[1]]],form];
  {articleVisibleISPMomenta[boxes,form],ToExpression[boxes,form]===data[[1]]},
  {form,{StandardForm,TraditionalForm}}]],
 {{{k2+p},True},{{k2+p},True}},
 TestID->"two-point-massive-isp-displays-the-positive-momentum-square-in-both-forms"];
VerificationTest[Module[{args,data,boxes},
 args={{k2,k1},{p1,p2,p3,-p1-p2-p3},{k1^2,k2^2-m1^2,(k1+p1)^2,(k2+p2)^2-m^2,
  (k2-k1+p2+p3)^2-m^2,(k2+p1+p2+p3)^2-m^2},{}};
 data=BaikovLBLISPs[Sequence@@args,"ISPMassMode"->"Massive"];
 Table[boxes=ToBoxes[$PrePrint[data[[1]]],form];
  {articleVisibleISPMomenta[boxes,form],Count[boxes,SubscriptBox["\[Mu]","1"],Infinity],
   ToExpression[boxes,form]===data[[1]]}, {form,{StandardForm,TraditionalForm}}]],
 {{{k1+p2+p3},1,True},{{k1+p2+p3},1,True}},
 TestID->"reported-mixed-mass-isp-removes-the-common-minus-sign-and-retains-mu"];
VerificationTest[Module[{args,lbl,fixed,std,values,boxes},
 args={{k1,k2},{p,-p},{k1^2-m1^2,k2^2-m2^2,(k1+k2+p)^2-m1^2},{p^2->s}};
 lbl=BaikovLBLISPs[Sequence@@args,"ISPMassMode"->"Massive"];
 fixed=CompleteLBLISPs[Sequence@@args,"ISPMassMode"->"Massive"];
 std=BaikovStdISPs[Sequence@@args,"ISPRepresentation"->"Propagator","ISPMassMode"->"Massive"];
 values={lbl[[1]],Last[lbl],lbl[[7,6,2]],(LbLBaikovDetails@@Last[lbl])[[7]],
  fixed[[1]],std[[1]]};
 And@@Flatten[Table[boxes=ToBoxes[$PrePrint[value],form];
  {AllTrue[articleVisibleISPMomenta[boxes,form],articleISPOrientationQ],
   ToExpression[boxes,form]===value},
  {value,values},{form,{StandardForm,TraditionalForm}}]]],True,
 TestID->"all-isp-search-bundle-and-details-views-share-the-readable-square-orientation"];
VerificationTest[Module[{isps,data,boxes,momenta,expected},
 isps={(-k1-p1-p2)^2,(-k1-p1+p2)^2-m^2,(-k1+p1)^2-m^2,
  (k1-p1)^2,2*k1*u1,-2*k1*u2};
 data={isps,Length[isps],Null,{}, {k1},{},{},{}};
 expected={k1+p1+p2,k1+p1-p2,k1-p1,k1-p1};
 And@@Table[boxes=ToBoxes[BaikovISPForm[data],form];
  momenta=articleVisibleISPMomenta[boxes,form];
  momenta===expected && ToExpression[boxes,form]===isps,
  {form,{StandardForm,TraditionalForm}}]],True,
 TestID->"massless-and-massive-display-minimize-negative-terms-break-ties-and-preserve-linear-signs"];
VerificationTest[Module[{square=(-kk-pp)^2,isp,values,shown,boxes,unrelated},
 isp=square-mm^2;values={isp,square,x[1]->isp,x[2]->square};
 unrelated=(aa+bb)^2-cc^2;
 Block[{$PrePrint=Identity,BaikovForge`LBL`Private`$ispDisplayInstalled=False},
  BaikovForge`LBL`Private`rememberISPDisplay[{square,isp},{kk}];
  shown=$PrePrint[values];boxes=ToBoxes[shown,StandardForm];
  {articleVisibleISPMomenta[boxes,StandardForm],ToExpression[boxes,StandardForm]===values,
   $PrePrint[shown]===shown,$PrePrint[unrelated]===unrelated,
   Count[boxes,RowBox[{_SuperscriptBox,"-",_SuperscriptBox}],Infinity]}]],
 {ConstantArray[kk+pp,4],True,True,True,2},
 TestID->"massless-display-registration-does-not-hide-the-parent-massive-isp-or-change-inputs"];
