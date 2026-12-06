(* Saved powers remain exact; Cut diagnostics do not change the naive residue. *)
gramWarnArgs={{k},{p1,p2,-p1-p2},
 {k^2,(k-p1)^2,(k-p1-p2)^2},{p1^2->0,p2^2->0,p1 p2->s/2},{}};
gramWarnLBL=LbLBaikov[Sequence@@gramWarnArgs,"Dimension"->dim];
gramWarnSTD=StandardBaikov[Sequence@@gramWarnArgs,"Dimension"->dim];

VerificationTest[Module[{d=LbLBaikovDetails[Sequence@@gramWarnArgs,"Dimension"->dim]},
 d[[3]]],{{{G1Ext[p1,p2],(3-dim)/2},{G1[k,p1,p2],(dim-4)/2}}},
 TestID->"lbl-default-details-show-each-gram-with-its-power"];
VerificationTest[Module[{d=StandardBaikovDetails[Sequence@@gramWarnArgs,"Dimension"->dim]},
 d[[3]]],{{{GExt[p1,p2],(3-dim)/2},{G[k,p1,p2],(dim-4)/2}}},
 TestID->"standard-default-details-show-each-gram-with-its-power"];
VerificationTest[Module[{d=LbLBaikovDetails[Sequence@@gramWarnArgs,"Dimension"->dim]},
 d[[3,1,2]]/.dim->4],{G1[k,p1,p2],0},
 TestID->"named-details-retain-a-gram-with-zero-power"];
VerificationTest[Module[{d=StandardBaikovDetails[{k},{},{k^2-m^2},{},{},"Dimension"->dim]},
 d[[3]]],{{{1,(1-dim)/2},{G[k],(dim-2)/2}}},
 TestID->"unit-reference-gram-retains-its-exact-exponent"];
VerificationTest[Module[{calls=0,a,b},Block[{BaikovForge`LBL`Private`intDet},
 BaikovForge`LBL`Private`intDet[___]:=(calls++;Throw["UnexpectedDet"]);
 a=LbLBaikovDetails[Sequence@@gramWarnArgs,"Dimension"->dim];
 b=StandardBaikovDetails[Sequence@@gramWarnArgs,"Dimension"->dim]];
 {calls,Dimensions[a[[3]]],Dimensions[b[[3]]]}],{0,{1,2,2},{1,2,2}},
 TestID->"both-named-power-details-remain-determinant-free"];
VerificationTest[Module[{n,r,p},n=LbLBaikovDetails[Sequence@@gramWarnArgs,"Dimension"->dim];
 r=LbLBaikovDetails[Sequence@@gramWarnArgs,"Dimension"->dim,"GramForm"->"Rules"];
 p=LbLBaikovDetails[Sequence@@gramWarnArgs,"Dimension"->dim,"GramForm"->"Powers"];
 {Flatten[n[[3]],1]===p[[3]],
  (Times@@(Power@@#& /@ Flatten[n[[3]],1])/.Flatten[r[[3]],1])===
   (Times@@(Power@@#& /@ p[[3]])/.Flatten[r[[3]],1])}],{True,True},
 TestID->"named-pairs-and-existing-flat-powers-agree"];
VerificationTest[Module[{r=BaikovMaximalCut[gramWarnLBL]},
 !FreeQ[r,Power[0,e_]/;Expand[e-(dim-4)/2]===0]],True,{BaikovCut::zerogram},
 TestID->"lbl-maximal-cut-warns-and-retains-the-naive-zero-power"];
VerificationTest[Module[{r=BaikovMaximalCut[gramWarnSTD]},
 !FreeQ[r,Power[0,e_]/;Expand[e-(dim-4)/2]===0]],True,{BaikovCut::zerogram},
 TestID->"standard-maximal-cut-warns-and-retains-the-naive-zero-power"];
VerificationTest[Module[{r=BaikovCut[gramWarnSTD,{x[1],x[2]}]},
 !FreeQ[r,Power[0,_]]],True,{BaikovCut::zerogram},
 TestID->"partial-cut-warns-for-a-surviving-degenerate-gram"];
VerificationTest[FreeQ[BaikovCut[gramWarnSTD,{x[1]}],Power[0,_]],True,
 TestID->"nondegenerate-partial-cut-remains-silent"];
VerificationTest[BaikovCut[gramWarnSTD,{}]===gramWarnSTD,True,
 TestID->"empty-cut-remains-silent-and-exactly-unchanged"];
VerificationTest[Module[{metadata,source,detected},
 metadata=BaikovForge`LBL`Private`expressionCutMetadata[gramWarnSTD];
 source=BaikovForge`ListData`rGet[metadata,"GramSource"];
 source=BaikovForge`ListData`rMake[source,"Factors"->({First[#],0}& /@
  BaikovForge`ListData`rGet[source,"Factors"])];
 metadata=BaikovForge`ListData`rMake[metadata,"GramSource"->source];
 detected=Block[{BaikovForge`LBL`Private`$cutDegenerateGramDetected=False},
  BaikovForge`LBL`Private`cutPreparedExpression[gramWarnSTD,metadata,{x[1],x[2],x[3]}];
  BaikovForge`LBL`Private`$cutDegenerateGramDetected];detected],False,
 TestID->"grams-with-vanishing-effective-exponents-do-not-trigger-a-warning"];
VerificationTest[Module[{calls=0,r},Block[{BaikovForge`LBL`Private`intDet},
 BaikovForge`LBL`Private`intDet[___]:=(calls++;Throw["UnexpectedDet"]);
 r=BaikovMaximalCut[gramWarnSTD]];
 {calls,!FreeQ[r,Power[0,_]]}],{0,True},{BaikovCut::zerogram},
 TestID->"diagnostic-reuses-cached-grams-without-new-determinants"];
VerificationTest[Module[{r},Block[{Together,Cancel,Factor,Simplify,FullSimplify,PowerExpand},
 Together[___]:=Throw["UnexpectedTogether"];Cancel[___]:=Throw["UnexpectedCancel"];
 Factor[___]:=Throw["UnexpectedFactor"];Simplify[___]:=Throw["UnexpectedSimplify"];
 FullSimplify[___]:=Throw["UnexpectedFullSimplify"];PowerExpand[___]:=Throw["UnexpectedPowerExpand"];
 r=BaikovMaximalCut[gramWarnSTD]];!FreeQ[r,Power[0,_]]],True,{BaikovCut::zerogram},
 TestID->"zero-gram-diagnostic-does-not-simplify-the-expression"];
gramWarnBoxArgs={{k},{p1,p2,-p1,-p2},
 {k^2,(k+p1)^2,(k+p1+p2)^2,(k+p2)^2},
 {p1^2->0,p2^2->0,p1 p2->s/2},{}};
gramWarnBox=StandardBaikov[Sequence@@gramWarnBoxArgs,"Dimension"->dim];
VerificationTest[Module[{r=BaikovCut[gramWarnBox,{x[1],x[4]}]},
 AnyTrue[Cases[r,Power[b_,e_]/;Expand[e-(dim-4)/2]===0:>b,Infinity],Expand[#]===0&]],
 True,{BaikovCut::zerogram},
 TestID->"dependent-label-cut-tests-grams-at-the-actual-affine-root"];
VerificationTest[BaikovForge`ListData`rFailureQ[BaikovMaximalCut[gramWarnBox]],
 True,{BaikovCut::incompatible},TestID->"incompatible-constraints-keep-error-precedence"];

gramSector122Args={{l1,l2},{-p1,-p2,-p3,p1+p2+p3},
 {(l1-p3)^2-1,l2^2,(l2-p1)^2,(l1+l2)^2-1,(l1+l2+p2)^2-1},
 {p1^2->0,p2^2->0,p3^2->m3s,p1 p2->s/2,p1 p3->(t-m3s)/2,
 p2 p3->(m4s-s-t)/2}};
gramSector122ISPs=BaikovLBLISPs@@gramSector122Args;
gramSector122Integral=LbLBaikov[Sequence@@Last[gramSector122ISPs],"Dimension"->dim];
VerificationTest[Module[{r=BaikovMaximalCut[gramSector122Integral]},
 {gramSector122ISPs[[2]],!FreeQ[r,Power[0,e_]/;Expand[e-(dim-4)/2]===0]}],
 {2,True},{BaikovCut::zerogram},TestID->"sector122-now-warns-without-changing-the-selected-isps"];
VerificationTest[Module[{data,f,r},data=CompleteLBLISPs@@gramSector122Args;
 f=LbLBaikov[Sequence@@Last[data],"Dimension"->dim];r=BaikovMaximalCut[f];
 {data[[2]],FreeQ[r,Power[0,_]|Indeterminate]}],{3,True},
 TestID->"sector122-fixed-routing-remains-regular-and-silent"];
