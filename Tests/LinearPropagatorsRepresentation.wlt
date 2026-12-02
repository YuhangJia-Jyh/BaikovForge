(* Hand-checkable one-loop measures plus the public mixed-denominator workflow. *)
linearOneArgs={{k},{u,q,-q},{k^2-m^2,(k+q)^2-m^2,2u k},
 {u^2->1,u q->0,q^2->-1},{}};
linearOneLBL=LbLBaikovDetails[Sequence@@linearOneArgs,"LinearPropagators"->True];
linearOneStd=StandardBaikovDetails[Sequence@@linearOneArgs,"LinearPropagators"->True];
VerificationTest["LinearPropagators"/.Options[LbLBaikov],False,
 TestID->"linear-propagators-representations-remain-opt-in"];
VerificationTest[{Length[linearOneLBL],Length[linearOneStd],Head[linearOneLBL[[1]]],
 linearOneLBL[[5]],linearOneLBL[[7]]},
 {7,7,FeynmanGraphView,Array[x,3],Thread[Array[x,3]->linearOneArgs[[3]]]},
 TestID->"linear-propagators-details-preserve-the-seven-item-list-and-all-denominator-labels"];
VerificationTest[{linearOneLBL[[4]],linearOneStd[[4]]},
 {1/(4Pi Gamma[(D-2)/2]),-1/(4Pi Gamma[(D-2)/2])},
 TestID->"linear-propagators-one-loop-prefactors-include-signed-ordinary-sp-jacobians"];
VerificationTest[Module[{d=LbLBaikovDetails[Sequence@@ReplacePart[linearOneArgs,
 {3,3}->3u k],"LinearPropagators"->True]},d[[4]]],
 1/(6Pi Gamma[(D-2)/2]),TestID->"linear-denominator-coefficients-are-not-hardcoded-as-two"];
VerificationTest[Module[{d=LbLBaikovDetails[Sequence@@linearOneArgs,"LinearPropagators"->True,
 "GramForm"->"Polynomials"]},
 {d[[3,1,1]],Expand[d[[3,1,2]]-(-m^2-x[1]+x[3]^2/4-(1-x[1]+x[2])^2/4)]}],
 {-1,0},TestID->"linear-propagators-one-loop-gram-determinant-agrees-with-hand-calculation"];
VerificationTest[Module[{a=LbLBaikovDetails[Sequence@@linearOneArgs,"LinearPropagators"->True,
 "GramForm"->"Matrices"],b=StandardBaikovDetails[Sequence@@linearOneArgs,
 "LinearPropagators"->True,"GramForm"->"Matrices"]},
 {a[[3,1,2]],b[[3,1,2]]}],
 {{{m^2+x[1],(1-x[1]+x[2])/2,x[3]/2},
   {(1-x[1]+x[2])/2,-1,0},{x[3]/2,0,1}},
  {{m^2+x[1],x[3]/2,(1-x[1]+x[2])/2},
   {x[3]/2,1,0},{(1-x[1]+x[2])/2,0,-1}}},
 TestID->"linear-propagators-gram-matrices-retain-kinematic-and-mass-constants"];
VerificationTest[Module[{l=LbLBaikovDetails[Sequence@@linearOneArgs,"LinearPropagators"->True,
 "GramForm"->"Powers"],s=StandardBaikovDetails[Sequence@@linearOneArgs,
 "LinearPropagators"->True,"GramForm"->"Powers"]},
 {Last/@l[[3]],Last/@s[[3]]}],
 {{(3-D)/2,(D-4)/2},{(3-D)/2,(D-4)/2}},
 TestID->"linear-propagators-gram-exponents-follow-the-original-formulas"];
VerificationTest[Module[{f,r},f=LbLBaikov[Sequence@@linearOneArgs,"LinearPropagators"->True];
 r=LbLBaikovDetails[Sequence@@linearOneArgs,"LinearPropagators"->True,"GramForm"->"Rules"];
 {FreeQ[f,k|_Association|_LBLResult],(linearOneLBL[[2]]/.Flatten[r[[3]],1])===f}],
 {True,True},TestID->"linear-propagators-main-expression-substitutes-the-saved-gram-rules"];
VerificationTest[Module[{calls=0,d},Block[{BaikovForge`LBL`Private`intDet},
 BaikovForge`LBL`Private`intDet[___]:=(calls++;Throw["UnexpectedGramDeterminant"]);
 d=LbLBaikovDetails[Sequence@@linearOneArgs,"LinearPropagators"->True]];
 {calls,Length[d]}],{0,7},TestID->"linear-propagators-named-details-do-not-evaluate-gram-determinants"];
VerificationTest[Module[{calls=0,d},Block[{BaikovForge`LBL`Private`intDet},
 BaikovForge`LBL`Private`intDet[___]:=(calls++;Throw["UnexpectedGramDeterminant"]);
 d=StandardBaikovDetails[Sequence@@linearOneArgs,"LinearPropagators"->True,"GramForm"->"Matrices"]];
 {calls,Dimensions[d[[3,1,2]]]}],{0,{3,3}},
 TestID->"linear-propagators-standard-matrix-details-do-not-evaluate-determinants"];
VerificationTest[Module[{d=LbLBaikovDetails[Sequence@@linearOneArgs,"LinearPropagators"->True,
 "Dimension"->dim,"GramForm"->"Powers"]},Last/@d[[3]]],
 {(3-dim)/2,(dim-4)/2},TestID->"linear-propagators-dimension-option-reaches-gram-powers"];
VerificationTest[Module[{f=LbLBaikov[Sequence@@linearOneArgs,"LinearPropagators"->True],g},
 g=LbLBaikov[Sequence@@linearOneArgs,"LinearPropagators"->True,"Numerator"->2u k];
 Together[g-x[3]f]===0],True,
 TestID->"linear-propagators-general-numerator-uses-the-physical-affine-coordinate-map"];
VerificationTest[Module[{f=StandardBaikov[Sequence@@linearOneArgs,"LinearPropagators"->True],g},
 g=StandardBaikov[Sequence@@linearOneArgs,"LinearPropagators"->True,
 "PropagatorPowers"->{2,1,3}];Together[g-f/(x[1]^(2-BaikovPower[1])
 x[2]^(1-BaikovPower[2]) x[3]^(3-BaikovPower[3]))]===0],True,
 TestID->"linear-propagators-physical-power-overrides-include-linear-propagators"];
VerificationTest[Module[{f=LbLBaikov[Sequence@@linearOneArgs,"LinearPropagators"->True]},
 BaikovMaximalCut[f]===BaikovMaximalCut[f,Array[x,3]]],True,
 TestID->"linear-propagators-main-expression-keeps-linear-physical-cut-provenance"];
VerificationTest[Module[{d=StandardBaikovDetails[Sequence@@linearOneArgs,"LinearPropagators"->True]},
 EdgeCount[Normal[d[[1]]]]],4,
 TestID->"linear-propagators-representation-graph-draws-two-quadratic-and-two-transfer-edges"];
VerificationTest[Module[{d=StandardBaikovDetails[Sequence@@ReplacePart[linearOneArgs,
 3->Append[linearOneArgs[[3]],4u k]],"LinearPropagators"->True],f},
 f=StandardBaikov[Sequence@@ReplacePart[linearOneArgs,3->Append[linearOneArgs[[3]],4u k]],
 "LinearPropagators"->True];
 {d[[5]],Length[d[[7]]],!FreeQ[f,BaikovPower[4]],FreeQ[f,x[4]]}],
 {Array[x,3],4,True,True},TestID->"dependent-linear-physical-denominators-retain-their-powers"];
VerificationTest[LbLBaikov[Sequence@@linearOneArgs,"LinearPropagators"->2],$Failed,
 {LbLBaikov::failed},TestID->"linear-propagators-representation-rejects-a-nonboolean-switch"];
VerificationTest[StandardBaikov[Sequence@@linearOneArgs,"LinearPropagators"->True,
 "UnknownOption"->True],$Failed,{StandardBaikov::failed},
 TestID->"linear-propagators-representation-rejects-unknown-options"];
VerificationTest[StandardBaikov[Sequence@@ReplacePart[linearOneArgs,
 3->Take[linearOneArgs[[3]],2]],"LinearPropagators"->True],$Failed,
 {StandardBaikov::failed},TestID->"linear-propagators-incomplete-full-gram-fails-with-the-generic-message"];
VerificationTest[Module[{a=linearOneArgs,b=linearOneArgs},
 LbLBaikov[Sequence@@a,"LinearPropagators"->True];a===b],True,
 TestID->"linear-propagators-integral-construction-does-not-mutate-inputs"];
VerificationTest[Module[{a,d},a={{k1,k2},{u1,u2,q,-q},
 {k1^2,k2^2,(k1+k2+q)^2,2u1 k1,2u2 k2},
 {u1^2->1,u2^2->1,u1 u2->y,u1 q->0,u2 q->0,q^2->-1}};
 d=BaikovStdISPs[Sequence@@a,"LinearPropagators"->True];
 {d[[2]],d[[1]],FreeQ[StandardBaikov[Sequence@@Last[d],"LinearPropagators"->True],k1|k2]}],
 {4,{k1 k2,k1 u2,k1 q,k2 u1},True},
 TestID->"linear-propagators-standard-search-returns-only-dot-products-and-a-complete-integral-bundle"];
VerificationTest[BaikovStdISPs[{k},{u,q,-q},linearOneArgs[[3]],linearOneArgs[[4]],
 "LinearPropagators"->True,"ISPRepresentation"->"Propagator"],$Failed,
 {FindBaikovISPs::failed},TestID->"linear-propagators-standard-does-not-offer-propagator-like-isps"];
VerificationTest[Module[{d=BaikovStdISPs[{k},{u,q,-q},linearOneArgs[[3]],linearOneArgs[[4]],
 "LinearPropagators"->True,"ISPRepresentation"->"DotProduct"]},d[[2]]],0,
 TestID->"linear-propagators-standard-explicit-dot-product-option-is-accepted"];
VerificationTest[Module[{a,d,f},a={{k1,k2},{u1,u2,q,-q},
 {k1^2,k2^2,(k1+k2+q)^2,2u1 k1,2u2 k2},
 {u1^2->1,u2^2->1,u1 u2->y,u1 q->0,u2 q->0,q^2->-1}};
 d=CompleteLBLISPs[Sequence@@a,"LinearPropagators"->True];
 f=LbLBaikov[Sequence@@Last[d],"LinearPropagators"->True];
 {FreeQ[f,k1|k2],(LbLBaikovDetails[Sequence@@Last[d],"LinearPropagators"->True])[[4]]}],
 {True,1/(16Pi^(5/2) Gamma[(D-2)/2] Gamma[(D-3)/2])},
 TestID->"linear-propagators-lbl-search-bundle-completes-the-original-integral-pipeline"];
VerificationTest[StandardBaikov[Sequence@@ReplacePart[linearOneArgs,
 3->linearOneArgs[[3,{1,3}]]],"LinearPropagators"->True],$Failed,
 {StandardBaikov::failed},TestID->"valid-quadratic-graph-with-missing-scalar-products-fails-generically"];
VerificationTest[Module[{a,f,n},a={{k1,k2},{u1,u2,q,-q},
 {k1^2-mm,(k1-k2)^2-mm,2u1 k1,2u2(k1-k2)},
 {u1^2->1,u2^2->1,u1 u2->y,u1 q->0,u2 q->0,q^2->-1},{}};
 f=LbLBaikov[Sequence@@a,"LinearPropagators"->True];
 n=LbLBaikov[Sequence@@a,"LinearPropagators"->True,"Numerator"->(k1-k2)^2];
 Together[n-(x[2]+mm)f]===0],True,
 TestID->"linear-propagators-numerator-is-transformed-with-the-quadratic-and-linear-routing"];
VerificationTest[Module[{f,g},f=LbLBaikov[Sequence@@linearOneArgs,"LinearPropagators"->True];
 g=LbLBaikov[Sequence@@linearOneArgs,"LinearPropagators"->True,
 "NormalizationConvention"->"ExplicitPhase","PhaseConventionFactor"->I];
 Together[g-I f]===0],True,TestID->"linear-propagators-explicit-phase-uses-the-existing-normalization-builder"];
VerificationTest[Module[{a,d,f,g},a={{k1,k2},{u1,u2,q,-q},
 {k1^2,k2^2,(k1+k2+q)^2,2u1 k1,2u2 k2},
 {u1^2->1,u2^2->1,u1 u2->y,u1 q->0,u2 q->0,q^2->-1}};
 d=CompleteLBLISPs[Sequence@@a,"LinearPropagators"->True];
 f=LbLBaikov[Sequence@@Last[d],"LinearPropagators"->True];
 g=LbLBaikov[Sequence@@Last[d],"LinearPropagators"->True,"ISPPowers"->{1,2}];
 Together[g-f/(x[6]x[7]^2)]===0],True,
 TestID->"linear-propagators-isp-power-overrides-include-dot-product-isps"];
VerificationTest[Module[{calls=0,d,r},
 Block[{BaikovForge`LBL`Private`ispFixedPolygon,BaikovForge`LBL`Private`ispLoadEngine},
  BaikovForge`LBL`Private`ispFixedPolygon[___]:=(calls++;Throw["UnexpectedPolygon"]);
  BaikovForge`LBL`Private`ispLoadEngine[___]:=(calls++;Throw["UnexpectedEngineLoad"]);
  d=BaikovStdISPs[Sequence@@Take[linearOneArgs,4],"LinearPropagators"->True];
  r=StandardBaikovDetails[Sequence@@Last[d],"LinearPropagators"->True]];
 {calls,d[[2]],Length[r]}],{0,0,7},
 TestID->"linear-propagators-standard-completion-and-integral-bypass-the-polygon-engine"];
