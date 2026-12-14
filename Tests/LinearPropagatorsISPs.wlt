(* Public contracts and exact closure for the opt-in velocity extension. *)
linearPropagatorValue[rows_,key_] := key /. (Rule@@@rows);
linearPropagatorSmall={{k1,k2},{u1,u2,q,-q},
 {k1^2,k2^2,(k1+k2+q)^2,2u1 k1,2u2 k2},
 {u1^2->1,u2^2->1,u1 u2->y,u1 q->0,u2 q->0,q^2->-1}};
linearPropagatorFixed=CompleteLBLISPs[Sequence@@linearPropagatorSmall,"LinearPropagators"->True];
linearPropagatorAuto=BaikovLBLISPs[Sequence@@linearPropagatorSmall,"LinearPropagators"->True];
linearPropagatorStd=BaikovStdISPs[Sequence@@linearPropagatorSmall,"LinearPropagators"->True];
linearPropagatorSearch=linearPropagatorFixed[[7,4]];
linearPropagatorValidation=linearPropagatorFixed[[7,3]];
VerificationTest["LinearPropagators"/.Options[BaikovLBLISPs],False,
 TestID->"linear-propagators-is-an-opt-in-mode"];
VerificationTest[{Length[linearPropagatorFixed],Length[linearPropagatorStd],Length[Last[linearPropagatorFixed]]},
 {8,8,5},TestID->"linear-propagators-retains-public-list-layouts"];
VerificationTest[{linearPropagatorFixed[[2]],linearPropagatorAuto[[2]],linearPropagatorStd[[2]]},{2,2,4},
 TestID->"linear-propagators-fixed-global-and-standard-counts"];
VerificationTest[linearPropagatorValue[linearPropagatorSearch,"QuadraticGrams"],
 {{k1,k2+q},{k2,q}},TestID->"linear-propagators-transfer-is-not-collapsed-by-velocity-kinematics"];
VerificationTest[linearPropagatorValue[linearPropagatorSearch,"CompleteGrams"],
 {{k1,k2+q,u1},{k2,q,u1,u2}},TestID->"linear-propagators-augmented-gram-momenta"];
VerificationTest[{linearPropagatorValue[linearPropagatorSearch,"DirectVelocities"],
 linearPropagatorValue[linearPropagatorSearch,"VelocitySets"],linearPropagatorValue[linearPropagatorSearch,"InheritanceParents"]},
 {{{u1},{u2}},{{u1},{u1,u2}},{{},{1}}},
 TestID->"linear-propagators-inherits-velocities-through-quadratic-boundaries"];
VerificationTest[{linearPropagatorValue[linearPropagatorSearch,"Ranks"],linearPropagatorValue[linearPropagatorSearch,"StageISPCounts"]},
 {{5,7,7},{2,0}},TestID->"linear-propagators-counts-exact-augmented-rank-increments"];
VerificationTest[{Length[linearPropagatorValue[linearPropagatorSearch,"QuadraticISPs"]],
 linearPropagatorValue[linearPropagatorSearch,"VelocityISPs"],
 FreeQ[linearPropagatorValue[linearPropagatorSearch,"QuadraticISPs"],u1|u2]},
 {1,{k2 u1},True},TestID->"linear-propagators-hybrid-isp-representatives"];
VerificationTest[Last[linearPropagatorFixed][[3]],linearPropagatorSmall[[3]],
 TestID->"linear-propagators-keeps-all-physical-quadratic-and-linear-denominators"];
VerificationTest[{linearPropagatorValue[linearPropagatorValidation,"Verified"],
 linearPropagatorValue[linearPropagatorValidation,"DeterminantsComputed"],
 linearPropagatorValue[linearPropagatorValidation,"Validator"]},{True,False,"CheckLBLBaikov"},
 TestID->"linear-propagators-search-acceptance-uses-exact-determinant-free-checker"];
VerificationTest[MemberQ[CheckLBLBaikov[Sequence@@Last[linearPropagatorAuto],"LinearPropagators"->True],
 {"Verified",True}],True,TestID->"linear-propagators-selected-lbl-bundle-passes-shared-checker"];
VerificationTest[Module[{c=CheckStandardBaikov[Sequence@@Last[linearPropagatorStd],"LinearPropagators"->True]},
 {MemberQ[c,{"Verified",True}],Dimensions/@linearPropagatorValue[c,"GramMatrices"],
 Dimensions/@linearPropagatorValue[c,"ReferenceGramMatrices"]}],
 {True,{{5,5}},{{3,3}}},TestID->"linear-propagators-standard-reference-removes-all-loop-rows"];
VerificationTest[Module[{s=linearPropagatorAuto[[7,4]]},
 linearPropagatorValue[s,#]& /@ {"BasisCount","OrderingCountPerBasis","EvaluatedConfigurations","GlobalMinimumConfirmed"}],
 {3,2,6,True},TestID->"linear-propagators-global-search-keeps-labelled-bases-and-loop-orders"];
VerificationTest[Module[{a=linearPropagatorSmall,d,check},
 a[[1]]=Reverse[a[[1]]];
 d=BaikovLBLISPs[Sequence@@a,"LinearPropagators"->True];
 check=CheckLBLBaikov[Sequence@@Last[d],"LinearPropagators"->True];
 {Last[d]===Last[linearPropagatorAuto],d[[6]]===linearPropagatorAuto[[6]],
  Expand[(a[[3]]/.d[[6]])-d[[4]]]===ConstantArray[0,5],
  MemberQ[check,{"Verified",True}],d[[2]],linearPropagatorValue[d[[7,4]],"SelectedChordIndices"]}],
 {True,True,True,True,2,{1,2}},TestID->"linear-propagators-quickstart-search-is-independent-of-input-loop-list-order"];
VerificationTest[Module[{a=linearPropagatorSmall/.{k1->k2,k2->k10},d,rev},
 a[[3]]=a[[3,{2,1,3,4,5}]];
 d=BaikovLBLISPs[Sequence@@a,"LinearPropagators"->True];
 rev=BaikovLBLISPs[Sequence@@ReplacePart[a,1->Reverse[a[[1]]]],"LinearPropagators"->True];
 {Last[d]===Last[rev],d[[5]],d[[4]]===a[[3]],
  linearPropagatorValue[d[[7,4]],"SelectedChordIndices"]}],
 {True,{k2,k10},True,{2,1}},TestID->"linear-propagators-use-numeric-name-priority-before-edge-position"];
VerificationTest[Module[{a=ReplacePart[linearPropagatorSmall,1->{k2,k1}],fixed,restricted},
 fixed=CompleteLBLISPs[Sequence@@a,"LinearPropagators"->True];
 restricted=BaikovLBLISPs[Sequence@@a,"LinearPropagators"->True,
  "SearchOptions"->{"LoopOrders"->{k2,k1}}];
 {fixed[[5]],fixed[[4]]===a[[3]],restricted[[5]],
  linearPropagatorValue[restricted[[7,4]],"EvaluatedConfigurations"]}],
 {{k2,k1},True,{k2,k1},3},TestID->"linear-propagators-preserve-fixed-and-explicitly-allowed-loop-orders"];
VerificationTest[Module[{d=CompleteLBLISPs[Sequence@@ReplacePart[linearPropagatorSmall,2->{u1,u2,q}],
 "LinearPropagators"->True]},Last[d][[2]]],{u1,u2,q,-q},
 TestID->"linear-propagators-completes-a-missing-opposite-transfer-leg"];
VerificationTest[Module[{a=linearPropagatorSmall/.{u1->v,u2->w,q->p},d},
 d=CompleteLBLISPs[Sequence@@a,"LinearPropagators"->True];
 {d[[2]],Last[d][[5]]}],{2,{(k2+p)^2,k2 v}},
TestID->"linear-propagators-infers-vector-roles-without-hardcoded-names"];
VerificationTest[Module[{g=Normal[linearPropagatorFixed[[3]]]},
 {GraphQ[g],EdgeCount[g]}],{True,5},TestID->"linear-propagators-draws-only-quadratic-edges-and-transfer-legs"];
VerificationTest[Module[{a=linearPropagatorSmall,d},a[[3]]=a[[3,{4,1,5,2,3}]];
 d=CompleteLBLISPs[Sequence@@a,"LinearPropagators"->True];
 {d[[2]],linearPropagatorValue[d[[7,4]],"QuadraticPropagatorIndices"],
 Last[d][[3]]===a[[3]]}],{2,{2,4,5},True},
 TestID->"linear-propagators-interleaved-physical-denominators-preserve-original-indices"];
VerificationTest[Module[{d=BaikovLBLISPs[Sequence@@linearPropagatorSmall,"LinearPropagators"->True,
 "SearchOptions"->{"LoopOrders"->{k1,k2}}]},
 linearPropagatorValue[d[[7,4]],#]& /@ {"EvaluatedConfigurations","GlobalMinimumConfirmed","SearchScopeMinimumConfirmed"}],
 {3,False,True},TestID->"linear-propagators-restricted-orders-do-not-claim-an-unrestricted-minimum"];
VerificationTest[Module[{d=CompleteLBLISPs[{k1,k2},{u1,u2,q,-q},
 {k1^2,k2^2,2u1 k1,2u2 k2},Last[linearPropagatorSmall],"LinearPropagators"->True]},
 {d[[2]],linearPropagatorValue[d[[7,4]],"VelocitySets"]}],{0,{{u1},{u2}}},
 TestID->"linear-propagators-does-not-inherit-velocities-between-uncoupled-tadpoles"];
VerificationTest[Module[{count=0,d},
 Block[{BaikovForge`LBL`Private`intDet},
 BaikovForge`LBL`Private`intDet[___]:=(count++;Throw["UnexpectedGramDeterminant"]);
 d=CompleteLBLISPs[Sequence@@linearPropagatorSmall,"LinearPropagators"->True]];
 {count,d[[2]]}],{0,2},TestID->"linear-propagators-completion-does-not-evaluate-gram-determinants"];
VerificationTest[FreeQ[{linearPropagatorFixed,linearPropagatorAuto,linearPropagatorStd},_Association],True,
 TestID->"linear-propagators-public-results-contain-no-associations"];
VerificationTest[Module[{before=linearPropagatorSmall,d},d=BaikovLBLISPs[Sequence@@linearPropagatorSmall,
 "LinearPropagators"->True];linearPropagatorSmall===before],True,
 TestID->"linear-propagators-search-does-not-mutate-inputs"];
VerificationTest[CheckLBLBaikov[Sequence@@ReplacePart[Last[linearPropagatorFixed],5->{}],
 "LinearPropagators"->True],$Failed,{CheckLBLBaikov::failed},
 TestID->"linear-propagators-incomplete-gram-closure-uses-generic-error"];
VerificationTest[BaikovLBLISPs[Sequence@@linearPropagatorSmall,"LinearPropagators"->1],$Failed,
 {FindBaikovISPs::graph},TestID->"linear-propagators-rejects-nonboolean-switch"];
VerificationTest[CompleteLBLISPs[Sequence@@ReplacePart[linearPropagatorSmall,3->
 {k1^2,k2^2,(k1+k2+q)^2,2(u1+u2)k1}],"LinearPropagators"->True],$Failed,
 {FindBaikovISPs::failed},TestID->"linear-propagators-rejects-mixed-velocity-matter-denominators"];
VerificationTest[CompleteLBLISPs[Sequence@@ReplacePart[linearPropagatorSmall,2->{u1,u2,q}],
 "LinearPropagators"->True,"ISPMassMode"->"Massive"],$Failed,{FindBaikovISPs::failed},
 TestID->"linear-propagators-rejects-unsupported-isp-mass-mode"];
VerificationTest[Module[{d=CompleteLBLISPs[{k1,k2},{u1,u2,q,-q},
 {k1^2-mm,(k1-k2)^2-mm,2u1 k1,2u2(k1-k2)},Last[linearPropagatorSmall],
 "LinearPropagators"->True]},
 {d[[2]],Last[d][[3]],MemberQ[CheckLBLBaikov[Sequence@@Last[d],
 "LinearPropagators"->True],{"Verified",True}]}],
 {0,{k1^2-mm,k2^2-mm,2u1 k1,-2u2 k2},True},
 TestID->"linear-propagators-fixed-chord-normalization-transforms-linear-denominators-too"];
VerificationTest[Module[{d=CompleteLBLISPs[Sequence@@ReplacePart[linearPropagatorSmall,3->
 {k1^2,k2^2,(k1+k2+q)^2,2DP[u1,k1],2DP[u2,k2]}],"LinearPropagators"->True]},
 {d[[2]],MemberQ[d[[7,3]],{"Verified",True}]}],{2,True},
 TestID->"linear-propagators-accepts-explicit-dp-syntax-with-reversed-arguments"];
VerificationTest[Module[{d=CompleteLBLISPs[Sequence@@Append[Take[linearPropagatorSmall,3],
 Last[linearPropagatorSmall]],"LinearPropagators"->True],rules},
 rules=linearPropagatorValue[d[[7,3]],"ScalarProductRules"];
 Together[(DP[k1,u1]/.rules)-x[4]/2]===0],True,
 TestID->"linear-propagators-linear-propagator-normalization-retains-the-factor-two"];
VerificationTest[Module[{d=BaikovStdISPs[Sequence@@linearPropagatorSmall,"LinearPropagators"->True]},
 linearPropagatorValue[d[[7,4]],#]& /@ {"EvaluatedConfigurations","LoopBasisSearchPerformed"}],
 {1,False},TestID->"linear-propagators-standard-does-not-run-lbl-basis-search"];
VerificationTest[CheckLBLBaikov[Sequence@@Last[linearPropagatorFixed],"LinearPropagators"->True,
 "UnknownOption"->True],$Failed,{CheckLBLBaikov::failed},
 TestID->"linear-propagators-checkers-reject-unknown-options"];

VerificationTest[Module[{functions={BaikovLBLISPs,BaikovStdISPs,CompleteLBLISPs,
 FindBaikovISPs,BaikovLBLISPData,BaikovStdISPData,CheckLBLBaikov,CheckStandardBaikov,
 LbLBaikov,StandardBaikov,LbLBaikovDetails,StandardBaikovDetails}},
 AllTrue[functions,Function[f,MemberQ[Options[f],"LinearPropagators"->False] &&
 FreeQ[Options[f],"Gravitational"]]]],True,
 TestID->"linear-propagators-public-switch-is-consistent-across-entry-points"];
