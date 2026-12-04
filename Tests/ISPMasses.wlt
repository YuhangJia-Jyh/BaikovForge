(* End-to-end mass assignment: physical denominators, independent coordinates and Gram equivalence. *)
massTestArgs={{j1,j2},{p,-p},{j1^2-m^2,j2^2-m^2,(j1+j2+p)^2-m^2},{p^2->s}};
massTestLBL=BaikovLBLISPs[Sequence@@massTestArgs,"ISPMassMode"->"Massive"];
massTestFixed=CompleteLBLISPs[Sequence@@massTestArgs,"ISPMassMode"->"Massive"];
massTestSTD=BaikovStdISPs[Sequence@@massTestArgs,"ISPRepresentation"->"Propagator","ISPMassMode"->"Massive"];
VerificationTest[AllTrue[{massTestLBL,massTestFixed,massTestSTD},Function[d,
 Length[d]===8 && d[[2]]===Length[d[[1]]] && d[[1]]===Last[d][[5]] &&
 d[[4]]===Last[d][[3]] && Head[d[[3]]]===FeynmanGraphView && ListQ[d[[7]]]]],True,
 TestID->"isp-mass-options-share-the-eight-item-search-layout"];
VerificationTest[AllTrue[Flatten[{massTestLBL[[1]],massTestFixed[[1]],massTestSTD[[1]]}],
 Function[e,Expand[e-Total[Cases[If[Head[e]===Plus,List@@e,{e}],a_^2 /; !FreeQ[a,j1|j2]]]]===-m^2]],True,
 TestID->"uniform-physical-loop-mass-is-inherited-by-propagator-isps"];
VerificationTest[AllTrue[{massTestLBL,massTestFixed,massTestSTD},Function[d,
 Length[d[[4]]]===3 && MapThread[Expand[(#1/.d[[6]])-#2]===0&,{massTestArgs[[3]],d[[4]]}]===ConstantArray[True,3]]],True,
 TestID->"isp-mass-assignment-keeps-all-physical-edges-and-original-masses"];
VerificationTest[And[MemberQ[CheckLBLBaikov@@Last[massTestLBL],{"Verified",True}],
 MemberQ[CheckLBLBaikov@@Last[massTestFixed],{"Verified",True}],
 MemberQ[CheckStandardBaikov@@Last[massTestSTD],{"Verified",True}]],True,
 TestID->"mass-assigned-search-bundles-pass-current-shared-gram-checkers"];
VerificationTest[FreeQ[{LbLBaikov@@Last[massTestLBL],LbLBaikov@@Last[massTestFixed],
 StandardBaikov@@Last[massTestSTD]},$Failed|j1|j2|_Association],True,
 TestID->"mass-assigned-bundles-construct-complete-lbl-and-standard-expressions"];
VerificationTest[Module[{d0,d1,shift,p=3},
 d0=StandardBaikovDetails[Sequence@@ReplacePart[Last[massTestSTD],5->massTestSTD[[1]]+m^2],"GramForm"->"Matrices"];
 d1=StandardBaikovDetails[Sequence@@Last[massTestSTD],"GramForm"->"Matrices"];
 shift=Thread[Array[x,Length[massTestSTD[[1]]],p+1]->(Array[x,Length[massTestSTD[[1]]],p+1]+m^2)];
 AllTrue[Flatten[Expand[(d0[[3]]/.shift)-d1[[3]]]],#===0&]],True,
 TestID->"isp-mass-shifts-are-affine-coordinate-translations-of-the-same-gram"];
VerificationTest[Module[{d=BaikovStdISPs[Sequence@@massTestArgs,"ISPRepresentation"->"Propagator"]},
 {d[[1]]===d[[7,6,1]],massTestSTD[[1]]===massTestSTD[[7,6,2]]}],{True,True},
 TestID->"additional-information-retains-massless-and-mass-assigned-alternatives"];
VerificationTest[CompleteLBLISPs[Sequence@@massTestArgs,"ISPRepresentation"->"DotProduct","ISPMassMode"->"Massive"],
 $Failed,{FindBaikovISPs::failed},TestID->"dot-product-isps-reject-incompatible-mass-offset-option"];
VerificationTest[Module[{functions={BaikovLBLISPs,BaikovStdISPs,CompleteLBLISPs},data},
 And@@Table[data=f[{j},{p,-p},{j^2-m^2,(j+p)^2-m^2},{p^2->s}];
 data[[1]]==={} && data[[2]]===0 && Length[Last[data]]===5 &&
 data[[7,1,1]]===data[[5]],{f,functions}]],True,
 TestID->"all-search-functions-share-index-contract-even-with-zero-isps"];

VerificationTest[Module[{automatic,explicit},
 automatic=BaikovStdISPs[Sequence@@massTestArgs,"ISPMassMode"->"Massive"];
 explicit=BaikovStdISPs[Sequence@@massTestArgs,"ISPRepresentation"->"Propagator","ISPMassMode"->"Massive"];
 {automatic[[1]],automatic[[2]],Last[automatic]}==={explicit[[1]],explicit[[2]],Last[explicit]}],True,
 TestID->"standard-massive-mode-defaults-to-propagator-like-isps"];
VerificationTest[Module[{viaAlias,viaGeneral,automatic},
 viaAlias=BaikovStdISPData[Sequence@@massTestArgs,"ISPMassMode"->"Massive"];
 viaGeneral=FindBaikovISPs[Sequence@@massTestArgs,"Method"->"Standard","ISPMassMode"->"Massive"];
 automatic=BaikovStdISPs[Sequence@@massTestArgs,"ISPRepresentation"->Automatic,"ISPMassMode"->"Massive"];
 And@@Table[d[[1]]===massTestSTD[[1]] && Last[d]===Last[massTestSTD],
  {d,{viaAlias,viaGeneral,automatic}}]],True,
 TestID->"standard-massive-default-is-shared-by-alias-general-and-explicit-automatic-calls"];
VerificationTest[Module[{automatic,explicit},
 automatic=BaikovStdISPs@@massTestArgs;
 explicit=BaikovStdISPs[Sequence@@massTestArgs,"ISPRepresentation"->"DotProduct"];
 automatic[[1]]===explicit[[1]] && Last[automatic]===Last[explicit]],True,
 TestID->"standard-massless-default-remains-dot-product-form"];
VerificationTest[BaikovStdISPs[Sequence@@massTestArgs,
 "ISPRepresentation"->"DotProduct","ISPMassMode"->"Massive"],$Failed,{FindBaikovISPs::failed},
 TestID->"explicit-standard-dot-product-and-massive-options-still-conflict"];
VerificationTest[Module[{d},
 d=BaikovStdISPs[{j},{p,-p},{j^2-m^2,(j+p)^2-m^2},{p^2->s},"ISPMassMode"->"Massive"];
 Length[d]===8 && d[[1]]==={} && d[[2]]===0 && Length[Last[d]]===5],True,
 TestID->"standard-massive-default-also-accepts-a-complete-zero-isp-family"];
VerificationTest[Module[{args,automatic,explicit},
 args={{j1,j2},{},{j1^2-m^2,j2^2-m^2},{}};
 automatic=BaikovStdISPs[Sequence@@args,"ISPMassMode"->"Massive"];
 explicit=BaikovStdISPs[Sequence@@args,"ISPRepresentation"->"Propagator","ISPMassMode"->"Massive"];
 Length[automatic]===8 && Length[automatic[[7,2]]]===2 &&
  automatic[[1]]===explicit[[1]] && Last[automatic]===Last[explicit] &&
  MemberQ[CheckStandardBaikov@@Last[automatic],{"Verified",True}]],True,
 TestID->"factorized-standard-search-inherits-the-massive-propagator-default"];
