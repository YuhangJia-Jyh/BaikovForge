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
