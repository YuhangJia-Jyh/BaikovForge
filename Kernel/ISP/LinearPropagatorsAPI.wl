(* The public checkers share the same augmented Gram reader and affine closure
   used to accept ISP candidates. No determinant or integral assembly is needed. *)
linearPropagatorInputState[internal_,external_,props_,replacements_,isps_,method_] := Module[
 {prepared,plan,normal,setup,rules={},shiftedISPs=isps},
 prepared=linearPropagatorPrepare[internal,external,props,replacements];
 If[method==="Standard",plan=linearPropagatorStandardPlan[prepared],
  ispLoadEngine[];
  setup=prepareAlgebra[internal,BaikovForge`ListData`rGet[prepared,"QuadraticExternal"],
   BaikovForge`ListData`rGet[prepared,"QuadraticPropagators"],
   BaikovForge`ListData`rGet[prepared,"QuadraticReplacements"],{}];
  normal=prepareExternalShifts[setup,BaikovForge`ListData`rGet[prepared,"GraphData"]];
  rules=BaikovForge`ListData`rGet[normal,"MomentumShiftRules",{}];shiftedISPs=isps/.rules;
  prepared=BaikovForge`ListData`rMake[prepared,"Propagators"->(props/.rules),
   "QuadraticPropagators"->BaikovForge`ListData`rGet[normal,"Propagators"],
   "GraphChordShiftingApplied"->BaikovForge`ListData`rGet[normal,"GraphChordShiftingApplied",False]];
  prepared=BaikovForge`ListData`rMake[prepared,"Setup"->prepareAlgebra[internal,
    BaikovForge`ListData`rGet[prepared,"External"],{},replacements,BaikovForge`ListData`rGet[prepared,"Propagators"]],
   "GraphData"->prepareRepresentationGraph[internal,BaikovForge`ListData`rGet[prepared,"QuadraticExternal"],
    BaikovForge`ListData`rGet[prepared,"QuadraticPropagators"],BaikovForge`ListData`rGet[prepared,"QuadraticReplacements"]]];
  plan=linearPropagatorAugment[prepared,internal,linearPropagatorQuadraticPlan[prepared,internal]]];
 BaikovForge`ListData`rMake["Prepared"->prepared,"Plan"->plan,"ISPs"->shiftedISPs,"MomentumShiftRules"->rules]
];
linearPropagatorCheckInput[internal_,external_,props_,replacements_,isps_,method_] := Module[{state},
 state=linearPropagatorInputState[internal,external,props,replacements,isps,method];
 linearPropagatorCheckCore[BaikovForge`ListData`rGet[state,"Prepared"],BaikovForge`ListData`rGet[state,"Plan"],
  BaikovForge`ListData`rGet[state,"ISPs"],method]
];

linearPropagatorPublicCheck[caller_,args_List,options_List,method_] := Module[{value,report},
 report=gramCheckCall[caller,Catch[
  If[Length[options]=!=1 || First[First[options]]=!="LinearPropagators" ||
      !MemberQ[{True,False},Last[First[options]]],
    fail["InvalidLinearPropagatorsOption","LinearPropagators must be True or False."]];
  value=Last[First[options]];
  If[value,linearPropagatorCheckInput[Sequence@@args,method],
   If[method==="Standard",gramCheckStandard@@args,gramCheckLBL@@args]],setupTag]];
 If[TrueQ[$legacyListAPI],report,If[BaikovForge`ListData`rFailureQ[report],$Failed,BaikovForge`ListData`rPlain[report]]]
];
Options[CheckLBLBaikov]={"LinearPropagators"->False};
Options[CheckStandardBaikov]=Options[CheckLBLBaikov];
CheckLBLBaikov[a_List,b_List,c_List,d_List,e_List,opts:(_Rule|_RuleDelayed)..] :=
 linearPropagatorPublicCheck[CheckLBLBaikov,{a,b,c,d,e},{opts},"LBL"];
CheckStandardBaikov[a_List,b_List,c_List,d_List,e_List,opts:(_Rule|_RuleDelayed)..] :=
 linearPropagatorPublicCheck[CheckStandardBaikov,{a,b,c,d,e},{opts},"Standard"];
CheckLBLBaikov::usage = "CheckLBLBaikov[internal,external,propagators,replacements,isps] returns exact Gram-substitution checks as List rows, without Gram determinants. With LinearPropagators->True (string option), it checks the quadratic-graph Grams augmented by direct and inherited velocities.";
CheckStandardBaikov::usage = "CheckStandardBaikov[internal,external,propagators,replacements,isps] checks exact full-Gram substitution without determinants. The string option LinearPropagators->True enables linear propagators and velocity directions.";
BaikovLBLISPs::usage = "BaikovLBLISPs[internal,external,propagators,replacements,options] searches for a minimum-ISP LbL parametrization and returns {isps,count,graph,propagators,loopOrder,transformation,additionalInformation,arguments}. Use LbLBaikov@@Last[ispData]. LinearPropagators->True is an opt-in string option.";
BaikovStdISPs::usage = "BaikovStdISPs[internal,external,propagators,replacements,options] returns the same eight-item ISP List as BaikovLBLISPs. Use StandardBaikov@@Last[ispData]. In ordinary quadratic mode, ISPMassMode->Massive automatically selects Propagator when ISPRepresentation is Automatic or omitted. With LinearPropagators->True, generated ISPs are dot products and Massive mode is unavailable. Propagator-like completion pools rank-increasing candidates and prefers lower maximum loop support, total loop support and momentum term count.";
CompleteLBLISPs::usage = "CompleteLBLISPs[internal,external,propagators,replacements,options] constructs ISPs for the specified propagators and left-to-right loop order, without searching alternative bases or orders. Necessary initial shifting may change the routing and is reported when graph-based chord selection is used. Returns the same eight-item ISP List as BaikovLBLISPs. Use LbLBaikov@@Last[ispData].";
