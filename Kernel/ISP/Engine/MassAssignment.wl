(* Auxiliary-mass prescriptions from Section 5.1.2. No Gram or rank changes. *)
Begin["BaikovForge`ISP`Engine`Private`"];

massUnique[values_List] := DeleteDuplicates[values,TrueQ[zeroQ[#1-#2]]&];
massIndependent[index_Integer] := Symbol["BaikovForge`ISP`Engine`\[Mu]"<>ToString[index]]^2;
massResult[assignments_List,extra_:{}] := BaikovForge`ListData`rMake["Success"->True,
 "Assignments"->assignments,"Denominators"->((BaikovForge`ListData`rGet[#,"Momentum"]^2-BaikovForge`ListData`rGet[#,"MassSquared"])& /@ assignments),
 "DisplayDenominators"->(propagatorLikeISPDisplay[BaikovForge`ListData`rGet[#,"Momentum"],BaikovForge`ListData`rGet[#,"MassSquared"]]& /@ assignments),
 Sequence@@extra];

(* Edge IDs, rather than endpoint pairs, preserve parallel propagators. *)
massPaths[ends_List,newEdge_Integer] := Module[{source,target,walk},
 {source,target}=ends[[newEdge]];
 If[source===target,Return[{{}}]];
 walk[current_,visited_List] := If[current===target,{{}},
  Flatten[Table[If[e===newEdge || !MemberQ[ends[[e]],current],{},
    With[{next=If[ends[[e,1]]===current,ends[[e,2]],ends[[e,1]]]},
     If[MemberQ[visited,next],{},Prepend[#,e]& /@ walk[next,Append[visited,next]]]]],
   {e,Length[ends]}],1]];
 walk[source,{source}]
];

massCycleEvidence[sector_,available_List,momentumData_] := Module[
 {validation,graph,edges,ends,squares,parsed,newEdge,paths,checks,values,masses,keys,possible},
 validation=BaikovForge`ListData`rGet[sector,"PhysicalValidation",BaikovForge`ListData`rMake[]];graph=BaikovForge`ListData`rGet[validation,"SelectedGraphData",BaikovForge`ListData`rMake[]];
 edges=BaikovForge`ListData`rGet[graph,"InternalEdges",{}];squares=BaikovForge`ListData`rGet[sector,"CompletedSector",{}];
 If[Length[edges]=!=Length[squares] || squares==={},Return[BaikovForge`ListData`rMake["Candidates"->{},"Cycles"->{},"Reason"->"MissingCompletionIncidence"]]];
 edges=SortBy[edges,BaikovForge`ListData`rGet[#,"RelativeIndex"]&];ends=BaikovForge`ListData`rGet[#,"Ends"]& /@ edges;
 If[!AllTrue[ends,MatchQ[#,{_,_}]&],Return[BaikovForge`ListData`rMake["Candidates"->{},"Cycles"->{},"Reason"->"InvalidCompletionIncidence"]]];
 parsed=parsePropagatorList[squares,momentumData];
 If[BaikovForge`ListData`rFailureQ[parsed],Return[BaikovForge`ListData`rMake["Candidates"->{},"Cycles"->{},"Reason"->"UnparsedCompletionMomenta"]]];
 newEdge=Length[squares];keys=BaikovForge`ListData`rGet[#,"FlowKey"]& /@ parsed;
 paths=massPaths[ends,newEdge];
 checks=Map[Function[path,
   possible=Map[Function[e,massUnique[BaikovForge`ListData`rGet[#,"MassSquared"]& /@
       Select[available,BaikovForge`ListData`rGet[#,"FlowKey"]===keys[[e]]&]]],path];
   values=If[path=!={} && AllTrue[possible,Length[#]===1&],massUnique[Flatten[possible]],{}];
   BaikovForge`ListData`rMake["EdgeIndices"->Append[path,newEdge],"OtherEdgeMassSquared"->possible,
    "CompatibleMassSquared"->If[Length[values]===1,First[values],Missing["NoUniqueCycleMass"]]]],paths];
 masses=massUnique[DeleteMissing[BaikovForge`ListData`rGet[#,"CompatibleMassSquared"]& /@ checks]];
 BaikovForge`ListData`rMake["Candidates"->masses,"Cycles"->checks]
];

assignStandardCompletionMasses[momenta_List,originalData_List,solution_,policy_] := Module[
 {available=originalData,events,md,assignments={},evidence,values,mass,source,q,parsed,i},
 If[policy=!="InheritLoopMassOrIndependent",Return[BaikovForge`ISP`Engine`AssignGeneratedISPMasses[momenta,originalData,policy]]];
 If[originalData==={},Return[canonicalFailure["MissingMomentumDataForMassAssignment"]]];
 md=BaikovForge`ListData`rGet[First[originalData],"MomentumData"];events=BaikovForge`ListData`rGet[solution,"GeneratedPhysicalSectors",{}];
 Do[q=momenta[[i]];
  evidence=If[i<=Length[events],massCycleEvidence[events[[i]],available,md],
    BaikovForge`ListData`rMake["Candidates"->{},"Cycles"->{},"Reason"->"MissingCompletionRecord"]];
  values=BaikovForge`ListData`rGet[evidence,"Candidates",{}];mass=If[Length[values]===1,First[values],massIndependent[i]];
  source=BaikovForge`ListData`rMake["Mode"->If[Length[values]===1,"InheritedCompletedCycle","IndependentFallback"],
    "AvailableMassSquared"->values,"CycleChecks"->BaikovForge`ListData`rGet[evidence,"Cycles",{}]];
  parsed=parsePropagatorList[{q^2},md];
  If[BaikovForge`ListData`rFailureQ[parsed],Return[parsed]];
  AppendTo[assignments,BaikovForge`ListData`rMake["Momentum"->q,"FlowKey"->BaikovForge`ListData`rGet[First[parsed],"FlowKey"],
    "MassSquared"->mass,"Policy"->"CompletedCycleOrIndependent","MassSource"->source]];
  AppendTo[available,BaikovForge`ListData`rMake[First[parsed],"MassSquared"->mass]],
  {i,Length[momenta]}];
 massResult[assignments]
];

orderedMassIntroductionStep[q_,result_] := Module[{reports,diagonals,openings,record,position,order,same,squareMomentum},
 same[a_,b_] := TrueQ[Expand[a-b]===0] || TrueQ[Expand[a+b]===0];
 squareMomentum[e_] := With[{x=ReleaseHold[e]},Expand[If[MatchQ[x,_^2],First[x],x]]];
 reports=BaikovForge`ListData`rGet[result,"MomentumPolygonReports",BaikovForge`ListData`rGet[BaikovForge`ListData`rGet[result,"BestCandidateReport",BaikovForge`ListData`rMake[]],"MomentumPolygonReports",{}]];
 position=SelectFirst[Range[Length[reports]],AnyTrue[BaikovForge`ListData`rGet[reports[[#]],"NewDiagonalSquares",{}],same[squareMomentum[#],q]&]&,Missing["NoCycleReport"]];
 If[IntegerQ[position],Return[position]];
 record=BaikovForge`ListData`rGet[result,"BestCandidateReport",BaikovForge`ListData`rMake[]];
 diagonals=BaikovForge`ListData`rGet[record,"SelectedDiagonalRecords",{}];
 record=SelectFirst[diagonals,same[BaikovForge`ListData`rGet[#,"Momentum",squareMomentum[BaikovForge`ListData`rGet[#,"Square",0]]],q]&,BaikovForge`ListData`rMake[]];
 position=BaikovForge`ListData`rGet[record,"CycleIndex",Missing["NoDiagonalStep"]];If[IntegerQ[position],Return[position]];
 record=BaikovForge`ListData`rGet[result,"BestCandidateReport",BaikovForge`ListData`rMake[]];
 openings=BaikovForge`ListData`rGet[record,"VertexOpeningRecords",BaikovForge`ListData`rGet[BaikovForge`ListData`rGet[record,"ExactStageARow",BaikovForge`ListData`rMake[]],"OpeningRecords",{}]];
 record=SelectFirst[openings,With[{p=BaikovForge`ListData`rGet[#,"AuxiliaryMomentum",BaikovForge`ListData`rGet[#,"Momentum",Missing[]]]},!MissingQ[p] && same[p,q]]&,BaikovForge`ListData`rMake[]];
 order=BaikovForge`ListData`rGet[result,"ForwardLoopOrder",BaikovForge`ListData`rGet[result,"LoopOrder",{}]];
 position=FirstPosition[order,BaikovForge`ListData`rGet[record,"LoopMomentum",Missing[]],Missing[]];
 If[ListQ[position],First[position],Missing["IntroductionStepUnavailable"]]
];

(* Original edges containing processed loops are removed. Earlier generated ISPs
   are kept as mass evidence, exactly as in the article's recursive prescription. *)
orderedMassEvidence[original_List,prior_List,order_List,step_Integer,internal_List] := Module[
 {processed,next,active,previous,coefficients,contains,values},
 If[step<1 || step>=Length[order],Return[BaikovForge`ListData`rMake["Masses"->{},"OriginalEdgeIndices"->{},"PreviousISPIndices"->{},"NextLoopMomentum"->Missing["NoNextLoop"]]]];
 processed=Take[order,step];next=order[[step+1]];
 coefficients[e_] := BaikovForge`ListData`rGet[e,"Momentum"];
 contains[e_,k_] := !TrueQ[zeroQ[Coefficient[coefficients[e],k]]];
 active=Select[Range[Length[original]],Function[i,
   AllTrue[processed,!contains[original[[i]],#]&] && contains[original[[i]],next]]];
 previous=Select[prior,contains[#,next]&];
 values=massUnique[Join[(BaikovForge`ListData`rGet[original[[#]],"MassSquared"]& /@ active),BaikovForge`ListData`rGet[#,"MassSquared"]& /@ previous]];
 BaikovForge`ListData`rMake["Masses"->values,"OriginalEdgeIndices"->active,"PreviousISPIndices"->(BaikovForge`ListData`rGet[#,"ISPIndex"]& /@ previous),"NextLoopMomentum"->next]
];

Clear[assignOrderedPolygonISPMasses];
assignOrderedPolygonISPMasses[momenta_List,result_,validation_] := Module[
 {md,internal,order,original,basis,basisData,steps,work,assignments,prior={},evidence,values,mass,step,parsed,q,i},
 md=BaikovForge`ListData`rGet[validation,"MomentumData"];internal=BaikovForge`ListData`rGet[md,"Internal"];
 order=BaikovForge`ListData`rGet[result,"ForwardLoopOrder",BaikovForge`ListData`rGet[result,"LoopOrder",{}]];
 original=BaikovForge`ListData`rGet[validation,"PropagatorData"];
 basis=BaikovForge`ListData`rGet[result,"OptimalProps",BaikovForge`ListData`rGet[BaikovForge`ListData`rGet[result,"BestCandidateReport",BaikovForge`ListData`rMake[]],"BasisPropagators",{}]];
 basisData=parsePropagatorList[basis,md];
 If[BaikovForge`ListData`rFailureQ[basisData] || Length[basisData]=!=Length[original],Return[canonicalFailure["MissingOrderedBasisMassData"]]];
 original=MapThread[BaikovForge`ListData`rMake[#1,"MassSquared"->BaikovForge`ListData`rGet[#2,"MassSquared"]]&,{basisData,original}];
 steps=orderedMassIntroductionStep[#,result]& /@ momenta;
 work=SortBy[Range[Length[momenta]],{If[IntegerQ[steps[[#]]],steps[[#]],Infinity],#}&];
 assignments=ConstantArray[Null,Length[momenta]];
 Do[q=Expand[momenta[[i]]];step=steps[[i]];
  evidence=If[IntegerQ[step],orderedMassEvidence[original,prior,order,step,internal],
    BaikovForge`ListData`rMake["Masses"->{},"OriginalEdgeIndices"->{},"PreviousISPIndices"->{},"NextLoopMomentum"->Missing["UnknownStep"]]];
  values=BaikovForge`ListData`rGet[evidence,"Masses"];mass=If[Length[values]===1,First[values],massIndependent[i]];
  parsed=parsePropagatorList[{q^2},md];If[BaikovForge`ListData`rFailureQ[parsed],Return[parsed]];
  assignments[[i]]=BaikovForge`ListData`rMake["Momentum"->q,"FlowKey"->BaikovForge`ListData`rGet[First[parsed],"FlowKey"],"MassSquared"->mass,
   "Policy"->"OrderedNextLoopWithPreviousISPs","ISPIndex"->i,"IntroductionStep"->step,
   "MassSource"->BaikovForge`ListData`rMake["Mode"->If[Length[values]===1,"InheritedNextLoopMass","IndependentFallback"],
    "Step"->step,"NextLoopMomentum"->BaikovForge`ListData`rGet[evidence,"NextLoopMomentum"],
    "ActivePropagatorIndices"->BaikovForge`ListData`rGet[evidence,"OriginalEdgeIndices"],
    "PreviousISPIndices"->BaikovForge`ListData`rGet[evidence,"PreviousISPIndices"],"AvailableMassSquared"->values]];
  If[IntegerQ[step],AppendTo[prior,assignments[[i]]]],{i,work}];
 massResult[assignments,{"OrderedParticleFlowContext"->BaikovForge`ListData`rMake["LoopOrder"->order,
  "Rule"->"Remove processed-loop original edges; collect masses on the next loop from remaining original edges and previously introduced ISPs; include zero and inherit only a unique mass."]}]
];

BaikovForge`ISP`Engine`$MassAssignmentBackend="ArticleCycleAndNextLoopMassV1";
End[];
