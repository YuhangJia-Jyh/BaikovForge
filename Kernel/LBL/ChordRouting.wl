(* Retain external-only translations as the first choice. If that chart is
   unavailable, complete a cographic basis while fixing existing pure chords. *)
Clear[prepareExternalShifts];
prepareExternalShifts[original_,graph_:Automatic] := Module[{result},
 result=Catch[prepareExternalOnlyShifts[original],setupTag];
 If[!BaikovForge`ListData`rFailureQ[result],Return[result]];
 If[BaikovForge`ListData`rPart[result,1]=!="NotSpanningTreeRouting",Throw[result,setupTag]];
 prepareChordRouting[original,If[graph===Automatic,
   prepareRepresentationGraph[BaikovForge`ListData`rGet[original,"Internal"],BaikovForge`ListData`rGet[original,"ExternalInput"],
    BaikovForge`ListData`rGet[original,"Propagators"],BaikovForge`ListData`rGet[original,"Replacements"]],graph]]
];

prepareChordRouting[original_,graph_] := Module[
 {loops=BaikovForge`ListData`rGet[original,"Internal"],external=BaikovForge`ListData`rGet[original,"ExternalBasis"],
  momenta=shiftRoutingMomenta[original],incidence,rank,n,initial,fixed,chosen,
  remaining,available,ids,sources,matrix,determinant,offset,forward,inverse,
  props,isps,setup,entries,shifted,roundTrip,checks,records,delta,a,q,tree},
 n=Length[momenta];
 initial=Table[SelectFirst[Range[n],pureLoopSquareQ[momenta[[#]],k]&,
   Missing["NoPureSquare"]],{k,loops}];
 fixed=DeleteCases[initial,_Missing];chosen=fixed;
 incidence=BaikovForge`ListData`rGet[graph,"FlowIncidenceMatrix"][[All,
   Length[BaikovForge`ListData`rGet[graph,"ExternalLegMomenta"]]+Range[n]]];
 rank=MatrixRank[incidence];
 If[n-rank=!=Length[loops] || Length[DeleteDuplicates[fixed]]=!=Length[fixed] ||
    MatrixRank[incidence[[All,Complement[Range[n],fixed]]]]=!=rank,
  fail["NotSpanningTreeRouting","The existing pure loop-square edges cannot be retained as chords."]];
 (* Deleting a chord must keep the physical incidence rank. Once L chords
    have been removed, the complement has exactly the rank of a forest. *)
 Do[If[Length[chosen]===Length[loops],Break[]];
  If[!MemberQ[chosen,j] && !MissingQ[momenta[[j]]] &&
    MatrixRank[incidence[[All,Complement[Range[n],Append[chosen,j]]]]]===rank,
   AppendTo[chosen,j]],{j,n}];
 If[Length[chosen]=!=Length[loops],
  fail["NotSpanningTreeRouting","A spanning forest compatible with the retained chords could not be found."]];
 remaining=Select[Range[Length[loops]],MissingQ[initial[[#]]]&];
 available=Select[chosen,!MemberQ[fixed,#]&];ids=initial;
 Do[ids[[remaining[[i]]]]=available[[i]],{i,Length[remaining]}];
 sources=Table[q=momenta[[ids[[i]]]];
  If[!MissingQ[initial[[i]]],loops[[i]],
   a=Coefficient[q,loops[[i]]];
   If[a===0,a=SelectFirst[Coefficient[q,#]& /@ loops,#=!=0&,1]];
   If[TrueQ[a<0],-q,q]],{i,Length[loops]}];
 matrix=Table[Coefficient[q,k],{q,sources},{k,loops}];determinant=Det[matrix];
 If[!MemberQ[{-1,1},determinant],
  fail["NotSpanningTreeRouting","The propagator routing is not a unimodular spanning-tree-derived parametrization.",
   BaikovForge`ListData`rMake["ChordIndices"->ids,"LoopTransformationDeterminant"->determinant,
    "MissingPureLoopMomenta"->Pick[loops,MissingQ/@initial],
    "UnshiftableLoopMomenta"->Pick[loops,MissingQ/@initial]]]];
 offset=Expand[sources/.Thread[loops->0]];
 forward=Thread[loops->(Together /@ (Inverse[matrix].(loops-offset)))];
 inverse=Thread[loops->sources];
 props=MapThread[Function[{entry,q0},Expand[q0/.forward]^2+BaikovForge`ListData`rGet[entry,"Offset"]],
   {Take[BaikovForge`ListData`rGet[original,"EntryData"],n],momenta}];
 isps=(BaikovForge`ListData`rGet[original,"ISPs"]/.forward)/.BaikovForge`ListData`rGet[original,"ExternalMomentumRules"];
 setup=prepareAlgebra[loops,BaikovForge`ListData`rGet[original,"ExternalInput"],props,BaikovForge`ListData`rGet[original,"Replacements"],isps];
 If[BaikovForge`ListData`rFailureQ[setup],Throw[setup,setupTag]];
 entries=BaikovForge`ListData`rGet[setup,"EntryData"];
 Do[entries[[j]]=BaikovForge`ListData`rMake[entries[[j]],"Momentum"->Expand[momenta[[j]]/.forward]],{j,n}];
 setup=BaikovForge`ListData`rMake[setup,"EntryData"->entries];shifted=shiftRoutingMomenta[setup];
 roundTrip=Table[delta=normalize[BaikovForge`ListData`rGet[setup,"NormalizedP"][[j]]/.inverse,
    Join[loops,BaikovForge`ListData`rGet[original,"ExternalSymbols"]],Join[loops,external],
    BaikovForge`ListData`rGet[original,"ExternalMomentumRules"],BaikovForge`ListData`rGet[original,"ParameterRules"]]/.
      BaikovForge`ListData`rGet[original,"KinematicRules"];
   zeroQ[delta-BaikovForge`ListData`rGet[original,"NormalizedP"][[j]]],{j,Length[BaikovForge`ListData`rGet[original,"P"]]}];
 tree=Complement[Range[n],ids];
 checks=BaikovForge`ListData`rMake["OriginalPureChordsRetained"->AllTrue[
    Select[Range[Length[loops]],!MissingQ[initial[[#]]]&],
    ids[[#]]===initial[[#]] && zeroQ[(loops[[#]]/.forward)-loops[[#]]]&],
  "SpanningForestVerified"->(Length[tree]===rank && MatrixRank[incidence[[All,tree]]]===rank),
  "UnimodularLoopTransformation"->MemberQ[{-1,1},determinant],
  "PureSquaresVerified"->And@@Table[pureLoopSquareQ[shifted[[ids[[i]]]],loops[[i]]],{i,Length[loops]}],
  "MomentumTransformationRoundTripVerified"->(intZero[(loops/.forward/.inverse)-loops] &&
    intZero[(loops/.inverse/.forward)-loops]),
  "OriginalInputsRoundTripVerified"->And@@roundTrip,
  "OriginalCoordinateIndicesPreserved"->(BaikovForge`ListData`rGet[setup,"Coordinates"]===BaikovForge`ListData`rGet[original,"Coordinates"])];
 If[!And@@BaikovForge`ListData`rValues[checks],fail["MomentumShiftValidationFailed",
   "The graph-based chord routing failed exact validation.",BaikovForge`ListData`rMake["MomentumShiftValidation"->checks]]];
 records=Table[BaikovForge`ListData`rMake["LoopMomentum"->loops[[i]],"SourcePropagatorIndex"->ids[[i]],
   "OriginalMomentum"->momenta[[ids[[i]]]],"SelectedLoopMomentum"->sources[[i]],
   "SubstitutionRule"->forward[[i]],"RetainedOriginalPureChord"->!MissingQ[initial[[i]]]],{i,Length[loops]}];
 BaikovForge`ListData`rMake[setup,"OriginalPropagators"->BaikovForge`ListData`rGet[original,"Propagators"],"OriginalISPs"->BaikovForge`ListData`rGet[original,"ISPs"],
  "OriginalP"->BaikovForge`ListData`rGet[original,"P"],"OriginalWhoGoesWhere"->BaikovForge`ListData`rGet[original,"WhoGoesWhere"],
  "ShiftApplied"->True,"GraphChordShiftingApplied"->True,"MomentumShiftKind"->"GraphChordBasis",
  "MomentumShiftRules"->forward,"InverseMomentumShiftRules"->inverse,
  "MomentumShiftRecords"->records,"InitiallyMissingPureLoopMomenta"->loops[[remaining]],
  "PureLoopPropagatorIndices"->BaikovForge`ListData`rThread[loops,ids],"MomentumShiftValidation"->checks,
  "GraphChordRouting"->BaikovForge`ListData`rMake["FixedChordIndices"->fixed,"ChordIndices"->ids,"TreeIndices"->tree,
    "SourceMomenta"->sources,"LoopTransformationMatrix"->matrix,"Determinant"->determinant]]
];

(* Normalize before the existing ISP count/search so its basis, ISP list and
   five-list representation bundle describe the same actual routing. *)
ispChordPreprocessing[internal_,external_,props_,replacements_,graph_,setup_,method_,representation_,massMode_,searchOptions_] := Module[
 {normalized=prepareExternalShifts[setup,graph]},
 If[!TrueQ[BaikovForge`ListData`rGet[normalized,"GraphChordShiftingApplied",False]],Return[Missing["NotRequired"]]];
 ispBuildChordNormalized[internal,external,props,replacements,setup,normalized,
   method,representation,massMode,searchOptions]
];
ispBuildChordNormalized[internal_,external_,props_,replacements_,original_,normalized_,method_,representation_,massMode_,searchOptions_] := Module[
 {result,transformation,childRules,forward,inverse,matrix,offset,notice,originalInputs},
 result=ispBuild[internal,external,BaikovForge`ListData`rGet[normalized,"Propagators"],replacements,
   "Method"->method,"ISPRepresentation"->representation,"ISPMassMode"->massMode,"SearchOptions"->searchOptions];
 If[BaikovForge`ListData`rFailureQ[result],Throw[result,setupTag]];
 transformation=BaikovForge`ListData`rGet[result,"LoopMomentumTransformation"];
 childRules=BaikovForge`ListData`rGet[transformation,"InputToSelectedRules",Thread[internal->internal]];
 forward=(First[#]->(Last[#]/.childRules))& /@ BaikovForge`ListData`rGet[normalized,"MomentumShiftRules"];
 matrix=Table[Coefficient[Last[rule],k],{rule,forward},{k,internal}];
 offset=Expand[(Last/@forward)/.Thread[internal->0]];
 inverse=Thread[internal->(Together /@ (Inverse[matrix].(internal-offset)))];
 If[!MemberQ[{-1,1},Det[matrix]] ||
   !intZero[MapThread[intNormalized[(#1/.forward)-#2,original]&,{props,BaikovForge`ListData`rGet[result,"Propagators"]}]] ||
   !intZero[(internal/.forward/.inverse)-internal],
  fail["SearchRoutingRoundTripFailed","The normalized ISP routing failed its original-edge round-trip."]];
 transformation=BaikovForge`ListData`rMake[transformation,"InputToSelectedRules"->forward,
  "DisplayInputToSelectedRules"->forward,"SelectedToInputRules"->inverse,
  "Determinant"->Det[matrix],"ValidatedAgainstAllBasisPropagators"->True,
  "GraphChordRouting"->BaikovForge`ListData`rGet[normalized,"GraphChordRouting"]];
 notice=BaikovForge`ListData`rMake[BaikovForge`ListData`rGet[result,"ConstructionNotices"],"GraphChordShifting"->True];
 originalInputs=BaikovForge`ListData`rMake[BaikovForge`ListData`rGet[result,"OriginalInputs"],"Internal"->internal,"External"->external,
  "Propagators"->props,"Replacements"->replacements,"ISPs"->{}];
 BaikovForge`ListData`rMake[result,4->forward,"LoopMomentumTransformation"->transformation,
  "OriginalInputs"->originalInputs,"ConstructionNotices"->notice,
  "Search"->BaikovForge`ListData`rMake[BaikovForge`ListData`rGet[result,"Search"],"RoutingNormalizedBeforeSearch"->True,
    "InitialChordRouting"->BaikovForge`ListData`rGet[normalized,"GraphChordRouting"]]]
];
