(* Opt-in ISP construction with linear propagators. Velocities are external vectors for
   scalar algebra, but only quadratic propagators and transfer legs form the graph. *)
linearPropagatorPrepare[internal_List,external_List,props_List,replacements_List] := Module[
 {atoms,raw,types,quadraticIDs,linearIDs,rows,basis,velocities,used,transfer,legs,
  completedExternal,graph,setup,loopPairs,pairs,quadraticReplacements},
 atoms=externalSymbolsIn[external];
 raw=prepareAlgebra[internal,external,{},{},props];If[BaikovForge`ListData`rFailureQ[raw],Throw[raw,setupTag]];
 types=squareData[#,Join[internal,atoms]]& /@ props;
 quadraticIDs=Select[Range[Length[props]],!MissingQ[types[[#]]]&];
 linearIDs=Complement[Range[Length[props]],quadraticIDs];
 If[quadraticIDs==={},fail["InvalidFeynmanGraph","The quadratic graph is empty."]];
 basis=BaikovForge`ListData`rGet[raw,"CommonBasis"];rows=BaikovForge`ListData`rGet[raw,"A"];
 loopPairs=Select[Range[Length[basis]],AllTrue[List@@basis[[#]],MemberQ[internal,#]&]&];
 used=Table[
  If[!spZeroRowQ[rows[[j,loopPairs]]],fail["InvalidMatterPropagator","Matter propagators must be linear in loop momenta."]];
  pairs=Pick[basis,(!zeroQ[#]& /@ rows[[j]])];
  DeleteDuplicates[Select[Flatten[List@@@pairs],MemberQ[atoms,#]&]],{j,linearIDs}];
 If[AnyTrue[used,Length[#]=!=1&],
  fail["InvalidMatterPropagator","Each linear propagator must involve one velocity and at least one loop momentum."]];
 velocities=Select[atoms,MemberQ[Flatten[used],#]&];
 If[Length[velocities]>2,fail["InvalidLinearPropagatorVelocities","At most two velocity directions are supported."]];
 transfer=Complement[atoms,velocities];
 If[Length[transfer]=!=1,fail["InvalidLinearPropagatorExternalSpace","A single transfer-momentum direction is required."]];
 legs=DeleteCases[Select[external,freeQ[#,velocities]&],0];
 If[Length[legs]===1,legs=Append[legs,-First[legs]],
  If[Length[legs]=!=2 || !zeroQ[Total[legs]],
   fail["InvalidFeynmanGraph","Supply the transfer leg and its opposite, or one transfer leg to be completed."]]];
 completedExternal=external;
 If[Length[Select[external,freeQ[#,velocities]&]]===1,AppendTo[completedExternal,Last[legs]]];
 quadraticReplacements=Select[replacements,freeQ[#,velocities]&];
 graph=prepareRepresentationGraph[internal,legs,props[[quadraticIDs]],quadraticReplacements];
 setup=prepareAlgebra[internal,completedExternal,{},replacements,props];
 If[BaikovForge`ListData`rFailureQ[setup],Throw[setup,setupTag]];
 If[AnyTrue[BaikovForge`ListData`rGet[setup,"NormalizedP"][[linearIDs]],zeroQ],
  fail["VanishingMatterPropagator","A matter propagator vanishes under the supplied replacements."]];
 BaikovForge`ListData`rMake["Internal"->internal,"External"->completedExternal,"OriginalExternal"->external,
  "Propagators"->props,"Replacements"->replacements,"Velocities"->velocities,
  "TransferMomenta"->transfer,"QuadraticExternal"->legs,
  "QuadraticIndices"->quadraticIDs,"LinearIndices"->linearIDs,
  "QuadraticReplacements"->quadraticReplacements,
  "QuadraticPropagators"->props[[quadraticIDs]],"GraphData"->graph,"Setup"->setup]
];

(* A fundamental chord set is tested on the physical incidence columns.
   Keep all labelled sets: matter velocities can break quadratic graph symmetries. *)
linearPropagatorChordSets[prepared_] := Module[{g=BaikovForge`ListData`rGet[prepared,"GraphData"],n,l,b,rank},
 n=Length[BaikovForge`ListData`rGet[prepared,"QuadraticIndices"]];l=Length[BaikovForge`ListData`rGet[prepared,"Internal"]];
 b=BaikovForge`ListData`rGet[g,"FlowIncidenceMatrix"][[All,Length[BaikovForge`ListData`rGet[g,"ExternalLegMomenta"]]+Range[n]]];
 rank=MatrixRank[b];
 Select[Subsets[Range[n],{l}],MatrixRank[b[[All,Complement[Range[n],#]]]]===rank&]
];

(* Use the numeric suffix in momentum names, so k2 precedes k10.
   The full name and context break ties, including leading zeros. *)
linearPropagatorNameKey[s_Symbol] := Module[{name=SymbolName[s],suffix},
 suffix=StringCases[name,DigitCharacter..~~EndOfString];
 {StringDrop[name,-StringLength[StringJoin[suffix]]],
  If[suffix==={},-1,FromDigits[First[suffix]]],name,Context[s]}
];

(* Prefer simpler loop support, then loop and external names in that support.
   Use the physical edge index for equal supports and preserve propagator labels. *)
linearPropagatorChordRanks[prepared_,loops_List,external_List] := Module[{momenta,support,keys},
 momenta=BaikovForge`ListData`rGet[BaikovForge`ListData`rGet[prepared,"GraphData"],"PropagatorMomenta"];
 support[q_,symbols_] := Select[Range[Length[symbols]],Coefficient[q,symbols[[#]]]=!=0&];
 keys=MapIndexed[Function[{momentum,index},With[
   {l=support[Expand[momentum],loops],e=support[Expand[momentum],external]},
   {Length[l],l,Length[e],e,First[index]}]],momenta];
 Ordering[Ordering[keys]]
];

linearPropagatorRoute[prepared_,ids_List] := Module[
 {loops=BaikovForge`ListData`rGet[prepared,"Internal"],momenta=BaikovForge`ListData`rGet[BaikovForge`ListData`rGet[prepared,"GraphData"],"PropagatorMomenta"],
  qids=BaikovForge`ListData`rGet[prepared,"QuadraticIndices"],matrix,offset,rules,inverse,props,setup,graph,entries},
 matrix=Table[Coefficient[q,k],{q,momenta[[ids]]},{k,loops}];
 If[!MemberQ[{-1,1},Det[matrix]],fail["NonUnimodularLinearPropagatorRouting","A chord routing is not unimodular."]];
 offset=Expand[momenta[[ids]]/.Thread[loops->0]];
 rules=Thread[loops->(Together /@ (Inverse[matrix].(loops-offset)))];inverse=Thread[loops->momenta[[ids]]];
 props=BaikovForge`ListData`rGet[prepared,"Propagators"]/.rules;
 entries=Take[BaikovForge`ListData`rGet[BaikovForge`ListData`rGet[prepared,"Setup"],"EntryData"],Length[props]];
 Do[props[[qids[[j]]]]=Expand[momenta[[j]]/.rules]^2+BaikovForge`ListData`rGet[entries[[qids[[j]]]],"Offset"],{j,Length[qids]}];
 setup=prepareAlgebra[loops,BaikovForge`ListData`rGet[prepared,"External"],{},BaikovForge`ListData`rGet[prepared,"Replacements"],props];
 If[BaikovForge`ListData`rFailureQ[setup],Throw[setup,setupTag]];
 If[!intZero[(BaikovForge`ListData`rGet[setup,"NormalizedP"]/.inverse/.BaikovForge`ListData`rGet[BaikovForge`ListData`rGet[prepared,"Setup"],"KinematicRules"])-
     BaikovForge`ListData`rGet[BaikovForge`ListData`rGet[prepared,"Setup"],"NormalizedP"]],
  (* Normalize after the inverse because DP has linear vector arguments. *)
  If[!intZero[Table[intNormalized[BaikovForge`ListData`rGet[setup,"NormalizedP"][[j]]/.inverse,BaikovForge`ListData`rGet[prepared,"Setup"]]-
       BaikovForge`ListData`rGet[BaikovForge`ListData`rGet[prepared,"Setup"],"NormalizedP"][[j]],{j,Length[props]}]],
   fail["LinearPropagatorRoutingRoundTripFailed","The physical propagators failed their exact routing round trip."]]];
 graph=BaikovForge`ListData`rGet[prepared,"GraphData"];
 graph=BaikovForge`ListData`rMake[graph,"PropagatorMomenta"->Expand[momenta/.rules]];
 BaikovForge`ListData`rMake[prepared,"Propagators"->props,"QuadraticPropagators"->props[[qids]],
  "Setup"->setup,"GraphData"->graph,"ChordIndices"->ids,
  "InputToSelectedRules"->rules,"SelectedToInputRules"->inverse,"LoopDeterminant"->Det[matrix]]
];

linearPropagatorQuadraticPlan[prepared_,order_List] := Module[{g=BaikovForge`ListData`rGet[prepared,"GraphData"],count,check,args},
 count=BaikovForge`ISP`Engine`FixedBasisOrderedGraphISPCount`AnalyzeOrderedLoopGramRank[
  BaikovForge`ListData`rGet[prepared,"Internal"],BaikovForge`ListData`rGet[prepared,"QuadraticExternal"],BaikovForge`ListData`rGet[prepared,"QuadraticPropagators"],order,
  "PhysicalIncidenceMatrix"->BaikovForge`ListData`rGet[g,"IncidenceMatrix"],
  "OrientedPropagatorMomenta"->BaikovForge`ListData`rGet[g,"PropagatorMomenta"],"PrintReport"->False];
 If[BaikovForge`ListData`rQ[count] && ListQ[BaikovForge`ListData`rGet[count,"GramArgumentsByStep",None]],Return[count]];
 check=gramCheckLBL[order,BaikovForge`ListData`rGet[prepared,"QuadraticExternal"],BaikovForge`ListData`rGet[prepared,"QuadraticPropagators"],
   BaikovForge`ListData`rGet[prepared,"QuadraticReplacements"],{}];
 If[!BaikovForge`ListData`rQ[check] || !TrueQ[BaikovForge`ListData`rGet[check,"Verified",False]],
  fail["LinearPropagatorQuadraticGramFailed","The quadratic graph Grams could not be read.",BaikovForge`ListData`rMake["Cause"->count]]];
 args=(List@@Last[#]& /@ BaikovForge`ListData`rGet[check,"GramPairs"]);
 BaikovForge`ListData`rMake["GramArgumentsByStep"->args,"MomentumPolygonsByStep"->ConstantArray[{},Length[order]],
  "OpeningAddedMomenta"->{},"TotalISP"->0,"Validator"->"CheckLBLBaikov"]
];

linearPropagatorSPRow[a_,b_,setup_] := Module[{momenta,va,vb},
 momenta=Join[BaikovForge`ListData`rGet[setup,"Internal"],BaikovForge`ListData`rGet[setup,"ExternalBasis"]];
 va=Table[Coefficient[Expand[a],p],{p,momenta}];vb=Table[Coefficient[Expand[b],p],{p,momenta}];
 Table[With[{i=First@FirstPosition[momenta,atom[[1]]],j=First@FirstPosition[momenta,atom[[2]]]},
   If[i===j,va[[i]]vb[[i]],va[[i]]vb[[j]]+va[[j]]vb[[i]]]],{atom,BaikovForge`ListData`rGet[setup,"CommonBasis"]}]
];
linearPropagatorGramRows[momenta_List,setup_] := Module[{all,vectors,pairs},
 all=Join[BaikovForge`ListData`rGet[setup,"Internal"],BaikovForge`ListData`rGet[setup,"ExternalBasis"]];
 vectors=Table[Coefficient[Expand[q],p],{q,momenta},{p,all}];
 pairs=({First@FirstPosition[all,#[[1]]],First@FirstPosition[all,#[[2]]]}& /@
   BaikovForge`ListData`rGet[setup,"CommonBasis"]);
 Flatten[Table[Table[If[a===b,vectors[[i,a]]vectors[[j,a]],
   vectors[[i,a]]vectors[[j,b]]+vectors[[i,b]]vectors[[j,a]]],
   {pair,pairs},{a,{pair[[1]]}},{b,{pair[[2]]}}]//Flatten,
   {i,Length[momenta]},{j,i,Length[momenta]}],1]
];

linearPropagatorAugment[prepared_,order_List,quadratic_] := Module[
 {setup=BaikovForge`ListData`rGet[prepared,"Setup"],vel=BaikovForge`ListData`rGet[prepared,"Velocities"],lin=BaikovForge`ListData`rGet[prepared,"LinearIndices"],
  qargs=BaikovForge`ListData`rGet[quadratic,"GramArgumentsByStep"],basis,direct,sets={},parents={},complete={},
  physical,ranks,initial,current,gramRows={},qRows={},vRows={},stageRows,pair},
 basis=BaikovForge`ListData`rGet[setup,"CommonBasis"];
 physical=BaikovForge`ListData`rGet[setup,"A"];initial=linearPropagatorRank[physical,Length[basis]];current=physical;ranks={initial};
 direct=Table[Select[vel,Function[u,AnyTrue[lin,
   Function[j,With[{pos=FirstPosition[basis,DP[k,u]]},
     !MissingQ[pos] && !zeroQ[physical[[j,First[pos]]]]]]]]],{k,order}];
 Do[AppendTo[parents,Select[Range[s-1],!FreeQ[Expand[Rest[qargs[[#]]]],order[[s]]]&]];
  AppendTo[sets,Select[vel,MemberQ[Join[direct[[s]],Flatten[sets[[Last[parents]]]]],#]&]];
  AppendTo[complete,Join[qargs[[s]],sets[[s]]]];
  stageRows=linearPropagatorGramRows[complete[[s]],setup];gramRows=Join[gramRows,stageRows];
  qRows=Join[qRows,linearPropagatorGramRows[qargs[[s]],setup]];
  current=Join[current,stageRows];AppendTo[ranks,linearPropagatorRank[current,Length[basis]]],{s,Length[order]}];
 vRows=DeleteDuplicates[Join[
  Flatten[Table[DP[k,u],{k,order},{u,vel}]],
  Flatten[Table[DP[m,u],{s,Length[order]},
    {m,Select[qargs[[s]],!freeQ[#,order]&]},{u,sets[[s]]}]]]];

 BaikovForge`ListData`rMake["Order"->order,"QuadraticCountReport"->quadratic,"QuadraticGrams"->qargs,
  "DirectVelocities"->direct,"VelocitySets"->sets,"InheritanceParents"->parents,
  "Grams"->complete,"GramRows"->gramRows,"QuadraticGramRows"->qRows,"VelocityCandidates"->vRows,
  "InitialRank"->initial,"Ranks"->ranks,"StageISPCounts"->Differences[ranks],
  "ISPCount"->Last[ranks]-initial]
];

linearPropagatorRank[rows_List,n_] := If[rows==={},0,MatrixRank[rows]];

(* Select only directions in the required affine quotient; extra angular
   coordinates would change the advertised minimal ISP count. *)
linearPropagatorSelectCandidates[candidates_List,known_List,targets_List,setup_] := Module[
 {rows=known,n=Length[BaikovForge`ListData`rGet[setup,"CommonBasis"]],rank,target,chosen={},row,all},
 rank=linearPropagatorRank[rows,n];all=Join[known,targets];target=linearPropagatorRank[all,n];
 Do[If[rank===target,Break[]];row=BaikovForge`ListData`rGet[spAffine[candidate,setup],"Coefficients"];
  If[linearPropagatorRank[Append[all,row],n]===target && linearPropagatorRank[Append[rows,row],n]>rank,
   AppendTo[chosen,candidate];AppendTo[rows,row];rank++],{candidate,DeleteDuplicates[candidates]}];
 If[rank=!=target,fail["LinearPropagatorISPCompletionFailed","The ISP candidates do not span the required Gram directions."]];
 chosen
];

linearPropagatorComplete[prepared_,plan_,method_,searchOptions_] := Module[
 {setup=BaikovForge`ListData`rGet[prepared,"Setup"],qsetup,qrows,qknown,qneed,qisps={},visps,raw=None,
  pool={},polygons,records,knownMomenta,order=BaikovForge`ListData`rGet[plan,"Order"],options,result},
 If[method==="Standard",
  result=linearPropagatorSelectCandidates[BaikovForge`ListData`rGet[setup,"CommonBasis"],
   BaikovForge`ListData`rGet[setup,"A"],BaikovForge`ListData`rGet[plan,"GramRows"],setup];
  qisps=Select[result,freeQ[#,BaikovForge`ListData`rGet[prepared,"Velocities"]]&];
  visps=Select[result,!freeQ[#,BaikovForge`ListData`rGet[prepared,"Velocities"]]&];
  If[Length[result]=!=BaikovForge`ListData`rGet[plan,"ISPCount"],
   fail["LinearPropagatorISPCountMismatch","The standard rank count and dot-product completion disagree."]];
  Return[BaikovForge`ListData`rMake["ISPs"->result,"QuadraticISPs"->qisps,"VelocityISPs"->visps]]];
 qrows=BaikovForge`ListData`rGet[plan,"QuadraticGramRows"];
 qknown=BaikovForge`ListData`rGet[setup,"A"][[BaikovForge`ListData`rGet[prepared,"QuadraticIndices"]]];
 qneed=linearPropagatorRank[Join[qknown,qrows],Length[BaikovForge`ListData`rGet[setup,"CommonBasis"]]]-
   linearPropagatorRank[qknown,Length[BaikovForge`ListData`rGet[setup,"CommonBasis"]]];
 If[qneed>0,
   qsetup=prepareAlgebra[order,BaikovForge`ListData`rGet[prepared,"QuadraticExternal"],BaikovForge`ListData`rGet[prepared,"QuadraticPropagators"],
     BaikovForge`ListData`rGet[prepared,"QuadraticReplacements"],{}];
   options=ispSearchOptions[searchOptions,BaikovForge`ISP`Engine`MomentumPolygonBaikov,{}];
   raw=Block[{$ispSearchReplacements=BaikovForge`ListData`rGet[prepared,"QuadraticReplacements"]},
    Catch[ispFixedPolygon[order,qsetup,BaikovForge`ListData`rGet[prepared,"GraphData"],options],setupTag]];
   If[BaikovForge`ListData`rQ[raw],pool=BaikovForge`ListData`rGet[raw,"AllISPsSquared",{}]];
   pool=Join[pool,(#^2& /@ BaikovForge`ListData`rGet[BaikovForge`ListData`rGet[plan,"QuadraticCountReport"],"OpeningAddedMomenta",{}])];
   polygons=Flatten[BaikovForge`ListData`rGet[BaikovForge`ListData`rGet[plan,"QuadraticCountReport"],"MomentumPolygonsByStep",{}],1];
   knownMomenta=BaikovForge`ListData`rGet[BaikovForge`ListData`rGet[prepared,"GraphData"],"PropagatorMomenta"];
   Do[records=ispPolygonDiagonals[polygon,Range[Length[BaikovForge`ListData`rGet[polygon,"Momenta"]]],knownMomenta,order];
     pool=Join[pool,BaikovForge`ListData`rLookup[records,"Square",{}]],{polygon,polygons}];
  qisps=linearPropagatorSelectCandidates[pool,qknown,qrows,setup]];
 visps=linearPropagatorSelectCandidates[BaikovForge`ListData`rGet[plan,"VelocityCandidates"],
   Join[BaikovForge`ListData`rGet[setup,"A"],BaikovForge`ListData`rGet[spAffine[#,setup],"Coefficients"]& /@ qisps],BaikovForge`ListData`rGet[plan,"GramRows"],setup];
 result=Join[qisps,visps];
 If[Length[result]=!=BaikovForge`ListData`rGet[plan,"ISPCount"],fail["LinearPropagatorISPCountMismatch","The rank count and constructed coordinates disagree."]];
 BaikovForge`ListData`rMake["ISPs"->result,"QuadraticISPs"->qisps,"VelocityISPs"->visps,
  "QuadraticCompletion"->raw]
];

linearPropagatorCheckCore[prepared_,plan_,isps_List,method_:"LBL"] := Module[
 {setup,system,ids,atoms,affine,rows,constants,representations,expressions,variables,
  coefficients,offsets,matrices,referenceMatrices,definitions,checks},
 setup=prepareAlgebra[BaikovForge`ListData`rGet[plan,"Order"],BaikovForge`ListData`rGet[prepared,"External"],{},BaikovForge`ListData`rGet[prepared,"Replacements"],
   Join[BaikovForge`ListData`rGet[prepared,"Propagators"],isps]];
 If[BaikovForge`ListData`rFailureQ[setup],Throw[setup,setupTag]];
 system=globalSystem[BaikovForge`ListData`rGet[setup,"A"],BaikovForge`ListData`rGet[setup,"c"],BaikovForge`ListData`rGet[setup,"Coordinates"],
   Range[Length[BaikovForge`ListData`rGet[setup,"A"]]],Length[BaikovForge`ListData`rGet[setup,"CommonBasis"]]];
 ids=BaikovForge`ListData`rLookup[BaikovForge`ListData`rGet[system,"Records"],"ID"];
 atoms=DeleteDuplicates[Flatten[intGramMatrix /@ BaikovForge`ListData`rGet[plan,"Grams"]]];
 affine=spAffine[#,setup]& /@ atoms;rows=BaikovForge`ListData`rLookup[affine,"Coefficients"];constants=BaikovForge`ListData`rLookup[affine,"Constant"];
 representations=globalRepresent[BaikovForge`ListData`rGet[setup,"A"],BaikovForge`ListData`rGet[setup,"c"],rows,constants,
   BaikovForge`ListData`rGet[setup,"Coordinates"],BaikovForge`ListData`rGet[setup,"CommonBasis"],ids];
 If[!AllTrue[representations,spZeroRowQ[BaikovForge`ListData`rGet[#,"ResidualCoefficients"]]&],
  fail["UnrepresentedLinearPropagatorGram","The supplied coordinates do not represent all augmented Gram entries."]];
 expressions=BaikovForge`ListData`rLookup[representations,"Expression"];variables=BaikovForge`ListData`rGet[setup,"Coordinates"][[ids]];
 coefficients=Table[Coefficient[Expand[e],v],{e,expressions},{v,variables}];
 offsets=expressions/.Thread[variables->0];
 matrices=(intGramMatrix[#]/.Thread[atoms->expressions])& /@ BaikovForge`ListData`rGet[plan,"Grams"];
 referenceMatrices=(With[{skip=If[method==="Standard",Length[BaikovForge`ListData`rGet[setup,"Internal"]],1]},
   If[Length[#]<=skip,{},#[[skip+1;;,skip+1;;]]]]& /@ matrices);
 checks=BaikovForge`ListData`rMake["ExactAffineIdentity"->intZero[coefficients.BaikovForge`ListData`rGet[setup,"A"][[ids]]-rows],
  "ScalarProductRoundTrip"->intZero[(expressions/.Thread[BaikovForge`ListData`rGet[setup,"Coordinates"]->BaikovForge`ListData`rGet[setup,"NormalizedP"]])-
    BaikovForge`ListData`rLookup[affine,"Expression"]],
  "NoUnhandledLoopMomenta"->freeQ[expressions,BaikovForge`ListData`rGet[setup,"Internal"]],
  "SymmetricGramMatrices"->AllTrue[matrices,#===Transpose[#]&]];
 If[!And@@BaikovForge`ListData`rValues[checks],fail["LinearPropagatorGramValidationFailed","The augmented Gram substitution failed exact validation."]];
 definitions=Thread[BaikovForge`ListData`rGet[setup,"Coordinates"]==Join[BaikovForge`ListData`rGet[prepared,"Propagators"],isps]];
 BaikovForge`ListData`rMake["Verified"->True,"Method"->method,"LinearPropagators"->True,
  "Validator"->If[method==="Standard","CheckStandardBaikov","CheckLBLBaikov"],
  "Scope"->"VelocityAugmentedGramScalarProductSubstitution","DeterminantsComputed"->False,
  "IntegrationDimension"->Length[ids],"InputRank"->BaikovForge`ListData`rGet[system,"Rank"],
  "IndependentVariables"->variables,"CoordinateDefinitions"->definitions,
  "Grams"->BaikovForge`ListData`rGet[plan,"Grams"],"GramMatrices"->matrices,"ReferenceGramMatrices"->referenceMatrices,
  "ScalarProductRules"->Thread[atoms->expressions],"Checks"->checks,
  "MatrixEquation"->LBLMatrixEquation[atoms,coefficients,variables,offsets]]
];

linearPropagatorStandardPlan[prepared_] := Module[{setup=BaikovForge`ListData`rGet[prepared,"Setup"],loops,ext,full,qfull,rows,rank},
 loops=Sort[BaikovForge`ListData`rGet[prepared,"Internal"]];ext=BaikovForge`ListData`rGet[setup,"ExternalBasis"];
 full=Join[loops,ext];qfull=Join[loops,BaikovForge`ListData`rGet[prepared,"TransferMomenta"]];
 rows=linearPropagatorGramRows[full,setup];rank=linearPropagatorRank[BaikovForge`ListData`rGet[setup,"A"],Length[BaikovForge`ListData`rGet[setup,"CommonBasis"]]];
 BaikovForge`ListData`rMake["Order"->loops,"Grams"->{full},"QuadraticGrams"->{qfull},
  "DirectVelocities"->{BaikovForge`ListData`rGet[prepared,"Velocities"]},"VelocitySets"->{BaikovForge`ListData`rGet[prepared,"Velocities"]},
  "InheritanceParents"->{{}},"QuadraticGramRows"->linearPropagatorGramRows[qfull,setup],"GramRows"->rows,
  "VelocityCandidates"->Flatten[Table[DP[k,u],{k,loops},{u,BaikovForge`ListData`rGet[prepared,"Velocities"]}]],
  "InitialRank"->rank,"Ranks"->{rank,linearPropagatorRank[Join[BaikovForge`ListData`rGet[setup,"A"],rows],Length[BaikovForge`ListData`rGet[setup,"CommonBasis"]]]},
  "ISPCount"->Length[BaikovForge`ListData`rGet[setup,"CommonBasis"]]-rank,"QuadraticCountReport"->None]
];

(* Numeric views keep the existing 11-item LBL and 5-item Standard List layout.
   Diagnostic information is stored in the existing additional-information item. *)
linearPropagatorResult[original_,selected_,plan_,completion_,validation_,method_,search_] := Module[
 {order=BaikovForge`ListData`rGet[plan,"Order"],props=BaikovForge`ListData`rGet[selected,"Propagators"],isps=(BaikovForge`ListData`rGet[completion,"ISPs"]/.HoldPattern[DP[a_,b_]]:>a b),
  graph,rawGraph,shape,setup,ids=BaikovForge`ListData`rGet[selected,"QuadraticIndices"],incidence,result,views,transformation,notices,
  rawRules=BaikovForge`ListData`rGet[selected,"InputToSelectedRules",Thread[BaikovForge`ListData`rGet[selected,"Internal"]->BaikovForge`ListData`rGet[selected,"Internal"]]]},
 graph=prepareRepresentationGraph[order,BaikovForge`ListData`rGet[selected,"QuadraticExternal"],BaikovForge`ListData`rGet[selected,"QuadraticPropagators"],
   BaikovForge`ListData`rGet[selected,"QuadraticReplacements"]];
 If[!intZero[MapThread[intNormalized[(#1/.rawRules)-#2,BaikovForge`ListData`rGet[original,"Setup"]]&,
      {BaikovForge`ListData`rGet[original,"Propagators"],props}]] ||
    !intZero[MapThread[intNormalized[(#1/.BaikovForge`ListData`rGet[selected,"SelectedToInputRules",{}]) - #2,
      BaikovForge`ListData`rGet[original,"Setup"]]&,{props,BaikovForge`ListData`rGet[original,"Propagators"]}]],
  fail["LinearPropagatorRoutingRoundTripFailed","A quadratic or linear physical propagator failed the routing round trip."]];
 rawGraph=BaikovForge`ListData`rGet[graph,"Graph"];
 shape=EdgeShapeFunction/.Options[rawGraph,EdgeShapeFunction];
 shape=shape/.Row[{"Propagator ",j_Integer}]:>Row[{"Propagator ",ids[[j]]}];
 rawGraph=Graph[rawGraph,EdgeShapeFunction->shape];
 setup=prepareAlgebra[order,BaikovForge`ListData`rGet[selected,"External"],{},BaikovForge`ListData`rGet[selected,"Replacements"],Join[props,isps]];
 transformation=BaikovForge`ListData`rMake["Success"->True,"InputToSelectedRules"->rawRules,"DisplayInputToSelectedRules"->rawRules,
  "SelectedToInputRules"->BaikovForge`ListData`rGet[selected,"SelectedToInputRules",Thread[order->order]],
  "Determinant"->BaikovForge`ListData`rGet[selected,"LoopDeterminant",1],"ValidatedAgainstAllBasisPropagators"->True];
 incidence=BaikovForge`ListData`rMake[BaikovForge`ListData`rKeyTake[graph,{"IncidenceMatrix","FlowIncidenceMatrix","ExternalLegMomenta","PropagatorMomenta",
   "PhysicalVertexCount","LoopCount","EdgeData","Verification"}],"OriginalPropagatorIndices"->ids];
 notices=BaikovForge`ListData`rMake["FactorizedSubgraphs"->False,
  "LinearlyDependentVariables"->(Length[props]>BaikovForge`ListData`rGet[plan,"InitialRank"])];
 result=BaikovForge`ListData`rMake["Success"->True,"Method"->method,"LinearPropagators"->True,
  "Internal"->order,"LoopOrder"->order,"External"->BaikovForge`ListData`rGet[selected,"External"],
  "Propagators"->props,"Replacements"->BaikovForge`ListData`rGet[selected,"Replacements"],"ISPs"->isps,"ISPCount"->Length[isps],
  "ISPRepresentation"->If[method==="Standard","DotProduct","QuadraticPolygonsAndVelocityDotProducts"],"ISPMassMode"->"Massless",
  "MasslessISPs"->isps,"MassiveISPs"->isps,"MissingGramDotProducts"->(BaikovForge`ListData`rGet[completion,"VelocityISPs"]/.HoldPattern[DP[a_,b_]]:>a b),
  "Arguments"->{order,BaikovForge`ListData`rGet[selected,"External"],props,BaikovForge`ListData`rGet[selected,"Replacements"],isps},
  "Basis"->BaikovForge`ListData`rMake["Internal"->order,"ExternalBasis"->BaikovForge`ListData`rGet[setup,"ExternalBasis"],"CommonBasis"->BaikovForge`ListData`rGet[setup,"CommonBasis"]],
  "LoopMomentumTransformation"->transformation,"Validation"->validation,
  "Search"->BaikovForge`ListData`rMake[search,"Objective"->"MinimumAdditionalCoordinatesForVelocityAugmentedGrams","LinearPropagators"->True,"Velocities"->BaikovForge`ListData`rGet[selected,"Velocities"],
    "TransferMomenta"->BaikovForge`ListData`rGet[selected,"TransferMomenta"],"QuadraticExternal"->BaikovForge`ListData`rGet[selected,"QuadraticExternal"],
    "QuadraticPropagatorIndices"->ids,"LinearPropagatorIndices"->BaikovForge`ListData`rGet[selected,"LinearIndices"],
    "QuadraticGrams"->BaikovForge`ListData`rGet[plan,"QuadraticGrams"],"CompleteGrams"->BaikovForge`ListData`rGet[plan,"Grams"],
    "DirectVelocities"->BaikovForge`ListData`rGet[plan,"DirectVelocities"],"VelocitySets"->BaikovForge`ListData`rGet[plan,"VelocitySets"],
    "InheritanceParents"->BaikovForge`ListData`rGet[plan,"InheritanceParents"],"Ranks"->BaikovForge`ListData`rGet[plan,"Ranks"],
    "StageISPCounts"->BaikovForge`ListData`rGet[plan,"StageISPCounts",Differences[BaikovForge`ListData`rGet[plan,"Ranks"]]],
    "QuadraticISPs"->BaikovForge`ListData`rGet[completion,"QuadraticISPs"],"VelocityISPs"->(BaikovForge`ListData`rGet[completion,"VelocityISPs"]/.HoldPattern[DP[a_,b_]]:>a b),
    "RepresentationStatus"->"CompleteRepresentationSupported"],
  "CountReport"->BaikovForge`ListData`rGet[plan,"QuadraticCountReport"],"GraphIncidenceData"->incidence,
  "FeynmanGraph"->FeynmanGraphView[rawGraph],"RawFeynmanGraph"->rawGraph,
  "OriginalInputs"->BaikovForge`ListData`rMake["Internal"->BaikovForge`ListData`rGet[original,"OriginalInternal",BaikovForge`ListData`rGet[original,"Internal"]],"External"->BaikovForge`ListData`rGet[original,"OriginalExternal"],
    "Propagators"->BaikovForge`ListData`rGet[original,"Propagators"],"Replacements"->BaikovForge`ListData`rGet[original,"Replacements"],"ISPs"->{}],
  "InputsModified"->False,"Factorized"->False,"ConstructionNotices"->notices];
 views=If[method==="Standard",BaikovForge`ListData`rMake[1->Length[isps],2->isps,3->BaikovForge`ListData`rGet[result,"FeynmanGraph"]],
  BaikovForge`ListData`rMake[1->Length[isps],2->props,3->order,4->rawRules,5->isps,6->isps,
   7->BaikovForge`ListData`rGet[result,"MissingGramDotProducts"],8->incidence,9->BaikovForge`ListData`rGet[result,"FeynmanGraph"]]];
 BaikovForge`ListData`rMake[views,result]
];

linearPropagatorBuild[internal_List,external_List,props_List,replacements_List,method_,representation_,massMode_,searchOptions_,fixed_] := Module[
 {original,loopNames,externalNames,chordRanks,sets,orders,cases={},selected,quadratic,plan,minimum,completion,validation,
  result,answer=Missing["NotConstructed"],attempts=0,failures={},search,setup,normal,rules,ids,order,orderOption,allOrders=True},
 loopNames=If[method==="LBL" && !TrueQ[fixed],SortBy[internal,linearPropagatorNameKey],internal];
 original=linearPropagatorPrepare[loopNames,external,props,replacements];
 If[method==="LBL",ispLoadEngine[]];
 If[!MemberQ[{"LBL","Standard"},method] || !MemberQ[If[method==="Standard",{Automatic,"DotProduct"},{Automatic,"Propagator"}],representation] || massMode=!="Massless",
  fail["InvalidLinearPropagatorSearchOptions","Standard mode with linear propagators accepts dot-product ISPs only; LBL uses quadratic polygon and velocity-dot-product representatives."]];
 If[method==="Standard",
  plan=linearPropagatorStandardPlan[original];completion=linearPropagatorComplete[original,plan,method,searchOptions];
  validation=linearPropagatorCheckCore[original,plan,BaikovForge`ListData`rGet[completion,"ISPs"],method];
  Return[linearPropagatorResult[original,original,plan,completion,validation,method,
    BaikovForge`ListData`rMake["GlobalMinimumConfirmed"->True,"EvaluatedConfigurations"->1,"LoopBasisSearchPerformed"->False,
      "LoopOrderSearchPerformed"->False,"Scope"->"StandardFullGram"]]]];
 If[TrueQ[fixed],
  setup=prepareAlgebra[internal,BaikovForge`ListData`rGet[original,"QuadraticExternal"],BaikovForge`ListData`rGet[original,"QuadraticPropagators"],
    BaikovForge`ListData`rGet[original,"QuadraticReplacements"],{}];
  normal=prepareExternalShifts[setup,BaikovForge`ListData`rGet[original,"GraphData"]];
  rules=BaikovForge`ListData`rGet[normal,"MomentumShiftRules",{}];
  selected=BaikovForge`ListData`rMake[original,"Propagators"->(props/.rules),
    "QuadraticPropagators"->BaikovForge`ListData`rGet[normal,"Propagators"],
    "InputToSelectedRules"->If[rules==={},Thread[internal->internal],rules],
    "SelectedToInputRules"->BaikovForge`ListData`rGet[normal,"InverseMomentumShiftRules",Thread[internal->internal]],
    "LoopDeterminant"->Det[Table[Coefficient[k/.rules,j],{k,internal},{j,internal}]]];
  selected=BaikovForge`ListData`rMake[selected,"Setup"->prepareAlgebra[internal,BaikovForge`ListData`rGet[selected,"External"],{},replacements,BaikovForge`ListData`rGet[selected,"Propagators"]],
    "GraphData"->prepareRepresentationGraph[internal,BaikovForge`ListData`rGet[selected,"QuadraticExternal"],BaikovForge`ListData`rGet[selected,"QuadraticPropagators"],
      BaikovForge`ListData`rGet[selected,"QuadraticReplacements"]]];
  quadratic=linearPropagatorQuadraticPlan[selected,internal];plan=linearPropagatorAugment[selected,internal,quadratic];
  completion=linearPropagatorComplete[selected,plan,method,searchOptions];validation=linearPropagatorCheckCore[selected,plan,BaikovForge`ListData`rGet[completion,"ISPs"],method];
  result=linearPropagatorResult[original,selected,plan,completion,validation,method,
    BaikovForge`ListData`rMake["GlobalMinimumConfirmed"->False,"FixedConfigurationMinimumConfirmed"->True,
      "EvaluatedConfigurations"->1,"LoopBasisSearchPerformed"->False,"LoopOrderSearchPerformed"->False,
      "Scope"->"FixedRoutingAndOrder"]];
  If[TrueQ[BaikovForge`ListData`rGet[normal,"GraphChordShiftingApplied",False]],
   result=BaikovForge`ListData`rMake[result,"ConstructionNotices"->BaikovForge`ListData`rMake[BaikovForge`ListData`rGet[result,"ConstructionNotices"],"GraphChordShifting"->True]]];
  Return[result]];
 externalNames=SortBy[externalSymbolsIn[external],linearPropagatorNameKey];
 original=BaikovForge`ListData`rMake[original,"OriginalInternal"->internal,
  "Velocities"->SortBy[BaikovForge`ListData`rGet[original,"Velocities"],linearPropagatorNameKey]];
 chordRanks=linearPropagatorChordRanks[original,loopNames,externalNames];
 sets=Map[Function[chords,SortBy[chords,chordRanks[[#]]&]],linearPropagatorChordSets[original]];
 search=ispSearchOptions[searchOptions,BaikovForge`ISP`Engine`MomentumPolygonBaikov,{}];
 orderOption=Replace["LoopOrders",Append[search,_->Automatic]];
 orders=Which[orderOption===Automatic,Permutations[loopNames],
  ListQ[orderOption] && Sort[orderOption]===Sort[internal],{orderOption},
  ListQ[orderOption] && AllTrue[orderOption,ListQ[#] && Sort[#]===Sort[internal]&],DeleteDuplicates[orderOption],
  True,fail["InvalidLinearPropagatorLoopOrders","LoopOrders must contain complete loop permutations."]];
 allOrders=Length[orders]===Factorial[Length[internal]];
 If[orders==={},fail["InvalidLinearPropagatorLoopOrders","At least one loop ordering is required."]];
 If[sets==={},fail["LinearPropagatorChordBasesUnavailable","No admissible chord basis was found."]];
 Do[selected=linearPropagatorRoute[original,ids];
  Do[quadratic=linearPropagatorQuadraticPlan[selected,order];plan=linearPropagatorAugment[selected,order,quadratic];
   AppendTo[cases,{BaikovForge`ListData`rGet[plan,"ISPCount"],ids,order}],{order,orders}],{ids,sets}];
 cases=SortBy[cases,Function[entry,{First[entry],chordRanks[[entry[[2]]]],
   (First@FirstPosition[loopNames,#]& /@ entry[[3]])}]];
 minimum=First[First[cases]];
 Do[selected=linearPropagatorRoute[original,candidate[[2]]];quadratic=linearPropagatorQuadraticPlan[selected,candidate[[3]]];
  plan=linearPropagatorAugment[selected,candidate[[3]],quadratic];attempts++;
  result=Catch[completion=linearPropagatorComplete[selected,plan,method,searchOptions];
   validation=linearPropagatorCheckCore[selected,plan,BaikovForge`ListData`rGet[completion,"ISPs"],method];
   linearPropagatorResult[original,selected,plan,completion,validation,method,
    BaikovForge`ListData`rMake["GlobalMinimumConfirmed"->(candidate[[1]]===minimum && (allOrders || minimum===0)),
      "SearchScopeMinimumConfirmed"->(candidate[[1]]===minimum),"TheoreticalMinimumISPCount"->minimum,
      "BestRealizableISPCount"->candidate[[1]],
      "SelectedChordIndices"->BaikovForge`ListData`rGet[selected,"QuadraticIndices"][[candidate[[2]]]],
      "BasisCount"->Length[sets],"OrderingCountPerBasis"->Length[orders],
      "EvaluatedConfigurations"->Length[cases],"CompletionAttempts"->attempts,"LoopBasisSearchPerformed"->True,"LoopOrderSearchPerformed"->(Length[orders]>1),
      "Scope"->If[allOrders,"AllLabelledQuadraticChordBasesAndLoopOrders","AllLabelledChordBasesWithRestrictedOrders"]]],setupTag];
  If[BaikovForge`ListData`rQ[result] && TrueQ[BaikovForge`ListData`rGet[result,"Success",False]],answer=result;Break[]];
  AppendTo[failures,result],{candidate,cases}];
 If[!MissingQ[answer],Return[answer]];
 fail["LinearPropagatorISPConstructionFailed","No candidate passed augmented Gram substitution.",BaikovForge`ListData`rMake["Causes"->failures]]
];
