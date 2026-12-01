(* Standard products use the direct-sum incidence blocks. A shared exact
   coordinate map covers their local Grams; mixed angular directions are not
   introduced merely to complete an unnecessary global Gram. *)
standardFactorGeometry[setup_,graph_,decomposition_] := Module[
 {internal=BaikovForge`ListData`rGet[setup,"Internal"],atoms=BaikovForge`ListData`rGet[setup,"ExternalBasis"],
  momenta=BaikovForge`ListData`rGet[graph,"PropagatorMomenta"],blocks=BaikovForge`ListData`rGet[decomposition,"LoopBlocks"],
  flow,used={},labels={},sources={},rank,indices,chosen,ids,matrix,forward,inverse,
  selected,boundary,rows,external,momentaOriginal={},targets={},dimensions={}},
 flow=Table[Coefficient[q,k],{q,momenta},{k,internal}];
 Do[rank=flowRank[flow[[block]]];
  indices=Select[Range[Length[internal]],AnyTrue[flow[[block,#]],#=!=0&]&];
  chosen=If[Length[indices]===rank && Intersection[internal[[indices]],used]==={},
    internal[[indices]],Take[Select[internal,!MemberQ[used,#]&],rank]];
  ids=ispIndependentRows[flow[[block]],Length[internal]];
  AppendTo[labels,chosen];
  AppendTo[sources,If[Length[indices]===rank && chosen===internal[[indices]],
    chosen,momenta[[block[[ids]]]]]];
  used=Join[used,chosen],{block,blocks}];
 matrix=Table[Coefficient[q,k],{q,Flatten[sources]},{k,internal}];
 If[!MemberQ[{-1,1},Det[matrix]],
  fail["InvalidFactorLoopTransformation","The factor loop coordinates are not unimodular."]];
 forward=Thread[internal->Together /@ (Inverse[matrix].
    (Flatten[labels]-(Flatten[sources]/.Thread[internal->0])))];
 inverse=Thread[Flatten[labels]->Flatten[sources]];
 selected=Expand[momenta/.forward];
 If[!intZero[Expand[(momenta/.forward/.inverse)-momenta]],
  fail["FactorLoopRoundTripFailed","The factor loop transformation failed its inverse check."]];
 Do[boundary=BaikovForge`ListData`rGet[ispFactorBoundary[graph,blocks[[i]]],"External"];
  If[!freeQ[boundary,internal] || !zeroQ[Total[boundary]],
   fail["InvalidFactorBoundary","A factor boundary contains loop momentum or fails conservation."]];
  If[!freeQ[selected[[blocks[[i]]]],Complement[internal,labels[[i]]]],
   fail["NonSeparatedFactorMomenta","A factor contains a loop from another incidence block."]];
  rows=Table[Coefficient[q,p],
    {q,Join[boundary,Expand[selected[[blocks[[i]]]]/.Thread[internal->0]]]},{p,atoms}];
  rows=rows[[ispIndependentRows[rows,Length[atoms]]]];
  (* Prefer original external symbols for coordinate subspaces. Otherwise the
     exact independent boundary combinations are the Gram arguments. *)
  indices=Select[Range[Length[atoms]],flowRank[Append[rows,UnitVector[Length[atoms],#]]]===Length[rows]&];
  external=If[Length[indices]===Length[rows],atoms[[indices]],rows.atoms];
  AppendTo[dimensions,{Length[labels[[i]]],Length[external]}];
  AppendTo[momentaOriginal,Join[sources[[i]],external]];
  targets=Join[targets,Flatten[Table[DP[sources[[i,a]],sources[[i,b]]],
     {a,Length[sources[[i]]]},{b,a,Length[sources[[i]]]}]],
    Flatten[Table[DP[q,p],{q,sources[[i]]},{p,external}]]],{i,Length[blocks]}];
 BaikovForge`ListData`rMake["Momenta"->momentaOriginal,"Targets"->targets,"Dimensions"->dimensions,
  "LoopTransformation"->forward,"InverseLoopTransformation"->inverse]
];

standardFactorCoordinates[setup_,graph_,decomposition_,jacobian_:True] := Module[
 {geometry=standardFactorGeometry[setup,graph,decomposition],targets,t,columns,projection,
  a=BaikovForge`ListData`rGet[setup,"A"],c=BaikovForge`ListData`rGet[setup,"c"],coordinates=BaikovForge`ListData`rGet[setup,"Coordinates"],
  eligible,system,ids,selected,inverse,variables,expressions,dependent,rows,raws,atoms,b,d,
  coefficients,constants,values,rules,matrices,externalMatrices,pairs,dimensions,n,head,extHead},
 targets=BaikovForge`ListData`rGet[geometry,"Targets"];n=Length[targets];
 t=BaikovForge`ListData`rLookup[spAffine[#,setup]& /@ targets,"Coefficients"];
 columns=ispIndependentRows[Transpose[t],n];
 If[Length[columns]=!=n,fail["DependentFactorScalarProducts","The local factor bases are not independent."]];
 projection=Inverse[t[[All,columns]]];
 eligible=Select[Range[Length[a]],intZero[a[[#]]-a[[#,columns]].projection.t]&];
 If[!SubsetQ[eligible,Range[Length[BaikovForge`ListData`rGet[setup,"Propagators"]]]],
  fail["NonLocalPhysicalPropagator","A physical denominator lies outside the factor Gram space."]];
 rows=(a[[#,columns]].projection& /@ eligible);
 system=globalSystem[rows,c[[eligible]],coordinates[[eligible]],eligible,n];
 If[BaikovForge`ListData`rGet[system,"Rank"]<n,
  fail["InsufficientStandardVariables","The supplied coordinates do not span the factor Grams."]];
 ids=BaikovForge`ListData`rLookup[BaikovForge`ListData`rGet[system,"Records"],"ID"];
 selected=a[[ids,columns]].projection;inverse=Inverse[selected];variables=coordinates[[ids]];
 expressions=coordinates;
 Do[expressions[[j]]=Together[(a[[j,columns]].projection.inverse).
    (variables-c[[ids]])+c[[j]]],{j,eligible}];
 dependent=Complement[eligible,ids];dimensions=BaikovForge`ListData`rGet[geometry,"Dimensions"];
 raws=intGramMatrix /@ BaikovForge`ListData`rGet[geometry,"Momenta"];
 atoms=DeleteDuplicates[Flatten[raws]];
 rows=spAffine[#,setup]& /@ atoms;b=BaikovForge`ListData`rLookup[rows,"Coefficients"];d=BaikovForge`ListData`rLookup[rows,"Constant"];
 coefficients=Together /@ (b[[All,columns]].projection.inverse);
 constants=Together /@ (d-coefficients.c[[ids]]);
 values=Together /@ (coefficients.variables+constants);rules=Thread[atoms->values];
 If[!intZero[coefficients.a[[ids]]-b] ||
    !intZero[(values/.Thread[coordinates->BaikovForge`ListData`rGet[setup,"NormalizedP"]])-BaikovForge`ListData`rLookup[rows,"Expression"]] ||
    !freeQ[values,BaikovForge`ListData`rGet[setup,"Internal"]],
  fail["InvalidStandardGramSubstitution","The factor Gram substitution failed exact validation."]];
 matrices=raws/.rules;
 externalMatrices=MapThread[If[#2[[2]]===0,{},#1[[#2[[1]]+1;;,#2[[1]]+1;;]]]&,{matrices,dimensions}];
 pairs=Table[head=Symbol["BaikovForge`G"<>ToString[i]];
  extHead=Symbol["BaikovForge`G"<>ToString[i]<>"Ext"];
  gramDisplayHead[head];gramDisplayHead[extHead];
  {If[dimensions[[i,2]]===0,1,Apply[extHead,Drop[BaikovForge`ListData`rGet[geometry,"Momenta"][[i]],dimensions[[i,1]]]]],
   Apply[head,BaikovForge`ListData`rGet[geometry,"Momenta"][[i]]]},{i,Length[dimensions]}];
 BaikovForge`ListData`rMake["Setup"->setup,"Geometry"->geometry,"NumberOfStandardVariables"->n,
  "InputRank"->Length[ids],"IndependentIntegrationVariableIDs"->ids,
  "IntegrationVariables"->variables,"OriginalVariableExpressions"->expressions,
  "UnrepresentedVariableIDs"->Complement[Range[Length[a]],eligible],
  "DependentVariableRules"->Thread[coordinates[[dependent]]->expressions[[dependent]]],
  "CoordinateValidation"->True,"GramValidation"->True,"GramPairs"->pairs,
  "FactorGramBaikovMatrices"->matrices,"FactorExternalGramBaikovMatrices"->externalMatrices,
  "GramScalarProductRules"->rules,"GramScalarProducts"->atoms,
  "MatrixEquation"->LBLMatrixEquation[atoms,coefficients,variables,constants],
  If[TrueQ[jacobian],"JacobianFactor"->1/Det[selected],Sequence@@{}]]
];

standardFactorCheck[setup_,graph_,decomposition_] := Module[{input},
 input=standardFactorCoordinates[setup,graph,decomposition,False];
 BaikovForge`ListData`rMake["Verified"->True,"Method"->"Standard","Validator"->"CheckStandardBaikov",
  "Scope"->"ComponentGramScalarProductSubstitution","DeterminantsComputed"->False,
  "Internal"->BaikovForge`ListData`rGet[setup,"Internal"],"GramPairs"->BaikovForge`ListData`rGet[input,"GramPairs"],
  "Grams"->BaikovForge`ListData`rGet[input,"GramPairs"][[All,2]],
  "GramMatrices"->BaikovForge`ListData`rGet[input,"FactorGramBaikovMatrices"],
  "ReferenceGramMatrices"->BaikovForge`ListData`rGet[input,"FactorExternalGramBaikovMatrices"],
  "ScalarProductRules"->BaikovForge`ListData`rGet[input,"GramScalarProductRules"],
  "IndependentVariables"->BaikovForge`ListData`rGet[input,"IntegrationVariables"],
  "IntegrationDimension"->BaikovForge`ListData`rGet[input,"NumberOfStandardVariables"],"InputRank"->BaikovForge`ListData`rGet[input,"InputRank"],
  "CoordinateDefinitions"->BaikovForge`ListData`rGet[setup,"CoordinateDefinitions"],"MatrixEquation"->BaikovForge`ListData`rGet[input,"MatrixEquation"],
  "Checks"->BaikovForge`ListData`rMake["CoordinateValidation"->True,"GramValidation"->True]]
];

Options[standardFactorBuild]=Options[StandardBaikov];
standardFactorBuild[setup_,graph_,decomposition_,OptionsPattern[]] := Module[
 {input=standardFactorCoordinates[setup,graph,decomposition],dimension=OptionValue["Dimension"],
  dimensions,gammaArguments,powers,n,loops,pairs,prefactor,expression,views,data,unrepresented,ispPowers},
 dimensions=BaikovForge`ListData`rGet[BaikovForge`ListData`rGet[input,"Geometry"],"Dimensions"];loops=Total[dimensions[[All,1]]];
 n=BaikovForge`ListData`rGet[input,"NumberOfStandardVariables"];intDimension[dimension,input];
 gammaArguments=Flatten[Table[Table[(dimension+1-dim[[2]]-ell)/2,{ell,dim[[1]]}],{dim,dimensions}]];
 input=BaikovForge`ListData`rMake[input,"NumberOfLoops"->loops,"Dimension"->dimension,
  "PiFactor"->Pi^((loops-n)/2),"GammaNormalization"->Times@@(1/(Gamma /@ gammaArguments))];
 input=LBLBuildPropagatorFactor[input,"PropagatorPowers"->OptionValue["PropagatorPowers"]];
 If[BaikovForge`ListData`rFailureQ[input],Return[input]];
 ispPowers=intPowers[OptionValue["ISPPowers"],Length[BaikovForge`ListData`rGet[setup,"ISPs"]],
   ConstantArray[0,Length[BaikovForge`ListData`rGet[setup,"ISPs"]]],input];
 unrepresented=BaikovForge`ListData`rGet[input,"UnrepresentedVariableIDs"]-Length[BaikovForge`ListData`rGet[setup,"Propagators"]];
 If[!AllTrue[ispPowers[[unrepresented]],zeroQ],
  fail["UnrepresentedFactorISP","A powered ISP lies outside the product Gram coordinates."]];
 input=LBLBuildISPFactor[input,"ISPPowers"->OptionValue["ISPPowers"],"Numerator"->OptionValue["Numerator"]];
 If[BaikovForge`ListData`rFailureQ[input],Return[input]];
 input=LBLBuildNormalization[input,"NormalizationConvention"->OptionValue["NormalizationConvention"],
   "PhaseConventionFactor"->OptionValue["PhaseConventionFactor"]];
 If[BaikovForge`ListData`rFailureQ[input],Return[input]];
 powers=({(#[[2]]-dimension+1)/2,(dimension-#[[2]]-#[[1]]-1)/2}& /@ dimensions);
 pairs=BaikovForge`ListData`rGet[input,"GramPairs"];prefactor=BaikovForge`ListData`rGet[input,"OverallNormalization"];
 expression=prefactor BaikovForge`ListData`rGet[input,"TransformedPropagatorFactor"] BaikovForge`ListData`rGet[input,"NumeratorFactor"]
   (Times@@Flatten[MapThread[MapThread[Power,{#1,#2}]&,{pairs,powers}]]);
 views=BaikovForge`ListData`rMake[0->BaikovForge`ListData`rGet[graph,"Graph"],1->expression,2->pairs,3->prefactor,
  4->BaikovForge`ListData`rGet[input,"IntegrationVariables"],5->BaikovForge`ListData`rGet[input,"MatrixEquation"],6->cutCoordinateRules[setup]];
 data=BaikovForge`ListData`rMake[BaikovForge`ListData`rKeyTake[input,{"NumberOfStandardVariables","InputRank","JacobianFactor",
    "CoordinateValidation","GramValidation","DependentVariableRules"}],
  interfaceLazyData[pairs,BaikovForge`ListData`rGet[input,"FactorExternalGramBaikovMatrices"],BaikovForge`ListData`rGet[input,"FactorGramBaikovMatrices"],"Standard"],
  "NumberOfLoops"->loops,"ExternalDimension"->BaikovForge`ListData`rGet[setup,"ExternalDimension"],
  "FactorDimensions"->dimensions,"FactorGeometry"->BaikovForge`ListData`rGet[input,"Geometry"],
  "GammaArguments"->gammaArguments,"GramPowerList"->interfaceGramPowerList[pairs,powers],
  "CutMetadata"->cutMetadata[input],"ConstructionNotices"->BaikovForge`ListData`rMake["FactorizedSubgraphs"->True,
    "LinearlyDependentVariables"->(Length[BaikovForge`ListData`rGet[setup,"Coordinates"]]>n)]];
 StandardResult[views,data]
];
