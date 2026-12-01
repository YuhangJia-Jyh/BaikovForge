(* Complete the velocity-augmented Grams through the same affine-coordinate,
   physical-factor, normalization, lazy-Gram and public List interfaces. *)
linearPropagatorRepresentationDispatch[method_,args_List,options_List,enabled_] := Module[{ordinaryOptions},
 ordinaryOptions=DeleteCases[options,Rule["LinearPropagators",_]|RuleDelayed["LinearPropagators",_]];
 If[enabled===False,
  If[method==="Standard",standardBuild[Sequence@@args,Sequence@@ordinaryOptions],
   interfaceBuildLBL[Sequence@@args,Sequence@@ordinaryOptions]],
  linearPropagatorBuildRepresentation[Sequence@@args,method,Sequence@@options]]
];

(* The ordered local scalar products define the LBL measure. Derive its signed
   Jacobian from the actual selected physical/ISP coordinates, including the
   coefficients of linear matter denominators. No doubled-SP convention is used. *)
linearPropagatorLBLCoordinates[setup_,plan_,check_] := Module[
 {a=BaikovForge`ListData`rGet[setup,"A"],c=BaikovForge`ListData`rGet[setup,"c"],basis=BaikovForge`ListData`rGet[setup,"CommonBasis"],
  coordinates=BaikovForge`ListData`rGet[setup,"Coordinates"],local,affine,s,cs,n,ids,variables,reps,t,f,det,
  physical,v,offset,expressions,dependent},
 local=Flatten[Map[Function[q,Prepend[DP[First[q],#]& /@ Rest[q],DP[First[q],First[q]]]],
   BaikovForge`ListData`rGet[plan,"Grams"]],1];
 affine=spAffine[#,setup]& /@ local;s=BaikovForge`ListData`rLookup[affine,"Coefficients"];cs=BaikovForge`ListData`rLookup[affine,"Constant"];
 n=Length[local];variables=BaikovForge`ListData`rGet[check,"IndependentVariables"];ids=First /@ variables;
 If[linearPropagatorRank[s,Length[basis]]=!=n || Length[ids]=!=n,
  fail["LinearPropagatorLBLDimensionMismatch","The original coordinates do not match the ordered Gram measure."]];
 reps=globalRepresent[s,cs,a[[ids]],c[[ids]],local,basis,Range[n]];
 If[!AllTrue[reps,spZeroRowQ[BaikovForge`ListData`rGet[#,"ResidualCoefficients"]]&],
  fail["LinearPropagatorJacobianDirections","An original denominator lies outside the ordered scalar-product space."]];
 t=BaikovForge`ListData`rLookup[reps,"RepresentationCoefficients"];f=Together /@ (c[[ids]]-t.cs);det=Det[t];
 If[zeroQ[det] || !intZero[a[[ids]]-t.s] || !intZero[c[[ids]]-t.cs-f],
  fail["LinearPropagatorJacobianValidation","The signed affine coordinate Jacobian is invalid."]];
 physical=globalRepresent[a,c,a,c,coordinates,basis,ids];
 If[!AllTrue[physical,spZeroRowQ[BaikovForge`ListData`rGet[#,"ResidualCoefficients"]]&],
  fail["LinearPropagatorPhysicalDirections","An original propagator or ISP cannot be represented."]];
 v=BaikovForge`ListData`rLookup[physical,"RepresentationCoefficients"][[All,ids]];
 offset=Together /@ (c-v.c[[ids]]);expressions=Together /@ (v.variables+offset);
 If[!intZero[a-v.a[[ids]]] || !intZero[c-v.c[[ids]]-offset],
  fail["LinearPropagatorCoordinateValidation","The physical coordinate round trip failed."]];
 dependent=Complement[Range[Length[a]],ids];
 BaikovForge`ListData`rMake["Setup"->setup,"NumberOfLBLVariables"->n,"InputRank"->Length[ids],
  "IndependentIntegrationVariableIDs"->ids,"IntegrationVariables"->variables,
  "OriginalVariableExpressions"->expressions,"VariableRepresentationMatrix"->v,
  "VariableRepresentationConstants"->offset,
  "DependentVariableRules"->Thread[coordinates[[dependent]]->expressions[[dependent]]],
  "VariableRankCheck"->BaikovForge`ListData`rMake["Verified"->True],"CoordinateValidation"->True,
  "JacobianFactor"->Together[1/det],
  "JacobianData"->BaikovForge`ListData`rMake["IntegrationCoordinates"->variables,"ScalarProductCoordinates"->local,
    "ScalarProductCoordinateMatrix"->s,"ScalarProductCoordinateConstants"->cs,
    "CoordinateTransformationMatrix"->t,"CoordinateShiftTerms"->f,
    "JacobianDeterminant"->det,"InverseJacobian"->Together[1/det],
    "TransformationIdentityVerified"->True,
    "OrientationConvention"->"Ordered differentials; signed inverse determinant"]]
];

linearPropagatorRepresentationGraph[prepared_] := Module[{graph,shape,ids},
 graph=BaikovForge`ListData`rGet[BaikovForge`ListData`rGet[prepared,"GraphData"],"Graph"];ids=BaikovForge`ListData`rGet[prepared,"QuadraticIndices"];
 shape=EdgeShapeFunction/.Options[graph,EdgeShapeFunction];
 shape=shape/.Row[{"Propagator ",j_Integer}]:>Row[{"Propagator ",ids[[j]]}];
 Graph[graph,EdgeShapeFunction->shape]
];

linearPropagatorBuildRepresentation[internal_List,external_List,props_List,replacements_List,isps_List,
 method_,opts:OptionsPattern[]] := Block[{$DiagnosticPrinting=False},Catch[Module[
 {state,prepared,plan,check,setup,input,order,selectedProps,selectedISPs,loops,ext,n,
  dimension=OptionValue["Dimension"],references,pairs,powers,gammaArguments,gramProduct,
  expression,views,data,graph,notice,numerator},
 If[OptionValue["LinearPropagators"]=!=True,
  fail["InvalidLinearPropagatorsOption","LinearPropagators must be True or False."]];
 state=linearPropagatorInputState[internal,external,props,replacements,isps,method];
 If[!AllTrue[{opts},MemberQ[First /@ Options[If[method==="Standard",StandardBaikov,LbLBaikov]],First[#]]&],
  fail["InvalidLinearPropagatorRepresentationOptions","An unsupported representation option was supplied."]];
 If[method==="LBL" && OptionValue["IntegrandSimplification"]=!=None,
  fail["InvalidIntegrandSimplification","Apply simplification explicitly to the returned expression."]];
 prepared=BaikovForge`ListData`rGet[state,"Prepared"];plan=BaikovForge`ListData`rGet[state,"Plan"];order=BaikovForge`ListData`rGet[plan,"Order"];
 selectedProps=BaikovForge`ListData`rGet[prepared,"Propagators"];selectedISPs=BaikovForge`ListData`rGet[state,"ISPs"];
 check=linearPropagatorCheckCore[prepared,plan,selectedISPs,method];
 (* Scalar parsing accepts both quadratic and linear entries. Restore their
    physical/ISP ownership before reusing the ordinary integral factor builders. *)
 setup=prepareAlgebra[order,BaikovForge`ListData`rGet[prepared,"External"],{},replacements,Join[selectedProps,selectedISPs]];
 If[BaikovForge`ListData`rFailureQ[setup],Throw[setup,setupTag]];
 setup=BaikovForge`ListData`rMake[setup,"Propagators"->selectedProps,"ISPs"->selectedISPs,
  "OriginalPropagators"->props,"OriginalISPs"->isps];
 loops=Length[order];intDimension[dimension,BaikovForge`ListData`rMake["Setup"->setup]];
 If[method==="Standard",
  input=standardCoordinates[setup];n=BaikovForge`ListData`rGet[input,"NumberOfStandardVariables"];
  ext=BaikovForge`ListData`rGet[setup,"ExternalDimension"];references={ext};
  pairs={{If[ext===0,1,Apply[GExt,BaikovForge`ListData`rGet[setup,"ExternalBasis"]]],Apply[G,First[BaikovForge`ListData`rGet[plan,"Grams"]]]}};
  powers={{(ext-dimension+1)/2,(dimension-ext-loops-1)/2}};
  gammaArguments=Table[(dimension+1-ext-ell)/2,{ell,loops}];
  input=BaikovForge`ListData`rMake[input,"NumberOfLBLVariables"->n,"VariableRankCheck"->BaikovForge`ListData`rMake["Verified"->True],
   "JacobianData"->BaikovForge`ListData`rMake["IntegrationCoordinates"->BaikovForge`ListData`rGet[input,"IntegrationVariables"],
     "ScalarProductCoordinates"->BaikovForge`ListData`rGet[setup,"CommonBasis"],
     "InverseJacobian"->BaikovForge`ListData`rGet[input,"JacobianFactor"]]],
  input=linearPropagatorLBLCoordinates[setup,plan,check];n=BaikovForge`ListData`rGet[input,"NumberOfLBLVariables"];
  references=(Length[#]-1& /@ BaikovForge`ListData`rGet[plan,"Grams"]);
  pairs=MapIndexed[Function[{q,index},{If[Length[q]===1,1,gramForm[First[index],Rest[q],"Ext"]],
    gramForm[First[index],q]}],BaikovForge`ListData`rGet[plan,"Grams"]];
  powers=({(#-dimension+1)/2,(dimension-#-2)/2}& /@ references);
  gammaArguments=(dimension-#)/2& /@ references];
 If[BaikovForge`ListData`rGet[input,"IntegrationVariables"]=!=BaikovForge`ListData`rGet[check,"IndependentVariables"],
  fail["LinearPropagatorCoordinateOrderMismatch","Gram substitution and measure use different coordinate orders."]];
 input=BaikovForge`ListData`rMake[input,"NumberOfLoops"->loops,"Dimension"->dimension,"ReferenceDimensions"->references,
  "PiFactor"->Pi^((loops-n)/2),"GammaArguments"->gammaArguments,
  "GammaNormalization"->Times@@(1/(Gamma /@ gammaArguments))];
 input=LBLBuildPropagatorFactor[input,"PropagatorPowers"->OptionValue["PropagatorPowers"]];
 If[BaikovForge`ListData`rFailureQ[input],Throw[input,setupTag]];
 numerator=OptionValue["Numerator"]/.BaikovForge`ListData`rGet[state,"MomentumShiftRules"];
 input=LBLBuildISPFactor[input,"ISPPowers"->OptionValue["ISPPowers"],"Numerator"->numerator];
 If[BaikovForge`ListData`rFailureQ[input],Throw[input,setupTag]];
 input=LBLBuildIntegrationMeasure[input];If[BaikovForge`ListData`rFailureQ[input],Throw[input,setupTag]];
 If[method==="LBL",input=LBLBuildIntegrationDomain[input,
  "IntegrationDomain"->OptionValue["IntegrationDomain"],"ContourSpecification"->OptionValue["ContourSpecification"]];
  If[BaikovForge`ListData`rFailureQ[input],Throw[input,setupTag]]];
 input=LBLBuildNormalization[input,"NormalizationConvention"->OptionValue["NormalizationConvention"],
  "PhaseConventionFactor"->OptionValue["PhaseConventionFactor"]];
 If[BaikovForge`ListData`rFailureQ[input],Throw[input,setupTag]];
 gramProduct=Times@@MapThread[#1[[1]]^#2[[1]] #1[[2]]^#2[[2]]&,{pairs,powers}];
 expression=BaikovForge`ListData`rGet[input,"OverallNormalization"] BaikovForge`ListData`rGet[input,"TransformedPropagatorFactor"]
   BaikovForge`ListData`rGet[input,"NumeratorFactor"] gramProduct;
 graph=linearPropagatorRepresentationGraph[prepared];
 notice=BaikovForge`ListData`rMake["FactorizedSubgraphs"->False,
  "LinearlyDependentVariables"->(Length[BaikovForge`ListData`rGet[setup,"A"]]>BaikovForge`ListData`rGet[input,"InputRank"]),
  "GraphChordShifting"->BaikovForge`ListData`rGet[prepared,"GraphChordShiftingApplied",False]];
 views=BaikovForge`ListData`rMake[0->graph,1->expression,2->pairs,3->BaikovForge`ListData`rGet[input,"OverallNormalization"],
  4->BaikovForge`ListData`rGet[input,"IntegrationVariables"],5->BaikovForge`ListData`rGet[check,"MatrixEquation"],6->cutCoordinateRules[setup]];
 data=BaikovForge`ListData`rMake[interfaceLazyData[pairs,BaikovForge`ListData`rGet[check,"ReferenceGramMatrices"],BaikovForge`ListData`rGet[check,"GramMatrices"],method],
  "LinearPropagators"->True,"NumberOfLoops"->loops,"NumberOfStandardVariables"->n,
  "NumberOfLBLVariables"->n,"Dimension"->dimension,"GammaArguments"->gammaArguments,
  "GramPowerList"->interfaceGramPowerList[pairs,powers],"CutMetadata"->cutMetadata[input],
  "JacobianData"->BaikovForge`ListData`rGet[input,"JacobianData"],"Validation"->check,
  "ConstructionNotices"->notice];
 If[method==="Standard",StandardResult[views,data],LBLResult[views,data]]
],setupTag]];

(* The switch is explicit on representations as well as searches. Ordinary
   calls still enter their original builders, with no graph/algebra changes. *)
Options[LbLBaikov]=Append[Options[LbLBaikov],"LinearPropagators"->False];
Options[StandardBaikov]=Append[Options[StandardBaikov],"LinearPropagators"->False];
Options[buildLBLRecord]=Options[LbLBaikov];
Options[buildStandardRecord]=Options[StandardBaikov];
Options[BaikovForge`LbLBaikovDetails]=Join[Options[LbLBaikov],{"GramForm"->"Names"}];
Options[BaikovForge`StandardBaikovDetails]=Join[Options[StandardBaikov],{"GramForm"->"Names"}];
Options[linearPropagatorBuildRepresentation]=DeleteDuplicatesBy[Join[Options[LbLBaikov],Options[StandardBaikov]],First];
LbLBaikov::usage = LbLBaikov::usage<>" The string option LinearPropagators->True enables quadratic and linear propagators with velocity-augmented loop Grams.";
StandardBaikov::usage = StandardBaikov::usage<>" The string option LinearPropagators->True enables linear propagators and the full loop/external Gram.";
BaikovForge`LbLBaikovDetails::usage = BaikovForge`LbLBaikovDetails::usage<>" LinearPropagators->True (string option) uses the same seven-item List for velocity-augmented Grams.";
BaikovForge`StandardBaikovDetails::usage = BaikovForge`StandardBaikovDetails::usage<>" LinearPropagators->True (string option) preserves the same output layout.";
