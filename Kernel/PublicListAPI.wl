(* Public expression and seven-item Details interfaces. Internal records and
   caches use Lists; the legacy flag is reserved for numerical regression. *)
BaikovForge`LbLBaikovDetails::usage = "LbLBaikovDetails[internal,external,propagators,replacements,isps,options] returns {graph,namedExpression,grams,prefactor,variables,matrixEquation,definitions}. Use double brackets to select items. GramForm is Names (default), Polynomials, Matrices, Rules or Powers.";
BaikovForge`StandardBaikovDetails::usage = "StandardBaikovDetails[internal,external,propagators,replacements,isps,options] returns the same seven-item List as LbLBaikovDetails for the Standard representation. Factorized graphs have one external/full Gram pair per loop factor.";
LbLBaikov::usage = "LbLBaikov[internal,external,propagators,replacements,isps,options] returns the complete expression in Baikov variables, with Gram determinants evaluated and no extra simplification. Missing pure loop squares first use external translations; if necessary, a graph-based chord routing retains existing pure-square chords and announces the loop redefinition. Use LbLBaikovDetails for the seven-item information List.";
StandardBaikov::usage = "StandardBaikov[internal,external,propagators,replacements,isps,options] returns the complete Standard expression in Baikov variables, with Gram determinants evaluated and no extra simplification. Factorized graphs use component Grams and their product, retaining physical edge indices. Use StandardBaikovDetails for the seven-item information List.";
BaikovLBLISPs::usage = "BaikovLBLISPs[internal,external,propagators,replacements,options] searches for a minimum-ISP LbL parametrization and returns {isps,count,graph,propagators,loopOrder,transformation,additionalInformation,arguments}. Use LbLBaikov@@Last[ispData]. LinearPropagators->True is an opt-in string option.";
BaikovStdISPs::usage = "BaikovStdISPs[internal,external,propagators,replacements,options] returns the same eight-item ISP List as BaikovLBLISPs. Use StandardBaikov@@Last[ispData]. With LinearPropagators->True, generated ISPs are dot products.";
FindBaikovISPs::usage = "FindBaikovISPs[internal,external,propagators,replacements,options] returns the LBL or Standard ISP List according to Method. Last[ispData] contains the representation inputs. No input variables are modified.";
CompleteLBLISPs::usage = "CompleteLBLISPs[internal,external,propagators,replacements,options] constructs ISPs for the specified propagators and left-to-right loop order, without searching alternative bases or orders. Necessary initial shifting may change the routing and is reported when graph-based chord selection is used. Returns the same eight-item ISP List as BaikovLBLISPs. Use LbLBaikov@@Last[ispData].";
CheckLBLBaikov::usage = "CheckLBLBaikov[internal,external,propagators,replacements,isps] returns validation information as {key,value} rows, without evaluating Gram determinants or constructing the complete expression.";
CheckStandardBaikov::usage = "CheckStandardBaikov[internal,external,propagators,replacements,isps] returns validation information as {key,value} rows, without evaluating Gram determinants or constructing the complete expression.";
BaikovForge`LbLBaikovDetails::failed = LbLBaikov::failed;
BaikovForge`LbLBaikovDetails::graph = LbLBaikov::graph;
BaikovForge`LbLBaikovDetails::shift = LbLBaikov::shift;
BaikovForge`StandardBaikovDetails::failed = StandardBaikov::failed;
BaikovForge`StandardBaikovDetails::graph = StandardBaikov::graph;
If[!ValueQ[$legacyListAPI],$legacyListAPI=False];
representationMessage[BaikovForge`LbLBaikovDetails] := Message[BaikovForge`LbLBaikovDetails::failed];
representationMessage[BaikovForge`LbLBaikovDetails,"Graph"] := Message[BaikovForge`LbLBaikovDetails::graph];
representationMessage[BaikovForge`StandardBaikovDetails] := Message[BaikovForge`StandardBaikovDetails::failed];
representationMessage[BaikovForge`StandardBaikovDetails,"Graph"] := Message[BaikovForge`StandardBaikovDetails::graph];
Options[buildLBLRecord]=Options[LbLBaikov];
buildLBLRecord[caller_,internal_List,external_List,props_List,replacements_List,isps_List,opts:OptionsPattern[]] :=
 representationCall[caller,LBLResult,linearPropagatorRepresentationDispatch["LBL",{internal,external,props,replacements,isps},{opts},OptionValue["LinearPropagators"]]];
Options[buildStandardRecord]=Options[StandardBaikov];
buildStandardRecord[caller_,internal_List,external_List,props_List,replacements_List,isps_List,opts:OptionsPattern[]] :=
 representationCall[caller,StandardResult,linearPropagatorRepresentationDispatch["Standard",{internal,external,props,replacements,isps},{opts},OptionValue["LinearPropagators"]]];
(* Expression-only results keep Cut provenance in a separate List cache.
   Conflicting physical/ISP classifications are never guessed. *)
If[!ListQ[$expressionCutRecords],$expressionCutRecords={}];
rememberCutExpression[expression_,metadata_] := Module[{signature,matching},
 signature=BaikovForge`ListData`rLookup[metadata,{"PropagatorVariables","PropagatorExpressions","PropagatorPowers","ISPVariables"}];
 matching=Select[Range[Length[$expressionCutRecords]],
  First[$expressionCutRecords[[#]]]===expression && $expressionCutRecords[[#,2]]===signature&];
 If[matching==={},AppendTo[$expressionCutRecords,{expression,signature,metadata}],
  $expressionCutRecords[[First[matching],3]]=metadata];
];
expressionCutMetadata[expression_] := Module[{matches},
 matches=Select[$expressionCutRecords,First[#]===expression&];
 If[Length[matches]===1,Last[First[matches]],Missing["CutMetadataUnavailable"]]
];
listExpression[result_] := Module[{value},
 If[BaikovForge`ListData`rFailureQ[result],Return[$Failed]];
 value=result[1,2];If[BaikovForge`ListData`rFailureQ[value],Return[$Failed]];
 rememberCutExpression[value,cutAttachGramSource[result]];
 value
];
listDetails[result_,form_] := Module[{grams,stages},
 If[BaikovForge`ListData`rFailureQ[result],Return[$Failed]];
 stages=Length[result[2]];
 grams=Switch[form,"Names",result[2],
  "Polynomials",Table[result[2,i,j],{i,stages},{j,2}],
  "Matrices",Table[result[2,i,j,"Matrix"],{i,stages},{j,2}],
  "Rules",Table[result[2,i],{i,stages}],"Powers",result[2,"Powers"],_,
   If[Head[result]===LBLResult,Message[BaikovForge`LbLBaikovDetails::failed],Message[BaikovForge`StandardBaikovDetails::failed]];
   Return[$Failed]];
 If[!FreeQ[grams,BaikovForge`ListData`failureTag],Return[$Failed]];
 {FeynmanGraphView[result[0,"Graph"]],result[1],grams,result[3],result[4],result[5],result[6]}
];
Clear[LbLBaikov,StandardBaikov];
LbLBaikov[internal_List,external_List,props_List,replacements_List,isps_List,opts:OptionsPattern[]] := Module[{r},
 r=buildLBLRecord[LbLBaikov,internal,external,props,replacements,isps,opts];
 If[TrueQ[$legacyListAPI],r,listExpression[r]]];
StandardBaikov[internal_List,external_List,props_List,replacements_List,isps_List,opts:OptionsPattern[]] := Module[{r},
 r=buildStandardRecord[StandardBaikov,internal,external,props,replacements,isps,opts];
 If[TrueQ[$legacyListAPI],r,listExpression[r]]];
LbLBaikov[___] := (Message[LbLBaikov::failed];If[TrueQ[$legacyListAPI],BaikovForge`ListData`rFailure["InvalidLbLBaikovArguments",BaikovForge`ListData`rMake[]],$Failed]);
StandardBaikov[___] := (Message[StandardBaikov::failed];If[TrueQ[$legacyListAPI],BaikovForge`ListData`rFailure["InvalidStandardBaikovArguments",BaikovForge`ListData`rMake[]],$Failed]);
Options[BaikovForge`LbLBaikovDetails]=Join[Options[LbLBaikov],{"GramForm"->"Names"}];
Options[BaikovForge`StandardBaikovDetails]=Join[Options[StandardBaikov],{"GramForm"->"Names"}];
BaikovForge`LbLBaikovDetails[internal_List,external_List,props_List,replacements_List,isps_List,opts:OptionsPattern[]] :=
 listDetails[buildLBLRecord[BaikovForge`LbLBaikovDetails,internal,external,props,replacements,isps,
  Sequence@@FilterRules[{opts},Options[LbLBaikov]]],OptionValue["GramForm"]];
BaikovForge`StandardBaikovDetails[internal_List,external_List,props_List,replacements_List,isps_List,opts:OptionsPattern[]] :=
 listDetails[buildStandardRecord[BaikovForge`StandardBaikovDetails,internal,external,props,replacements,isps,
  Sequence@@FilterRules[{opts},Options[StandardBaikov]]],OptionValue["GramForm"]];
BaikovForge`LbLBaikovDetails[___] := (Message[BaikovForge`LbLBaikovDetails::failed];$Failed);
BaikovForge`StandardBaikovDetails[___] := (Message[BaikovForge`StandardBaikovDetails::failed];$Failed);
checkLBLRecord[a_List,b_List,c_List,d_List,e_List] := gramCheckCall[CheckLBLBaikov,gramCheckLBL[a,b,c,d,e]];
checkLBLRecord[___] := gramCheckCall[CheckLBLBaikov,BaikovForge`ListData`rFailure["InvalidGramCheckArguments",BaikovForge`ListData`rMake[]]];
checkStandardRecord[a_List,b_List,c_List,d_List,e_List] := gramCheckCall[CheckStandardBaikov,gramCheckStandard[a,b,c,d,e]];
checkStandardRecord[___] := gramCheckCall[CheckStandardBaikov,BaikovForge`ListData`rFailure["InvalidGramCheckArguments",BaikovForge`ListData`rMake[]]];
Clear[CheckLBLBaikov,CheckStandardBaikov];
CheckLBLBaikov[args___] := With[{r=checkLBLRecord[args]},If[TrueQ[$legacyListAPI],r,If[BaikovForge`ListData`rFailureQ[r],$Failed,BaikovForge`ListData`rPlain[r]]]];
CheckStandardBaikov[args___] := With[{r=checkStandardRecord[args]},If[TrueQ[$legacyListAPI],r,If[BaikovForge`ListData`rFailureQ[r],$Failed,BaikovForge`ListData`rPlain[r]]]];
publicBasis[data_] := With[{b=BaikovForge`ListData`rGet[data,"Basis"]},
 BaikovForge`ListData`rLookup[b,{"Internal","ExternalBasis","CommonBasis"}]];
publicISPList[data_] := Module[{components,extra,loops,transformation},
 If[BaikovForge`ListData`rFailureQ[data],Return[BaikovForge`ListData`rPlain[data]]];
 loops=BaikovForge`ListData`rGet[data,"Internal"];
 transformation=BaikovForge`ListData`rGet[data,"LoopMomentumTransformation",BaikovForge`ListData`rMake[]];
 transformation=BaikovForge`ListData`rGet[transformation,"InputToSelectedRules",Thread[loops->loops]];
 components=Map[Function[c,{BaikovForge`ListData`rGet[c,"Name"],publicBasis[c],
   BaikovForge`ListData`rGet[c,"GlobalISPs",BaikovForge`ListData`rGet[c,"ISPs"]],
   BaikovForge`ListData`rGet[c,"GlobalCoordinateDefinitions",{}],
   BaikovForge`ListData`rGet[c,"PropagatorIndices"],BaikovForge`ListData`rGet[c,"ProductRules"],
   BaikovForge`ListData`rGet[c,"Arguments"]}],BaikovForge`ListData`rGet[data,"Components",{}]];
 extra={publicBasis[data],components,BaikovForge`ListData`rPlain[BaikovForge`ListData`rGet[data,"Validation"]],
  BaikovForge`ListData`rPlain[BaikovForge`ListData`rGet[data,"Search"]],BaikovForge`ListData`rGet[data,"TreeFactor",1],
  {BaikovForge`ListData`rGet[data,"MasslessISPs",{}],BaikovForge`ListData`rGet[data,"MassiveISPs",{}]},
  BaikovForge`ListData`rPlain[BaikovForge`ListData`rGet[data,"GraphIncidenceData",{}]],
  BaikovForge`ListData`rGet[data,"MissingGramDotProducts",{}]};
 BaikovForge`ListData`rPlain[{BaikovForge`ListData`rGet[data,"ISPs"],BaikovForge`ListData`rGet[data,"ISPCount"],
  BaikovForge`ListData`rGet[data,"FeynmanGraph"],BaikovForge`ListData`rGet[data,"Propagators"],loops,
  transformation,extra,BaikovForge`ListData`rGet[data,"Arguments"]}]
];

(* Preserve the conventional raw-graph accessor for the public view. *)
FeynmanGraphView /: Normal[FeynmanGraphView[graph_Graph]] := graph;
