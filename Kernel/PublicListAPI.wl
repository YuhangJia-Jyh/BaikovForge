(* Public expression and seven-item Details interfaces. Internal records and
   caches use Lists; the legacy flag is reserved for numerical regression. *)
BaikovForge`LbLBaikovDetails::usage = "LbLBaikovDetails[internal,external,propagators,replacements,isps,options] returns {graph,namedExpression,grams,prefactor,variables,matrixEquation,definitions}. Use double brackets to select items. The default GramForm Names returns per-stage {{referenceGram,power},{loopGram,power}} pairs. Other forms are Polynomials, Matrices, Rules or Powers.";
BaikovForge`StandardBaikovDetails::usage = "StandardBaikovDetails[internal,external,propagators,replacements,isps,options] returns the same seven-item List as LbLBaikovDetails for the Standard representation. Factorized graphs have one external/full Gram pair per loop factor.";
BaikovForge`BaikovISPForm::usage = "BaikovISPForm[ispData] displays the selected ISPs as momentum squared minus mass squared, choosing between opposite quadratic momenta to minimize negative terms. Stored expressions and linear ISP signs are unchanged.";
BaikovForge`BaikovISPMass::usage = "BaikovISPMass[i] denotes the independent auxiliary mass of ISP i and displays as a subscripted mu. Use it in replacement rules to assign the mass.";
LbLBaikov::usage = "LbLBaikov[internal,external,propagators,replacements,isps,options] returns the complete expression in Baikov variables, with Gram determinants evaluated and no extra simplification. Missing pure loop squares first use external translations; if necessary, a graph-based chord routing retains existing pure-square chords and announces the loop redefinition. Use LbLBaikovDetails for the seven-item information List.";
StandardBaikov::usage = "StandardBaikov[internal,external,propagators,replacements,isps,options] returns the complete Standard expression in Baikov variables, with Gram determinants evaluated and no extra simplification. Factorized graphs use component Grams and their product, retaining physical edge indices. Use StandardBaikovDetails for the seven-item information List.";
BaikovLBLISPs::usage = "BaikovLBLISPs[internal,external,propagators,replacements,options] searches for a minimum-ISP LbL parametrization and returns {isps,count,graph,propagators,loopOrder,transformation,additionalInformation,arguments}. Use LbLBaikov@@Last[ispData]. With the string option LinearPropagators->True, automatic search uses a fixed priority based on momentum names, independent of the input loop list order.";
BaikovStdISPs::usage = "BaikovStdISPs[internal,external,propagators,replacements,options] returns the same eight-item ISP List as BaikovLBLISPs. Use StandardBaikov@@Last[ispData]. In ordinary quadratic mode, ISPMassMode->Massive automatically selects Propagator when ISPRepresentation is Automatic or omitted. With LinearPropagators->True, generated ISPs are dot products and Massive mode is unavailable. Propagator-like completion pools rank-increasing candidates and prefers lower maximum loop support, total loop support and momentum term count.";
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
(* Match saved powers without evaluating determinants. Empty reference Grams
   retain the exponent for zero external dimension, even though their value is 1. *)
listGramNamesAndPowers[result_,dimension_] := Module[{rows=result[2,"Powers"]},
 Map[Function[gram,If[gram===1,{1,(1-dimension)/2},
   SelectFirst[rows,First[#]===gram&,Missing["GramPowerUnavailable"]]]],result[2],{2}]
];
listDetails[result_,form_,internal_,physicalCount_,dimension_] := Module[{grams,stages,definitions},
 If[BaikovForge`ListData`rFailureQ[result],Return[$Failed]];
 stages=Length[result[2]];
 grams=Switch[form,"Names",listGramNamesAndPowers[result,dimension],
  "Polynomials",Table[result[2,i,j],{i,stages},{j,2}],
  "Matrices",Table[result[2,i,j,"Matrix"],{i,stages},{j,2}],
  "Rules",Table[result[2,i],{i,stages}],"Powers",result[2,"Powers"],_,
   If[Head[result]===LBLResult,Message[BaikovForge`LbLBaikovDetails::failed],Message[BaikovForge`StandardBaikovDetails::failed]];
   Return[$Failed]];
 If[!FreeQ[grams,BaikovForge`ListData`failureTag],Return[$Failed]];
 definitions=result[6];
 rememberISPCoordinateDisplay[definitions,internal,physicalCount];
 {FeynmanGraphView[result[0,"Graph"]],result[1],grams,result[3],result[4],result[5],definitions}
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
  Sequence@@FilterRules[{opts},Options[LbLBaikov]]],OptionValue["GramForm"],internal,Length[props],OptionValue["Dimension"]];
BaikovForge`StandardBaikovDetails[internal_List,external_List,props_List,replacements_List,isps_List,opts:OptionsPattern[]] :=
 listDetails[buildStandardRecord[BaikovForge`StandardBaikovDetails,internal,external,props,replacements,isps,
  Sequence@@FilterRules[{opts},Options[StandardBaikov]]],OptionValue["GramForm"],internal,Length[props],OptionValue["Dimension"]];
BaikovForge`LbLBaikovDetails[___] := (Message[BaikovForge`LbLBaikovDetails::failed];$Failed);
BaikovForge`StandardBaikovDetails[___] := (Message[BaikovForge`StandardBaikovDetails::failed];$Failed);
checkLBLRecord[a_List,b_List,c_List,d_List,e_List] :=
 rememberISPCheckDisplay[gramCheckCall[CheckLBLBaikov,gramCheckLBL[a,b,c,d,e]],Length[c]];
checkLBLRecord[___] := gramCheckCall[CheckLBLBaikov,BaikovForge`ListData`rFailure["InvalidGramCheckArguments",BaikovForge`ListData`rMake[]]];
checkStandardRecord[a_List,b_List,c_List,d_List,e_List] :=
 rememberISPCheckDisplay[gramCheckCall[CheckStandardBaikov,gramCheckStandard[a,b,c,d,e]],Length[c]];
checkStandardRecord[___] := gramCheckCall[CheckStandardBaikov,BaikovForge`ListData`rFailure["InvalidGramCheckArguments",BaikovForge`ListData`rMake[]]];
Clear[CheckLBLBaikov,CheckStandardBaikov];
CheckLBLBaikov[args___] := With[{r=checkLBLRecord[args]},If[TrueQ[$legacyListAPI],r,If[BaikovForge`ListData`rFailureQ[r],$Failed,BaikovForge`ListData`rPlain[r]]]];
CheckStandardBaikov[args___] := With[{r=checkStandardRecord[args]},If[TrueQ[$legacyListAPI],r,If[BaikovForge`ListData`rFailureQ[r],$Failed,BaikovForge`ListData`rPlain[r]]]];
publicBasis[data_] := With[{b=BaikovForge`ListData`rGet[data,"Basis"]},
 BaikovForge`ListData`rLookup[b,{"Internal","ExternalBasis","CommonBasis"}]];
publicISPList[data_] := Module[{components,extra,loops,transformation,isps,massive},
 If[BaikovForge`ListData`rFailureQ[data],Return[BaikovForge`ListData`rPlain[data]]];
 loops=BaikovForge`ListData`rGet[data,"Internal"];
 isps=BaikovForge`ListData`rGet[data,"ISPs"];
 massive=BaikovForge`ListData`rGet[data,"MassiveISPs",{}];
 transformation=BaikovForge`ListData`rGet[data,"LoopMomentumTransformation",BaikovForge`ListData`rMake[]];
 transformation=BaikovForge`ListData`rGet[transformation,"InputToSelectedRules",Thread[loops->loops]];
 components=Map[Function[c,{BaikovForge`ListData`rGet[c,"Name"],publicBasis[c],
   BaikovForge`ListData`rGet[c,"GlobalISPs",BaikovForge`ListData`rGet[c,"ISPs"]],
   BaikovForge`ListData`rGet[c,"GlobalCoordinateDefinitions",{}],
   BaikovForge`ListData`rGet[c,"PropagatorIndices"],BaikovForge`ListData`rGet[c,"ProductRules"],
   BaikovForge`ListData`rGet[c,"Arguments"]}],BaikovForge`ListData`rGet[data,"Components",{}]];
 extra={publicBasis[data],components,BaikovForge`ListData`rPlain[BaikovForge`ListData`rGet[data,"Validation"]],
  BaikovForge`ListData`rPlain[BaikovForge`ListData`rGet[data,"Search"]],BaikovForge`ListData`rGet[data,"TreeFactor",1],
  {BaikovForge`ListData`rGet[data,"MasslessISPs",{}],massive},
  BaikovForge`ListData`rPlain[BaikovForge`ListData`rGet[data,"GraphIncidenceData",{}]],
  BaikovForge`ListData`rGet[data,"MissingGramDotProducts",{}]};
 rememberISPDisplay[isps,loops];
 rememberISPDisplay[massive,loops];
 Scan[(rememberISPDisplay[#[[3]],loops];rememberISPDisplay[#[[7,5]],#[[7,1]]])&,components];
 BaikovForge`ListData`rPlain[{isps,BaikovForge`ListData`rGet[data,"ISPCount"],
  BaikovForge`ListData`rGet[data,"FeynmanGraph"],BaikovForge`ListData`rGet[data,"Propagators"],loops,
  transformation,extra,BaikovForge`ListData`rGet[data,"Arguments"]}]
];

(* Keep Wolfram Language's ordinary arithmetic expressions in the search
   result, and order the subtraction only when typesetting the ISP list. *)
BaikovForge`BaikovISPMass /: MakeBoxes[
 mass:BaikovForge`BaikovISPMass[index_Integer],form:StandardForm|TraditionalForm] :=
 With[{boxes=SubscriptBox["\[Mu]",MakeBoxes[index,form]]},
  InterpretationBox[boxes,mass,Editable->False]];

ispKineticSquare[isp_Plus,loopPattern_] := Module[{dependent},
 dependent=Select[List@@isp,!FreeQ[#,loopPattern]&];
 If[MatchQ[dependent,{Power[_,2]}],First[dependent],Missing[]]
];
ispKineticSquare[isp:Power[_,2],loopPattern_] /; !FreeQ[isp,loopPattern] := isp;
ispKineticSquare[_,_] := Missing[];

(* Opposite quadratic momenta have the same square. Choose a readable
   orientation without changing stored coordinates or any linear denominator. *)
ispPreferredMomentum[q_] := Module[{expanded=Expand[q],terms,negative,positive,symbols,first},
 terms=If[Head[expanded]===Plus,List@@expanded,{expanded}];
 negative=Count[terms,term_ /; MatchQ[term,_?Negative|Times[_?Negative,___]]];
 positive=Length[terms]-negative;
 Which[negative>positive,-expanded,positive>negative,expanded,
  True,
  symbols=SortBy[DeleteDuplicates[Cases[expanded,s_Symbol /; Context[s]=!="System`",Infinity]],
   ToString[#,InputForm]&];
  first=SelectFirst[Coefficient[expanded,#]& /@ symbols,#=!=0&,0];
  If[TrueQ[Negative[first]],-expanded,expanded]]
];
ispDisplayExpression[isp_,square:Power[q_,2]] :=
 With[{momentum=ispPreferredMomentum[q],massSquared=square-isp},
  If[massSquared===0,HoldForm[momentum^2],HoldForm[Subtract[momentum^2,massSquared]]]];

ispDisplayedTerm /: MakeBoxes[ispDisplayedTerm[isp_,square_],form:StandardForm|TraditionalForm] :=
 With[{expression=ispDisplayExpression[isp,square]},
  With[{boxes=First[MakeBoxes[expression,form]]},
   InterpretationBox[boxes,isp,Editable->False,SyntaxForm->"a+b"]]];
Format[ispDisplayedTerm[isp_,square_],OutputForm] :=
 ispDisplayExpression[isp,square];
Format[ispDisplayedTerm[isp_,_],InputForm] := isp;

ispDisplayTerm[isp_,loopPattern_] := With[{square=ispKineticSquare[isp,loopPattern]},
 If[MissingQ[square],isp,ispDisplayedTerm[isp,square]]];

(* PrePrint runs after Out has saved the original expression. Only exact
   propagator-like ISPs recorded by a package call receive display wrappers. *)
ispDisplaySquare[_] := Missing[];
ispDisplayOutput[value_ispDisplayedTerm] := value;
ispDisplayOutput[value_?AtomQ] := value;
ispDisplayOutput[value_] := With[
 {square=If[MatchQ[value,_Plus|_Power],ispDisplaySquare[value],Missing[]]},
 If[MissingQ[square],Map[ispDisplayOutput,value],ispDisplayedTerm[value,square]]];
installISPDisplay[] := If[!TrueQ[$ispDisplayInstalled],
 $PrePrint=If[ValueQ[$PrePrint],
  With[{previous=$PrePrint},Function[value,ispDisplayOutput[previous[value]]]],
  ispDisplayOutput];
 $ispDisplayInstalled=True];
rememberISPDisplay[isps_List,loops_List] := With[{loopPattern=Alternatives@@loops},
 Scan[Function[isp,With[{square=ispKineticSquare[isp,loopPattern]},
  If[!MissingQ[square],ispDisplaySquare[isp]=square;installISPDisplay[]]]],isps]];
rememberISPDisplay[_,_] := Null;
rememberISPCoordinateDisplay[definitions_List,loops_,physicalCount_] :=
 rememberISPDisplay[Cases[definitions,
  ((Rule|Equal)[x[index_Integer],expression_] /; index>physicalCount) :> expression],loops];
rememberISPCheckDisplay[report_,physicalCount_] := (
 If[!BaikovForge`ListData`rFailureQ[report],
  rememberISPCoordinateDisplay[BaikovForge`ListData`rGet[report,"CoordinateDefinitions",{}],
   BaikovForge`ListData`rGet[report,"Internal",{}],physicalCount]];
 report);

BaikovForge`BaikovISPForm /: MakeBoxes[
 BaikovForge`BaikovISPForm[{isps_List,_,_,_,loops_List,_,_,_}],form:StandardForm|TraditionalForm] :=
 With[{loopPattern=Alternatives@@loops},
  With[{boxes=ToBoxes[ispDisplayTerm[#,loopPattern]& /@ isps,form]},
   InterpretationBox[boxes,isps,Editable->False]]];

(* Preserve the conventional raw-graph accessor for the public view. *)
FeynmanGraphView /: Normal[FeynmanGraphView[graph_Graph]] := graph;
