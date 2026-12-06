(* Cut-only cancellation of identical Gram powers. Keep the main expression
   untouched and work from saved, unexpanded matrices and named factors. *)
cutGramSource[result_] := Module[{data,records,powers,factors,remainder},
 If[!cutResultQ[result],Return[Missing["GramSourceUnavailable"]]];
 data=result[[2]];records=BaikovForge`ListData`rGet[data,"GramRecords",Missing[]];
 powers=BaikovForge`ListData`rGet[data,"GramPowerList",Missing[]];
 If[!ListQ[records] || !ListQ[powers],Return[Missing["GramSourceUnavailable"]]];
 records=Flatten[records,1];
 factors=Table[{SelectFirst[records,BaikovForge`ListData`rGet[#,"Gram",Missing[]]===row[[1]]&,
    Missing[]],row[[2]]},{row,powers}];
 If[AnyTrue[factors,MissingQ[First[#]] ||
    !ListQ[BaikovForge`ListData`rGet[First[#],"Matrix",Missing[]]]&],
  Return[Missing["GramSourceUnavailable"]]];
 remainder=result[1]/.Thread[(First /@ powers)->1];
 BaikovForge`ListData`rMake["Factors"->factors,"NonGramExpression"->remainder,
  "EvaluationData"->BaikovForge`ListData`rKeyTake[data,{"GramCacheID","Method"}]]
];

cutAttachGramSource[result_] := Module[{metadata,source},
 metadata=BaikovForge`ListData`rGet[result[[2]],"CutMetadata",Missing["NotAvailable"]];
 If[!BaikovForge`ListData`rQ[metadata],Return[metadata]];
 source=cutGramSource[result];
 If[MissingQ[source],metadata,BaikovForge`ListData`rMake[metadata,"GramSource"->source]]
];

(* Only exact affine exponents are tested for zero. This predicate never inspects
   a polynomial base, expands a symbolic product, or invokes Together/Simplify. *)
cutAffineExponentQ[e_] := Which[
 MatchQ[e,_Integer|_Rational|_Symbol],True,
 Head[e]===Plus,AllTrue[List@@e,cutAffineExponentQ],
 Head[e]===Times,With[{nonNumeric=Select[List@@e,!MatchQ[#,_Integer|_Rational]&]},
   Length[nonNumeric]<=1 && AllTrue[nonNumeric,cutAffineExponentQ]],
 True,False
];
cutSmallExponent[e_] := If[cutAffineExponentQ[e] && Expand[e]===0,0,e];

(* Row/column permutations leave the same Gram determinant unchanged. Compare
   canonical saved matrices, without expanding or comparing determinants. *)
cutGramKey[record_] := Module[{momenta,permutation,matrix},
 momenta=List@@BaikovForge`ListData`rGet[record,"Gram"];
 matrix=BaikovForge`ListData`rGet[record,"Matrix"];permutation=Ordering[momenta];
 {Sort[momenta],If[matrix==={},{},matrix[[permutation,permutation]]]}
];
cutMergedGramRows[source_] := Module[{groups,rows},
 groups=GatherBy[BaikovForge`ListData`rGet[source,"Factors"],cutGramKey[First[#]]&];
 rows=({#[[1,1]],cutSmallExponent[Total[#[[All,2]]]]}& /@ groups);
 Select[rows,Last[#]=!=0&]
];
cutEvaluateGramSource[source_] := Module[{rows,data,product=1,value=1},
 rows=cutMergedGramRows[source];data=BaikovForge`ListData`rGet[source,"EvaluationData"];
 Do[value=interfaceGramValue[data,row[[1]]];
  If[BaikovForge`ListData`rFailureQ[value],Break[]];
  product=product value^row[[2]],{row,rows}];
 If[BaikovForge`ListData`rFailureQ[value],value,
  BaikovForge`ListData`rGet[source,"NonGramExpression"] product]
];

(* Inspect only surviving saved Gram factors after the existing cancellation.
   Reuse cached values; when direct substitution is inconclusive, test the rank
   of the small saved matrix on the cut. No Gram polynomial is simplified. *)
cutNoteDegenerateGrams[source_,rules_List] := Module[{data,value,matrix},
 If[TrueQ[$cutDegenerateGramDetected],Return[Null]];
 data=BaikovForge`ListData`rGet[source,"EvaluationData"];
 Do[value=interfaceGramValue[data,row[[1]]];
  matrix=BaikovForge`ListData`rGet[row[[1]],"Matrix"]/.rules;
  If[!BaikovForge`ListData`rFailureQ[value] &&
     ((value/.rules)===0 || MatrixRank[matrix]<Length[matrix]),
   $cutDegenerateGramDetected=True;Break[]],{row,cutMergedGramRows[source]}];
 Null
];

(* Raw expressions have no Gram provenance. Inspect only multiplicative
   factors' exponents, not their polynomial bases or nested polynomial terms. *)
cutTopPower[Power[base_,exponent_]] := Power[base,cutSmallExponent[exponent]];
cutTopPower[other_] := other;
cutTopLevelPowers[expression_] := If[Head[expression]===Times,
 Times@@(cutTopPower /@ (List@@expression)),cutTopPower[expression]];
cutPreparedExpression[input_,metadata_,variables_] := Module[{source,value},
 If[variables==={},Return[If[cutResultQ[input],input[1,2],input]]];
 source=If[BaikovForge`ListData`rQ[metadata],
   BaikovForge`ListData`rGet[metadata,"GramSource",Missing[]],Missing[]];
 value=If[BaikovForge`ListData`rQ[source],cutEvaluateGramSource[source],
   If[cutResultQ[input],input[1,2],input]];
 If[BaikovForge`ListData`rFailureQ[value],Return[value]];
 If[BaikovForge`ListData`rQ[source],cutNoteDegenerateGrams[source,Thread[variables->0]]];
 cutTopLevelPowers[value]
];

(* Emit one diagnostic outside the internal Quiet, retaining the naive result
   and the existing single-message error behavior for invalid inputs. *)
cutCall[function_Symbol,body_] := Block[{$cutDegenerateGramDetected=False},Module[{result,tag},
 result=Quiet[Catch[body,setupTag]];
 If[BaikovForge`ListData`rFailureQ[result],
  tag=Switch[BaikovForge`ListData`rPart[result,1],"InvalidCutVariables","vars","InvalidCutPowers","powers",
   "InvalidCutOptions","opts","MissingCutMetadata","metadata","InvalidMaximalCutArguments","args",
   "InvalidCutInput","input","IncompatibleCutConstraints","incompatible",
   "UnsupportedCutConstraints","constraints",_,"failed"];
  With[{name=tag},Message[MessageName[function,name]]],
  If[TrueQ[$cutDegenerateGramDetected],With[{caller=function},Message[caller::zerogram]]]];
 result
]];
BaikovCut::zerogram="Due to the special kinematic configuration, a Gram determinant degenerates to zero on the cut.";
BaikovMaximalCut::zerogram=BaikovCut::zerogram;
BaikovCut::usage=BaikovCut::usage<>
 " Nonempty cuts cancel identical saved Gram factors with zero total affine exponent before substitution, without simplifying Gram polynomials or the full expression. A surviving saved Gram that becomes zero on the cut reports ::zerogram; the naive result is retained.";
BaikovMaximalCut::usage=BaikovMaximalCut::usage<>
 " Uses BaikovCut and its ::zerogram diagnostic for saved Grams that vanish on the cut, retaining the naive result.";
