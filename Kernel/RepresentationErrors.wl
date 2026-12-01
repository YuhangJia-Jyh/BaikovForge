(* List-record implementation adapted from BaikovForge 0.1.0. See LIST_API.md. *)
Null;
(* Report only the actual failure or its explicit cause, never rejected search
   trials. Physical graph errors retain precedence over routing diagnostics. *)
Begin["BaikovForge`LBL`Private`"];
representationFailureName[result_?BaikovForge`ListData`rFailureQ] := Module[{tag,cause},
 tag=BaikovForge`ListData`rPart[result,1];
 Which[
  MemberQ[{"InvalidFeynmanGraph","PropagatorFormat","ExternalMomentumSyntax"},tag],"graph",
  tag==="NotSpanningTreeRouting","shift",
  True,
   cause=BaikovForge`ListData`rGet[Last[result],"Cause",None];
   If[BaikovForge`ListData`rFailureQ[cause],representationFailureName[cause],"failed"]]
];
representationFailureMessage[function_Symbol,result_?BaikovForge`ListData`rFailureQ] :=
 With[{name=representationFailureName[result]},Message[MessageName[function,name]]];
End[];
CompoundExpression[SetDelayed[BaikovForge`LBL`Private`representationMessage[BaikovForge`LbLBaikov],Message[MessageName[BaikovForge`LbLBaikov,"failed"]]],Null];
CompoundExpression[SetDelayed[BaikovForge`LBL`Private`representationMessage[BaikovForge`StandardBaikov],Message[MessageName[BaikovForge`StandardBaikov,"failed"]]],Null];
CompoundExpression[SetDelayed[BaikovForge`LBL`Private`representationMessage[BaikovForge`LbLBaikov,"Graph"],Message[MessageName[BaikovForge`LbLBaikov,"graph"]]],Null];
CompoundExpression[SetDelayed[BaikovForge`LBL`Private`representationMessage[BaikovForge`StandardBaikov,"Graph"],Message[MessageName[BaikovForge`StandardBaikov,"graph"]]],Null];
CompoundExpression[SetAttributes[BaikovForge`LBL`Private`representationCall,HoldAll],Null];
CompoundExpression[SetDelayed[BaikovForge`LBL`Private`representationCall[Pattern[BaikovForge`LBL`Private`function,Blank[Symbol]],Pattern[BaikovForge`LBL`Private`resultType,Blank[Symbol]],Pattern[BaikovForge`LBL`Private`body,Blank[]]],Module[List[BaikovForge`LBL`Private`result],CompoundExpression[Set[BaikovForge`LBL`Private`result,Quiet[Catch[BaikovForge`LBL`Private`body,Blank[],Function[List[BaikovForge`LBL`Private`value,BaikovForge`LBL`Private`tag],If[MatchQ[BaikovForge`LBL`Private`value,PatternTest[Blank[List],BaikovForge`ListData`rFailureQ]],BaikovForge`LBL`Private`value,BaikovForge`ListData`rFailure["UnexpectedRepresentationFailure",BaikovForge`ListData`rMake[Rule["MessageTemplate","The Baikov representation could not be constructed."],Rule["CaughtTag",BaikovForge`LBL`Private`tag]]]]]]]],If[MatchQ[BaikovForge`LBL`Private`result,BaikovForge`LBL`Private`resultType[PatternTest[Blank[List],BaikovForge`ListData`rQ],PatternTest[Blank[List],BaikovForge`ListData`rQ]]],CompoundExpression[BaikovForge`ListData`rCall[BaikovForge`LBL`Private`emitConstructionNotices,BaikovForge`ListData`rLookup[BaikovForge`ListData`rPart[BaikovForge`LBL`Private`result,2],"ConstructionNotices",BaikovForge`ListData`rMake[]]],Return[BaikovForge`LBL`Private`result]]],If[Not[MatchQ[BaikovForge`LBL`Private`result,PatternTest[Blank[List],BaikovForge`ListData`rFailureQ]]],Set[BaikovForge`LBL`Private`result,BaikovForge`ListData`rFailure["RepresentationConstructionFailed",BaikovForge`ListData`rMake[Rule["MessageTemplate","The Baikov representation could not be constructed."]]]]],BaikovForge`LBL`Private`representationFailureMessage[BaikovForge`LBL`Private`function,BaikovForge`LBL`Private`result],BaikovForge`LBL`Private`result]]],Null];
