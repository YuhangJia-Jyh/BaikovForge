(* Translate physical edge labels to saved independent coordinates. The ordinary
   independent-coordinate path remains unchanged. Gram degeneracy on the cut
   is reported while retaining the existing naive prescription. *)
cutAffineData[expression_,variables_List] := Module[{row,constant,pivot,scale},
 row=Coefficient[Expand[expression],#]& /@ variables;
 constant=expression/.Thread[variables->0];
 If[!FreeQ[constant,_x] || !intZero[expression-row.variables-constant],
  fail["UnsupportedCutConstraints","A requested coordinate has no saved affine representation."]];
 pivot=SelectFirst[Range[Length[row]],!zeroQ[row[[#]]]&,0];
 scale=If[pivot===0,1,row[[pivot]]];
 BaikovForge`ListData`rMake["Row"->row,"Constant"->constant,"Pivot"->pivot,"Scale"->scale,
  "Key"->{Together /@ (row/scale),Together[constant/scale]}]
];

cutNeedsAffineConstraints[metadata_,labels_List] := Module[
 {coordinates,expressions,powers,p,positions,dependent,atCut},
 If[labels==={} || !BaikovForge`ListData`rQ[metadata],Return[False]];
 coordinates=First /@ BaikovForge`ListData`rGet[metadata,"CoordinateRules",{}];
 expressions=BaikovForge`ListData`rGet[metadata,"CoordinateExpressions",Missing[]];
 If[!ListQ[expressions] || Length[expressions]=!=Length[coordinates] ||
    !ListQ[BaikovForge`ListData`rGet[metadata,"IntegrationVariables",Missing[]]],Return[False]];
 positions=First@FirstPosition[coordinates,#]& /@ labels;
 If[AnyTrue[positions,expressions[[#]]=!=coordinates[[#]]&],Return[True]];
 p=BaikovForge`ListData`rGet[metadata,"NumberOfPropagators"];
 powers=Join[ConstantArray[1,p],BaikovForge`ListData`rGet[metadata,"ISPPowers",ConstantArray[0,Length[coordinates]-p]]];
 dependent=Select[Range[Length[coordinates]],!MemberQ[positions,#] &&
   expressions[[#]]=!=coordinates[[#]] && !zeroQ[powers[[#]]]&];
 atCut=(expressions[[#]]/.Thread[labels->0])& /@ dependent;
 AnyTrue[atCut,zeroQ]
];

cutAffinePlan[metadata_,labels_List,overrides_List] := Module[
 {variables=BaikovForge`ListData`rGet[metadata,"IntegrationVariables"],coordinates,expressions,p,powers,
  data,selected,groups,rows,constants,rank,augmented,pivots,free,inverse,jacobian,
  assignments,orders,coefficients,offset,freeRows,j,position,key},
 coordinates=First /@ BaikovForge`ListData`rGet[metadata,"CoordinateRules"];
 expressions=BaikovForge`ListData`rGet[metadata,"CoordinateExpressions"];p=BaikovForge`ListData`rGet[metadata,"NumberOfPropagators"];
 powers=Join[ConstantArray[1,p],BaikovForge`ListData`rGet[metadata,"ISPPowers",ConstantArray[0,Length[coordinates]-p]]];
 Do[position=First@FirstPosition[coordinates,First[rule]];powers[[position]]=Last[rule],{rule,overrides}];
 selected=First@FirstPosition[coordinates,#]& /@ labels;
 data=Table[cutAffineData[If[zeroQ[powers[[i]]] && !MemberQ[selected,i],1,expressions[[i]]],variables],
  {i,Length[expressions]}];
 If[AnyTrue[data[[selected]],BaikovForge`ListData`rGet[#,"Pivot"]===0 && !zeroQ[BaikovForge`ListData`rGet[#,"Constant"]]&],
  fail["IncompatibleCutConstraints","A requested inverse propagator is a nonzero constant."]];
 If[AnyTrue[data[[selected]],BaikovForge`ListData`rGet[#,"Pivot"]===0&],
  fail["UnsupportedCutConstraints","A zero constant does not define an isolated pole direction."]];
 groups=GatherBy[selected,BaikovForge`ListData`rGet[data[[#]],"Key"]&];
 groups=SortBy[groups,Function[g,{BaikovForge`ListData`rGet[data[[First[g]]],"Pivot"],
   ToString[BaikovForge`ListData`rGet[data[[First[g]]],"Key"],InputForm]}]];
 rows=(First[BaikovForge`ListData`rGet[data[[First[#]]],"Key"]]& /@ groups);
 constants=(Last[BaikovForge`ListData`rGet[data[[First[#]]],"Key"]]& /@ groups);
 rank=MatrixRank[rows];augmented=MatrixRank[MapThread[Append,{rows,constants}]];
 If[augmented>rank,fail["IncompatibleCutConstraints","The requested Cut equations are incompatible.",
  BaikovForge`ListData`rMake["CutVariables"->labels,"Equations"->Thread[expressions[[selected]]==0]]]];
 If[rank=!=Length[groups],fail["UnsupportedCutConstraints",
  "Distinct requested pole hyperplanes are not independent."]];
 pivots=(Function[row,SelectFirst[Range[Length[variables]],!zeroQ[row[[#]]]&]] /@ RowReduce[rows]);
 free=Complement[Range[Length[variables]],pivots];inverse=Inverse[rows[[All,pivots]]];
 jacobian=1/Det[rows[[All,pivots]]];
 coefficients=Table[BaikovForge`ListData`rGet[entry,"Row"][[pivots]].inverse,{entry,data}];
 offset=MapThread[Together[BaikovForge`ListData`rGet[#1,"Constant"]-#2.constants]&,{data,coefficients}];
 freeRows=MapThread[Together /@ (BaikovForge`ListData`rGet[#1,"Row"][[free]]-#2.rows[[All,free]])&,{data,coefficients}];
 assignments=Table[key=BaikovForge`ListData`rGet[data[[i]],"Key"];
  j=SelectFirst[Range[Length[groups]],BaikovForge`ListData`rGet[data[[First[groups[[#]]]]],"Key"]===key&,0];
  Which[zeroQ[powers[[i]]] || (IntegerQ[powers[[i]]] && powers[[i]]<0),0,
    j>0 && IntegerQ[powers[[i]]] && powers[[i]]>0,j,
    j>0,fail["UnsupportedCutConstraints","A pole order is not a positive integer."],
    intZero[freeRows[[i]]] && zeroQ[offset[[i]]] && !intZero[coefficients[[i]]],
      fail["UnsupportedCutConstraints","An additional nonparallel pole vanishes on the requested intersection."],
    True,0],{i,Length[expressions]}];
 orders=Table[Total[Pick[powers,assignments,j]],{j,Length[groups]}];
 BaikovForge`ListData`rMake["Variables"->variables,"Rows"->rows,"Constants"->constants,"PivotColumns"->pivots,
  "FreeColumns"->free,"Inverse"->inverse,"Jacobian"->jacobian,"Data"->data,
  "Powers"->powers,"Assignments"->assignments,"Orders"->orders,
  "FactorCoefficients"->coefficients,"FactorConstants"->offset,"FactorFreeRows"->freeRows]
];

cutAffineResidue[metadata_,plan_] := Module[
 {source,regular,variables,rows,constants,pivots,free,inverse,z,w,substitutions,
  values,powers,assignments,orders,data,coordinateValues,factor},
 source=BaikovForge`ListData`rGet[metadata,"GramSource",Missing[]];
 If[!BaikovForge`ListData`rQ[source] || !MemberQ[BaikovForge`ListData`rKeys[metadata],"RegularFactor"],
  fail["UnsupportedCutConstraints","Construct a fresh representation to retain its affine Cut information."]];
 variables=BaikovForge`ListData`rGet[plan,"Variables"];rows=BaikovForge`ListData`rGet[plan,"Rows"];constants=BaikovForge`ListData`rGet[plan,"Constants"];
 pivots=BaikovForge`ListData`rGet[plan,"PivotColumns"];free=BaikovForge`ListData`rGet[plan,"FreeColumns"];inverse=BaikovForge`ListData`rGet[plan,"Inverse"];
 z=Table[Unique["cutPole$"],{Length[pivots]}];w=Table[Unique["cutFree$"],{Length[free]}];
 coordinateValues=variables;
 coordinateValues[[pivots]]=inverse.(z-constants-rows[[All,free]].w);
 coordinateValues[[free]]=w;substitutions=Thread[variables->coordinateValues];
 source=BaikovForge`ListData`rMake[source,"NonGramExpression"->BaikovForge`ListData`rGet[metadata,"RegularFactor"]];
 regular=cutEvaluateGramSource[source];If[BaikovForge`ListData`rFailureQ[regular],Throw[regular,setupTag]];
 cutNoteDegenerateGrams[source,Thread[variables->(coordinateValues/.Thread[z->0])]];
 regular=(regular/.substitutions) BaikovForge`ListData`rGet[plan,"Jacobian"];
 powers=BaikovForge`ListData`rGet[plan,"Powers"];assignments=BaikovForge`ListData`rGet[plan,"Assignments"];orders=BaikovForge`ListData`rGet[plan,"Orders"];
 data=BaikovForge`ListData`rGet[plan,"Data"];
 values=BaikovForge`ListData`rGet[plan,"FactorCoefficients"].z+BaikovForge`ListData`rGet[plan,"FactorFreeRows"].w+BaikovForge`ListData`rGet[plan,"FactorConstants"];
 Do[If[assignments[[i]]>0,
   factor=BaikovForge`ListData`rGet[data[[i]],"Scale"]^(-powers[[i]]),
   factor=intPowerFactor[values[[i]],powers[[i]]]];
  regular=regular factor,{i,Length[powers]}];
 (* Selecting an analytic ISP with no pole keeps the old naive z*F baseline. *)
 Do[If[orders[[i]]===0,regular=regular z[[i]]],{i,Length[z]}];
 Do[If[orders[[i]]>1,regular=D[regular,{z[[i]],orders[[i]]-1}]/Factorial[orders[[i]]-1]],{i,Length[z]}];
 (regular/.Thread[z->0])/.Thread[w->variables[[free]]]
];

cutTryAffineConstraints[input_,labels_List,overrides_List,metadata_] := Module[{plan},
 If[!cutNeedsAffineConstraints[metadata,labels],Return[Missing["OriginalCutPath"]]];
 plan=cutAffinePlan[metadata,labels,overrides];cutAffineResidue[metadata,plan]
];

BaikovCut::incompatible="The requested Cut constraints are incompatible.";
BaikovMaximalCut::incompatible=BaikovCut::incompatible;
BaikovCut::constraints="The requested Cut constraints do not define supported independent pole directions.";
BaikovMaximalCut::constraints=BaikovCut::constraints;
BaikovCut::usage=BaikovCut::usage<>
 " Saved affine relations map dependent labels to independent pole coordinates. All coincident physical denominators contribute to the pole order; incompatible simultaneous conditions report ::incompatible.";
