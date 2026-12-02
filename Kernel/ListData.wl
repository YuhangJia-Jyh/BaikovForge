(* Internal records are ordinary Lists containing a tag, keys, and values.
   No system data-container definitions are modified. *)
Begin["BaikovForge`ListData`"];
rQ[e_] := ListQ[e] && Length[e]===3 && First[e]===recordTag;
rListQ[e_] := ListQ[e] && !rQ[e] && !rFailureQ[e];
rFailureQ[e_] := ListQ[e] && Length[e]===3 && First[e]===failureTag;
rFailure[tag_,data_] := {failureTag,tag,data};
rIndex[keys_,key_] := With[{k=key},Replace[FirstPosition[keys,Verbatim[k],Missing["NotFound"],{1}],{{i_}:>i,_Missing->0}]];
rMake[items___] := Module[{keys={},values={},rules,index},
 rules=Flatten[(If[rQ[#],Thread[#[[2]]->#[[3]]],#]& /@ {items})];
 Do[If[MatchQ[rule,_Rule|_RuleDelayed],index=rIndex[keys,First[rule]];
  If[index===0,AppendTo[keys,First[rule]];AppendTo[values,Last[rule]],values[[index]]=Last[rule]]],{rule,rules}];
 {recordTag,keys,values}];
rThread[keys_List,values_List] := rMake[Thread[keys->values]];
rThread[Rule[keys_List,values_List]] := rThread[keys,values];
rGet[e_?rQ,key_,default_:Automatic] := Module[{i=rIndex[e[[2]],key]},
 If[i===0,If[default===Automatic,Missing["KeyAbsent",key],default],e[[3,i]]]];
SetAttributes[rCall,HoldAll];
rCall[h_,args___] := With[{head=h},If[rQ[head],Fold[rGet,head,{args}],If[rFailureQ[head],Fold[rGet,head[[3]],{args}],head[args]]]];
rLookup[e_?rQ,keys_List,default_:Automatic] := (rGet[e,#,default]& /@ keys);
rLookup[e_?rQ,key_,default_:Automatic] := rGet[e,key,default];
rLookup[e_List,key_,default_:Automatic] := (rLookup[#,key,default]& /@ e);
rLookup[e_,key_,default_:Automatic] := If[default===Automatic,Missing["KeyAbsent",key],default];
rKeys[e_?rQ] := e[[2]];rKeys[e_] := Keys[e];
rValues[e_?rQ] := e[[3]];rValues[e_] := Values[e];
rKeyExistsQ[e_?rQ,key_] := rIndex[e[[2]],key]>0;rKeyExistsQ[_,_] := False;
rKeyTake[e_?rQ,keys_List] := rMake[(#->rGet[e,#]& /@ Select[keys,rKeyExistsQ[e,#]&])];
rKeyDrop[e_?rQ,keys_List] := rKeyTake[e,Select[e[[2]],!MemberQ[keys,#]&]];
rKeyDrop[e_?rQ,key_] := rKeyDrop[e,{key}];
rKeyValueMap[f_,e_?rQ] := MapThread[f,{e[[2]],e[[3]]}];
rKeySelect[e_?rQ,f_] := rKeyTake[e,Select[e[[2]],f]];
SetAttributes[rAssociateTo,HoldFirst];
rAssociateTo[e_,rules__] := (e=rMake[e,rules]);
rJoin[items___] := If[AllTrue[{items},rQ],rMake[items],Join[items]];
rNormal[e_?rQ] := Thread[e[[2]]->e[[3]]];rNormal[e_] := Normal[e];
rLength[e_?rQ] := Length[e[[2]]];rLength[e_] := Length[e];
rHead[e_?rQ] := rMake;rHead[e_?rFailureQ] := rFailure;rHead[e_] := Head[e];
rFirst[e_?rQ] := First[e[[3]]];rFirst[e_] := First[e];
rLast[e_?rQ] := Last[e[[3]]];rLast[e_] := Last[e];
rMap[f_,e_?rQ] := {recordTag,e[[2]],Map[f,e[[3]]]};rMap[f_,e_] := Map[f,e];
rMap[f_,e_,levels_,opts___] := Map[f,e,levels,opts];
rMapIndexed[f_,e_?rQ] := {recordTag,e[[2]],MapThread[f[#1,{Key[#2]}]&,{e[[3]],e[[2]]}]};
rMapIndexed[f_,e_,args___] := MapIndexed[f,e,args];
rSelect[e_?rQ,f_] := rKeyTake[e,Select[e[[2]],TrueQ[f[rGet[e,#]]]&]];
rSelect[e_,args___] := Select[e,args];
rAppend[e_?rQ,rule_] := rMake[e,rule];rAppend[e_,value_] := Append[e,value];
SetAttributes[rAppendTo,HoldFirst];rAppendTo[e_,v_] := (e=rAppend[e,v]);
rCounts[e_List] := Module[{keys=DeleteDuplicates[e]},rThread[keys,Count[e,#]& /@ keys]];
rCountsBy[e_List,f_] := rCounts[f /@ e];
(* Evaluate each key once. GatherBy preserves first-occurrence and row order;
   its distinct keys allow direct List-record construction without rMake scans. *)
rGroupBy[e_List,f_] := Module[{labels=f /@ e,blocks},
 blocks=GatherBy[Range[Length[e]],labels[[#]]&];
 {recordTag,If[blocks==={},{},labels[[First /@ blocks]]],e[[#]]& /@ blocks}];
rAssociationMap[f_,e_?rQ] := rMake[f /@ rNormal[e]];
rAssociationMap[f_,e_List] := rThread[e,f /@ e];
rPart[e_?rQ,i_,rest___] := Module[{v},
 v=If[MatchQ[i,_Key],rGet[e,First[i]],e[[3,i]]];If[{rest}==={},v,rPart[v,rest]]];
rPart[e_?rFailureQ,i_,rest___] := With[{v=If[i===1,e[[2]],If[i===2,e[[3]],Part[e,i]]]},If[{rest}==={},v,rPart[v,rest]]];
rPart[e_,indices___] := Part[e,indices];
rFlatten[e_,levels_:Infinity] := Module[{rules={},hidden},
 If[FreeQ[e,recordTag|failureTag],Return[Flatten[e,levels]]];
 hidden=e /. r_?(rQ[#]||rFailureQ[#]&) :> With[{s=Unique["record$"]},AppendTo[rules,s->r];s];
 Flatten[hidden,levels] /. rules];
SetAttributes[rSetCall,HoldAll];
rSetCall[h_,keys_,value_] := Module[{v=value,kk=keys},
 If[rQ[h],h=rMake[h,First[kk]->v],With[{k=kk,r=v},h[Sequence@@k]=r]];v];
SetAttributes[rSetPart,HoldAll];
rSetPart[e_,indices_,value_] := Module[{v=value,ii=indices},
 If[rQ[e],e[[3,Sequence@@ii]]=v,e[[Sequence@@ii]]=v];v];
SetAttributes[rUpdateCall,HoldAll];
rUpdateCall[h_,keys_,op_String,value_:1] := Module[{kk=keys,old,new},
 old=rCall[h,Sequence@@kk];new=Switch[op,"Increment"|"PreIncrement",old+1,
 "Decrement"|"PreDecrement",old-1,"AddTo",old+value,"SubtractFrom",old-value,
 "TimesBy",old value,"DivideBy",old/value];
 rSetCall[h,kk,new];If[MemberQ[{"Increment","Decrement"},op],old,new]];
SetAttributes[rUpdatePart,HoldAll];
rUpdatePart[e_,indices_,op_String,value_:1] := Module[{ii=indices,old,new},
 old=rPart[e,Sequence@@ii];new=Switch[op,"Increment"|"PreIncrement",old+1,
 "Decrement"|"PreDecrement",old-1,"AddTo",old+value,"SubtractFrom",old-value,
 "TimesBy",old value,"DivideBy",old/value];
 rSetPart[e,ii,new];If[MemberQ[{"Increment","Decrement"},op],old,new]];
rMap[f_][e_] := rMap[f,e];
rMapIndexed[f_][e_] := rMapIndexed[f,e];
rSelect[f_] := Function[e,rSelect[e,f]];
rKeyTake[keys_][e_] := rKeyTake[e,keys];
rKeyDrop[keys_][e_] := rKeyDrop[e,keys];
rKeySelect[f_][e_] := rKeySelect[e,f];
rKeyValueMap[f_][e_] := rKeyValueMap[f,e];
rLookup[key_][e_] := rLookup[e,key];
rCountsBy[f_][e_] := rCountsBy[e,f];
rGroupBy[f_][e_] := rGroupBy[e,f];
(* Display and export records as simple {key,value} rows. *)
rPlain[e_?rQ] := MapThread[{#1,rPlain[#2]}&,{e[[2]],e[[3]]}];
rPlain[e_?rFailureQ] := {"Failure",e[[2]],rPlain[e[[3]]]};
rPlain[e_List] := rPlain /@ e;rPlain[e_] := e;
End[];
