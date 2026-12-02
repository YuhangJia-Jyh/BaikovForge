root=DirectoryName[DirectoryName[$InputFileName]];
Get[FileNameJoin[{root,"BaikovForge.wl"}]];
checks={};
Do[
 nb=Get[FileNameJoin[{root,name}]];
 cells=Cases[nb,c:Cell[BoxData[_],"Input",___]:>c,Infinity];
 skipped=Select[cells,Function[c,!FreeQ[Cases[c,Rule[CellTags,t_]:>t,{1}],"ExplicitIntegralOptional"|"LongRunningExample"]]];
 (* Preserve notebook order, including repeated input cells. *)
 inputs=Cases[Select[cells,Function[c,FreeQ[Cases[c,Rule[CellTags,t_]:>t,{1}],"ExplicitIntegralOptional"|"LongRunningExample"]]],Cell[BoxData[b_],"Input",___]:>b];
 failures={};messages={};
 location=DirectoryName[FileNameJoin[{root,name}]];
 Block[{$MessageList={},Print=(Null&)},Do[
  result=ReleaseHold[ToExpression[inputs[[i]],StandardForm,HoldComplete]/.
    HoldPattern[NotebookDirectory[]]->location];
  If[result===$Failed,AppendTo[failures,i]],{i,Length[inputs]}];messages=$MessageList];
 AppendTo[checks,{name,failures==={} && messages==={},Length[inputs],failures,
  ToString[#,InputForm]& /@ messages,Length[skipped]}];Print[Last[checks]],
 {name,If[FileExistsQ[FileNameJoin[{root,"QuickStartLists.nb"}]],
  {"QuickStartLists.nb","UsageLists.nb","Examples/FactorizedISPsLists.nb","Examples/CutsLists.nb","Examples/LinearPropagatorsLists.nb","Examples/AdditionalExamplesLists.nb"},
  {"QuickStart.nb","Usage.nb","Examples/FactorizedISPs.nb","Examples/Cuts.nb","Examples/LinearPropagators.nb","Examples/AdditionalExamples.nb"}]}];
Export[FileNameJoin[{root,"Tests","ListNotebooks.json"}],checks,"RawJSON"];
Exit[If[AllTrue[checks,TrueQ[#[[2]]]&],0,1]];
