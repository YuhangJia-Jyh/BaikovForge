root=DirectoryName[DirectoryName[$InputFileName]];
Get[FileNameJoin[{root,"BaikovForge.wl"}]];
suites={"LinearPropagatorsISPs.wlt","LinearPropagatorsRepresentation.wlt"};
report=Block[{Print=(Null&)},TestReport[FileNameJoin[{root,"Tests",#}]& /@ suites]];
results=Values[report["TestResults"]];
expected=Total[Map[Function[file,StringCount[Import[FileNameJoin[{root,"Tests",file}],"Text"],"VerificationTest["]],suites]];
Export[FileNameJoin[{root,"Tests","LinearPropagatorsISPs.json"}],
 <|"Succeeded"->report["TestsSucceededCount"],"Failed"->report["TestsFailedCount"],
 "NotRun"->Max[0,expected-Length[results]],
 "Tests"->({#["TestID"],#["Outcome"]}& /@ results)|>,"RawJSON"];
Print["LinearPropagators tests: ",report["TestsSucceededCount"]," passed; ",report["TestsFailedCount"]," failed."];
Do[If[t["Outcome"]=!="Success",Print[{t["TestID"],t["ActualOutput"],t["ExpectedOutput"],t["ActualMessages"]}]],{t,results}];
Exit[If[report["TestsFailedCount"]===0 && Length[results]===expected,0,1]];
