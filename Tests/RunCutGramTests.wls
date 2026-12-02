root=DirectoryName[DirectoryName[$InputFileName]];
Get[FileNameJoin[{root,"BaikovForge.wl"}]];
paths=FileNameJoin[{root,"Tests",#}]& /@ {"CutGramPowers.wlt","CutAffineConstraints.wlt"};
If[!AllTrue[paths,SyntaxQ[Import[#,"Text"]]&],Print["Invalid CutGramPowers test syntax."];Exit[1]];
report=Block[{Print=(Null&)},TestReport[paths]];
results=Values[report["TestResults"]];expected=Total[StringCount[Import[#,"Text"],"VerificationTest["]& /@ paths];
Export[FileNameJoin[{root,"Tests","CutGramPowers.json"}],
 <|"Succeeded"->report["TestsSucceededCount"],"Failed"->report["TestsFailedCount"],
 "NotRun"->Max[0,expected-Length[results]],
 "Tests"->({#["TestID"],#["Outcome"]}& /@ results)|>,"RawJSON"];
Print["Cut Gram powers: ",report["TestsSucceededCount"]," passed; ",report["TestsFailedCount"]," failed."];
Do[If[t["Outcome"]=!="Success",Print[{t["TestID"],t["ActualOutput"],t["ExpectedOutput"],t["ActualMessages"]}]],{t,results}];
Exit[If[report["TestsFailedCount"]===0 && Length[results]===expected,0,1]];
