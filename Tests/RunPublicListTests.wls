root=DirectoryName[DirectoryName[$InputFileName]];
Get[FileNameJoin[{root,"BaikovForge.wl"}]];
suites={"PublicListAPI.wlt","ISPMasses.wlt","ArticleMassRules.wlt","StandardCompletionPool.wlt","GramDetailsAndCutWarnings.wlt"};
report=Block[{Print=(Null&)},TestReport[FileNameJoin[{root,"Tests",#}]& /@ suites]];
results=Values[report["TestResults"]];
summary={report["TestsSucceededCount"],report["TestsFailedCount"],
 Total[StringCount[Import[FileNameJoin[{root,"Tests",#}],"Text"],"VerificationTest["]& /@ suites]};
Export[FileNameJoin[{root,"Tests","PublicListAPI.json"}],
 <|"Succeeded"->summary[[1]],"Failed"->summary[[2]],
 "NotRun"->Max[0,summary[[3]]-Length[results]],"Tests"->({#["TestID"],#["Outcome"]}& /@ results)|>,"RawJSON"];
Print["Public List API: ",summary[[1]]," passed; ",summary[[2]]," failed."];
Do[If[t["Outcome"]=!="Success",Print[{t["TestID"],t["ActualOutput"],t["ExpectedOutput"],t["ActualMessages"]}]],{t,results}];
Exit[If[summary[[2]]===0 && Length[results]===summary[[3]],0,1]];
