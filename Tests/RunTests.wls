root = DirectoryName[$InputFileName];
Get[FileNameJoin[{DirectoryName[root],"BaikovForge.wl"}]];
testFiles=FileNameJoin[{root,#}]& /@ {"LBLSetup.wlt","LBLGraph.wlt","ListGrouping.wlt","GraphView.wlt","LBLExternalMomenta.wlt","LBLMomentumShift.wlt","ChordRouting.wlt",
  "LBLStateAndGrams.wlt","LBLDiagnosticPrinting.wlt","LBLPivotRecursion.wlt","LBLGlobalGram.wlt","LBLIntegral.wlt","LBLInterface.wlt","StandardBaikov.wlt","RepresentationErrors.wlt","ISPSearch.wlt","ISPViews.wlt","ISPRepresentationGate.wlt","FixedLBLISPs.wlt","FactorizedISPs.wlt","PolygonRecovery.wlt","GramChecks.wlt","LazyGramQueries.wlt","Cuts.wlt"};
invalidFiles=Select[testFiles,!TrueQ[SyntaxQ[Import[#,"Text"]]]&];
If[invalidFiles=!={},
 Export[FileNameJoin[{root,"Results.json"}],<|"Status"->"NotRun",
   "Reason"->"Invalid test syntax","Files"->invalidFiles|>,"RawJSON"];
 Print["Tests not run: invalid test syntax in ",invalidFiles];Exit[1]];
(* Capture routine progress while leaving the default diagnostic setting intact. *)
report=Block[{Print=(Null&),BaikovForge`LBL`Private`$legacyListAPI=True},TestReport[testFiles]];
results=Values[report["TestResults"]];
expectedTests=Total[StringCount[Import[#,"Text"],"VerificationTest["]& /@ testFiles];
notRun=Max[0,expectedTests-Length[results]];
Export[FileNameJoin[{root,"Results.json"}],
 <|"KernelVersion"->$Version,"Succeeded"->report["TestsSucceededCount"],
   "Failed"->report["TestsFailedCount"],"NotRun"->notRun,
   "Tests"->(<|"TestID"->#["TestID"],"Outcome"->#["Outcome"]|>& /@ results)|>,"RawJSON"];
Print[StringJoin["Succeeded: ",ToString[report["TestsSucceededCount"]],
  "; failed: ",ToString[report["TestsFailedCount"]],"; not run: ",ToString[notRun]]];
Do[If[t["Outcome"]=!="Success",Print["TestID = ",t["TestID"]];
  Print["Outcome = ",t["Outcome"]];Print["ActualOutput = ",t["ActualOutput"]];
  Print["ExpectedOutput = ",t["ExpectedOutput"]];Print["ActualMessages = ",t["ActualMessages"]]],
  {t,results}];
Exit[If[report["TestsFailedCount"]===0 && notRun===0,0,1]];
