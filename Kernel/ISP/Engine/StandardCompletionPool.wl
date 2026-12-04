(* Rank-increasing Standard ISP pools. Physical certificates and the original
   mass assignment are retained; no Gram determinants are evaluated here. *)
Begin["BaikovForge`ISP`Engine`Private`"];

standardPoolGet = BaikovForge`ListData`rGet;
standardPoolRecord = BaikovForge`ListData`rMake;

(* Append directly to the tagged List cache instead of rebuilding all its keys. *)
SetAttributes[standardPoolPut,HoldFirst];
standardPoolPut[cache_,key_,value_] := Module[{i=BaikovForge`ListData`rIndex[cache[[2]],key]},
 If[i===0,AppendTo[cache[[2]],key];AppendTo[cache[[3]],value],cache[[3,i]]=value];
 value
];
standardPoolLess[a_List,b_List] := a=!=b && OrderedQ[{a,b}];
standardPoolCost[added_List] := Module[{loops,terms},
 loops=standardPoolGet[#,"LoopSupport"]& /@ added;
 terms=standardPoolGet[#,"TermCount"]& /@ added;
 {If[loops==={},0,Max[loops]],Total[loops],Total[terms]}
];

(* Greedy completion of a linear matroid gives a cheap optimistic bound when
   physical feasibility is ignored, and an upper bound for a certified pool. *)
standardPoolGreedy[rows_List,entries_List,target_Integer] := Module[
 {work=rows,chosen={},annihilator=NullSpace[rows],entry,row},
 If[rowRank[work]>=target,Return[{}]];
 Do[entry=entries[[i]];row=standardPoolGet[standardPoolGet[entry,"Candidate",entry],"Row"];
  If[AnyTrue[annihilator,!TrueQ[zeroQ[row.#]]&],
   AppendTo[chosen,entry];AppendTo[work,row];
   If[rowRank[work]>=target,Break[]];
   annihilator=NullSpace[work]],{i,Length[entries]}];
 If[rowRank[work]>=target,chosen,Missing["InsufficientRank"]]
];

standardPooledCompletion[original_List,originalRows_List,sectors_List,candidates_List,
 momentumData_,internal_List,preferred_,allowAutomatic_,maxTests_,
 excludeTadpoles_,rejectFactorized_] := Module[
 {target=scalarProductTargetDimension[momentumData],loopCount=Length[internal],
  physicalCache=standardPoolRecord[],seedCache=standardPoolRecord[],visited,
  tests=0,preferredTests=0,automaticTests=0,cacheHits=0,poolSizes={},witnessCount=0,
  all,allowed,cap,rootBound,best=Missing["NoCompletion"],bestCost={Infinity,Infinity,Infinity},
  limitTag=Unique["poolLimit$"],limited=False,rootReached=False,finished=False,
  originalRank=rowRank[originalRows],conditions,seedRecords,validate,pool,search,
  lowerBound,accept,addSectors,makeSolution,status,replaySectors,replayEvents,
  replayWitnesses,replayCandidate,oldEvents,replayComplete=True},

 all=Map[Function[c,With[{q=Expand[standardPoolGet[c,"Momentum"]]},
   standardPoolRecord[c,
    "LoopSupport"->Count[Take[standardPoolGet[c,"CanonicalMomentumVector"],loopCount],x_ /; !TrueQ[zeroQ[x]]],
    "TermCount"->If[Head[q]===Plus,Length[q],1]]]],candidates];
 all=SortBy[all,{standardPoolGet[#,"LoopSupport"]&,standardPoolGet[#,"TermCount"]&,
   standardPoolGet[#,"FlowKey"]&}];
 conditions=If[TrueQ[allowAutomatic],DeleteDuplicates[{preferred,Automatic}],{preferred}];

 seedRecords[currentSectors_List] := Module[{raw,records={},key,parsed,record},
  raw=DeleteDuplicates[Flatten[Table[Delete[sector,i],{sector,currentSectors},{i,Length[sector]}],1]];
  Do[key=ToString[seed,InputForm];record=standardPoolGet[seedCache,key,Missing[]];
   If[MissingQ[record],parsed=parsePropagatorList[seed,momentumData];
    record=If[BaikovForge`ListData`rFailureQ[parsed],Missing["InvalidSeed"],
     standardPoolRecord["Sector"->seed,"FlowKeys"->(standardPoolGet[#,"FlowKey"]& /@ parsed),
      "Key"->StringRiffle[Sort[standardPoolGet[#,"FlowKey"]& /@ parsed],"||"]]];
    standardPoolPut[seedCache,key,record]];
   If[!MissingQ[record],AppendTo[records,record]],{seed,raw}];
  DeleteDuplicatesBy[records,standardPoolGet[#,"Key"]&]
 ];

 validate[seed_,candidate_] := Module[{sector,keys,key,checked,condition,found=Missing["NoPhysicalCompletion"]},
  sector=Append[standardPoolGet[seed,"Sector"],standardPoolGet[candidate,"MomentumSquare"]];
  keys=Append[standardPoolGet[seed,"FlowKeys"],standardPoolGet[candidate,"FlowKey"]];
  Do[
   (* Ordered keys preserve RelativeIndex and the identity of the new last edge. *)
   key=ToString[{condition,keys},InputForm];
   checked=standardPoolGet[physicalCache,key,Missing[]];
   If[MissingQ[checked],
    If[tests>=maxTests,Throw[Null,limitTag]];
    tests++;
    If[condition===preferred,preferredTests++,automaticTests++];
    checked=BaikovForge`ISP`Engine`ValidateFeynmanTopology[internal,
     standardPoolGet[momentumData,"ExternalFull"],sector,
     "CompleteMomentumConservation"->False,"ExcludeTadpoles"->excludeTadpoles,
     "RejectFactorized"->rejectFactorized,"VertexCondition"->condition,
     "ReturnAllIncidenceSolutions"->False,"Verbose"->False];
    If[!BaikovForge`ListData`rQ[checked] || !TrueQ[standardPoolGet[checked,"Success",False]],checked=False];
    standardPoolPut[physicalCache,key,checked],cacheHits++];
   If[checked=!=False,
    found=standardPoolRecord["SeedSector"->standardPoolGet[seed,"Sector"],
     "CompletedSector"->sector,"AddedMomentumSquare"->standardPoolGet[candidate,"MomentumSquare"],
     "PhysicalValidation"->checked];Break[]],
   {condition,conditions}];
  found
 ];

 lowerBound[rows_List,added_List] := Module[{choice},
  choice=standardPoolGreedy[rows,allowed,target];
  If[MissingQ[choice],choice,standardPoolCost[Join[added,choice]]]
 ];
 makeSolution[added_List,events_List] := standardPoolRecord[
  "Success"->True,"FamilyData"->Join[original,added],"AddedData"->added,
  "RankHistory"->Range[originalRank,originalRank+Length[added]],
  "GeneratedPhysicalSectors"->MapIndexed[
   standardPoolRecord[#1,"RankBefore"->originalRank+First[#2]-1,
    "RankAfter"->originalRank+First[#2]]&,events]];
 accept[added_List,events_List] := Module[{cost=standardPoolCost[added]},
  If[standardPoolLess[cost,bestCost],best=makeSolution[added,events];bestCost=cost];
  If[bestCost===rootBound,rootReached=True]
 ];
 addSectors[old_List,witnesses_List] := DeleteDuplicatesBy[
  Join[old,standardPoolGet[#,"CompletedSector"]& /@ witnesses],
  physicalSectorKey[#,momentumData]&];

 search[rows_List,currentSectors_List,added_List,events_List] := Module[
  {bound,key,existing,annihilator,rankCandidates,seeds,groups,entries={},witnesses,
   witness,candidate,choice,choiceData,choiceEvents,entry,nextRows,nextBound,
   feasiblePool=False,budgetReached=False},
  If[rootReached,Return[Null]];
  bound=lowerBound[rows,added];
  If[MissingQ[bound] || !standardPoolLess[bound,bestCost],Return[Null]];
  key=ToString[{Sort[standardPoolGet[#,"FlowKey"]& /@ added],
    Sort[physicalSectorKey[#,momentumData]& /@ currentSectors]},InputForm];
  If[TrueQ[standardPoolGet[visited,key,False]],Return[Null]];
  standardPoolPut[visited,key,True];
  existing=Join[standardPoolGet[#,"FlowKey"]& /@ original,standardPoolGet[#,"FlowKey"]& /@ added];
  annihilator=NullSpace[rows];
  rankCandidates=Select[allowed,Function[c,!MemberQ[existing,standardPoolGet[c,"FlowKey"]] &&
    AnyTrue[annihilator,!TrueQ[zeroQ[standardPoolGet[c,"Row"].#]]&]]];
  seeds=seedRecords[currentSectors];
  groups=SplitBy[rankCandidates,{standardPoolGet[#,"LoopSupport"],standardPoolGet[#,"TermCount"]}&];
  Do[
   Do[candidate=c;witnesses={};
    (* Visit every removable edge for this candidate; do not retain only its
       first successful seed. Each certificate can supply later seed sectors. *)
    Catch[
     Do[witness=validate[seed,candidate];If[!MissingQ[witness],AppendTo[witnesses,witness]],{seed,seeds}],
     limitTag,Function[{value,tag},budgetReached=True;Null]];
    If[witnesses=!={},witnessCount+=Length[witnesses];
     AppendTo[entries,standardPoolRecord["Candidate"->candidate,"Witnesses"->witnesses]];
     (* Keep a certified upper bound as soon as the accumulated pool spans the
        target, so reaching the validation budget cannot discard that result. *)
     If[!feasiblePool,choice=standardPoolGreedy[rows,entries,target];
      If[!MissingQ[choice],feasiblePool=True;
       accept[Join[added,standardPoolGet[#,"Candidate"]& /@ choice],
        Join[events,First[standardPoolGet[#,"Witnesses"]]& /@ choice]]]]];
    If[budgetReached,Throw[Null,limitTag]],{c,group}];
   AppendTo[poolSizes,Length[entries]];
   choice=standardPoolGreedy[rows,entries,target];
   If[!MissingQ[choice],
    choiceData=standardPoolGet[#,"Candidate"]& /@ choice;
    choiceEvents=First[standardPoolGet[#,"Witnesses"]]& /@ choice;
    accept[Join[added,choiceData],Join[events,choiceEvents]];
    If[rootReached || bestCost===bound,Break[]]],
   {group,groups}];
  If[rootReached || bestCost===bound,Return[Null]];
  (* A fixed pool is a linear matroid, but physical seed availability changes
     between states. Explore promising extensions with an optimistic rank bound. *)
  Do[candidate=standardPoolGet[entry,"Candidate"];
   nextRows=Append[rows,standardPoolGet[candidate,"Row"]];
   nextBound=lowerBound[nextRows,Append[added,candidate]];
   If[!MissingQ[nextBound] && standardPoolLess[nextBound,bestCost],
    search[nextRows,addSectors[currentSectors,standardPoolGet[entry,"Witnesses"]],
     Append[added,candidate],Append[events,First[standardPoolGet[entry,"Witnesses"]]]]];
   If[rootReached,Break[]],{entry,entries}]
 ];

 status=Catch[
  Do[allowed=Select[all,standardPoolGet[#,"LoopSupport"]<=cap&];
   rootBound=lowerBound[originalRows,{}];
   If[MissingQ[rootBound],Continue[]];
   visited=standardPoolRecord[];rootReached=False;
   search[originalRows,sectors,{},{}];
   If[!MissingQ[best],finished=True;Break[]],{cap,1,loopCount}];
  Null,limitTag,Function[{value,tag},limited=True;Null]];
 If[MissingQ[best],Return[canonicalFailure[
   If[limited,"PhysicalCandidateTestLimitExceeded","NoPhysicalPropagatorCompletion"],
   standardPoolRecord["Maximum"->maxTests,"InitialRank"->originalRank,
    "TargetRank"->target,"PhysicalCandidateTests"->tests]]]];
 (* Replay the selected basis in its accepted order. Earlier selected ISPs can
    supply additional removable-edge sectors for a later one. This only chooses
    physical witnesses; masses are still assigned by the unchanged mass module. *)
 replaySectors=sectors;replayEvents={};oldEvents=standardPoolGet[best,"GeneratedPhysicalSectors"];
 Do[replayCandidate=standardPoolGet[best,"AddedData"][[i]];replayWitnesses={};
  Catch[
   Do[With[{w=validate[seed,replayCandidate]},
     If[!MissingQ[w],AppendTo[replayWitnesses,w]]],{seed,seedRecords[replaySectors]}],
   limitTag,Function[{value,tag},replayComplete=False;Null]];
  If[replayWitnesses==={},replayWitnesses={oldEvents[[i]]}];
  replayWitnesses=SortBy[replayWitnesses,
   If[standardPoolGet[standardPoolGet[#,"PhysicalValidation"],"SelectedVertexCondition"]===preferred,0,1]&];
  AppendTo[replayEvents,First[replayWitnesses]];
  replaySectors=addSectors[replaySectors,replayWitnesses],
  {i,Length[standardPoolGet[best,"AddedData"]]}];
 best=makeSolution[standardPoolGet[best,"AddedData"],replayEvents];
 standardPoolRecord["Solution"->standardPoolRecord[best,
   "CoordinateSelectionCost"->bestCost,"CoordinateSelectionOptimal"->(rootReached || (finished && !limited)),
   "CandidatePoolDiagnostics"->standardPoolRecord["PhysicalCandidateTests"->tests,
    "ValidationCacheHits"->cacheHits,"LargestPool"->If[poolSizes==={},0,Max[poolSizes]],
    "WitnessesCollected"->witnessCount,"TestLimitReached"->(limited || !replayComplete)]],
  "PreferredTests"->preferredTests,"AutomaticTests"->automaticTests,
  "PhysicalCandidateTests"->tests]
];

BaikovForge`ISP`Engine`$StandardCompletionBackend="RankIncreasingCandidatePoolV1";
End[];
