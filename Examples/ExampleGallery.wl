exampleGalleryRoot=DirectoryName[DirectoryName[$InputFileName]];
(* Keep the propagator input convention explicit in generated documentation.
   This changes text ordering only; an actual negative kinetic term is rejected. *)
examplePropagatorInputString[expr_,loops_List] := Module[{terms,squares,offset},
 terms=If[Head[expr]===Plus,List@@expr,{expr}];
 squares=Select[terms,MatchQ[#,_^2] && !FreeQ[First[#],Alternatives@@loops]&];
 If[Length[squares]=!=1,$Failed,
  offset=Expand[expr-First[squares]];
  If[!FreeQ[offset,Alternatives@@loops],$Failed,
   ToString[First[squares],InputForm,PageWidth->Infinity]<>
    If[offset===0,""," - "<>ToString[-offset,InputForm,PageWidth->Infinity]]]]
];
examplePropagatorsInputString[exprs_List,loops_List] := Module[{strings},
 strings=examplePropagatorInputString[#,loops]& /@ exprs;
 If[MemberQ[strings,$Failed],$Failed,"{"<>StringRiffle[strings,",\n  "]<>"}"]
];

(* Build notebook cells from the representative multiloop examples. The source
   data preserve physical edges, loop orders and supplied nonempty kinematics. *)
exampleGallery[] := Module[{cases,sections,setupCode,runCode,integralCode,method,label,c},
 cases=Get[FileNameJoin[{exampleGalleryRoot,"Examples","ExampleCases.wl"}]];
 sections=Table[
  c=cases[[i]];
  setupCode="internal = "<>ToString[c[[2]],InputForm]<>";\nexternal = "<>ToString[c[[3]],InputForm]<>";\npropagators = "<>
   examplePropagatorsInputString[c[[4]],c[[2]]]<>";\nreplacements = "<>ToString[c[[5]],InputForm,PageWidth->88]<>";";
  If[c[[7]]==="Manual",setupCode=setupCode<>"\nisps = "<>ToString[c[[6]],InputForm,PageWidth->88]<>";"];
  method=If[c[[7]]==="Fixed","CompleteLBLISPs","BaikovLBLISPs"];
  runCode=If[c[[7]]==="Manual",
   "details = LbLBaikovDetails[internal, external, propagators, replacements, isps];\ndetails[[3]]",
   "lblISPData = "<>method<>"[internal, external, propagators, replacements];\ndetails = LbLBaikovDetails @@ Last[lblISPData];\n{lblISPData[[2]], details[[3]]}"];
  integralCode=If[c[[7]]==="Manual",
   "integral = LbLBaikov[internal, external, propagators, replacements, isps];\nintegral",
   "integral = LbLBaikov @@ Last[lblISPData];\nintegral"];
  label=Which[c[[7]]==="Manual","The supplied ISP coordinates are retained.",
    c[[7]]==="Fixed","ISPs for the specified propagators and loop order, after any required shifting.",
    True,"Automatic search for a parametrization with the minimum number of ISPs."];
  quickDocGroup[ToString[i]<>". "<>c[[1]],{
   quickDocText[label],quickDocInput[setupCode],
   Append[quickDocInput[runCode],CellTags->If[c[[7]]==="Fixed",{"BaikovExample",ToString[i],"LongRunningExample"},{"BaikovExample",ToString[i]}]],
   quickDocText["Optional complete expression."],
   Append[quickDocInput[integralCode],CellTags->"ExplicitIntegralOptional"],
   Which[Length[c[[3]]]===0,quickDocText["Vacuum graphs have no external-leg kinematics; any listed rules identify squared internal masses."],
    Length[c[[3]]]===2,quickDocText["This two-point function retains the invariant p^2=s. It is separate from the massless four-leg scattering convention."],
    True,quickDocText["All external legs, including the negative-sum leg, are massless and on shell. Internal propagator masses are unchanged."]]
   },"Subsection",Closed],{i,Length[cases]}];
 quickDocGroup["Multiloop examples",Join[{
  quickDocText["Evaluate one example at a time. Large fixed-routing searches and complete determinant expressions are optional."],
  quickDocText["CompleteLBLISPs completes the specified propagators and loop order. BaikovLBLISPs instead searches for a minimum-ISP parametrization."],
  quickDocText["Scattering legs are massless and on shell. For four legs, s=(a+b)^2, t=(a+c)^2 and u=-s-t. Two-point functions use p^2=s."]},sections],"Section",Open]
];
