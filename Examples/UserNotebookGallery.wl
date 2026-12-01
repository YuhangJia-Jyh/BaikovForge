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

(* Build notebook cells from the de-duplicated test-notebook inputs. The source
   data preserve physical edges, loop orders and supplied nonempty kinematics. *)
userNotebookGallery[] := Module[{cases,sections,setupCode,runCode,integralCode,method,label,c},
 cases=Get[FileNameJoin[{root,"Examples","UserNotebookCases.wl"}]];
 sections=Table[
  c=cases[[i]];
  setupCode="internal = "<>ToString[c[[2]],InputForm]<>";\nexternal = "<>ToString[c[[3]],InputForm]<>";\npropagators = "<>
   examplePropagatorsInputString[c[[4]],c[[2]]]<>";\nreplacements = "<>ToString[c[[5]],InputForm,PageWidth->88]<>";";
  If[c[[7]]==="Manual",setupCode=setupCode<>"\nisps = "<>ToString[c[[6]],InputForm,PageWidth->88]<>";"];
  method=If[c[[7]]==="Fixed","CompleteLBLISPs","BaikovLBLISPs"];
  runCode=If[c[[7]]==="Manual",
   "details = LbLBaikovDetails[internal, external, propagators, replacements, isps];\ndetails[[3]]",
   "lblISPData = "<>method<>"[internal, external, propagators, replacements];\ndetails = LbLBaikovDetails @@ Last[lblISPData];\n{lblISPData[[1]], details[[3]]}"];
  integralCode=If[c[[7]]==="Manual",
   "integral = LbLBaikov[internal, external, propagators, replacements, isps];\nintegral",
   "integral = LbLBaikov @@ Last[lblISPData];\nintegral"];
  label=Which[c[[7]]==="Manual","The supplied ISP coordinates are retained.",
    c[[7]]==="Fixed","Fixed routing and loop order after required initial normalization: this completes one configuration without a global minimization scan.",
    True,"Automatic search for a parametrization with the minimum number of ISPs."];
  group[ToString[i]<>". "<>c[[1]],{
   text[label],input[setupCode],
   Append[input[runCode],CellTags->If[c[[7]]==="Fixed",{"UserNotebookCase",ToString[i],"LongRunningExample"},{"UserNotebookCase",ToString[i]}]],
   text["Optional: evaluate the next cell to substitute the Gram determinants into the complete expression. This can be expensive for large graphs."],
   Append[input[integralCode],CellTags->"ExplicitIntegralOptional"],
   Which[Length[c[[3]]]===0,text["Vacuum graphs have no external-leg kinematics; any listed rules identify squared internal masses."],
    Length[c[[3]]]===2,text["This two-point function retains the invariant p^2=s. It is separate from the massless four-leg scattering convention."],
    True,text["All external legs, including the negative-sum leg, are massless and on shell. Internal propagator masses are unchanged."]]
   },"Subsection",Closed],{i,Length[cases]}];
 group["Examples from the test notebook",Join[{
  text["These fifteen distinct examples retain the original physical propagators and loop configurations. Duplicate inputs and saved outputs have been omitted. Evaluate one subsection at a time, starting with its input cell."],
  text["For four- and five-loop examples, CompleteLBLISPs is used to complete the given configuration. Replace it with BaikovLBLISPs if a global basis and order search is desired. Gram names and matrices are available before the optional explicit expression is evaluated."],
  text["For four-leg scattering, all external squares vanish. With the first three displayed independent momenta a,b,c, s=(a+b)^2, t=(a+c)^2 and u=(b+c)^2=-s-t. The dependent box has only two independent external momenta and uses s alone. For five or six legs, sij=(pi+pj)^2, every external square is zero, and the final pair invariant is eliminated so the negative-sum leg is also massless. No additional four-dimensional Gram constraint is imposed."]},sections],"Section",Closed]
];
