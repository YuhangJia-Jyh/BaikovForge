(* List-record implementation adapted from BaikovForge 0.1.0. See LIST_API.md. *)
Null;
Null;
CompoundExpression[SetDelayed[BaikovForge`FeynmanGraphView[Pattern[BaikovForge`LBL`Private`view,Blank[BaikovForge`FeynmanGraphView]]],BaikovForge`LBL`Private`view],Null];
CompoundExpression[TagSetDelayed[BaikovForge`FeynmanGraphView,BaikovForge`ListData`rNormal[BaikovForge`FeynmanGraphView[Pattern[BaikovForge`LBL`Private`graph,Blank[Graph]]]],BaikovForge`LBL`Private`graph],Null];
CompoundExpression[SetDelayed[BaikovForge`FeynmanGraphView[Pattern[BaikovForge`LBL`Private`graph,Blank[Graph]]]["Graph"],BaikovForge`LBL`Private`graph],Null];
CompoundExpression[TagSetDelayed[BaikovForge`FeynmanGraphView,MakeBoxes[Pattern[BaikovForge`LBL`Private`expression,BaikovForge`FeynmanGraphView[Pattern[BaikovForge`LBL`Private`graph,Blank[Graph]]]],Pattern[BaikovForge`LBL`Private`form,Alternatives[StandardForm,TraditionalForm]]],With[List[Set[BaikovForge`LBL`Private`boxes,ToBoxes[BaikovForge`ListData`rCall[BaikovForge`LBL`Private`graphLayoutView,BaikovForge`LBL`Private`graph],BaikovForge`LBL`Private`form]]],InterpretationBox[BaikovForge`LBL`Private`boxes,BaikovForge`LBL`Private`expression]]],Null];
CompoundExpression[SetDelayed[BaikovForge`LBL`Private`graphLayoutChoices[Pattern[BaikovForge`LBL`Private`graph,Blank[Graph]]],Module[List[BaikovForge`LBL`Private`choices],CompoundExpression[Set[BaikovForge`LBL`Private`choices,List[Rule["SpringElectricalEmbedding","Spring"],Rule["HighDimensionalEmbedding","High-Dim"],Rule["CircularEmbedding","Circular"],Rule["SpectralEmbedding","Spectral"]]],If[TrueQ[PlanarGraphQ[SimpleGraph[UndirectedGraph[BaikovForge`LBL`Private`graph]]]],BaikovForge`ListData`rAppendTo[BaikovForge`LBL`Private`choices,Rule["PlanarEmbedding","Planar"]]],BaikovForge`LBL`Private`choices]]],Null];
(* Presentation coordinates only: align planar cores without changing topology.
   A single four-cycle is drawn as an exact square; attached trees follow their
   attachment vertices. Other planar cores receive only a rigid rotation. *)
Begin["BaikovForge`LBL`Private`"];

graphCycleCore[graph_Graph] := Module[{core=graph,leaves},
 While[VertexCount[core]>0,
  leaves=Select[VertexList[core],VertexDegree[core,#]<2&];
  If[leaves==={},Break[]];core=VertexDelete[core,leaves]];
 core
];

graphAlignPlanarComponent[graph_Graph,coordinates_List] := Module[
 {vertices=VertexList[graph],core,coreVertices,indices,center,edges,vectors,
  lengths,moment,angle,aligned,order,next,square,candidates,halfSide,costs,
  target,deltas,branches,anchors,anchorIndex,branchIndices,direction,attached,fan},
 If[VertexCount[graph]<3 || !TrueQ[PlanarGraphQ[graph]],Return[coordinates]];
 core=graphCycleCore[graph];coreVertices=VertexList[core];
 If[Length[coreVertices]<3,Return[coordinates]];
 indices=First[FirstPosition[vertices,#]]& /@ coreVertices;
 center=Mean[coordinates[[indices]]];
 edges=List@@@EdgeList[core];
 vectors=(coordinates[[First@FirstPosition[vertices,#[[2]]]]]-
    coordinates[[First@FirstPosition[vertices,#[[1]]]]])& /@ edges;
 vectors=Select[vectors,Norm[#]>10^-10&];
 If[vectors==={},Return[coordinates]];
 lengths=Norm /@ vectors;
 moment=Total[MapThread[((#1[[1]]+I #1[[2]])/#2)^4&,{vectors,lengths}]];
 angle=If[Abs[moment]>10^-8 Length[vectors],Arg[moment]/4,
   With[{v=vectors[[First@Ordering[lengths,-1]]]},
    Mod[ArcTan[v[[1]],v[[2]]]+Pi/4,Pi/2]-Pi/4]];
 aligned=(RotationMatrix[-angle].(#-center)+center)& /@ coordinates;
 (* Snap only a complete four-cycle core, never an arbitrary four-face in a
    larger topology. The eight cyclic orientations preserve its edge order. *)
 If[Length[coreVertices]===4 && EdgeCount[core]===4 &&
    VertexDegree[core]===ConstantArray[2,4],
  order={First[coreVertices],First[AdjacencyList[core,First[coreVertices]]]};
  next=First[Complement[AdjacencyList[core,Last[order]],{First[order]}]];
  order=Join[order,{next},Complement[coreVertices,Append[order,next]]];
  indices=First[FirstPosition[vertices,#]]& /@ order;
  square={{-1,-1},{-1,1},{1,1},{1,-1}};
  candidates=Join[Table[RotateLeft[square,i],{i,0,3}],
    Table[RotateLeft[Reverse[square],i],{i,0,3}]];
  halfSide=Mean[lengths]/2;
  candidates=(# halfSide+ConstantArray[center,4])& /@ candidates;
  costs=Total[Flatten[(#-aligned[[indices]])^2]]& /@ candidates;
  target=candidates[[First@Ordering[costs,1]]];
  deltas=target-aligned[[indices]];
  branches=ConnectedComponents[VertexDelete[graph,coreVertices]];
  Do[
   anchors=Intersection[coreVertices,DeleteDuplicates[
     Flatten[AdjacencyList[graph,#]& /@ branch]]];
   If[Length[anchors]===1,
    anchorIndex=First@FirstPosition[order,First[anchors]];
    branchIndices=First[FirstPosition[vertices,#]]& /@ branch;
    If[Length[branch]===1,
     (* External leaves point away from the square. Multiple leaves at the
        same corner receive a small symmetric fan rather than overlapping. *)
     direction=Normalize[target[[anchorIndex]]-center];
     attached=Select[branches,Length[#]===1 &&
       MemberQ[AdjacencyList[graph,First[#]],First[anchors]]&];
     fan=(First@FirstPosition[attached,branch]-(Length[attached]+1)/2) Pi/6;
     direction=RotationMatrix[fan].direction;
     aligned[[First[branchIndices]]]=target[[anchorIndex]]+
       Norm[aligned[[First[branchIndices]]]-aligned[[indices[[anchorIndex]]]]] direction,
     aligned[[branchIndices]]=(#+deltas[[anchorIndex]])& /@ aligned[[branchIndices]]]],
   {branch,branches}];
  aligned[[indices]]=target];
 Chop[aligned,10^-12]
];

graphUprightCoordinates[graph_Graph,coordinates_List] := Module[
 {simple,vertices=VertexList[graph],result=coordinates,indices,component},
 If[Dimensions[coordinates]=!={VertexCount[graph],2} ||
   !MatrixQ[coordinates,NumericQ],Return[coordinates]];
 simple=SimpleGraph[UndirectedGraph[graph]];
 Do[
  component=Subgraph[simple,block];
  indices=First[FirstPosition[vertices,#]]& /@ VertexList[component];
  result[[indices]]=graphAlignPlanarComponent[component,coordinates[[indices]]],
  {block,ConnectedComponents[simple]}];
 result
];

graphWithLayout[graph_Graph,layout_String] := Module[{laid,coordinates,upright},
 laid=Graph[graph,VertexCoordinates->Automatic,GraphLayout->layout];
 coordinates=GraphEmbedding[laid];
 upright=graphUprightCoordinates[laid,coordinates];
 Graph[laid,VertexCoordinates->upright]
];
End[];

CompoundExpression[SetDelayed[BaikovForge`LBL`Private`graphLayoutView[Pattern[BaikovForge`LBL`Private`graph,Blank[Graph]]],With[List[Set[BaikovForge`LBL`Private`choices,BaikovForge`ListData`rCall[BaikovForge`LBL`Private`graphLayoutChoices,BaikovForge`LBL`Private`graph]]],With[List[Set[BaikovForge`LBL`Private`panes,BaikovForge`ListData`rMap[Function[BaikovForge`LBL`Private`choice,With[List[Set[BaikovForge`LBL`Private`mode,BaikovForge`ListData`rFirst[BaikovForge`LBL`Private`choice]],Set[BaikovForge`LBL`Private`boxes,ToBoxes[BaikovForge`ListData`rCall[BaikovForge`LBL`Private`graphWithLayout,BaikovForge`LBL`Private`graph,BaikovForge`ListData`rFirst[BaikovForge`LBL`Private`choice]],StandardForm]]],Rule[BaikovForge`LBL`Private`mode,RawBoxes[BaikovForge`LBL`Private`boxes]]]],BaikovForge`LBL`Private`choices]]],DynamicModule[List[Set[BaikovForge`LBL`Private`layout,"SpringElectricalEmbedding"]],Grid[List[List[PaneSelector[BaikovForge`LBL`Private`panes,Dynamic[BaikovForge`LBL`Private`layout]],Column[List[Style["Layout",10,GrayLevel[0.5`]],PopupMenu[Dynamic[BaikovForge`LBL`Private`layout],BaikovForge`LBL`Private`choices,Rule[ImageSize,100],Rule[BaseStyle,List[Rule[FontSize,11],Rule[FontColor,GrayLevel[0.25`]]]]]],Rule[Alignment,Left],Rule[Spacings,0.35`]]]],Rule[Alignment,List[Left,Top]],Rule[Spacings,List[1.2`,0]]]]]]],Null];
