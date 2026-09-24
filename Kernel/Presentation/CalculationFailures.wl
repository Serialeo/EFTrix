(* Readable summary of a failed Bare calculation. It reads the failure chain
   and the graph stage the calculation consumed; it never recomputes, repairs
   or classifies the failure beyond the data already carried by it. *)
ClearAll[calculationFailureChain,calculationFailureCut,
  BareCalculationFailureSummary];

calculationFailureChain[failure_Failure] := NestWhileList[
  #[[2,"Cause"]]&,failure,
  AssociationQ[#[[2]]] && MatchQ[Lookup[#[[2]],"Cause",None],_Failure]&];

calculationFailureCut[graphs_GraphGenerationResult,index_Integer] := Module[{cut},
  cut=graphs[[1,"CutGraphs",index]];
  <|"CutIndex"->index,"CutGraphID"->cut[[1]],
    "QGRAFDiagramNumber"->cut[[1,1,2]],
    "CutParticles"->(KeyTake[#[[2]],{"Field","Sector"}]&/@cut[[2,"CutParticles"]])|>
];

BareCalculationFailureSummary[failure_Failure,graphs_GraphGenerationResult] := Module[
  {chain,work,cuts,innermost},
  chain=calculationFailureChain[failure];
  work=SelectFirst[Reverse[chain],#[[1]]==="BareRequestWorkFailed"&,None];
  cuts=If[work===None,{},
    Union[Select[{Lookup[work[[2]],"CutIndex",0]},Positive],Lookup[work[[2]],"CutIndices",{}]]];
  innermost=Last[chain];
  Join[<|"Chain"->chain[[All,1]],
      "Stage"->If[work===None,None,Lookup[work[[2]],"Stage",None]],
      "RealizationIndex"->If[work===None,None,Lookup[work[[2]],"RealizationIndex",None]],
      "Cuts"->(calculationFailureCut[graphs,#]&/@cuts),
      "Innermost"->innermost[[1]]|>,
    <|"InnermostData"->innermost[[2]]|>]
];
BareCalculationFailureSummary[___] := Failure["BareFailureAndGraphStageRequired",<||>];
