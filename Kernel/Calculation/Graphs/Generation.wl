(* Graph-stage construction and reconstruction of its retained cut topology. *)

(* Graph-stage construction *)
(* Graph/cut topology and optional Born-relative classification are available
   before any integrand is assembled. *)
ClearAll[GenerateMatrixElementGraphs,graphGenerationClassification,
  graphGenerationCompactCut,graphGenerationCompactForwardGraph];
graphGenerationCompactCut[CutGraphIR[id_,data_Association]] :=
  CutGraphIR[id,Join[
    KeyDrop[data,{"ForwardGraph","CutSchemeID","MomentumSpace","CanonicalContent"}],
    <|"WeightFactors"->KeyDrop[data["WeightFactors"],"DiagramCombinatorialFactor"],
      "CutParticles"->(CutParticleIR[#[[1]],
        KeyDrop[#[[2]],"MomentumPlaceholder"]]&/@data["CutParticles"])|>
  ]];
graphGenerationCompactForwardGraph[ForwardGraphIR[id_,data_Association]] :=
  ForwardGraphIR[id,Join[KeyDrop[data,"CanonicalContent"],<|
    "Vertices"->(GraphVertexIR[#[[1]],KeyDrop[#[[2]],
      {"CanonicalColor","CompiledVertexID","TopologyKey","EFTPower"}]]&/@data["Vertices"]),
    "Edges"->(GraphEdgeIR[#[[1]],KeyDrop[#[[2]],
      {"CanonicalColor","DualSector","Spin","SpinRepresentation",
        "PropagatorTopologyID"}]]&/@data["Edges"])
  |>]];
graphGenerationClassification[_,None] := None;
graphGenerationClassification[data_Association,born_GraphGenerationResult] :=
  ClassifyCutContributions[GraphGenerationResult[Append[data, "Classification" -> None]], born];
graphGenerationClassification[___] := Failure["ExplicitBornGraphResultRequired",<||>];
Options[GenerateMatrixElementGraphs]={"BornReference"->None};

GenerateMatrixElementGraphs[declaration_Association,qgraf_QGRAFBackend,OptionsPattern[]] := Catch[Module[
  {required,check,problem,job,records,graphs,cuts,contributingIDs,classification,data,parameters},
  required={"Model","SourceContract","Request","Measurement","CutStateKinematics","CutScheme"};
  If[Sort[Keys[declaration]]=!=Sort[required],
    Return[Failure["CompletePhysicalDeclarationRequired",<|"RequiredKeys"->required|>],Module]];
  check[value_,stage_] := If[!FreeQ[value,_Failure|$Failed|$Aborted],
    Throw[Failure["GraphGenerationFailed",<|"Stage"->stage,"Cause"->value|>],graphGenerationTag],value];
  problem=check[CompileMatrixElementProblem[declaration["Model"],
    declaration["SourceContract"],declaration["Request"]],"Compile"];
  parameters=check[measurementValidateDeclaration[declaration["Measurement"],
    problem[[2,"ParameterDeclarations"]]],"MeasurementDeclaration"];
  problem=CompiledMatrixElementProblem[problem[[1]],Append[problem[[2]],"ParameterDeclarations"->
    DeleteDuplicatesBy[Join[problem[[2,"ParameterDeclarations"]],parameters],irParameterDeclarationKey]]];
  job=check[CompileQGRAF4Job[problem[[1]],problem,qgraf],"GraphJob"];
  records=check[RunQGRAF4[job],"GraphExecutionParsingAndCleanup"];
  graphs=check[BuildForwardGraphIRFromQGRAF[
    {problem[[1]],#[[1,2]]},problem,#],"ForwardGraph"]&/@records;
  cuts=check[Flatten[BuildCutGraphRecords[problem,#,declaration["CutScheme"]]&/@graphs,1],"PhysicalCuts"];
  contributingIDs=AssociationMap[True&,DeleteDuplicates[#[[1,1]]&/@cuts]];
  graphs=Select[graphs,KeyExistsQ[contributingIDs,#[[1]]]&];
  cuts=graphGenerationCompactCut/@cuts;
  data=<|"Problem"->problem,
    "Measurement"->declaration["Measurement"],"CutStateKinematics"->declaration["CutStateKinematics"],
    "CutScheme"->declaration["CutScheme"],"ForwardGraphs"->graphs,"CutGraphs"->cuts|>;
  classification=check[graphGenerationClassification[data,OptionValue["BornReference"]],"BornClassification"];
  GraphGenerationResult[Join[data,<|
    "ForwardGraphs"->(graphGenerationCompactForwardGraph/@graphs),
    "Classification"->classification|>]]
],graphGenerationTag];
GenerateMatrixElementGraphs[___] := Failure["PhysicalDeclarationAndExplicitGraphBackendRequired",<||>];

(* Retained cuts and their forward topology *)
(* Join retained cuts to their forward topology for the current operation.
   The graph stage owns this relationship; consumers use it as produced. *)
ClearAll[graphGenerationResolveCuts];

graphGenerationResolveCuts[GraphGenerationResult[data_Association]] := Module[
  {byID,scheme},
  byID=AssociationThread[First/@data["ForwardGraphs"],data["ForwardGraphs"]];
  scheme=data["CutScheme"];
  Map[Function[cut,Module[{forward},
    forward=Lookup[byID,Key[cut[[1,1]]]];
    CutGraphIR[cut[[1]],Join[cut[[2]],<|
      "ForwardGraph"->forward,
      "CutSchemeID"->scheme[[1]],
      "MomentumSpace"->scheme[[2,"MomentumSpace"]],
      "WeightFactors"->Append[cut[[2,"WeightFactors"]],
        "DiagramCombinatorialFactor"->forward[[2,"CombinatorialFactor"]]]
    |>]]]],data["CutGraphs"]]
];
