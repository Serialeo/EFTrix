(* Graph-stage construction and reconstruction of its retained cut topology. *)

(* Graph-stage construction *)
(* Graph/cut topology and optional Born-relative classification are available
   before any integrand is assembled. *)
ClearAll[GenerateMatrixElementGraphs,graphGenerationClassification,
  graphGenerationCompactCut,graphGenerationCompactForwardGraph,graphGenerationProblem];
graphGenerationProblem[(data_Association?(RecordQ["GraphStage"]))] :=
  <|"CalculationID" -> data["ID"], "Declarations" -> KeyTake[data,
    {"Model","LightConeBasis","RuleDatabase","CalculationSpecification","SourceContract",
      "RapidityRegulatorContext","SourceVertexCatalog","ParameterDeclarations"}]|>;
graphGenerationCompactCut[(KeyValuePattern[{"CutID" -> id_, "Cut" -> data_Association}]?(RecordQ["CutGraph"]))] :=
  <|"CutID" -> id, "Cut" -> Join[
    KeyDrop[data,{"ForwardGraph","CutSchemeID","MomentumSpace","CanonicalContent"}],
    <|"WeightFactors"->KeyDrop[data["WeightFactors"],"CombinatorialFactor"]|>
  ]|>;
graphGenerationCompactForwardGraph[(KeyValuePattern[{"ForwardGraphID" -> id_, "Graph" -> data_Association}]?(RecordQ["ForwardGraph"]))] :=
  <|"ForwardGraphID" -> id, "Graph" -> Join[KeyDrop[data,"CanonicalContent"],<|
    "Vertices"->(<|"VertexID" -> ObjectPart[#, 1], "Properties" -> KeyDrop[ObjectPart[#, 2],
      {"CanonicalColor","CompiledVertexID","TopologyKey","EFTPower"}]|>&/@data["Vertices"]),
    "Edges"->(<|"EdgeID" -> ObjectPart[#, 1], "Properties" -> KeyDrop[ObjectPart[#, 2],
      {"CanonicalColor","DualSector","Spin","SpinRepresentation",
        "CompiledPropagatorID"}]|>&/@data["Edges"])
  |>]|>;
graphGenerationClassification[_,None] := None;
graphGenerationClassification[data_Association,born_?(RecordQ["GraphStage"])] :=
  ClassifyCutContributions[(Append[data, "Classification" -> None]), born];
graphGenerationClassification[___] := Failure["ExplicitBornGraphResultRequired",<||>];
Options[GenerateMatrixElementGraphs]={"BornReference"->None};

GenerateMatrixElementGraphs[declaration_Association,qgraf_Association,OptionsPattern[]] := Catch[Module[
  {required,check,problem,job,records,graphs,cuts,contributingIDs,classification,data,parameters},
  required={"Model","SourceContract","Request","Measurement","CutStateKinematics","CutScheme"};
  If[Sort[Keys[declaration]]=!=Sort[required],
    Return[Failure["CompletePhysicalDeclarationRequired",<|"RequiredKeys"->required|>],Module]];
  check[value_,stage_] := If[FailureQ[value],
    Throw[Failure["GraphGenerationFailed",<|"Stage"->stage,"Cause"->value|>],graphGenerationTag],value];
  problem=check[CompileMatrixElementProblem[declaration["Model"],
    declaration["SourceContract"],declaration["Request"]],"Compile"];
  parameters=check[measurementValidateDeclaration[declaration["Measurement"],
    ObjectPart[problem, 2, "ParameterDeclarations"]],"MeasurementDeclaration"];
  problem=<|"CalculationID" -> ObjectPart[problem, 1], "Declarations" -> Append[ObjectPart[problem, 2],"ParameterDeclarations"->
    DeleteDuplicatesBy[Join[ObjectPart[problem, 2, "ParameterDeclarations"],parameters],irParameterDeclarationKey]]|>;
  job=check[CompileQGRAF4Job[ObjectPart[problem, 1],problem,qgraf],"GraphJob"];
  records=check[RunQGRAF4[job],"GraphExecutionParsingAndCleanup"];
  graphs=BuildForwardGraphIRFromQGRAF[{ObjectPart[problem, 1],ObjectPart[#, 1, 2]},problem,#]&/@records;
  cuts=Flatten[check[BuildCutGraphRecords[problem,#,declaration["CutScheme"]],"PhysicalCuts"]&/@graphs,1];
  contributingIDs=AssociationMap[True&,DeleteDuplicates[ObjectPart[#, 1, 1]&/@cuts]];
  graphs=Select[graphs,KeyExistsQ[contributingIDs,ObjectPart[#, 1]]&];
  cuts=graphGenerationCompactCut/@cuts;
  data=Join[<|"ID"->ObjectPart[problem, 1]|>,ObjectPart[problem, 2],<|
    "Measurement"->declaration["Measurement"],"CutStateKinematics"->declaration["CutStateKinematics"],
    "CutScheme"->declaration["CutScheme"],"SpaceDeclarations"->KeyTake[$algebraSpaceDeclarations,
      DeleteDuplicates@Cases[problem,(KeyValuePattern[{"SpaceName"->name_String}]?(RecordQ["AlgebraSpace"])):>name,{0,Infinity}]],
    "ForwardGraphs"->graphs,"CutGraphs"->cuts|>];
  classification=check[graphGenerationClassification[data,OptionValue["BornReference"]],"BornClassification"];
  (Join[data,<|
    "ForwardGraphs"->(graphGenerationCompactForwardGraph/@graphs),
    "Classification"->classification|>])
],graphGenerationTag];
GenerateMatrixElementGraphs[___] := Failure["PhysicalDeclarationAndExplicitGraphBackendRequired",<||>];

(* Retained cuts and their forward topology *)
(* Each stored cut with the data the stage file keeps once per forward graph
   or cut scheme: its forward graph, the CutScheme ID and momentum space,
   and the CombinatorialFactor of its forward graph added to its
   WeightFactors. The graph stage owns this relationship; consumers use it
   as produced. *)
ClearAll[graphGenerationResolveCuts];

graphGenerationResolveCuts[(data_Association?(RecordQ["GraphStage"]))] := Module[
  {byID,scheme},
  byID=AssociationThread[FirstArgument/@data["ForwardGraphs"],data["ForwardGraphs"]];
  scheme=data["CutScheme"];
  Map[Function[cut,Module[{forward},
    forward=Lookup[byID,Key[ObjectPart[cut, 1, 1]]];
    <|"CutID" -> ObjectPart[cut, 1], "Cut" -> Join[ObjectPart[cut, 2],<|
      "ForwardGraph"->forward,
      "CutSchemeID"->ObjectPart[scheme, 1],
      "MomentumSpace"->ObjectPart[scheme, 2, "MomentumSpace"],
      "WeightFactors"->Append[ObjectPart[cut, 2, "WeightFactors"],
        "CombinatorialFactor"->ObjectPart[forward, 2, "CombinatorialFactor"]]
    |>]|>]],data["CutGraphs"]]
];
