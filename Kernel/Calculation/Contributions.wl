(* Cut structure and forward-graph topology. Born labels do not select algorithms. *)

(* Cut structure *)
(* The structure of a whole cut graph: its final-state multiplicity N_X, the
   loop numbers L_T and L_AntiT of its two branches, the virtual loop number
   v = L_T + L_AntiT, the loop number L_F of its forward graph and its
   perturbative order. It is NOT a Born-relative R/V classification; a cut
   particle is not an extra emission. *)
cutStructure[
  finalStateMultiplicity_Integer,
  tLoops_Integer,
  antiTLoops_Integer,
  forwardGraphLoopNumber_,
  perturbativeOrder_
] /; And @@ (NonNegative /@ {finalStateMultiplicity, tLoops, antiTLoops}) :=
  <|
    "FinalStateMultiplicity" -> finalStateMultiplicity,
    "VirtualLoopNumber" -> tLoops + antiTLoops,
    "BranchLoopNumbers" -> <|
      "T" -> tLoops,
      "AntiT" -> antiTLoops
    |>,
    "ForwardGraphLoopNumber" -> forwardGraphLoopNumber,
    "PerturbativeOrder" -> perturbativeOrder
  |>;

(* Forward-graph topology and cut particle content *)
(* The vertices and edges of a forward graph, with the leg of each edge
   endpoint, and the particle content of a cut graph, as the graph and
   assembly stages report them. Each edge endpoint is assigned the leg of its
   vertex that carries the field at that endpoint. *)
ClearAll[cutGraphParticleContent,forwardGraphTopology];

cutGraphParticleContent[cut_?(RecordQ["CutGraph"])] := contributionParticleContent[ObjectPart[cut, 2, "CutParticles"]];

forwardGraphTopology[forward_?(RecordQ["ForwardGraph"])] := Module[
  {data=ObjectPart[forward, 2],vertices,endpoints,legPositions=<||>,edges},
  vertices=Map[Function[vertex,
    vertex /. (KeyValuePattern[{"VertexID" -> id_, "Properties" -> vertexData_Association}]?(RecordQ["GraphVertex"])):><|
      "VertexNumber"->id,
      "Kind"->vertexData["Kind"],
      "Branch"->vertexData["Branch"],
      "Fields"->(FirstArgument/@vertexData["Fields"])|>],data["Vertices"]];
  endpoints=Flatten[Map[Function[edge,
    edge /. (KeyValuePattern[{"EdgeID" -> id_, "Properties" -> edgeData_Association}]?(RecordQ["GraphEdge"])):>{
      <|"Key"->{id,"Tail"},"Vertex"->edgeData["Tail"],"Field"->edgeData["EndpointFields"]["Tail"]|>,
      <|"Key"->{id,"Head"},"Vertex"->edgeData["Head"],"Field"->edgeData["EndpointFields"]["Head"]|>}],
    data["Edges"]],1];
  Scan[Function[vertex,Module[
    {fields=vertex["Fields"],remaining,position},
    remaining=Range[Length[fields]];
    Do[
      position=SelectFirst[remaining,SameQ[ObjectPart[fields, #1],endpoint["Field"]]&,Missing[]];
      AssociateTo[legPositions,endpoint["Key"]->position];
      remaining=DeleteCases[remaining,position,{1},1],
      {endpoint,Select[endpoints,SameQ[#1["Vertex"],vertex["VertexNumber"]]&]}]]],vertices];
  edges=Map[Function[edge,
    edge /. (KeyValuePattern[{"EdgeID" -> id_, "Properties" -> edgeData_Association}]?(RecordQ["GraphEdge"])):><|
      "EdgeNumber"->id,"TailVertex"->edgeData["Tail"],"TailLeg"->legPositions[{id,"Tail"}],
      "HeadVertex"->edgeData["Head"],"HeadLeg"->legPositions[{id,"Head"}],
      "Field"->edgeData["Field"]|>],data["Edges"]];
  <|"Vertices"->vertices,"Edges"->edges|>
];

(* Explicit Born-relative reporting *)
(* Reporting only: Born-relative R/V labels of WHOLE cut contributions.
   They never select an integrator, alter a graph, or discard a contribution.
   The caller supplies current and tree-Born graph results with explicit physical declarations;
   no minimum of the higher-order sample is used as a hidden Born reference. *)
ClearAll[contributionParticleContent, contributionWholeCutData,
  contributionParticleMultisetDifference,
  contributionClassifyCuts, contributionDeclarationSameQ,
  ClassifyCutContributions];

(* WXF can rebuild an Association with complex expression keys into a
   different internal table while preserving every key and value. Compare
   declarations by their contents when SameQ on the container fails. *)
contributionDeclarationSameQ[a_, b_] := Which[
  SameQ[a, b], True,
  AssociationQ[a] && AssociationQ[b],
    SameQ[Keys[a], Keys[b]] &&
      And @@ MapThread[contributionDeclarationSameQ, {Values[a], Values[b]}],
  Head[a] =!= Head[b] || AtomQ[a] || AtomQ[b] || Length[a] =!= Length[b], False,
  True,
    And @@ MapThread[contributionDeclarationSameQ, {ExpressionArguments[a], ExpressionArguments[b]}]
];

contributionParticleContent[particles_List] := Module[{content},
  content = (KeyTake[ObjectPart[#, 2], {"Field", "Mode", "Sector"}] &) /@ particles;
  SortBy[content, ToString[#, InputForm] &]
];

contributionParticleMultisetDifference[current_List, reference_List] := Module[
  {remaining = current, position},
  Do[
    position = FirstPosition[remaining, record_ /; SameQ[record, particle],
      None, {1}, Heads->False];
    If[position === None,
      Return[Missing["ParticlewiseBornCorrespondenceUnavailable"], Module]];
    remaining = Delete[remaining, position],
    {particle, reference}
  ];
  remaining
];

contributionWholeCutData[(KeyValuePattern[{"CutID" -> id_, "Cut" -> data_Association}]?(RecordQ["CutGraph"]))] := Module[
  {forward = data["ForwardGraph"]},
  <|"CutID" -> id,
    "ParticleContent" -> contributionParticleContent[data["CutParticles"]],
    "CutStructure" -> data["CutStructure"],
    "ConnectedComponentCount" -> ObjectPart[forward, 2, "ConnectedComponentCount"]|>
];

contributionClassifyCuts[cuts_List, bornCuts_List] := Module[
  {born, current, failure, signatures, particleContents, reference, bornMultiplicity,
   bornLoops, bornComponents, classify},
  If[bornCuts === {}, Return[Failure["ExplicitBornCutReferenceRequired", <||>], Module]];
  born = contributionWholeCutData /@ bornCuts;
  If[! AllTrue[born, #["CutStructure"]["VirtualLoopNumber"] === 0 &],
    Return[Failure["TreeBornCutReferenceRequired", <||>], Module]];
  particleContents = DeleteDuplicates[Lookup[born, "ParticleContent"]];
  If[Length[particleContents] =!= 1, Return[Failure["AmbiguousBornParticleContent", <||>]]];
  signatures = DeleteDuplicates[(Append[Lookup[#["CutStructure"],
    {"FinalStateMultiplicity", "ForwardGraphLoopNumber", "PerturbativeOrder"}],
    #["ConnectedComponentCount"]] &) /@ born];
  If[Length[signatures] =!= 1,
    Return[Failure["AmbiguousBornCutReference", <||>], Module]];
  {bornMultiplicity, bornLoops} = Take[FirstArgument[signatures], 2];
  bornComponents = Last[FirstArgument[signatures]];
  current = contributionWholeCutData /@ cuts;
  reference = <|"ParticleContent" -> FirstArgument[particleContents],
    "FinalStateMultiplicity" -> bornMultiplicity, "ForwardGraphLoopNumber" -> bornLoops,
    "ConnectedComponentCount" -> bornComponents|>;
  classify[record_] := Module[{additional, r, v, order},
    additional = contributionParticleMultisetDifference[
      record["ParticleContent"], reference["ParticleContent"]];
    If[MissingQ[additional],
      Return[Failure["BornParticleContentMismatch",
        <|"CutID" -> record["CutID"],
          "BornParticleContent" -> reference["ParticleContent"],
          "CutParticleContent" -> record["ParticleContent"]|>], Module]];
    r = Length[additional];
    v = record["CutStructure"]["VirtualLoopNumber"];
    order = record["CutStructure"]["ForwardGraphLoopNumber"] - bornLoops -
      record["ConnectedComponentCount"] + bornComponents;
    If[order =!= r + v,
      Return[Failure["BornRelativeContributionOrderMismatch", <|"CutID" -> record["CutID"]|>], Module]];
    <|"CutID" -> record["CutID"],
      "WholeContributionClass" -> If[order === 0, "Born", StringRepeat["R", r] <> StringRepeat["V", v]],
      "RealEmissionNumber" -> r, "VirtualLoopNumber" -> v, "LoopOrder" -> order|>
  ];
  current = classify /@ current;
  failure = SelectFirst[current, FailureQ, None];
  If[FailureQ[failure], failure, <|"BornReference" -> reference, "Contributions" -> current|>]
];

ClassifyCutContributions[current_?(RecordQ["GraphStage"]), born_?(RecordQ["GraphStage"])] := Module[
  {classes},
  If[!contributionDeclarationSameQ[
      KeyTake[current, {"Measurement", "CutStateKinematics", "CutScheme"}],
      KeyTake[born, {"Measurement", "CutStateKinematics", "CutScheme"}]] ||
      !contributionDeclarationSameQ[
        KeyTake[current, {"Model", "SourceContract"}],
        KeyTake[born, {"Model", "SourceContract"}]] ||
      !contributionDeclarationSameQ[
        KeyDrop[ObjectPart[current["CalculationSpecification"], 2], {"RequestID", "LoopOrder", "PerturbativeOrder"}],
        KeyDrop[ObjectPart[born["CalculationSpecification"], 2], {"RequestID", "LoopOrder", "PerturbativeOrder"}]],
    Return[Failure["BornReferencePhysicalDeclarationMismatch", <||>]]];
  classes = contributionClassifyCuts[graphGenerationResolveCuts[current], graphGenerationResolveCuts[born]];
  If[FailureQ[classes], Return[classes]];
  <|"Born" -> Join[KeyTake[classes["BornReference"],
      {"ParticleContent","FinalStateMultiplicity"}],
      <|"ForwardGraphCount" -> Length[born["ForwardGraphs"]]|>],
    "Contributions" -> classes["Contributions"]|>
];
ClassifyCutContributions[___] := Failure["CurrentAndBornGraphResultsRequired", <||>];
