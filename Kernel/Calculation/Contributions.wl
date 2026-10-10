(* Contribution metadata and reporting geometry. Born labels do not select algorithms. *)

(* Contribution metadata *)
(* Structural metadata belongs to the whole cut graph, but is NOT a
   Born-relative R/V classification. A cut particle is not an extra emission. *)
contributionMetadata[
  cutMultiplicity_Integer,
  tLoops_Integer,
  antiTLoops_Integer,
  forwardGraphLoopOrder_,
  perturbativeOrder_
] /; And @@ (NonNegative /@ {cutMultiplicity, tLoops, antiTLoops}) :=
  <|
    "CutParticleMultiplicity" -> cutMultiplicity,
    "TotalBranchLoopOrder" -> tLoops + antiTLoops,
    "BranchLoopOrders" -> <|
      "T" -> tLoops,
      "AntiT" -> antiTLoops
    |>,
    "ForwardGraphLoopOrder" -> forwardGraphLoopOrder,
    "PerturbativeOrder" -> perturbativeOrder
  |>;

(* Recorded graph geometry and particle content *)
(* Vertex and edge geometry of a forward graph and the particle content of a
   cut, as recorded by the graph and assembly stages. Each edge endpoint is
   assigned the leg of its vertex that carries the endpoint's field. *)
ClearAll[cutParticleDescriptors,forwardGraphGeometry];

cutParticleDescriptors[cut_?(RecordQ["CutGraph"])] := contributionParticleContent[ObjectPart[cut, 2, "CutParticles"]];

forwardGraphGeometry[forward_?(RecordQ["ForwardGraph"])] := Module[
  {data=ObjectPart[forward, 2],vertices,endpoints,legPositions=<||>,edges},
  vertices=Map[Function[vertex,
    vertex /. (KeyValuePattern[{"VertexID" -> id_, "Properties" -> vertexData_Association}]?(RecordQ["GraphVertex"])):><|
      "VertexNumber"->id,
      "Kind"->vertexData["Kind"],
      "ContourBranch"->vertexData["ContourBranch"],
      "Fields"->(FirstArgument/@vertexData["Fields"])|>],data["Vertices"]];
  endpoints=Flatten[Map[Function[edge,
    edge /. (KeyValuePattern[{"EdgeID" -> id_, "Properties" -> edgeData_Association}]?(RecordQ["GraphEdge"])):>{
      <|"Key"->{id,"Source"},"Vertex"->edgeData["Source"],"Field"->edgeData["Orientation"]["SourceField"]|>,
      <|"Key"->{id,"Target"},"Vertex"->edgeData["Target"],"Field"->edgeData["Orientation"]["TargetField"]|>}],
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
      "EdgeNumber"->id,"SourceVertex"->edgeData["Source"],"SourceLeg"->legPositions[{id,"Source"}],
      "TargetVertex"->edgeData["Target"],"TargetLeg"->legPositions[{id,"Target"}],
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

contributionWholeCutData[(KeyValuePattern[{"CutID" -> id_, "Selection" -> data_Association}]?(RecordQ["CutGraph"]))] := Module[
  {forward = data["ForwardGraph"]},
  <|"CutGraphID" -> id, "Context" -> KeyTake[data, {"CutSchemeID", "MomentumSpace"}],
    "ParticleContent" -> contributionParticleContent[data["CutParticles"]],
    "Structure" -> data["ContributionMetadata"],
    "ConnectedComponentCount" -> ObjectPart[forward, 2, "ConnectedComponentCount"]|>
];

contributionClassifyCuts[cuts_List, bornCuts_List] := Module[
  {born, current, failure, contexts, signatures, particleContents, reference, bornMultiplicity,
   bornLoops, bornComponents, classify},
  If[bornCuts === {}, Return[Failure["ExplicitBornCutReferenceRequired", <||>], Module]];
  born = contributionWholeCutData /@ bornCuts;
  failure = SelectFirst[born, FailureQ, None];
  If[FailureQ[failure], Return[failure, Module]];
  If[! AllTrue[born, #["Structure"]["TotalBranchLoopOrder"] === 0 &],
    Return[Failure["TreeBornCutReferenceRequired", <||>], Module]];
  particleContents = DeleteDuplicates[Lookup[born, "ParticleContent"]];
  If[Length[particleContents] =!= 1, Return[Failure["AmbiguousBornParticleContent", <||>]]];
  contexts = DeleteDuplicates[Lookup[born, "Context"]];
  signatures = DeleteDuplicates[(Append[Lookup[#["Structure"],
    {"CutParticleMultiplicity", "ForwardGraphLoopOrder", "PerturbativeOrder"}],
    #["ConnectedComponentCount"]] &) /@ born];
  If[Length[contexts] =!= 1 || Length[signatures] =!= 1,
    Return[Failure["AmbiguousBornCutReference", <||>], Module]];
  {bornMultiplicity, bornLoops} = Take[FirstArgument[signatures], 2];
  bornComponents = Last[FirstArgument[signatures]];
  current = contributionWholeCutData /@ cuts;
  failure = SelectFirst[current, FailureQ, None];
  If[FailureQ[failure], Return[failure, Module]];
  reference = <|"ParticleContent" -> FirstArgument[particleContents],
    "CutParticleMultiplicity" -> bornMultiplicity, "ForwardGraphLoopOrder" -> bornLoops,
    "ConnectedComponentCount" -> bornComponents|>;
  classify[record_] := Module[{s = record["Structure"], additional, r, v, order},
    If[record["Context"] =!= FirstArgument[contexts],
      Return[Failure["BornContributionContextMismatch", <|"CutGraphID" -> record["CutGraphID"]|>], Module]];
    additional = contributionParticleMultisetDifference[
      record["ParticleContent"], reference["ParticleContent"]];
    If[MissingQ[additional],
      Return[Failure["BornParticleContentMismatch",
        <|"CutGraphID" -> record["CutGraphID"],
          "BornParticleContent" -> reference["ParticleContent"],
          "CutParticleContent" -> record["ParticleContent"]|>], Module]];
    r = Length[additional];
    v = s["TotalBranchLoopOrder"];
    order = s["ForwardGraphLoopOrder"] - bornLoops -
      record["ConnectedComponentCount"] + bornComponents;
    If[r =!= s["CutParticleMultiplicity"] - bornMultiplicity ||
        order < 0 || order =!= r + v,
      Return[Failure["BornRelativeContributionOrderMismatch", <|"CutGraphID" -> record["CutGraphID"]|>], Module]];
    <|"CutGraphID" -> record["CutGraphID"],
      "WholeContributionClass" -> If[order === 0, "Born", StringRepeat["R", r] <> StringRepeat["V", v]],
      "AdditionalFinalStateMultiplicity" -> r, "VirtualCorrectionLoopOrder" -> v,
      "CorrectionOrder" -> order|>
  ];
  current = classify /@ current;
  failure = SelectFirst[current, FailureQ, None];
  If[FailureQ[failure], failure, <|"BornReference" -> reference, "Contributions" -> current|>]
];

ClassifyCutContributions[current_?(RecordQ["GraphStage"]), born_?(RecordQ["GraphStage"])] := Module[
  {data, reference, b, r, classes,currentCuts,bornCuts},
  data = current; reference = born; b = data; r = reference;
  If[!contributionDeclarationSameQ[
      KeyTake[data, {"Measurement", "CutStateKinematics", "CutScheme"}],
      KeyTake[reference, {"Measurement", "CutStateKinematics", "CutScheme"}]] ||
      !contributionDeclarationSameQ[
        KeyTake[b, {"Model", "SourceContract"}],
        KeyTake[r, {"Model", "SourceContract"}]] ||
      !contributionDeclarationSameQ[
        KeyDrop[ObjectPart[b["CalculationSpecification"], 2], {"RequestID", "LoopOrder", "PerturbativeOrder"}],
        KeyDrop[ObjectPart[r["CalculationSpecification"], 2], {"RequestID", "LoopOrder", "PerturbativeOrder"}]],
    Return[Failure["BornReferencePhysicalDeclarationMismatch", <||>]]];
  currentCuts=graphGenerationResolveCuts[current];
  bornCuts=graphGenerationResolveCuts[born];
  classes = contributionClassifyCuts[currentCuts,bornCuts];
  If[FailureQ[classes], Return[classes]];
  <|"Born" -> Join[KeyTake[classes["BornReference"],
      {"ParticleContent","CutParticleMultiplicity"}],
      <|"DiagramCount" -> Length[reference["ForwardGraphs"]]|>],
    "Contributions" -> Map[Join[<|"CutGraphSignature" -> Hash[#["CutGraphID"], "SHA256"]|>,
      KeyTake[#, {"WholeContributionClass", "AdditionalFinalStateMultiplicity",
        "VirtualCorrectionLoopOrder", "CorrectionOrder"}]] &, classes["Contributions"]]|>
];
ClassifyCutContributions[___] := Failure["CurrentAndBornGraphResultsRequired", <||>];
