(* Reporting only: Born-relative R/V labels of WHOLE cut contributions.
   They never select an integrator, alter a graph, or discard a contribution.
   The caller supplies current and tree-Born graph results with explicit physical declarations;
   no minimum of the higher-order sample is used as a hidden Born reference. *)
ClearAll[contributionParticleContent, contributionWholeCutData,
  contributionClassifyCuts, ClassifyCutContributions];

contributionParticleContent[particles_List] := Module[{content},
  content = (KeyTake[#[[2]], {"Field", "Mode", "Sector"}] &) /@ particles;
  If[!AllTrue[content, Sort[Keys[#]] === {"Field", "Mode", "Sector"} && FreeQ[#, _Missing] &],
    Failure["CutParticlePhysicalContentRequired", <||>], SortBy[content, ToString[#, InputForm] &]]
];

contributionWholeCutData[CutGraphIR[id_, data_Association]] := Module[
  {required, forward, fd, assignments, marks, vertexIDs, edgeIDs, metadata,
   marking, markingKeys, particles, particleContent, loops, expected, fail, topology},
  fail[tag_] := Failure[tag, <|"CutGraphID" -> id|>];
  required = {"ProblemID", "CutSchemeID", "MomentumSpace", "ForwardGraph",
    "Provenance", "CutParticles", "CutEdgeAssignments", "ContributionMetadata",
    "ForwardGraphLoopOrder", "PerturbativeOrder"};
  If[! ContainsAll[Keys[data], required], Return[fail["IncompleteWholeCutContribution"], Module]];
  metadata = data["ContributionMetadata"];
  If[! contributionMetadataValidQ[metadata],
    Return[fail["InvalidContributionStructureMetadata"], Module]];
  forward = data["ForwardGraph"];
  If[! MatchQ[forward, ForwardGraphIR[_, _Association]] || ! AssociationQ[data["Provenance"]],
    Return[fail["WholeForwardGraphAndCutPartitionRequired"], Module]];
  fd = forward[[2]];
  If[! MatchQ[Lookup[fd, "Vertices", None], {__GraphVertexIR}] ||
      ! MatchQ[Lookup[fd, "Edges", None], {___GraphEdgeIR}],
    Return[fail["WholeForwardGraphAndCutPartitionRequired"], Module]];
  vertexIDs = fd["Vertices"][[All, 1]]; edgeIDs = fd["Edges"][[All, 1]];
  assignments = Lookup[data["Provenance"], "RawVertexBranches", None];
  marks = Lookup[data["Provenance"], "RawCutEdgeMarks", None];
  If[! MatchQ[assignments, {__BranchAssignment}] || ! MatchQ[marks, {___CutEdgeMark}] ||
      ! DuplicateFreeQ[vertexIDs] || ! DuplicateFreeQ[edgeIDs] ||
      ! AllTrue[assignments, MatchQ[#, BranchAssignment[_, "T" | "AntiT"]] &] ||
      Sort[assignments[[All, 1]]] =!= Sort[vertexIDs] ||
      ! DuplicateFreeQ[marks[[All, 1]]] || ! ContainsAll[edgeIDs, marks[[All, 1]]] ||
      ! AllTrue[fd["Edges"], MatchQ[#, GraphEdgeIR[_, _Association]] &&
        ContainsAll[vertexIDs, Lookup[#[[2]], {"Source", "Target"}, None]] &],
    Return[fail["InvalidWholeCutPartition"], Module]];
  (* Each cut branch must be connected. The uncut forward graph may have
     multiple components; its cycle rank is E-V+C, not E-V+1. *)
  If[! TrueQ[cutGraphColoringAdmissibleQ[forward, assignments, True]],
    Return[fail["ConnectedCutBranchesRequiredForRVClassification"], Module]];
  marking = cutGraphCanonicalizeMarking[forward, data["CutSchemeID"], assignments, marks];
  If[! AssociationQ[marking], Return[fail["WholeCutReconstructionFailed"], Module]];
  markingKeys = {"CanonicalContent", "ForwardVertexLabels", "ForwardEdgeLabels",
    "TVertexLabels", "AntiTVertexLabels", "TVirtualEdgeLabels", "AntiTVirtualEdgeLabels",
    "CutEdgeLabels", "TBranchLoopOrder", "AntiTBranchLoopOrder"};
  If[Lookup[data, markingKeys] =!= Lookup[marking, markingKeys] ||
      data["CutEdgeAssignments"] =!= (marking["CutEdgeMarks"] /.
        CutEdgeMark[e_, r_] :> CutEdgeAssignment[e, r]),
    Return[fail["WholeCutReconstructionMismatch"], Module]];
  particles = data["CutParticles"];
  If[! MatchQ[particles, {___CutParticleIR}] ||
      ! AllTrue[particles, MatchQ[#, CutParticleIR[_, _Association]] &] ||
      Sort[(Lookup[#[[2]], "EdgeID", None] &) /@ particles] =!= Sort[marking["CutEdgeLabels"]],
    Return[fail["WholeCutParticleCoverageMismatch"], Module]];
  topology = GraphTopologyData[vertexIDs,
    (Lookup[#[[2]], {"Source", "Target"}] &) /@ fd["Edges"]];
  If[FailureQ[topology], Return[topology, Module]];
  loops = topology["LoopOrder"];
  If[loops + 2 - topology["ConnectedComponentCount"] =!=
      Length[particles] + marking["TBranchLoopOrder"] + marking["AntiTBranchLoopOrder"],
    Return[fail["CutIncidenceRankIdentityMismatch"], Module]];
  If[Lookup[fd, "LoopOrder", None] =!= loops || data["ForwardGraphLoopOrder"] =!= loops ||
      Lookup[fd, "ProblemID", None] =!= data["ProblemID"] ||
      Lookup[fd, "PerturbativeOrder", None] =!= data["PerturbativeOrder"],
    Return[fail["WholeCutOrderOrSourceMismatch"], Module]];
  expected = contributionMetadata[Length[particles], marking["TBranchLoopOrder"],
    marking["AntiTBranchLoopOrder"], loops, data["PerturbativeOrder"],
    metadata["SubtractionRegion"], metadata["ContributionStatus"]];
  If[Lookup[metadata, Keys[expected]] =!= Values[expected],
    Return[fail["WholeCutStructuralCountsMismatch"], Module]];
  particleContent = contributionParticleContent[particles];
  If[FailureQ[particleContent], Return[particleContent]];
  <|"CutGraphID" -> id, "Context" -> KeyTake[data, {"CutSchemeID", "MomentumSpace"}],
    "ParticleContent" -> particleContent,
    "Structure" -> expected, "Topology" -> topology|>
];
contributionWholeCutData[_] := Failure["WholeCutGraphRequiredForRVClassification", <||>];

contributionClassifyCuts[cuts_List, bornCuts_List] := Module[
  {born, current, failure, contexts, signatures, particleContents, reference, bornMultiplicity,
   bornLoops, bornComponents, classify},
  If[bornCuts === {}, Return[Failure["ExplicitBornCutReferenceRequired", <||>], Module]];
  born = contributionWholeCutData /@ bornCuts;
  failure = SelectFirst[born, FailureQ, None];
  If[FailureQ[failure], Return[failure, Module]];
  If[! DuplicateFreeQ[Lookup[born, "CutGraphID"]],
    Return[Failure["DuplicateBornCutReference", <||>], Module]];
  If[! AllTrue[born, #["Structure"]["TotalBranchLoopOrder"] === 0 &&
      #["Structure"]["SubtractionRegion"] === "None" &&
      #["Structure"]["ContributionStatus"] === "Original" &],
    Return[Failure["TreeBornCutReferenceRequired", <||>], Module]];
  particleContents = DeleteDuplicates[Lookup[born, "ParticleContent"]];
  failure = SelectFirst[particleContents, FailureQ, None];
  If[FailureQ[failure], Return[failure]];
  If[Length[particleContents] =!= 1, Return[Failure["AmbiguousBornParticleContent", <||>]]];
  contexts = DeleteDuplicates[Lookup[born, "Context"]];
  signatures = DeleteDuplicates[(Append[Lookup[#["Structure"],
    {"CutParticleMultiplicity", "ForwardGraphLoopOrder", "PerturbativeOrder"}],
    #["Topology"]["ConnectedComponentCount"]] &) /@ born];
  If[Length[contexts] =!= 1 || Length[signatures] =!= 1,
    Return[Failure["AmbiguousBornCutReference", <||>], Module]];
  {bornMultiplicity, bornLoops} = Take[First[signatures], 2];
  bornComponents = Last[First[signatures]];
  current = contributionWholeCutData /@ cuts;
  failure = SelectFirst[current, FailureQ, None];
  If[FailureQ[failure], Return[failure, Module]];
  If[! DuplicateFreeQ[Lookup[current, "CutGraphID"]],
    Return[Failure["DuplicateCutContribution", <||>], Module]];
  reference = <|"ParticleContent" -> First[particleContents],
    "CutParticleMultiplicity" -> bornMultiplicity, "ForwardGraphLoopOrder" -> bornLoops,
    "ConnectedComponentCount" -> bornComponents|>;
  classify[record_] := Module[{s = record["Structure"], r, v, order},
    If[record["Context"] =!= First[contexts],
      Return[Failure["BornContributionContextMismatch", <|"CutGraphID" -> record["CutGraphID"]|>], Module]];
    If[s["SubtractionRegion"] =!= "None" || s["ContributionStatus"] =!= "Original",
      Return[Failure["OriginalWholeCutContributionRequired", <|"CutGraphID" -> record["CutGraphID"]|>], Module]];
    r = s["CutParticleMultiplicity"] - bornMultiplicity;
    v = s["TotalBranchLoopOrder"];
    order = s["ForwardGraphLoopOrder"] - bornLoops -
      record["Topology"]["ConnectedComponentCount"] + bornComponents;
    If[r < 0 || order < 0 || order =!= r + v,
      Return[Failure["BornRelativeContributionOrderMismatch", <|"CutGraphID" -> record["CutGraphID"]|>], Module]];
    <|"CutGraphID" -> record["CutGraphID"], "ClassificationScope" -> "WholeCutContributionRelativeToBorn",
      "WholeContributionClass" -> If[order === 0, "Born", StringRepeat["R", r] <> StringRepeat["V", v]],
      "AdditionalFinalStateMultiplicity" -> r, "VirtualCorrectionLoopOrder" -> v,
      "CorrectionOrder" -> order, "BranchLoopOrders" -> s["BranchLoopOrders"],
      "ContributionMetadata" -> s|>
  ];
  current = classify /@ current;
  failure = SelectFirst[current, FailureQ, None];
  If[FailureQ[failure], failure, <|"BornReference" -> reference, "Contributions" -> current|>]
];

ClassifyCutContributions[current_GraphGenerationResult, born_GraphGenerationResult] := Module[
  {check, data, reference, b, r, classes},
  check = ValidateGraphGenerationResult[current]; If[FailureQ[check], Return[check]];
  check = ValidateGraphGenerationResult[born]; If[FailureQ[check], Return[check]];
  data = current[[1]]; reference = born[[1]]; b = data["Problem"][[2]]; r = reference["Problem"][[2]];
  If[KeyTake[data, {"Measurement", "CutStateKinematics", "CutScheme"}] =!=
      KeyTake[reference, {"Measurement", "CutStateKinematics", "CutScheme"}] ||
      KeyTake[b, {"Model", "SourceContract"}] =!= KeyTake[r, {"Model", "SourceContract"}] ||
      KeyDrop[b["CalculationSpecification"][[2]], {"RequestID", "LoopOrder", "PerturbativeOrder"}] =!=
      KeyDrop[r["CalculationSpecification"][[2]], {"RequestID", "LoopOrder", "PerturbativeOrder"}],
    Return[Failure["BornReferencePhysicalDeclarationMismatch", <||>]]];
  classes = contributionClassifyCuts[data["CutGraphs"], reference["CutGraphs"]];
  If[FailureQ[classes], Return[classes]];
  <|"Born" -> Join[classes["BornReference"], <|
      "DiagramCount" -> Length[reference["ForwardGraphs"]], "CutCount" -> Length[reference["CutGraphs"]]|>],
    "Contributions" -> Map[Join[<|"CutGraphSignature" -> Hash[#["CutGraphID"], "SHA256"]|>,
      KeyTake[#, {"WholeContributionClass", "AdditionalFinalStateMultiplicity",
        "VirtualCorrectionLoopOrder", "CorrectionOrder", "BranchLoopOrders"}]] &, classes["Contributions"]]|>
];
ClassifyCutContributions[___] := Failure["CurrentAndBornGraphResultsRequired", <||>];
