(* Reporting only: Born-relative R/V labels of WHOLE cut contributions.
   They never select an integrator, alter a graph, or discard a contribution.
   The caller supplies the tree-Born cuts of the same declared physical channel;
   no minimum of the higher-order sample is used as a hidden Born reference. *)
ClearAll[contributionWholeCutData, ClassifyCutContributions];

contributionWholeCutData[CutGraphIR[id_, data_Association]] := Module[
  {required, forward, fd, assignments, marks, vertexIDs, edgeIDs, metadata,
   marking, markingKeys, particles, loops, expected, fail},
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
      ! MatchQ[Lookup[fd, "Edges", None], {__GraphEdgeIR}],
    Return[fail["WholeForwardGraphAndCutPartitionRequired"], Module]];
  vertexIDs = fd["Vertices"][[All, 1]]; edgeIDs = fd["Edges"][[All, 1]];
  assignments = Lookup[data["Provenance"], "RawVertexBranches", None];
  marks = Lookup[data["Provenance"], "RawCutEdgeMarks", None];
  If[! MatchQ[assignments, {__BranchAssignment}] || ! MatchQ[marks, {__CutEdgeMark}] ||
      ! DuplicateFreeQ[vertexIDs] || ! DuplicateFreeQ[edgeIDs] ||
      ! AllTrue[assignments, MatchQ[#, BranchAssignment[_, "T" | "AntiT"]] &] ||
      Sort[assignments[[All, 1]]] =!= Sort[vertexIDs] ||
      ! DuplicateFreeQ[marks[[All, 1]]] || ! ContainsAll[edgeIDs, marks[[All, 1]]] ||
      ! AllTrue[fd["Edges"], MatchQ[#, GraphEdgeIR[_, _Association]] &&
        ContainsAll[vertexIDs, Lookup[#[[2]], {"Source", "Target"}, None]] &],
    Return[fail["InvalidWholeCutPartition"], Module]];
  (* E-V+1 is used only for two connected branches. Disconnected sectors or
     loop-induced Born processes require a separately specified convention. *)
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
  If[! MatchQ[particles, {__CutParticleIR}] ||
      ! AllTrue[particles, MatchQ[#, CutParticleIR[_, _Association]] &] ||
      Sort[Lookup[particles[[All, 2]], "EdgeID", None]] =!= Sort[marking["CutEdgeLabels"]],
    Return[fail["WholeCutParticleCoverageMismatch"], Module]];
  loops = Length[edgeIDs] - Length[vertexIDs] + 1;
  If[Lookup[fd, "LoopOrder", None] =!= loops || data["ForwardGraphLoopOrder"] =!= loops ||
      Lookup[fd, "ProblemID", None] =!= data["ProblemID"] ||
      Lookup[fd, "PerturbativeOrder", None] =!= data["PerturbativeOrder"],
    Return[fail["WholeCutOrderOrSourceMismatch"], Module]];
  expected = contributionMetadata[Length[particles], marking["TBranchLoopOrder"],
    marking["AntiTBranchLoopOrder"], loops, data["PerturbativeOrder"],
    metadata["SubtractionRegion"], metadata["ContributionStatus"]];
  If[Lookup[metadata, Keys[expected]] =!= Values[expected],
    Return[fail["WholeCutStructuralCountsMismatch"], Module]];
  <|"CutGraphID" -> id, "Context" -> KeyTake[data, {"ProblemID", "CutSchemeID", "MomentumSpace"}],
    "Structure" -> expected|>
];
contributionWholeCutData[_] := Failure["WholeCutGraphRequiredForRVClassification", <||>];

ClassifyCutContributions[cuts_List, bornCuts_List] := Module[
  {born, current, failure, contexts, signatures, reference, bornMultiplicity,
   bornLoops, classify},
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
  contexts = DeleteDuplicates[Lookup[born, "Context"]];
  signatures = DeleteDuplicates[(Lookup[#["Structure"],
    {"CutParticleMultiplicity", "ForwardGraphLoopOrder", "PerturbativeOrder"}] &) /@ born];
  If[Length[contexts] =!= 1 || Length[signatures] =!= 1,
    Return[Failure["AmbiguousBornCutReference", <||>], Module]];
  {bornMultiplicity, bornLoops} = Take[First[signatures], 2];
  current = contributionWholeCutData /@ cuts;
  failure = SelectFirst[current, FailureQ, None];
  If[FailureQ[failure], Return[failure, Module]];
  If[! DuplicateFreeQ[Lookup[current, "CutGraphID"]],
    Return[Failure["DuplicateCutContribution", <||>], Module]];
  reference = <|"CutGraphIDs" -> Lookup[born, "CutGraphID"],
    "CutParticleMultiplicity" -> bornMultiplicity, "ForwardGraphLoopOrder" -> bornLoops,
    "Context" -> First[contexts]|>;
  classify[record_] := Module[{s = record["Structure"], r, v, order},
    If[record["Context"] =!= First[contexts],
      Return[Failure["BornContributionContextMismatch", <|"CutGraphID" -> record["CutGraphID"]|>], Module]];
    If[s["SubtractionRegion"] =!= "None" || s["ContributionStatus"] =!= "Original",
      Return[Failure["OriginalWholeCutContributionRequired", <|"CutGraphID" -> record["CutGraphID"]|>], Module]];
    r = s["CutParticleMultiplicity"] - bornMultiplicity;
    v = s["TotalBranchLoopOrder"];
    order = s["ForwardGraphLoopOrder"] - bornLoops;
    If[r < 0 || order < 0 || order =!= r + v,
      Return[Failure["BornRelativeContributionOrderMismatch", <|"CutGraphID" -> record["CutGraphID"]|>], Module]];
    <|"CutGraphID" -> record["CutGraphID"], "ClassificationScope" -> "WholeCutContributionRelativeToBorn",
      "WholeContributionClass" -> If[order === 0, "Born", StringRepeat["R", r] <> StringRepeat["V", v]],
      "AdditionalFinalStateMultiplicity" -> r, "VirtualCorrectionLoopOrder" -> v,
      "CorrectionOrder" -> order, "BranchLoopOrders" -> s["BranchLoopOrders"],
      "BornReference" -> reference, "ContributionMetadata" -> s|>
  ];
  current = classify /@ current;
  failure = SelectFirst[current, FailureQ, None];
  If[FailureQ[failure], failure, current]
];
ClassifyCutContributions[___] := Failure["WholeCutListAndExplicitBornCutListRequired", <||>];
