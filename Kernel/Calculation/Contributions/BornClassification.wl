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
    And @@ MapThread[contributionDeclarationSameQ, {List @@ a, List @@ b}]
];

contributionParticleContent[particles_List] := Module[{content},
  content = (KeyTake[#[[2]], {"Field", "Mode", "Sector"}] &) /@ particles;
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

contributionWholeCutData[CutGraphIR[id_, data_Association]] := Module[
  {forward = data["ForwardGraph"]},
  <|"CutGraphID" -> id, "Context" -> KeyTake[data, {"CutSchemeID", "MomentumSpace"}],
    "ParticleContent" -> contributionParticleContent[data["CutParticles"]],
    "Structure" -> data["ContributionMetadata"],
    "ConnectedComponentCount" -> forward[[2,"ConnectedComponentCount"]]|>
];

contributionClassifyCuts[cuts_List, bornCuts_List] := Module[
  {born, current, failure, contexts, signatures, particleContents, reference, bornMultiplicity,
   bornLoops, bornComponents, classify},
  If[bornCuts === {}, Return[Failure["ExplicitBornCutReferenceRequired", <||>], Module]];
  born = contributionWholeCutData /@ bornCuts;
  failure = SelectFirst[born, FailureQ, None];
  If[FailureQ[failure], Return[failure, Module]];
  If[! AllTrue[born, #["Structure"]["TotalBranchLoopOrder"] === 0 &&
      #["Structure"]["SubtractionRegion"] === "None" &&
      #["Structure"]["ContributionStatus"] === "Original" &],
    Return[Failure["TreeBornCutReferenceRequired", <||>], Module]];
  particleContents = DeleteDuplicates[Lookup[born, "ParticleContent"]];
  If[Length[particleContents] =!= 1, Return[Failure["AmbiguousBornParticleContent", <||>]]];
  contexts = DeleteDuplicates[Lookup[born, "Context"]];
  signatures = DeleteDuplicates[(Append[Lookup[#["Structure"],
    {"CutParticleMultiplicity", "ForwardGraphLoopOrder", "PerturbativeOrder"}],
    #["ConnectedComponentCount"]] &) /@ born];
  If[Length[contexts] =!= 1 || Length[signatures] =!= 1,
    Return[Failure["AmbiguousBornCutReference", <||>], Module]];
  {bornMultiplicity, bornLoops} = Take[First[signatures], 2];
  bornComponents = Last[First[signatures]];
  current = contributionWholeCutData /@ cuts;
  failure = SelectFirst[current, FailureQ, None];
  If[FailureQ[failure], Return[failure, Module]];
  reference = <|"ParticleContent" -> First[particleContents],
    "CutParticleMultiplicity" -> bornMultiplicity, "ForwardGraphLoopOrder" -> bornLoops,
    "ConnectedComponentCount" -> bornComponents|>;
  classify[record_] := Module[{s = record["Structure"], additional, r, v, order},
    If[record["Context"] =!= First[contexts],
      Return[Failure["BornContributionContextMismatch", <|"CutGraphID" -> record["CutGraphID"]|>], Module]];
    If[s["SubtractionRegion"] =!= "None" || s["ContributionStatus"] =!= "Original",
      Return[Failure["OriginalWholeCutContributionRequired", <|"CutGraphID" -> record["CutGraphID"]|>], Module]];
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
  {data, reference, b, r, classes,currentCuts,bornCuts},
  data = current[[1]]; reference = born[[1]]; b = data["Problem"][[2]]; r = reference["Problem"][[2]];
  If[!contributionDeclarationSameQ[
      KeyTake[data, {"Measurement", "CutStateKinematics", "CutScheme"}],
      KeyTake[reference, {"Measurement", "CutStateKinematics", "CutScheme"}]] ||
      !contributionDeclarationSameQ[
        KeyTake[b, {"Model", "SourceContract"}],
        KeyTake[r, {"Model", "SourceContract"}]] ||
      !contributionDeclarationSameQ[
        KeyDrop[b["CalculationSpecification"][[2]], {"RequestID", "LoopOrder", "PerturbativeOrder"}],
        KeyDrop[r["CalculationSpecification"][[2]], {"RequestID", "LoopOrder", "PerturbativeOrder"}]],
    Return[Failure["BornReferencePhysicalDeclarationMismatch", <||>]]];
  currentCuts=graphGenerationResolveCuts[current];
  bornCuts=graphGenerationResolveCuts[born];
  classes = contributionClassifyCuts[currentCuts,bornCuts];
  If[FailureQ[classes], Return[classes]];
  <|"Born" -> Join[classes["BornReference"], <|
      "DiagramCount" -> Length[reference["ForwardGraphs"]], "CutCount" -> Length[reference["CutGraphs"]]|>],
    "Contributions" -> Map[Join[<|"CutGraphSignature" -> Hash[#["CutGraphID"], "SHA256"]|>,
      KeyTake[#, {"WholeContributionClass", "AdditionalFinalStateMultiplicity",
        "VirtualCorrectionLoopOrder", "CorrectionOrder", "BranchLoopOrders"}]] &, classes["Contributions"]]|>
];
ClassifyCutContributions[___] := Failure["CurrentAndBornGraphResultsRequired", <||>];
