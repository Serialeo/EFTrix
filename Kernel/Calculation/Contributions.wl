(* Structural metadata belongs to the whole cut graph, but is NOT a
   Born-relative R/V classification. A cut particle is not an extra emission. *)
contributionStructureTag[cutMultiplicity_Integer, tLoops_Integer, antiTLoops_Integer] :=
  "CutParticles=" <> ToString[cutMultiplicity] <>
    ";BranchLoops(T=" <> ToString[tLoops] <>
    ",AntiT=" <> ToString[antiTLoops] <> ")";

contributionStructureTags[cutMultiplicity_Integer, tLoops_Integer,
    antiTLoops_Integer, region_String] := Join[
  {contributionStructureTag[cutMultiplicity, tLoops, antiTLoops]},
  If[cutMultiplicity > 0, {"HasCutParticles"}, {}],
  If[tLoops + antiTLoops > 0, {"HasBranchLoops"}, {}],
  Switch[region, "ZeroBin", {"ZeroBin"}, "Overlap", {"Overlap"}, _, {}]
];

contributionMetadata[
  cutMultiplicity_Integer,
  tLoops_Integer,
  antiTLoops_Integer,
  forwardGraphLoopOrder_,
  perturbativeOrder_,
  region : ("None" | "ZeroBin" | "Overlap") : "None",
  status_String : "Original"
] /; And @@ (NonNegative /@ {cutMultiplicity, tLoops, antiTLoops}) :=
  <|
    "MetadataScope" -> "CutGraphStructure",
    "CutParticleMultiplicity" -> cutMultiplicity,
    "TotalBranchLoopOrder" -> tLoops + antiTLoops,
    "BranchLoopOrders" -> <|
      "T" -> tLoops,
      "AntiT" -> antiTLoops
    |>,
    "ForwardGraphLoopOrder" -> forwardGraphLoopOrder,
    "PerturbativeOrder" -> perturbativeOrder,
    "SubtractionRegion" -> region,
    "ContributionStatus" -> status,
    "StructureTag" -> contributionStructureTag[cutMultiplicity, tLoops, antiTLoops],
    "Tags" -> contributionStructureTags[cutMultiplicity, tLoops, antiTLoops, region]
  |>;

(* Validate the current schema by reconstruction, not by accepting any
   Association. Labels are derived values and may not replace the counts. *)
contributionMetadataValidQ[data_Association] := Module[{counts, branches, expected},
  branches = Lookup[data, "BranchLoopOrders", <||>];
  If[! AssociationQ[branches], Return[False, Module]];
  counts = {Lookup[data, "CutParticleMultiplicity", None],
    Lookup[branches, "T", None], Lookup[branches, "AntiT", None]};
  If[! AllTrue[counts, IntegerQ[#] && # >= 0 &] ||
      ! MemberQ[{"None", "ZeroBin", "Overlap"}, Lookup[data, "SubtractionRegion", None]] ||
      ! StringQ[Lookup[data, "ContributionStatus", None]], Return[False, Module]];
  expected = contributionMetadata[Sequence @@ counts,
    Lookup[data, "ForwardGraphLoopOrder", Missing["NotSpecified"]],
    Lookup[data, "PerturbativeOrder", Missing["NotSpecified"]],
    data["SubtractionRegion"], data["ContributionStatus"]];
  Sort[Keys[data]] === Sort[Keys[expected]] &&
    Lookup[data, Keys[expected]] === Values[expected]
];
contributionMetadataValidQ[_] := False;

contributionMetadataFromCutData[data_Association] := contributionMetadata[
  Length[Lookup[data, "CutParticles", {}]],
  Lookup[data, "TBranchLoopOrder", 0],
  Lookup[data, "AntiTBranchLoopOrder", 0],
  Lookup[data, "ForwardGraphLoopOrder", Missing["NotSpecified"]],
  Lookup[data, "PerturbativeOrder", Missing["NotSpecified"]]
];

contributionMetadataFor[
  CutGraphIR[_, data_Association]
] := Lookup[
  data,
  "ContributionMetadata",
  contributionMetadataFromCutData[data]
];

contributionMetadataFor[
  BareIntegrandIR[_, data_Association]
] := Lookup[data, "ContributionMetadata", Missing["NotAvailable"]];

contributionMetadataFor[
  OnShellPhaseSpaceIR[_, data_Association]
] := Lookup[data, "ContributionMetadata", Missing["NotAvailable"]];

contributionMetadataFor[data_Association] := Which[
  KeyExistsQ[data, "ContributionMetadata"], data["ContributionMetadata"],
  KeyExistsQ[data, "BareIntegrand"], contributionMetadataFor[data["BareIntegrand"]],
  KeyExistsQ[data, "Integrand"], contributionMetadataFor[data["Integrand"]],
  True, Missing["NotAvailable"]
];

contributionMetadataFor[_] := Missing["NotAvailable"];

annotatedContributionMetadata[metadata_Association, region_String] := Module[
  {cutMultiplicity, branches},
  cutMultiplicity = metadata["CutParticleMultiplicity"];
  branches = metadata["BranchLoopOrders"];
  Join[
    metadata,
    <|
      "SubtractionRegion" -> region,
      "ContributionStatus" -> "Annotated",
      "Tags" -> contributionStructureTags[
        cutMultiplicity, branches["T"], branches["AntiT"], region]
    |>
  ]
];

AnnotateContributionRegion::region = "The subtraction region `1` must be \"None\", \"ZeroBin\", or \"Overlap\".";
AnnotateContributionRegion::metadata = "The supplied contribution does not contain structured contribution metadata.";

AnnotateContributionRegion[contribution_, region_String] /;
    ! MemberQ[{"None", "ZeroBin", "Overlap"}, region] := (
  Message[AnnotateContributionRegion::region, region];
  $Failed
);

AnnotateContributionRegion[
  CutGraphIR[id_, data_Association],
  region : ("None" | "ZeroBin" | "Overlap")
] := CutGraphIR[
  id,
  Join[data, <|"ContributionMetadata" -> annotatedContributionMetadata[
    contributionMetadataFor[CutGraphIR[id, data]],
    region
  ]|>]
];

annotateContributionIR[
  head_,
  id_,
  data_Association,
  region : ("None" | "ZeroBin" | "Overlap")
] := Module[{source, metadata},
  source = head[id, data];
  metadata = contributionMetadataFor[source];
  If[! AssociationQ[metadata],
    Message[AnnotateContributionRegion::metadata];
    Return[$Failed]
  ];
  head[id, Join[data, <|"ContributionMetadata" ->
    annotatedContributionMetadata[metadata, region]|>]]
];

AnnotateContributionRegion[
  BareIntegrandIR[id_, data_Association],
  region : ("None" | "ZeroBin" | "Overlap")
] := annotateContributionIR[BareIntegrandIR, id, data, region];

AnnotateContributionRegion[
  OnShellPhaseSpaceIR[id_, data_Association],
  region : ("None" | "ZeroBin" | "Overlap")
] := annotateContributionIR[OnShellPhaseSpaceIR, id, data, region];

AnnotateContributionRegion[
  data_Association,
  region : ("None" | "ZeroBin" | "Overlap")
] := Module[{key, contribution, annotated, metadata},
  key = Which[
    KeyExistsQ[data, "BareIntegrand"], "BareIntegrand",
    KeyExistsQ[data, "Integrand"], "Integrand",
    True, Missing["NotAvailable"]
  ];
  If[MissingQ[key],
    Message[AnnotateContributionRegion::metadata];
    Return[$Failed]
  ];
  contribution = data[key];
  annotated = AnnotateContributionRegion[contribution, region];
  If[annotated === $Failed, Return[$Failed]];
  metadata = contributionMetadataFor[annotated];
  Join[data, <|key -> annotated, "ContributionMetadata" -> metadata|>]
];

AnnotateContributionRegion[_, region : ("None" | "ZeroBin" | "Overlap")] := (
  Message[AnnotateContributionRegion::metadata];
  $Failed
);

contributionValueMatchesQ[value_Association, query_Association] :=
  contributionAssociationMatchesQ[value, query];
contributionValueMatchesQ[value_, query_] := MatchQ[value, query];

contributionAssociationMatchesQ[metadata_Association, query_Association] :=
  And @@ KeyValueMap[
    KeyExistsQ[metadata, #1] && contributionValueMatchesQ[metadata[#1], #2] &,
    query
  ];

contributionSelectorMatchesQ[_, All] := True;
contributionSelectorMatchesQ[metadata_Association, tag_String] :=
  MemberQ[Lookup[metadata, "Tags", {}], tag];
contributionSelectorMatchesQ[metadata_Association, tags : {___String}] :=
  AnyTrue[tags, MemberQ[Lookup[metadata, "Tags", {}], #] &];
contributionSelectorMatchesQ[metadata_Association, query_Association] :=
  contributionAssociationMatchesQ[metadata, query];
contributionSelectorMatchesQ[_, _] := False;

contributionRecordMatchesQ[_, All] := True;
contributionRecordMatchesQ[record_, selector_] := Module[{metadata},
  metadata = contributionMetadataFor[record];
  AssociationQ[metadata] && contributionSelectorMatchesQ[metadata, selector]
];

SelectContributions::selector = "The selector must be All, a tag string, a list of tag strings, or an association query.";

(* R/V strings are whole-contribution labels requiring a Born reference,
   not structural tags. Reject that confusion rather than returning no cuts. *)
contributionPhysicalSelectorQ[selector_] :=
  (AssociationQ[selector] && KeyExistsQ[selector, "WholeContributionClass"]) ||
    AnyTrue[Flatten[{selector}], StringQ[#] &&
      (# === "Born" || StringMatchQ[#, RegularExpression["[RV]+"]]) &];

validContributionSelectorQ[selector_] := MatchQ[
  selector,
  All | _String | {___String} | _Association
];

SelectContributions[records_List, selector_] := If[
  contributionPhysicalSelectorQ[selector],
  Failure["ExplicitBornReferenceRequiredForPhysicalSelection", <||>],
  If[
  validContributionSelectorQ[selector],
  Select[records, contributionRecordMatchesQ[#, selector] &],
  Message[SelectContributions::selector];
  $Failed
]];

SelectContributions[record_, selector_] := If[
  contributionPhysicalSelectorQ[selector],
  Failure["ExplicitBornReferenceRequiredForPhysicalSelection", <||>],
  If[
  validContributionSelectorQ[selector],
  Select[{record}, contributionRecordMatchesQ[#, selector] &],
  Message[SelectContributions::selector];
  $Failed
]];
