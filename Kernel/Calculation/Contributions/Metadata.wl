(* Structural metadata belongs to the whole cut graph, but is NOT a
   Born-relative R/V classification. A cut particle is not an extra emission. *)
contributionStructureTag[cutMultiplicity_Integer, tLoops_Integer, antiTLoops_Integer] :=
  "CutParticles=" <> ToString[cutMultiplicity] <>
    ";BranchLoops(T=" <> ToString[tLoops] <>
    ",AntiT=" <> ToString[antiTLoops] <> ")";

contributionStructureTags[cutMultiplicity_Integer, tLoops_Integer,
    antiTLoops_Integer] := Join[
  {contributionStructureTag[cutMultiplicity, tLoops, antiTLoops]},
  If[cutMultiplicity > 0, {"HasCutParticles"}, {}],
  If[tLoops + antiTLoops > 0, {"HasBranchLoops"}, {}]
];

contributionMetadata[
  cutMultiplicity_Integer,
  tLoops_Integer,
  antiTLoops_Integer,
  forwardGraphLoopOrder_,
  perturbativeOrder_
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
    "StructureTag" -> contributionStructureTag[cutMultiplicity, tLoops, antiTLoops],
    "Tags" -> contributionStructureTags[cutMultiplicity, tLoops, antiTLoops]
  |>;

contributionMetadataFor[
  CutGraphIR[_, data_Association]
] := data["ContributionMetadata"];

contributionMetadataFor[
  BareIntegrandIR[_, data_Association]
] := data["ContributionMetadata"];

contributionMetadataFor[
  OnShellPhaseSpaceIR[_, data_Association]
] := data["ContributionMetadata"];

contributionMetadataFor[data_Association] := Which[
  KeyExistsQ[data, "ContributionMetadata"], data["ContributionMetadata"],
  KeyExistsQ[data, "BareIntegrand"], contributionMetadataFor[data["BareIntegrand"]],
  KeyExistsQ[data, "Integrand"], contributionMetadataFor[data["Integrand"]],
  True, Missing["NotAvailable"]
];

contributionMetadataFor[_] := Missing["NotAvailable"];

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
