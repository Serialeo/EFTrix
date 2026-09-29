ClearAll[
  scetIIQuarkCutRule,
  scetIIGluonCutRule
];

scetIIQuarkCutRule[
  ruleID_,
  mode_,
  particleField_,
  antiField_,
  particleSignature_,
  antiSignature_,
  overlapRegions_List : {},
  phaseSpaceFactors_List : {}
] := CutRule[
  ruleID,
  <|
    "Mode" -> mode,
    "OverlapRegions" -> overlapRegions,
    "PhaseSpaceFactors" -> phaseSpaceFactors,
    (* The T operator creates the state; the AntiT operator annihilates it.
       For a quark the T insertion is bar[psi] and the AntiT insertion psi. *)
    "ParticleField" -> particleField,
    "Orientation" -> CutOrientation[antiField, particleField],
    "CutIndexSignature" -> <|
      "T" -> antiSignature,
      "AntiT" -> particleSignature
    |>,
    (* The positive u-ubar/v-vbar kernels are Wightman contractions with
       AntiT fields to the left of T fields. This is not the ordered virtual
       psi-barpsi propagator convention; Wick signs are computed explicitly. *)
    "WickContractionOrder" -> {"AntiT", "T"},
    "StateVariable" -> {ruleID, "SpinState"},
    "StateDomain" -> {"SpinSummed"},
    "StateKernel" -> SummedStateKernel[
      IRProduct[{
        scetIIQuarkScalarNumerator[mode][IRCutMomentum],
        scetIIFundamentalDelta[
          IRCutIndex["T", 1],
          IRCutIndex["AntiT", 1]
        ],
        scetIIDiracSlash[
          scetIIQuarkSlashMomentum[mode][IRCutMomentum],
          IRCutIndex[If[antiSignature[[2, "Variance"]] === "Up", "T", "AntiT"], 2],
          IRCutIndex[If[antiSignature[[2, "Variance"]] === "Up", "AntiT", "T"], 2]
        ]
      }]
    ],
    "OnShellKernel" -> PositiveEnergyOnShellKernel[
      IRCutMomentum,
      IRScalar[0]
    ],
    "IntegrationMeasure" -> LorentzMomentumMeasure[
      IRCutMomentum,
      SCETIILorentzSpace,
      SCETIIDimension
    ]
  |>
];

(* Physical polarization completeness for a massless gluon. The reference
   r=(n+nbar)/2 is future timelike with r^2=1; hence k.r>0 on the positive-energy
   massless cut (away from k=0). Internal propagators remain in Feynman gauge.
   Reference changes are model choices, not diagram-dependent gauge switches. *)
ClearAll[scetIIPhysicalGluonProjector];
$scetIIPhysicalPolarizationReference = IRProduct[{
  IRScalar[1/2], IRSum[{SCETIINVector, SCETIINBarVector}]
}];
scetIIPhysicalGluonProjector[k_, r_, left_, right_] := IRTensor[
  "MasslessPhysicalPolarizationProjector",
  {left, right},
  {k, r},
  <|
    "AlgebraRole" -> "PolarizationProjector",
    "TensorSpace" -> SCETIILorentzSpace,
    "ProjectorKind" -> "MasslessPhysical",
    "MomentumArgument" -> 1,
    "ReferenceArgument" -> 2,
    "Symmetric" -> True
  |>
];

scetIIGluonCutRule[
  ruleID_,
  mode_,
  field_,
  overlapRegions_List : {},
  phaseSpaceFactors_List : {},
  reference_ : $scetIIPhysicalPolarizationReference
] := CutRule[
  ruleID,
  <|
    "Mode" -> mode,
    "OverlapRegions" -> overlapRegions,
    "PhaseSpaceFactors" -> phaseSpaceFactors,
    "ParticleField" -> field,
    "Orientation" -> CutOrientation[field, field],
    "CutIndexSignature" -> <|
      "T" -> $scetIIGluonIndexSignature,
      "AntiT" -> $scetIIGluonIndexSignature
    |>,
    "StateVariable" -> {ruleID, "PolarizationState"},
    "StateDomain" -> {"PhysicalPolarizationSum"},
    "PolarizationReference" -> reference,
    "StateKernel" -> SummedStateKernel[
      IRProduct[{
        scetIIPhysicalGluonProjector[IRCutMomentum, reference,
          IRCutIndex["T", 1], IRCutIndex["AntiT", 1]],
        scetIIAdjointDelta[
          IRCutIndex["T", 2],
          IRCutIndex["AntiT", 2]
        ]
      }]
    ],
    "OnShellKernel" -> PositiveEnergyOnShellKernel[
      IRCutMomentum,
      IRScalar[0]
    ],
    "IntegrationMeasure" -> LorentzMomentumMeasure[
      IRCutMomentum,
      SCETIILorentzSpace,
      SCETIIDimension
    ]
  |>
];

$scetIICutRules = {
  scetIIQuarkCutRule[
    "SoftQuarkCut",
    "Soft",
    "SoftQuark",
    "SoftAntiQuark",
    $scetIIQuarkIndexSignature,
    $scetIIAntiQuarkIndexSignature
  ],
  scetIIQuarkCutRule[
    "SoftAntiQuarkCut",
    "Soft",
    "SoftAntiQuark",
    "SoftQuark",
    $scetIIAntiQuarkIndexSignature,
    $scetIIQuarkIndexSignature
  ],
  scetIIQuarkCutRule[
    "NCollinearQuarkCut",
    "NCollinear",
    "NCollinearQuark",
    "NCollinearAntiQuark",
    $scetIIQuarkIndexSignature,
    $scetIIAntiQuarkIndexSignature
  ],
  scetIIQuarkCutRule[
    "NCollinearAntiQuarkCut",
    "NCollinear",
    "NCollinearAntiQuark",
    "NCollinearQuark",
    $scetIIAntiQuarkIndexSignature,
    $scetIIQuarkIndexSignature
  ],
  scetIIQuarkCutRule[
    "NBarCollinearQuarkCut",
    "NBarCollinear",
    "NBarCollinearQuark",
    "NBarCollinearAntiQuark",
    $scetIIQuarkIndexSignature,
    $scetIIAntiQuarkIndexSignature
  ],
  scetIIQuarkCutRule[
    "NBarCollinearAntiQuarkCut",
    "NBarCollinear",
    "NBarCollinearAntiQuark",
    "NBarCollinearQuark",
    $scetIIAntiQuarkIndexSignature,
    $scetIIQuarkIndexSignature
  ],
  scetIIGluonCutRule[
    "SoftGluonCut",
    "Soft",
    "SoftGluon",
    {},
    {$scetIIBecherBellCutPhaseSpaceFactor}
  ],
  scetIIGluonCutRule[
    "NCollinearGluonCut",
    "NCollinear",
    "NCollinearGluon",
    {"SCETII.NCollinearToSoft"},
    {$scetIIBecherBellCutPhaseSpaceFactor}
  ],
  scetIIGluonCutRule[
    "NBarCollinearGluonCut",
    "NBarCollinear",
    "NBarCollinearGluon",
    {"SCETII.NBarCollinearToSoft"},
    {$scetIIBecherBellCutPhaseSpaceFactor}
  ]
};

SCETIIReferenceCutRuleIDs = {
  "SoftQuarkCut",
  "SoftAntiQuarkCut",
  "NCollinearQuarkCut",
  "NCollinearAntiQuarkCut",
  "NBarCollinearQuarkCut",
  "NBarCollinearAntiQuarkCut",
  "SoftGluonCut",
  "NCollinearGluonCut",
  "NBarCollinearGluonCut"
};

(* SCET-II cut particles are massless amputated external states. Their
   on-shell self-energies are scaleless in dimensional regularization, so the
   LSZ residue is one and external-leg insertions are not contributions.  A
   virtual subgraph attached only to one source point carries no external
   scale (massless fields, light-like Wilson lines) and likewise vanishes. *)
ClearAll[SCETIICutScheme];
SCETIICutScheme[id_, ruleIDs_List] := CutScheme[id, <|
  "CutRuleIDs" -> ruleIDs,
  "MomentumSpace" -> SCETIILorentzSpace,
  "RequireConnectedBranches" -> True,
  "AmputatedCutLegs" -> True,
  "VanishingSourceSubgraphs" -> True
|>];

SCETIIReferenceCutScheme = SCETIICutScheme[
  "SCETIIReferencePhysicalCuts",
  SCETIIReferenceCutRuleIDs
];

(* Rebuild the physical cut-state kernels from one global declared reference.
   This is a model choice and is independent of process, graph and loop order.
   Internal propagators, cut support, flavors and rapidity factors are unchanged.
   The reference must define a valid polarization basis on the requested cut
   domain; downstream mathematical operations retain that domain obligation. *)
ClearAll[SCETIIWithCutPolarizationReference];
SCETIIWithCutPolarizationReference[EFTModel[id_, data_Association], reference_] := Module[
  {cuts, rebuilt},
  cuts = Lookup[data, "CutRules", None];
  If[! MatchQ[cuts, {CutRule[_, _Association] ...}] ||
      ! FreeQ[reference, _Failure | _Missing | $Failed | Indeterminate],
    Return[Failure["SCETIICutReferenceModelRequired", <||>]]];
  rebuilt = Map[Function[cut, Module[{d = cut[[2]]},
    If[! KeyExistsQ[d, "PolarizationReference"], cut,
      If[! ContainsAll[Keys[d], {"Mode", "ParticleField", "OverlapRegions", "PhaseSpaceFactors"}],
        Return[Failure["IncompleteSCETIIGluonCutDeclaration", <|"CutID" -> cut[[1]]|>], Module]];
      scetIIGluonCutRule[cut[[1]], d["Mode"], d["ParticleField"],
        d["OverlapRegions"], d["PhaseSpaceFactors"], reference]
    ]]], cuts];
  If[! FreeQ[rebuilt, _Failure], Return[FirstCase[rebuilt, f_Failure :> f, None, Infinity]]];
  EFTModel[{id, "PhysicalCutReference", reference}, Join[data, <|"CutRules" -> rebuilt|>]]
];
SCETIIWithCutPolarizationReference[___] := Failure["SCETIICutReferenceModelRequired", <||>];

(* The source geometry will supply the exponential character. This explicit
   model operation removes only the reference analytic prescription, never
   arbitrary measurement/support factors or an unknown active prescription. *)
ClearAll[SCETIIWithExponentialRapidity];
SCETIIWithExponentialRapidity[EFTModel[id_,data_Association]] := Module[
  {cuts,binding,prescription,remaining},
  cuts=Lookup[data,"CutRules",None];
  binding=Lookup[data,"DefaultRapidityRegulatorBinding",None];
  prescription=SCETIIBecherBellAnalyticPrescription[[1]];
  If[!MatchQ[cuts,{CutRule[_,_Association]...}] ||
      (binding=!=None && !MatchQ[binding,
        RapidityRegulatorBinding[_,KeyValuePattern["PrescriptionID"->prescription]]]),
    Return[Failure["ExplicitReferenceRapidityModelRequired",<||>]]];
  cuts=Map[Function[cut,CutRule[cut[[1]],Join[cut[[2]],
    <|"PhaseSpaceFactors"->DeleteCases[Lookup[cut[[2]],"PhaseSpaceFactors",{}],
      IRCutPhaseSpaceFactor[prescription,_]]|>]]],cuts];
  remaining=Cases[cuts,_IRCutPhaseSpaceFactor,Infinity];
  If[remaining=!={},Return[Failure["UnknownCutRapidityFactorsRemain",<|"Factors"->remaining|>]]];
  EFTModel[{id,"ExponentialSourceGeometry"},Join[data,
    <|"CutRules"->cuts,"DefaultRapidityRegulatorBinding"->None|>]]
];
SCETIIWithExponentialRapidity[___] := Failure["ExplicitReferenceRapidityModelRequired",<||>];
