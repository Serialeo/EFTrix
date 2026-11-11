ClearAll[
  positiveCutMeasure,
  quarkCutRule,
  gluonCutRule,
  feynmanGluonCutRule,
  ghostCutRule
];

(* Each model supplies its positive-energy cut-measure factors explicitly,
   independently of the particle's spin and species. *)
positiveCutMeasure[phaseSpaceFactors_List] := <|
  "PhaseSpaceFactors" -> phaseSpaceFactors,
  "OnShellKernel" -> PositiveEnergyOnShellKernel[CutMomentum,(0)],
  "IntegrationMeasure" -> LorentzMomentumMeasure[
    CutMomentum,LorentzSpace,SpacetimeDimension]
|>;

quarkCutRule[
  ruleID_,
  mode_,
  projection_,
  particleField_,
  antiField_,
  particleSignature_,
  antiSignature_,
  phaseSpaceFactors_List
] := <|"RuleID" -> ruleID, "CutKernel" -> Join[<|
    "Mode" -> mode,
    (* The T operator creates the state; the AntiT operator annihilates it.
       For a quark the T insertion is bar[psi] and the AntiT insertion psi. *)
    "ParticleField" -> particleField,
    "Orientation" -> <|"SourceField" -> antiField, "TargetField" -> particleField|>,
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
    "StateKernel" -> <|"StateSum" -> Inactive[Apply][Times, {
        quarkScalarNumerator[projection][CutMomentum],
        fundamentalDelta[
          <|"ParticleIndex" -> "T", "IndexName" -> 1|>,
          <|"ParticleIndex" -> "AntiT", "IndexName" -> 1|>
        ],
        diracSlash[
          quarkSlashMomentum[projection][CutMomentum],
          <|"ParticleIndex" -> If[ObjectPart[antiSignature, 2, "Variance"] === "Up", "T", "AntiT"], "IndexName" -> 2|>,
          <|"ParticleIndex" -> If[ObjectPart[antiSignature, 2, "Variance"] === "Up", "AntiT", "T"], "IndexName" -> 2|>
        ]
      }]|>
  |>,positiveCutMeasure[phaseSpaceFactors]]|>;

(* Physical polarization completeness for a massless gluon. The reference
   r=(n+nbar)/2 is future timelike with r^2=1; hence k.r>0 on the positive-energy
   massless cut (away from k=0). Internal propagators remain in Feynman gauge.
   Reference changes are model choices, not diagram-dependent gauge switches. *)
ClearAll[physicalGluonProjector];
$physicalPolarizationReference = Inactive[Apply][Times, {
  (1/2), Inactive[Total][{NVector, NBarVector}]
}];
physicalGluonProjector[k_, r_, left_, right_] := <|"Tensor" -> "MasslessPhysicalPolarizationProjector", "Indices" -> {left, right}, "Arguments" -> {k, r}, "Properties" -> <|
    "AlgebraRole" -> "PolarizationProjector",
    "TensorSpace" -> LorentzSpace,
    "ProjectorKind" -> "MasslessPhysical",
    "MomentumArgument" -> 1,
    "ReferenceArgument" -> 2,
    "Symmetric" -> True
  |>|>;

gluonCutRule[
  ruleID_,
  mode_,
  field_,
  phaseSpaceFactors_List,
  reference_ : $physicalPolarizationReference
] := <|"RuleID" -> ruleID, "CutKernel" -> Join[<|
    "Mode" -> mode,
    "ParticleField" -> field,
    "Orientation" -> <|"SourceField" -> field, "TargetField" -> field|>,
    "CutIndexSignature" -> <|
      "T" -> $gluonIndexSignature,
      "AntiT" -> $gluonIndexSignature
    |>,
    "StateVariable" -> {ruleID, "PolarizationState"},
    "StateDomain" -> {"PhysicalPolarizationSum"},
    "PolarizationReference" -> reference,
    "StateKernel" -> <|"StateSum" -> Inactive[Apply][Times, {
        physicalGluonProjector[CutMomentum, reference,
          <|"ParticleIndex" -> "T", "IndexName" -> 1|>, <|"ParticleIndex" -> "AntiT", "IndexName" -> 1|>],
        adjointDelta[
          <|"ParticleIndex" -> "T", "IndexName" -> 2|>,
          <|"ParticleIndex" -> "AntiT", "IndexName" -> 2|>
        ]
      }]|>
  |>,positiveCutMeasure[phaseSpaceFactors]]|>;

(* The Feynman-gauge completeness sum -g of a massless gluon counts its two
   unphysical polarizations as well; the cut ghost and antighost of the same
   momentum cancel them (the BRST quartet), so a scheme using this rule also
   cuts ghosts, and a measurement weighs a ghost as the gluon it replaces.
   The state sums are the numerators of the internal propagators. *)
feynmanGluonCutRule[ruleID_, mode_, field_, phaseSpaceFactors_List] :=
  <|"RuleID" -> ruleID, "CutKernel" -> Join[<|
    "Mode" -> mode,
    "ParticleField" -> field,
    "Orientation" -> <|"SourceField" -> field, "TargetField" -> field|>,
    "CutIndexSignature" -> <|
      "T" -> $gluonIndexSignature,
      "AntiT" -> $gluonIndexSignature
    |>,
    "StateVariable" -> {ruleID, "PolarizationState"},
    "StateDomain" -> {"FeynmanPolarizationSum"},
    "StateKernel" -> <|"StateSum" -> Inactive[Apply][Times, {(-1),
        metric[<|"ParticleIndex" -> "T", "IndexName" -> 1|>, <|"ParticleIndex" -> "AntiT", "IndexName" -> 1|>],
        adjointDelta[
          <|"ParticleIndex" -> "T", "IndexName" -> 2|>,
          <|"ParticleIndex" -> "AntiT", "IndexName" -> 2|>
        ]
      }]|>
  |>,positiveCutMeasure[phaseSpaceFactors]]|>;

(* A cut ghost line is a Grassmann scalar: as for quarks, the T operator
   creates the state and the closed-loop sign follows from the explicit
   Wick order. The state sum is the Wightman function with the AntiT field
   on the left. T[c cbar] = theta c cbar - theta cbar c reproduces the
   propagator i/(k^2+i0) only with <c cbar> = +W and <cbar c> = -W: without a
   slash to absorb it, the antighost ordering carries the sign. *)
ghostCutRule[ruleID_, mode_, particleField_, antiField_, particleSignature_,
    antiSignature_, wightmanSign_, phaseSpaceFactors_List] :=
  <|"RuleID" -> ruleID, "CutKernel" -> Join[<|
    "Mode" -> mode,
    "ParticleField" -> particleField,
    "Orientation" -> <|"SourceField" -> antiField, "TargetField" -> particleField|>,
    "CutIndexSignature" -> <|
      "T" -> antiSignature,
      "AntiT" -> particleSignature
    |>,
    "WickContractionOrder" -> {"AntiT", "T"},
    "StateVariable" -> {ruleID, "GhostState"},
    "StateDomain" -> {"GhostStateSum"},
    "StateKernel" -> <|"StateSum" -> Inactive[Apply][Times, {wightmanSign,
        adjointDelta[
          <|"ParticleIndex" -> "T", "IndexName" -> 1|>,
          <|"ParticleIndex" -> "AntiT", "IndexName" -> 1|>
        ]}]|>
  |>,positiveCutMeasure[phaseSpaceFactors]]|>;

ClearAll[gaugeModeCutRules];
gaugeModeCutRules[mode_Association, phaseSpaceFactors_List] := With[
  {id = mode["Mode"], projection = mode["QuarkProjection"]},
  {
    quarkCutRule[id <> "QuarkCut", id, projection,
      id <> "Quark", id <> "AntiQuark",
      $quarkIndexSignature, $antiQuarkIndexSignature, phaseSpaceFactors],
    quarkCutRule[id <> "AntiQuarkCut", id, projection,
      id <> "AntiQuark", id <> "Quark",
      $antiQuarkIndexSignature, $quarkIndexSignature, phaseSpaceFactors],
    gluonCutRule[id <> "GluonCut", id, id <> "Gluon", phaseSpaceFactors],
    feynmanGluonCutRule[id <> "GluonFeynmanCut", id, id <> "Gluon", phaseSpaceFactors],
    ghostCutRule[id <> "GhostCut", id, id <> "Ghost", id <> "AntiGhost",
      $ghostIndexSignature, $antiGhostIndexSignature, 1, phaseSpaceFactors],
    ghostCutRule[id <> "AntiGhostCut", id, id <> "AntiGhost", id <> "Ghost",
      $antiGhostIndexSignature, $ghostIndexSignature, -1, phaseSpaceFactors]
  }
];

(* The declared cut particles are massless amputated external states. Their
   on-shell self-energies are scaleless in dimensional regularization, so the
   LSZ residue is one and external-leg insertions are not contributions.
   Whether a virtual subgraph attached only to one source point vanishes is a
   property of the source and is declared: it is scaleless for massless
   fields and light-like Wilson lines at a point, but a local source of fixed
   timelike momentum gives it the scale of that momentum. *)
ClearAll[PhysicalCutScheme];
PhysicalCutScheme[id_, ruleIDs_List, vanishingSourceSubgraphs_?BooleanQ] := <|"SchemeID" -> id, "Prescription" -> <|
  "CutRuleIDs" -> ruleIDs,
  "MomentumSpace" -> LorentzSpace,
  "RequireConnectedBranches" -> True,
  "AmputatedCutLegs" -> True,
  "VanishingSourceSubgraphs" -> vanishingSourceSubgraphs
|>|>;

(* Update the physical cut-state projectors from one global declared reference.
   This is a model choice and is independent of process, graph and loop order.
   Internal propagators, cut support, flavors and rapidity factors are unchanged.
   The reference must define a valid polarization basis on the requested cut
   domain; downstream mathematical operations retain that domain obligation. *)
ClearAll[WithCutPolarizationReference];
WithCutPolarizationReference[(KeyValuePattern[{"ModelID" -> id_, "Definition" -> data_Association}]?(RecordQ["Model"])), reference_] := Module[
  {cuts, rebuilt},
  cuts = Lookup[data, "CutRules", None];
  If[! MatchQ[cuts, {(KeyValuePattern[{"RuleID" -> _, "CutKernel" -> _Association}]?(RecordQ["CutRule"])) ...}] ||
      ! FreeQ[reference, _Failure | _Missing | $Failed | $Aborted | Indeterminate | _DirectedInfinity],
    Return[Failure["CutReferenceModelRequired", <||>]]];
  rebuilt = Map[Function[cut, Module[{d = ObjectPart[cut, 2],projectors,kernel},
    If[! KeyExistsQ[d, "PolarizationReference"], cut,
      If[!KeyExistsQ[d,"StateKernel"] ||
          !MatchQ[d["StateKernel"],(KeyValuePattern[{"StateSum" -> _}]?(RecordQ["SummedStateKernel"]))|(KeyValuePattern[{"StateKernel" -> _}]?(RecordQ["StateKernel"]))],
        Return[Failure["IncompleteGluonCutDeclaration", <|"CutID" -> ObjectPart[cut, 1]|>], Module]];
      projectors=Cases[d["StateKernel"],
        tensor_?(Function[value,RecordQ["Tensor"][value] &&
          Lookup[value["Properties"],"AlgebraRole",None]==="PolarizationProjector" &&
          Lookup[value["Properties"],"ProjectorKind",None]==="MasslessPhysical"]):>tensor,{0,Infinity}];
      If[projectors==={} || !AllTrue[projectors,Function[tensor,
          With[{slot=Lookup[ObjectPart[tensor, 4],"ReferenceArgument",None]},
            IntegerQ[slot] && 1<=slot<=Length[ObjectPart[tensor, 3]]]]],
        Return[Failure["IncompleteGluonCutDeclaration",<|"CutID"->ObjectPart[cut, 1]|>],Module]];
      kernel=d["StateKernel"]/.Map[
        #->ReplaceObjectPart[#, {3,ObjectPart[#, 4, "ReferenceArgument"]}->reference]&,projectors];
      <|"RuleID" -> ObjectPart[cut, 1], "CutKernel" -> Join[d,<|"PolarizationReference"->reference,"StateKernel"->kernel|>]|>
    ]]], cuts];
  If[! FreeQ[rebuilt, _Failure], Return[FirstCase[rebuilt, f_Failure :> f, None, Infinity]]];
  <|"ModelID" -> {id, "PhysicalCutReference", reference}, "Definition" -> Join[data, <|"CutRules" -> rebuilt|>]|>
];
WithCutPolarizationReference[___] := Failure["CutReferenceModelRequired", <||>];
