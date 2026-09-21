(* A full on-shell task to a coupled transverse rational/quadratic representation.
   This is an exact scalarization, not an angular integration or final answer.
   The original vector integration variables, domain, poles and witnesses stay. *)
ClearAll[coupledTransverseData, BuildCoupledTransverseRepresentation,
  ValidateCoupledTransverseRepresentationIR];

coupledTransverseData[source : IntegralTaskIR[id_, data_Association]] := Module[
  {validated, integration, records, transverseRecords, vectors, parent, dimensions,
   parameterizations, selected, directions, rules, positions, spaces, metricFactors,
   metric, normalized, mathematics, sourceMeasure, measure, support, witnesses,
   integral, evidence, check},
  validated = ValidateIntegralTaskIR[source];
  If[FailureQ[validated], Return[validated, Module]];
  integration = data["Integration"]; records = integration["Variables"];
  transverseRecords = Select[records, #["Role"] === "Transverse" &];
  If[Length[transverseRecords] < 2 ||
      ! AllTrue[transverseRecords, #["Domain"] === "Full" &] ||
      ! AllTrue[records, MemberQ[{"Plus", "Transverse"}, #["Role"]] &] ||
      integration["DeclaredSubintegrals"] =!= {},
    Return[coupledTransverseFailure["FullCoupledOnShellTransverseTaskRequired"], Module]];
  vectors = Lookup[transverseRecords, "Variable"];
  If[! AllTrue[vectors, MatchQ[#, IRMomentum[_, _IRAlgebraSpace]] &],
    Return[coupledTransverseFailure["CoupledTransverseMomentumVariablesRequired"], Module]];
  parent = First[vectors][[2]];
  dimensions = DeleteDuplicates[Lookup[transverseRecords, "Dimension"]];
  If[Length[dimensions] =!= 1 || ! AllTrue[vectors, SameQ[#[[2]], parent] &] ||
      ! TrueQ[Lookup[algebraSpaceData[parent], "Symmetric", False]],
    Return[coupledTransverseFailure["CommonSymmetricTransverseGeometryRequired"], Module]];
  parameterizations = Lookup[integration, "OnShellParameterization", {}];
  selected = Table[Select[parameterizations,
    Lookup[#, "TransverseVariable", None] === vector &], {vector, vectors}];
  If[! AllTrue[selected, Length[#] === 1 &],
    Return[coupledTransverseFailure["UniqueTransverseParameterizationsRequired"], Module]];
  directions = DeleteDuplicates@Cases[Lookup[First /@ selected, "MomentumRule"],
    m : IRMomentum[_IRLightConeDirection, parent] :> m, Infinity];
  If[Length[directions] =!= 2,
    Return[coupledTransverseFailure["TwoDeclaredLightConeDirectionsRequired"], Module]];
  (* Scope orthogonality to this parent space. Do not rewrite an unrelated
     bilinear product merely because it happens to reuse vector labels. *)
  rules = Flatten[Table[With[{v = vector, d = direction, s = parent}, {
    HoldPattern[IRScalarProduct[s, v, d]] -> IRScalar[0],
    HoldPattern[IRScalarProduct[s, d, v]] -> IRScalar[0]}],
    {vector, vectors}, {direction, directions}]];
  positions = DeleteDuplicates@Cases[data["Expression"],
    p : IRExternalVector[_, _IRAlgebraSpace, _Association] :> p, Infinity];
  positions = Select[positions, Lookup[#[[3]], "GeometricRole", None] === "Position" &];
  If[positions === {} || AnyTrue[positions, FailureQ[ValidateIRExternalVector[#]] &],
    Return[coupledTransverseFailure["DeclaredCoupledFourierPositionRequired"], Module]];
  spaces = DeleteDuplicates[#[[2]] & /@ positions];
  metricFactors = DeleteDuplicates[Lookup[#[[2]], "EuclideanNormFactor", None] & /@ spaces];
  If[Length[metricFactors] =!= 1 ||
      ! MemberQ[{IRScalar[-1], IRScalar[1]}, First[metricFactors]] ||
      ! AllTrue[spaces, Lookup[#[[2]], "ParentSpace", None] === parent &] ||
      ! AllTrue[positions, Lookup[#[[3]], "Domain", None] === Reals &],
    Return[coupledTransverseFailure["DeclaredEuclideanCoupledPositionGeometryRequired"], Module]];
  metric = First[metricFactors];
  normalized = transverseScalarNormalize[data["Expression"], vectors, directions, parent, rules];
  If[FailureQ[normalized], Return[normalized, Module]];
  mathematics = coupledTransverseRationalData[normalized, vectors, parent, metric];
  If[FailureQ[mathematics], Return[mathematics, Module]];
  sourceMeasure = integration["Measure"];
  measure = transverseScalarNormalize[sourceMeasure, vectors, directions, parent, rules];
  If[FailureQ[measure], Return[measure, Module]];
  support = transverseScalarNormalize[#, vectors, directions, parent, rules] & /@
    integration["SupportFactors"];
  check = SelectFirst[support, FailureQ, None];
  If[FailureQ[check], Return[check, Module]];
  witnesses = <|"Measure" -> measure, "MeasureApplication" -> "IncludedInExpression",
    "SupportFactors" -> support, "SupportApplication" -> "IncludedInExpression",
    "SourcePoles" -> data["Poles"], "Regulators" -> data["Regulators"]|>;
  integral = IRDeclaredIntegral[Lookup[records, "Variable"], Lookup[records, "Domain"],
    mathematics["Expression"], <|"VariableDimensions" -> Lookup[records, "Dimension"],
      "Measure" -> measure, "MeasureApplication" -> "IncludedInExpression"|>];
  check = ValidateIRDeclaredIntegral[integral];
  If[FailureQ[check], Return[check, Module]];
  evidence = TransformEvidenceIR[{id, "CoupledTransverseScalarization"}, <|
    "Kind" -> "CoupledTransverseScalarization", "Status" -> "Qualified",
    "SourceRepresentation" -> source, "TargetRepresentation" -> integral,
    "Substitution" -> <|"OrthogonalityRules" -> rules,
      "FourierPhase" -> mathematics["FourierPhase"],
      "GramProducts" -> mathematics["GramProducts"], "EuclideanNormFactor" -> metric,
      "QuadraticForms" -> mathematics["QuadraticForms"],
      "RationalReconstructionResidual" -> mathematics["RationalReconstructionResidual"]|>,
    "Jacobian" -> IRScalar[1],
    "Domain" -> <|"Status" -> "Preserved", "Source" -> records, "Target" -> records|>,
    "Orientation" -> <|"Status" -> "Preserved", "Factor" -> IRScalar[1]|>,
    "BranchConditions" -> Join[mathematics["ReferenceDomainObligations"],
      mathematics["FourierPhase"]["SourceDomainObligations"]],
    "BoundaryTerms" -> <|"Status" -> "NotApplicable",
      "Reason" -> "Only bilinear scalarization and exact rational identities. No vector is integrated, no Gram measure substituted, no pole limit, integration by parts or endpoint discard."|>,
    "Provenance" -> <|"SourceTaskID" -> id,
      "Construction" -> "ExactCoupledTransverseRationalQuadraticRepresentation"|>,
    "Diagnostics" -> {}|>];
  check = ValidateTransformEvidenceIR[evidence];
  If[FailureQ[check], Return[check, Module]];
  <|"SourceTask" -> source, "Integral" -> integral, "Variables" -> records,
    "TransverseVariables" -> vectors, "TransverseDimension" -> First[dimensions],
    "Mathematics" -> KeyDrop[mathematics, "Expression"],
    "TargetWitnesses" -> witnesses, "TransformEvidence" -> evidence,
    "ContributionIdentity" -> data["ContributionIdentity"],
    "CalculationTarget" -> data["CalculationTarget"]|>
];

BuildCoupledTransverseRepresentation[source_IntegralTaskIR] := Module[{data},
  data = coupledTransverseData[source];
  If[FailureQ[data], data,
    CoupledTransverseRepresentationIR[{source[[1]], "CoupledTransverseScalarization"}, data]]
];
BuildCoupledTransverseRepresentation[_] := coupledTransverseFailure["InvalidCoupledTransverseTask"];

ValidateCoupledTransverseRepresentationIR[
  object:CoupledTransverseRepresentationIR[id_,data_Association]
] := Module[
  {required,source,integral,evidence,validated},
  required={
    "SourceTask","Integral","Variables","TransverseVariables",
    "TransverseDimension","Mathematics","TargetWitnesses",
    "TransformEvidence","ContributionIdentity","CalculationTarget"
  };
  If[
    Sort[Keys[data]]=!=Sort[required],
    Return[
      coupledTransverseFailure[
        "InvalidCoupledTransverseRepresentationIRData",
        <|
          "MissingKeys"->Complement[required,Keys[data]],
          "UnknownKeys"->Complement[Keys[data],required]
        |>
      ],
      Module
    ]
  ];

  source=data["SourceTask"];
  If[!MatchQ[source,_IntegralTaskIR],
    Return[
      coupledTransverseFailure[
        "CoupledTransverseSourceTaskRequired"
      ],
      Module
    ]
  ];
  validated=ValidateIntegralTaskIR[source];
  If[FailureQ[validated],Return[validated,Module]];

  integral=data["Integral"];
  validated=ValidateIRDeclaredIntegral[integral];
  If[FailureQ[validated],Return[validated,Module]];

  evidence=data["TransformEvidence"];
  validated=ValidateTransformEvidenceIR[evidence];
  If[FailureQ[validated],Return[validated,Module]];

  If[
    !SameQ[id,{source[[1]],"CoupledTransverseScalarization"}] ||
      !ListQ[data["Variables"]] ||
      !AllTrue[data["Variables"],AssociationQ] ||
      !ListQ[data["TransverseVariables"]] ||
      !AssociationQ[data["Mathematics"]] ||
      !AssociationQ[data["TargetWitnesses"]] ||
      !SameQ[evidence[[2,"SourceRepresentation"]],source] ||
      !SameQ[evidence[[2,"TargetRepresentation"]],integral] ||
      !SameQ[
        data["ContributionIdentity"],
        source[[2,"ContributionIdentity"]]
      ] ||
      !SameQ[
        data["CalculationTarget"],
        source[[2,"CalculationTarget"]]
      ] ||
      !FreeQ[data,_Failure|$Failed|$Aborted],
    Return[
      coupledTransverseFailure[
        "InconsistentCoupledTransverseRepresentationIR"
      ],
      Module
    ]
  ];

  object
];
ValidateCoupledTransverseRepresentationIR[_] :=
  coupledTransverseFailure[
    "InvalidCoupledTransverseRepresentationIR"
  ];
