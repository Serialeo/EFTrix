(* Reusable detector geometry declaration. No EFT model, source, sector,
   normalization prescription, or perturbative order is selected here. *)
ClearAll[
  detectorGeometryData,
  detectorGeometryScalarParameters,
  detectorGeometryDimensionCheck,
  resolveDetectorGeometry
];

(* Dimension is fixed by the declared geometry; LorentzSpin is a scalar
   parameter carrying its own domain, assumptions and mass dimension.
   Dimension checks and parameter validation belong here, not in Examples. *)
detectorGeometryScalarParameters[data_Association] := Module[{scalars, symbols, spin},
  scalars = {data["Dimension"]};
  spin = ValidateIRScalarParameter[data["LorentzSpin"]];
  If[FailureQ[spin], Return[spin]];
  If[! AllTrue[scalars, MatchQ[#, IRScalar[_]] &],
    Return[Failure["DetectorDimensionlessScalarsRequired", <|
      "Scalars" -> scalars,
      "MessageTemplate" ->
        "Detector Dimension must be an IRScalar expression of mass dimension 0; LorentzSpin must be a scalar-parameter declaration.",
      "MessageParameters" -> {}
    |>]]];
  If[! MatchQ[data["HardScale"], _IRScalarParameter],
    Return[Failure["DetectorHardScaleDeclarationRequired",
      <|
        "HardScale" -> data["HardScale"],
        "MessageTemplate" ->
          "Detector HardScale must be an IRScalarParameter with mass dimension 1.",
        "MessageParameters" -> {}
      |>]]];
  symbols = DeleteDuplicates@Cases[scalars,
    symbol_Symbol /; ! NumericQ[symbol] :> symbol, Infinity];
  Join[{data["HardScale"], spin},
    (IRScalarParameter[{"DetectorDimensionlessScalar", #}, <|
      "Expression" -> IRScalar[#], "Domain" -> Complexes,
      "Assumptions" -> {}, "MassDimension" -> 0|>] &) /@ symbols]
];

detectorGeometryDimensionCheck[
  data_Association,
  environment_Association
] := Module[{checks, failure},
  checks = {
    requireAlgebraMassDimensionResolved[data["Dimension"], 0, environment],
    requireAlgebraMassDimensionResolved[data["LorentzSpin"], 0, environment],
    requireAlgebraMassDimensionResolved[data["HardScale"], 1, environment],
    requireAlgebraMassDimensionResolved[data["LightConeDirection"], 0, environment],
    requireAlgebraMassDimensionResolved[data["Position"], -1, environment]
  };
  failure = SelectFirst[checks, FailureQ, None];
  If[FailureQ[failure], failure, True]
];

resolveDetectorGeometry[data_Association] := Module[
  {required, missing, parameters, expressions, environment, dimensions},
  required = {
    "Dimension",
    "LorentzSpace",
    "TransverseSpace",
    "LightConeDirection",
    "HardScale",
    "LorentzSpin",
    "Position",
    "FourierSign"
  };
  missing = Select[
    required,
    ! KeyExistsQ[data, #] || MissingQ[data[#]] &
  ];
  If[missing =!= {},
    Return[Failure["IncompleteDetectorGeometry", <|
      "MissingKeys" -> missing,
      "MessageTemplate" ->
        "Detector geometry is missing required fields `1`.",
      "MessageParameters" -> {missing}
    |>]]];
  If[! MemberQ[{-1, 1}, data["FourierSign"]],
    Return[Failure[
      "InvalidDetectorFourierSign",
      <|
        "FourierSign" -> data["FourierSign"],
        "MessageTemplate" ->
          "Detector FourierSign is `1`; it must be either -1 or 1.",
        "MessageParameters" -> {data["FourierSign"]}
      |>
    ]]
  ];
  parameters = detectorGeometryScalarParameters[data];
  If[FailureQ[parameters], Return[parameters]];
  If[! MatchQ[data["Position"], _IRExternalVector],
    Return[Failure[
      "DetectorPositionDeclarationRequired",
      <|
        "Position" -> data["Position"],
        "MessageTemplate" ->
          "Detector Position must be an IRExternalVector with mass dimension -1.",
        "MessageParameters" -> {}
      |>
    ]]
  ];
  expressions = Lookup[
    data,
    {"Dimension", "LorentzSpin", "HardScale", "LightConeDirection", "Position"}
  ];
  environment = resolveMassDimensionEnvironment[expressions, parameters];
  If[FailureQ[environment],
    Return[Failure[
      "InvalidDetectorMassDimensions",
      <|
        "Cause" -> environment,
        "MessageTemplate" ->
          "Detector geometry has inconsistent mass dimensions. HardScale must have dimension 1, Position -1, and Dimension, LorentzSpin, and LightConeDirection dimension 0.",
        "MessageParameters" -> {}
      |>
    ]]
  ];
  dimensions = detectorGeometryDimensionCheck[data, environment];
  If[FailureQ[dimensions],
    Return[Failure[
      "InvalidDetectorMassDimensions",
      <|
        "Cause" -> dimensions,
        "MessageTemplate" ->
          "Detector geometry has inconsistent mass dimensions. HardScale must have dimension 1, Position -1, and Dimension, LorentzSpin, and LightConeDirection dimension 0.",
        "MessageParameters" -> {}
      |>
    ]]
  ];
  <|
    "Geometry" -> data,
    "MassDimensionEnvironment" -> environment
  |>
];

detectorGeometryData[data_Association] := Module[{resolved},
  resolved = resolveDetectorGeometry[data];
  If[FailureQ[resolved], resolved, resolved["Geometry"]]
];

DetectorGeometry[data_Association] := detectorGeometryData[data];
DetectorGeometry[input_] := Failure["InvalidDetectorGeometry", <|
  "Input" -> input,
  "MessageTemplate" ->
    "DetectorGeometry expects an Association containing the declared detector geometry fields.",
  "MessageParameters" -> {}
|>];
