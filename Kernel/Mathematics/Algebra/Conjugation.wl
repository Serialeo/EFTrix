(* Antilinear involution on algebra IR.  Physics supplies the map; this file
   never infers field reality, a representation, a path or a pole convention.
   Tensor entries may be a target ID or an association with TensorID,
   IndexPermutation, ArgumentPermutation and ReverseListArguments. Permutations
   act after recursive conjugation. Missing declarations fail explicitly.
   Momentum maps contain MomentumMapping -> "Identity" or an association
   of exact, explicitly declared momentum images. *)

ClearAll[
  ConjugateAlgebraIR, conjugationFail, conjugationLookup, conjugationScalar,
  conjugationBranchSafeBaseQ,
  conjugationMomentum, conjugationMetadata, conjugationMetadataValue,
  conjugationTensor, conjugationPermutation, conjugationIR,
  conjugationValidateMap
];

conjugationFail[tag_, data_Association] :=
  Throw[Failure[tag, data], conjugationFailureTag];

conjugationLookup[data_Association, category_String, key_] := Module[{table},
  table = Lookup[data, category, Missing["UndeclaredMap"]];
  If[! AssociationQ[table] || ! KeyExistsQ[table, key],
    conjugationFail["UndeclaredConjugationImage",
      <|"Category" -> category, "Object" -> key|>]
  ];
  table[key]
];

conjugationValidateMap[data_Association] := Module[{categories, missing},
  categories = {"Scalars", "AlgebraSpaces", "IndexSpaces", "Variances",
    "Orientations", "Fields", "Representations", "PolePrescriptions", "Tensors"};
  missing = Select[categories, ! AssociationQ[Lookup[data, #, None]] &];
  If[missing =!= {}, conjugationFail["InvalidConjugationMap",
    <|"InvalidCategories" -> missing|>]];
  If[! MatchQ[Lookup[data, "MomentumMap", None],
      (KeyValuePattern[{"MomentumMapping" -> "Identity"}]?(RecordQ["MomentumMap"])) | (KeyValuePattern[{"MomentumMapping" -> _Association}]?(RecordQ["MomentumMap"]))],
    conjugationFail["InvalidConjugationMomentumMap",
      <|"MomentumMap" -> Lookup[data, "MomentumMap", None]|>]
  ];
  True
];

(* An explicit scalar image is already conjugated; do not conjugate it again.
   Undeclared scalar symbols remain Conjugate[s], never silently real. *)
conjugationBranchSafeBaseQ[base_] := NumberQ[base] &&
  (TrueQ[Im[base] != 0] || TrueQ[Re[base] > 0]);

conjugationScalar[value_, data_Association] := Module[{table = data["Scalars"]},
  Which[
    KeyExistsQ[table, value], table[value],
    NumberQ[value], Conjugate[value],
    Head[value] === Conjugate, FirstArgument[value],
    Head[value] === Power,
      If[! IntegerQ[ObjectPart[value, 2]] && ! conjugationBranchSafeBaseQ[ObjectPart[value, 1]],
        conjugationFail["BranchSensitiveScalarPowerConjugation",
          <|"Power" -> HoldForm[value]|>]];
      Map[conjugationScalar[#, data] &, value],
    MemberQ[{Plus, Times}, Head[value]],
      Map[conjugationScalar[#, data] &, value],
    True, Conjugate[value]
  ]
];

conjugationMomentum[momentum_, data_Association] := Module[{map, image},
  map = data["MomentumMap"];
  image = If[map === <|"MomentumMapping" -> "Identity"|>, momentum,
    If[! KeyExistsQ[ObjectPart[map, 1], momentum],
      conjugationFail["UndeclaredMomentumConjugation",
        <|"Momentum" -> momentum|>]];
    ObjectPart[map, 1][momentum]
  ];
  image /. (KeyValuePattern[{"VectorLabel" -> label_, "VectorSpace" -> space_?(RecordQ["AlgebraSpace"])}]?(RecordQ["Momentum"])) :>
    <|"VectorLabel" -> label, "VectorSpace" -> conjugationLookup[data, "AlgebraSpaces", space]|>
];

(* Association keys describe semantics. IDs, ordering labels and backend maps
   are not mathematical coefficients and are not subject to complex conjugation. *)
conjugationMetadataValue[key_, value_, data_Association] := Which[
  MemberQ[{"Domain","MassDimension"},key],value,
  MemberQ[{"Field", "ConjugateField"}, key],
    conjugationLookup[data, "Fields", value],
  key === "Representation", conjugationLookup[data, "Representations", value],
  MemberQ[{"Space", "TensorSpace", "DiracSpace", "VectorSpace",
      "RepresentationSpace", "AdjointSpace", "MomentumSpace", "AlgebraSpace"}, key],
    conjugationLookup[data, "AlgebraSpaces", value],
  key === "Variance", conjugationLookup[data, "Variances", value],
  key === "Orientation", conjugationLookup[data, "Orientations", value],
  MemberQ[{"Definition", "Expression", "Kernel", "Indices", "IndexBindings",
      "OpenIndices", "Slots", "RaySlots", "PolePrescription", "Momentum"}, key],
    conjugationIR[value, data],
  MatchQ[value, (_?(RecordQ["Index"])) | (_?(RecordQ["IndexBinding"])) | (_?(RecordQ["AlgebraSpace"])) | (_?(RecordQ["Momentum"])) |
      (_?(RecordQ["ExternalVector"])) | (_?(RecordQ["Scalar"])) | (_?(RecordQ["PolePrescription"]))],
    conjugationIR[value, data],
  AssociationQ[value], conjugationMetadata[value, data],
  True, value
];

conjugationMetadata[metadata_Association, data_Association] := Association@
  KeyValueMap[#1 -> conjugationMetadataValue[#1, #2, data] &, metadata];

conjugationPermutation[values_List, permutation_, field_String, tensorID_] := (
  If[! ListQ[permutation] || Sort[permutation] =!= Range[Length[values]],
    conjugationFail["InvalidTensorConjugationPermutation",
      <|"TensorID" -> tensorID, "Field" -> field,
        "Permutation" -> permutation, "Length" -> Length[values]|>]
  ];
  ObjectPart[values, permutation]
);

conjugationTensor[
  (KeyValuePattern[{"Tensor" -> id_, "Indices" -> indices_List, "Arguments" -> arguments_List, "Properties" -> properties_Association}]?(RecordQ["Tensor"])),
  data_Association
] := Module[{entry, specification, target, newIndices, newArguments, reversed},
  entry = conjugationLookup[data, "Tensors", id];
  specification = If[AssociationQ[entry], entry, <|"TensorID" -> entry|>];
  target = Lookup[specification, "TensorID", Missing["TensorID"]];
  If[MissingQ[target], conjugationFail["InvalidTensorConjugation",
    <|"TensorID" -> id, "Specification" -> specification|>]];
  newIndices = conjugationIR[indices, data];
  newArguments = conjugationIR[arguments, data];
  newIndices = conjugationPermutation[newIndices,
    Lookup[specification, "IndexPermutation", Range[Length[indices]]],
    "IndexPermutation", id];
  newArguments = conjugationPermutation[newArguments,
    Lookup[specification, "ArgumentPermutation", Range[Length[arguments]]],
    "ArgumentPermutation", id];
  reversed = Lookup[specification, "ReverseListArguments", {}];
  If[! ListQ[reversed] || ! DuplicateFreeQ[reversed] ||
      ! AllTrue[reversed, IntegerQ[#] && 1 <= # <= Length[newArguments] &&
        ListQ[ObjectPart[newArguments, #]] &],
    conjugationFail["InvalidTensorConjugationListReversal",
      <|"TensorID" -> id, "Positions" -> reversed|>]];
  Do[ObjectPart[newArguments, position] = Reverse[ObjectPart[newArguments, position]],
    {position, reversed}];
  <|"Tensor" -> target, "Indices" -> newIndices, "Arguments" -> newArguments, "Properties" -> conjugationMetadata[properties, data]|>
];

conjugationIR[(value_?ordinaryCoefficientQ), data_Association] :=
  (conjugationScalar[value, data]);
conjugationIR[space_?(RecordQ["AlgebraSpace"]), data_Association] :=
  conjugationLookup[data, "AlgebraSpaces", space];
conjugationIR[(KeyValuePattern[{"IndexLabel" -> id_, "IndexSpace" -> space_, "Variance" -> variance_, "Scope" -> owner_}]?(RecordQ["Index"])), data_Association] :=
  <|"IndexLabel" -> id, "IndexSpace" -> conjugationLookup[data, "IndexSpaces", space], "Variance" -> conjugationLookup[data, "Variances", variance], "Scope" -> owner|>;
conjugationIR[(KeyValuePattern[{"BoundarySign" -> sign_}]?(RecordQ["PolePrescription"])), data_Association] :=
  <|"BoundarySign" -> conjugationLookup[data, "PolePrescriptions", sign]|>;
conjugationIR[momentum_?(RecordQ["Momentum"]), data_Association] :=
  conjugationMomentum[momentum, data];
conjugationIR[momentum_?(RecordQ["RayMomentum"]), data_Association] := Module[{sign, image},
  (* A model may conjugate all-incoming Fourier-space rules. Their formal ray
     variables reverse under conjugation; already routed real momenta do not.
     This distinction is explicit in the map, never inferred from a field. *)
  sign = Lookup[data, "RayMomentumSign", 1];
  If[! MemberQ[{-1, 1}, sign],
    conjugationFail["InvalidRayMomentumConjugationSign", <|"Sign" -> sign|>]];
  image = conjugationMomentum[momentum, data];
  If[sign === 1, image, Inactive[Apply][Times, {(-1), image}]]
];
conjugationIR[(KeyValuePattern[{"ExternalVector" -> id_, "VectorSpace" -> space_, "Declaration" -> properties_Association}]?(RecordQ["ExternalVector"])), data_Association] :=
  With[{vector=<|"ExternalVector" -> id, "VectorSpace" -> conjugationLookup[data, "AlgebraSpaces", space],
      "Declaration" -> conjugationMetadata[properties, data]|>},
    If[Lookup[properties,"Domain",Reals]===Reals,vector,Inactive[Conjugate][vector]]];
conjugationIR[(KeyValuePattern[{"Field" -> id_}]?(RecordQ["FieldReference"])), data_Association] :=
  <|"Field" -> conjugationLookup[data, "Fields", id]|>;
conjugationIR[(KeyValuePattern[{"Representation" -> id_}]?(RecordQ["Representation"])), data_Association] :=
  <|"Representation" -> conjugationLookup[data, "Representations", id]|>;
conjugationIR[Inactive[Total][terms_List], data_Association] :=
  canonicalizeIR[Inactive[Total][conjugationIR[#, data] & /@ terms]];
conjugationIR[Inactive[Apply][Times, factors_List], data_Association] :=
  canonicalizeIR[Inactive[Apply][Times, conjugationIR[#, data] & /@ factors]];
conjugationIR[(KeyValuePattern[{"AlgebraSpace" -> space_, "OrderedFactors" -> factors_List}]?(RecordQ["NCProduct"])), data_Association] :=
  <|"AlgebraSpace" -> conjugationLookup[data, "AlgebraSpaces", space], "OrderedFactors" -> Reverse[conjugationIR[#, data] & /@ factors]|>;
conjugationIR[(KeyValuePattern[{"TraceSpace" -> space_, "Trace" -> expression_}]?(RecordQ["Trace"])), data_Association] :=
  <|"TraceSpace" -> conjugationLookup[data, "AlgebraSpaces", space], "Trace" -> conjugationIR[expression, data]|>;
conjugationIR[
  (KeyValuePattern[{"MatrixSpace" -> space_, "Indices" -> indices_List, "Matrix" -> expression_}]?(RecordQ["MatrixElement"])),
  data_Association
] := Module[{mappedIndices},
  If[Length[indices] =!= 2,
    conjugationFail[
      "InvalidAlgebraMatrixElement",
      <|"Space" -> space, "Indices" -> indices|>
    ]
  ];
  mappedIndices = conjugationIR[indices, data];
  <|"MatrixSpace" -> conjugationLookup[data, "AlgebraSpaces", space], "Indices" -> Reverse[mappedIndices], "Matrix" -> conjugationIR[expression, data]|>
];
conjugationIR[Inactive[Power][base_, exponent_], data_Association] := Module[
  {value = Replace[exponent, (n_?ordinaryCoefficientQ) :> n]},
  If[! IntegerQ[value] &&
      ! MatchQ[base, ((n_ /; conjugationBranchSafeBaseQ[n])?ordinaryCoefficientQ)],
    conjugationFail["BranchSensitiveIRPowerConjugation",
      <|"Base" -> HoldForm[base], "Exponent" -> HoldForm[exponent]|>]];
  Inactive[Power][conjugationIR[base, data], If[MatchQ[exponent, (_?(RecordQ["Scalar"]))], conjugationIR[exponent, data],
      conjugationScalar[exponent, data]]]
];
conjugationIR[Inactive[Log][argument_], data_Association] := (
  If[! MatchQ[argument, ((n_ /; conjugationBranchSafeBaseQ[n])?ordinaryCoefficientQ)],
    conjugationFail["BranchSensitiveIRLogConjugation",
      <|"Argument" -> HoldForm[argument]|>]];
  Inactive[Log][conjugationIR[argument, data]]
);
(* Reflection across a Bessel cut is not evaluation on its principal upper
   bank. Keep the exact conjugate there (and when the argument's bank is
   symbolic), after applying the declared images to its scalar arguments. *)
ClearAll[conjugationBessel];
conjugationBessel[function_,order_,argument_,data_Association] := Module[
  {n=conjugationIR[order,data],z=conjugationIR[argument,data]},
  If[(function===BesselJ && IntegerQ[order]) || conjugationBranchSafeBaseQ[argument],
    Inactive[function][n,z],
    canonicalizeIR[Inactive[Conjugate][Inactive[function][Inactive[Conjugate][n],Inactive[Conjugate][z]]]]]
];
conjugationIR[Inactive[BesselJ][n_,z_],data_Association] := conjugationBessel[BesselJ,n,z,data];
conjugationIR[Inactive[BesselK][n_,z_],data_Association] := conjugationBessel[BesselK,n,z,data];
conjugationIR[Inactive[Conjugate][argument_],data_Association] :=
  canonicalizeIR[Inactive[Conjugate][conjugationIR[argument,data]]];
conjugationIR[tensor_?(RecordQ["Tensor"]), data_Association] := conjugationTensor[tensor, data];
(* A record whose values are all algebra is conjugated value by value; any
   other association is metadata. *)
conjugationIR[expression_Association, data_Association] := Switch[ExpressionForm[expression],
  "BoundExpression" | "IndexBinding" | "PositiveEnergyTheta" | "OnShellDelta" |
    "PositionDifference" | "ScalarProduct" | "PropagatorDenominator" |
    "ScalarPropagatorDenominator", Map[conjugationIR[#,data]&,expression],
  "CutPhaseSpaceFactor", <|"PrescriptionID" -> expression["PrescriptionID"],
    "Factor" -> conjugationIR[expression["Factor"],data]|>,
  "IntegrationVariable", <|"Variable" -> conjugationIR[expression["Variable"],data],
    "VariableSpace" -> conjugationIR[expression["VariableSpace"],data], "Domain" -> expression["Domain"]|>,
  _, conjugationMetadata[expression,data]];
conjugationIR[expression_List, data_Association] :=
  conjugationIR[#, data] & /@ expression;
conjugationIR[expression_?AtomQ, _Association] := expression;
conjugationIR[expression_, data_Association] /; MemberQ[
  {"BoundExpression", "IndexBinding", "Abs", "Exp", "Gamma",
    "Delta", "Theta", "PositiveEnergyTheta", "OnShellDelta", "PositionDifference",
    "CutPhaseSpaceFactor", "IntegrationVariable"}, ExpressionForm[expression]
] := algebraMapChildren[conjugationIR[#,data]&,expression];
conjugationIR[expression_, _Association] :=
  conjugationFail["UnsupportedAlgebraConjugation",
    <|"Expression" -> expression, "Head" -> Head[expression]|>];

ConjugateAlgebraIR[expression_, (KeyValuePattern[{"MapID" -> _, "Conjugation" -> data_Association}]?(RecordQ["ConjugationMap"]))] := Catch[
  conjugationValidateMap[data];
  If[! FreeQ[expression, _Failure | $Failed],
    conjugationFail["InvalidConjugationExpression", <|"Expression" -> expression|>]];
  conjugationIR[expression, data],
  conjugationFailureTag
];

ConjugateAlgebraIR[expression_, map_] := Failure[
  "InvalidAlgebraConjugationMap", <|"Map" -> map, "Expression" -> expression|>
];
