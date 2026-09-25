(* Antilinear involution on algebra IR.  Physics supplies the map; this file
   never infers field reality, a representation, a path or a pole convention.
   Tensor entries may be a target ID or an association with TensorID,
   IndexPermutation, ArgumentPermutation and ReverseListArguments. Permutations
   act after recursive conjugation. Missing declarations fail explicitly.
   Momentum maps are IRMomentumMap["Identity"] or IRMomentumMap[association]
   with exact, explicitly declared momentum images. *)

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
      IRMomentumMap["Identity"] | IRMomentumMap[_Association]],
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
    Head[value] === Conjugate, First[value],
    Head[value] === Power,
      If[! IntegerQ[value[[2]]] && ! conjugationBranchSafeBaseQ[value[[1]]],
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
  image = If[map === IRMomentumMap["Identity"], momentum,
    If[! KeyExistsQ[map[[1]], momentum],
      conjugationFail["UndeclaredMomentumConjugation",
        <|"Momentum" -> momentum|>]];
    map[[1]][momentum]
  ];
  image /. IRMomentum[label_, space_IRAlgebraSpace] :>
    IRMomentum[label, conjugationLookup[data, "AlgebraSpaces", space]]
];

(* Association keys describe semantics. IDs, ordering labels and backend maps
   are not mathematical coefficients and are not subject to complex conjugation. *)
conjugationMetadataValue[key_, value_, data_Association] := Which[
  MemberQ[{"Field", "ConjugateField"}, key],
    conjugationLookup[data, "Fields", value],
  key === "Representation", conjugationLookup[data, "Representations", value],
  MemberQ[{"Space", "TensorSpace", "DiracSpace", "VectorSpace",
      "RepresentationSpace", "AdjointSpace", "MomentumSpace"}, key],
    conjugationLookup[data, "AlgebraSpaces", value],
  key === "Variance", conjugationLookup[data, "Variances", value],
  key === "Orientation", conjugationLookup[data, "Orientations", value],
  MemberQ[{"Definition", "Expression", "Kernel", "Indices", "IndexBindings",
      "OpenIndices", "Slots", "RaySlots", "PolePrescription", "Momentum"}, key],
    conjugationIR[value, data],
  AssociationQ[value], conjugationMetadata[value, data],
  MatchQ[value, _IRIndex | _IRIndexBinding | _IRAlgebraSpace | _IRMomentum |
      _IRExternalVector | _IRScalar | _IRPolePrescription],
    conjugationIR[value, data],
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
  values[[permutation]]
);

conjugationTensor[
  IRTensor[id_, indices_List, arguments_List, properties_Association],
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
        ListQ[newArguments[[#]]] &],
    conjugationFail["InvalidTensorConjugationListReversal",
      <|"TensorID" -> id, "Positions" -> reversed|>]];
  Do[newArguments[[position]] = Reverse[newArguments[[position]]],
    {position, reversed}];
  IRTensor[target, newIndices, newArguments,
    conjugationMetadata[properties, data]]
];

conjugationIR[IRScalar[value_], data_Association] :=
  IRScalar[conjugationScalar[value, data]];
conjugationIR[space_IRAlgebraSpace, data_Association] :=
  conjugationLookup[data, "AlgebraSpaces", space];
conjugationIR[IRIndex[id_, space_, variance_, owner_], data_Association] :=
  IRIndex[id, conjugationLookup[data, "IndexSpaces", space],
    conjugationLookup[data, "Variances", variance], owner];
conjugationIR[IRPolePrescription[sign_], data_Association] :=
  IRPolePrescription[conjugationLookup[data, "PolePrescriptions", sign]];
conjugationIR[momentum_IRMomentum, data_Association] :=
  conjugationMomentum[momentum, data];
conjugationIR[momentum_IRRayMomentum, data_Association] := Module[{sign, image},
  (* A model may conjugate all-incoming Fourier-space rules. Their formal ray
     variables reverse under conjugation; already routed real momenta do not.
     This distinction is explicit in the map, never inferred from a field. *)
  sign = Lookup[data, "RayMomentumSign", 1];
  If[! MemberQ[{-1, 1}, sign],
    conjugationFail["InvalidRayMomentumConjugationSign", <|"Sign" -> sign|>]];
  image = conjugationMomentum[momentum, data];
  If[sign === 1, image, IRProduct[{IRScalar[-1], image}]]
];
conjugationIR[IRExternalVector[id_, space_, properties_Association], data_Association] :=
  IRExternalVector[id, conjugationLookup[data, "AlgebraSpaces", space],
    conjugationMetadata[properties, data]];
conjugationIR[IRField[id_], data_Association] :=
  IRField[conjugationLookup[data, "Fields", id]];
conjugationIR[IRRepresentation[id_], data_Association] :=
  IRRepresentation[conjugationLookup[data, "Representations", id]];
conjugationIR[IRSum[terms_List], data_Association] :=
  canonicalizeIR[IRSum[conjugationIR[#, data] & /@ terms]];
conjugationIR[IRProduct[factors_List], data_Association] :=
  canonicalizeIR[IRProduct[conjugationIR[#, data] & /@ factors]];
conjugationIR[IRNCProduct[space_, factors_List], data_Association] :=
  IRNCProduct[conjugationLookup[data, "AlgebraSpaces", space],
    Reverse[conjugationIR[#, data] & /@ factors]];
conjugationIR[IRTrace[space_, expression_], data_Association] :=
  IRTrace[conjugationLookup[data, "AlgebraSpaces", space],
    conjugationIR[expression, data]];
conjugationIR[
  IRMatrixElement[space_, indices_List, expression_],
  data_Association
] := Module[{mappedIndices},
  If[Length[indices] =!= 2,
    conjugationFail[
      "InvalidAlgebraMatrixElement",
      <|"Space" -> space, "Indices" -> indices|>
    ]
  ];
  mappedIndices = conjugationIR[indices, data];
  IRMatrixElement[
    conjugationLookup[data, "AlgebraSpaces", space],
    Reverse[mappedIndices],
    conjugationIR[expression, data]
  ]
];
conjugationIR[IRPower[base_, exponent_], data_Association] := Module[
  {value = Replace[exponent, IRScalar[n_] :> n]},
  If[! IntegerQ[value] &&
      ! MatchQ[base, IRScalar[n_ /; conjugationBranchSafeBaseQ[n]]],
    conjugationFail["BranchSensitiveIRPowerConjugation",
      <|"Base" -> HoldForm[base], "Exponent" -> HoldForm[exponent]|>]];
  IRPower[conjugationIR[base, data],
    If[MatchQ[exponent, _IRScalar], conjugationIR[exponent, data],
      conjugationScalar[exponent, data]]]
];
conjugationIR[IRLog[argument_], data_Association] := (
  If[! MatchQ[argument, IRScalar[n_ /; conjugationBranchSafeBaseQ[n]]],
    conjugationFail["BranchSensitiveIRLogConjugation",
      <|"Argument" -> HoldForm[argument]|>]];
  IRLog[conjugationIR[argument, data]]
);
conjugationIR[tensor_IRTensor, data_Association] := conjugationTensor[tensor, data];
conjugationIR[expression_Association, data_Association] :=
  conjugationMetadata[expression, data];
conjugationIR[expression_List, data_Association] :=
  conjugationIR[#, data] & /@ expression;
conjugationIR[expression_?AtomQ, _Association] := expression;
conjugationIR[expression_, data_Association] /; MemberQ[
  {IRBoundExpression, IRIndexBinding, IRScalarProduct,
    IRPropagatorDenominator, IRScalarPropagatorDenominator, IRAbs, IRExp,
    IRBesselJ, IRBesselK, IRGamma,
    IRDelta, IRTheta, IRPositiveEnergyTheta, IROnShellDelta,
    IRPositionDifference, IRMomentumComponent,
    IRCutPhaseSpaceFactor,
    IRStateSum, IRIntegrationVariable}, Head[expression]
] := Map[conjugationIR[#, data] &, expression];
conjugationIR[expression_, _Association] :=
  conjugationFail["UnsupportedAlgebraConjugation",
    <|"Expression" -> expression, "Head" -> Head[expression]|>];

ConjugateAlgebraIR[expression_, IRConjugationMap[_, data_Association]] := Catch[
  conjugationValidateMap[data];
  If[! FreeQ[expression, _Failure | $Failed],
    conjugationFail["InvalidConjugationExpression", <|"Expression" -> expression|>]];
  conjugationIR[expression, data],
  conjugationFailureTag
];

ConjugateAlgebraIR[expression_, map_] := Failure[
  "InvalidAlgebraConjugationMap", <|"Map" -> map, "Expression" -> expression|>
];
