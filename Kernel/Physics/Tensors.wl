ClearAll[
  fieldSlot,
  metric,
  fundamentalDelta,
  adjointDelta,
  colorGenerator,
  colorStructureConstant,
  momentumVector,
  diracSlash,
  diracGamma,
  diracSlashAlgebraElement,
  negative,
  difference,
  perpSlash,
  perpGamma,
  collinearLabelInverse,
  collinearQuarkGluonKinematic,
  quarkScalarNumerator,
  quarkSlashMomentum
];

quarkScalarNumerator["Soft"] := Function[momentum, (1)];

quarkScalarNumerator["NCollinear"] := Function[
  momentum,
  Inactive[Apply][Times, {
    (1/$lightConeNormalization),
    <|"Metric" -> LorentzSpace, "LeftVector" -> NBarVector, "RightVector" -> momentum|>
  }]
];

quarkScalarNumerator["NBarCollinear"] := Function[
  momentum,
  Inactive[Apply][Times, {
    (1/$lightConeNormalization),
    <|"Metric" -> LorentzSpace, "LeftVector" -> NVector, "RightVector" -> momentum|>
  }]
];

quarkSlashMomentum["Soft"] := Function[momentum, momentum];

quarkSlashMomentum["NCollinear"] := Function[momentum, NVector];

quarkSlashMomentum["NBarCollinear"] :=
  Function[momentum, NBarVector];

fieldSlot[slotID_, fieldID_, orientation_, signature_List] := <|
  "SlotID" -> slotID,
  "Field" -> fieldID,
  "Orientation" -> orientation,
  "Indices" -> MapIndexed[
    <|"IndexLabel" -> {slotID, "Index", FirstArgument[#2]}, "IndexSpace" -> #1["Space"], "Variance" -> #1["Variance"], "Scope" -> <|"LocalScope" -> {"RuleSlot", slotID}|>|> &,
    signature
  ]
|>;

metric[left_, right_] := <|"Tensor" -> "MetricTensor", "Indices" -> {left, right}, "Arguments" -> {}, "Properties" -> <|
    "AlgebraRole" -> "Metric",
    "TensorSpace" -> LorentzSpace
  |>|>;

fundamentalDelta[left_, right_] := <|"Tensor" -> "ColorFundamentalDelta", "Indices" -> {left, right}, "Arguments" -> {}, "Properties" -> <|
    "AlgebraRole" -> "IdentityTensor",
    "AlgebraSpace" -> ColorFundamentalSpace,
    "MatrixSlots" -> {1, 2}
  |>|>;

adjointDelta[left_, right_] := <|"Tensor" -> "ColorAdjointDelta", "Indices" -> {left, right}, "Arguments" -> {}, "Properties" -> <|
    "AlgebraRole" -> "IdentityTensor",
    "AlgebraSpace" -> ColorAdjointSpace,
    "MatrixSlots" -> {1, 2}
  |>|>;

colorGenerator[adjoint_, left_, right_] := <|"Tensor" -> "ColorGenerator", "Indices" -> {adjoint, left, right}, "Arguments" -> {}, "Properties" -> <|
    "AlgebraRole" -> "LieGenerator",
    "AlgebraSpace" -> ColorFundamentalSpace,
    "AdjointSpace" -> ColorAdjointSpace,
    "GeneratorSlot" -> 1,
    "MatrixSlots" -> {2, 3}
  |>|>;

colorStructureConstant[first_, second_, third_] := <|"Tensor" -> "ColorStructureConstant", "Indices" -> {first, second, third}, "Arguments" -> {}, "Properties" -> <|
    "AlgebraRole" -> "StructureConstant",
    "AlgebraSpace" -> ColorAdjointSpace,
    "AlternatingSlots" -> {1, 2, 3}
  |>|>;

momentumVector[momentum_, index_] := <|"Tensor" -> "MomentumVector", "Indices" -> {index}, "Arguments" -> {momentum}, "Properties" -> <|
    "AlgebraRole" -> "VectorComponent",
    "TensorSpace" -> LorentzSpace
  |>|>;

diracSlash[momentum_, left_, right_] := <|"Tensor" -> "DiracSlash", "Indices" -> {left, right}, "Arguments" -> {momentum}, "Properties" -> <|
    "AlgebraRole" -> "Slash",
    "AlgebraSpace" -> DiracSpace,
    "MatrixSlots" -> {1, 2},
    "VectorArgument" -> 1
  |>|>;

diracGamma[lorentz_, left_, right_] := <|"Tensor" -> "DiracGamma", "Indices" -> {left, right, lorentz}, "Arguments" -> {}, "Properties" -> <|"AlgebraRole" -> "Gamma", "AlgebraSpace" -> DiracSpace,
    "MatrixSlots" -> {1, 2}, "VectorIndexSlot" -> 3|>|>;

diracSlashAlgebraElement[momentum_] := <|"Tensor" -> "DiracSlashAlgebraElement", "Indices" -> {}, "Arguments" -> {momentum}, "Properties" -> <|
    "AlgebraRole" -> "Slash",
    "AlgebraSpace" -> DiracSpace,
    "VectorArgument" -> 1
  |>|>;

negative[expression_] := Inactive[Apply][Times, {(-1), expression}];

difference[left_, right_] := Inactive[Total][{
  left,
  negative[right]
}];

perpSlash[momentum_, direction_, conjugateDirection_] := <|"Tensor" -> "PerpendicularDiracSlash", "Indices" -> {}, "Arguments" -> {momentum, direction, conjugateDirection}, "Properties" -> <|
    "AlgebraRole" -> "DefinedAlgebraElement",
    "AlgebraSpace" -> DiracSpace,
    "Definition" -> Inactive[Total][{
      diracSlashAlgebraElement[momentum],
      Inactive[Apply][Times, {
        (-1/$lightConeNormalization),
        <|"Metric" -> LorentzSpace, "LeftVector" -> conjugateDirection, "RightVector" -> momentum|>,
        diracSlashAlgebraElement[direction]
      }],
      Inactive[Apply][Times, {
        (-1/$lightConeNormalization),
        <|"Metric" -> LorentzSpace, "LeftVector" -> direction, "RightVector" -> momentum|>,
        diracSlashAlgebraElement[conjugateDirection]
      }]
    }]
  |>|>;

perpGamma[lorentz_, direction_, conjugateDirection_] := <|"Tensor" -> "PerpendicularDiracGamma", "Indices" -> {lorentz}, "Arguments" -> {direction, conjugateDirection}, "Properties" -> <|
    "AlgebraRole" -> "DefinedAlgebraElement",
    "AlgebraSpace" -> DiracSpace,
    "Definition" -> Inactive[Total][{
      <|"Tensor" -> "DiracGammaAlgebraElement", "Indices" -> {lorentz}, "Arguments" -> {}, "Properties" -> <|"AlgebraRole" -> "Gamma", "AlgebraSpace" -> DiracSpace,
          "VectorIndexSlot" -> 1|>|>,
      Inactive[Apply][Times, {
        (-1/$lightConeNormalization),
        momentumVector[direction, lorentz],
        diracSlashAlgebraElement[conjugateDirection]
      }],
      Inactive[Apply][Times, {
        (-1/$lightConeNormalization),
        momentumVector[conjugateDirection, lorentz],
        diracSlashAlgebraElement[direction]
      }]
    }]
  |>|>;

(* The bulk inverse (i w.D + i0)^-1 is defined before expanding in the
   gauge field; every label denominator in an ordered chain has the same
   prescription. Branch conjugation supplies -i0. This convention is
   independent of Wilson-line paths (hep-ph/0206152, Sec. 3.1, Eqs. 30-31). *)
collinearLabelInverse[direction_, momentum_] :=
  <|"Base" -> <|"Metric" -> LorentzSpace, "LeftVector" -> direction, "RightVector" -> momentum|>, "Multiplicity" -> 1, "Prescription" -> <|"BoundarySign" -> 1|>|>;

collinearQuarkGluonKinematic[
  direction_,
  conjugateDirection_,
  antiMomentum_,
  quarkMomentum_,
  lorentz_,
  antiDirac_,
  quarkDirac_
] := Module[{pPrime, definition},
  pPrime = negative[antiMomentum];
  definition = Inactive[Total][{
    Inactive[Apply][Times, {
      (1/2),
      momentumVector[direction, lorentz],
      diracSlashAlgebraElement[conjugateDirection]
    }],
    Inactive[Apply][Times, {
      <|"AlgebraSpace" -> DiracSpace, "OrderedFactors" -> {
          perpGamma[lorentz, direction, conjugateDirection],
          perpSlash[
            quarkMomentum,
            direction,
            conjugateDirection
          ],
          diracSlashAlgebraElement[conjugateDirection]
        }|>,
      (1/2),
      collinearLabelInverse[conjugateDirection, quarkMomentum]
    }],
    Inactive[Apply][Times, {
      <|"AlgebraSpace" -> DiracSpace, "OrderedFactors" -> {
          perpSlash[pPrime, direction, conjugateDirection],
          perpGamma[lorentz, direction, conjugateDirection],
          diracSlashAlgebraElement[conjugateDirection]
        }|>,
      (1/2),
      collinearLabelInverse[conjugateDirection, pPrime]
    }],
    Inactive[Apply][Times, {
      (-1/2),
      momentumVector[conjugateDirection, lorentz],
      <|"AlgebraSpace" -> DiracSpace, "OrderedFactors" -> {
          perpSlash[pPrime, direction, conjugateDirection],
          perpSlash[
            quarkMomentum,
            direction,
            conjugateDirection
          ],
          diracSlashAlgebraElement[conjugateDirection]
        }|>,
      collinearLabelInverse[conjugateDirection, pPrime],
      collinearLabelInverse[conjugateDirection, quarkMomentum]
    }]
  }];
  <|"Tensor" -> "CollinearQuarkGluonKinematic", "Indices" -> {antiDirac, quarkDirac, lorentz}, "Arguments" -> {direction, conjugateDirection, antiMomentum, quarkMomentum}, "Properties" -> <|
      "AlgebraRole" -> "DefinedAlgebraElement",
      "AlgebraSpace" -> DiracSpace,
      "MatrixSlots" -> {1, 2},
      "Definition" -> definition
    |>|>
];
