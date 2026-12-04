(* Wilson-line emission kernel templates and their emission index records.
   The caller supplies the line ID, direction, pole sign, signed coupling,
   multiplicity, representation flow and the Lorentz and adjoint spaces; the
   gauge field and ray slots belong to the caller's emission rule. *)

ClearAll[
  WilsonEmissionLorentzIndex,
  WilsonEmissionAdjointIndex,
  BuildFundamentalWilsonEmissionKernel
];

WilsonEmissionLorentzIndex[
  lineID_,
  emission_,
  lorentzSpace_
] := <|"IndexLabel" -> {lineID, "EmissionLorentz", emission}, "IndexSpace" -> lorentzSpace, "Variance" -> "Up", "Scope" -> <|"LocalScope" -> {"WilsonEmission", lineID, emission}|>|>;

WilsonEmissionAdjointIndex[
  lineID_,
  emission_,
  adjointSpace_
] := <|"IndexLabel" -> {lineID, "EmissionAdjoint", emission}, "IndexSpace" -> adjointSpace, "Variance" -> "Up", "Scope" -> <|"LocalScope" -> {"WilsonEmission", lineID, emission}|>|>;

Options[BuildFundamentalWilsonEmissionKernel] = {"GeneratorOrdering" -> "Forward"};

BuildFundamentalWilsonEmissionKernel[
  lineID_,
  direction_,
  poleSign_,
  coupling_,
  multiplicity_,
  flow_Association,
  lorentzSpace_,
  adjointSpace_,
  OptionsPattern[]
] := Module[{emissionIndex, cumulativeIndex, ordering},
  ordering = OptionValue["GeneratorOrdering"];
  If[! MemberQ[{"Forward", "Reverse"}, ordering],
    Return[Failure["InvalidWilsonGeneratorOrdering", <|"Ordering" -> ordering|>]]];
  emissionIndex = {lineID, "EmissionIndex"};
  cumulativeIndex = {lineID, "CumulativeIndex"};
  Inactive[Apply][Times, {
    Inactive[Power][(coupling), multiplicity],
    <|"Tensor" -> "OrderedFundamentalGenerators", "Indices" -> {
        WilsonEndpointIndex[lineID, flow, "Left"],
        WilsonEndpointIndex[lineID, flow, "Right"]
      }, "Arguments" -> {
        <|"ListIndex" -> emissionIndex, "IndexRange" -> {1, multiplicity}, "Body" -> WilsonEmissionAdjointIndex[
            lineID,
            If[ordering === "Forward", Indexed[Indices`i, {emissionIndex}],
              multiplicity + 1 - Indexed[Indices`i, {emissionIndex}]],
            adjointSpace
          ]|>
      }, "Properties" -> <|
        "AlgebraRole" -> "LieGeneratorChain",
        "AlgebraSpace" -> flow["Space"],
        "AdjointSpace" -> adjointSpace,
        "MatrixSlots" -> {1, 2},
        "GeneratorIndicesArgument" -> 1
      |>|>,
    <|"ProductIndex" -> emissionIndex, "IndexRange" -> {1, multiplicity}, "Body" -> <|"Tensor" -> "WilsonDirectionVector", "Indices" -> {
          WilsonEmissionLorentzIndex[
            lineID,
            Indexed[Indices`i, {emissionIndex}],
            lorentzSpace
          ]
        }, "Arguments" -> {direction}, "Properties" -> <|"AlgebraRole" -> "VectorComponent",
          "TensorSpace" -> lorentzSpace|>|>|>,
    <|"ProductIndex" -> emissionIndex, "IndexRange" -> {1, multiplicity}, "Body" -> Inactive[Power][<|"Tensor" -> "EikonalLinearDenominator", "Indices" -> {}, "Arguments" -> {
            direction,
            <|"SumIndex" -> cumulativeIndex, "IndexRange" -> {1, Indexed[Indices`i, {emissionIndex}]}, "Body" -> <|"Ray" -> {
                lineID,
                "GaugeEmission",
                Indexed[Indices`i, {cumulativeIndex}]
              }|>|>,
            <|"BoundarySign" -> poleSign|>
          }, "Properties" -> <|
            "AlgebraRole" -> "LinearDenominator",
            "TensorSpace" -> lorentzSpace,
            (* With exp(-delta s) on each ordered emission, changing to
               positive path gaps gives j delta on the j-emission sum.
               The coefficient is irrelevant away from a pole, but must be
               retained when a routed cumulative momentum vanishes. *)
            "BoundaryWidthWeight" -> Indexed[Indices`i, {emissionIndex}]
          |>|>, -1]|>
  }]
];
