ClearAll[wilsonEmissionRule, SemiInfiniteWilsonEmissionRule];

wilsonEmissionRule[
  ruleID_,
  lineID_,
  gaugeField_,
  direction_,
  poleSign_,
  couplingSign_,
  ordering_
] := Module[{multiplicity, emissionIndex},
  multiplicity = Indexed[Parameters`n, {{lineID, "Multiplicity"}}];
  emissionIndex = {lineID, "EmissionIndex"};
  <|"RuleID" -> ruleID, "Emission" -> <|
      "LineID" -> lineID,
      "Multiplicity" -> multiplicity,
      "PerturbativeOrderName" -> "StrongCoupling",
      "PerturbativeOrderPerEmission" -> 1,
      "RaySlots" -> <|"ListIndex" -> emissionIndex, "IndexRange" -> {1, multiplicity}, "Body" -> <|"SlotID" -> {
            lineID,
            "GaugeEmission",
            Indexed[Indices`i, {emissionIndex}]
          }, "Field" -> gaugeField, "Slot" -> <|
            "Orientation" -> "Outgoing",
            "Indices" -> {
              WilsonEmissionLorentzIndex[
                lineID,
                Indexed[Indices`i, {emissionIndex}],
                LorentzSpace
              ],
              WilsonEmissionAdjointIndex[
                lineID,
                Indexed[Indices`i, {emissionIndex}],
                ColorAdjointSpace
              ]
            }
          |>|>|>,
      "Kernel" -> BuildFundamentalWilsonEmissionKernel[
        lineID,
        direction,
        poleSign,
        couplingSign StrongCoupling,
        multiplicity,
        $fundamentalOperatorFlow,
        LorentzSpace,
        ColorAdjointSpace,
        "GeneratorOrdering" -> ordering
      ],
      "IndexBindings" -> {},
      "PerturbativeOrder" -> <|"StrongCoupling" -> multiplicity|>,
      "EFTPowerShift" -> 0
    |>|>
];


(* Explicit path geometry in the convention iD=iPartial-g0 A,
   A(x)=Integral exp(-ip.x) A(p): W=P exp[-i g0 Integral_path ds v.A].
   Future is 0<s<Infinity, Past is -Infinity<s<0. Transforming the ordered
   integration simplex to positive gaps derives both i0 and generator order;
   taking the adjoint reverses the chain and the sign of the coupling, not
   the support of the path. All emission multiplicities use the same kernel. *)
SemiInfiniteWilsonEmissionRule[ruleID_, lineID_, gaugeField_, direction_,
    path : ("Future" | "Past"), adjoint : (True | False)] := Module[
  {sign, pole, ordering},
  sign = If[path === "Future", -1, 1] If[adjoint, -1, 1];
  pole = If[path === "Future", -1, 1];
  ordering = If[Xor[path === "Past", adjoint], "Reverse", "Forward"];
  wilsonEmissionRule[ruleID, lineID, gaugeField, direction, pole, sign,
    ordering]
];
SemiInfiniteWilsonEmissionRule[___] := Failure["ExplicitWilsonPathAndAdjointRequired", <||>];
