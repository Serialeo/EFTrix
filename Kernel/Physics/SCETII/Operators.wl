ClearAll[scetIIWilsonEmissionRule, SCETIISemiInfiniteWilsonEmissionRule];
Options[scetIIWilsonEmissionRule] = {"GeneratorOrdering" -> None};

scetIIWilsonEmissionRule[
  ruleID_,
  lineID_,
  gaugeField_,
  direction_,
  poleSign_,
  couplingSign_,
  OptionsPattern[]
] := Module[{multiplicity, emissionIndex, ordering},
  ordering = OptionValue["GeneratorOrdering"];
  If[! MemberQ[{"Forward", "Reverse"}, ordering],
    Return[Failure["InvalidWilsonGeneratorOrdering", <|"Ordering" -> ordering|>]]];
  multiplicity = EmissionParameter[{lineID, "Multiplicity"}];
  emissionIndex = {lineID, "EmissionIndex"};
  SourceEmissionRule[
    ruleID,
    <|
      "LineID" -> lineID,
      "GaugeField" -> gaugeField,
      "Multiplicity" -> multiplicity,
      "PerturbativeOrderName" -> "StrongCoupling",
      "PerturbativeOrderPerEmission" -> 1,
      "RaySlots" -> EmissionList[
        emissionIndex,
        {1, multiplicity},
        SourceRaySlot[
          {
            lineID,
            "GaugeEmission",
            EmissionIndex[emissionIndex]
          },
          gaugeField,
          <|
            "Orientation" -> "Outgoing",
            "Indices" -> {
              WilsonEmissionLorentzIndex[
                lineID,
                EmissionIndex[emissionIndex],
                SCETIILorentzSpace
              ],
              WilsonEmissionAdjointIndex[
                lineID,
                EmissionIndex[emissionIndex],
                SCETIIColorAdjointSpace
              ]
            },
            "Role" -> "PhysicalGaugeField"
          |>
        ]
      ],
      "Kernel" -> BuildFundamentalWilsonEmissionKernel[
        lineID,
        direction,
        poleSign,
        couplingSign SCETIIStrongCoupling,
        multiplicity,
        $scetIIFundamentalOperatorFlow,
        SCETIILorentzSpace,
        SCETIIColorAdjointSpace,
        "GeneratorOrdering" -> ordering
      ],
      "IndexBindings" -> {},
      "PerturbativeOrder" -> <|"StrongCoupling" -> multiplicity|>,
      "EFTPowerShift" -> 0,
      "PathDirection" -> direction,
      "PolePrescription" -> IRPolePrescription[poleSign]
    |>
  ]
];


(* Explicit path geometry in the convention iD=iPartial-g0 A,
   A(x)=Integral exp(-ip.x) A(p): W=P exp[-i g0 Integral_path ds v.A].
   Future is 0<s<Infinity, Past is -Infinity<s<0. Transforming the ordered
   integration simplex to positive gaps derives both i0 and generator order;
   taking the adjoint reverses the chain and the sign of the coupling, not
   the support of the path. All emission multiplicities use the same kernel. *)
SCETIISemiInfiniteWilsonEmissionRule[ruleID_, lineID_, gaugeField_, direction_,
    path : ("Future" | "Past"), adjoint : (True | False)] := Module[
  {sign, pole, ordering},
  sign = If[path === "Future", -1, 1] If[adjoint, -1, 1];
  pole = If[path === "Future", -1, 1];
  ordering = If[Xor[path === "Past", adjoint], "Reverse", "Forward"];
  scetIIWilsonEmissionRule[ruleID, lineID, gaugeField, direction, pole, sign,
    "GeneratorOrdering" -> ordering]
];
SCETIISemiInfiniteWilsonEmissionRule[___] := Failure["ExplicitWilsonPathAndAdjointRequired", <||>];
