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

(* Matrix-valued transverse gauge field. The declared convention fixes the
   one-field term to A_perp-p_perp (v.A)/(v.p+i0). For the existing iD=iPartial-gA
   convention this is W^dagger A_perp W-W^dagger iPartial_perp W/g. A global
   source sign relative to W^dagger iD W/g cancels between conjugate sources.
   The extra-emission multiplicity is n: there are n+1 gauge rays and grade n.
   Each ordered partition is materialized by the ordinary emission templates. *)
ClearAll[TransverseGaugeSourceFactor];
TransverseGaugeSourceFactor[factorID_, ruleID_, gaugeField_, direction_,
    conjugateDirection_, path : ("Future" | "Past"), adjoint : (True | False)] :=
 Module[{n, splitID, split, legID, leg, count, mu, left, right, inner,
   index, transverseMetric, transverseVector, segment, localTerm, derivativeTerm,
   slots, kernel, rule, factor},
  n = Indexed[Parameters`n, {{factorID, "ExtraEmissions"}}];
  count = n + 1;
  splitID = {factorID, "Partition"}; split = Indexed[Indices`i, {splitID}];
  legID = {factorID, "Leg"}; leg = Indexed[Indices`i, {legID}];
  index[name_, space_, variance_] := <|"IndexLabel" -> {factorID, name},
    "IndexSpace" -> space, "Variance" -> variance,
    "Scope" -> <|"LocalScope" -> {"SourceFactor", factorID}|>|>;
  mu = index["Lorentz", LorentzSpace, "Up"];
  left = index["LeftColor", ColorFundamentalSpace, "Up"];
  right = index["RightColor", ColorFundamentalSpace, "Down"];
  inner[name_, variance_] := index[{name, split}, ColorFundamentalSpace, variance];
  transverseMetric[a_, b_] := Inactive[Total][{
    metric[a,b],
    Inactive[Apply][Times, {-1/$lightConeNormalization,
      momentumVector[direction,a], momentumVector[conjugateDirection,b]}],
    Inactive[Apply][Times, {-1/$lightConeNormalization,
      momentumVector[conjugateDirection,a], momentumVector[direction,b]}]}];
  transverseVector[p_] := Inactive[Total][{momentumVector[p,mu],
    Inactive[Apply][Times, {-1/$lightConeNormalization,
      momentumVector[direction,mu],
      <|"Metric" -> LorentzSpace, "LeftVector" -> conjugateDirection, "RightVector" -> p|>}],
    Inactive[Apply][Times, {-1/$lightConeNormalization,
      momentumVector[conjugateDirection,mu],
      <|"Metric" -> LorentzSpace, "LeftVector" -> direction, "RightVector" -> p|>}]}];
  segment[side_, m_, offset_, a_, b_] := Module[{line, r, value},
    line = {factorID, "WilsonSegment", side};
    r = SemiInfiniteWilsonEmissionRule[{ruleID,side}, line, gaugeField,
      direction, path, If[side === "Left", !adjoint, adjoint]];
    value = r["Emission"]["Kernel"] /. r["Emission"]["Multiplicity"] -> m;
    value = value /. {
      WilsonEndpointIndex[line,$fundamentalOperatorFlow,"Left"] -> a,
      WilsonEndpointIndex[line,$fundamentalOperatorFlow,"Right"] -> b};
    value /. {
      (KeyValuePattern[{"IndexLabel" -> {line,"EmissionLorentz",k_},
        "IndexSpace" -> _, "Variance" -> _, "Scope" -> _}]) :>
          WilsonEmissionLorentzIndex[factorID,k+offset,LorentzSpace],
      (KeyValuePattern[{"IndexLabel" -> {line,"EmissionAdjoint",k_},
        "IndexSpace" -> _, "Variance" -> _, "Scope" -> _}]) :>
          WilsonEmissionAdjointIndex[factorID,k+offset,ColorAdjointSpace],
      (KeyValuePattern[{"Ray" -> {line,"GaugeEmission",k_}}]) :>
        <|"Ray" -> {factorID,"GaugeEmission",k+offset}|>}
  ];
  localTerm = <|"SumIndex" -> splitID, "IndexRange" -> {0,n},
    "Body" -> Inactive[Apply][Times, {
      segment["Left",split,0,left,inner["LocalLeft","Down"]],
      colorGenerator[WilsonEmissionAdjointIndex[factorID,split+1,ColorAdjointSpace],
        inner["LocalLeft","Up"],inner["LocalRight","Down"]],
      transverseMetric[mu,WilsonEmissionLorentzIndex[factorID,split+1,LorentzSpace]],
      segment["Right",n-split,split+1,inner["LocalRight","Up"],right]}]|>;
  derivativeTerm = <|"SumIndex" -> splitID, "IndexRange" -> {0,n},
    "Body" -> Inactive[Apply][Times, {-1/StrongCoupling,
      segment["Left",split,0,left,inner["Derivative","Down"]],
      transverseVector[<|"SumIndex" -> legID,"IndexRange" -> {split+1,count},
        "Body" -> <|"Ray" -> {factorID,"GaugeEmission",leg}|>|>],
      segment["Right",count-split,split,inner["Derivative","Up"],right]}]|>;
  kernel = Inactive[Total][{localTerm,derivativeTerm}];
  slots = <|"ListIndex" -> legID,"IndexRange" -> {1,count},
    "Body" -> <|"SlotID" -> {factorID,"GaugeEmission",leg},"Field" -> gaugeField,
      "Slot" -> <|"Orientation" -> "Outgoing","Indices" -> {
        WilsonEmissionLorentzIndex[factorID,leg,LorentzSpace],
        WilsonEmissionAdjointIndex[factorID,leg,ColorAdjointSpace]}|>|>|>;
  rule = <|"RuleID" -> ruleID,"Emission" -> <|"LineID" -> factorID,
    "Multiplicity" -> n,"PerturbativeOrderName" -> "StrongCoupling",
    "PerturbativeOrderPerEmission" -> 1,"RaySlots" -> slots,"Kernel" -> kernel,
    "IndexBindings" -> {},"PerturbativeOrder" -> <|"StrongCoupling" -> n|>,
    "EFTPowerShift" -> 0|>|>;
  factor = <|"FactorID" -> factorID,"SourceFactor" -> <|
    "EmissionRuleIDs" -> {ruleID},"Indices" -> <|"Lorentz" -> mu,
      "LeftColor" -> left,"RightColor" -> right|>,"IndexBindings" -> {},
    "LeftEndpoints" -> {<|"EndpointChannel" -> "FundamentalColor","EndpointIndex" -> left|>},
    "RightEndpoints" -> {<|"EndpointChannel" -> "FundamentalColor","EndpointIndex" -> right|>}|>|>;
  <|"Factor" -> factor,"EmissionRules" -> {rule}|>
];
