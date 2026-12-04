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
      "OwnerID" -> lineID,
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
   The extra-emission multiplicity is n: there are n+1 gauge rays and
   perturbative order n in the strong coupling. Each ordered partition is
   instantiated by the ordinary emission templates. *)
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
  rule = <|"RuleID" -> ruleID,"Emission" -> <|"OwnerID" -> factorID,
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

(* Local color-singlet source c F^a_{mu nu} F^{a mu nu}. In the model convention
   iD=iPartial-g0 A, F^a_{mu nu}=Partial_mu A^a_nu-Partial_nu A^a_mu-g0 f^{abc}A^b_mu A^c_nu
   and A(x)=Integral exp(-ip.x) A(p), so Partial -> -ip with every ray momentum
   incoming. Each rule is the unsymmetrized coefficient of one ordered field
   word; assembly sums the assignments of gauge rays to its slots. Since
   c F^2=-4c L with L=-F^2/4, the symmetrized cubic and quartic words are
   4 i c times the model's bulk three- and four-gluon vertices. *)
ClearAll[FieldStrengthSquaredSourceFactor];
FieldStrengthSquaredSourceFactor[factorID_, ruleID_, gaugeField_, coefficient_] := Module[
  {slot, mu, a, p, dot, dummyUp, dummyDown, rule, words},
  mu[k_] := <|"IndexLabel" -> {factorID, "EmissionLorentz", k}, "IndexSpace" -> LorentzSpace,
    "Variance" -> "Up", "Scope" -> <|"LocalScope" -> {"SourceFactor", factorID}|>|>;
  a[k_] := <|"IndexLabel" -> {factorID, "EmissionAdjoint", k}, "IndexSpace" -> ColorAdjointSpace,
    "Variance" -> "Up", "Scope" -> <|"LocalScope" -> {"SourceFactor", factorID}|>|>;
  slot[k_] := <|"SlotID" -> {factorID, "GaugeEmission", k}, "Field" -> gaugeField,
    "Slot" -> <|"Orientation" -> "Outgoing", "Indices" -> {mu[k], a[k]}|>|>;
  p[k_] := <|"Ray" -> {factorID, "GaugeEmission", k}|>;
  dot[x_, y_] := <|"Metric" -> LorentzSpace, "LeftVector" -> x, "RightVector" -> y|>;
  dummyUp = <|"IndexLabel" -> {factorID, "AdjointDummy", "Left"}, "IndexSpace" -> ColorAdjointSpace,
    "Variance" -> "Up", "Scope" -> <|"LocalScope" -> {"SourceFactor", factorID}|>|>;
  dummyDown = <|"IndexLabel" -> {factorID, "AdjointDummy", "Right"}, "IndexSpace" -> ColorAdjointSpace,
    "Variance" -> "Down", "Scope" -> <|"LocalScope" -> {"SourceFactor", factorID}|>|>;
  rule[extra_Integer, kernel_, bindings_List] := <|"RuleID" -> {ruleID, extra + 2}, "Emission" -> <|
    "OwnerID" -> factorID, "Multiplicity" -> extra, "PerturbativeOrderName" -> "StrongCoupling",
    "PerturbativeOrderPerEmission" -> 1, "RaySlots" -> (slot /@ Range[extra + 2]), "Kernel" -> kernel,
    "IndexBindings" -> bindings, "PerturbativeOrder" -> <|"StrongCoupling" -> extra|>,
    "EFTPowerShift" -> 0|>|>;
  (* c F F: -2c [p1.p2 A1.A2 - p1.A2 p2.A1];  2c F_lin F_quad: 4c i g0 f p1.A2 A1.A3;
     c F_quad F_quad: c g0^2 f^{a1 a2 e} f^{a3 a4 e} A1.A3 A2.A4. *)
  words = {
    rule[0, Inactive[Apply][Times, {-2 coefficient, adjointDelta[a[1], a[2]],
      Inactive[Total][{
        Inactive[Apply][Times, {dot[p[1], p[2]], metric[mu[1], mu[2]]}],
        Inactive[Apply][Times, {-1, momentumVector[p[1], mu[2]], momentumVector[p[2], mu[1]]}]}]}], {}],
    rule[1, Inactive[Apply][Times, {4 I coefficient StrongCoupling,
      colorStructureConstant[a[1], a[2], a[3]],
      momentumVector[p[1], mu[2]], metric[mu[1], mu[3]]}], {}],
    rule[2, Inactive[Apply][Times, {coefficient StrongCoupling^2,
      colorStructureConstant[a[1], a[2], dummyUp], colorStructureConstant[a[3], a[4], dummyDown],
      metric[mu[1], mu[3]], metric[mu[2], mu[4]]}],
      {<|"FromIndex" -> dummyUp, "ToIndex" -> dummyDown|>}]};
  <|"Factor" -> <|"FactorID" -> factorID, "SourceFactor" -> <|
      "EmissionRuleIDs" -> (First /@ words), "Indices" -> <||>, "IndexBindings" -> {},
      "LeftEndpoints" -> {}, "RightEndpoints" -> {}|>|>,
    "EmissionRules" -> words|>
];
