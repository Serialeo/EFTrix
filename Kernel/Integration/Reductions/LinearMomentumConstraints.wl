(* For a real null pair with n.nbar = N, the induced measure is
   d^D p = dx dy d^(D-2)p_perp / |N|, x = n.p, y = nbar.p.
   Fixing x and p_perp leaves an ordinary real scalar integral. No mass
   shell is introduced. Existing scalar binders retain their domains. *)
ClearAll[linearMomentumConstraintsPrepare, linearMomentumConstraintsMomentum,
  linearMomentumConstraintsBind, linearMomentumConstraintsEvaluate,
  linearMomentumConstraintsCausalQ];

DefineIntegralReduction["LinearMomentumConstraints", <|
  "Priority" -> 6, "Prepare" -> linearMomentumConstraintsPrepare,
  "Prepared" -> Association, "Evaluate" -> linearMomentumConstraintsEvaluate|>];

linearMomentumConstraintsPrepare[input_Association, _Association] := Module[{value},
  Do[value = linearMomentumConstraintsMomentum[input, record];
    If[value =!= None, Return[value, Module]],
    {record, Select[input["Integration"]["Variables"],
      Lookup[#, "Role", None] === "Outer" &]}];
  None
];

(* Energy orientation is independent of the timelike reference only on
   causal support. A theta on an unconstrained spacelike vector is retained. *)
linearMomentumConstraintsCausalQ[IRProduct[factors_List], p_, a_] :=
  AnyTrue[factors, linearMomentumConstraintsCausalQ[#, p, a] &];
linearMomentumConstraintsCausalQ[IRSum[terms_List], p_, a_] :=
  AllTrue[terms, linearMomentumConstraintsCausalQ[#, p, a] &];
linearMomentumConstraintsCausalQ[IRDeclaredIntegral[_, _, body_, _], p_, a_] :=
  linearMomentumConstraintsCausalQ[body, p, a];
linearMomentumConstraintsCausalQ[ConditionalExpression[body_, _], p_, a_] :=
  linearMomentumConstraintsCausalQ[body, p, a];
linearMomentumConstraintsCausalQ[IRTheta[value_], p_, _] :=
  SameQ[ReduceLorentzAlgebraIR[value], ReduceLorentzAlgebraIR[IRScalarProduct[p[[2]], p, p]]];
linearMomentumConstraintsCausalQ[IROnShellDelta[q_, mass_], p_, a_] :=
  q === p && TrueQ[FullSimplify[Element[coefficientDomainToOrdinary[mass], Reals], Assumptions -> a]];
linearMomentumConstraintsCausalQ[_, _, _] := False;

linearMomentumConstraintsBind[IRSum[terms_List], variable_] :=
  canonicalizeIRSum[linearMomentumConstraintsBind[#, variable] & /@ terms];
linearMomentumConstraintsBind[expression_, variable_] := Module[
  {factors, positions, integral, fresh, properties, body},
  factors = If[MatchQ[expression, IRProduct[_List]], expression[[1]], {expression}];
  positions = Flatten@Position[factors, i_IRDeclaredIntegral /;
    Lookup[i[[4]], "Measure", None] === "Lebesgue", {1}];
  If[Length[positions] === 1,
    integral = factors[[First[positions]]];
    fresh = Table[Unique["EFTrix`Private`parameter$", {Temporary}], Length[integral[[1]]]];
    integral = integralRenameDeclared[integral, fresh];
    body = canonicalizeIRProduct[Append[Delete[factors, First[positions]], integral[[3]]]];
    properties = Join[integral[[4]], <|"VariableDimensions" ->
      Prepend[Lookup[integral[[4]], "VariableDimensions", ConstantArray[0, Length[fresh]]], 1]|>];
    Return[IRDeclaredIntegral[Prepend[fresh, variable],
      Prepend[integral[[2]], {-Infinity, Infinity}], body, properties]]];
  IRDeclaredIntegral[{variable}, {{-Infinity, Infinity}}, expression,
    <|"Measure" -> "Lebesgue", "VariableDimensions" -> {1}|>]
];

linearMomentumConstraintsMomentum[input_Association, record_Association] := Module[
  {integration = input["Integration"], momentum = record["Variable"], space,
   constraints, longitudinal, transverse, direction, target, transverseSpace,
   directions, conjugate, normalization, ordinary, assumptions, coordinate,
   solution, replacement, reduced, variables, momenta, support, remaining, positive, residual},
  If[record["Domain"] =!= "Full" ||
      ! MatchQ[momentum, IRMomentum[_IRDummyMomentum, _IRAlgebraSpace]], Return[None]];
  space = momentum[[2]];
  constraints = Select[input["ResidualConstraints"], ! FreeQ[#, momentum] &];
  longitudinal = Cases[constraints,
    c : IRCutStateConstraintDelta[_, CutStateLightConeProjection[n_], t_, {p_}] /;
      p === momentum :> {c, n, t}];
  transverse = Cases[constraints,
    c : IRCutStateConstraintDelta[_, CutStateTransverseProjection[s_], t_, {p_}] /;
      p === momentum && MemberQ[{0, IRScalar[0]}, t] :> {c, s}];
  If[Length[longitudinal] =!= 1 || Length[transverse] =!= 1, Return[None]];
  {direction, target} = Rest[First[longitudinal]];
  transverseSpace = First[transverse][[2]];
  If[! MatchQ[transverseSpace, IRAlgebraSpace[_, KeyValuePattern["ParentSpace" -> space]]] ||
      ! phaseSpaceDimensionEquivalentQ[transverseSpace,
        canonicalizeIRSum[{integration["Dimension"], IRScalar[-2]}]], Return[None]];
  directions = IRMomentum[#, space] & /@ Lookup[transverseSpace[[2]], "OrthogonalTo", {}];
  If[Length[directions] =!= 2 || ! MemberQ[directions, direction] ||
      ! AllTrue[directions, SameQ[ReduceLorentzAlgebraIR[IRScalarProduct[space, #, #]],
        IRScalar[0]] &], Return[None]];
  conjugate = First@DeleteCases[directions, direction];
  normalization = ReduceLorentzAlgebraIR[IRScalarProduct[space, direction, conjugate]];
  ordinary = coefficientDomainToOrdinary[normalization];
  assumptions = input["Assumptions"];
  If[MissingQ[ordinary] || ! TrueQ[FullSimplify[Element[ordinary, Reals] && ordinary != 0 &&
      Element[coefficientDomainToOrdinary[target], Reals], Assumptions -> assumptions]], Return[None]];
  constraints = {First[longitudinal][[1]], First[transverse][[1]]};
  coordinate = Unique["EFTrix`Private`lightCone$", {Temporary}];
  solution = canonicalizeIRSum[{
    canonicalizeIRProduct[{target, IRScalar[1/ordinary], conjugate}],
    canonicalizeIRProduct[{IRScalar[coordinate/ordinary], direction}]}];
  positive = MemberQ[Lookup[input["ConstraintReduction"],
    "PositiveEnergyProjectionDirections", {}], direction] &&
      linearMomentumConstraintsCausalQ[input["Expression"], momentum, assumptions];
  replacement = Join[Thread[constraints -> ConstantArray[IRScalar[1], 2]], {
    IRTensor["DifferentialMomentumMeasure", {}, {p_}, _Association] /;
      p === momentum :> IRScalar[1]},
    If[positive, {IRPositiveEnergyTheta[p_] /; p === momentum :>
      IRTheta[canonicalizeIRSum[{target, IRScalar[Sign[ordinary] coordinate]}]]}, {}]];
  reduced = ReduceLorentzAlgebraIR[
    integralRenameBound[input["Expression"] /. replacement, {momentum -> solution}]];
  If[FailureQ[reduced], Return[reduced]];
  reduced = canonicalizeIRProduct[{IRScalar[1/Abs[ordinary]],
    linearMomentumConstraintsBind[reduced, coordinate]}];
  variables = DeleteCases[integration["Variables"], record];
  momenta = Lookup[variables, "Variable", {}];
  support = Complement[Lookup[integration, "SupportFactors", {}],
    Join[constraints, cutStateConstraintDeltaExpression /@ constraints]];
  residual = ReduceLorentzAlgebraIR[integralRenameBound[#, {momentum -> solution}]] & /@
    Complement[input["ResidualConstraints"], constraints];
  remaining = Map[ReduceLorentzAlgebraIR[integralRenameBound[# /. replacement,
    {momentum -> solution}]] &, KeyTake[input,
      {"AnalyticContext", "AnalyticDomain", "Assumptions", "MeasurementFactors", "SourceMomentumRouting"}]];
  remaining = Join[input, remaining, <|"Expression" -> reduced,
    "Integration" -> Join[integration, <|"Variables" -> variables,
      "Measure" -> canonicalizeIRProduct[DeleteDuplicates@Cases[reduced,
        m : IRTensor["DifferentialMomentumMeasure", {}, {p_}, _Association] /;
          MemberQ[momenta, p] :> m, Infinity]],
      "SupportFactors" -> (ReduceLorentzAlgebraIR[# /. replacement /. momentum -> solution] & /@ support),
      "DeclaredSubintegrals" -> DeleteDuplicates@Cases[reduced, _IRDeclaredIntegral, {0, Infinity}],
      "OnShellParameterization" -> Select[Lookup[integration, "OnShellParameterization", {}], FreeQ[#, momentum] &]|>],
    "ResidualConstraints" -> residual,
    "ConstraintReduction" -> Join[input["ConstraintReduction"],
      <|"OriginalConstraints" -> residual, "ResidualConstraints" -> residual|>],
    "MomentumBases" -> Map[Select[#, MemberQ[momenta, #[[2]]] &] &, input["MomentumBases"]]|>];
  <|"Remainder" -> remaining|>
];

linearMomentumConstraintsEvaluate[prepared_Association] :=
  IntegralReductionRemainder[prepared["Remainder"], <||>];
