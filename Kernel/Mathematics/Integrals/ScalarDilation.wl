(* Diagonal changes of real scalar coordinates by positive EXTERNAL scales.
   Homogeneity of sums and dimensionless function arguments determines the
   exponents. No integral is evaluated, no integration order is changed, and
   no coordinate may supply the scale of another coordinate. *)
ClearAll[integralScalarDilationWeights, integralScalarDilation, integralThetaScale];

integralThetaScale[theta_HeavisideTheta, variables_List, conditions_] :=
  HeavisideTheta @@ Map[Function[argument, Module[{factors, constant, body},
    factors = If[Head[argument] === Times, List @@ argument, {argument}];
    constant = Times @@ Select[factors, FreeQ[#, Alternatives @@ variables] &];
    body = Times @@ Select[factors, ! FreeQ[#, Alternatives @@ variables] &];
    Which[TrueQ[FullSimplify[constant > 0, Assumptions -> conditions]], body,
      TrueQ[FullSimplify[constant < 0, Assumptions -> conditions]], -body,
      True, argument]]], List @@ theta];

integralScalarDilationWeights[expression_, variables_List, parameter_] := Module[
  {unknowns, weights, equations = {}, degree, tag = Unique["dilation$", {Temporary}],
   result, solutions},
  unknowns = Table[Unique["weight$", {Temporary}], Length[variables]];
  weights = AssociationThread[Prepend[variables, parameter], Prepend[unknowns, 1]];
  WithCleanup[
    degree[value_] := Module[{parts, powers, head = Head[value], base, exponent},
      If[KeyExistsQ[weights, value], Return[weights[value]]];
      If[FreeQ[value, Alternatives @@ Keys[weights]], Return[0]];
      If[AtomQ[value], Return[0]];
      parts = List @@ value;
      Switch[head,
        Plus, powers = degree /@ parts;
          equations = Join[equations, (# == First[powers] & /@ Rest[powers])]; First[powers],
        Times, Total[degree /@ parts],
        Power, {base, exponent} = parts;
          If[! FreeQ[exponent, Alternatives @@ Keys[weights]],
            AppendTo[equations, degree[exponent] == 0]];
          exponent degree[base],
        Abs, degree[First[parts]],
        HeavisideTheta | UnitStep | Sign, Scan[degree, parts]; 0,
        _, If[Context[head] === "System`" && MemberQ[Attributes[head], NumericFunction],
          equations = Join[equations, (# == 0 & /@ (degree /@ parts))]; 0,
          Throw[None, tag]]]
    ];
    result = Catch[degree[expression], tag];
    If[result === None, Return[None]];
    solutions = Solve[DeleteDuplicates[equations], unknowns];
    If[solutions === {}, Return[None]];
    result = (unknowns /. First[solutions]) /. Thread[unknowns -> 0];
    If[! VectorQ[result, MatchQ[#, _Integer | _Rational] &] ||
        AllTrue[result, # === 0 &], None, result],
    Clear[degree]
  ]
];

integralScalarDilation[expression_, variables_List, domains_List, conditions_] := Module[
  {current = expression, bounds = domains, factors, kernel, parameters, weights,
   sign, scale, scales, rules, real = Element[variables, Reals], support, others},
  If[! FreeQ[{expression, domains}, _Integrate | _Sum | _Function | _Inactive |
        _DiracDelta | _Derivative] || ! FreeQ[conditions, Alternatives @@ variables],
    Return[{expression, domains}]];
  current = current /. theta_HeavisideTheta :> integralThetaScale[theta, variables, conditions];
  factors = If[Head[current] === Times, List @@ current, {current}];
  support = Select[factors, Head[#] === HeavisideTheta &];
  Do[
    others = And @@ Flatten[(Thread[(List @@ #) >= 0] &) /@ DeleteCases[support, theta]];
    If[TrueQ[FullSimplify[And @@ (# > 0 & /@ List @@ theta),
        Assumptions -> conditions && real && others]],
      factors = DeleteCases[factors, theta]; support = DeleteCases[support, theta]],
    {theta, support}];
  current = Times @@ factors;
  kernel = Times @@ Select[factors, ! FreeQ[#, Alternatives @@ variables] &];
  parameters = Complement[DeleteDuplicates@Cases[kernel,
    s_Symbol /; Context[s] =!= "System`" :> s, {0, Infinity}], variables];
  Do[
    sign = Which[TrueQ[FullSimplify[p > 0, Assumptions -> conditions]], 1,
      TrueQ[FullSimplify[p < 0, Assumptions -> conditions]], -1, True, 0];
    If[sign === 0, Continue[]];
    weights = integralScalarDilationWeights[current, variables, p];
    If[weights === None, Continue[]];
    scale = sign p;
    scales = scale^# & /@ weights;
    rules = Thread[variables -> scales variables];
    current = Refine[MapAll[If[Head[#] === Plus, Factor[#], #] &,
      (current /. rules) Times @@ scales], conditions && real];
    current = current /. theta_HeavisideTheta :> integralThetaScale[theta, variables, conditions];
    bounds = MapThread[Refine[(#1 /. rules)/#2, conditions && real] &, {bounds, scales}],
    {p, parameters}];
  {current, bounds}
];
