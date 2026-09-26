(* This process owns all third-party state and exits after one exact call. *)
Begin["EFTrixAnalyticRunner`Private`"];
$ContextPath = {"System`"};
request = Import["request.wxf", "WXF"];
finish[value_, code_] := (Export["result.wxf", value, "WXF"]; Exit[code]);
If[! AssociationQ[request], finish[Failure["InvalidAnalyticRequest", <||>], 1]];
If[request["Version"] =!= ToString[$VersionNumber, InputForm],
  finish[Failure["WolframVersionMismatch", <|"Actual" -> $VersionNumber|>], 1]];
Get[FileNameJoin[{DirectoryName[$InputFileName], "HypergeometricReduction.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName], "FractionalIntegration.wl"}]];

completeQ[value_] := FreeQ[value, _Integrate | _Sum | _SeriesData | _Real |
  _Inactive | _DifferentialRoot | _InterpolatingFunction | _Failure | _Missing |
  $Failed | $Aborted | Indeterminate | _DirectedInfinity];
nativeIntegrate[expression_, variables_List, domains_List, conditions_] := Module[
  {value, iterators, factors, independent, coefficient, kernel, dependencies, values},
  If[variables === {}, Return[expression]];
  iterators = MapThread[Prepend[#2, #1] &, {variables, domains}];
  (* Linearity over a factor independent of EVERY bound coordinate. Keep its
     principal powers intact, outside the native integration call; otherwise
     the engine can merge a signed external power into a positive shape and
     lose the tractable input form. No power is split, no variable order is
     changed and no convergence condition is discarded. *)
  factors = If[Head[expression] === Times, List @@ expression, {expression}];
  independent = FreeQ[#, Alternatives @@ variables] & /@ factors;
  coefficient = Times @@ Pick[factors, independent];
  kernel = Times @@ Pick[factors, independent, False];
  If[Length[variables] === 1,
    value = fractionalIntegrate[kernel, First[variables], First[domains], conditions];
    If[FailureQ[value], Return[value]];
    If[value =!= None, Return[coefficient value]]];
  (* A product of independent finite-interval factors can be passed to the
     same fractional-integral package one coordinate at a time. Each call
     establishes absolute integrability on its interval before returning;
     only if ALL calls do so does Fubini justify the product. Coupled factors
     or an unresolved factor leave the full original native call intact. *)
  If[Length[variables] > 1 && FreeQ[{domains, conditions}, Alternatives @@ variables],
    factors = If[Head[kernel] === Times, List @@ kernel, {kernel}];
    dependencies = Function[factor, Select[variables, ! FreeQ[factor, #] &]] /@ factors;
    If[AllTrue[dependencies, Length[#] === 1 &],
      values = MapThread[Function[{variable, domain},
        fractionalIntegrate[Times @@ Pick[factors, MemberQ[#, variable] & /@ dependencies],
          variable, domain, conditions]], {variables, domains}];
      If[AnyTrue[values, FailureQ], Return[SelectFirst[values, FailureQ]]];
      If[FreeQ[values, None], Return[coefficient Times @@ values]]]];
  value = Integrate[kernel, Evaluate[Sequence @@ iterators],
    Assumptions -> conditions, GenerateConditions -> True];
  If[value === $Failed || value === $Aborted,
    Return[Failure["SymbolicIntegrationFailed", <||>]]];
  If[! completeQ[value] || ! FreeQ[value, Alternatives @@ variables], None, coefficient value]
];

(* The family convention represents p.q by an ordinary degree-two monomial.
   This conversion changes notation only; FeynCalc performs parameterization. *)
feynmanScalar[polynomial_, momenta_List] := Total[Map[Function[term,
  term[[2]] Switch[Total[term[[1]]],
    0, 1,
    2, Apply[FeynCalc`SPD, Flatten[MapThread[ConstantArray, {momenta, term[[1]]}]]],
    _, Throw[Failure["NonScalarFeynmanPolynomial", <||>], parameterTag]]],
  CoefficientRules[Expand[polynomial], momenta]]];

feynmanIntegrate[] := Catch[Module[
  {momenta, denominators, rules, active, kernel, parameters, fp, coordinates,
   simplex, jacobian, value},
  Block[{$Context = "Global`", $ContextPath = {"Global`", "System`"},
      Global`$FeynCalcStartupMessages = False, FeynCalc`$FeynCalcStartupMessages = False},
    Get[request["Packages"]["FeynCalc"]]];
  If[! StringQ[FeynCalc`$FeynCalcVersion], Return[Failure["FeynCalcPackageLoadFailed", <||>]]];
  momenta = Join[request["LoopMomenta"], request["ExternalMomenta"]];
  denominators = feynmanScalar[#, momenta] & /@ request["Propagators"];
  rules = (feynmanScalar[First[#], momenta] -> Last[#]) & /@ request["ScalarProducts"];
  active = Select[Range[Length[denominators]], request["Powers"][[#]] =!= 0 &];
  kernel = Times @@ Map[Function[i, FeynCalc`GFAD[
    {{denominators[[i]], request["Prescription"][[i]]}, request["Powers"][[i]]}]], active];
  parameters = Unique["feynmanParameter$"];
  fp = FeynCalc`FCFeynmanParametrize[kernel, request["LoopMomenta"],
    FeynCalc`Names -> parameters, FeynCalc`FinalSubstitutions -> rules,
    "Euclidean" -> Lookup[request, "Euclidean", False],
    FeynCalc`FCReplaceD -> {D -> request["Dimension"]},
    FeynCalc`FeynmanIntegralPrefactor -> "Unity"];
  If[! MatchQ[fp, {_, _, _List}], Return[None]];
  (* Integrate the native projective measure in the standard simplex gauge.
     Successive fractions map that simplex to a cube, with its full
     Jacobian. In particular, sum x_i=1 eliminates a unit-mass U polynomial
     before asking the engine to evaluate the parameter integral. *)
  coordinates = Table[Unique["feynmanCoordinate$"], Max[0, Length[fp[[3]]] - 1]];
  simplex = Table[coordinates[[i]] Times @@ (1 - Take[coordinates, i - 1]),
    {i, Length[coordinates]}];
  AppendTo[simplex, Times @@ (1 - coordinates)];
  jacobian = Times @@ Table[(1 - coordinates[[i]])^(Length[coordinates] - i),
    {i, Length[coordinates]}];
  value = jacobian (fp[[1]] /. Thread[fp[[3]] -> Take[simplex, Length[fp[[3]]]]]);
  value = nativeIntegrate[value, coordinates, ConstantArray[{0, 1}, Length[coordinates]],
    request["Conditions"]];
  If[value === None || FailureQ[value], value, fp[[2]] value]
], parameterTag];

(* A cut of order r is (-1)^(r-1) delta^(r-1)/(r-1)!.
   Its pairing is therefore a positive mass-squared derivative of the
   ordinary cut measure. Differentiate the FULL measure, including the
   theta factors, before specializing the virtualities. Mathematica performs
   the derivatives, simplification, and remaining integrations. *)
cutIntegrate[] := Module[{kernel, conditions, derivativeVariables, value},
  conditions = request["Conditions"];
  derivativeVariables = MapThread[List, {request["Virtualities"], request["CutOrders"]}];
  kernel = D[request["Expression"], Evaluate[Sequence @@ derivativeVariables]] /
    Times @@ (Factorial /@ request["CutOrders"]);
  (* Factor polynomial coefficients before asking the native engine to use
     the domain. FullSimplify of the unnormalized angular kernel can spend
     the entire job on algebra before Integrate ever receives the problem.
     These exact native operations retain all principal powers and theta
     factors not settled by the supplied conditions. *)
  kernel = Simplify[Refine[Factor[kernel /.
    Thread[request["Virtualities"] -> request["MassesSquared"]]], conditions],
    Assumptions -> conditions];
  If[! completeQ[kernel], Return[None]];
  value = nativeIntegrate[kernel, request["Coordinates"], request["Domains"], conditions];
  If[value === None || FailureQ[value], value, request["CutNormalization"] value]
];

(* The input is the original future-cone integral in an open convergence
   domain. Specializing its normalized powers produces cut distributions,
   including their threshold continuation, rather than powers of delta.
   Only auxiliary cone exponents are specialized; physical regulators and D
   stay general. Do not specialize a conditional result unless its initial
   domain was actually established by the supplied integration conditions. *)
rieszCutIntegrate[] := Module[{value, conditions, auxiliaries},
  conditions = request["Conditions"];
  value = nativeIntegrate[request["Expression"], request["Coordinates"],
    request["Domains"], conditions];
  If[value === None || FailureQ[value], Return[value]];
  If[Head[value] === ConditionalExpression,
    If[! TrueQ[FullSimplify[value[[2]], Assumptions -> conditions]], Return[None]];
    value = value[[1]]];
  value = FullSimplify[FunctionExpand[value, conditions], Assumptions -> conditions];
  auxiliaries = First /@ request["Specializations"];
  Do[
    value = Limit[value, specialization,
      Assumptions -> request["ContinuationConditions"]];
    If[! completeQ[value] || ! FreeQ[value, _Limit], Return[None, Module]],
    {specialization, request["Specializations"]}];
  If[! FreeQ[value, Alternatives @@ auxiliaries], Return[None]];
  ConditionalExpression[FullSimplify[FunctionExpand[request["Prefactor"] value,
      request["ContinuationConditions"]],
    Assumptions -> request["ContinuationConditions"]], request["ContinuationConditions"]]
];

solveDifferential[] := Module[{},
  Get[request["EFTrixSource"]];
  EFTrix`Private`ibpSolveExactDifferentialEquations[request["Equations"],
    request["Functions"], request["Variables"], request["Boundaries"], request["Conditions"],
    analyticIdentities, analyticQuadratures]
];

(* A full dimensionally/analytically regularized momentum integral is a
   meromorphic functional invariant under a proper Lorentz change of variables.
   The caller supplies the actual scalar kernel, its unchanged parameter
   binders, and the scalar action of that change. No integration order is
   exchanged. In particular this is not an ordinary convergent Mellin integral
   and does not discard either end of an orbit.

   Differentiate the complete transformed kernel using the native engine,
   then check its FINITE covariance. An Euler identity alone can miss moving
   Piecewise boundaries or jumps of principal powers.
   If it has a constant weight w, the integral satisfies t F'=w F.
   Full-domain change-of-variables invariance supplies w F(1)=0. DSolve
   fixes the integration constant; the general meromorphic value, rather than
   a finite part at an exceptional regulator value, is returned. *)
invariantMomentumIntegral[] := Module[
  {scale, function, kernel, scaleRules, abbreviate, transformed, rate,
   residual, values, conditions},
  Get[request["EFTrixSource"]];
  scale = Unique["lorentzScale$"]; function = Unique["momentumIntegral$"];
  kernel = request["Expression"];
  scaleRules = First[#] -> First[#] scale^Last[#] & /@ request["ScalarWeights"];
  If[! TrueQ[FullSimplify[Equivalent[request["Conditions"],
        request["Conditions"] /. scaleRules], Assumptions -> scale > 0]], Return[None]];
  (* Exact common-subexpression abbreviations keep native simplification from
     repeatedly exploring unchanged special functions. Only structurally
     invariant subexpressions are abbreviated. Preserve power exponents so
     their regulator relations remain available to the engine. Treating each
     abbreviation as an arbitrary independent constant strengthens the check;
     it does not assume a value or a branch for the original expression. *)
  abbreviate[value_?AtomQ] := value;
  abbreviate[value_] := abbreviate[value] = Which[
    SameQ[value, value /. scaleRules], Unique["invariantCoefficient$"],
    Head[value] === Power, abbreviate[value[[1]]]^value[[2]],
    True, Map[abbreviate, value]];
  kernel = abbreviate[kernel];
  transformed = kernel /. scaleRules;
  If[transformed === 0, Return[0]];
  rate = Cancel[Together[scale D[transformed, scale]/transformed]];
  If[rate === 0 || ! completeQ[rate] ||
      ! FreeQ[rate, Alternatives @@ Join[{scale}, request["Coordinates"],
        First /@ request["ScalarWeights"]]] ||
      ! ContainsAll[request["Regulators"],
        EFTrix`Private`analyticExpressionScalarSymbols[rate]], Return[None]];
  residual = Cancel[Together[scale D[transformed, scale] - rate transformed]];
  If[residual =!= 0, Return[None]];
  If[! TrueQ[FullSimplify[transformed == scale^rate kernel,
      Assumptions -> scale > 0 && request["Conditions"]]], Return[None]];
  conditions = request["Conditions"] && scale > 0 && rate != 0;
  values = EFTrix`Private`ibpSolveExactDifferentialEquations[
    {scale function'[scale] == rate function[scale]}, {function}, {scale},
    {rate function[1] == 0}, conditions, analyticIdentities, analyticQuadratures];
  If[values === None || FailureQ[values], Return[values]];
  First[values] /. scale -> 1
];

result = CheckAbort[Switch[request["Operation"],
  "Integrate", nativeIntegrate[request["Expression"], request["Coordinates"],
    request["Domains"], request["Conditions"]],
  "FeynmanIntegral", feynmanIntegrate[],
  "CutIntegral", cutIntegrate[],
  "RieszCutIntegral", rieszCutIntegrate[],
  "DifferentialEquations", solveDifferential[],
  "InvariantMomentumIntegral", invariantMomentumIntegral[],
  _, Failure["UnknownAnalyticOperation", <||>]], Failure["AnalyticBackendAborted", <||>]];
finish[result, If[FailureQ[result], 1, 0]];
