(* One isolated general symbolic engine. Explicitly configured packages
   parameterize ordinary integrals, evaluate fractional integral operators,
   and reduce contiguous hypergeometric functions inside this same process. *)
ClearAll[wolframAnalyticBackendValidation,wolframAnalyticRun,wolframAnalyticBatch,wolframAnalyticLogDirectory,
  wolframIntegrateParameters, wolframScalarExpression, wolframScalarNative,
  wolframScalarIntegralData, wolframInvariantMomentumData,
  wolframInvariantMomentumWeight, wolframInvariantMeasureKernel,
  wolframInvariantLinearWeight];
$wolframAnalyticRunner = FileNameJoin[{DirectoryName[$InputFileName],
  "WolframAnalytic", "Runner.wl"}];

wolframAnalyticBackendValidation[
    backend : WolframAnalyticBackend[version_String, data_Association]] := Module[
  {required = {"WolframKernel", "JobDirectory"}, packages, limit,logDirectory},
  packages = Lookup[data, "Packages", <||>];
  limit = Lookup[data, "TimeConstraint", Infinity];
  logDirectory=Lookup[data,"LogDirectory",None];
  If[StringTrim[version] === "" || ! ContainsAll[Keys[data], required] ||
      Complement[Keys[data], Join[required, {"Packages", "TimeConstraint", "LogDirectory"}]] =!= {} ||
      ! AllTrue[Lookup[data, required], StringQ] ||
      ! FileExistsQ[data["WolframKernel"]] || ! DirectoryQ[data["JobDirectory"]] ||
      ! AssociationQ[packages] || Complement[Keys[packages],
        {"FeynCalc", "HYPERDIRE", "SpecialFunctions", "FeynGKZ", "MBConicHulls",
          "HPL", "HypExp", "PolyLogTools"}] =!= {} ||
      ! AllTrue[Values[packages], StringQ] ||
      ! (limit === Infinity || (NumberQ[limit] && TrueQ[limit > 0])) ||
      !(logDirectory===None || (StringQ[logDirectory] && DirectoryQ[logDirectory])),
    Return[Failure["InvalidWolframAnalyticBackend", <||>]]];
  If[! AllTrue[Values[packages], FileExistsQ],
    Return[Failure["AnalyticPackageUnavailable", <|
      "Packages" -> Select[packages, ! FileExistsQ[#] &]|>]]];
  backend
];
wolframAnalyticBackendValidation[_] := Failure["InvalidWolframAnalyticBackend", <||>];
wolframAnalyticLogDirectory[backend_WolframAnalyticBackend] := Lookup[backend[[2]],"LogDirectory",None];
wolframAnalyticLogDirectory[_] := None;

(* A finite batch has one owner, process and deadline. Common mathematical
   fields are transmitted once; item order and independent conditions are
   unchanged. This is local execution input, not a stored stage or a cache. *)
wolframAnalyticBatch[inputs_List,backend_WolframAnalyticBackend] := Module[{keys,common},
  If[!AllTrue[inputs,AssociationQ],Return[Failure["AnalyticBatchInputsRequired",<||>]]];
  If[inputs==={},Return[{}]];
  keys=Select[Intersection@@(Keys/@inputs),Function[key,SameQ@@Lookup[inputs,key]]];
  common=KeyTake[First[inputs],keys];
  wolframAnalyticRun[<|"Operation"->"Batch","CommonInput"->common,
    "Inputs"->(KeyDrop[#,keys]&/@inputs)|>,backend]
];

wolframAnalyticRun[input_Association, backend_WolframAnalyticBackend] := Module[
  {checked, data},
  checked = wolframAnalyticBackendValidation[backend];
  If[FailureQ[checked], Return[checked]];
  data = backend[[2]];
  executionWithOwnedWorkspace[data["JobDirectory"], "analytic",
    Function[{directory, write, run}, Module[{request, process, path, result},
      request = Join[input, <|"Version" -> backend[[1]],
        "Packages" -> Lookup[data, "Packages", <||>],
        "LogDirectory"->Lookup[data,"LogDirectory",None],
        "LogContext"->Join[$executionLogContext,Lookup[input,"LogContext",<||>]],
        "CallerPID"->$ProcessID,"CallerSpan"->$executionLogParent|>];
      If[Quiet@Check[Export[FileNameJoin[{directory, "request.wxf"}], request, "WXF"],
          $Failed] === $Failed,
        Return[Failure["AnalyticRequestWriteFailed", <||>], Module]];
      process = Block[{$executionLogDirectory=Lookup[data,"LogDirectory",None]},
        executionLogSpan["AnalyticProcess",<|"RequestDirectory"->directory,
            "RequestOperation"->input["Operation"]|>,
          executionCaptureProcess[run,
            {data["WolframKernel"], "-noinit", "-script", $wolframAnalyticRunner},
            Lookup[data, "TimeConstraint", Infinity]]]];
      If[FailureQ[process], Return[Failure["AnalyticBackendFailed",
        <|"Operation" -> input["Operation"], "Cause" -> process|>], Module]];
      path = FileNameJoin[{directory, "result.wxf"}];
      result = If[FileExistsQ[path], Quiet@Check[Import[path, "WXF"], $Failed], $Failed];
      If[process["ExitCode"] =!= 0,
        Return[Failure["AnalyticProcessFailed", <|"ExitCode" -> process["ExitCode"],
          "Cause" -> result, "StandardError" -> process["StandardError"],
          "StandardOutput" -> process["StandardOutput"]|>], Module]];
      If[result===$Failed,Failure["AnalyticResultUnavailable",<||>],result]
    ]]]
];

(* Translate scalar IR operations, including distributions and general native
   special functions, without treating an unsupported object as a constant. *)
wolframScalarNative[value_] := value //. {
    IRScalar[x_] :> x, IRSum[x_List] :> Total[x], IRProduct[x_List] :> Times @@ x,
    IRPower[x_, n_] :> x^n, IRGamma[x_] :> Gamma[x], IRExp[x_] :> Exp[x],
    IRLog[x_] :> Log[x], IRAbs[x_] :> Abs[x],
    IRBesselJ[n_, x_] :> BesselJ[n, x], IRBesselK[n_, x_] :> BesselK[n, x],
    IRDelta[x_] :> DiracDelta[x], IRTheta[x_] :> HeavisideTheta[x]};

wolframScalarExpression[value_] := Module[{converted = wolframScalarNative[value]},
  If[completedFamilyIntegralExpressionQ[converted] &&
      FreeQ[converted, h_[___] /; Context[h] =!= "System`" && h =!= KampeDeFeriet],
    converted, None]
];

(* An integral over declared scalar coordinates may depend on other, still
   bound momenta. Their scalar products and positive-energy supports are
   independent coefficients of this integral, not additional integration
   coordinates. Abbreviate exactly these known scalar objects and restore
   them in the result; an unsupported tensor or coordinate-dependent vector
   expression is never silently treated as a constant. *)
wolframScalarIntegralData[expression_, variables_List, conditions_,domains_List:{}] := Module[
  {converted, constants, symbols, rules, scalar, assumptions},
  (* Prescription zero explicitly declares an ordinary scalar denominator.
     Nonzero prescriptions cannot be replaced by a scalar product. *)
  converted = {expression, conditions,domains} /. {
    IRPropagatorDenominator[p_, mass_, power_Integer, IRPolePrescription[0]] :>
      IRPower[ReduceLorentzAlgebraIR[loopScalarDenominatorIRPolynomial[
        IRPropagatorDenominator[p, mass, 1, IRPolePrescription[0]]]], -power],
    IRScalarPropagatorDenominator[base_, power_Integer, IRPolePrescription[0]] :>
      IRPower[base, -power],
    IRTensor[_, {},
      {left_, right_, IRPolePrescription[0]}, data_Association] /;
        Lookup[data, "AlgebraRole", None] === "LinearDenominator" &&
        MatchQ[Lookup[data, "TensorSpace", None], _IRAlgebraSpace] :>
      ReduceLorentzAlgebraIR[IRScalarProduct[data["TensorSpace"], left, right]]};
  If[! FreeQ[converted, _Failure], Return[First@Cases[converted, _Failure, Infinity]]];
  constants = DeleteDuplicates@Cases[converted,
    value : (_IRScalarProduct | _IRPositiveEnergyTheta) /;
      FreeQ[value, Alternatives @@ variables] :> value, Infinity];
  If[! AllTrue[constants, Function[value,
      Switch[value,
        IRScalarProduct[_IRAlgebraSpace, _, _],
          AllTrue[Rest[List @@ value], lorentzVectorQ[#] &&
            lorentzVectorCompatibleQ[#, value[[1]]] &],
        IRPositiveEnergyTheta[_IRMomentum], True,
        _, False]]], Return[None]];
  symbols = Table[Unique["EFTrix`Private`analyticCoefficient$",{Temporary}], Length[constants]];
  rules = Thread[constants -> symbols];
  scalar = wolframScalarExpression[converted[[1]] /. rules];
  assumptions = wolframScalarNative[converted[[2]] /. rules];
  If[scalar === None || ! analyticConditionStructureQ[assumptions], Return[None]];
  <|"Expression" -> scalar, "Conditions" -> assumptions,
    "Domains" -> wolframScalarNative[converted[[3]]/.rules],
    "RestoreRules" -> Thread[symbols -> constants]|>
];

wolframIntegrateParameters[expression_, variables_List, domains_List, assumptions_,
    backend_WolframAnalyticBackend] := Module[{},
  If[variables === {}, Return[expression]];
  If[Length[variables] =!= Length[domains] || ! MatchQ[variables, {__Symbol}] ||
      ! MatchQ[domains, {{_, _} ..}],
    Return[Failure["InvalidAnalyticIntegrationVariables", <||>]]];
  wolframAnalyticRun[<|"Operation" -> "Integrate", "Expression" -> expression,
    "Coordinates" -> variables, "Domains" -> domains, "Conditions" -> assumptions|>, backend]
];

(* Scalar action of a proper boost in a declared nondegenerate null plane.
   The transverse complement and all momentum-momentum invariants are fixed.
   Positive-energy support is preserved by the connected Lorentz group,
   including the null rays and the vertex. It is never replaced by a point
   value or restricted to the timelike interior. *)
wolframInvariantMomentumWeight[value_, momentum_, directions_List] := Module[{vector},
  If[FreeQ[value, momentum], Return[0]];
  If[value === IRPositiveEnergyTheta[momentum], Return[0]];
  If[! MatchQ[value, IRScalarProduct[momentum[[2]], _, _]], Return[None]];
  If[value[[2]] === momentum && value[[3]] === momentum, Return[0]];
  vector = Which[value[[2]] === momentum, value[[3]],
    value[[3]] === momentum, value[[2]], True, Return[None]];
  If[MemberQ[directions, vector], Return[{1, -1}[[First@FirstPosition[directions, vector]]]]];
  If[MatchQ[vector, IRExternalVector[_, _IRAlgebraSpace, _Association]] &&
      Lookup[vector[[2, 2]], "ParentSpace", None] === momentum[[2]] &&
      ContainsAll[Lookup[vector[[2, 2]], "OrthogonalTo", {}], First /@ directions],
    0, None]
];

(* A linear form rescales by one weight when all its scalar products do. *)
wolframInvariantLinearWeight[form_, momentum_, directions_List] := Module[{products, weights},
  products = DeleteDuplicates@Cases[form, _IRScalarProduct, {0, Infinity}];
  If[products === {}, Return[0]];
  weights = wolframInvariantMomentumWeight[#, momentum, directions] & /@ products;
  If[MemberQ[weights, None] || ! SameQ @@ weights, None, First[weights]]
];

(* The momentum measure is linear: an expression whose every additive term
   carries it exactly once is the measure times the remaining kernel. *)
wolframInvariantMeasureKernel[expression_, measure_] := Which[
  expression === measure, IRScalar[1],
  MatchQ[expression, IRSum[_List]],
    With[{terms = wolframInvariantMeasureKernel[#, measure] & /@ expression[[1]]},
      If[MemberQ[terms, $Failed], $Failed, canonicalizeIRSum[terms]]],
  MatchQ[expression, IRProduct[_List]],
    With[{positions = Flatten@Position[expression[[1]], factor_ /; ! FreeQ[factor, measure], {1},
        Heads -> False]},
      If[Length[positions] =!= 1, $Failed,
        With[{inner = wolframInvariantMeasureKernel[expression[[1, First[positions]]], measure]},
          If[inner === $Failed, $Failed,
            canonicalizeIRProduct[ReplacePart[expression[[1]], First[positions] -> inner]]]]]],
  True, $Failed
];

(* Preserve the meromorphic full-d^D p functional specified by dimensional
   regularization: replacing it by an ordinary improper coordinate integral
   would not supply the same prescription for a divergent boost orbit.
   Construct its exact change-of-variables problem. The dimensionally regularized
   meromorphic functional retains its full supported analytic kernel and
   parameter binders. The backend calculates the
   weight and solves the resulting equations; this adapter supplies no value.

   A single scalar parameter integral must be a linear factor. Its domain and
   continuation remain fixed under the boost, so the pointwise kernel identity
   is an identity of that same meromorphic family, without a Fubini exchange.
   Source reconstruction already supplies the full supported master families;
   their thresholds, poles and principal powers are not specialized here. *)
wolframInvariantMomentumData[input_Association] := Module[
  {records, record, momentum, dimension, factors, measure, integrals, integral,
   variables = {}, domains = {}, properties = <||>, kernel, native, directions,
   gram, normalization, regulators, weights, assumptions,validity,boundScalars,conditional,
   denominators, denominatorSymbols, denominatorWeights},
  records = Lookup[input["Integration"], "Variables", {}];
  If[Length[records] =!= 1, Return[None]];
  record = First[records]; momentum = record["Variable"];
  dimension = input["Integration"]["Dimension"];
  If[record["Role"] =!= "Outer" || record["Domain"] =!= "Full" ||
      record["Dimension"] =!= dimension ||
      ! MatchQ[momentum, IRMomentum[_IRDummyMomentum, _IRAlgebraSpace]] ||
      Lookup[input, "ResidualConstraints", {}] =!= {} ||
      Lookup[input["Integration"], "SupportFactors", {}] =!= {}, Return[None]];
  measure = input["Integration"]["Measure"];
  If[! MatchQ[measure, IRTensor[_, {}, {p_}, data_Association] /;
      p === momentum && Lookup[data, "AlgebraRole", None] === "MomentumMeasure" &&
        Lookup[data, "MomentumSpace", None] === momentum[[2]] &&
        coefficientDomainToOrdinary[Lookup[data, "Dimension", None]] ===
          coefficientDomainToOrdinary[dimension]], Return[None]];
  kernel = wolframInvariantMeasureKernel[input["Expression"], measure];
  If[kernel === $Failed, Return[None]];
  factors = If[Head[kernel] === IRProduct, kernel[[1]], {kernel}];
  integrals = Cases[kernel, _IRDeclaredIntegral, {0, Infinity}];
  If[Length[integrals] > 1, Return[None]];
  If[integrals =!= {},
    integral = First[integrals];
    If[! MemberQ[factors, integral], Return[None]];
    {variables, domains, kernel, properties} = List @@ integral;
    If[! MatchQ[variables, {__Symbol}] ||
        Lookup[properties, "Measure", None] =!= "Lebesgue" ||
        Lookup[properties, "AnalyticContinuation", None] =!=
          "MeromorphicContinuationFromJointConvergenceDomain" ||
        ! FreeQ[{domains, properties}, momentum], Return[None]];
    factors = Append[loopScalarRemoveFactorOnce[factors, integral], kernel]];
  kernel = canonicalizeIRProduct[factors];
  (* IROnShellDelta[p, m] is delta(p.p - m^2). A linear denominator v.x +- i0
     rescales with v.x: a positive factor leaves its prescription unchanged,
     so each one is a scalar object carrying the weight of its linear form. *)
  kernel = kernel /. IROnShellDelta[p_, m_] :> IRDelta[IRSum[{
    IRScalarProduct[FirstCase[p, IRMomentum[_, space_IRAlgebraSpace] :> space, momentum[[2]],
      {0, Infinity}], p, p], IRProduct[{IRScalar[-1], IRPower[m, IRScalar[2]]}]}]];
  denominators = DeleteDuplicates@Cases[kernel,
    t : IRTensor[_, {}, {_, _, IRPolePrescription[s_ /; s =!= 0]}, data_Association] /;
      Lookup[data, "AlgebraRole", None] === "LinearDenominator" &&
        Lookup[data, "TensorSpace", None] === momentum[[2]], {0, Infinity}];
  denominatorSymbols = Table[Unique["EFTrix`Private`linearDenominator$", {Temporary}],
    Length[denominators]];
  kernel = kernel /. Thread[denominators -> (IRScalar /@ denominatorSymbols)];
  assumptions = Lookup[input, "Assumptions", True] && And @@
    Lookup[Lookup[input, "AnalyticContext", <||>], "Conditions", {}];
  native = wolframScalarIntegralData[kernel, variables, assumptions];
  If[native === None || FailureQ[native], Return[native]];
  conditional=analyticIntegralKernel[native["Expression"],variables,domains,native["Conditions"]];
  If[conditional===None || FailureQ[conditional],Return[conditional]];
  validity=Last[conditional];
  boundScalars=Join[First/@Select[native["RestoreRules"],!FreeQ[Last[#],momentum]&],denominatorSymbols];
  If[!FreeQ[validity,Alternatives@@boundScalars],Return[None]];
  native=Join[native,<|"Expression"->First[conditional],"Conditions"->(native["Conditions"]&&validity)|>];
  directions = DeleteDuplicates@Cases[{native["RestoreRules"], denominators},
    IRMomentum[_IRLightConeDirection, space_] /; space === momentum[[2]], Infinity];
  If[Length[directions] =!= 2, Return[None]];
  gram = Table[coefficientDomainToOrdinary[ReduceLorentzAlgebraIR[
    IRScalarProduct[momentum[[2]], left, right]]], {left, directions}, {right, directions}];
  normalization = gram[[1, 2]];
  If[gram[[1, 1]] =!= 0 || gram[[2, 2]] =!= 0 || gram[[2, 1]] =!= normalization ||
      ! TrueQ[FullSimplify[Element[normalization, Reals] && normalization != 0,
        Assumptions -> assumptions]], Return[None]];
  weights = wolframInvariantMomentumWeight[Last[#], momentum, directions] & /@
    native["RestoreRules"];
  denominatorWeights = wolframInvariantLinearWeight[ReduceLorentzAlgebraIR[
    IRScalarProduct[momentum[[2]], #[[3, 1]], #[[3, 2]]]], momentum, directions] & /@ denominators;
  If[MemberQ[Join[weights, denominatorWeights], None], Return[None]];
  regulators = Union@Flatten[analyticExpressionScalarSymbols /@
    input["Parameters"]["Declarations"]["Regulators"]];
  If[Intersection[regulators, analyticExpressionScalarSymbols[dimension]] === {}, Return[None]];
  If[! FreeQ[native["Expression"],
      f : (_DiracDelta | _HeavisideTheta | _UnitStep | _Sign | _Abs | _Re | _Im |
        _Conjugate | _Arg) /; ! FreeQ[f, Alternatives @@ regulators]], Return[None]];
  <|"Operation" -> "InvariantMomentumIntegral", "Expression" -> native["Expression"],
    "Coordinates" -> variables, "Domains" -> domains, "ParameterMeasure" -> properties,
    "ScalarWeights" -> Join[Thread[(First /@ native["RestoreRules"]) -> weights],
      Thread[denominatorSymbols -> denominatorWeights]],
    "ScalarObjects" -> Join[native["RestoreRules"], Thread[denominatorSymbols -> denominators]],
    "Dimension" -> dimension,
    "MomentumDomain" -> record["Domain"], "NullGramMatrix" -> gram,
    "Regulators" -> regulators, "Conditions" -> native["Conditions"],"ResultConditions"->validity,
    "EFTrixSource" -> FileNameJoin[{$EFTrixKernelDirectory, "EFTrix.wl"}]|>
];
