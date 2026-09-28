(* Consume full supported momentum kernels and explicit scalar parameter
   integrals after source reconstruction.
   Their measure, convergence domain and continuation are supplied by the
   representation that introduced them. The general symbolic engine receives
   the complete parameter kernel in its native scalar representation. *)
ClearAll[symbolicIntegrationPrepare, symbolicIntegrationEvaluate,
  symbolicIntegrationCombine,symbolicIntegrationResult];

DefineIntegralReduction["SymbolicIntegration", <|
  "Context" -> <|"AnalyticBackend" -> wolframAnalyticBackendValidation|>,
  "Priority" -> 15,
  "Prepare" -> symbolicIntegrationPrepare,
  "Evaluate" -> symbolicIntegrationEvaluate
|>];

(* Finite linearity on identical domains does not change the integration
   order. Alpha-rename only bound variables, factor common outer objects
   (including the still unperformed momentum measure), and give the engine
   the sum of the kernels together with their actual coefficients. *)
symbolicIntegrationCombine[IRProduct[factors_List]] :=
  canonicalizeIRProduct[symbolicIntegrationCombine /@ factors];
symbolicIntegrationCombine[expression_IRSum] := Module[
  {terms, variables, records, groups},
  terms = If[MatchQ[expression, IRSum[_List]], expression[[1]], {expression}];
  variables = Table[Unique["EFTrix`Private`parameter$",{Temporary}],
    Max[Prepend[Cases[expression, IRDeclaredIntegral[v_List, _, _, _] :> Length[v],
      {0, Infinity}], 0]]];
  records = Map[Function[term, Module[{factors, positions, integral, rename},
    factors = If[MatchQ[term, IRProduct[_List]], term[[1]], {term}];
    positions = Flatten@Position[factors,
      i_IRDeclaredIntegral /; FreeQ[i[[3]], _IRDeclaredIntegral], {1}];
    If[Length[positions] =!= 1, Return[<|"Term" -> term|>, Module]];
    integral = factors[[First[positions]]];
    rename=integralRenameDeclared[integral,Take[variables,Length[integral[[1]]]]];
    <|"Term" -> term, "Key" -> {Length[integral[[1]]], rename[[2]],rename[[4]]},
      "Integrand" -> rename[[3]],
      "Factors" -> Delete[factors, First[positions]]|>]], terms];
  groups = GatherBy[MapIndexed[Append[#1,"GroupKey"->
    If[KeyExistsQ[#1,"Key"],#1["Key"],First[#2]]]& ,records],#["GroupKey"]&];
  canonicalizeIRSum[Map[Function[group, Module[{common, coefficients, body, key},
    If[Length[group] === 1, Return[First[group]["Term"], Module]];
    key = First[group]["Key"];
    common = Fold[Intersection, Lookup[group, "Factors"]];
    coefficients = canonicalizeIRProduct[
      Fold[loopScalarRemoveFactorOnce, #["Factors"], common]] & /@ group;
    If[! AllTrue[coefficients,
        AssociationQ[wolframScalarIntegralData[#, Take[variables, key[[1]]], True]] &],
      Return[canonicalizeIRSum[Lookup[group, "Term"]], Module]];
    body = canonicalizeIRSum[MapThread[
      canonicalizeIRProduct[{#1, #2}] &, {coefficients, Lookup[group, "Integrand"]}]];
    canonicalizeIRProduct[Append[common,
      IRDeclaredIntegral[Take[variables, key[[1]]], key[[2]], body, key[[3]]]]]
  ]], groups]]
];
symbolicIntegrationCombine[expression_] := expression;

(* Keep completed inner integrations and express the remaining ordinary
   definite integrals in the existing scalar-integral representation. Native
   changes of coordinate have their Jacobian in the body; their measure is
   Lebesgue, with no inherited dimension assigned to a new coordinate. *)
symbolicIntegrationResult[expression_,properties_Association] := Module[{value},
  value=expression //. HoldPattern[Inactive[Integrate][body_,
      iterators:({_Symbol,_,_}..),options___Rule]] :> With[
    {its={iterators},opts=Association[{options}]},
    If[Complement[Keys[opts],{Assumptions,GenerateConditions}]=!={},
      Inactive[Integrate][body,iterators,options],
      IRDeclaredIntegral[First/@its,Rest/@its,body,
        Join[KeyTake[properties,{"AnalyticContinuation"}],
          <|"Measure"->"Lebesgue","ConvergenceConditions"->
            analyticConditionList[analyticDomainCondition[Lookup[opts,Assumptions,True]]]|>]]]];
  If[!FreeQ[value,_Inactive|_Integrate|_Sum|_SeriesData|_MellinTransform|_MellinConvolve|
      _InverseMellinTransform],None,value]
];

symbolicIntegrationPrepare[input_Association, context_Association] := Module[
  {integrals, rules = {}, branches = {}, assumptions, properties, scalar, native,
   momentumProblem,
   initialDomain, value, expression, remaining, valid, kernel},
  If[! KeyExistsQ[context, "AnalyticBackend"], Return[None]];
  expression = symbolicIntegrationCombine[input["Expression"]];
  If[FailureQ[expression], Return[expression]];
  momentumProblem = wolframInvariantMomentumData[Append[input, "Expression" -> expression]];
  If[FailureQ[momentumProblem], Return[momentumProblem]];
  If[AssociationQ[momentumProblem],
    value = wolframAnalyticRun[momentumProblem, context["AnalyticBackend"]];
    If[FailureQ[value], Return[value]];
    If[value =!= None, Return[<|"Expression" -> ibpSourceAnalyticExpression[value, {}],
      "BranchConventions" -> DeleteDuplicates@Join[
        Lookup[Cases[expression, IRDeclaredIntegral[_, _, _, p_] :> p, Infinity],
          "AnalyticContinuation", {}],
        {"MeromorphicDimensionallyRegularizedMomentumIntegral"}]|>]]];
  integrals = DeleteDuplicates@Cases[expression,
    integral_IRDeclaredIntegral /; FreeQ[integral[[3]], _IRDeclaredIntegral] :> integral,
    {0, Infinity}];
  Do[
    properties = integral[[4]];
    If[Lookup[properties, "Measure", None] =!= "Lebesgue" ||
        ! MatchQ[integral[[1]], {__Symbol}], Continue[]];
    assumptions = And @@ Join[{Lookup[input, "Assumptions", True]},
      Lookup[Lookup[input, "AnalyticContext", <||>], "Conditions", {}]];
    initialDomain = assumptions && And @@ Lookup[properties, "ConvergenceConditions", {}];
    native = wolframScalarIntegralData[integral[[3]], integral[[1]],
      {assumptions, initialDomain},integral[[2]]];
    If[FailureQ[native], Return[native, Module]];
    If[native === None, Continue[]];
    scalar = native["Expression"];
    {assumptions, initialDomain} = native["Conditions"];
    kernel=analyticIntegralKernel[scalar,integral[[1]],native["Domains"],assumptions];
    If[FailureQ[kernel],Return[kernel,Module]];
    If[kernel===None,Continue[]];
    {scalar,valid}=kernel;
    If[Block[{$Assumptions = True}, TrueQ[FullSimplify[Not[initialDomain]]]], Continue[]];
    value = wolframIntegrateParameters[scalar, integral[[1]], native["Domains"],
      If[KeyExistsQ[properties, "AnalyticContinuation"], initialDomain, assumptions]&&valid,
      context["AnalyticBackend"]];
    If[FailureQ[value], Return[value, Module]];
    If[value === None, Continue[]];
    value=symbolicIntegrationResult[value,properties];
    If[value===None,Continue[]];
    (* Only an explicitly declared continuation permits removing a convergence
       condition implied by the integral's initial domain. Other conditions
       from the engine remain part of the returned expression. *)
    If[FreeQ[value,_IRDeclaredIntegral] && KeyExistsQ[properties, "AnalyticContinuation"],
      value = FullSimplify[value, Assumptions -> initialDomain];
      AppendTo[branches, properties["AnalyticContinuation"]]];
    value = ibpSourceAnalyticExpression[ConditionalExpression[value,valid], native["RestoreRules"]];
    If[FailureQ[value], Return[value, Module]];
    If[integralSameBoundQ[integral,value],Continue[]];
    AppendTo[rules, integral -> value],
    {integral, integrals}];
  If[rules === {}, Return[None]];
  expression = canonicalizeIR[expression /. rules];
  If[FailureQ[expression], Return[expression]];
  remaining = Join[input, <|"Expression" -> expression,
    "Integration" -> Join[input["Integration"], <|"DeclaredSubintegrals" ->
      DeleteDuplicates@Cases[expression, _IRDeclaredIntegral, {0, Infinity}]|>]|>];
  If[remaining["Integration"]["Variables"] === {} &&
      remaining["Integration"]["DeclaredSubintegrals"] === {} &&
      remaining["ResidualConstraints"] === {} && remaining["CutCount"] === 0 &&
      remaining["Integration"]["SupportFactors"] === {},
    Return[<|"Expression" -> expression, "BranchConventions" -> DeleteDuplicates[branches]|>]];
  <|"Remainder" -> remaining, "BranchConventions" -> DeleteDuplicates[branches]|>
];

symbolicIntegrationEvaluate[prepared_Association] :=
  If[KeyExistsQ[prepared, "Expression"],
    IntegralReductionValue[prepared["Expression"],
      <|"BranchConventions" -> prepared["BranchConventions"]|>],
    IntegralReductionRemainder[prepared["Remainder"],
      <|"BranchConventions" -> prepared["BranchConventions"]|>]];
