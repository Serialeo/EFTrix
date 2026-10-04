(* Differential line. Explicit entry only; never selected by Symbolic. *)

ClearAll[ibpConstantBoundaryRules];
ibpConstantBoundaryRules[problem_IBPReductionProblemIR, masters_List] := Module[
  {data = problem[[2]], momenta, powers, variables, candidates = {}, coefficients, solved},
  momenta = Join[data["LoopMomenta"], data["ExternalMomenta"]];
  powers = ibpIntegralEffectivePowers[#, data] & /@ masters;
  variables = Select[data["Parameters"], ! FreeQ[data["Propagators"], #] &&
    FreeQ[{Last /@ data["ScalarProducts"], powers, data["CutEnergyMomenta"]}, #] &];
  Do[
    If[data["Cut"][[i]] =!= 0 || AllTrue[powers, #[[i]] === 0 &], Continue[]];
    coefficients = Last /@ Select[CoefficientRules[Expand[data["Propagators"][[i]]], momenta],
      Total[Take[First[#], Length[data["LoopMomenta"]]]] > 0 &];
    If[coefficients === {}, Continue[]];
    Do[
      solved = Quiet@Solve[Thread[coefficients == 0], variable];
      If[MatchQ[solved, {{_Rule} ..}], candidates = Join[candidates, Flatten[solved, 1]]],
      {variable, variables}],
    {i, Length[data["Propagators"]]}];
  DeleteDuplicates[candidates]
];


(* Exact symbolic DE solving in the current Wolfram runtime. Equations and
   boundary equations are transient mathematical expressions, not an IR or a
   saved stage. DSolveValue receives the original system; its general solution
   is fixed by all original boundary equations using the same symbolic engine,
   and the fixed solution is used as returned, without substitution back into
   the equations. This adapter neither expands regulators nor implements an
   ODE algorithm.

   Return the explicit values in dependent-variable order, None when the
   backend leaves mathematics unresolved, or Failure for an actual error.
   No basis transformation is invoked without an actual need for it. *)
ClearAll[ibpExactDESolutionQ, ibpExactDEIdentity,
  ibpExactDEFunctionRules, ibpExactDEFiniteQ, ibpExactDELimitRelation,
  ibpExactDEBoundaryLimit, ibpExactDEWithLimits, ibpExactDESolve,
  ibpExactDEFitConstants, ibpExactDECoordinates, ibpExactDEIndependentBlocks,
  ibpExactDEOperationVariables, ibpExactDEOperationReadyQ,
  ibpExactDEOperationData, ibpExactDEBoundaryOperationData,
  ibpSolveExactDifferentialEquations];

ibpExactDESolutionQ[values_List, count_Integer, permitted_List] :=
  Length[values] === count &&
    AllTrue[values, completedFamilyIntegralExpressionQ] &&
    FreeQ[values, _Real | _C | _Integrate | _Sum | _DSolve | _DSolveValue |
      _DifferentialRoot | _InterpolatingFunction | _SeriesData | _Inactive |
      _Function | _Derivative | _IRDeclaredIntegral] &&
    ContainsAll[permitted, analyticExpressionScalarSymbols[values]];
ibpExactDESolutionQ[_, _, _] := False;

ibpExactDEIdentity[equations_List, assumptions_] := Block[{$Assumptions = True},
  FullSimplify[And @@ equations, Assumptions -> assumptions]
];

(* A local evaluator is shared by all blocks, coordinate changes and constant
   fitting of ONE solve. Exact keys retain the expression, variable, endpoint,
   ordered options and full assumptions. No values or keys are installed in
   global symbols or persisted. *)
ibpExactDEWithLimits[body_Function] := Module[{cache=<||>, limit, tag},
  tag=Unique["EFTrix`Private`limitFailure$",{Temporary}];
  limit[value_,rule_Rule,options_List,assumptions_] := Module[{key,result},
    key=HoldComplete[value,rule,options,assumptions];
    If[KeyExistsQ[cache,key],Return[cache[key]]];
    result=Block[{$Assumptions=True},ibpExactDEBoundaryLimit[value,rule,options,assumptions]];
    If[FailureQ[result],Throw[result,tag]];
    If[MemberQ[{$Failed,$Aborted},result],Throw[Failure["ExactDifferentialLimitFailed",<||>],tag]];
    AssociateTo[cache,key->result];result
  ];
  WithCleanup[Catch[body[limit],tag],Clear[limit,cache]]
];

ibpExactDEFunctionRules[functions_List, variables_List, values_List] := MapThread[
  Function[{f, value}, f -> Function[Evaluate[variables], Evaluate[value]]],
  {functions, values}];

ibpExactDEFiniteQ[value_] := completedFamilyIntegralExpressionQ[value] &&
  FreeQ[value, _DirectedInfinity | Indeterminate | _Limit | _ConditionalExpression |
    _Piecewise | _Inactive];

(* Preserve a signed parameter power outside a strictly positive coordinate
   factor. Native Limit otherwise combines the two and can demand a positive
   parameter even when the original principal branch also covers negative
   parameters. The positivity is established in the supplied interior domain.
   Regularized hypergeometric notation separates parameter Gamma factors from
   the coordinate limit; this is an exact normalization, not a series. *)
ibpExactDEBoundaryLimit[value_, rule_Rule, options_List, assumptions_] := Module[
  {variable = First[rule], domain, normalize, expression, terms, values, evaluate},
  domain = And @@ Select[If[Head[assumptions] === And,
    List @@ assumptions, {assumptions}], FreeQ[#, variable] &];
  normalize[base_, power_] := Module[{factors = Factor[base], coefficient, kernel},
    factors = If[Head[factors] === Times, List @@ factors, {factors}];
    coefficient = Times @@ Select[factors, FreeQ[#, variable] &];
    kernel = Times @@ Select[factors, ! FreeQ[#, variable] &];
    If[TrueQ[Simplify[kernel < 0, Assumptions -> assumptions]],
      coefficient = -coefficient; kernel = -kernel];
    If[TrueQ[Simplify[kernel > 0, Assumptions -> assumptions]],
      coefficient^power kernel^power, base^power]];
  expression = value /. HoldPattern[Power[base_, power_]] /;
    ! FreeQ[base, variable] :> normalize[base, power];
  expression = expression /. {
    HoldPattern[Hypergeometric2F1[a_, b_, c_, x_]] :>
      Gamma[c] Hypergeometric2F1Regularized[a, b, c, x],
    HoldPattern[HypergeometricPFQ[a_List, b_List, x_]] :>
      Times @@ (Gamma /@ b) HypergeometricPFQRegularized[a, b, x]};
  evaluate[term_] := Module[{factors, coefficient, kernel},
    factors = If[Head[term] === Times, List @@ term, {term}];
    coefficient = Times @@ Select[factors, FreeQ[#, variable] &];
    kernel = Times @@ Select[factors, ! FreeQ[#, variable] &];
    coefficient Limit[kernel, rule, Sequence @@ options,
      GenerateConditions -> True, Assumptions -> domain]];
  terms = If[Head[expression] === Plus, List @@ expression, {expression}];
  values = evaluate /@ terms;
  If[AllTrue[values, ibpExactDEFiniteQ], Total[values],
    Limit[expression, rule, Sequence @@ options,
      GenerateConditions -> True, Assumptions -> domain]]
];

(* Fitting a finite boundary must allow divergent homogeneous modes to
   cancel. Only use linearity of Limit when every coefficient limit is finite.
   Otherwise divide the WHOLE affine combination by a divergent coefficient.
   Native Limit must establish that its reciprocal tends to zero and that all
   normalized coefficients have finite limits. The resulting equation is a
   necessary condition, including cancellations between modes of equal order;
   substitute it and repeat on the original, unscaled boundary. No asymptotic
   truncation or hand-written special-function identity is used. *)
ibpExactDELimitRelation[equation_Equal, symbols_List, assumptions_, limitEvaluator_] := Module[
  {left = equation[[1]], right = equation[[2]], value, rule, options, domain,
   coefficients, limits, scale, normalized, limit, residual, offset, relation = None},
  If[FreeQ[equation, _Inactive], Return[equation]];
  If[Head[left] =!= Inactive[Limit] && Head[right] === Inactive[Limit],
    {left, right} = {right, left}];
  If[Head[left] =!= Inactive[Limit] || ! FreeQ[right, _Inactive], Return[None]];
  {value, rule} = Take[List @@ left, 2]; options = Drop[List @@ left, 2];
  If[! MatchQ[rule, _Symbol -> _] || ! FreeQ[right, First[rule]], Return[None]];
  residual = value - right;
  (* An unevaluated quadrature is not a function whose endpoint behavior
     Limit knows. Keep this boundary pending while other boundaries fix
     constants; if quadratures remain, the caller evaluates them first. *)
  If[! FreeQ[residual, Inactive[Integrate] | Inactive[Sum]], Return[None]];
  If[symbols === {},
    domain = And @@ Select[If[Head[assumptions] === And,
      List @@ assumptions, {assumptions}], FreeQ[#, First[rule]] &];
    limit = Block[{$Assumptions = True},
      Simplify[limitEvaluator[residual, rule, options, assumptions],
        Assumptions -> domain]];
    Return[If[ibpExactDEFiniteQ[limit], limit == 0, None]]];
  If[! PolynomialQ[residual, symbols] ||
      ! AllTrue[CoefficientRules[residual, symbols], Total[First[#]] <= 1 &],
    Return[None]];
  coefficients = Together[Coefficient[residual, #]] & /@ symbols;
  offset = residual /. Thread[symbols -> 0];
  coefficients = Prepend[coefficients, offset];
  domain = And @@ Select[If[Head[assumptions] === And,
    List @@ assumptions, {assumptions}], FreeQ[#, First[rule]] &];
  limit[expression_] := Block[{$Assumptions = True},
    Simplify[limitEvaluator[expression, rule, options, assumptions],
      Assumptions -> domain]];
  limits = limit /@ coefficients;
  If[AllTrue[limits, ibpExactDEFiniteQ],
    Return[First[limits] + Rest[limits].symbols == 0]];
  Do[
    If[ibpExactDEFiniteQ[limits[[i]]], Continue[]];
    scale = coefficients[[i]];
    If[! TrueQ[Simplify[Abs[limits[[i]]], Assumptions -> domain] === Infinity] &&
        ! TrueQ[limit[1/scale] === 0], Continue[]];
    normalized = MapIndexed[If[First[#2] === i, 1,
      If[ibpExactDEFiniteQ[limits[[First[#2]]]], 0,
        limit[Cancel[#1/scale]]]] &, coefficients];
    If[AllTrue[normalized, ibpExactDEFiniteQ],
      relation = (First[normalized] + Rest[normalized].symbols == 0); Break[]],
    {i, Length[coefficients]}];
  relation
];
ibpExactDELimitRelation[equation : (True | False), _, _, _] := equation;

(* Return {constant rules, remaining parameter condition}. Eliminating the
   last constant does not consume the remaining boundary equations: they may
   restrict parameters, contradict one another, or still contain a limit or
   quadrature that the caller must evaluate. *)
ibpExactDEFitConstants[boundaries_List,symbols_List,assumptions_] :=
  ibpExactDEWithLimits[Function[limit,
    ibpExactDEFitConstants[boundaries,symbols,assumptions,limit]]];
ibpExactDEFitConstants[boundaries_List, symbols_List, assumptions_, limit_] := Module[
  {relation, search, cache = <||>, unresolved = False, branches, condition, tag},
  tag = Unique["EFTrix`Private`deBoundaryFailure$", {Temporary}];
  relation[equation_, remaining_, domain_] := Module[{active, key, value},
    active = Select[remaining, ! FreeQ[equation, #] &];
    key = HoldComplete[equation, active, domain];
    If[KeyExistsQ[cache, key], Return[cache[key]]];
    value = ibpExactDELimitRelation[equation, active, domain, limit];
    AssociateTo[cache, key -> value]; value
  ];
  (* Each affine pivot has a nonzero and a zero-coefficient parameter branch.
     Keeping both avoids treating a failed generic Solve pivot as a proof of
     inconsistency. The original boundary rows are reconsidered on every
     branch after each constant substitution. *)
  search[remaining_, rules_, parameterCondition_, skipped_] := Module[
    {domain = assumptions && parameterCondition, current, relations, known,
     candidate, row, variable, coefficient, offset, step, nonzero = {},
     zero = {}, fixed, extra, cleaned, resolvedCondition},
    If[! analyticDomainConsistentQ[domain], Return[{}]];
    current = boundaries /. rules;
    relations = relation[#, remaining, domain] & /@ current;
    known = Block[{$Assumptions = True},
      Simplify[DeleteCases[relations, None], Assumptions -> domain]];
    If[MemberQ[known, False], Return[{}]];
    If[remaining === {},
      If[MemberQ[relations, None], unresolved = True; Return[{}]];
      resolvedCondition = Block[{$Assumptions = True},
        Simplify[parameterCondition && And @@ known, Assumptions -> assumptions]];
      If[resolvedCondition === False, Return[{}]];
      If[! analyticConditionStructureQ[resolvedCondition],
        unresolved = True; Return[{}]];
      Return[{{rules, resolvedCondition}}]];
    candidates = {};
    Do[
      row = known[[i]];
      If[MatchQ[row, _Equal] &&
          PolynomialQ[row[[1]] - row[[2]], remaining] &&
          AllTrue[CoefficientRules[row[[1]] - row[[2]], remaining],
            Total[First[#]] <= 1 &],
        Do[
          coefficient = Coefficient[row[[1]] - row[[2]], variable];
          If[coefficient =!= 0 && ! MemberQ[skipped, {i, variable}],
            AppendTo[candidates, {i, variable, coefficient,
              (row[[1]] - row[[2]]) /. variable -> 0}]],
          {variable, remaining}]],
      {i, Length[known]}];
    If[candidates =!= {},
      candidates = SortBy[candidates,
        If[TrueQ[Simplify[#[[3]] != 0, Assumptions -> domain]], 0, 1] &];
      candidate = First[candidates];
      {row, variable, coefficient, offset} = candidate;
      If[analyticDomainConsistentQ[domain && coefficient != 0],
        step = variable -> Together[-offset/coefficient];
        nonzero = search[DeleteCases[remaining, variable],
          Join[rules /. step, {step}],
          parameterCondition && coefficient != 0, {}]];
      If[analyticDomainConsistentQ[domain && coefficient == 0],
        zero = search[remaining, rules, parameterCondition && coefficient == 0,
          Append[skipped, {row, variable}]]];
      Return[Join[nonzero, zero]]];
    If[known === {} || FreeQ[known, Alternatives @@ remaining],
      unresolved = True; Return[{}]];
    (* Non-affine relations retain the existing symbolic fallback. Its
       conditions are carried into the same boundary-solving problem. *)
    fixed = Solve[And @@ known, remaining, MaxExtraConditions -> All];
    If[fixed === $Failed || FailureQ[fixed],
      Throw[Failure["ExactDifferentialBoundarySolveFailed",
        <|"Result" -> fixed|>], tag]];
    (* This API returns one value per DE function. Distinct roots on the
       same parameter domain leave the boundary problem underdetermined. *)
    If[! MatchQ[fixed, {{__Rule}}], unresolved = True; Return[{}]];
    fixed = First[fixed];
    extra = And @@ Cases[fixed, ConditionalExpression[_, c_] :> c, Infinity];
    cleaned = fixed /. ConditionalExpression[value_, _] :> value;
    If[! AllTrue[First /@ cleaned, MemberQ[remaining, #] &],
      unresolved = True; Return[{}]];
    search[Complement[remaining, First /@ cleaned],
      Join[rules /. cleaned, cleaned], parameterCondition && extra, {}]
  ];
  WithCleanup[
    branches = Catch[search[symbols, {}, True, {}], tag];
    If[FailureQ[branches], Return[branches]];
    If[branches === {},
      Return[If[unresolved, None,
        Failure["InconsistentDifferentialBoundary", <||>]]]];
    If[Length[branches] === 1, Return[First[branches]]];
    condition = Block[{$Assumptions = True},
      Simplify[Or @@ (Last /@ branches), Assumptions -> assumptions]];
    {Table[symbol -> Piecewise[Table[
        {symbol /. branch[[1]], branch[[2]]}, {branch, branches}], 0],
      {symbol, symbols}], condition},
    Clear[relation, search, cache]]
];

(* Translate a finite one-sided boundary to the origin, keeping its interior
   side positive. This is an exact affine coordinate change of the supplied
   problem, not a choice of homogeneous solution or a new boundary. It lets
   DSolve choose its native special-function basis at the actual boundary. *)
ibpExactDECoordinates[equations_List, functions_List, variables_List,
    boundaries_List, assumptions_] := Module[
  {eqs = equations, fs = functions, vs = variables, domain = assumptions,
   bs = boundaries, anchors, anchor, sign, x, t, rules, inverse = {}, direction},
  If[Length[variables] === 1,
    x = First[variables];
    anchors = Cases[boundaries,
      HoldPattern[Inactive[Limit][_, rule_Rule, options___Rule]] /;
        First[rule] === x && FreeQ[Last[rule], x] && ibpExactDEFiniteQ[Last[rule]] :>
        {Last[rule], Lookup[Association[options], Direction, "TwoSided"]}, Infinity];
    anchors = Select[anchors, MemberQ[{"FromAbove", "FromBelow", 1, -1}, Last[#]] &];
    If[anchors =!= {},
      {anchor, sign} = First[anchors];
      sign = If[MemberQ[{"FromBelow", 1}, sign], -1, 1];
      If[anchor === 0 && sign === 1,
        Return[{equations, functions, variables, boundaries, assumptions, {}}]];
      t = Unique["EFTrix`Private`deCoordinate$",{Temporary}];
      fs = Table[Unique["EFTrix`Private`deFunction$",{Temporary}], Length[functions]];
      rules = ibpExactDEFunctionRules[functions, {x}, (#[sign * (x - anchor)] &) /@ fs];
      eqs = Simplify[(eqs /. rules) /. x -> anchor + sign t];
      direction[value_] := If[sign === 1, value, value /. {
        "FromAbove" -> "FromBelow", "FromBelow" -> "FromAbove", 1 -> -1, -1 -> 1}];
      bs = (bs /. rules) /. HoldPattern[Inactive[Limit][value_, rule_Rule,
          options___Rule]] /; First[rule] === x :>
        Inactive[Limit][value /. x -> anchor + sign t,
          t -> sign * (Last[rule] - anchor), Sequence @@ ({options} /.
            HoldPattern[Direction -> d_] :> (Direction -> direction[d]))];
      bs = bs /. x -> anchor + sign t;
      domain = Simplify[domain /. x -> anchor + sign t];
      vs = {t}; inverse = {t -> sign * (x - anchor)}]];
  {eqs, fs, vs, bs, domain, inverse}
];

(* Native graph decomposition of an explicit first-order system. A block is
   solved separately only when no supplied boundary couples it to another
   block. Otherwise DSolve receives the entire system and the constants are
   fitted together. Edges point from an equation to the functions it needs,
   so ConnectedComponents returns dependencies before their consumers. *)
ibpExactDEIndependentBlocks[equations_List, functions_List, variables_List,
    boundaries_List] := Module[{derivatives, rhs, edges, blocks, positions, uses},
  If[Length[variables] =!= 1 || Length[equations] =!= Length[functions] ||
      ! AllTrue[equations, MatchQ[#, _Equal] &], Return[{}]];
  derivatives = (Derivative[1][#][First[variables]] &) /@ functions;
  If[Sort[First /@ equations] =!= Sort[derivatives], Return[{}]];
  positions = (First@FirstPosition[First /@ equations, #] &) /@ derivatives;
  rhs = Last /@ equations[[positions]];
  If[! FreeQ[rhs, _Derivative], Return[{}]];
  edges = Flatten[Table[If[FreeQ[rhs[[i]], functions[[j]]], {},
    {DirectedEdge[i, j]}], {i, Length[functions]}, {j, Length[functions]}], 2];
  blocks = ConnectedComponents[Graph[Range[Length[functions]], edges,
    DirectedEdges -> True]];
  If[Length[blocks] < 2, Return[{}]];
  uses = Function[boundary, Select[Range[Length[functions]],
    ! FreeQ[boundary, functions[[#]]] &]] /@ boundaries;
  If[! AllTrue[uses, Function[indices,
      AnyTrue[blocks, ContainsAll[#, indices] &]]], Return[{}]];
  ({#, positions[[#]]} &) /@ blocks
];

(* An exact operation may contain an unknown DE function and still be
   immediately evaluable when that function is constant with respect to all
   of the operation's bound variables, e.g. Integrate[f[0],{u,0,1}]. Do not
   send a genuine integral equation such as Integrate[f[u],...] to an
   unlimited symbolic integrator merely to discover that it is unresolved. *)
ibpExactDEOperationVariables[operation_] := Module[{parts, iterators},
  parts = Rest[List @@ operation];
  iterators = Select[parts, ! MatchQ[#, _Rule | _RuleDelayed] &];
  DeleteDuplicates@Flatten[Map[Function[iterator,
    Which[
      MatchQ[iterator, {_Symbol, ___}], {First[iterator]},
      MatchQ[iterator, Element[_Symbol | {__Symbol}, _]],
        Cases[iterator[[1]], _Symbol, {0, Infinity}],
      MatchQ[iterator, _Symbol], {iterator},
      True, {}
    ]], iterators]]
];

ibpExactDEOperationReadyQ[operation_, functions_List] := Module[
  {variables, body, applications, derivatives, cleaned},
  If[functions === {}, Return[True]];
  variables = ibpExactDEOperationVariables[operation];
  body = First[List @@ operation];
  derivatives = Cases[body,
    HoldPattern[Derivative[__][f_Symbol][args___]] /;
      MemberQ[functions, Unevaluated[f]] :> {args},
    {0, Infinity}];
  applications = Cases[body,
    HoldPattern[f_Symbol[args___]] /;
      MemberQ[functions, Unevaluated[f]] :> {args},
    {0, Infinity}];
  If[AnyTrue[Join[derivatives, applications],
      ! FreeQ[#, Alternatives @@ variables] &], Return[False]];
  (* DE dependent-function symbols are fresh inert symbols by construction.
     Direct structural replacement is therefore safer than HoldComplete here:
     HoldComplete intentionally prevents Cases/ReplaceAll from descending. *)
  cleaned = body /.
    HoldPattern[Derivative[__][f_Symbol][___]] /;
      MemberQ[functions, Unevaluated[f]] :> 1 /.
    HoldPattern[f_Symbol[___]] /;
      MemberQ[functions, Unevaluated[f]] :> 1;
  FreeQ[cleaned, Alternatives @@ functions]
];

(* Exact operations that are ready are consumed with one request-local
   evaluator. Conditions returned by them remain part of the solution domain.
   The optional function list is used only before a DE solution is known; after
   substitution it is empty and every actual residual operation is eligible. *)
ibpExactDEOperationData[value_, assumptions_, operationEvaluator_, functions_List : {}] := Module[
  {condition = True, walk, evaluated, data, result, failure},
  walk[expression_] := Module[{head = Head[expression]},
    Which[
      AtomQ[expression], expression,
      head === ConditionalExpression,
        condition = condition && expression[[2]];
        If[! analyticDomainConsistentQ[assumptions && condition],
          Return[Failure["InconsistentDifferentialOperationDomain", <||>], Module]];
        walk[expression[[1]]],
      MemberQ[{Inactive[Integrate], Inactive[Sum]}, head],
        If[functions =!= {} && ! ibpExactDEOperationReadyQ[expression, functions],
          Return[expression, Module]];
        evaluated = operationEvaluator[expression, assumptions && condition];
        If[FailureQ[evaluated], Return[evaluated, Module]];
        data = analyticConditionalData[evaluated];
        condition = condition && data[[2]];
        If[! analyticDomainConsistentQ[assumptions && condition],
          Return[Failure["InconsistentDifferentialOperationDomain", <||>], Module]];
        data[[1]],
      head === Function, expression,
      True, Map[walk, expression]
    ]
  ];
  result = walk[value];
  failure = FirstCase[result, item_Failure :> item, None, Infinity];
  If[FailureQ[failure], Return[failure]];
  condition = Block[{$Assumptions = True},
    Simplify[condition, Assumptions -> assumptions]];
  If[condition === False || ! analyticDomainConsistentQ[assumptions && condition],
    Failure["InconsistentDifferentialOperationDomain", <||>],
    {result, condition}
  ]
];

(* A boundary Limit itself stays inactive until the solution has been inserted
   and its one-sided limit is evaluated. Its body may nevertheless contain an
   exact integral or sum that is ready under the same dependency rule. *)
ibpExactDEBoundaryOperationData[boundaries_List, assumptions_, operationEvaluator_,
    functions_List : {}] := Module[
  {condition = True, walk, evaluated, data, result, failure},
  walk[expression_] := Module[{head = Head[expression], parts, value},
    Which[
      AtomQ[expression], expression,
      head === ConditionalExpression,
        condition = condition && expression[[2]];
        If[! analyticDomainConsistentQ[assumptions && condition],
          Return[Failure["InconsistentDifferentialOperationDomain", <||>], Module]];
        walk[expression[[1]]],
      MemberQ[{Inactive[Integrate], Inactive[Sum]}, head],
        If[functions =!= {} && ! ibpExactDEOperationReadyQ[expression, functions],
          Return[expression, Module]];
        evaluated = operationEvaluator[expression, assumptions && condition];
        If[FailureQ[evaluated], Return[evaluated, Module]];
        data = analyticConditionalData[evaluated];
        condition = condition && data[[2]];
        If[! analyticDomainConsistentQ[assumptions && condition],
          Return[Failure["InconsistentDifferentialOperationDomain", <||>], Module]];
        data[[1]],
      head === Inactive[Limit],
        parts = List @@ expression;
        value = walk[First[parts]];
        If[FailureQ[value], Return[value, Module]];
        head @@ Prepend[Rest[parts], value],
      head === Function, expression,
      True, Map[walk, expression]
    ]
  ];
  result = walk /@ boundaries;
  failure = FirstCase[result, item_Failure :> item, None, Infinity];
  If[FailureQ[failure], Return[failure]];
  condition = Block[{$Assumptions = True},
    Simplify[condition, Assumptions -> assumptions]];
  If[condition === False || ! analyticDomainConsistentQ[assumptions && condition],
    Failure["InconsistentDifferentialOperationDomain", <||>],
    {result, condition}
  ]
];

ibpSolveExactDifferentialEquations[equations_List, functions : {__Symbol},
    variables : {__Symbol}, boundaries_List, assumptions_, operationEvaluator_] :=
  Module[{equationData,boundaryData,condition,domain,values},
    If[!DuplicateFreeQ[Join[functions,variables]] ||
        !AllTrue[Join[equations,boundaries],MatchQ[#,_Equal|True|False]&] ||
        !FreeQ[{equations,boundaries,assumptions},_Real] ||
        !analyticConditionStructureQ[assumptions],
      Return[Failure["InvalidExactDifferentialEquations",<||>]]];
    If[TrueQ[ibpExactDEIdentity[{Not[assumptions]},True]],
      Return[Failure["InconsistentDifferentialDomain",<||>]]];
    (* Consume every exact integral/sum that the symbolic engine can actually
       simplify on the supplied mathematics. An operation involving an
       unknown function is not assumed known: if the engine cannot reduce it,
       the inactive operation survives and the DE remains honestly unresolved.
       Conditions generated under an inactive boundary Limit are retained. *)
    equationData=ibpExactDEOperationData[
      equations,assumptions,operationEvaluator,functions];
    If[FailureQ[equationData],Return[equationData]];
    boundaryData=ibpExactDEBoundaryOperationData[
      boundaries,assumptions&&Last[equationData],operationEvaluator,functions];
    If[FailureQ[boundaryData],Return[boundaryData]];
    condition=Last[equationData]&&Last[boundaryData];
    domain=assumptions&&condition;
    If[!analyticDomainConsistentQ[domain],Return[Failure["InconsistentDifferentialDomain",<||>]]];
    values=ibpExactDEWithLimits[Function[limit,ibpExactDESolve[
      First[equationData],functions,variables,First[boundaryData],
      domain,operationEvaluator,limit]]];
    If[values===None || FailureQ[values],Return[values]];
    condition=Block[{$Assumptions=True},Simplify[condition,Assumptions->assumptions]];
    If[condition===True,values,Map[If[#===None,None,ConditionalExpression[#,condition]]&,values]]
  ];

ibpExactDESolve[equations_List, functions : {__Symbol},
    variables : {__Symbol}, boundaries_List, assumptions_, operationEvaluator_, limit_] := Module[
  {constants, values, permitted, replacements, general,
   parameters, symbols, fixed, blocks, blockFunctions,
   blockBoundaries, blockValues, solved = {},
   coordinates, needed, domain, externalFunctions, indices,
   workingAssumptions = assumptions, resultCondition = True, boundaryWork = boundaries,
   operationData, boundaryData, operationCondition},
  permitted = Complement[Union[variables,
    analyticExpressionScalarSymbols[{equations, boundaries, assumptions}]], functions];
  blocks = ibpExactDEIndependentBlocks[equations, functions, variables, boundaries];
  If[blocks =!= {},
    fixed = ibpExactDEFitConstants[
      Select[boundaries, FreeQ[#, Alternatives @@ functions] &], {}, assumptions, limit];
    If[fixed === None || FailureQ[fixed], Return[fixed]];
    resultCondition = Last[fixed];
    values = ConstantArray[None, Length[functions]];
    Do[
      blockFunctions = functions[[block[[1]]]];
      (* Parameter-only boundaries belong to every block, not to none. *)
      blockBoundaries = Select[boundaries, ! FreeQ[#, Alternatives @@ blockFunctions] ||
        FreeQ[#, Alternatives @@ functions] &];
      externalFunctions=Complement[functions,Join[blockFunctions,First/@solved]];
      If[!FreeQ[{equations[[block[[2]]]],blockBoundaries},Alternatives@@externalFunctions],Continue[]];
      blockValues = ibpExactDESolve[equations[[block[[2]]]] /. solved,
        blockFunctions, variables, blockBoundaries /. solved,
        assumptions && resultCondition,
        operationEvaluator, limit];
      If[FailureQ[blockValues],Return[Failure["ExactDifferentialBlockFailed",<|
        "Cause"->blockValues,"Values"->values|>],Module]];
      If[blockValues===None,Continue[]];
      indices=Select[Range[Length[blockValues]],blockValues[[#]]=!=None&];
      values[[block[[1]]]]=blockValues;
      solved=Join[solved,ibpExactDEFunctionRules[blockFunctions[[indices]],variables,blockValues[[indices]]]],
      {block,blocks}];
    (* Every returned block solved its own original rows and boundaries,
       including the exact functions of its completed dependencies. Do not
       throw those results away merely because an independent or dependent
       later block stayed open. *)
    Return[If[AllTrue[values,#===None&],None,
      If[resultCondition === True, values,
        Map[If[#===None,None,ConditionalExpression[#,resultCondition]]&,values]]]],
    (* Any exact operation still present here genuinely depends on this block's
       unknown function along its own bound variable. It is an integral/sum
       equation, not an ordinary DE for DSolve to guess at. Preserve it as a
       real remainder instead of launching an unbounded ineffective solve. *)
    If[! FreeQ[{equations,boundaries}, Inactive[Integrate] | Inactive[Sum]],
      Return[None]];
    coordinates = ibpExactDECoordinates[equations, functions, variables, boundaries, assumptions];
    If[Last[coordinates] =!= {},
      values = ibpExactDESolve[Sequence @@ Take[coordinates, 5], operationEvaluator, limit];
      If[values === None || FailureQ[values], Return[values]];
      (* The affine substitution transports the entire boundary problem,
         including its one-sided limits, without a branch choice. *)
      Return[values /. Last[coordinates]]];
    constants = Unique["EFTrix`Private`deConstant$",{Temporary}];
    (* A finite one-sided limit is not a point equation at a singularity.
       Solve the system once, retaining every homogeneous constant, then impose
       the supplied boundaries. A special solution alone cannot establish that
       those boundaries fix the solution uniquely. *)
    (* Drop only unrelated conjuncts during general-solution construction.
       Boundary fitting uses the full original domain. *)
    needed = analyticExpressionScalarSymbols[equations];
    domain = And @@ Select[If[Head[assumptions] === And, List @@ assumptions, {assumptions}],
      ContainsAll[needed, analyticExpressionScalarSymbols[#]] &];
    general = Block[{$Assumptions = True}, DSolveValue[equations,
      (Apply[#, variables] &) /@ functions,
      If[Length[variables] === 1, First[variables], variables],
      Assumptions -> domain, GeneratedParameters -> constants]];
    (* DSolve may leave quadratures inactive. Fix their coefficients from the
       boundary before asking the same engine to evaluate what remains. Only
       the final explicit expression is subject to the completed contract. *)
    If[ListQ[general], general = Simplify[general, Assumptions -> workingAssumptions]];
    If[general === $Failed || FailureQ[general],
      Return[Failure["ExactDifferentialBackendFailed", <|"Result" -> general|>]]];
    If[! ListQ[general] || Length[general] =!= Length[functions], Return[None]];
    parameters = DeleteDuplicates[Cases[general, constants[_Integer], Infinity]];
    symbols = Table[Unique["EFTrix`Private`deBoundaryConstant$",{Temporary}], Length[parameters]];
    general = general /. Thread[parameters -> symbols];
    (* First exploit every boundary relation that is already explicit. If a
       boundary operation becomes evaluable only after the solution is
       inserted, evaluate that actual operation next; this can fix constants
       without evaluating unrelated variation-of-constants quadratures. *)
    replacements = ibpExactDEFunctionRules[functions, variables, general];
    fixed = ibpExactDEFitConstants[boundaries /. replacements, symbols,
      workingAssumptions, limit];
    If[fixed === None,
      boundaryData = ibpExactDEBoundaryOperationData[
        boundaries /. replacements, workingAssumptions, operationEvaluator];
      If[FailureQ[boundaryData], Return[boundaryData]];
      boundaryWork = First[boundaryData];
      operationCondition = Last[boundaryData];
      resultCondition = resultCondition && operationCondition;
      workingAssumptions = workingAssumptions && operationCondition;
      If[! analyticDomainConsistentQ[workingAssumptions],
        Return[Failure["InconsistentDifferentialOperationDomain", <||>]]];
      fixed = ibpExactDEFitConstants[boundaryWork, symbols,
        workingAssumptions, limit]];
    If[fixed === None && ! FreeQ[general, Inactive[Integrate] | Inactive[Sum]],
      (* DSolve deliberately leaves variation-of-constants operations
         inactive. Consume the actual residual expression, retain every
         generated condition, then retry only the still-needed boundaries. *)
      operationData = ibpExactDEOperationData[
        general, workingAssumptions, operationEvaluator];
      If[FailureQ[operationData], Return[operationData]];
      general = First[operationData];
      operationCondition = Last[operationData];
      resultCondition = resultCondition && operationCondition;
      workingAssumptions = workingAssumptions && operationCondition;
      replacements = ibpExactDEFunctionRules[functions, variables, general];
      boundaryData = ibpExactDEBoundaryOperationData[
        boundaries /. replacements, workingAssumptions, operationEvaluator];
      If[FailureQ[boundaryData], Return[boundaryData]];
      boundaryWork = First[boundaryData];
      operationCondition = Last[boundaryData];
      resultCondition = resultCondition && operationCondition;
      workingAssumptions = workingAssumptions && operationCondition;
      If[! analyticDomainConsistentQ[workingAssumptions],
        Return[Failure["InconsistentDifferentialOperationDomain", <||>]]];
      fixed = ibpExactDEFitConstants[boundaryWork, symbols,
        workingAssumptions, limit]];
    If[fixed === None || FailureQ[fixed], Return[fixed]];
    resultCondition = resultCondition && Last[fixed];
    workingAssumptions = workingAssumptions && Last[fixed];
    fixed = First[fixed];
    operationData = ibpExactDEOperationData[
      Simplify[general /. fixed, Assumptions -> workingAssumptions],
      workingAssumptions, operationEvaluator];
    If[FailureQ[operationData], Return[operationData]];
    values = First[operationData];
    operationCondition = Last[operationData];
    resultCondition = resultCondition && operationCondition;
    workingAssumptions = workingAssumptions && operationCondition];
  If[! ibpExactDESolutionQ[values, Length[functions], permitted], Return[None]];
  resultCondition = Block[{$Assumptions = True},
    Simplify[resultCondition, Assumptions -> assumptions]];
  If[resultCondition === True, values,
    Map[ConditionalExpression[#, resultCondition] &, values]]
];

(* Whole-basis differential evaluation. Admission and domain construction use
   the original supported integrals, not a solved interior value. The current
   complete chart keeps the cuts and Gram fixed and varies affine uncut
   factors along a zero-free segment to a constantizing anchor. On a compact
   angular sphere, same-sign strictly bounded factors at both ends remain so
   on their affine segment. Together with PositiveCuts' common large-D cone
   domain this permits parameter differentiation and the boundary limit of
   the full finite-order cut distributions. It creates no contact terms at
   the cone boundary. Outside this chart the existing remainder stays real;
   merely solving an interior ODE is never a completed family integral. *)
ClearAll[ibpDifferentialCutData,ibpPrepareAutomaticDifferentialSystem,
  ibpDifferentialKnownScalar,ibpDifferentialKnownClosure,ibpSolveAutomaticDifferentialSystem];

ibpDifferentialCutData[problem_IBPReductionProblemIR,masters_List,anchor_Rule,
    requirements_Association,coordinates_,includeBoundary : (True | False) : True] := Module[
  {data=problem[[2]],variable=First[anchor],cut,active,powers,interior={},boundaries={},
   domains={},chart,point,domain,representation,condition,a,b,g,h,checks},
  cut=Flatten@Position[data["Cut"],1];
  powers=ibpIntegralEffectivePowers[#,data]&/@masters;
  If[!FreeQ[{data["Propagators"][[cut]],data["CutEnergyMomenta"],
      data["ScalarProducts"],data["Dimension"],powers},variable],Return[None]];
  active=Select[Range[Length[data["Propagators"]]],Function[index,AnyTrue[powers,#[[index]]=!=0&]]];
  (* All varying factors are affine in the same actual parameter. *)
  If[!AllTrue[data["Propagators"][[active]],
      PolynomialQ[#,variable] && Exponent[#,variable]<=1&],Return[None]];
  Do[
    chart=coordinates[master,{}];
    If[chart===None || FailureQ[chart],Return[chart,Module]];
    point=coordinates[master,{anchor}];
    If[point===None || FailureQ[point],Return[point,Module]];
    chart=Append[chart,"Conditions"->(chart["Conditions"]&&And@@requirements["KinematicConditions"])];
    representation=ibpPositiveCutIntegralDomain[chart];
    If[FailureQ[representation],Return[representation,Module]];
    If[!AssociationQ[representation] || !KeyExistsQ[representation,"ConvergenceDomain"],Return[None,Module]];
    domain=representation["ConvergenceDomain"];
    If[TrueQ[FullSimplify[Not[domain],Assumptions->chart["Conditions"]]],Return[None,Module]];
    a=chart["AngularConstants"];b=point["AngularConstants"];
    g=Diagonal[chart["AngularGram"]];h=Diagonal[point["AngularGram"]];
    If[Length[a]=!=Length[b],Return[None,Module]];
    checks=Element[Join[a,b],Reals] && And@@Thread[a^2-g>0] &&
      And@@Thread[b^2-h>0] && And@@Thread[a b>0];
    If[!TrueQ[FullSimplify[checks,Assumptions->chart["Conditions"]&&domain]],Return[None,Module]];
    condition=And@@Select[Join[requirements["KinematicConditions"],
      If[Head[domain]===And,List@@domain,{domain}]],FreeQ[#,variable]&];
    point=Append[point,"Conditions"->(point["Conditions"]&&condition)];
    If[includeBoundary,AppendTo[boundaries,point]];
    AppendTo[interior,KeyTake[chart,{"Conditions","Support"}]];AppendTo[domains,domain],
    {master,masters}];
  domain=And@@domains;
  If[TrueQ[FullSimplify[Not[domain&&And@@Join[requirements["KinematicConditions"],
      Lookup[interior,"Conditions"]]],Assumptions->True]],Return[None]];
  <|"Interior"->interior,"BoundaryData"->boundaries,"ConvergenceDomain"->domain|>
];

ibpPrepareAutomaticDifferentialSystem[problem_IBPReductionProblemIR,
    reduction_IBPReductionResultIR,requirements_Association,execution_Association,coordinates_] := Module[
  {masters=ibpRequiredMasters[problem,reduction],anchors,data,anchor,derivatives=<||>,terms,targets,targetData,domain,variable,derivativeData},
  If[masters==={} || !ContainsAll[Keys[execution],{"IBPBackend","AnalyticBackend"}] ||
      !KeyExistsQ[problem[[2]],"CutEnergyMomenta"],Return[None]];
  anchors=ibpConstantBoundaryRules[problem,masters];
  (* Inspect candidate mathematical charts only; no backend is tried here. *)
  Do[
    data=ibpDifferentialCutData[problem,masters,anchor,requirements,coordinates];
    If[FailureQ[data],Return[data,Module]];
    If[AssociationQ[data],
      variable=First[anchor];
      If[!KeyExistsQ[derivatives,variable],
        derivativeData=ibpDifferentialData[problem,{variable}];
        If[FailureQ[derivativeData],Return[derivativeData,Module]];
        terms=ibpDifferentialTargets[problem,masters,{variable},derivativeData];
        If[FailureQ[terms],Return[terms,Module]];
        AssociateTo[derivatives,variable-><|"DerivativeData"->derivativeData,"DerivativeTerms"->terms|>]];
      terms=derivatives[variable]["DerivativeTerms"];
      targets=Complement[DeleteDuplicates[IBPIntegralIR[problem[[2,"Family"]],#[[2]]]&/@Flatten[terms,2]],masters];
      domain=data["ConvergenceDomain"];
      If[targets=!={},
        targetData=ibpDifferentialCutData[problem,targets,anchor,requirements,coordinates,False];
        If[FailureQ[targetData],Return[targetData,Module]];
        If[targetData===None,Continue[]];domain=domain&&targetData["ConvergenceDomain"]];
      If[TrueQ[FullSimplify[Not[domain&&And@@Join[requirements["KinematicConditions"],
          Lookup[data["Interior"],"Conditions"]]],Assumptions->True]],Continue[]];
      Return[Join[data,<|"Anchor"->anchor,"Masters"->masters,"ConvergenceDomain"->domain,
        "DerivativeData"->derivatives[variable]["DerivativeData"],
        "DerivativeTerms"->terms,"DerivativeTargets"->targets|>],Module]],
    {anchor,anchors}];
  None
];

(* Only the explicitly declared support is removed on its interior. A known
   completed value supplies the corresponding function in the system; it is
   not integrated again or used as an unqualified pointwise boundary. *)
ibpDifferentialKnownScalar[value_FamilyIntegralEvaluationIR,support_,normalization_] :=
  With[{factors=If[Head[support]===IRProduct,support[[1]],{support}]},
    With[{scalar=wolframScalarExpression[value[[2,"Expression"]] /.
        Thread[factors->ConstantArray[IRScalar[1],Length[factors]]]]},
      If[scalar===None,None,scalar/normalization]]];

(* Known basis functions can turn original DE rows into algebraic equations.
   Fit those equations with their parameter branches intact. Retain each
   explicit member even when another remains free, and consume all remaining
   algebraic rows after the last member is fixed. No known function or
   boundary integral is recalculated. *)
ibpDifferentialKnownClosure[equations_List,functions_List,variable_Symbol,
    known_Association,conditions_] := Module[
  {valuesKnown=known,remaining,substitutions,current,algebraic,applications,
   fit,subset,others,condition=True,completed=False},
  If[known===<||>,Return[{known,True},Module]];
  While[True,
    remaining=Complement[Range[Length[functions]],Keys[valuesKnown]];
    substitutions=ibpExactDEFunctionRules[functions[[Keys[valuesKnown]]],{variable},Values[valuesKnown]];
    current=equations/.substitutions;
    algebraic=Simplify[Select[current,FreeQ[#,_Derivative]&],
      Assumptions->conditions&&condition];
    algebraic=DeleteCases[algebraic,True];
    applications=(#[variable]&/@functions[[remaining]]);
    fit=ibpExactDEFitConstants[algebraic,applications,conditions&&condition];
    If[FailureQ[fit],Return[fit,Module]];
    If[ListQ[fit] && !AllTrue[Last/@fit[[1]],completedFamilyIntegralExpressionQ],fit=None];
    If[ListQ[fit],
      valuesKnown=Join[valuesKnown,AssociationThread[remaining,applications/.fit[[1]]]];
      condition=condition&&fit[[2]];
      If[remaining==={},Break[]];
      Continue[]];
    If[remaining==={},Return[None,Module]];
    completed=False;
    Do[
      others=DeleteCases[applications,applications[[i]]];
      subset=Select[algebraic,Function[row,AllTrue[others,FreeQ[row,#]&]]];
      If[!AnyTrue[subset,!FreeQ[#,applications[[i]]]&],Continue[]];
      fit=ibpExactDEFitConstants[subset,{applications[[i]]},conditions&&condition];
      If[FailureQ[fit],Return[fit,Module]];
      If[!ListQ[fit],Continue[]];
      If[!completedFamilyIntegralExpressionQ[applications[[i]]/.fit[[1]]],Continue[]];
      AssociateTo[valuesKnown,remaining[[i]]->(applications[[i]]/.fit[[1]])];
      condition=condition&&fit[[2]];
      completed=True;Break[],
      {i,Length[remaining]}];
    If[!completed,Break[]]];
  {valuesKnown,condition}
];

ibpSolveAutomaticDifferentialSystem[problem_IBPReductionProblemIR,
    reduction_IBPReductionResultIR,known_List,requirements_Association,
    execution_Association,prepared_Association,coordinates_] := Module[
  {anchor=prepared["Anchor"],variable,data=prepared,system,basis,functions,conditions,
   equations,boundaries={},values,inputs,knownRules={},knownValues=<||>,normalization,
   position,scalar,unknown,solution,result,domain,direction,targets,valueConditions=True,pair},
  variable=First[anchor];
  system=ibpFamilyDifferentialSystem[problem,reduction,prepared["Masters"],{variable},execution["IBPBackend"],
    KeyTake[prepared,{"DerivativeData","DerivativeTerms"}]];
  If[FailureQ[system],Return[system]];
  basis=system["Masters"];
  If[basis=!=prepared["Masters"],
    data=ibpDifferentialCutData[problem,basis,anchor,requirements,coordinates];
    If[data===None || FailureQ[data],Return[data]]];
  (* The shifted targets are the actual distributional derivatives. Their
     original joint domains must overlap before a local solution can be
     identified with the full supported family. No numerical anchor is used. *)
  targets=system["DerivativeTargets"];
  targets=Complement[targets,Join[basis,prepared["Masters"],prepared["DerivativeTargets"]]];
  If[targets=!={},
    result=ibpDifferentialCutData[problem,targets,anchor,requirements,coordinates,False];
    If[result===None || FailureQ[result],Return[result]];
    domain=prepared["ConvergenceDomain"]&&data["ConvergenceDomain"]&&result["ConvergenceDomain"],
    domain=prepared["ConvergenceDomain"]&&data["ConvergenceDomain"]];
  conditions=domain&&And@@Join[requirements["KinematicConditions"],
    Lookup[data["Interior"],"Conditions"]];
  If[TrueQ[FullSimplify[Not[conditions],Assumptions->True]],Return[None]];
  functions=Table[Unique["EFTrix`Private`masterFunction$",{Temporary}],Length[basis]];
  normalization=If[requirements["Normalization"]==="MinkowskiDMeasure",1,
    (I Pi^(problem[[2,"Dimension"]]/2))^-Length[problem[[2,"LoopMomenta"]]]];
  Do[
    position=First@FirstPosition[basis,value[[2,"Integral"]]];
    scalar=ibpDifferentialKnownScalar[value,data["Interior"][[position,"Support"]],normalization];
    If[scalar===None,Return[None,Module]];
    pair=analyticConditionalData[scalar];scalar=First[pair];
    valueConditions=valueConditions&&Last[pair]&&And@@value[[2,"KinematicConditions"]];
    AssociateTo[knownValues,position->scalar];
    knownRules=Join[knownRules,ibpExactDEFunctionRules[{functions[[position]]},{variable},{scalar}]],
    {value,known}];
  conditions=conditions&&valueConditions;
  If[!analyticDomainConsistentQ[conditions],Return[None]];
  equations=Thread[(Derivative[1][#][variable]&/@functions)==
    system["Matrices"][variable].(#[variable]&/@functions)];
  pair=ibpDifferentialKnownClosure[equations,functions,variable,knownValues,conditions];
  If[FailureQ[pair] || pair===None,Return[pair]];
  knownValues=First[pair];
  valueConditions=valueConditions&&Last[pair];
  conditions=conditions&&Last[pair];
  If[!analyticDomainConsistentQ[conditions],Return[None]];
  knownRules=ibpExactDEFunctionRules[functions[[Keys[knownValues]]],{variable},Values[knownValues]];
  unknown=Complement[Range[Length[basis]],Keys[knownValues]];
  If[unknown==={},Return[<|"Masters"->basis,"Values"->
      (ConditionalExpression[#,valueConditions]&/@Lookup[knownValues,Range[Length[basis]]]),
    "Support"->Lookup[data["Interior"],"Support"],"ConvergenceDomain"->domain|>]];
  direction=Which[TrueQ[Simplify[variable>Last[anchor],Assumptions->conditions]],"FromAbove",
    TrueQ[Simplify[variable<Last[anchor],Assumptions->conditions]],"FromBelow",True,"TwoSided"];
  inputs={};
  Do[
    result=ibpPositiveCutRieszData[data["BoundaryData"][[i]]];
    If[result===None,result=ibpPositiveCutAngularInput[data["BoundaryData"][[i]]]];
    If[FailureQ[result],Return[result,Module]];
    AppendTo[inputs,KeyDrop[result,"Support"]];
    AppendTo[boundaries,Inactive[Limit][functions[[i]][variable],anchor,Direction->direction]],
    {i,unknown}];
  result=.;
  (* Equations of known members may still constrain unknown members. Keep
     those algebraic constraints in the coupled system, rather than dropping
     their rows or demanding an identity before the unknowns are solved. *)
  equations=DeleteCases[Simplify[equations/.knownRules,Assumptions->conditions],True];
  solution=wolframAnalyticRun[<|"Operation"->"BoundaryDifferentialEquations",
    "EFTrixSource"->FileNameJoin[{$EFTrixKernelDirectory,"EFTrix.wl"}],
    "Equations"->equations,"Functions"->functions[[unknown]],
    "Variables"->{variable},"BoundaryInputs"->inputs,"BoundaryLimits"->boundaries,"Conditions"->conditions|>,execution["AnalyticBackend"]];
  If[FailureQ[solution],Return[solution]];
  values=ConstantArray[None,Length[basis]];
  If[solution=!=None,values[[unknown]]=solution];
  (* Algebraically completed members survive an unresolved boundary solve. *)
  KeyValueMap[(values[[#1]]=#2)&,knownValues];
  values=Map[If[#===None,None,ConditionalExpression[#,valueConditions]]&,values];
  <|"Masters"->basis,"Values"->values,"Support"->Lookup[data["Interior"],"Support"],
    "ConvergenceDomain"->domain|>
];

(* Isolated differential line; not loaded by the Mellin-Barnes pipeline. *)
(* A closed differential basis is one operation, not one operation per master.
   Admission requires a joint supported-family domain and a zero-free affine
   path to an integral-defined boundary. No interior answer can bypass it.
   The plan inspects these mathematical charts only; the IBP derivative
   reduction, boundary values and exact solution run in Execute. *)
ClearAll[ibpDifferentialMasterPlan,ibpDifferentialMasterExecute];
ibpDifferentialMasterPlan[problem_IBPReductionProblemIR,reduction_IBPReductionResultIR,
    known_List,requirements_Association,execution_Association] := ibpWithPositiveCutGeometry[problem,
  Function[coordinates,ibpPrepareAutomaticDifferentialSystem[problem,reduction,requirements,execution,coordinates]]];

ibpDifferentialMasterExecute[problem_IBPReductionProblemIR,reduction_IBPReductionResultIR,
    known_List,requirements_Association,execution_Association,prepared_Association] := ibpWithPositiveCutGeometry[problem,Function[coordinates,Module[
  {solution,remaining,normalization,position,result,value,condition},
  solution=ibpSolveAutomaticDifferentialSystem[problem,reduction,known,requirements,execution,prepared,coordinates];
  If[FailureQ[solution],Return[solution]];
  If[solution===None,Return[{}]];
  remaining=Select[ibpRequiredMasters[problem,reduction],!MemberQ[ibpMasterEvaluationIntegral/@known,#]&];
  normalization=If[requirements["Normalization"]==="MinkowskiDMeasure",1,
    (I Pi^(problem[[2,"Dimension"]]/2))^-Length[problem[[2,"LoopMomenta"]]]];
  Table[
    position=First@FirstPosition[solution["Masters"],master];
    If[solution["Values"][[position]]===None,Nothing,
    {value,condition}=analyticConditionalData[solution["Values"][[position]]];
    condition=analyticDomainCondition[condition];
    result=FamilyIntegralEvaluationIR[{problem[[1]],master},<|
      "ProblemID"->problem[[1]],"Integral"->master,
      "Expression"->IRProduct[{IRScalar[normalization value],solution["Support"][[position]]}],
      "Normalization"->requirements["Normalization"],"KinematicConditions"->DeleteDuplicates@Join[requirements["KinematicConditions"],analyticConditionList[condition]],
      "ConvergenceDomain"->solution["ConvergenceDomain"],
      "AnalyticContinuation"->"JointMeromorphicContinuationOfTheSupportedConeFamilyFromAUniformZeroFreeParameterBoundary"|>];
    result],
    {master,remaining}]
]]];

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
      Lookup[algebraSpaceData[vector[[2]]], "ParentSpace", None] === momentum[[2]] &&
      ContainsAll[Lookup[algebraSpaceData[vector[[2]]], "OrthogonalTo", {}], First /@ directions],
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
    input["Parameters"]["Regulators"]];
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

(* Exact differential-system operations supplied by Libra.  Kira reduction and
   analytic boundary values are separate mathematical inputs; an epsilon-form
   transformation by itself is not a value for any master integral. *)

ClearAll[libraBackendValidation, libraBackendFailure,
  libraDifferentialSystemInput, libraConcreteTransformation,
  RunLibraDifferentialSystem];

libraBackendFailure[tag_, data_Association : <||>] := Failure[tag, data];

libraBackendValidation[
  backend : LibraBackend[version_String, data_Association]
] := If[
  StringTrim[version] =!= "" &&
    Keys[data] === {"PackageFile"} &&
    StringQ[data["PackageFile"]] && FileExistsQ[data["PackageFile"]],
  backend,
  libraBackendFailure["InvalidLibraBackend", <|"Backend" -> HoldForm[backend]|>]
];
libraBackendValidation[backend_] :=
  libraBackendFailure["InvalidLibraBackend", <|"Backend" -> HoldForm[backend]|>];

libraDifferentialSystemInput[system_Association] := Module[
  {variables, matrices, count},
  variables = Lookup[system, "Invariants", None];
  matrices = Lookup[system, "Matrices", None];
  If[! MatchQ[variables, {__Symbol}] || ! DuplicateFreeQ[variables] ||
      ! AssociationQ[matrices] || Keys[matrices] =!= variables ||
      ! MatchQ[Lookup[system, "Expansion", None],
        KeyValuePattern[{"Variable" -> _Symbol, "Substitution" -> (_Symbol -> _)}]] ||
      ! MatchQ[Lookup[system, "Masters", None], {__IBPIntegralIR}],
    Return[libraBackendFailure["InvalidLibraDifferentialSystem"]]];
  count = Length[system["Masters"]];
  If[! AllTrue[Values[matrices], MatrixQ[#] && Dimensions[#] === {count, count} &] ||
      ! FreeQ[matrices, _Real | _Failure | _Missing | $Failed],
    Return[libraBackendFailure["InvalidLibraDifferentialMatrices"]]];
  system
];
libraDifferentialSystemInput[_] :=
  libraBackendFailure["InvalidLibraDifferentialSystem"];

(* FactorOut leaves arbitrary constant-matrix parameters C[i].  Choose a
   deterministic nonsingular member of that exact family before applying it. *)
libraConcreteTransformation[matrix_List] := Module[
  {constants, count, choices, candidate},
  constants = DeleteDuplicates[Cases[matrix, C[_Integer], Infinity]];
  If[constants === {}, Return[matrix]];
  count = Length[constants];
  choices = Join[{ConstantArray[1, count], Range[count]},
    UnitVector[count, #] & /@ Range[count]];
  candidate = SelectFirst[matrix /. (Thread[constants -> #] & /@ choices),
    TrueQ[Together[Det[#]] =!= 0] &, None];
  If[candidate === None,
    libraBackendFailure["LibraFactorConstantsUnresolved"], candidate]
];

(* The system's matrices are written in the declared expansion variable
   through its declared substitution (for example D -> 4 - 2 eps); Libra
   seeks the form proportional to that variable. The transformation and all
   matrices are exact rational functions; nothing is expanded here. *)
RunLibraDifferentialSystem[system_Association, backend_LibraBackend] := Module[
  {checkedBackend, checkedSystem, package, epsilon, matrices,
   ds, created, transformation, transformationData, epsilonMatrices, factor,
   result, variables, count},
  checkedBackend = libraBackendValidation[backend];
  If[FailureQ[checkedBackend], Return[checkedBackend]];
  checkedSystem = libraDifferentialSystemInput[system];
  If[FailureQ[checkedSystem], Return[checkedSystem]];
  package = backend[[2, "PackageFile"]];
  If[! MemberQ[$Packages, "Libra`"],
    If[Quiet@Check[Get[package], $Failed] === $Failed ||
        ! MemberQ[$Packages, "Libra`"],
      Return[libraBackendFailure["LibraPackageLoadFailed", <|"PackageFile" -> package|>]]]];
  If[! TrueQ[ExpandFileName[Libra`$LibraInputFileName] ===
        ExpandFileName[package]] || Libra`$LibraVersion =!= backend[[1]],
    Return[libraBackendFailure["LibraBackendPackageMismatch", <|
      "PackageFile" -> package, "DeclaredVersion" -> backend[[1]]|>]]];
  epsilon = system["Expansion"]["Variable"];
  variables = system["Invariants"];
  count = Length[system["Masters"]];
  matrices = Map[Together[# /. system["Expansion"]["Substitution"]] &, system["Matrices"]];
  ds = Unique["EFTrix`Private`libraSystem$"];
  WithCleanup[
  created = Quiet@Check[
    Libra`NewDSystem[ds, Normal[matrices], Print -> False], $Failed];
  If[created === $Failed || ! TrueQ[Libra`DSystemQ[ds]],
    Return[libraBackendFailure["LibraDifferentialSystemCreationFailed"]]];
  If[! TrueQ[Libra`EFormQ[ds, epsilon]],
    Do[
      transformation = Quiet@Check[Libra`Rookie[ds, variable, epsilon], $Failed];
      If[transformation === $Failed,
        Return[libraBackendFailure["LibraEpsilonTransformationFailed",
          <|"Invariant" -> variable|>]]];
      result = Quiet@Check[Libra`Transform[ds, transformation, Print -> False], $Failed];
      If[result === $Failed,
        Return[libraBackendFailure["LibraDifferentialTransformationFailed",
          <|"Invariant" -> variable|>]]],
      {variable, variables}]];
  If[! TrueQ[Libra`EFormQ[ds, epsilon]],
    Do[
      factor = Quiet@Check[Libra`FactorOut[ds, variable, epsilon, 1], $Failed];
      If[MatrixQ[factor] && Dimensions[factor] === {count, count},
        factor = libraConcreteTransformation[factor];
        If[FailureQ[factor], Return[factor]];
        result = Quiet@Check[Libra`Transform[ds, factor, Print -> False], $Failed];
        If[result === $Failed,
          Return[libraBackendFailure["LibraFactorTransformationFailed",
            <|"Invariant" -> variable|>]]];
        If[TrueQ[Libra`EFormQ[ds, epsilon]], Break[]]],
      {variable, variables}]];
  If[! TrueQ[Libra`EFormQ[ds, epsilon]],
    Return[libraBackendFailure["LibraEpsilonFormUnavailable",
      <|"Invariants" -> variables,
        "ResidualAtExpansionPoint" -> Map[Together[# /. epsilon -> 0] &, ds[]]|>]]];
  transformationData = Quiet@Check[
    Libra`OverallTransformation[ds, Libra`Monitor -> False], $Failed];
  If[transformationData === $Failed,
    Return[libraBackendFailure["LibraTransformationExtractionFailed"]]];
  transformation = transformationData[Libra`Transform];
  epsilonMatrices = ds[];
  <|"Masters" -> system["Masters"], "Invariants" -> variables,
    "Epsilon" -> epsilon,
    "Transformation" -> transformation,
    "EpsilonMatrices" -> epsilonMatrices, "Backend" -> <|"Name" -> "Libra",
      "Version" -> backend[[1]]|>|>
  , Remove[Evaluate[ds]]]
];
RunLibraDifferentialSystem[_, backend_] :=
  libraBackendFailure["InvalidLibraDifferentialSystemCall",
    <|"Backend" -> HoldForm[backend]|>];

(* Loaded only for an explicitly requested differential operation. *)
differentialLoadEFTrix[] := Module[{source=Lookup[request,"EFTrixSource",None]},
  If[!StringQ[source],Throw[Failure["EFTrixAnalyticSourceRequired",<||>],operationTag]];
  If[TrueQ[eftLoaded],Return[Null]];
  Block[{$Context="Global`",$ContextPath={"Global`","System`"}},Get[ExpandFileName[source]]];
  Block[{$Context="EFTrix`Private`",$ContextPath={"EFTrix`","System`"}},
    Get[FileNameJoin[{DirectoryName[source],"AnalyticMasters","differential","Differential.wl"}]]];
  eftLoaded=TrueQ[EFTrix`Private`$integralReductionCompilationStatus];
  If[!TrueQ[eftLoaded],Throw[Failure["EFTrixAnalyticLoadFailed",<||>],operationTag]]
];

(* Boundary values and the coupled system stay in this same process. Every
   original limit direction and conditional boundary is retained. An unsolved
   required boundary stops this operation; no other algorithm is tried. *)
boundaryDifferential[evaluate_] := Module[
  {inputs=request["BoundaryInputs"],limits=request["BoundaryLimits"],
   conditions=request["Conditions"],extra=True,boundaries={},value,system,result,
   pending={},symbol,dependencies,values={}},
  If[!ListQ[inputs] || !ListQ[limits] || Length[inputs]=!=Length[limits],
    Return[Failure["AnalyticBoundaryCoverageMismatch",<||>]]];
  Do[
    value=executionLogSpan["BoundaryItem",<|"Index"->i,"Count"->Length[inputs]|>,
      analyticOperation[Join[inputs[[i]],KeyTake[request,{"Version","Packages"}]],evaluate]];
    If[FailureQ[value],Return[Failure["AnalyticBoundaryFailed",<|
      "Index"->i,"Cause"->value,"Values"->values|>],Module]];
    AppendTo[values,value];
    If[value===None,
      (* An unresolved boundary is an unknown value/function, never zero.
         Formal boundary symbols remain local and any result depending on
         them is discarded below; independent completed components survive. *)
      symbol=Unique["unresolvedBoundary$",{Temporary}];AppendTo[pending,symbol];
      dependencies=Select[request["Variables"],!FreeQ[Values[inputs[[i]]],#]&];
      value=If[dependencies==={},symbol,Apply[symbol,dependencies]]];
    If[Head[value]===ConditionalExpression,
      extra=extra&&value[[2]];conditions=conditions&&value[[2]];value=value[[1]]];
    AppendTo[boundaries,limits[[i]]==value],{i,Length[inputs]}];
  If[inputs=!={} && Length[pending]===Length[inputs],Return[None]];
  system=Join[KeyDrop[request,{"BoundaryInputs","BoundaryLimits"}],
    <|"Operation"->"DifferentialEquations","Boundaries"->boundaries,"Conditions"->conditions|>];
  inputs=.;value=.;values=.;
  (* Formal unresolved boundary parameters cannot cross the mathematical
     result boundary; values that depend on them are discarded below. *)
  result=Block[{request=system},solveDifferential[evaluate]];
  If[result===None || FailureQ[result],Return[result]];
  result=Map[If[#===None || !FreeQ[#,Alternatives@@pending],None,#]&,result];
  extra=Block[{$Assumptions=True},Simplify[extra,Assumptions->request["Conditions"]]];
  If[extra===False,Return[Failure["InconsistentDifferentialBoundaryDomain",<||>]]];
  If[AllTrue[result,#===None&],None,
    Map[If[#===None,None,ConditionalExpression[#,extra]]&,result]]
];

solveDifferential[evaluate_] := Module[{},
  differentialLoadEFTrix[];
  executionLogSpan["DifferentialEquations",<|"FunctionCount"->Length[request["Functions"]]|>,
    EFTrix`Private`ibpSolveExactDifferentialEquations[request["Equations"],
    request["Functions"],request["Variables"],request["Boundaries"],request["Conditions"],
    evaluate]]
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
invariantMomentumIntegral[evaluate_] := Module[
  {scale, function, kernel, scaleRules, abbreviate, transformed, rate,
   values, conditions},
  differentialLoadEFTrix[];
  scale = Unique["lorentzScale$",{Temporary}]; function = Unique["momentumIntegral$",{Temporary}];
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
  WithCleanup[
  abbreviate[value_?AtomQ] := value;
  abbreviate[value_] := abbreviate[value] = Which[
    SameQ[value, value /. scaleRules], Unique["invariantCoefficient$",{Temporary}],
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
  If[! TrueQ[FullSimplify[transformed == scale^rate kernel,
      Assumptions -> scale > 0 && request["Conditions"]]], Return[None]];
  conditions = request["Conditions"] && scale > 0 && rate != 0;
  values = EFTrix`Private`ibpSolveExactDifferentialEquations[
      {scale function'[scale] == rate function[scale]}, {function}, {scale},
      {rate function[1] == 0}, conditions, evaluate];
  If[values === None || FailureQ[values], Return[values]];
  ConditionalExpression[First[values]/.scale->1,Lookup[request,"ResultConditions",True]],Clear[abbreviate]]
];

(* A cut of order r is (-1)^(r-1) delta^(r-1)/(r-1)!.
   Its pairing is therefore a positive mass-squared derivative of the
   ordinary cut measure. Differentiate the FULL measure, including the
   theta factors, before specializing the virtualities. Mathematica performs
   the derivatives, simplification, and remaining integrations. *)
differentialCutIntegral[evaluate_] := Module[{kernel,conditions,derivativeVariables,value,auxiliary,limitConditions},
  conditions = request["Conditions"];
  derivativeVariables = MapThread[List, {request["Virtualities"], request["CutOrders"]}];
  kernel = executionLogSpan["CutDerivatives",<||>,
    D[request["Expression"], Evaluate[Sequence @@ derivativeVariables]] /
      Times @@ (Factorial /@ request["CutOrders"])];
  (* Canonical polynomial factors and branch refinement are sufficient for
     the structural routes. A global search over equivalent expressions
     needlessly repeats the same angular algebra for every master. *)
  kernel = executionLogSpan["CutKernelSimplification",<||>,Refine[Factor[kernel /.
    Thread[request["Virtualities"] -> request["MassesSquared"]]], conditions]];
  If[! completeQ[kernel], Return[None]];
  value = scalarSupportIntegral[kernel, request["Coordinates"], request["Domains"],
    integralRealConditions[conditions],evaluate];
  If[value===None || FailureQ[value],Return[value]];
  (* The causal boundary is a distributional limit of the completed integral.
     It does not commute with a pending integration, so a remainder leaves
     this master value incomplete before any limit is taken. *)
  If[!completeQ[value],Return[None]];
  auxiliary=Lookup[request,"AuxiliaryLimits",{}];
  Do[limitConditions=And@@Select[If[Head[conditions]===And,List@@conditions,{conditions}],FreeQ[#,First[rule]]&];
    value=Limit[value,rule,Direction->"FromAbove",Assumptions->limitConditions];
    If[value===$Failed || value===$Aborted,Return[Failure["CausalBoundaryLimitFailed",<||>],Module]];
    If[!completeQ[value] || !FreeQ[value,_Limit|First[rule]],Return[None,Module]],{rule,auxiliary}];
  request["CutNormalization"] value
];

(* The input is the original future-cone integral in an open convergence
   domain. Specializing its normalized powers produces cut distributions,
   including their threshold continuation, rather than powers of delta.
   Only auxiliary cone exponents are specialized; physical regulators and D
   stay general. Do not specialize a conditional result unless its initial
   domain was actually established by the supplied integration conditions. *)
differentialRieszCutIntegral[evaluate_] := Module[{value, conditions, auxiliaries},
  conditions = request["Conditions"];
  value = analyticIntegrate[request["Expression"], request["Coordinates"],
    request["Domains"], conditions,evaluate];
  If[value === None || FailureQ[value], Return[value]];
  value = analyticReducePiecewise[value,conditions];
  If[!completeQ[value],Return[None]];
  If[Head[value] === ConditionalExpression,
    If[! TrueQ[FullSimplify[value[[2]], Assumptions -> conditions]], Return[None]];
    value = value[[1]]];
  value = FullSimplify[FunctionExpand[value, conditions], Assumptions -> conditions];
  auxiliaries = First /@ request["Specializations"];
  Do[
    value = Limit[value, specialization,
      Assumptions -> request["ContinuationConditions"]];
    If[!FreeQ[value,_Integrate|_Sum|Inactive[Integrate]|Inactive[Sum]],
      value=With[{pending=value},evaluate[Inactivate[pending,Integrate|Sum],request["ContinuationConditions"]]]];
    If[FailureQ[value],Return[value,Module]];
    If[! completeQ[value] || ! FreeQ[value, _Limit], Return[None, Module]],
    {specialization, request["Specializations"]}];
  If[! FreeQ[value, Alternatives @@ auxiliaries], Return[None]];
  ConditionalExpression[FullSimplify[FunctionExpand[request["Prefactor"] value,
      request["ContinuationConditions"]],
    Assumptions -> request["ContinuationConditions"]], request["ContinuationConditions"]]
];
