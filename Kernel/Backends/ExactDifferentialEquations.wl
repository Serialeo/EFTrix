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
      rules = ibpExactDEFunctionRules[functions, {x}, (#[sign (x - anchor)] &) /@ fs];
      eqs = Simplify[(eqs /. rules) /. x -> anchor + sign t];
      direction[value_] := If[sign === 1, value, value /. {
        "FromAbove" -> "FromBelow", "FromBelow" -> "FromAbove", 1 -> -1, -1 -> 1}];
      bs = (bs /. rules) /. HoldPattern[Inactive[Limit][value_, rule_Rule,
          options___Rule]] /; First[rule] === x :>
        Inactive[Limit][value /. x -> anchor + sign t,
          t -> sign (Last[rule] - anchor), Sequence @@ ({options} /.
            HoldPattern[Direction -> d_] :> (Direction -> direction[d]))];
      bs = bs /. x -> anchor + sign t;
      domain = Simplify[domain /. x -> anchor + sign t];
      vs = {t}; inverse = {t -> sign (x - anchor)}]];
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
