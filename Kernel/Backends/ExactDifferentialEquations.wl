(* Exact symbolic DE solving in the current Wolfram runtime. Equations and
   boundary equations are transient mathematical expressions, not an IR or a
   saved stage. DSolveValue receives the original system; its general solution
   is fixed by all original boundary equations using the same symbolic engine.
   This adapter neither expands regulators nor implements an ODE algorithm.

   Return the explicit values in dependent-variable order, None when the
   backend leaves mathematics unresolved, or Failure for an actual error.
   No basis transformation is invoked without an actual need for it. *)
ClearAll[ibpExactDESolutionQ, ibpExactDEIdentity, ibpExactDEBoundaryEquations,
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

(* A local evaluator is shared by all blocks, coordinate changes, constant
   fitting and final boundary checks of ONE solve. Exact keys retain the
   expression, variable, endpoint, ordered options and full assumptions.
   No values or keys are installed in global symbols or persisted. *)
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

(* A one-sided asymptotic condition is supplied as an inactive Limit so it
   is evaluated only after the unknown functions have been replaced by the
   symbolic solution. Its direction is part of the supplied boundary. *)
ibpExactDEBoundaryEquations[equations_List,replacements_List,assumptions_] :=
  ibpExactDEWithLimits[Function[limit,
    ibpExactDEBoundaryEquations[equations,replacements,assumptions,limit]]];
ibpExactDEBoundaryEquations[equations_List, replacements_List, assumptions_, limit_] :=
  Block[{$Assumptions = True},
    (equations /. replacements) /.
      HoldPattern[Inactive[Limit][value_, rule_Rule, options___Rule]] :>
        limit[value, rule, {options}, assumptions]];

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
      relation = First[normalized] + Rest[normalized].symbols == 0; Break[]],
    {i, Length[coefficients]}];
  relation
];
ibpExactDELimitRelation[equation : (True | False), _, _, _] := equation;

ibpExactDEFitConstants[boundaries_List,symbols_List,assumptions_] :=
  ibpExactDEWithLimits[Function[limit,
    ibpExactDEFitConstants[boundaries,symbols,assumptions,limit]]];
ibpExactDEFitConstants[boundaries_List, symbols_List, assumptions_, limit_] := Module[
  {remaining = symbols, rules = {}, current = boundaries, relations, fixed, step,
   relation, cache=<||>, result = None},
  (* An unchanged boundary depends only on the constants it actually contains.
     Eliminating an unrelated constant cannot change that boundary relation. *)
  relation[equation_] := Module[{active,key,value},
    active=Select[remaining,!FreeQ[equation,#]&];
    key=With[{v=active},HoldComplete[equation,v]];
    If[KeyExistsQ[cache,key],Return[cache[key]]];
    value=ibpExactDELimitRelation[equation,active,assumptions,limit];
    AssociateTo[cache,key->value];value
  ];
  WithCleanup[
  While[remaining =!= {},
    relations = DeleteCases[relation /@ current, None];
    relations = DeleteCases[Simplify[relations, Assumptions -> assumptions], True];
    If[MemberQ[relations, False], Break[]];
    If[relations === {}, Break[]];
    (* Eliminate affine constants one relation at a time. Solve otherwise
       treats redundant transcendental coefficients (for example shifted
       Gamma values) as independent parameters and can reject a consistent
       overdetermined system. Every original boundary stays in current and
       is checked after substitution; none is discarded by this elimination. *)
    If[AllTrue[relations, MatchQ[#, _Equal] &&
        PolynomialQ[#[[1]] - #[[2]], remaining] &&
        AllTrue[CoefficientRules[#[[1]] - #[[2]], remaining], Total[First[#]] <= 1 &] &],
      relations = Take[Select[relations, ! FreeQ[#, Alternatives @@ remaining] &], UpTo[1]]];
    If[relations === {}, Break[]];
    fixed = Solve[And @@ relations, remaining];
    If[fixed === $Failed || FailureQ[fixed],
      result = Failure["ExactDifferentialBoundarySolveFailed", <|"Result" -> fixed|>]; Break[]];
    If[! MatchQ[fixed, {{__Rule}}], Break[]];
    step = First[fixed];
    rules = Join[rules /. step, step];
    current = DeleteCases[current /. step, True];
    remaining = Complement[remaining, First /@ step];
  ];
  If[remaining === {}, rules, result],
  Clear[relation,cache]]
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
   and its one-sided limit is checked. Its body may nevertheless contain an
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
    variables : {__Symbol}, boundaries_List, assumptions_, identityReducer_, operationEvaluator_] :=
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
      domain,identityReducer,operationEvaluator,limit]]];
    If[values===None || FailureQ[values],Return[values]];
    condition=Block[{$Assumptions=True},Simplify[condition,Assumptions->assumptions]];
    If[condition===True,values,Map[If[#===None,None,ConditionalExpression[#,condition]]&,values]]
  ];

ibpExactDESolve[equations_List, functions : {__Symbol},
    variables : {__Symbol}, boundaries_List, assumptions_, identityReducer_, operationEvaluator_, limit_] := Module[
  {constants, values, permitted, replacements, identity, general,
   parameters, symbols, boundaryEquations, fixed, blocks, blockFunctions,
   blockBoundaries, blockValues, solved = {},
   coordinates, needed, domain, externalFunctions, indices,
   workingAssumptions = assumptions, resultCondition = True, boundaryWork = boundaries,
   operationData, boundaryData, operationCondition},
  permitted = Complement[Union[variables,
    analyticExpressionScalarSymbols[{equations, boundaries, assumptions}]], functions];
  blocks = ibpExactDEIndependentBlocks[equations, functions, variables, boundaries];
  If[blocks =!= {},
    values = ConstantArray[None, Length[functions]];
    Do[
      blockFunctions = functions[[block[[1]]]];
      blockBoundaries = Select[boundaries, ! FreeQ[#, Alternatives @@ blockFunctions] &];
      externalFunctions=Complement[functions,Join[blockFunctions,First/@solved]];
      If[!FreeQ[{equations[[block[[2]]]],blockBoundaries},Alternatives@@externalFunctions],Continue[]];
      blockValues = ibpExactDESolve[equations[[block[[2]]]] /. solved,
        blockFunctions, variables, blockBoundaries /. solved, assumptions,
        identityReducer, operationEvaluator, limit];
      If[FailureQ[blockValues],Return[Failure["ExactDifferentialBlockFailed",<|
        "Cause"->blockValues,"Values"->values|>],Module]];
      If[blockValues===None,Continue[]];
      If[!ListQ[blockValues] || Length[blockValues]=!=Length[blockFunctions],
        Return[Failure["ExactDifferentialBlockCoverageMismatch",<||>],Module]];
      indices=Select[Range[Length[blockValues]],blockValues[[#]]=!=None&];
      values[[block[[1]]]]=blockValues;
      solved=Join[solved,ibpExactDEFunctionRules[blockFunctions[[indices]],variables,blockValues[[indices]]]],
      {block,blocks}];
    (* Every returned block satisfied its own original rows and boundaries,
       including the exact functions of its completed dependencies. Do not
       throw those results away, or recheck the entire unchanged system,
       merely because an independent or dependent later block stayed open. *)
    Return[If[AllTrue[values,#===None&],None,values]],
    (* Any exact operation still present here genuinely depends on this block's
       unknown function along its own bound variable. It is an integral/sum
       equation, not an ordinary DE for DSolve to guess at. Preserve it as a
       real remainder instead of launching an unbounded ineffective solve. *)
    If[! FreeQ[{equations,boundaries}, Inactive[Integrate] | Inactive[Sum]],
      Return[None]];
    coordinates = ibpExactDECoordinates[equations, functions, variables, boundaries, assumptions];
    If[Last[coordinates] =!= {},
      values = ibpExactDESolve[Sequence @@ Take[coordinates, 5], identityReducer, operationEvaluator, limit];
      If[values === None || FailureQ[values], Return[values]];
      (* The affine substitution transports the entire verified boundary
         problem, including its one-sided limits, without a branch choice. *)
      Return[values /. Last[coordinates]]];
    constants = Unique["EFTrix`Private`deConstant$",{Temporary}];
    (* A finite one-sided limit is not a point equation at a singularity.
       Solve the system once, retaining every homogeneous constant, then impose
       the supplied boundaries. A special solution alone cannot establish that
       those boundaries fix the solution uniquely. *)
    (* Drop only unrelated conjuncts during general-solution construction.
       Boundary fitting and all final identities use the full original domain. *)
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
      If[! ListQ[general] || Length[general] =!= Length[functions], Return[None]];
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
    operationData = ibpExactDEOperationData[
      Simplify[general /. fixed, Assumptions -> workingAssumptions],
      workingAssumptions, operationEvaluator];
    If[FailureQ[operationData], Return[operationData]];
    values = First[operationData];
    operationCondition = Last[operationData];
    resultCondition = resultCondition && operationCondition;
    workingAssumptions = workingAssumptions && operationCondition];
  If[! ibpExactDESolutionQ[values, Length[functions], permitted], Return[None]];
  replacements = ibpExactDEFunctionRules[functions, variables, values];
  (* Verify the original boundary mathematics, but now consume exact
     integrals/sums that became explicit only after the final function
     substitution. Inactive Limit itself remains a limit until this check. *)
  boundaryData = ibpExactDEBoundaryOperationData[
    boundaries /. replacements, workingAssumptions, operationEvaluator];
  If[FailureQ[boundaryData], Return[boundaryData]];
  boundaryWork = First[boundaryData];
  operationCondition = Last[boundaryData];
  resultCondition = resultCondition && operationCondition;
  workingAssumptions = workingAssumptions && operationCondition;
  If[! analyticDomainConsistentQ[workingAssumptions],
    Return[Failure["InconsistentDifferentialOperationDomain", <||>]]];
  boundaryEquations = ibpExactDEBoundaryEquations[
    boundaryWork, {}, workingAssumptions, limit];
  identity = identityReducer[
    Join[equations /. replacements, boundaryEquations], workingAssumptions];
  If[FailureQ[identity], Return[identity]];
  If[! TrueQ[identity], Return[None]];
  resultCondition = Block[{$Assumptions = True},
    Simplify[resultCondition, Assumptions -> assumptions]];
  If[resultCondition === True, values,
    Map[ConditionalExpression[#, resultCondition] &, values]]
];
