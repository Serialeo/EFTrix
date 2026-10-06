(* Structural grammar of analytic expressions. The completed-expression
   predicate classifies a returned value as a completed result or an actual
   remainder; it does not repeat or check the calculation. *)

ClearAll[analyticScalarArgumentQ, analyticScalarStructureQ,
  analyticExpressionStructureQ, analyticExpressionArgumentQ, completedFamilyIntegralExpressionQ,
  analyticConditionStructureQ];

(* Unknown functions have no analytic semantics in this grammar. *)
analyticScalarStructureQ[value_Integer | value_Rational] := True;
analyticScalarStructureQ[value_Complex] := FreeQ[value, _Real];
analyticScalarStructureQ[value_Symbol] :=
  Context[value] =!= "System`" || NumericQ[value];
analyticScalarStructureQ[Indexed[value_, index:(_Integer|{_Integer})]] := analyticScalarStructureQ[value];
analyticScalarStructureQ[value : (_Plus | _Times | _Power)] :=
  AllTrue[List @@ value, analyticScalarStructureQ];
analyticScalarStructureQ[value : (Root[_Function, _Integer] | AlgebraicNumber[_, _List])] :=
  FreeQ[value, _Real | _Failure | _Missing] && NumericQ[value];
analyticScalarStructureQ[HypergeometricPFQ[a_List, b_List, z_]] :=
  AllTrue[Join[a,b,{z}], analyticScalarStructureQ];
analyticScalarStructureQ[HoldPattern[Piecewise[pieces_List,default_]]] :=
  AllTrue[pieces,MatchQ[#,{_,_}] && analyticScalarStructureQ[#[[1]]] &&
    analyticConditionStructureQ[#[[2]]] &] && analyticScalarStructureQ[default];
analyticScalarStructureQ[KampeDeFeriet[
    {upperBoth_List,upperX_List,upperY_List},
    {lowerBoth_List,lowerX_List,lowerY_List},x_,y_]] :=
  AllTrue[Join[upperBoth,upperX,upperY,lowerBoth,lowerX,lowerY,{x,y}],
    analyticScalarStructureQ];
analyticScalarStructureQ[GammaNormalizedMeijerG[upper_List,lower_List,
    argument_,normalizations_List,side_]] :=
  AllTrue[{upper,lower,argument,normalizations,side},analyticScalarArgumentQ];
analyticScalarStructureQ[Dot[a_,g_,b_]] := AllTrue[{a,g,b},analyticScalarStructureQ];
analyticScalarStructureQ[value_] := With[{head=Head[value]},
  Head[head] === Symbol && Context[head] === "System`" &&
    MemberQ[Attributes[head], NumericFunction] && Length[value] > 0 &&
    AllTrue[List @@ value, analyticScalarArgumentQ]
];
analyticScalarArgumentQ[values_List] := AllTrue[values,analyticScalarArgumentQ];
analyticScalarArgumentQ[value_] := analyticScalarStructureQ[value];

analyticExpressionStructureQ[
  integral : ScalarIntegral[
    variables_List, domains_List, integrand_, properties_Association
  ]
] := Module[{conditions},
  conditions = Lookup[properties, "ConvergenceConditions", {}];
  variables =!= {} && AllTrue[variables, MatchQ[#, _Symbol] &] &&
    AllTrue[Flatten[domains,1], #===Infinity || #===-Infinity || analyticExpressionStructureQ[#]&] &&
    analyticExpressionStructureQ[integrand] &&
    ListQ[conditions] && AllTrue[conditions, analyticConditionStructureQ]
];
analyticExpressionStructureQ[ConditionalExpression[value_, condition_]] :=
  analyticExpressionStructureQ[value] && analyticConditionStructureQ[condition];
analyticExpressionStructureQ[HoldPattern[Piecewise[pieces_List, default_]]] :=
  AllTrue[pieces, MatchQ[#, {_,_}] && analyticExpressionStructureQ[#[[1]]] &&
    analyticConditionStructureQ[#[[2]]] &] && analyticExpressionStructureQ[default];
analyticExpressionStructureQ[value : (DiracDelta[__] | HeavisideTheta[__])] :=
  AllTrue[List @@ value, analyticExpressionStructureQ];
analyticExpressionStructureQ[value_List] := value =!= {} && AllTrue[value, analyticExpressionStructureQ];
analyticExpressionArgumentQ[values_List] := AllTrue[values, analyticExpressionArgumentQ];
analyticExpressionArgumentQ[value_] := analyticExpressionStructureQ[value];
analyticExpressionStructureQ[value : (_KampeDeFeriet | _GammaNormalizedMeijerG)] := AllTrue[List@@value,analyticExpressionArgumentQ];
analyticExpressionStructureQ[value_] := analyticScalarStructureQ[value] || With[{head = Head[value]},
  Head[head] === Symbol && Context[head] === "System`" &&
    MemberQ[Attributes[head], NumericFunction] && Length[value] > 0 &&
    AllTrue[List @@ value, analyticExpressionArgumentQ]];

analyticConditionStructureQ[True] := True;
analyticConditionStructureQ[conditions_List] := AllTrue[conditions, analyticConditionStructureQ];
analyticConditionStructureQ[condition : (And | Or | Not)[__]] :=
  AllTrue[List @@ condition, analyticConditionStructureQ];
analyticConditionStructureQ[condition : (Equal | Unequal | Less | LessEqual | Greater | GreaterEqual)[__]] := AllTrue[List @@ condition, analyticExpressionStructureQ];
analyticConditionStructureQ[HoldPattern[Inequality[arguments__]]] := With[{parts = {arguments}},
  OddQ[Length[parts]] && Length[parts] >= 3 &&
    AllTrue[parts[[1 ;; ;; 2]], analyticExpressionStructureQ] &&
    AllTrue[parts[[2 ;; ;; 2]], MemberQ[{Equal, Unequal, Less, LessEqual, Greater, GreaterEqual}, #] &]];
analyticConditionStructureQ[Element[value_, domain : (Reals | Complexes | Integers | Rationals)]] :=
  AllTrue[If[Head[value] === Alternatives, List @@ value, {value}], analyticExpressionStructureQ];
analyticConditionStructureQ[_] := False;

(* A declared integral is a valid analytic representation for an actual
   remainder, but it is not a completed family-integral value. Keep this
   semantic boundary stricter than the shared expression grammar. *)
completedFamilyIntegralExpressionQ[expression_] :=
  analyticExpressionStructureQ[expression] &&
    FreeQ[HoldComplete[expression], _ScalarIntegral | _FamilyIntegral |
      _Integrate | _Sum | _Inactive | _DSolve | _DSolveValue |
      _DifferentialRoot | _InterpolatingFunction | _SeriesData | _C |
      _Missing | _Failure | $Failed | $Aborted | Undefined | Indeterminate |
      _DirectedInfinity];
