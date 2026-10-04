(* Structural grammar of analytic expressions. The completed-expression
   predicate classifies a returned value as a completed result or an actual
   remainder; it does not repeat or check the calculation. *)

ClearAll[analyticTensorStructureQ, analyticScalarArgumentQ, analyticScalarStructureQ,
  analyticExpressionStructureQ, analyticExpressionArgumentQ, completedFamilyIntegralExpressionQ,
  analyticConditionStructureQ];

(* Unknown functions have no analytic semantics in this grammar. *)
analyticScalarStructureQ[value_Integer | value_Rational] := True;
analyticScalarStructureQ[value_Complex] := FreeQ[value, _Real];
analyticScalarStructureQ[value_Symbol] :=
  Context[value] =!= "System`" || NumericQ[value];
analyticScalarStructureQ[value : (_Plus | _Times | _Power)] :=
  AllTrue[List @@ value, analyticScalarStructureQ];
analyticScalarStructureQ[value : (Root[_Function, _Integer] | AlgebraicNumber[_, _List])] :=
  FreeQ[value, _Real | _Failure | _Missing] && NumericQ[value];
analyticScalarStructureQ[HypergeometricPFQ[a_List, b_List, z_]] :=
  AllTrue[Join[a,b,{z}], analyticScalarStructureQ];
analyticScalarStructureQ[HoldPattern[Piecewise[pieces_List,default_]]] :=
  AllTrue[pieces,MatchQ[#,{_,_}] && analyticScalarStructureQ[#[[1]]] &&
    analyticConditionStructureQ[#[[2]]] &] && analyticScalarStructureQ[default];
(* Multiple polylogarithm G(a1,...,an; z) in the PolyLogTools convention. *)
analyticScalarStructureQ[PolyLogTools`G[arguments__]] :=
  AllTrue[{arguments}, analyticScalarStructureQ];
analyticScalarStructureQ[KampeDeFeriet[
    {upperBoth_List,upperX_List,upperY_List},
    {lowerBoth_List,lowerX_List,lowerY_List},x_,y_]] :=
  AllTrue[Join[upperBoth,upperX,upperY,lowerBoth,lowerX,lowerY,{x,y}],
    analyticScalarStructureQ];
analyticScalarStructureQ[SrivastavaDaoust[upper_List,lower_List,
    arguments_List,boundary_List]] :=
  AllTrue[{upper,lower,arguments,boundary},analyticScalarArgumentQ];
analyticScalarStructureQ[GammaNormalizedMeijerG[upper_List,lower_List,
    argument_,normalizations_List,side_]] :=
  AllTrue[{upper,lower,argument,normalizations,side},analyticScalarArgumentQ];
analyticScalarStructureQ[value_] := With[{head=Head[value]},
  Head[head] === Symbol && Context[head] === "System`" &&
    MemberQ[Attributes[head], NumericFunction] && Length[value] > 0 &&
    AllTrue[List @@ value, analyticScalarArgumentQ]
];
analyticScalarArgumentQ[values_List] := AllTrue[values,analyticScalarArgumentQ];
analyticScalarArgumentQ[value_] := analyticScalarStructureQ[value];

analyticExpressionStructureQ[IRScalar[value_]] := analyticScalarStructureQ[value];
analyticExpressionStructureQ[IRSum[values_List] | IRProduct[values_List]] :=
  AllTrue[values, analyticExpressionStructureQ];
analyticExpressionStructureQ[IRPower[base_, power_]] :=
  analyticExpressionStructureQ[base] && analyticExpressionStructureQ[power] &&
  !With[{b=Replace[base, IRScalar[x_]:>x], n=Replace[power, IRScalar[x_]:>x]},
    b === 0 && NumberQ[n] && TrueQ[n <= 0]];
analyticExpressionStructureQ[value : (IRAbs[_] | IRExp[_] | IRLog[_] | IRGamma[_] |
    IRBesselJ[_,_] | IRBesselK[_,_] | IRDelta[_] | IRTheta[_] |
    IRPositiveEnergyTheta[_] | IRPositionDifference[_,_] | IROnShellDelta[_,_])] :=
  AllTrue[List @@ value, analyticExpressionStructureQ];
analyticExpressionStructureQ[IRScalarProduct[_IRAlgebraSpace, a_, b_]] :=
  analyticExpressionStructureQ[a] && analyticExpressionStructureQ[b];
analyticExpressionStructureQ[IRMomentum[_IRExternalMomentum | _IRLightConeDirection, _IRAlgebraSpace]] := True;
analyticExpressionStructureQ[IRLightConeDirection[_,_,_]] := True;
analyticExpressionStructureQ[value_IRScalarParameter] :=
  !FailureQ[ValidateIRScalarParameter[value]] && analyticExpressionStructureQ[value[[2,"Expression"]]];
analyticExpressionStructureQ[value_IRExternalVector] := !FailureQ[ValidateIRExternalVector[value]];
analyticExpressionStructureQ[t_IRTensor] := TrueQ[Catch[analyticTensorStructureQ[t], algebraFailureTag]];
analyticExpressionStructureQ[IRNCProduct[_IRAlgebraSpace, values_List]] :=
  AllTrue[values, analyticExpressionStructureQ];
analyticExpressionStructureQ[IRTrace[_IRAlgebraSpace, body_]] := analyticExpressionStructureQ[body];
analyticExpressionStructureQ[IRMatrixElement[space_IRAlgebraSpace, indices_List, body_]] :=
  Length[indices] === 2 && AllTrue[indices, MatchQ[#, IRIndex[_, _IRAlgebraSpace, _, _]] && #[[2]] === space &] &&
  analyticExpressionStructureQ[body];
analyticExpressionStructureQ[
  integral : IRDeclaredIntegral[
    variables_List, domains_List, integrand_, properties_Association
  ]
] := Module[{dimensions, conditions},
  dimensions = Lookup[properties, "VariableDimensions", {}];
  conditions = Lookup[properties, "ConvergenceConditions", {}];
  variables =!= {} && AllTrue[variables, MatchQ[#, _Symbol] &] &&
    AllTrue[Flatten[domains,1], #===Infinity || #===-Infinity || analyticExpressionStructureQ[#]&] &&
    analyticExpressionStructureQ[integrand] &&
    ListQ[dimensions] && AllTrue[dimensions, analyticScalarStructureQ] &&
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
analyticExpressionStructureQ[value : (_KampeDeFeriet | _SrivastavaDaoust |
    _GammaNormalizedMeijerG)] := AllTrue[List@@value,analyticExpressionArgumentQ];
analyticExpressionStructureQ[value_] := analyticScalarStructureQ[value] || With[{head = Head[value]},
  Head[head] === Symbol && Context[head] === "System`" &&
    MemberQ[Attributes[head], NumericFunction] && Length[value] > 0 &&
    AllTrue[List @@ value, analyticExpressionArgumentQ]];

analyticTensorStructureQ[t : IRTensor[_, indices_List, arguments_List, data_Association]] := Module[
  {space=algebraTensorSpace[t], role=algebraTensorRole[t], position, ends, adjoint, slots},
  If[!MatchQ[space, IRAlgebraSpace[_String]] ||
      !AllTrue[indices, MatchQ[#,IRIndex[_,_IRAlgebraSpace,_,_]] &], Return[False]];
  Switch[role,
    "LinearDenominator",
      indices === {} && Length[arguments] === 3 && MatchQ[Last[arguments],IRPolePrescription[-1|0|1]] &&
        AllTrue[Most[arguments], analyticExpressionStructureQ[#] && lorentzVectorQ[#] && lorentzVectorCompatibleQ[#,space] &],
    "ScalarDenominator",
      indices === {} && Length[arguments] === 2 && MatchQ[Last[arguments],IRPolePrescription[-1|0|1]] &&
        analyticExpressionStructureQ[First[arguments]],
    "LieGeneratorChain",
      adjoint=Lookup[data,"AdjointSpace",None]; slots=Lookup[data,"MatrixSlots",{}];
      position=Lookup[data,"GeneratorIndicesArgument",None];
      algebraSpaceKind[space] === "LieColor" && algebraSpaceKind[adjoint] === "LieColor" &&
        Sort[slots] === {1,2} && Length[indices] === 2 &&
        AllTrue[indices,#[[2]]===space &] && position === 1 && Length[arguments] === 1 &&
        ListQ[First[arguments]] && AllTrue[First[arguments],MatchQ[#,IRIndex[_,_IRAlgebraSpace,_,_]] && #[[2]]===adjoint &],
    "Gamma" | "Slash" | "DefinedAlgebraElement",
      cliffordSpaceData[space]; ends=diracMatrixEndpoints[t,space];
      If[!AllTrue[arguments,analyticExpressionStructureQ],Return[False]];
      Switch[role,
        "Gamma", position=Lookup[data,"VectorIndexSlot",None];
          IntegerQ[position] && 1<=position<=Length[indices] && arguments === {} &&
          Length[indices] === Length[ends]+1 && !MemberQ[Lookup[data,"MatrixSlots",{}],position] &&
          indices[[position,2]] === cliffordSpaceData[space]["VectorSpace"],
        "Slash", Length[indices] === Length[ends] && Lookup[data,"VectorArgument",None] === 1 &&
          Length[arguments] === 1 && lorentzVectorQ[First[arguments]] &&
          lorentzVectorCompatibleQ[First[arguments],cliffordSpaceData[space]["VectorSpace"]],
        "DefinedAlgebraElement", KeyExistsQ[data,"Definition"] && analyticExpressionStructureQ[data["Definition"]]],
    "IdentityTensor", arguments === {} && Length[indices] === 2 && AllTrue[indices,#[[2]]===space &],
    "LieGenerator" | "StructureConstant",
      arguments === {} && algebraSpaceKind[space] === "LieColor" && TrueQ[colorValidateTensor[t]],
    "Metric", arguments === {} && Length[indices] === 2 && algebraSpaceKind[space] === "Bilinear" &&
      AllTrue[indices,#[[2]]===space &],
    "VectorComponent", Length[indices] === 1 && Length[arguments] === 1 &&
      indices[[1,2]] === space && algebraSpaceKind[space] === "Bilinear" &&
      analyticExpressionStructureQ[First[arguments]] && lorentzVectorQ[First[arguments]] &&
      lorentzVectorCompatibleQ[First[arguments],space],
    "PolarizationProjector", Length[indices] === 2 && Length[arguments] === 2 &&
      Lookup[data,"ProjectorKind",None] === "MasslessPhysical" && algebraSpaceKind[space] === "Bilinear" &&
      AllTrue[indices,#[[2]]===space &] && AllTrue[arguments,
        analyticExpressionStructureQ[#] && lorentzVectorQ[#] && lorentzVectorCompatibleQ[#,space] &],
    _, False]
];
analyticTensorStructureQ[_] := False;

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
    FreeQ[HoldComplete[expression], _IRDeclaredIntegral | _IBPIntegralIR |
      _IRDummyMomentum | _Integrate | _Sum | _Inactive | _DSolve | _DSolveValue |
      _DifferentialRoot | _InterpolatingFunction | _SeriesData | _C |
      _Missing | _Failure | $Failed | $Aborted | Undefined | Indeterminate |
      _DirectedInfinity | (t_IRTensor /; Lookup[t[[-1]],"AlgebraRole",None]==="MomentumMeasure")];
