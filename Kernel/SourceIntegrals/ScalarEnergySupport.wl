(* A nonzero nonnegative combination of explicitly declared future causal
   directions is future directed. A nonpositive combination is past directed.
   Use closed scalar support when proving this statement, so an open branch
   cannot hide a zero-vector endpoint. All original pole objects and branch
   conditions remain unchanged. Geometry facts come from the input. *)
ClearAll[sourceEnergyClosedCondition,sourceScalarEnergyTheta,
  sourceScalarEnergySupport];

sourceEnergyClosedCondition[condition:(True|False)] := condition;
sourceEnergyClosedCondition[condition:(_And|_Or)] :=
  Map[sourceEnergyClosedCondition,condition];
sourceEnergyClosedCondition[condition_Greater] := Apply[GreaterEqual,List@@condition];
sourceEnergyClosedCondition[condition_Less] := Apply[LessEqual,List@@condition];
sourceEnergyClosedCondition[condition:(_Equal|_Element|_GreaterEqual|_LessEqual)] := condition;
(* Unclassified predicates supply no support proof. True is a weakening of
   their condition, rather than a new assumption about its boundary. *)
sourceEnergyClosedCondition[_] := True;

sourceScalarEnergyTheta[theta_IRPositiveEnergyTheta,directions_List,conditions_] :=
 Block[{$Assumptions=True},Module[{momentum=theta[[1]],spaces,terms,coefficients,scope},
  If[directions==={},Return[theta]];
  spaces=DeleteDuplicates@Cases[momentum,
    IRMomentum[_,space_]|IRExternalVector[_,space_,_Association]:>space,{0,Infinity}];
  If[Length[spaces]=!=1,Return[theta]];
  terms=lorentzVectorTerms[momentum,First[spaces]];
  If[terms==={} || FailureQ[terms] ||
      !AllTrue[terms,MemberQ[directions,Last[#]]&],Return[theta]];
  coefficients=wolframScalarNative/@(First/@terms);scope=wolframScalarNative[conditions];
  If[!TrueQ[Refine[Element[coefficients,Reals],scope]],Return[theta]];
  Which[
    TrueQ[Refine[And@@Thread[coefficients>=0]&&Or@@Thread[coefficients>0],scope]],IRScalar[1],
    TrueQ[Refine[And@@Thread[coefficients<=0]&&Or@@Thread[coefficients<0],scope]],IRScalar[0],
    True,theta]
 ]];

sourceScalarEnergySupport[expression_,directions_List,conditions_] := Module[
  {properties,scope,pieces,used=False,default,renamed,fresh,value},
  Switch[Head[expression],
    IRPositiveEnergyTheta,sourceScalarEnergyTheta[expression,directions,conditions],
    IRSum|IRProduct,
      canonicalizeIR[Head[expression][sourceScalarEnergySupport[#,directions,conditions]&/@expression[[1]]]],
    ConditionalExpression,
      scope=conditions&&sourceEnergyClosedCondition[wolframScalarNative[expression[[2]]]];
      ConditionalExpression[sourceScalarEnergySupport[expression[[1]],directions,scope],expression[[2]]],
    Piecewise,
      pieces=Table[
        scope=conditions&&sourceEnergyClosedCondition[wolframScalarNative[piece[[2]]]];
        used=used||piece[[2]];
        {sourceScalarEnergySupport[piece[[1]],directions,scope],piece[[2]]},
        {piece,expression[[1]]}];
      default=If[Length[expression]===2,expression[[2]],IRScalar[0]];
      Piecewise[pieces,sourceScalarEnergySupport[default,directions,
        conditions&&sourceEnergyClosedCondition[wolframScalarNative[Not[used]]]]],
    IRDeclaredIntegral,
      properties=expression[[4]];
      If[Lookup[properties,"Measure",None]=!="Lebesgue",Return[expression]];
      (* A binder shadows same-named ambient parameters and outer
         coordinates. Fresh coordinates isolate its own support proof;
         the shared binding-aware renamer restores the original syntax. *)
      fresh=Table[Unique["EFTrix`Private`energyCoordinate$",{Temporary}],Length[expression[[1]]]];
      renamed=integralRenameDeclared[expression,fresh];properties=renamed[[4]];
      scope=conditions&&Element[fresh,Reals]&&
        And@@MapThread[Function[{variable,domain},
          If[First[domain]===-Infinity,True,variable>=wolframScalarNative[First[domain]]]&&
          If[Last[domain]===Infinity,True,variable<=wolframScalarNative[Last[domain]]]],
          {fresh,renamed[[2]]}]&&
        And@@(sourceEnergyClosedCondition[wolframScalarNative[#]]&/@
          Lookup[properties,"ConvergenceConditions",{}]);
      value=IRDeclaredIntegral[fresh,renamed[[2]],
        sourceScalarEnergySupport[renamed[[3]],directions,scope],properties];
      integralRenameDeclared[value,expression[[1]]],
    _,expression]
];
