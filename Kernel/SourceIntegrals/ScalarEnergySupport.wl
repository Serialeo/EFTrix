(* A nonzero nonnegative combination of explicitly declared future causal
   directions is future directed. A nonpositive combination is past directed.
   Use closed scalar support when proving this statement, so an open branch
   cannot hide a zero-vector endpoint. All original pole objects and branch
   conditions remain unchanged. Geometry facts come from the input. *)
ClearAll[sourceEnergyClosedCondition,sourceScalarEnergyTheta,
  sourceScalarEnergySupport,sourceEnergySupportScoped];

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
 Block[{$Assumptions=True},Module[{momentum=theta[[1]],spaces,terms,coefficients,scope,known,candidates,scalar},
  If[directions==={},Return[theta]];
  spaces=DeleteDuplicates@Cases[momentum,
    IRMomentum[_,space_]|IRExternalVector[_,space_,_Association]:>space,{0,Infinity}];
  If[Length[spaces]=!=1,Return[theta]];
  terms=lorentzVectorTerms[momentum,First[spaces]];
  If[terms==={} || FailureQ[terms],Return[theta]];
  scope=wolframScalarNative[conditions];
  scalar[u_,v_]:=wolframScalarNative[ReduceLorentzAlgebraIR[
    IRScalarProduct[First[spaces],u,v]]];
  candidates=Complement[Last/@terms,directions];
  known=Join[directions,Select[candidates,Function[vector,
    SameQ[ReduceLorentzAlgebraIR[IRScalarProduct[First[spaces],vector,vector]],IRScalar[0]]&&
    AnyTrue[directions,TrueQ[Refine[scalar[vector,#]>0,scope]]&]]]];
  If[!AllTrue[terms,MemberQ[known,Last[#]]&],Return[theta]];
  coefficients=wolframScalarNative/@(First/@terms);
  If[!TrueQ[Refine[Element[coefficients,Reals],scope]],Return[theta]];
  Which[
    TrueQ[Refine[And@@Thread[coefficients>=0]&&Or@@Thread[coefficients>0],scope]],IRScalar[1],
    TrueQ[Refine[And@@Thread[coefficients<=0]&&Or@@Thread[coefficients<0],scope]],IRScalar[0],
    True,theta]
 ]];

sourceScalarEnergySupport[input_,directions_List,conditions_] :=
  sourceEnergySupportScoped[input,directions,conditions,{}];

(* Freshen only the small support objects used by the proof. Completed
   scalar coefficients remain the same subexpressions throughout; renaming
   their full density and restoring it would reevaluate them twice. *)
sourceEnergySupportScoped[input_,directions_List,conditions_,rules_List] := Module[
  {expression=input,properties,scope,pieces,used=False,default,renamed,fresh,value,
   variables,localRules,guard},
  If[directions==={} || FreeQ[expression,_IRPositiveEnergyTheta],Return[expression]];
  Switch[Head[expression],
    IRPositiveEnergyTheta,integralRenameBound[sourceScalarEnergyTheta[
      integralRenameBound[expression,rules],directions,conditions],Reverse/@rules],
    IRSum|IRProduct,
      value=sourceEnergySupportScoped[#,directions,conditions,rules]&/@expression[[1]];
      If[value===expression[[1]],expression,
        If[Head[expression]===IRSum,canonicalizeIRSum[value],canonicalizeIRProduct[value]]],
    ConditionalExpression,
      guard=integralRenameBound[expression[[2]],rules];
      scope=conditions&&sourceEnergyClosedCondition[wolframScalarNative[guard]];
      ConditionalExpression[sourceEnergySupportScoped[expression[[1]],directions,scope,rules],expression[[2]]],
    Piecewise,
      pieces=Table[
        guard=integralRenameBound[piece[[2]],rules];
        scope=conditions&&sourceEnergyClosedCondition[wolframScalarNative[guard]];
        used=used||guard;
        {sourceEnergySupportScoped[piece[[1]],directions,scope,rules],piece[[2]]},
        {piece,expression[[1]]}];
      default=If[Length[expression]===2,expression[[2]],IRScalar[0]];
      Piecewise[pieces,sourceEnergySupportScoped[default,directions,
        conditions&&sourceEnergyClosedCondition[wolframScalarNative[Not[used]]],rules]],
    IRDeclaredIntegral,
      properties=expression[[4]];
      If[Lookup[properties,"Measure",None]=!="Lebesgue",Return[expression]];
      (* The binding-aware renamer handles the small domains/properties;
         a child shadows parent coordinate rules only in its own body. *)
      variables=expression[[1]];
      fresh=Table[Unique["EFTrix`Private`energyCoordinate$",{Temporary}],Length[expression[[1]]]];
      renamed=integralRenameDeclared[integralRenameBound[
        ReplacePart[expression,3->IRScalar[0]],rules],fresh];properties=renamed[[4]];
      localRules=Join[Thread[variables->fresh],Select[rules,!MemberQ[variables,First[#]]&]];
      scope=conditions&&Element[fresh,Reals]&&
        And@@MapThread[Function[{variable,domain},
          If[First[domain]===-Infinity,True,variable>=wolframScalarNative[First[domain]]]&&
          If[Last[domain]===Infinity,True,variable<=wolframScalarNative[Last[domain]]]],
          {fresh,renamed[[2]]}]&&
        And@@(sourceEnergyClosedCondition[wolframScalarNative[#]]&/@
          Lookup[properties,"ConvergenceConditions",{}]);
      value=sourceEnergySupportScoped[expression[[3]],directions,scope,localRules];
      If[value===expression[[3]],Return[expression]];
      If[value===IRScalar[0],Return[value]];
      IRDeclaredIntegral[variables,expression[[2]],value,expression[[4]]],
    _,expression]
];
