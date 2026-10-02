(* An affine mass-shell delta inside a scalar binder fixes that coordinate
   before any remaining momentum integration. Causal factors independent of
   this coordinate remain exactly as declared. No boundary limit or exchange
   of integrations is used. *)
ClearAll[sourceScalarShellPolynomialQ,sourceScalarShellFactors,sourceScalarShellFactor,
  sourceScalarShellRegularCoefficient,sourceScalarShellIntegral];

sourceScalarShellPolynomialQ[expression_,variable_] := If[FreeQ[expression,variable],True,
  Switch[Head[expression],
    IRScalar,PolynomialQ[expression[[1]],variable],
    IRSum|IRProduct,AllTrue[expression[[1]],sourceScalarShellPolynomialQ[#,variable]&],
    IRPower,With[{power=coefficientDomainToOrdinary[expression[[2]]]},
      IntegerQ[power]&&power>=0&&sourceScalarShellPolynomialQ[expression[[1]],variable]],
    _,False]];

(* Factor only the finite sum/product syntax of the density. Distributions
   stored in tensor declarations or other metadata are not factors. *)
sourceScalarShellFactors[shell_IROnShellDelta] := {shell};
sourceScalarShellFactors[IRProduct[factors_List]] :=
  Union@@(sourceScalarShellFactors/@factors);
sourceScalarShellFactors[IRSum[terms_List]] := If[terms==={}, {},
  Fold[Intersection,sourceScalarShellFactors[First[terms]],sourceScalarShellFactors/@Rest[terms]]];
sourceScalarShellFactors[_] := {};

sourceScalarShellFactor[expression_,shell_] := Module[{children,count},
  If[expression===shell,Return[{1,IRScalar[1]}]];
  Switch[Head[expression],
    IRProduct,
      children=sourceScalarShellFactor[#,shell]&/@expression[[1]];
      count=Total[First/@children];
      {count,canonicalizeIRProduct[Last/@children]},
    IRSum,
      children=sourceScalarShellFactor[#,shell]&/@expression[[1]];
      If[children=!={}&&AllTrue[children,First[#]===1&],
        {1,canonicalizeIRSum[Last/@children]},{0,expression}],
    _,{0,expression}]
];

sourceScalarShellRegularCoefficient[expression_,variable_,rules_List,scope_] := Module[
  {children,value,argument,sign,power},
  If[FreeQ[expression,variable],Return[<|"Expression"->expression,"SupportRules"->{}|>]];
  Switch[Head[expression],
    IRTheta,
      argument=ReduceLorentzAlgebraIR[expression[[1]]];
      If[!MatchQ[argument,IRScalar[_]],Return[None]];
      sign=sourceEulerRealSign[argument[[1]]/.rules,scope];
      If[sign===0,Return[None]];
      value=IRScalar[If[sign===1,1,0]];
      <|"Expression"->value,"SupportRules"->{expression->value}|>,
    IRSum|IRProduct,
      children=sourceScalarShellRegularCoefficient[#,variable,rules,scope]&/@expression[[1]];
      If[!AllTrue[children,AssociationQ],Return[None]];
      value=If[Head[expression]===IRSum,canonicalizeIRSum[Lookup[children,"Expression"]],
        canonicalizeIRProduct[Lookup[children,"Expression"]]];
      <|"Expression"->value,"SupportRules"->Flatten[Lookup[children,"SupportRules"],1]|>,
    IRPower,
      power=coefficientDomainToOrdinary[expression[[2]]];
      If[!IntegerQ[power]||power<0,Return[None]];
      value=sourceScalarShellRegularCoefficient[expression[[1]],variable,rules,scope];
      If[!AssociationQ[value],Return[None]];
      Append[value,"Expression"->canonicalizeIR[IRPower[value["Expression"],expression[[2]]]]],
    _,If[sourceScalarShellPolynomialQ[expression,variable],
      <|"Expression"->expression,"SupportRules"->{}|>,None]]
];

sourceScalarShellIntegral[integral_IRDeclaredIntegral,conditions_] := Block[{$Assumptions=True},Module[
  {variables=integral[[1]],domains=integral[[2]],properties=integral[[4]],body,
   shells,poles,scope,spaces,base,polynomial,coefficients,slope,root,
   variable,position,coefficient,regular,rules,
   supportRules,updatedProperties,updatedVariables,updatedDomains,value,definitions},
  If[Lookup[properties,"Measure",None]=!="Lebesgue" ||
      !MatchQ[variables,{__Symbol}],Return[None]];
  body=canonicalizeIR[integral[[3]]];
  shells=sourceScalarShellFactors[body];
  If[shells==={},Return[None]];
  poles=DeleteDuplicates@Cases[body,
    pole:(_IRPropagatorDenominator|_IRScalarPropagatorDenominator|_IRTensor)/;
      !FreeQ[pole,IRPolePrescription[s_]/;s=!=0]:>pole,{0,Infinity}];
  scope=wolframScalarNative[conditions]&&Element[variables,Reals];
  Do[
    variable=variables[[position]];
    If[domains[[position]]=!={-Infinity,Infinity} || !FreeQ[domains,variable] ||
        !FreeQ[poles,variable],Continue[]];
    Do[
      If[FreeQ[shell,variable],Continue[]];
      coefficient=sourceScalarShellFactor[body,shell];
      If[First[coefficient]=!=1,Continue[]];
      spaces=DeleteDuplicates@Cases[shell[[1]],
        IRMomentum[_,space_]|IRExternalVector[_,space_,_Association]:>space,{0,Infinity}];
      If[Length[spaces]=!=1,Continue[]];
      base=ReduceLorentzAlgebraIR[canonicalizeIRSum[{
        IRScalarProduct[First[spaces],shell[[1]],shell[[1]]],
        canonicalizeIRProduct[{IRScalar[-1],IRPower[shell[[2]],IRScalar[2]]}]}]];
      If[!MatchQ[base,IRScalar[_]],Continue[]];
      polynomial=base[[1]];
      If[!PolynomialQ[polynomial,variable] || Exponent[polynomial,variable]=!=1,Continue[]];
      coefficients=Last/@CoefficientRules[polynomial,{variable}];
      slope=Coefficient[polynomial,variable];
      If[!TrueQ[Refine[Element[coefficients,Reals]&&slope!=0,scope]],Continue[]];
      root=Together[-(polynomial/.variable->0)/slope];
      If[!TrueQ[Refine[Element[root,Reals],scope]],Continue[]];
      rules={variable->root};
      regular=sourceScalarShellRegularCoefficient[Last[coefficient],variable,rules,scope];
      If[!AssociationQ[regular],Continue[]];
      supportRules=Prepend[regular["SupportRules"],shell->IRScalar[1]];
      value=canonicalizeIRProduct[{IRScalar[Refine[1/Abs[slope],scope]],
        integralRenameBound[regular["Expression"],rules]}];
      updatedVariables=Delete[variables,position];updatedDomains=Delete[domains,position];
      updatedProperties=properties;
      If[KeyExistsQ[properties,"CoordinateDefinitions"],
        definitions=Select[properties["CoordinateDefinitions"],First[#]=!=variable&];
        updatedProperties=Append[updatedProperties,"CoordinateDefinitions"->definitions]];
      If[KeyExistsQ[properties,"VariableDimensions"],updatedProperties=Append[updatedProperties,
        "VariableDimensions"->Delete[properties["VariableDimensions"],position]]];
      updatedProperties=integralRenameBound[updatedProperties,rules];
      If[updatedVariables=!={},value=IRDeclaredIntegral[updatedVariables,updatedDomains,value,updatedProperties]];
      Return[<|"Expression"->value,"SupportRules"->Join[DeleteDuplicates[supportRules],rules],
        "AnalyticContinuation"->{"ExactAffineMassShellDeltaInTheOriginalScalarBinder"}|>,Module],
      {shell,shells}],{position,Length[variables]}];
  None
]];
