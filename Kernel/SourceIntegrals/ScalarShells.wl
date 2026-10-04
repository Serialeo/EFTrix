(* An affine mass-shell delta inside a scalar binder fixes that coordinate
   before any remaining momentum integration. Causal factors independent of
   this coordinate remain exactly as declared. No boundary limit or exchange
   of integrations is used. *)
ClearAll[sourceScalarShellPolynomialQ,sourceScalarShellFactors,sourceScalarShellFactor,
  sourceScalarShellRegularCoefficient,sourceScalarShellIntegral,
  sourceScalarDeltaPowerOrders,sourceScalarDeltaTermDomain,sourceScalarDeltaZeroIntegral];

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
  If[FreeQ[integral[[3]],_IROnShellDelta],Return[None]];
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

(* A transverse zero trace pairs to zero with affine Dirac measures. Keep
   every original causal width finite while taking this trace. Tangential
   analytic distributions remain one family; no pointwise product with
   their contact terms is formed. Principal complex powers are not merged. *)
sourceScalarDeltaPowerOrders[base_,coordinates_List,scope_] := Module[
  {parts={Numerator[Together[base]],Denominator[Together[base]]},degrees,unit,orders={}},
  If[!AllTrue[parts,PolynomialQ[#,coordinates]&],Return[None]];
  Do[
    degrees=Exponent[Expand[part],#,Min]&/@coordinates;
    If[!AllTrue[degrees,IntegerQ],Return[None,Module]];
    unit=Cancel[part/Times@@MapThread[#1^#2&,{coordinates,degrees}]];
    If[!TrueQ[Refine[(unit/.Thread[coordinates->0])!=0,scope]],Return[None,Module]];
    AppendTo[orders,degrees],{part,parts}];
  First[orders]-Last[orders]
];

sourceScalarDeltaTermDomain[term_,coordinates_List,tangent_List,scope_] := Module[
  {factors=If[Head[term]===Times,List@@term,{term}],exponents=ConstantArray[0,Length[coordinates]],
   base,power,orders,zero=False,nonzero,bounds={},phase},
  Do[
    If[FreeQ[factor,Alternatives@@coordinates],Continue[]];
    If[tangent=!={}&&!FreeQ[factor,Alternatives@@tangent],Return[None,Module]];
    {base,power}=If[Head[factor]===Power,List@@factor,{factor,1}];
    Which[
      base===E,
        phase=Together[-I power];
        If[PolynomialQ[power,coordinates]||
            (PolynomialQ[Numerator[phase],coordinates]&&PolynomialQ[Denominator[phase],coordinates]&&
              TrueQ[Refine[Element[phase,Reals],scope&&Element[coordinates,Reals]&&
                Denominator[phase]!=0]]),Continue[],Return[None,Module]],
      Head[factor]===HeavisideTheta&&AllTrue[List@@factor,PolynomialQ[#,coordinates]&&
        TrueQ[Refine[Element[#,Reals],scope&&Element[coordinates,Reals]]]&],Continue[],
      FreeQ[power,Alternatives@@coordinates],
        orders=sourceScalarDeltaPowerOrders[base,coordinates,scope];
        If[ListQ[orders],exponents+=power*orders,
          If[PolynomialQ[base,coordinates],
            If[!IntegerQ[power]||power<0,AppendTo[bounds,Re[power]>0]];
            zero=zero||(power=!=0&&TrueQ[Refine[(base/.Thread[coordinates->0])==0,scope]]),
            Return[None,Module]]],
      True,Return[None,Module]],{factor,factors}];
  nonzero=DeleteCases[Together/@exponents,0];
  If[!zero&&nonzero==={},Return[None]];
  And@@Join[bounds,Re[#]>0&/@nonzero]
];

sourceScalarDeltaZeroIntegral[integral_IRDeclaredIntegral,conditions_] :=
 Block[{$Assumptions=True},Module[
  {variables=integral[[1]],body,deltaFactors,poles,native,arguments,matrix,scope,
   positions=None,determinant,normal,tangent,roots,coordinates,density,pair,terms,domains,convergence},
  If[Lookup[integral[[4]],"Measure",None]=!="Lebesgue"||!MatchQ[variables,{__Symbol}]||
      integral[[2]]=!=ConstantArray[{-Infinity,Infinity},Length[variables]],Return[None]];
  If[FreeQ[integral[[3]],_IRDelta|_DiracDelta],Return[None]];
  body=canonicalizeIR[integral[[3]]];
  If[FreeQ[body,_IRDelta|_DiracDelta]||
      !FreeQ[body,_IROnShellDelta|_IRDeclaredIntegral|_IRPlusDistribution|_Derivative],Return[None]];
  poles=DeleteDuplicates@Cases[body,
    pole:(_IRPropagatorDenominator|_IRScalarPropagatorDenominator|_IRTensor)/;
      !FreeQ[pole,IRPolePrescription[s_]/;s=!=0]:>pole,{0,Infinity}];
  native=If[poles==={},wolframScalarIntegralData[body,variables,conditions,integral[[2]]],
    sourceCausalConeNative[body,variables,poles,conditions,integral[[2]]]];
  If[!AssociationQ[native],Return[native]];
  pair=analyticConditionalData[native["Expression"]];density=Factor[First[pair]];
  deltaFactors=Cases[If[Head[density]===Times,List@@density,{density}],_DiracDelta];
  If[deltaFactors==={}||Length[deltaFactors]>Length[variables],Return[None]];
  density=density/.Thread[deltaFactors->1];
  If[!FreeQ[density,_DiracDelta],Return[None]];
  arguments=First/@deltaFactors;
  If[!AllTrue[arguments,PolynomialQ[#,variables]&&
      AllTrue[First/@CoefficientRules[#,variables],Total[#]<=1&]&],Return[None]];
  scope=native["Conditions"]&&Element[variables,Reals];
  matrix=Table[Coefficient[argument,variable],{argument,arguments},{variable,variables}];
  If[!TrueQ[Refine[Element[Join[Flatten[matrix],arguments],Reals],scope]],Return[None]];
  Do[
    determinant=Together[Det[matrix[[All,candidate]]]];
    If[TrueQ[Refine[determinant!=0,scope]],positions=candidate;Break[]],
    {candidate,Subsets[Range[Length[variables]],{Length[arguments]}]}];
  If[positions===None,Return[None]];
  normal=variables[[positions]];tangent=DeleteCases[variables,Alternatives@@normal];
  roots=Together/@LinearSolve[matrix[[All,positions]],-(arguments/.Thread[normal->0])];
  If[tangent=!={}&&!FreeQ[roots,Alternatives@@tangent],Return[None]];
  If[poles=!={}&&!TrueQ[Refine[Element[native["Bases"],Reals],scope]],Return[None]];
  coordinates=Table[Unique["sourceDeltaNormal$",{Temporary}],Length[normal]];
  density=Expand[density/.Thread[normal->roots+coordinates]];
  scope=Refine[scope&&Last[pair],Element[variables,Reals]];
  terms=If[Head[density]===Plus,List@@density,{density}];
  domains=sourceScalarDeltaTermDomain[#,coordinates,tangent,scope]&/@DeleteCases[terms,0];
  If[MemberQ[domains,None],Return[None]];
  convergence=And@@domains;
  If[!sourceFourierInitialDomainQ[convergence,scope],Return[None]];
  <|"Expression"->IRScalar[Refine[0/Abs[determinant],scope]],"SupportRules"->{},
    "ConvergenceDomain"->convergence,
    "AnalyticContinuation"->{"JointMeromorphicContinuationOfTheAffineDeltaZeroTraceWithIndependentOriginalWidths"}|>
 ]];
