(* An affine mass-shell delta inside a scalar binder fixes that coordinate
   before any remaining momentum integration. Causal factors independent of
   this coordinate remain exactly as declared. No boundary limit or exchange
   of integrations is used. *)
ClearAll[sourceScalarShellFactors,sourceScalarShellFactor,
  sourceScalarShellRegularCoefficient,sourceScalarShellIntegral,
  sourceScalarDeltaPowerOrders,sourceScalarDeltaTermDomain,sourceScalarDeltaZeroIntegral];

sourceScalarShellFactors[shell:DiracDelta[_]] := {shell};
sourceScalarShellFactors[expression_Times] := Union@@(sourceScalarShellFactors/@(List@@expression));
sourceScalarShellFactors[expression_Plus] := Intersection@@(sourceScalarShellFactors/@(List@@expression));
sourceScalarShellFactors[_] := {};
sourceScalarShellFactor[expression_,shell_] := Module[{children,count},
  If[expression===shell,Return[{1,1}]];
  Switch[Head[expression],
    Times,children=sourceScalarShellFactor[#,shell]&/@(List@@expression);
      {Total[First/@children],Times@@(Last/@children)},
    Plus,children=sourceScalarShellFactor[#,shell]&/@(List@@expression);
      If[AllTrue[children,First[#]===1&],{1,Total[Last/@children]},{0,expression}],
    _,{0,expression}]
];
sourceScalarShellRegularCoefficient[expression_,variable_,rules_List,scope_] := Module[
  {children,value,argument,sign,power},
  If[FreeQ[expression,variable],Return[<|"Expression"->expression,"SupportRules"->{}|>]];
  Switch[Head[expression],
    HeavisideTheta,
      If[Length[expression]=!=1,Return[None]];
      argument=First[expression];sign=sourceEulerRealSign[argument/.rules,scope];
      If[sign===0,Return[None]];value=If[sign===1,1,0];
      <|"Expression"->value,"SupportRules"->{expression->value}|>,
    Plus|Times,
      children=sourceScalarShellRegularCoefficient[#,variable,rules,scope]&/@(List@@expression);
      If[!AllTrue[children,AssociationQ],Return[None]];
      value=Head[expression]@@Lookup[children,"Expression"];
      <|"Expression"->value,"SupportRules"->Flatten[Lookup[children,"SupportRules"],1]|>,
    Power,
      power=expression[[2]];If[!IntegerQ[power]||power<0,Return[None]];
      value=sourceScalarShellRegularCoefficient[expression[[1]],variable,rules,scope];
      If[!AssociationQ[value],Return[None]];Append[value,"Expression"->value["Expression"]^power],
    _,If[PolynomialQ[expression,variable],<|"Expression"->expression,"SupportRules"->{}|>,None]]
];

sourceScalarShellIntegral[integral_ScalarIntegral,conditions_] := Block[{$Assumptions=True},Module[
  {variables=integral[[1]],domains=integral[[2]],properties=integral[[4]],body,
   shells,poles,scope,spaces,base,polynomial,coefficients,slope,root,
   variable,position,coefficient,regular,rules,
   supportRules,updatedProperties,updatedVariables,updatedDomains,value},
  If[!MatchQ[variables,{__Symbol}],Return[None]];
  If[FreeQ[integral[[3]],_DiracDelta],Return[None]];
  body=integral[[3]];
  shells=sourceScalarShellFactors[body];
  If[shells==={},Return[None]];
  poles=DeleteDuplicates@Cases[body,
    pole_BoundaryValuePower/;pole[[3]]=!=0:>pole,{0,Infinity}];
  scope=conditions&&Element[variables,Reals];
  Do[
    variable=variables[[position]];
    If[domains[[position]]=!={-Infinity,Infinity} || !FreeQ[domains,variable] ||
        !FreeQ[poles,variable],Continue[]];
    Do[
      If[FreeQ[shell,variable],Continue[]];
      coefficient=sourceScalarShellFactor[body,shell];
      If[First[coefficient]=!=1,Continue[]];
      polynomial=First[shell];
      If[!PolynomialQ[polynomial,variable] || Exponent[polynomial,variable]=!=1,Continue[]];
      coefficients=Last/@CoefficientRules[polynomial,{variable}];
      slope=Coefficient[polynomial,variable];
      If[!TrueQ[Refine[Element[coefficients,Reals]&&slope!=0,scope]],Continue[]];
      root=Together[-(polynomial/.variable->0)/slope];
      If[!TrueQ[Refine[Element[root,Reals],scope]],Continue[]];
      rules={variable->root};
      regular=sourceScalarShellRegularCoefficient[Last[coefficient],variable,rules,scope];
      If[!AssociationQ[regular],Continue[]];
      supportRules=Prepend[regular["SupportRules"],shell->1];
      value=Refine[1/Abs[slope],scope] integralRenameBound[regular["Expression"],rules];
      updatedVariables=Delete[variables,position];updatedDomains=Delete[domains,position];
      updatedProperties=integralRenameBound[properties,rules];
      If[updatedVariables=!={},value=ScalarIntegral[updatedVariables,updatedDomains,value,updatedProperties]];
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

sourceScalarDeltaZeroIntegral[integral_ScalarIntegral,conditions_] :=
 Block[{$Assumptions=True},Module[
  {variables=integral[[1]],body,deltaFactors,poles,native,arguments,matrix,scope,
   positions=None,determinant,normal,tangent,roots,coordinates,density,pair,terms,domains,convergence},
  If[!MatchQ[variables,{__Symbol}]||
      integral[[2]]=!=ConstantArray[{-Infinity,Infinity},Length[variables]],Return[None]];
  If[FreeQ[integral[[3]],_DiracDelta],Return[None]];
  body=integral[[3]];
  If[FreeQ[body,_DiracDelta]||
      !FreeQ[body,_ScalarIntegral|_Derivative],Return[None]];
  poles=DeleteDuplicates@Cases[body,
    pole_BoundaryValuePower/;pole[[3]]=!=0:>pole,{0,Infinity}];
  native=If[poles==={},scalarIntegralData[body,variables,conditions,integral[[2]]],
    sourceCausalConeNative[body,variables,poles,conditions,integral[[2]]]];
  If[!AssociationQ[native],Return[native]];
  pair=analyticConditionalData[native["Expression"]];density=Factor[First[pair]];
  deltaFactors=Cases[If[Head[density]===Times,List@@density,{density}],d:DiracDelta[_]:>d];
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
  coordinates=Table[executionSymbol["sourceDeltaNormal"],Length[normal]];
  density=Expand[density/.Thread[normal->roots+coordinates]];
  scope=Refine[scope&&Last[pair],Element[variables,Reals]];
  terms=If[Head[density]===Plus,List@@density,{density}];
  domains=sourceScalarDeltaTermDomain[#,coordinates,tangent,scope]&/@DeleteCases[terms,0];
  If[MemberQ[domains,None],Return[None]];
  convergence=And@@domains;
  If[!sourceFourierInitialDomainQ[convergence,scope],Return[None]];
  <|"Expression"->Refine[0/Abs[determinant],scope],"SupportRules"->{},
    "ConvergenceDomain"->convergence,
    "AnalyticContinuation"->{"JointMeromorphicContinuationOfTheAffineDeltaZeroTraceWithIndependentOriginalWidths"}|>
 ]];
