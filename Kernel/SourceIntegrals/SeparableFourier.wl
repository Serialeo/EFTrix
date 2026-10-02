(* Full-axis Fourier integrals with independent, constant frequencies.
   In each sign sector the ordinary density must be separately homogeneous
   in every coordinate. All radial integrals then close at once by their
   Abel-Mellin identity. No coordinate or source label selects this form. *)
ClearAll[sourceSeparableFourierShapeQ,sourceSeparableFourierForm,sourceFourierInitialDomainQ,
  sourceFourierHomogeneousDegrees];

(* Global positive scaling is stronger than a local Euler derivative.
   A noninteger principal power may only take a base with real scaling
   degree; otherwise its base can rotate across a branch cut. *)
sourceFourierHomogeneousDegrees[expression_,coordinates_List,conditions_] := Module[
  {degree,tag=Unique["fourierDegree$",{Temporary}],zero=ConstantArray[0,Length[coordinates]]},
  degree[value_] := Module[{parts,degrees,base},
    If[FreeQ[value,Alternatives@@coordinates],Return[zero]];
    If[MemberQ[coordinates,value],Return[UnitVector[Length[coordinates],First@FirstPosition[coordinates,value]]]];
    parts=List@@value;
    Switch[Head[value],
      Times,Total[degree/@parts],
      Plus,
        degrees=degree/@DeleteCases[parts,0];
        If[!AllTrue[Rest[degrees],Together[#-First[degrees]]===zero&],Throw[None,tag]];
        First[degrees],
      Power,
        If[!FreeQ[Last[value],Alternatives@@coordinates],Throw[None,tag]];
        base=degree[First[value]];
        If[!TrueQ[Refine[Element[Last[value],Integers],conditions]]&&
            !TrueQ[Refine[Element[base,Reals],conditions]],Throw[None,tag]];
        Last[value] base,
      Abs,Refine[Re/@degree[First[value]],conditions],
      _,Throw[None,tag]]
  ];
  WithCleanup[Catch[degree[expression],tag],Clear[degree]]
];

sourceFourierInitialDomainQ[convergence_,conditions_] := Module[{domain,parameters},
  domain=analyticDomainCondition[conditions&&convergence];
  parameters=analyticExpressionScalarSymbols[domain];
  If[parameters==={},Return[TrueQ[domain]]];
  With[{p=parameters,d=domain},TrueQ[Block[{$Assumptions=True},
    Resolve[Exists[p,d],Complexes]]]]
];

sourceSeparableFourierShapeQ[expression_,variables_List,domains_List] := Module[
  {phases,phase,coefficients},
  If[variables==={} || domains=!=ConstantArray[{-Infinity,Infinity},Length[variables]],Return[False]];
  phases=DeleteDuplicates@Cases[expression,Power[E,arg_]/;
    !FreeQ[arg,Alternatives@@variables]:>arg,{0,Infinity}];
  If[Length[phases]=!=1,Return[False]];phase=First[phases];
  If[!PolynomialQ[phase,variables],Return[False]];
  coefficients=CoefficientRules[phase,variables];
  AllTrue[coefficients,Total[First[#]]<=1&] &&
    AllTrue[variables,!TrueQ[Coefficient[phase,#]===0]&]
];

sourceSeparableFourierForm[expression_,variables_List,domains_List,conditions_] := Module[
  {pair=analyticConditionalData[expression],body,phase,frequencies,radii,sector,
   scope,terms,values={},convergence={},degree,powers,coefficient,signs,result},
  If[!sourceSeparableFourierShapeQ[pair[[1]],variables,domains] ||
      !FreeQ[pair[[1]],_DiracDelta|_Derivative|_IRDelta|_IROnShellDelta|_IRPlusDistribution],Return[None]];
  phase=First@DeleteDuplicates@Cases[pair[[1]],Power[E,arg_]/;
    !FreeQ[arg,Alternatives@@variables]:>arg,{0,Infinity}];
  frequencies=Together[Coefficient[phase,#]/I]&/@variables;
  If[!TrueQ[Refine[Element[frequencies,Reals]&&And@@(#!=0&/@frequencies),conditions]],Return[None]];
  body=Factor[pair[[1]]/Exp[phase]] Exp[phase/.Thread[variables->0]];
  radii=Table[Unique["fourierRadius$",{Temporary}],Length[variables]];
  scope=conditions&&pair[[2]]&&And@@Thread[radii>0]&&Element[radii,Reals];
  Do[
    sector=Factor[Refine[body/.Thread[variables->signs radii],scope]];
    If[!FreeQ[sector,_HeavisideTheta|_Piecewise|_ConditionalExpression],Return[None,Module]];
    terms={sector};
    Do[
      degree=sourceFourierHomogeneousDegrees[term,radii,scope];
      If[degree===None,Return[None,Module]];
      powers=Together/@(degree+1);
      If[AnyTrue[powers,NumberQ[#]&&!TrueQ[Re[#]>0]&],Return[None,Module]];
      coefficient=term/.Thread[radii->1];
      AppendTo[values,coefficient Times@@MapThread[
        Gamma[#1](-I #2 #3)^(-#1)&,{powers,signs,frequencies}]];
      AppendTo[convergence,And@@(#>0&/@(Re/@powers))],
      {term,DeleteCases[terms,0]}],
    {signs,Tuples[{-1,1},Length[variables]]}];
  result=Total[values];
  convergence=And@@DeleteDuplicates[convergence];
  If[!sourceFourierInitialDomainQ[convergence,conditions],Return[None]];
  <|"Expression"->result,"Conditions"->pair[[2]],
    "ConvergenceDomain"->convergence,
    "AnalyticContinuation"->"MeromorphicContinuationOfTheAbelFourierMellinIntegrals"|>
];
