(* A supported bilinear cone with a contiguous Dirichlet-sphere pair.
   S_nu has Beta T parameters (nu,nu+1/2) and a sphere coordinate U with
   density (1-U^2)^(nu-1/2). Its three arguments are
     {(2x-1)z/x, -(1-x)z^2/x, (1-x)z/x}.
   The SAME causal boundary of the contiguous combination
     H=S_nu-(nu/(2nu+1/2)) (z/x) S_(nu+1)
   is the normalized average of
     (x-r)/(x+(1-2x)r-2 Sqrt[x(1-x)r(1-r)] U), r=z T.
   For real nu>0 its average absolute value is at most one: at nu=0
   the arcsine angular integral has modulus one, and all even sphere
   moments decrease with nu. The beta average preserves this bound.

   The classifier below requires bounded polynomial coefficients of H(x,z),
   H(1-x,z), and 1, with z=1-y^2/(L t phi), L>0. Each original causal
   monomial is either t/(P_t P_phi) or phi/(P_phi P_phi), with arbitrary
   nonzero real slopes and the original positive widths. Thus its local
   boundary is bounded by the ordinary 1/phi density. In compact sets,
   integrating y bounds it by t^(2 Re[nu]-1-2 Re[eta]) phi^(2 Re[nu]-1).
   Re[nu]>0 and Re[nu]>Re[eta] establish the boundary distribution without
   a missing endpoint contact, before any noncompact Mellin integration.

   With u=t phi, lambda=phi, the full measure is
     lambda^(2eta-1) u^(-1-2eta) [x(1-x)]^(nu-1-eta)
       (Lu-y^2)^(2nu-1/2) exp(i frequency y) times bounded coefficients.
   A Gaussian Fourier Abel factor gives the spectator germ
     Re[nu]>0, 0<Re[nu-eta]<1/4.
   It meets both Re[eta]>0 and Re[eta]<0. The two lambda endpoints therefore
   continue separately to +/-T^(2eta)/(2eta), using the existing pure-orbit
   definition, and cancel before any specialization or Abel limit.
   This does NOT interchange a finite-width full integral with its boundary
   limit; that different order need not exist. No source label is used. *)
ClearAll[sourceDirichletOrbitFunctionData,sourceDirichletOrbitPolynomial,sourceDirichletOrbitParameterAnalyticQ,
  sourceDirichletOrbitForm,sourceCausalDirichletOrbitIntegral];

sourceDirichletOrbitFunctionData[function_SrivastavaDaoust,x_,y_,t_,phi_,length_,scope_] := Module[
  {upper=function[[1]],lower=function[[2]],arguments=function[[3]],boundary=function[[4]],nu,shift,z,expected,orientation},
  If[Dimensions[upper]=!={2,2}||Dimensions[lower]=!={2,2}||Length[arguments]=!=3||
      !MatchQ[boundary,{{1|-1},{{1,2,2}}}],Return[None]];
  If[upper[[1]]=!={1,{1,2,2}}||upper[[2,2]]=!={1,2,1}||
      lower[[1,2]]=!={1,2,1}||lower[[2,2]]=!={0,1,1},Return[None]];
  nu=Together[lower[[2,1]]-1];shift=Together[upper[[2,1]]-nu];
  If[!MemberQ[{0,1},shift]||Together[lower[[1,1]]-2nu-1/2-shift]=!=0||
      !FreeQ[nu,x|y|t|phi],Return[None]];
  z=1-y^2/(length t phi);arguments=Together/@arguments;
  Do[With[{fraction=If[orientation===1,x,1-x]},
      expected={(2fraction-1)z/fraction,-(1-fraction)z^2/fraction,(1-fraction)z/fraction}];
    If[AllTrue[Together/@(arguments-expected),#===0&],
      Return[<|"Nu"->nu,"Shift"->shift,"Orientation"->orientation,"Boundary"->boundary|>,Module]],
    {orientation,2}];
  None
];
sourceDirichletOrbitFunctionData[___] := None;

(* Inspect the original held coefficient tree, before positive-domain
   simplification can hide nonanalytic parameter dependence. Piecewise
   values may depend meromorphically on the parameters, but their guards
   and parameter absolute values/signs may not. *)
sourceDirichletOrbitParameterAnalyticQ[held_HoldComplete,parameters_List] := Module[{branches},
  If[!FreeQ[held,term:head_[___]/;
      MemberQ[{Abs,Re,Im,Conjugate,Sign,UnitStep,HeavisideTheta},head]&&
        !FreeQ[HoldComplete[term],Alternatives@@parameters]],Return[False]];
  If[!FreeQ[held,HoldPattern[ConditionalExpression[_,guard_]]/;
      !FreeQ[HoldComplete[guard],Alternatives@@parameters]],Return[False]];
  branches=Cases[held,HoldPattern[Piecewise[rows_List,___]]:>HoldComplete[rows],{0,Infinity}];
  AllTrue[branches,Cases[#,HoldPattern[{_,guard_}]/;
    !FreeQ[HoldComplete[guard],Alternatives@@parameters],{2}]==={}&]
];

(* After the common positive powers have been extracted, only a polynomial
   in x and y^2/(L t phi) is a bounded coefficient on the closed square.
   Rational endpoint factors are not silently accepted as bounded. *)
sourceDirichletOrbitPolynomial[value_,x_,y_,t_,phi_,length_,z_,scope_] := Module[
  {normalized,coefficients,result},
  normalized=Together[FullSimplify[PowerExpand[value,Assumptions->scope],scope]];
  If[!PolynomialQ[normalized,{x,y}],Return[None]];
  coefficients=polynomialCoordinateCoefficients[normalized,{y}];
  If[AnyTrue[coefficients,OddQ[First[First[#]]]&],Return[None]];
  result=Together@Total[(Last[#](length*t*phi*(1-z))^(First[First[#]]/2))&/@coefficients];
  If[FreeQ[result,y|t|phi]&&PolynomialQ[result,{x,z}],result,None]
];

(* t is the total positive coordinate and a=x t its finite fraction. The
   original pole markers are retained until each separate causal monomial
   has the numerator needed for the local distribution bound. *)
sourceDirichletOrbitForm[native_Association,pair_List,variables_List,y_,a_,t_,phi_,length_,cone_,freeScope_] := Module[
  {x=Unique["dirichletFraction$",{Temporary}],z=Unique["dirichletRadius$",{Temporary}],
   u=Unique["dirichletProduct$",{Temporary}],body,scope,functions,descriptions,nu,
   tags,marked,phase,frequency,thetas,markers=native["Markers"],bases=native["Bases"],
   classes,slopes,index,ratio,polynomial,records,orders,qt,qp,coefficient,byFunction,
   other,degree,eta,common,reduced,h0,h1,plain,orientation,zeroPosition,shiftPosition,
   polynomials={},etas={},lower={},upper={},parameters,validity,geometry,zValue,raw,rawAliases},
  raw=With[{original=pair[[1]]},HoldComplete[original]];
  rawAliases=With[{rules=native["RestoreRules"]},HoldComplete[rules]];
  scope=freeScope&&
    length>0&&t>0&&phi>0&&0<x<1&&length t phi>y^2&&Element[y,Reals];
  scope=scope/.a->x t;
  body=Refine[pair[[1]]/.a->x t,scope];
  functions=DeleteDuplicates@Cases[body,_SrivastavaDaoust,{0,Infinity}];
  If[Length[functions]=!=4||!FreeQ[body,_AppellF1|_KampeDeFeriet|_Hypergeometric2F1],Return[None]];
  descriptions=sourceDirichletOrbitFunctionData[#,x,y,t,phi,length,scope]&/@functions;
  If[!AllTrue[descriptions,AssociationQ]||Length[DeleteDuplicates[Lookup[descriptions,"Nu"]]]=!=1||
      Length[DeleteDuplicates[Lookup[descriptions,"Boundary"]]]=!=1||
      Sort[Lookup[#,{"Orientation","Shift"}]&/@descriptions]=!={{1,0},{1,1},{2,0},{2,1}},Return[None]];
  nu=First[descriptions]["Nu"];tags=Table[Unique["dirichletFunction$",{Temporary}],4];
  marked=body/.Thread[functions->tags];
  thetas=DeleteDuplicates@Cases[marked,_HeavisideTheta,{0,Infinity}];
  If[!AllTrue[Flatten[List@@#&/@thetas],TrueQ[FullSimplify[#>0,scope]]&],Return[None]];
  marked=marked/.Thread[thetas->1];
  If[!FreeQ[marked,_Piecewise|_ConditionalExpression]||!PolynomialQ[marked,tags],Return[None]];
  If[AnyTrue[First/@polynomialCoordinateCoefficients[marked,tags],Total[#]>1&],Return[None]];
  phase=DeleteDuplicates@Cases[marked,Power[E,e_]/;!FreeQ[e,y]:>e,{0,Infinity}];
  If[Length[phase]=!=1,Return[None]];phase=First[phase];frequency=Together[Coefficient[phase,y]/I];
  If[Together[phase-I frequency y]=!=0||!FreeQ[frequency,Alternatives@@variables]||
      !TrueQ[Refine[Element[frequency,Reals]&&frequency!=0,scope]],Return[None]];
  classes={};slopes={};
  Do[ratio=Together/@(base/{t,phi});
    index=SelectFirst[Range[2],FreeQ[ratio[[#]],Alternatives@@variables]&&
      TrueQ[Refine[Element[ratio[[#]],Reals]&&ratio[[#]]!=0,scope]]&,None];
    If[index===None,Return[None,Module]];
    AppendTo[classes,index];AppendTo[slopes,ratio[[index]]],{base,bases}];
  marked=t marked; (* da = t dx *)
  polynomial=Together[marked/.Thread[markers->(1/markers)]];
  If[!PolynomialQ[polynomial,markers],Return[None]];
  records=polynomialCoordinateCoefficients[polynomial,markers];
  zValue=1-y^2/(length t phi);
  Do[
    orders=First[record];qt=Total[Pick[orders,classes,1]];qp=Total[Pick[orders,classes,2]];
    If[!MemberQ[{{0,2},{1,1}},{qt,qp}],Return[None,Module]];
    coefficient=Last[record];
    byFunction=Coefficient[coefficient,#]&/@tags;plain=coefficient/.Thread[tags->0];
    other=SelectFirst[Join[byFunction,{plain}],#=!=0&,None];If[other===None,Continue[]];
    other=(other/(t^qt phi^(qp-1)))/.phi->u/t;
    degree=Together[t D[other,t]/other];
    If[!FreeQ[degree,x|y|t|u],Return[None,Module]];
    eta=Together[-(degree+1)/2];
    common=Exp[phase] t^(-1-2eta)*(x*(1-x))^(nu-1-eta)*
      (length t phi-y^2)^(2nu-1/2)*t^qt phi^(qp-1);
    reduced=FullSimplify[PowerExpand[#/common,Assumptions->scope],scope]&/@byFunction;
    Do[
      zeroPosition=First@FirstPosition[descriptions,d_/;d["Orientation"]===orientation&&d["Shift"]===0];
      shiftPosition=First@FirstPosition[descriptions,d_/;d["Orientation"]===orientation&&d["Shift"]===1];
      h0=reduced[[zeroPosition]];h1=reduced[[shiftPosition]];
      If[!TrueQ[FullSimplify[h1+nu/(2nu+1/2)*zValue/If[orientation===1,x,1-x]*h0==0,scope]],
        Return[None,Module]];
      h0=sourceDirichletOrbitPolynomial[h0,x,y,t,phi,length,z,scope];
      If[h0===None,Return[None,Module]];AppendTo[polynomials,h0],{orientation,2}];
    plain=sourceDirichletOrbitPolynomial[plain/common,x,y,t,phi,length,z,scope];
    If[plain===None,Return[None,Module]];AppendTo[polynomials,plain];AppendTo[etas,eta];
    AppendTo[lower,Re[nu]>0&&0<Re[nu-eta]<1/4&&Re[eta]>0];
    AppendTo[upper,Re[nu]>0&&0<Re[nu-eta]<1/4&&Re[eta]<0],{record,records}];
  If[etas==={}||!sourceFourierInitialDomainQ[And@@lower,scope]||
      !sourceFourierInitialDomainQ[And@@upper,scope],Return[None]];
  parameters=sourceConeContinuationParameters[analyticExpressionScalarSymbols[{lower,upper}],native,scope];
  If[!sourceDirichletOrbitParameterAnalyticQ[raw,parameters]||
      !sourceDirichletOrbitParameterAnalyticQ[rawAliases,parameters]||
      !FreeQ[{length,frequency,slopes,native["BoundaryWeights"]},Alternatives@@parameters]||
      !sourceConeNativeAliasesIndependentQ[{polynomials,length,frequency,slopes},parameters,native["RestoreRules"]]||
      !AllTrue[polynomials,sourceConeMeromorphicParametersQ[#,parameters,scope]&],Return[None]];
  geometry=Refine[length>0,native["Conditions"]];
  validity=FullSimplify[pair[[2]],native["Conditions"]&&Element[variables,Reals]&&cone&&length>0];
  If[!FreeQ[validity,Alternatives@@variables],Return[None]];
  <|"Expression"->Total[eulerMellinBarnesHomogeneousOrbit[2#]&/@etas],
    "Conditions"->geometry&&validity,"RestoreRules"->native["RestoreRules"],
    "EndpointConvergenceDomains"->{And@@DeleteDuplicates[lower],And@@DeleteDuplicates[upper]},
    "AnalyticContinuation"->{"LocalOriginalCausalBoundaryOfTheSupportedDirichletCone",
      "GaussianAbelSpectatorOnACommonMellinGerm",
      "TwoEndpointMellinContinuationBeforeParameterSpecialization"}|>
];

sourceCausalDirichletOrbitIntegral[integral_IRDeclaredIntegral,conditions_] := Block[{$Assumptions=True},Module[
  {variables=integral[[1]],poles,native,pair,scope,phases,y,others,candidates,polynomial,
   first,second,length,support,cone,proof,result,a,t,phi,clauses,freeScope,boundConditions,valid},
  If[Length[variables]=!=4||integral[[2]]=!=ConstantArray[{-Infinity,Infinity},4]||
      Lookup[integral[[4]],"Measure",None]=!="Lebesgue"||FreeQ[integral[[3]],_SrivastavaDaoust]||
      !FreeQ[integral[[3]],_IRDeclaredIntegral|_IROnShellDelta|_IRDelta|_DiracDelta|
        _Derivative|_IRPlusDistribution],Return[None]];
  poles=DeleteDuplicates@Cases[integral[[3]],pole:(_IRPropagatorDenominator|_IRScalarPropagatorDenominator|_IRTensor)/;
    !FreeQ[pole,IRPolePrescription[s_]/;s=!=0]:>pole,{0,Infinity}];
  If[poles==={},Return[None]];
  native=sourceCausalConeNative[integral[[3]],variables,poles,conditions,integral[[2]]];
  If[!AssociationQ[native],Return[native]];pair=analyticConditionalData[native["Expression"]];
  clauses=analyticConditionList[{native["Conditions"],pair[[2]]}];
  freeScope=And@@Select[clauses,FreeQ[#,Alternatives@@variables]&];
  boundConditions=And@@Select[clauses,!FreeQ[#,Alternatives@@variables]&];
  scope=freeScope&&Element[variables,Reals];
  phases=DeleteDuplicates@Cases[pair[[1]],Power[E,e_]/;!FreeQ[e,Alternatives@@variables]:>e,{0,Infinity}];
  If[Length[phases]=!=1,Return[None]];
  y=SelectFirst[variables,PolynomialQ[First[phases],#]&&Exponent[First[phases],#]===1&&
    Together[First[phases]-Coefficient[First[phases],#]#]===0&&
    FreeQ[Coefficient[First[phases],#],Alternatives@@variables]&,None];
  If[y===None||!FreeQ[native["Bases"],y],Return[None]];others=DeleteCases[variables,y];
  candidates=DeleteDuplicates@Flatten[Cases[pair[[1]],HeavisideTheta[args___]:>{args},{0,Infinity}]];
  support=analyticKernelSupport[pair[[1]],variables,scope];
  Do[
    {a,t,phi}=ordering;
    polynomial=Numerator[Together[candidate]];
    If[!PolynomialQ[polynomial,variables],Continue[]];
    first=Together[Coefficient[Coefficient[polynomial,t],phi]];second=Together[-Coefficient[polynomial,y,2]];
    If[second===0||Together[polynomial-first t phi+second y^2]=!=0||
        !FreeQ[{first,second},Alternatives@@variables],Continue[]];
    length=Together[first/second];If[!TrueQ[Refine[length>0,scope]],Continue[]];
    cone=t>0&&phi>0&&0<a<t&&length t phi>y^2;
    proof=With[{v=variables,s=freeScope,r=support,c=cone},Resolve[ForAll[v,Implies[s,Equivalent[r,c]]],Reals]];
    If[!TrueQ[FullSimplify[proof,freeScope]],Continue[]];
    valid=FullSimplify[boundConditions,scope&&cone];
    If[!TrueQ[valid],Continue[]];
    result=sourceDirichletOrbitForm[native,pair,variables,y,a,t,phi,length,cone,freeScope];
    If[result=!=None,Return[result,Module]],
    {ordering,Permutations[others]},{candidate,candidates}];
  None
]];
