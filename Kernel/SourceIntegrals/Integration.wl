(* Scalar integration starts with ordinary Wolfram expressions. All physical
   geometry, measures and prescriptions have been lowered at the task boundary. *)
ClearAll[sourceIntegrationPrepare,sourceIntegrationEvaluate,sourceIntegrationCompute,
  sourceIntegrationResultValue,sourceIntegrationCombine,sourceIntegrationScalarForm,
  sourceIntegrationRename,sourceIntegrationSkeletonBody,sourceIntegrationScalarRoots];

sourceIntegrationScalarRoots[integral_ScalarIntegral] := {integral};
sourceIntegrationScalarRoots[expression:(_Times|_Plus)] :=
  Flatten[sourceIntegrationScalarRoots/@(List@@expression),1];
sourceIntegrationScalarRoots[ConditionalExpression[expression_,_]] := sourceIntegrationScalarRoots[expression];
sourceIntegrationScalarRoots[HoldPattern[Piecewise[pieces_List,default_]]] :=
  Flatten[sourceIntegrationScalarRoots/@Append[First/@pieces,default],1];
sourceIntegrationScalarRoots[_] := {};

(* A scalar coordinate is already independent of the physical vector labels
   used to derive it. Bound renaming depends only on its mathematical scope. *)
sourceIntegrationSkeletonBody[_ScalarIntegral] := {};
sourceIntegrationRename[integral_ScalarIntegral,variables_List,conditions_:True] :=
  integralRenameDeclared[integral,variables];

(* One source chain: supported algebraic fibres, the admitted Fourier
   scale if present, and supported Euler closure. All representation work
   belongs to this chain; no smaller result is admitted on a failed closure. *)
sourceIntegrationScalarForm[expression_,variables_List,domains_List,conditions_] := Module[
  {peeled,chart,euler,coordinates,kernel,bounds,convergence,continuation={},scope},
  peeled=sourceEulerPeel[expression,variables,domains,conditions,variables];
  If[!AssociationQ[peeled],Return[peeled]];
  {kernel,coordinates,bounds}=Lookup[peeled,{"Expression","Coordinates","Domains"}];
  convergence=peeled["ConvergenceDomain"];
  If[coordinates=!={},
    scope=conditions&&convergence;
    If[sourceSeparableFourierShapeQ[kernel,coordinates,bounds],
      chart=sourceSeparableFourierForm[kernel,coordinates,bounds,scope];
      If[!AssociationQ[chart],Return[None]];
      kernel=chart["Expression"];coordinates={};bounds={},
      If[!FreeQ[kernel,Power[E,arg_]/;!FreeQ[arg,Alternatives@@coordinates]],
        chart=sourceFourierChart[kernel,coordinates,bounds,scope];
        If[!AssociationQ[chart],Return[None]];
        {kernel,coordinates,bounds}=Lookup[chart,{"Expression","Coordinates","Domains"}],
        chart=None]];
    If[AssociationQ[chart],
      convergence=convergence&&chart["ConvergenceDomain"];
      AppendTo[continuation,chart["AnalyticContinuation"]]]];
  If[coordinates=!={},
    euler=sourceEulerForm[kernel,coordinates,bounds,conditions&&convergence];
    If[!AssociationQ[euler],Return[euler]];
    kernel=euler["Expression"];convergence=convergence&&euler["ConvergenceDomain"]];
  If[!sourceFourierInitialDomainQ[convergence,conditions],Return[None]];
  AppendTo[continuation,"MeromorphicContinuationOfTheSupportedEulerMellinBarnesIntegrals"];
  <|"Expression"->kernel,"AnalyticContinuation"->DeleteDuplicates[continuation]|>
];


(* Finite linearity combines only identical ordered domains and conditions. *)
sourceIntegrationCombine[expression_Times,conditions_:True] :=
  Times@@(sourceIntegrationCombine[#,conditions]&/@(List@@expression));
sourceIntegrationCombine[expression_Plus,conditions_:True] := Module[
  {terms=List@@expression,variables,records,groups},
  variables=Table[executionSymbol["integralCoordinate"],
    Max[Prepend[Cases[expression,ScalarIntegral[v_List,_,_,_]:>Length[v],{0,Infinity}],0]]];
  records=Map[Function[term,Module[{factors,positions,integral,renamed},
    factors=If[Head[term]===Times,List@@term,{term}];
    positions=Flatten@Position[factors,i_ScalarIntegral/;FreeQ[i[[3]],_ScalarIntegral],{1}];
    If[Length[positions]=!=1,Return[<|"Term"->term|>,Module]];
    integral=factors[[First[positions]]];
    renamed=sourceIntegrationRename[integral,Take[variables,Length[integral[[1]]]],conditions];
    <|"Term"->term,"Key"->{Length[renamed[[1]]],renamed[[2]],renamed[[4]]},
      "Integrand"->renamed[[3]],"Factors"->Delete[factors,First[positions]]|>]],terms];
  groups=GatherBy[MapIndexed[Append[#1,"GroupKey"->If[KeyExistsQ[#1,"Key"],#1["Key"],First[#2]]]&,records],#["GroupKey"]&];
  Total[Map[Function[group,Module[{common,coefficients,key},
    If[Length[group]===1,Return[First[group]["Term"],Module]];
    key=First[group]["Key"];common=Fold[Intersection,Lookup[group,"Factors"]];
    coefficients=Times@@Fold[scalarRemoveFactorOnce,#["Factors"],common]&/@group;
    (Times@@common) ScalarIntegral[Take[variables,key[[1]]],key[[2]],
      Total[MapThread[Times,{coefficients,Lookup[group,"Integrand"]}]],key[[3]]]]],groups]]
];
sourceIntegrationCombine[expression_,_:True] := expression;

sourceIntegrationCompute[source_Association] := Module[
  {input=sourceSupportNormalize[source],expression,integrals,rules={},branches={},
   conditions,properties,initialDomain,chart,causalIntegral,native,kernel,scalar,valid,value,pair,remaining,roots,nativeConditions,nativeInitial},
  If[FailureQ[input],Return[input]];
  expression=input["Expression"];
  If[expression===0,Return[<|"Expression"->0,"BranchConventions"->{}|>]];
  integrals=DeleteDuplicates@Cases[expression,
    i_ScalarIntegral/;FreeQ[i[[3]],_ScalarIntegral]:>i,{0,Infinity}];
  conditions=Lookup[input,"Assumptions",True]&&
    And@@Lookup[Lookup[input,"AnalyticContext",<||>],"Conditions",{}];
  roots=sourceIntegrationScalarRoots[expression];
  Do[
    properties=integral[[4]];
    If[!MatchQ[integral[[1]],{__Symbol}],Continue[]];
    initialDomain=conditions&&And@@Lookup[properties,"ConvergenceConditions",{}];
    chart=sourceScalarShellIntegral[integral,initialDomain];
    If[chart===None,chart=sourceScalarDeltaZeroIntegral[integral,initialDomain]];
    If[FailureQ[chart],Return[chart,Module]];
    If[AssociationQ[chart],AppendTo[rules,Verbatim[integral]->chart["Expression"]];
      AppendTo[branches,chart["AnalyticContinuation"]];Continue[]];
    If[!FreeQ[integral[[3]],_BoundaryValuePower],
      causalIntegral=sourceSupportFullSpaceIntegral[integral,initialDomain];chart=None;
      Do[chart=method[causalIntegral,initialDomain];If[chart=!=None,Break[]],
        {method,Join[If[AnyTrue[roots,SameQ[#,integral]&],
          {sourceCausalConvolutionIntegral,sourceCausalHomogeneousConeIntegral,
           sourceCausalQuadraticConeIntegral,sourceCausalSeparatedIntegral},{}],
          {sourceEndpointBoundaryIntegral,sourceCausalEulerIntegral}]}];
      If[FailureQ[chart],Return[chart,Module]];
      If[!AssociationQ[chart],Continue[]];
      value=integralRenameBound[ConditionalExpression[chart["Expression"],
        Lookup[chart,"Conditions",True]],Lookup[chart,"RestoreRules",{}]];
      (* Reduce returned restrictions only with the original input assumptions. *)
      pair=analyticConditionalData[value];
      value=ConditionalExpression[pair[[1]],Refine[pair[[2]],conditions]];
      AppendTo[rules,Verbatim[integral]->value];AppendTo[branches,chart["AnalyticContinuation"]];Continue[]];
    native=scalarIntegralData[integral[[3]],integral[[1]],{conditions,initialDomain},integral[[2]]];
    scalar=native["Expression"];{nativeConditions,nativeInitial}=native["Conditions"];
    kernel=analyticIntegralKernel[scalar,integral[[1]],native["Domains"],nativeConditions];
    If[FailureQ[kernel],Return[kernel,Module]];
    If[kernel===None,Continue[]];{scalar,valid}=kernel;
    If[TrueQ[FullSimplify[Not[nativeInitial]]],Continue[]];
    chart=sourceIntegrationScalarForm[scalar,integral[[1]],native["Domains"],nativeInitial&&valid];
    If[FailureQ[chart],Return[chart,Module]];If[!AssociationQ[chart],Continue[]];
    value=chart["Expression"];
    If[!FreeQ[value,_Inactive|_Integrate|_Sum|_SeriesData|_MellinTransform|
      _MellinConvolve|_InverseMellinTransform],Continue[]];
    If[FreeQ[value,_ScalarIntegral]&&KeyExistsQ[chart,"AnalyticContinuation"],
      pair=analyticConditionalData[value];value=ConditionalExpression[pair[[1]],Refine[pair[[2]],nativeInitial]];
      AppendTo[branches,chart["AnalyticContinuation"]]];
    value=integralRenameBound[ConditionalExpression[value,valid],native["RestoreRules"]];
    If[integralSameBoundQ[integral,value],Continue[]];AppendTo[rules,Verbatim[integral]->value],{integral,integrals}];
  If[rules==={},Return[None]];
  expression=expression/.rules;
  If[FreeQ[expression,_ScalarIntegral]&&
      Lookup[Lookup[input,"Integration",<||>],"Variables",{}]==={}&&Lookup[input,"Constraints",{}]==={},
    Return[<|"Expression"->expression,"BranchConventions"->DeleteDuplicates[branches]|>]];
  remaining=Append[input,"Expression"->expression];
  <|"Remainder"->remaining,"BranchConventions"->DeleteDuplicates[branches]|>
];

sourceIntegrationResultValue[prepared_Association] := If[KeyExistsQ[prepared,"Expression"],
  IntegralReductionValue[prepared["Expression"],<|"BranchConventions"->prepared["BranchConventions"]|>],
  IntegralReductionRemainder[prepared["Remainder"],<|"BranchConventions"->prepared["BranchConventions"]|>]];
