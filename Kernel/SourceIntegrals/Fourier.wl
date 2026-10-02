(* A homogeneous Fourier coordinate is an exact scale integral of the
   outer source integral. If phi=sigma rho and x_j=rho^w_j y_j, the Jacobian is
   rho^(Sum w_j). The whole kernel, including support and causal branches,
   must have a definite weighted degree h, and the frequency degree zero.
   Abel continuation of the radial integral gives
       Gamma[a] (-I sigma c)^(-a), a=h+1+Sum_{j != phi} w_j.
   The two signs retain their own kernel and special-function boundary.
   Only scale-invariant domains enter this chart. *)
ClearAll[sourceFourierSupportReduce,sourceFourierChart,sourceFourierLinearSupport,
  sourceFourierFrequencySupport];

(* Affine support inequalities suffice for energy signs and frequency
   bounds. Dropping nonlinear inequalities enlarges the proof domain, so a
   consequence proved here also holds on the full Gram support. It avoids
   eliminating an unrelated high-degree Gram polynomial to prove a sign. *)
sourceFourierLinearSupport[expression_,variables_List,assumptions_] := Module[
  {arguments,linear},
  arguments=Flatten[List@@#&/@Select[
    If[Head[expression]===Times,List@@expression,{expression}],Head[#]===HeavisideTheta&]];
  linear=Select[arguments,PolynomialQ[#,variables]&&
    AllTrue[CoefficientRules[#,variables],Total[First[#]]<=1&]&];
  analyticKernelSupport[Times@@(HeavisideTheta/@linear),variables,assumptions]
];

(* Frequency bounds need only a necessary projection of the support.
   For A phi^2+B with A<=0, positivity implies B>0. This exact quadratic
   implication removes a coordinate irrelevant to the frequency proof;
   the original Gram theta remains in the actual integration kernel. *)
sourceFourierFrequencySupport[expression_,phi_,variables_List,conditions_] := Module[
  {arguments,scope,projected,coefficient},
  arguments=Flatten[List@@#&/@Select[
    If[Head[expression]===Times,List@@expression,{expression}],Head[#]===HeavisideTheta&]];
  scope=conditions&&Element[variables,Reals]&&
    sourceFourierLinearSupport[expression,variables,conditions];
  projected=Map[Function[argument,
    If[PolynomialQ[argument,phi]&&Exponent[argument,phi]===2&&
        Together[Coefficient[argument,phi]]===0,
      coefficient=Together[Coefficient[argument,phi,2]];
      If[TrueQ[Refine[coefficient<=0,scope]],Factor[argument/.phi->0],argument],
      argument]],arguments];
  analyticKernelSupport[Times@@(HeavisideTheta/@projected),variables,conditions]
];

(* Delete a theta only when the OTHER factors of the same product imply it.
   Each deletion changes the product used for the next proof. Supports in
   different summands are never assumed simultaneously. *)
sourceFourierSupportReduce[expression_,variables_List,assumptions_] := Module[
  {factors,used=False,guard,pieces},
  Switch[Head[expression],
    Times,
      factors=List@@expression;
      Do[If[Head[factors[[j]]]===HeavisideTheta &&
          TrueQ[Refine[And@@(#>0&/@List@@factors[[j]]),
            assumptions&&sourceFourierLinearSupport[
              Times@@Delete[factors,j],variables,assumptions]]],factors[[j]]=1],
        {j,Length[factors]}];
      Do[If[MemberQ[{Times,Plus,Piecewise},Head[factors[[j]]]],
        factors[[j]]=sourceFourierSupportReduce[factors[[j]],variables,
          assumptions&&sourceFourierLinearSupport[Times@@Delete[factors,j],variables,assumptions]]],
        {j,Length[factors]}];Times@@factors,
    Plus,Total[sourceFourierSupportReduce[#,variables,assumptions]&/@List@@expression],
    Piecewise,
      pieces=Table[guard=Not[used]&&piece[[2]];used=used||piece[[2]];
        {sourceFourierSupportReduce[piece[[1]],variables,assumptions&&guard],piece[[2]]},
        {piece,expression[[1]]}];
      Piecewise[pieces,sourceFourierSupportReduce[
        If[Length[expression]===2,expression[[2]],0],variables,assumptions&&Not[used]]],
    _,expression]
];

sourceFourierChart[expression_,variables_List,domains_List,assumptions_] := Module[
  {pair=analyticConditionalData[expression],body,conditions,phases,phase,phi,c,
   weights,equations={},degree,conditionDegree,h,solution,free,a,position,
   scope,rest,branches,sign,margin=Unique["fourierFrequencyMargin$",{Temporary}],
   separation,value,supportScope,relevant,proofConditions,
   tag=Unique["fourierForm$",{Temporary}]},
  WithCleanup[
  If[Length[variables]=!=Length[domains] || variables==={} ||
      !FreeQ[domains,Alternatives@@variables],Return[None]];
  body=Factor[pair[[1]]];
  conditions=analyticDomainCondition[assumptions&&pair[[2]]&&Element[variables,Reals]];
  If[conditions===False,Return[None]];
  body=sourceFourierSupportReduce[body,variables,conditions];
  phases=DeleteDuplicates@Cases[body,Power[E,arg_] /;
    !FreeQ[arg,Alternatives@@variables]:>arg,{0,Infinity}];
  If[Length[phases]=!=1,Return[None]];phase=First[phases];
  body=Factor[body];
  If[!MemberQ[If[Head[body]===Times,List@@body,{body}],Power[E,phase]],Return[None]];
  phi=SelectFirst[Pick[variables,Map[#==={-Infinity,Infinity}&,domains]],
    PolynomialQ[phase,#] && Exponent[phase,#]===1 && Together[phase/.#->0]===0&,None];
  If[phi===None,Return[None]];
  position=First@FirstPosition[variables,phi];
  c=Together[Coefficient[phase,phi]/I];
  supportScope=sourceFourierFrequencySupport[body,phi,variables,conditions];
  relevant=analyticExpressionScalarSymbols[{c,domains,supportScope,variables}];
  proofConditions=And@@Select[analyticConditionList[conditions],
    analyticExpressionScalarSymbols[#]==={}||
      !DisjointQ[analyticExpressionScalarSymbols[#],relevant]&];
  scope=proofConditions&&And@@MapThread[integralIntervalScope,{variables,domains}]&&supportScope;
  If[!TrueQ[Refine[Element[c,Reals]&&c!=0,scope]],Return[None]];
  (* Nonzero frequency only on the OPEN domain is insufficient: the common
     Abel limit can carry a contact term from a remaining endpoint c=0.
     A positive uniform frequency margin excludes that mathematical shape. *)
  separation=With[{v=variables,t=margin,s=scope,f=c^2},
    Block[{$Assumptions=True},Resolve[Exists[t,t>0&&ForAll[v,Implies[s,f>=t]]],Reals]]];
  If[!TrueQ[FullSimplify[separation,Assumptions->assumptions]],Return[None]];
  body=body/Power[E,phase];
  weights=Table[Unique["fourierWeight$",{Temporary}],Length[variables]];
  conditionDegree[condition_] := Switch[Head[condition],
    And|Or,Scan[conditionDegree,List@@condition],
    Element,Null,
    Less|LessEqual|Greater|GreaterEqual|Equal|Unequal,
      Scan[degree,Subtract@@#&/@Partition[List@@condition,2,1]],
    Not,conditionDegree[First[condition]],
    Implies,Scan[conditionDegree,List@@condition],
    _,If[!FreeQ[condition,Alternatives@@variables],Throw[None,tag]]];
  degree[e_] := Module[{parts,ds,head=Head[e],baseDegree},
    If[FreeQ[e,Alternatives@@variables],Return[0]];
    If[MemberQ[variables,e],Return[weights[[First@FirstPosition[variables,e]]]]];
    parts=List@@e;
    Switch[head,
      Plus,ds=degree/@parts;equations=Join[equations,Thread[Rest[ds]==First[ds]]];First[ds],
      Times,Total[degree/@parts],
      Power,If[!FreeQ[Last[e],Alternatives@@variables],Throw[None,tag]];
        baseDegree=degree[First[e]];
        If[!TrueQ[Refine[Element[Last[e],Integers],conditions]],
          AppendTo[equations,Refine[Im[baseDegree],conditions&&Element[weights,Reals]]==0]];
        Last[e] baseDegree,
      Abs,Refine[Re[degree[First[e]]],conditions&&Element[weights,Reals]],
      Sign,baseDegree=degree[First[e]];
        AppendTo[equations,Refine[Im[baseDegree],conditions&&Element[weights,Reals]]==0];0,
      HeavisideTheta,Scan[degree,parts];0,
      ConditionalExpression,conditionDegree[e[[2]]];degree[e[[1]]],
      Piecewise,Scan[conditionDegree,Last/@First[e]];
        ds=degree/@DeleteCases[Join[First/@First[e],If[Length[e]===2,{Last[e]},{}]],0];
        If[ds==={},0,equations=Join[equations,Thread[Rest[ds]==First[ds]]];First[ds]],
      EFTrix`SrivastavaDaoust,
        If[!FreeQ[Take[e,2],Alternatives@@variables],Throw[None,tag]];
        equations=Join[equations,Thread[(degree/@e[[3]])==0]];
        Scan[degree,Cases[e[[4]],Sign[arg_]:>arg,Infinity]];0,
      EFTrix`GammaNormalizedMeijerG,
        If[!FreeQ[e[[{1,2,4}]],Alternatives@@variables],Throw[None,tag]];
        AppendTo[equations,degree[e[[3]]]==0];degree[e[[5]]];0,
      Hypergeometric2F1|Hypergeometric2F1Regularized|HypergeometricPFQ|MeijerG,
        If[!FreeQ[Most[parts],Alternatives@@variables],Throw[None,tag]];
        AppendTo[equations,degree[Last[parts]]==0];0,
      _,Throw[None,tag]]];
  Catch[
    h=degree[body];conditionDegree[pair[[2]]];AppendTo[equations,degree[c]==0];
    Do[If[!MemberQ[{{0,Infinity},{-Infinity,Infinity}},domains[[j]]],
      AppendTo[equations,weights[[j]]==0]],{j,Length[variables]}];
    AppendTo[equations,weights[[position]]==1];
    solution=Quiet[Solve[DeleteCases[equations,True],weights],Solve::svars];
    If[solution==={},Throw[None,tag]];solution=First[solution];
    free=Complement[weights,First/@solution];
    solution=Join[solution/.Thread[free->0],Thread[free->0]];
    If[!AllTrue[weights/.solution,IntegerQ],Throw[None,tag]];
    a=Together[(h+1+Total[Delete[weights,position]])/.solution];
    (* A fixed degree outside the initial Mellin strip does not determine a
       continuation family or its contact terms. Keep the original parameter
       dependence until continuation, including its causal branch phases. *)
    If[NumberQ[a] && !TrueQ[Re[a]>0],Throw[None,tag]];
    rest=Delete[variables,position];
    branches=Table[ConditionalExpression[
      (-I sign (c/.phi->sign))^-a (body/.phi->sign),pair[[2]]/.phi->sign],
      {sign,{-1,1}}];
    value=Gamma[a] Total[branches];
    <|"Expression"->value,"Coordinates"->rest,
      "Domains"->Delete[domains,position],"Conditions"->assumptions,
      "ConvergenceDomain"->Re[a]>0,
      "AnalyticContinuation"->"MeromorphicContinuationOfTheAbelHomogeneousFourierScale",
      "Weights"->Thread[variables->(weights/.solution)],"Power"->a|>,tag],
  Clear[degree,conditionDegree]]
];
