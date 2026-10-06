(* Exact support normalization of native scalar densities. Domains and
   causal boundary values are mathematical input; no model is consulted. *)
ClearAll[sourceSupportFactors,sourceSupportConditions,sourceSupportIntervals,
  sourceSupportDeclared,sourceSupportExpression,sourceSupportNormalize,
  sourceSupportFullSpaceIntegral,sourceSupportIntervalArguments];
sourceSupportFactors[theta_HeavisideTheta] := {1,{theta}};
sourceSupportFactors[expression_Times] := Module[{parts=sourceSupportFactors/@(List@@expression)},
  {Times@@(First/@parts),DeleteDuplicates@Flatten[Last/@parts,1]}];
sourceSupportFactors[expression_Plus] := Module[{parts=sourceSupportFactors/@(List@@expression),common},
  common=Intersection@@(Last/@parts);
  {Total[(Times@@Prepend[Complement[Last[#],common],First[#]])&/@parts],common}];
sourceSupportFactors[ConditionalExpression[body_,condition_]] := With[{part=sourceSupportFactors[body]},
  {ConditionalExpression[First[part],condition],Last[part]}];
sourceSupportFactors[expression_] := {expression,{}};
sourceSupportConditions[ConditionalExpression[body_,condition_]] :=
  Union[analyticConditionList[condition],sourceSupportConditions[body]];
sourceSupportConditions[expression_Times] := Union@@(sourceSupportConditions/@(List@@expression));
sourceSupportConditions[expression_Plus] := Intersection@@(sourceSupportConditions/@(List@@expression));
sourceSupportConditions[_] := {};

(* Consume a single cylindrical cell without manufacturing sign branches.
   A concave quadratic supplies its interval AND its nonempty-height guard.
   Subsequent passes consume that guard in the earlier coordinates. *)
sourceSupportIntervals[support_List,variables_List,initialDomains_List,conditions_] :=
 Block[{$Assumptions=True},Module[
  {arguments=support,domains=initialDomains,previous,scope,independent,coordinate,
   candidates,intervals,interval,guard,extra,curvature,center,height,argument,changed=True,endpoints},
  While[changed,
    previous={arguments,domains};
    scope=conditions&&Element[variables,Reals]&&And@@MapThread[
      If[FreeQ[#2,Alternatives@@variables],integralIntervalScope[#1,#2],True]&,
      {variables,domains}];
    arguments=DeleteCases[sourceEulerSupportArguments[arguments,variables,scope],1];
    Do[
      coordinate=variables[[position]];
      independent=Select[arguments,FreeQ[#,coordinate]&];
      scope=conditions&&Element[variables,Reals]&&And@@Thread[independent>0]&&
        And@@Select[MapThread[integralIntervalScope,{variables,domains}],FreeQ[#,coordinate]&];
      candidates=Select[arguments,!FreeQ[#,coordinate]&&
        FreeQ[#,Alternatives@@Drop[variables,position]]&];
      (* Extract the finite quadratic fibre even when its density contains
         Fourier phases, special functions, or an expanded integer power. *)
      If[domains[[position]]==={-Infinity,Infinity},
        Do[
          If[!PolynomialQ[argument,coordinate]||Exponent[argument,coordinate]=!=2,Continue[]];
          curvature=Factor[-Coefficient[argument,coordinate,2]];
          If[!TrueQ[Refine[Element[CoefficientList[argument,coordinate],Reals]&&curvature>0,scope]],Continue[]];
          center=Factor[Coefficient[argument,coordinate]/(2 curvature)];
          height=Factor[argument/.coordinate->center];
          domains[[position]]=Refine[center+{-1,1}Sqrt[height/curvature],scope];
          arguments=Append[DeleteCases[arguments,argument],height];
          Break[],{argument,candidates}]];
      independent=Select[arguments,FreeQ[#,coordinate]&];
      scope=conditions&&Element[variables,Reals]&&And@@Thread[independent>0]&&
        And@@Select[MapThread[integralIntervalScope,{variables,domains}],FreeQ[#,coordinate]&];
      candidates=Select[arguments,!FreeQ[#,coordinate]&&
        FreeQ[#,Alternatives@@Drop[variables,position]]&&
        PolynomialQ[#,coordinate]&&Exponent[#,coordinate]<=1&];
      If[candidates==={},Continue[]];
      intervals=integralAffineIntervals[candidates,coordinate,domains[[position]],scope];
      If[!ListQ[intervals]||Length[intervals]=!=1,Continue[]];
      interval=First[intervals];guard=integralStrictSupport[interval["Condition"]];
      If[!FreeQ[guard,None]||!FreeQ[guard,Alternatives@@Drop[variables,position-1]],Continue[]];
      extra=Cases[guard,HeavisideTheta[a_]:>a,{0,Infinity}];
      domains[[position]]=interval["Domain"];
      arguments=Join[Complement[arguments,candidates],extra],
      {position,Reverse@Range[Length[variables]]}];
    changed=previous=!={arguments,domains}];
  (* A real cylindrical chart requires each new interval to exist on its
     earlier intervals. A residual height theta inside the density cannot
     justify complex endpoints outside that height's support. *)
  scope=conditions;
  Do[
    If[domains[[i]]=!=initialDomains[[i]],
      endpoints=DeleteCases[domains[[i]],Infinity|-Infinity];
      If[!TrueQ[Refine[Element[endpoints,Reals]&&First[domains[[i]]]<Last[domains[[i]]],scope]],
        Return[None,Module]]];
    scope=scope&&integralIntervalScope[variables[[i]],domains[[i]]],{i,Length[variables]}];
  <|"Arguments"->arguments,"Domains"->domains|>
 ]];

sourceSupportDeclared[integral_ScalarIntegral,conditions_] := Module[
  {variables=integral[[1]],properties=integral[[4]],parts,common,chart,body},
  If[!FreeQ[integral[[3]],_ScalarIntegral|_DiracDelta|_Derivative],Return[integral]];
  parts=sourceSupportFactors[integral[[3]]];If[Last[parts]==={},Return[integral]];
  common=Select[sourceSupportConditions[First[parts]],FreeQ[#,Alternatives@@variables]&];
  chart=sourceSupportIntervals[First/@Last[parts],variables,integral[[2]],conditions&&And@@common];
  If[chart===None,Return[integral]];
  body=First[parts] Times@@(HeavisideTheta/@chart["Arguments"]);
  ScalarIntegral[variables,chart["Domains"],body,properties]
];
sourceSupportExpression[expression:(_Times|_Plus),conditions_] :=
  Map[sourceSupportExpression[#,conditions]&,expression];
sourceSupportExpression[ConditionalExpression[body_,condition_],conditions_] :=
  ConditionalExpression[sourceSupportExpression[body,conditions],condition];
sourceSupportExpression[integral_ScalarIntegral,conditions_] := sourceSupportDeclared[integral,conditions];
sourceSupportExpression[expression_,_] := expression;
sourceSupportNormalize[input_Association] := With[{conditions=Lookup[input,"Assumptions",True]},
  Append[input,"Expression"->sourceIntegrationCombine[
    sourceSupportExpression[input["Expression"],conditions],conditions]]];

sourceSupportIntervalArguments[coordinate_,{lower_,upper_}] := Module[{center,radius},
  If[FreeQ[{lower,upper},Infinity|-Infinity],
    center=Factor[(upper+lower)/2];radius=Factor[(upper-lower)/2];
    If[!FreeQ[radius,Power[_,1/2]],Return[{Factor[radius^2]-(coordinate-center)^2}]]];
  Join[If[lower===-Infinity,{},{coordinate-lower}],If[upper===Infinity,{},{upper-coordinate}]]
];
sourceSupportFullSpaceIntegral[integral_ScalarIntegral,conditions_] := Module[
  {arguments={},scope,common,domains,domain,ordering,irrelevant,proofScope,
   orientation=1,native,variables=integral[[1]]},
  If[integral[[2]]===ConstantArray[{-Infinity,Infinity},Length[integral[[1]]]],Return[integral]];
  common=Select[sourceSupportConditions[integral[[3]]],FreeQ[#,Alternatives@@variables]&];
  (* A cylindrical interval need only be real and ordered where its density
     has support. Use that support, never coordinate-dependent validity
     conditions, when proving the conversion of every original bound. *)
  native=scalarIntegralData[analyticKernelSupport[
      First[analyticConditionalData[integral[[3]]]],variables,conditions&&And@@common],
    variables,conditions&&And@@common,integral[[2]]];
  If[!AssociationQ[native],Return[integral]];
  scope=native["Conditions"]&&native["Expression"];domains=native["Domains"];
  Do[
    domain=domains[[i]];
    ordering=Refine[{First[domain]<Last[domain],First[domain]>Last[domain]},scope];
    If[!MemberQ[ordering,True],
      (* Earlier nonlinear fibres can obstruct a simple later-bound proof.
         Proving it from the clauses independent of the other coordinates
         is sufficient on the original, stronger domain. *)
      irrelevant=Complement[variables,analyticExpressionScalarSymbols[domain]];
      proofScope=And@@Select[analyticConditionList[scope],
        FreeQ[#,Alternatives@@irrelevant]&];
      ordering=Refine[{First[domain]<Last[domain],First[domain]>Last[domain]},proofScope]];
    Which[
      TrueQ[First[ordering]],Null,
      TrueQ[Last[ordering]],domain=Reverse[domain];orientation=-orientation,
      True,Return[integral,Module]];
    arguments=Join[arguments,sourceSupportIntervalArguments[variables[[i]],domain]];
    scope=scope&&integralIntervalScope[variables[[i]],domain],{i,Length[variables]}];
  ScalarIntegral[integral[[1]],ConstantArray[{-Infinity,Infinity},Length[integral[[1]]]],
    Apply[Times,Join[{orientation,integral[[3]]},
      HeavisideTheta[integralRenameBound[#,native["RestoreRules"]]]&/@arguments]],integral[[4]]]
];
