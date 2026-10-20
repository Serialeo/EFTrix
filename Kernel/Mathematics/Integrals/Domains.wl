(* Real intervals, analytic conditions and conversion of explicit supports to integral domains. *)

(* Real intervals and affine domain cells *)
(* Real interval scopes, affine support cells and conditional expressions.
   These are exact mathematical representations used by master assembly. *)
ClearAll[integralIntervalScope,integralStrictSupport,integralAffineInterval,analyticConditionalData];

integralIntervalScope[variable_,{lower_,upper_}] := Module[{inside},
  inside[lo_,hi_] := And[
    Which[lo===-Infinity,True,lo===Infinity,False,True,lo<variable],
    Which[hi===Infinity,True,hi===-Infinity,False,True,variable<hi]];
  Element[variable,Reals]&&(inside[lower,upper]||inside[upper,lower])
];

integralStrictSupport[True] := 1;
integralStrictSupport[False] := 0;
integralStrictSupport[condition_And] := Times@@(integralStrictSupport/@(List@@condition));
integralStrictSupport[condition:(_Less|_Greater)] :=
  Times@@(HeavisideTheta[If[Head[condition]===Less,Last[#]-First[#],First[#]-Last[#]]]&/@
    Partition[List@@condition,2,1]);
integralStrictSupport[condition_Inequality] := Module[{parts=List@@condition},
  If[!AllTrue[parts[[2;; ;;2]],MemberQ[{Less,Greater},#]&],Return[None]];
  Times@@Table[HeavisideTheta[If[parts[[i+1]]===Less,parts[[i+2]]-parts[[i]],
    parts[[i]]-parts[[i+2]]]],{i,1,Length[parts]-2,2}]
];
integralStrictSupport[_] := None;

(* The single interval cell of the affine supports in the variable on the
   domain, <|"Domain" -> {lower, upper}, "Condition" -> ..|>, or None when
   there is none or more than one; enumeration stops at a second cell. *)
integralAffineInterval[arguments_List,variable_Symbol,domain_List,conditions_] := Module[
  {branches={{ {First[domain]}, {Last[domain]}, True}},next,c0,c1,sectors,lo,hi,
   guard,lower,upper,pieces={},ordering,face,weak},
  If[!AllTrue[arguments,PolynomialQ[#,variable]&&Exponent[#,variable]<=1&],Return[None]];
  Do[
    c0=Coefficient[argument,variable,0];c1=Coefficient[argument,variable,1];
    If[!TrueQ[Refine[Element[{c0,c1},Reals],conditions]],Return[None,Module]];
    sectors=Which[TrueQ[Refine[c1>0,conditions]],{1},TrueQ[Refine[c1<0,conditions]],{-1},
      c1===0 || TrueQ[Refine[c1==0,conditions]],{0},True,{1,-1,0}];
    next={};
    Do[
      {lo,hi,guard}=branch;
      Switch[sector,1,guard=guard&&c1>0;lo=Append[lo,-c0/c1],
        -1,guard=guard&&c1<0;hi=Append[hi,-c0/c1],0,guard=guard&&c1==0&&c0>0];
      guard=Refine[guard,conditions];
      If[guard=!=False,AppendTo[next,{lo,hi,guard}]],{branch,branches},{sector,sectors}];
    branches=next,{argument,arguments}];
  Do[
    {lo,hi,guard}=branch;lo=DeleteDuplicates[lo];hi=DeleteDuplicates[hi];
    If[Length[lo]>1,lo=DeleteCases[lo,-Infinity]];
    If[Length[hi]>1,hi=DeleteCases[hi,Infinity]];
    Do[
      lower=lo[[i]];upper=hi[[j]];
      ordering=And@@Join[Table[If[k>i,lower>lo[[k]],lower>=lo[[k]]],{k,Length[lo]}],
        Table[If[k>j,upper<hi[[k]],upper<=hi[[k]]],{k,Length[hi]}]];
      ordering=Refine[guard&&ordering&&lower<upper,conditions];
      If[ordering=!=False,
        (* each weak clause is either strict or an equality *)
        weak=Select[If[Head[ordering]===And,List@@ordering,{ordering}],MatchQ[#,_LessEqual|_GreaterEqual]&];
        Do[face=Refine[ordering/.MapThread[#1->If[#2,Apply[If[Head[#1]===LessEqual,Less,Greater],List@@#1],
              Apply[Equal,List@@#1]]&,{weak,choice}],conditions];
          If[face=!=False,AppendTo[pieces,<|"Domain"->{lower,upper},"Condition"->face|>];
            If[Length[pieces]>1,Return[None,Module]]],
          {choice,Tuples[{True,False},Length[weak]]}]],
      {i,Length[lo]},{j,Length[hi]}],{branch,branches}];
  If[pieces==={},None,First[pieces]]
];

analyticConditionalData[expression_] := Module[{parts,used=False,guard,pieces,rest,head=Head[expression]},
  If[FreeQ[expression,_ConditionalExpression],Return[{expression,True}]];
  If[head===ConditionalExpression,
    parts=analyticConditionalData[expression[[1]]];Return[{parts[[1]],parts[[2]]&&expression[[2]]}]];
  If[head===Piecewise,
    pieces=Table[guard=Not[used]&&piece[[2]];used=used||piece[[2]];
      parts=analyticConditionalData[piece[[1]]];{parts[[1]],piece[[2]],Implies[guard,parts[[2]]]},
      {piece,expression[[1]]}];
    rest=analyticConditionalData[If[Length[expression]===2,expression[[2]],0]];
    Return[{Piecewise[Take[#,2]&/@pieces,rest[[1]]],
      And@@Append[pieces[[All,3]],Implies[Not[used],rest[[2]]]]}]];
  If[MemberQ[{EFTrix`ScalarIntegral,Function,Inactive,Integrate,Sum,Product,Limit,
      Inactive[Integrate],Inactive[Sum],Inactive[Product],Inactive[Limit]},head],Return[{expression,True}]];
  If[AtomQ[expression],Return[{expression,True}]];
  parts=analyticConditionalData/@(List@@expression);
  {head@@(First/@parts),And@@(Last/@parts)}
];

(* Analytic condition domains *)
(* Conditions belong to mathematical values, not to execution history.
   Combining partial expressions intersects their actual domains; Piecewise
   keeps the first applicable branch. Binders are not traversed here: their
   integrands are checked at the operation consuming that integral. *)
ClearAll[analyticConditionList,analyticDomainCondition];

analyticConditionList[conditions_] := DeleteCases[DeleteDuplicates@FixedPoint[
  Flatten[Replace[#,value_And:>List@@value,{1}],1]&,
  If[ListQ[conditions],conditions,{conditions}]],True];
(* Each clause is expanded on its own and the clauses are ordered; their
   conjunction is never distributed into one disjunctive normal form. *)
analyticDomainCondition[conditions_] := Block[{$Assumptions=True},
  Simplify[And@@Sort[LogicalExpand/@analyticConditionList[conditions]]]];


(* Support normalization *)
(* Exact support normalization of native scalar densities. Domains and
   causal boundary values are mathematical input; no model is consulted. *)
ClearAll[integralRealSign,integralFactoredSupports,integralThetaFactors,integralConditionClauses,
  integralSupportCells,integralSupportDeclared,integralSupportExpression,integralSupportNormalize];

(* Order comparisons are meaningful only for real factors. Complex phase
   factors keep their principal power throughout the change of coordinate. *)
integralRealSign[expression_,conditions_] := If[
  TrueQ[Refine[Element[expression,Reals],conditions]],
  Which[TrueQ[Refine[expression>0,conditions]],1,
    TrueQ[Refine[expression<0,conditions]],-1,True,0],0];

(* For real rational supports, n/d>0 is AE equivalent to n d>0.
   This exposes the polynomial signs without assuming the denominator's
   sign. Ordinary zero sets carry no cut/contact distributions here. *)
integralFactoredSupports[arguments_List,variables_List,conditions_] := Module[
  {polynomial,denominator,coefficients,numeratorCoefficients,denominatorCoefficients,result,
   factors,scope,argument},
  result=Map[Function[argument,
    polynomial=Numerator[Together[argument]];denominator=Denominator[Together[argument]];
    If[PolynomialQ[polynomial,variables]&&PolynomialQ[denominator,variables],
      numeratorCoefficients=Last/@CoefficientRules[polynomial,variables];
      denominatorCoefficients=Last/@CoefficientRules[denominator,variables];
      coefficients=Join[numeratorCoefficients,denominatorCoefficients];
      If[TrueQ[Refine[Element[coefficients,Reals]&&
          Or@@(#!=0&/@numeratorCoefficients)&&Or@@(#!=0&/@denominatorCoefficients),conditions]],
        Factor[polynomial denominator],argument],argument]],arguments];
  result=DeleteDuplicates[result];
  (* Keep actual affine supports as coordinate bounds even when a nonlinear
     support implies them. They prove signs needed to factor that nonlinear
     support; deleting them first can hide an otherwise affine fibre. *)
  Do[
    argument=result[[i]];
    If[PolynomialQ[argument,variables]&&
        AllTrue[CoefficientRules[argument,variables],Total[First[#]]<=1&],Continue[]];
    scope=conditions&&Element[variables,Reals]&&And@@Thread[Delete[result,i]>0];
    factors=If[Head[Factor[argument]]===Times,List@@Factor[argument],{Factor[argument]}];
    result[[i]]=Times@@(Switch[integralRealSign[#,scope],1,1,-1,-1,_,#]&/@factors),
    {i,Length[result]}];
  result
];

integralThetaFactors[theta_HeavisideTheta] := {1,{theta}};
integralThetaFactors[expression_Times] := Module[{parts=integralThetaFactors/@(List@@expression)},
  {Times@@(First/@parts),DeleteDuplicates@Flatten[Last/@parts,1]}];
integralThetaFactors[expression_Plus] := Module[{parts=integralThetaFactors/@(List@@expression),common},
  common=Intersection@@(Last/@parts);
  {Total[(Times@@Prepend[Complement[Last[#],common],First[#]])&/@parts],common}];
integralThetaFactors[ConditionalExpression[body_,condition_]] := With[{part=integralThetaFactors[body]},
  {ConditionalExpression[First[part],condition],Last[part]}];
integralThetaFactors[expression_] := {expression,{}};
integralConditionClauses[ConditionalExpression[body_,condition_]] :=
  Union[analyticConditionList[condition],integralConditionClauses[body]];
integralConditionClauses[expression_Times] := Union@@(integralConditionClauses/@(List@@expression));
integralConditionClauses[expression_Plus] := Intersection@@(integralConditionClauses/@(List@@expression));
integralConditionClauses[_] := {};

(* Consume a single cylindrical cell without manufacturing sign branches.
   A concave quadratic supplies its interval AND its nonempty-height guard.
   Subsequent passes consume that guard in the earlier coordinates. *)
integralSupportCells[support_List,variables_List,initialDomains_List,conditions_] :=
 Block[{$Assumptions=True},Module[
  {arguments=support,domains=initialDomains,previous,scope,independent,coordinate,
   candidates,interval,guard,extra,curvature,center,height,changed=True,endpoints},
  While[changed,
    previous={arguments,domains};
    scope=conditions&&Element[variables,Reals]&&And@@MapThread[
      If[FreeQ[#2,Alternatives@@variables],integralIntervalScope[#1,#2],True]&,
      {variables,domains}];
    arguments=DeleteCases[integralFactoredSupports[arguments,variables,scope],1];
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
      interval=integralAffineInterval[candidates,coordinate,domains[[position]],scope];
      If[interval===None,Continue[]];
      guard=integralStrictSupport[interval["Condition"]];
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

integralSupportDeclared[integral_ScalarIntegral,conditions_] := Module[
  {variables=integral[[1]],properties=integral[[4]],parts,common,chart,body},
  If[!FreeQ[integral[[3]],_ScalarIntegral|_DiracDelta|_Derivative],Return[integral]];
  parts=integralThetaFactors[integral[[3]]];If[Last[parts]==={},Return[integral]];
  common=Select[integralConditionClauses[First[parts]],FreeQ[#,Alternatives@@variables]&];
  chart=integralSupportCells[Join@@(List@@@Last[parts]),variables,integral[[2]],conditions&&And@@common];
  If[chart===None,Return[integral]];
  body=First[parts] Times@@(HeavisideTheta/@chart["Arguments"]);
  ScalarIntegral[variables,chart["Domains"],body,properties]
];
integralSupportExpression[expression:(_Times|_Plus),conditions_] :=
  Map[integralSupportExpression[#,conditions]&,expression];
integralSupportExpression[ConditionalExpression[body_,condition_],conditions_] :=
  ConditionalExpression[integralSupportExpression[body,conditions],condition];
integralSupportExpression[integral_ScalarIntegral,conditions_] := integralSupportDeclared[integral,conditions];
integralSupportExpression[expression_,_] := expression;
integralSupportNormalize[input_Association] :=
  Append[input,"Expression"->integralLinearCombine[
    integralSupportExpression[input["Expression"],Lookup[input,"Assumptions",True]]]];
