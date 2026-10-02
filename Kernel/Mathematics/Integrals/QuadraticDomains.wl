(* Real quadratic support is an ellipse when its negative Hessian is
   positive definite. Translation, a linear map and polar coordinates then
   give a rectangular radial/angular domain with the exact Jacobian. *)
ClearAll[integralPositiveFactorsQ,integralNonnegativeFactorsQ,
  integralQuadraticPositiveQ,integralQuadraticCoordinates,integralQuadraticLineCoordinates];
integralPositiveFactorsQ[expression_,conditions_,positive_List] :=
  TrueQ[Refine[expression>0,conditions]] || AnyTrue[positive,
    TrueQ[Refine[Factor[expression/#]>0,conditions]]&];
integralNonnegativeFactorsQ[expression_,conditions_,positive_List] :=
  TrueQ[Refine[expression>=0,conditions]] || AnyTrue[positive,
    TrueQ[Refine[Factor[expression/#]>=0,conditions]]&];

integralQuadraticPositiveQ[expression_,variables_List,conditions_,positive_List] := Module[{division},
  If[integralPositiveFactorsQ[expression,conditions,positive],Return[True]];
  If[!PolynomialQ[expression,variables],Return[False]];
  Do[
    If[!PolynomialQ[factor,variables] || FreeQ[factor,Alternatives@@variables],Continue[]];
    division=PolynomialReduce[expression,{factor},variables];
    If[integralPositiveFactorsQ[Factor[division[[1,1]]],conditions,positive] &&
        integralNonnegativeFactorsQ[Factor[division[[2]]],conditions,positive],Return[True,Module]],{factor,positive}];
  False
];

integralQuadraticCoordinates[expression_,variables_List,domains_List,conditions_] := Module[
  {factors,powers,pair,base,exponent,support,other,outer,scope,positive,matrix,determinant,
   linear,height,heightSupport,radial,angle,positions,known},
  If[Length[variables]<2,Return[integralQuadraticLineCoordinates[expression,variables,domains,conditions]]];
  If[!FreeQ[expression,_DiracDelta|_Derivative],Return[None]];
  factors=If[Head[expression]===Times,List@@expression,{expression}];
  powers=Select[factors,Head[#]===Power && FreeQ[#[[2]],Alternatives@@variables]&];
  known=If[Head[conditions]===And,List@@conditions,{conditions}];
  known=Join[Cases[known,Greater[a_,b_]:>a-b],
    Cases[known,Less[a_,b_]:>b-a]];
  Do[
    pair=variables[[positions]];
    If[domains[[positions]]=!=ConstantArray[{-Infinity,Infinity},2],Continue[]];
    If[!FreeQ[Delete[domains,List/@positions],Alternatives@@pair],Continue[]];
    Do[
      {base,exponent}=List@@power;
      If[!PolynomialQ[base,pair] || Max[Total/@(First/@CoefficientRules[base,pair])]=!=2,Continue[]];
      support=Select[factors,Head[#]===HeavisideTheta && Length[#]===1 &&
        !FreeQ[#,Alternatives@@pair] && FreeQ[Cancel[#[[1]]/base],Alternatives@@variables] &&
        TrueQ[Refine[Cancel[#[[1]]/base]>0,conditions]]&];
      If[Length[support]=!=1,Continue[]];
      other=DeleteCases[factors,Alternatives[power,First[support]]];
      If[!FreeQ[other,Alternatives@@pair],Continue[]];
      outer=Delete[variables,List/@positions];
      positive=Join[known,Flatten[List@@#&/@Select[other,Head[#]===HeavisideTheta&]]];
      scope=conditions&&Element[variables,Reals]&&And@@Thread[positive>0];
      If[!TrueQ[Refine[Element[Last/@CoefficientRules[base,pair],Reals],scope]],Continue[]];
      matrix=Factor[-Table[D[base,u,v]/2,{u,pair},{v,pair}]];
      determinant=Factor[Det[matrix]];
      If[!TrueQ[Refine[Element[Flatten[matrix],Reals],scope]] ||
          !integralQuadraticPositiveQ[determinant,outer,scope,positive] ||
          !AnyTrue[Diagonal[matrix],integralQuadraticPositiveQ[#,outer,scope,positive]&],Continue[]];
      linear=(D[base,#]&/@pair)/.Thread[pair->0];
      height=Factor[(base/.Thread[pair->0])+linear.Inverse[matrix].linear/4];
      heightSupport=If[TrueQ[Refine[Denominator[height]>0,scope]],Numerator[height],height];
      radial=Unique["radialCoordinate$",{Temporary}];angle=Unique["angleCoordinate$",{Temporary}];
      Return[<|"Expression"->height^(exponent+1)(1-radial)^exponent/(2 Sqrt[determinant]),
        "InnerCoordinates"->{radial,angle},"InnerDomains"->{{0,1},{0,2 Pi}},
        "Conditions"->scope&&height>0,
        "OuterFactor"->Times@@other HeavisideTheta[heightSupport],
        "Coordinates"->outer,"Domains"->Delete[domains,List/@positions]|>,Module],
      {power,powers}],{positions,Subsets[Range[Length[variables]],{2}]}];
  integralQuadraticLineCoordinates[expression,variables,domains,conditions]
];

(* A negative quadratic in one free coordinate has a finite interval as its
   positive support, even when its coefficients depend on the other
   coordinates. Completing the square maps that interval to [0,1]. The
   resulting Euler integral is evaluated by the same analytic backend. *)
integralQuadraticLineCoordinates[expression_,variables_List,domains_List,conditions_] := Module[
  {factors,powers,variable,base,exponent,independent,positive,scope,support,other,
   coefficient,linear,height,heightSupport,coordinate,outer,ratio,dependent,replacement},
  If[variables==={} || !FreeQ[expression,_DiracDelta|_Derivative],Return[None]];
  factors=If[Head[expression]===Times,List@@expression,{expression}];
  Do[
    variable=variables[[position]];
    If[domains[[position]]=!={-Infinity,Infinity},Continue[]];
    If[!FreeQ[Delete[domains,position],variable],Continue[]];
    outer=Delete[variables,position];
    independent=Select[factors,FreeQ[#,variable]&];
    positive=Flatten[List@@#&/@Select[independent,Head[#]===HeavisideTheta&]];
    scope=conditions&&Element[outer,Reals]&&And@@Thread[positive>0];
    powers=Select[factors,Head[#]===Power && FreeQ[#[[2]],variable]&];
    Do[
      {base,exponent}=List@@power;
      If[!PolynomialQ[base,variable] || Exponent[base,variable]=!=2,Continue[]];
      If[!TrueQ[Refine[Element[CoefficientList[base,variable],Reals],scope]],Continue[]];
      support=Select[factors,Function[factor,
        Head[factor]===HeavisideTheta && Length[factor]===1 &&
        !FreeQ[factor,variable] &&
        (ratio=Cancel[factor[[1]]/base];FreeQ[ratio,variable] && TrueQ[Refine[ratio>0,scope]])]];
      If[support==={},Continue[]];
      other=DeleteCases[factors,Alternatives@@Prepend[support,power]];
      (* A general density can use this exact interval change too. If it
         depends on the quadratic coordinate, keep the original innermost
         integration order instead of invoking a Fubini exchange. *)
      If[!FreeQ[other,variable] && position=!=Length[variables],Continue[]];
      dependent=Times@@Select[other,!FreeQ[#,variable]&];
      other=Select[other,FreeQ[#,variable]&];
      coefficient=Factor[-Coefficient[base,variable,2]];
      If[!integralQuadraticPositiveQ[coefficient,outer,scope,positive],Continue[]];
      linear=Coefficient[base,variable,1];
      height=Factor[(base/.variable->0)+linear^2/(4 coefficient)];
      heightSupport=If[TrueQ[Refine[Denominator[height]>0,scope]],Numerator[height],height];
      coordinate=Unique["quadraticCoordinate$",{Temporary}];
      replacement=variable->linear/(2 coefficient)+Sqrt[height/coefficient](2 coordinate-1);
      Return[<|"Expression"->2 Sqrt[height/coefficient](4 height)^exponent *
          coordinate^exponent (1-coordinate)^exponent (dependent/.replacement),
        "InnerCoordinates"->{coordinate},"InnerDomains"->{{0,1}},
        "Conditions"->scope&&height>0,"OuterFactor"->Times@@other HeavisideTheta[heightSupport],
        "Coordinates"->outer,"Domains"->Delete[domains,position]|>,Module],
      {power,powers}],{position,Reverse@Range[Length[variables]]}];
  None
];
