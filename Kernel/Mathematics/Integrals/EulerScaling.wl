(* Euler scalings of one component of a rational differential system.
   derivatives gives its derivatives in variables, with value and the other
   components represented by independent scalar symbols. A weight vector w
   satisfies sum_i w_i x_i d_i = d value, with d independent of x. Every
   polynomial defining a chamber is also weighted homogeneous, so the
   positive scaling orbit stays in that chamber. The full rational weight
   space is returned, including when it has more than one generator. *)
ClearAll[scalingConditionPolynomials,differentialEulerScalings];
scalingConditionPolynomials[conditions_] := DeleteDuplicates@Join[Flatten@Cases[conditions,
  relation:(Greater|Less|GreaterEqual|LessEqual|Equal|Inequality)[___]:>
    Together/@Differences[DeleteCases[List@@relation,Less|Greater|LessEqual|GreaterEqual]],{0,Infinity}],
  Flatten@Cases[conditions,Unequal[args__]:>(Together[Subtract@@#]&/@Subsets[{args},{2}]),{0,Infinity}]];
differentialEulerScalings[variables_List,derivatives_List,value_Symbol,chambers_List] := Catch[Module[
  {w,omega,degree,coefficients,equations,polynomials,homogeneous,basis},
  If[variables==={},Return[{}]];
  w=Table[Unique["weight$"],Length[variables]];
  omega=Together[Total[w variables derivatives]];
  degree=Together[Coefficient[Numerator[omega],value]/Denominator[omega]];
  (* CoefficientRules[p,{}] infers variables; with no coordinate left,
     p itself is the linear equation in the weights. *)
  coefficients[p_] := With[{coordinates=Select[Variables[p],FreeQ[#,Alternatives@@w]&]},
    If[coordinates==={},{p},Values[CoefficientRules[p,coordinates]]]];
  equations=Flatten@Join[{coefficients[Numerator[Together[omega-degree value]]]},
    Table[coefficients[Numerator[Together[D[degree,x]]]],{x,variables}]];
  polynomials=scalingConditionPolynomials[chambers];
  homogeneous[p_] := Module[{powers},
    If[p===0,Return[{}]];
    If[!PolynomialQ[p,variables],Throw[None,differentialEulerScalings]];
    powers=Keys[CoefficientRules[p,variables]];
    (#-First[powers]).w&/@Rest[powers]];
  equations=DeleteCases[Join[equations,Flatten[homogeneous/@Flatten[
    {Numerator[#],Denominator[#]}&/@polynomials]]],0];
  basis=If[equations==={},IdentityMatrix[Length[w]],NullSpace[D[equations,{w}]]];
  Map[Function[vector,With[{v=vector/SelectFirst[vector,#=!=0&]},
    v->Together[degree/.Thread[w->v]]]],basis]
],differentialEulerScalings];
