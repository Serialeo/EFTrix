(* Finite Euler integrals with arbitrary endpoint exponents and a Gauss
   function of a fractional-linear argument. The moment sum is an exact
   analytic value, continued from the conditions the mathematical module
   returns. *)
ClearAll[outerFiniteEulerSeries,outerGaussEulerQ,outerOneDimensionalQ];
outerGaussEulerQ[f_,v_Symbol] := Module[{kernels,z},
  kernels=DeleteDuplicates@Cases[f,h_Hypergeometric2F1/;!FreeQ[h,v],{0,Infinity}];
  If[Length[kernels]=!=1 || !FreeQ[Take[List@@First[kernels],3],v],Return[False]];
  If[!outerPowerAlgebraicQ[f/.First[kernels]->1,v],Return[False]];
  z=Together[First[kernels][[4]]];
  PolynomialQ[Numerator[z],v] && PolynomialQ[Denominator[z],v] &&
    Max[Exponent[Numerator[z],v],Exponent[Denominator[z],v]]<=1
];
outerOneDimensionalQ[f_,v_Symbol] :=
  outerPowerAlgebraicQ[f/._Hypergeometric0F1->1,v] || outerGaussEulerQ[f,v];
(* Pure algebraic densities retain the chamber and rational Euler routes,
   which can give finite Gamma/polylogarithmic expressions. This adapter
   supplies the additional Gauss form. *)
outerFiniteEulerSeries[f_,v_Symbol,bounds_List,_] :=
  If[FreeQ[bounds,Infinity] && outerGaussEulerQ[f,v],finiteEulerBetaIntegral[f,v,bounds],None];
