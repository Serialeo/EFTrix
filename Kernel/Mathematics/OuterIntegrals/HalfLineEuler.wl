(* Exact one-dimensional Euler integrals on the positive half-line.
   Coefficients independent of the integration variable stay intact. *)
ClearAll[outerHalfLineEuler];
outerHalfLineEuler[f_,v_Symbol,{l_,u_},assumptions_] := Module[{factors},
  If[l=!=0 || u=!=Infinity,Return[None]];
  If[!outerPowerAlgebraicQ[f,v],Return[None]];
  factors=If[Head[f]===Times,List@@f,{f}];
  affineEulerIntegral[1,If[Head[#]===Power,List@@#,{#,1}]&/@factors,v,outerSignOn[#,assumptions]&]
];
