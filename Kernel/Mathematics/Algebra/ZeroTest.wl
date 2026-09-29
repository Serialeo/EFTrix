(* Exact test whether an expression vanishes identically. Every symbol is given a
   fixed distinct integer, so rational functions, integer powers, symbolic
   powers and Gamma functions evaluate to one exact rational number. A finite
   nonzero exact value proves that the expression does not vanish identically.
   Only a zero value, a pole, or a value that is not an exact number is decided
   by the canonical rational form. The point is fixed, so the decision and its
   cost are reproducible. *)
ClearAll[identicallyZeroEvaluationPoint,identicallyZeroQ];

identicallyZeroEvaluationPoint[variables_List] :=
  Thread[variables->Table[Prime[40+3 k],{k,Length[variables]}]];

identicallyZeroQ[expression_] := Module[{variables,value},
  variables=DeleteDuplicates@Cases[expression,s_Symbol/;!NumericQ[s],{0,Infinity}];
  value=Quiet[expression/.identicallyZeroEvaluationPoint[variables]];
  If[NumberQ[value] && Precision[value]===Infinity && value=!=0,Return[False]];
  TrueQ@Quiet@Check[Cancel[Together[expression]]===0,False]
];
