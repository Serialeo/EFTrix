(* Coordinates of an ordinary scalar-product polynomial family. *)
ClearAll[ibpLoopList,ibpLoopPairs,ibpLoopCoordinateIndex,ibpExternalCoordinateIndex,ibpFamilyCancelUnprescribedFactors];
ibpLoopList[x_] := If[ListQ[x],x,{x}];
ibpLoopPairs[n_Integer?Positive] := Flatten[Table[{i,j},{i,n},{j,i,n}],1];
ibpLoopCoordinateIndex[i_Integer,j_Integer,n_Integer?Positive] := With[{a=Min[i,j],b=Max[i,j]},
  (a-1)(2 n-a+2)/2+b-a+1];
ibpExternalCoordinateIndex[i_Integer,j_Integer,n_Integer?Positive,e_Integer?NonNegative] :=
  n(n+1)/2+(i-1)e+j;

ibpFamilyCancelUnprescribedFactors[expression_, variables_List,
    records_List, formal_List] := Module[
  {positions, rules, rational, numerator, denominator, powers, coefficient,
   candidate},
  positions = Select[Range[Length[records]],
    MatchQ[records[[#, "Prescription"]], 0 | None] &&
      ! TrueQ[Lookup[records[[#]], "CutQ", False]] &];
  If[positions === {}, Return[expression, Module]];
  rules = Thread[formal[[positions]] -> Lookup[records[[positions]], "UPolynomial"]];
  rational = Cancel[Together[expression]];
  numerator = Expand[Numerator[rational] /. rules];
  denominator = Denominator[rational];
  powers = Exponent[denominator, #] & /@ formal[[positions]];
  If[! AllTrue[powers, IntegerQ[#] && # >= 0 &],
    Return[Failure["UnprescribedDenominatorPowersRequired"], Module]];
  coefficient = Cancel[denominator / Times @@ MapThread[Power, {formal[[positions]], powers}]];
  If[! FreeQ[coefficient, Alternatives @@ formal[[positions]]],
    Return[Failure["FormalDenominatorMonomialRequired"], Module]];
  Do[
    While[powers[[i]] > 0,
      candidate = Cancel[Together[numerator / records[[positions[[i]], "UPolynomial"]]]];
      If[! PolynomialQ[candidate, Join[variables, formal]], Break[]];
      numerator = candidate; powers[[i]]--
    ], {i, Length[positions]}];
  numerator / (coefficient Times @@ MapThread[Power, {formal[[positions]], powers}])
];
