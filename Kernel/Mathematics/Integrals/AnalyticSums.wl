(* Exact convolution of binomial coefficients in an analytic multiple sum.
   If all other dependence on two nonnegative indices is through their sum,
     Sum[(a)_j (b)_(n-j)/(j! (n-j)!), {j,0,n}] = (a+b)_n/n!.
   The identity is coefficientwise in the product of two binomial series.
   It preserves the value on their common absolute-convergence domain and
   hence its analytic continuation. Callers supply sums with that convention;
   no index is truncated and no parameter value is chosen. *)
ClearAll[binomialConvolveSum,integerPowerFactors,analyticSumNormalize];

binomialConvolveSum[sum:Inactive[Sum][_,__List]] := Module[
  {term=First[sum],iterators=Rest[List@@sum],factors,indices,changed=True,
   parameters,removed,weights,denominator,remainder,n,m},
  While[changed,
    changed=False;
    indices=Cases[iterators,{v_Symbol,0,Infinity}:>v];
    factors=If[Head[term]===Times,List@@term,{term}];
    Do[{n,m}=pair;
      If[!FreeQ[DeleteCases[iterators,{n,0,Infinity}|{m,0,Infinity}],n|m],Continue[]];
      parameters={};removed={};
      Do[weights=Cases[factors,Pochhammer[a_,v]:>{Pochhammer[a,v],a}];
        denominator=Factorial[v]^-1;
        Which[
          Length[weights]===1 && MemberQ[factors,denominator],
            AppendTo[parameters,weights[[1,2]]];removed=Join[removed,{weights[[1,1]],denominator}],
          weights==={} && !MemberQ[factors,denominator],AppendTo[parameters,1],
          True,Break[]],{v,pair}];
      If[Length[parameters]=!=2 || !FreeQ[parameters,n|m],Continue[]];
      remainder=(Times@@Fold[DeleteCases[#1,#2,{1}]&,factors,removed])/.n->n-m;
      If[!FreeQ[remainder,m],Continue[]];
      term=remainder Pochhammer[Total[parameters],n]/Factorial[n];
      iterators=DeleteCases[iterators,{m,0,Infinity}];changed=True;Break[],
      {pair,Subsets[indices,{2}]}]];
  Inactive[Sum]@@Prepend[iterators,term]
];

(* Products and nested powers can be split at integer exponents even for
   complex bases. Only the explicitly bound integer indices enter this
   decision. Noninteger outer powers retain their original branches. *)
integerPowerFactors[expression_,indices_List] := Module[{integerQ,go},
  integerQ[e_] := IntegerQ[e] || PolynomialQ[e,indices] &&
    AllTrue[Last/@CoefficientRules[e,indices],IntegerQ];
  go[e_?AtomQ] := e;
  go[Power[b_,p_]] := go[Power[b,p]] = With[{base=go[b]},Which[
    !integerQ[p],base^p,
    Head[base]===Times,Times@@(go[#^p]&/@List@@base),
    Head[base]===Power,go[base[[1]]^(base[[2]]p)],
    True,base^p]];
  go[e_] := go[e] = Map[go,e];
  go[expression]
];

analyticSumNormalize[sum:Inactive[Sum][_,__List]] := With[{value=binomialConvolveSum[sum]},
  With[{iterators=Rest[List@@value]},Inactive[Sum]@@Prepend[iterators,
    integerPowerFactors[First[value],Cases[iterators,{v_Symbol,_Integer,_Integer|Infinity}:>v]]]]];
