(* Exact integrals on a unit cube, with arbitrary endpoint and polynomial
   exponents. A polynomial positive on the closed cube is written in its
   nonnegative Bernstein basis as C (1 - Sum w_r B_r). Expanding its power
   gives multinomial coefficients and shifts of the endpoint exponents.
   Every coordinate is then integrated by the same Beta moment, written
   through Gamma functions, where ordered limits find its poles. No ordering
   of the exponents, regulator expansion, or parameter sampling is needed.

   Nonnegative Bernstein coefficients with positive corner coefficients
   prove a positive lower bound on the closed cube. Thus 0 <= Sum w_r B_r
   <= q < 1 and the binomial sums converge absolutely and uniformly for
   every polynomial exponent. Re[low_i], Re[high_i] > -1 is a starting
   domain; the result has its meromorphic continuation from that domain. *)
ClearAll[bernsteinBetaIntegral,bernsteinPolynomialData];

bernsteinPolynomialData[p_,x_List] := Module[{degree,z,rows,indices,coefficients,scale,weights},
  If[!PolynomialQ[p,x],Return[None]];
  degree=Exponent[p,#]&/@x;z=Table[Unique["z"],Length[x]];
  rows=Association@CoefficientRules[
    Together[(p/.Thread[x->z/(1+z)]) Times@@MapThread[(1+#1)^#2&,{z,degree}]],z];
  indices=Tuples[Range[0,#]&/@degree];
  coefficients=Map[Lookup[rows,Key[#],0]/Times@@MapThread[Binomial,{degree,#}]&,indices];
  If[!AllTrue[coefficients,TrueQ[#>=0]&] ||
      !AllTrue[Pick[coefficients,Map[Function[index,
        And@@MapThread[Function[{d,k},MemberQ[{0,d},k]],{degree,index}]],indices]],TrueQ[#>0]&],
    Return[None]];
  scale=Max[coefficients];
  weights=MapThread[{#1,(1-#2/scale) Times@@MapThread[Binomial,{degree,#1}]}&,{indices,coefficients}];
  <|"Degree"->degree,"Scale"->scale,"Weights"->Select[weights,Last[#]=!=0&]|>
];

bernsteinBetaIntegral[x_List,low_List,high_List,numerator_,factors_List] := Module[
  {lo=low,hi=high,coefficient=1,iterators={},data,indices,total,rows,value,conditions},
  If[!PolynomialQ[numerator,x] || !FreeQ[{low,high,factors[[All,2]]},Alternatives@@x],Return[None]];
  Do[If[factor[[2]]===0,Continue[]];
    data=bernsteinPolynomialData[factor[[1]],x];If[data===None,Return[None,Module]];
    indices=Table[Unique["n"],Length[data["Weights"]]];total=Total[indices];
    coefficient*=data["Scale"]^factor[[2]] Pochhammer[-factor[[2]],total];
    Do[With[{m=data["Weights"][[i,1]],weight=data["Weights"][[i,2]],n=indices[[i]]},
      coefficient*=weight^n/Factorial[n];lo+=m n;hi+=(data["Degree"]-m)n;
      AppendTo[iterators,{n,0,Infinity}]],{i,Length[indices]}],{factor,factors}];
  rows=CoefficientRules[numerator,x];
  value=coefficient Total[Map[Function[row,Last[row] Times@@MapThread[
    Gamma[1+#1+#3] Gamma[1+#2]/Gamma[Expand[2+#1+#2+#3]]&,
    {lo,hi,First[row]}]],rows]];
  conditions=DeleteCases[DeleteDuplicates[Join[Thread[Re[low]>-1],Thread[Re[high]>-1]]],True];
  If[MemberQ[conditions,False],Return[None]];
  <|"Value"->If[iterators==={},value,analyticSumNormalize[Inactive[Sum]@@Prepend[iterators,value]]],
    "Conditions"->conditions|>
];
