(* Finite Euler integrals by their exact Beta moments. On -1<t<1,
     (1+t)^alpha (1-t)^beta N(t) Prod (1-x_i t)^e_i F(a,b;c;z(t)),
   z(t)=z0+kappa t/(1-sigma t). The Gauss Taylor formula and the binomial
   series give an explicit multiple hypergeometric sum. Every t moment
   is evaluated, with arbitrary endpoint and affine exponents retained.
   The sum denotes continuation from the stated absolute-convergence
   domain; no regulator or spectator parameter is sampled. *)
ClearAll[eulerBetaMoment,eulerGaussMomentSeries,finiteEulerBetaData,finiteEulerBetaIntegral];

eulerBetaMoment[n_,a_,b_] := If[a===b,
  (1+(-1)^n) Beta[(n+1)/2,a+1]/2,
  (-1)^n 2^(a+b+1) Beta[a+1,b+1] Hypergeometric2F1[-n,a+1,a+b+2,2]];

(* Numerator coefficients are in ascending powers of t. Each affine pair
   is {x,e}, the factor (1-x t)^e. Gauss is {a,b,c,z0,kappa,sigma}, or None. *)
eulerGaussMomentSeries[numerator_List,{alpha_,beta_},affine_List,gauss_] := Module[
  {k=Unique["k"],indices,weights=affine,coefficient=1,order=0,iterators={},term,a,b,c,z0,kappa,sigma},
  If[gauss=!=None,
    {a,b,c,z0,kappa,sigma}=gauss;
    If[kappa===0,coefficient=Hypergeometric2F1[a,b,c,z0],
      coefficient=Pochhammer[a,k] Pochhammer[b,k] kappa^k Hypergeometric2F1[a+k,b+k,c+k,z0]/
        (Pochhammer[c,k] Factorial[k]);order=k;AppendTo[iterators,{k,0,Infinity}];
      If[sigma=!=0,AppendTo[weights,{sigma,-k}]]]];
  indices=Table[Unique["n"],Length[weights]];
  coefficient*=Times@@MapThread[Pochhammer[-#1[[2]],#2] #1[[1]]^#2/Factorial[#2]&,{weights,indices}];
  order+=Total[indices];iterators=Join[iterators,{#,0,Infinity}&/@indices];
  term=coefficient Total[MapIndexed[#1 eulerBetaMoment[order+First[#2]-1,alpha,beta]&,numerator]];
  If[iterators==={},term,analyticSumNormalize[Inactive[Sum]@@Prepend[iterators,term]]]
];

(* A rational coefficient times rational powers and at most one Gauss
   function with a fractional-linear argument on a finite interval.
   Polynomial bases factor into affine factors and quadratic factors whose
   roots are the two endpoints. Normalize each original base by its value
   at the midpoint: its branch is retained in that one constant power. *)
finiteEulerBetaData[f_,v_Symbol,{l_,u_}] := Catch[Module[
  {mid=(l+u)/2,radius=(u-l)/2,fs,kernels,gauss=None,constant,pairs,powers,rational,
   num,den,coefficients,numerator,alpha=0,beta=0,affine={},conditions={},base,exponent,
   atMiddle,fl,p,degree,left,right,x,z,n,d,n0,n1,d0,d1,parameters,parse},
  If[!FreeQ[{l,u},v|Infinity] || l===u,Throw[None,finiteEulerBetaData]];
  fs=If[Head[f]===Times,List@@f,{f}];
  kernels=Select[fs,MatchQ[#,_Hypergeometric2F1] && !FreeQ[#,v]&];
  If[Length[kernels]>1,Throw[None,finiteEulerBetaData]];
  If[kernels=!={},
    z=Together[First[kernels][[4]]];parameters=Take[List@@First[kernels],3];
    {n,d}={Numerator[z],Denominator[z]};
    If[!FreeQ[parameters,v] || !PolynomialQ[n,v] || !PolynomialQ[d,v] ||
       Max[Exponent[n,v],Exponent[d,v]]>1,Throw[None,finiteEulerBetaData]];
    {n0,n1,d0,d1}={n/.v->mid,radius Coefficient[n,v,1],d/.v->mid,radius Coefficient[d,v,1]};
    If[d0===0,Throw[None,finiteEulerBetaData]];
    gauss=Join[parameters,{Cancel[n0/d0],Cancel[(n1 d0-n0 d1)/d0^2],Cancel[-d1/d0]}];
    fs=DeleteCases[fs,First[kernels]]];
  constant=Times@@Select[fs,FreeQ[#,v]&];
  pairs=If[Head[#]===Power,List@@#,{#,1}]&/@Select[fs,!FreeQ[#,v]&];
  If[!FreeQ[pairs[[All,2]],v],Throw[None,finiteEulerBetaData]];
  powers=Select[pairs,!IntegerQ[#[[2]]]&];
  rational=Together[Times@@Power@@@Select[pairs,IntegerQ[#[[2]]]&]];
  {num,den}={Numerator[rational],Denominator[rational]};
  If[!PolynomialQ[num,v] || !PolynomialQ[den,v],Throw[None,finiteEulerBetaData]];
  coefficients=CoefficientList[num,v];
  numerator=Table[radius^i Sum[Binomial[j,i] coefficients[[j+1]] If[j===i,1,mid^(j-i)],
      {j,i,Length[coefficients]-1}],{i,0,Length[coefficients]-1}];
  parse[polynomial_,power_] := (
    fl=Select[FactorList[polynomial],!FreeQ[#[[1]],v]&];
    Do[p=factor[[1]];exponent=power factor[[2]];degree=Exponent[p,v];
      If[degree===2,
        (* Centered coefficients identify the two endpoint roots without
           introducing square roots into a polynomial zero decision. *)
        left=Together[Coefficient[p,v,1]+2 Coefficient[p,v,2]mid]===0;
        right=Together[(p/.v->mid)+Coefficient[p,v,2]radius^2]===0,
        left=Together[p/.v->l]===0;right=Together[p/.v->u]===0];
      Which[
        degree===2 && left && right,alpha+=exponent;beta+=exponent,
        degree===1 && left,alpha+=exponent,
        degree===1 && right,beta+=exponent,
        degree===1,x=Cancel[-radius Coefficient[p,v,1]/(p/.v->mid)];
          AppendTo[affine,{x,exponent}];AppendTo[conditions,Abs[x]<1];
          If[!IntegerQ[exponent],AppendTo[conditions,Element[x,Reals]]],
        True,Throw[None,finiteEulerBetaData]],{factor,fl}]);
  Do[base=Together[bp[[1]]];exponent=bp[[2]];atMiddle=Cancel[base/.v->mid];
    If[atMiddle===0,Throw[None,finiteEulerBetaData]];
    constant*=atMiddle^exponent;
    If[!IntegerQ[exponent],AppendTo[conditions,Element[atMiddle,Reals]]];
    parse[Numerator[base],bp[[2]]];parse[Denominator[base],-bp[[2]]],
    {bp,Append[powers,{den,-1}]}];
  affine=Select[Normal@GroupBy[affine,First->Last,Total],Last[#]=!=0&];affine=List@@@affine;
  If[gauss=!=None,
    AppendTo[conditions,Element[gauss[[4]],Reals] && gauss[[4]]<1];
    AppendTo[conditions,Abs[gauss[[6]]]<1];
    AppendTo[conditions,Abs[gauss[[5]]]/(1-Abs[gauss[[6]]])<1-gauss[[4]]]];
  conditions=DeleteDuplicates[DeleteCases[Join[{l<u,Re[alpha]>-1,Re[beta]>-1},conditions],True]];
  If[MemberQ[conditions,False],Throw[None,finiteEulerBetaData]];
  <|"Coefficient"->radius constant,"Numerator"->numerator,"Endpoints"->{alpha,beta},
    "Affine"->affine,"Gauss"->gauss,"Conditions"->conditions|>
],finiteEulerBetaData];

finiteEulerBetaIntegral[f_,v_Symbol,bounds_List] := With[{data=finiteEulerBetaData[f,v,bounds]},
  If[data===None,None,<|"Value"->data["Coefficient"] eulerGaussMomentSeries[data["Numerator"],
    data["Endpoints"],data["Affine"],data["Gauss"]],"Conditions"->data["Conditions"]|>]];
