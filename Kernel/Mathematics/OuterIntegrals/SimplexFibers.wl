(* Liouville's extension of Dirichlet's integral. On positive coordinates
   x_i (i in S, at least two) and a linear form l = sum c_i x_i with c_i > 0,
     Integral_{x_i>0} prod x_i^alpha_i g(l) dx
       = prod c_i^(-alpha_i-1) prod Gamma[alpha_i+1]/Gamma[sum (alpha_i+1)]
         Integral_0^Infinity t^(sum (alpha_i+1)-1) g(t) dt,
   from the domain Re[alpha_i] > -1, continued meromorphically in the
   exponents. A fiber is recognized when each term of the integrand, expanded
   in S, is a product of a factor free of S, powers of single coordinates of
   S, and factors that are functions of l alone (they take no value of the
   direction x/l), and when the support equals the conjunction of x_i > 0,
   its conditions on l and its conditions free of S (an exact decision).
   The other coordinates remain and keep their outer support; t is a new
   coordinate. *)
ClearAll[simplexContinuation,simplexConjuncts,simplexLinearForms,simplexPositiveQ,simplexPowerSplit,simplexOnForm,simplexTermFiber,outerSimplexReduce];
simplexContinuation=<|"Definition"->"LiouvilleDirichletIntegral",
  "Continuation"->"For x_i>0 (i=1..n) and l=sum_i c_i x_i with c_i>0, Integral prod_i x_i^alpha_i g(l) dx = prod_i c_i^(-alpha_i-1) (prod_i Gamma[alpha_i+1]/Gamma[sum_i (alpha_i+1)]) Integral_0^Infinity t^(sum_i (alpha_i+1)-1) g(t) dt on the domain Re[alpha_i]>-1, where the integral over the direction x/l converges; continue meromorphically in the exponents alpha_i."|>;

simplexConjuncts[condition_] := With[{c=LogicalExpand[condition]},If[Head[c]===And,List@@c,{c}]];

(* Homogeneous linear parts, in at least two coordinates, of the affine
   bases and support comparisons, as {form, coordinates, coefficients} with
   positive coefficients and the first one equal to one. *)
simplexLinearForms[f_,support_,variables_List,facts_] := Module[{expressions,forms},
  expressions=Join[Cases[f,(Power|BoundaryValuePower)[b_,___]:>b,{0,Infinity}],
    Cases[simplexConjuncts[support],(Less|Greater|LessEqual|GreaterEqual)[a_,b_]:>a-b]];
  forms=Map[Function[e,Module[{lin,s,c},
    If[!PolynomialQ[e,variables] || FreeQ[e,Alternatives@@variables] ||
        Max[Total/@Keys[CoefficientRules[e,variables]]]=!=1,Return[Nothing,Module]];
    lin=Expand[e-(e/.Thread[variables->0])];
    s=Select[variables,!FreeQ[lin,#]&];
    If[Length[s]<2,Return[Nothing,Module]];
    c=Together[Coefficient[lin,#]&/@s];
    c=Together[c/First[c]];
    If[!AllTrue[c,outerSignOn[#,facts]===1&],Return[Nothing,Module]];
    {Expand[c.s],s,c}]],expressions];
  DeleteDuplicatesBy[forms,First]
];

(* A power of a product of factors positive on the support is the product of
   their powers. *)
simplexPowerSplit[e_,positive_] := e/.Power[b_Times,p_]/;!IntegerQ[p] &&
    AllTrue[List@@b,outerSignOn[#,positive]===1&]:>Times@@(Power[#,p]&/@List@@b);

(* A strict comparison stating x > 0: its difference is a positive multiple
   of x. *)
simplexPositiveQ[condition_,x_,facts_] := Replace[condition,{
  Greater[a_,b_]:>With[{k=Together[(a-b)/x]},FreeQ[k,x] && outerSignOn[k,facts]===1],
  Less[a_,b_]:>With[{k=Together[(b-a)/x]},FreeQ[k,x] && outerSignOn[k,facts]===1],
  _->False}];

(* A comparison whose difference is a function of l alone, written in t;
   None for another condition. *)
simplexOnForm[condition_,substitution_List,w_List] := Replace[condition,{
  (rel:(Less|Greater|LessEqual|GreaterEqual))[a_,b_]:>With[{d=Together[(a-b)/.substitution]},
    If[FreeQ[d,Alternatives@@w],rel[d,0],None]],
  _->None}];

(* {coefficient, exponents of the coordinates, function of t} of one term,
   or None. *)
simplexTermFiber[term_,s_List,c_List,t_,w_List,positive_] := Module[
  {factors,exponents=AssociationThread[s,0],coefficient=1,g=1,substitution,reduced},
  substitution=Append[Thread[Most[s]->t w/Most[c]],Last[s]->t (1-Total[w])/Last[c]];
  factors=With[{x=simplexPowerSplit[term,positive]},If[Head[x]===Times,List@@x,{x}]];
  Do[Which[
    FreeQ[factor,Alternatives@@s],coefficient*=factor,
    MemberQ[s,factor],exponents[factor]+=1,
    MatchQ[factor,Power[x_,p_]/;MemberQ[s,x] && FreeQ[p,Alternatives@@s]],exponents[factor[[1]]]+=factor[[2]],
    True,
      reduced=MapAll[If[Head[#]===Plus,Together[#],#]&,factor/.substitution];
      If[!FreeQ[reduced,Alternatives@@w],Return[None,Module]];
      g*=reduced],{factor,factors}];
  {coefficient,Values[exponents],g}
];

outerSimplexReduce[split_Association,variables_List,facts_] := Module[
  {f=split["Integrand"],support=split["Support"],conjuncts,forms,found=None},
  If[Length[variables]<2 || !FreeQ[f,Inactive|ScalarIntegral|Hypergeometric0F1|CelestialFourierKernel|CelestialFourierRemainder],
    Return[None]];
  If[!TrueQ[outerValidityOn[split["Validity"],variables,facts && support]],Return[None]];
  conjuncts=simplexConjuncts[support];
  forms=simplexLinearForms[f,support,variables,facts];
  Do[Module[{s=form[[2]],c=form[[3]],t,w,substitution,outer,onForm,rewritten,reconstructed,terms,fibers,beta,values},
    t=executionSymbol["simplex"];
    w=Table[executionSymbol["direction"],Length[s]-1];
    substitution=Append[Thread[Most[s]->t w/Most[c]],Last[s]->t (1-Total[w])/Last[c]];
    If[!AllTrue[s,Function[x,AnyTrue[conjuncts,simplexPositiveQ[#,x,facts]&]]],Continue[]];
    outer=Select[conjuncts,FreeQ[#,Alternatives@@s]&];
    onForm=Select[conjuncts,!FreeQ[#,Alternatives@@s] && NoneTrue[s,Function[x,simplexPositiveQ[#,x,facts]]] &&
      simplexOnForm[#,substitution,w]=!=None&];
    rewritten=simplexOnForm[#,substitution,w]&/@onForm;
    reconstructed=And@@Join[Thread[s>0],onForm,outer];
    If[!outerScaleEmptyQ[Xor[support,reconstructed],facts],Continue[]];
    terms=With[{x=Expand[f,Alternatives@@s]},If[Head[x]===Plus,List@@x,{x}]];
    fibers=simplexTermFiber[#,s,c,t,w,facts && support]&/@terms;
    If[MemberQ[fibers,None],Continue[]];
    values=Map[Function[fiber,With[{b=fiber[[2]]+1},
      fiber[[1]] Times@@(c^-b) Times@@(Gamma/@b)/Gamma[Total[b]] t^(Total[b]-1) fiber[[3]]]],fibers];
    beta=DeleteDuplicates[Flatten[(#[[2]]+1)&/@fibers]];
    found=<|"Variables"->Append[Select[variables,!MemberQ[s,#]&],t],
      "Integrand"->Total[values],
      "Support"->And@@Join[outer,{t>0},rewritten],
      "Conditions"->DeleteCases[(Re[#]>0&)/@beta,True],
      "Domains"-><|t->{-Infinity,Infinity}|>|>;
    Break[]],
    {form,forms}];
  If[found=!=None,Sow[simplexContinuation,outerExactContinuation]];
  found
];
