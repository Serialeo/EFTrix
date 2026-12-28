(* A Gauss function of the integration variables as Euler's integral over
   one more variable s in (0,1) (momentGaussEuler, MomentContinuation.wl):
     F(a,b;c;z) = Gamma[c]/(Gamma[a] Gamma[c-a])
                  Integrate[s^(a-1) (1-s)^(c-a-1) (1-z s)^(-b),{s,0,1}],
   for Re[c] > Re[a] > 0 and real z < 1. The terms with the function then
   contain powers only, and the ordinary outer integration with its Euler
   integrals takes over; their value is continued meromorphically in a and c
   from that domain. z < 1 is decided on the support of every term that
   contains the function, with the master functions free of integrals
   substituted and the conditions of the others, zero outside them: there 1 - z s > 0 on the whole interval of s, so the power
   is real and positive and the identity holds pointwise. The function is a
   linear top-level factor of each of its terms; the other terms keep their
   variables. Parameters that depend on the variables, a function inside a
   moment sum, or a support on which z < 1 is not established are not of
   this module's form (None). *)
ClearAll[gaussEulerContinuation,outerGaussEulerSplit];

gaussEulerContinuation=<|"Definition"->"GaussEulerIntegral",
  "Continuation"->"Hypergeometric2F1[a,b,c,z] = Gamma[c]/(Gamma[a] Gamma[c-a]) Integrate[s^(a-1) (1-s)^(c-a-1) (1-z s)^(-b),{s,0,1}] on Re[c]>Re[a]>0, for real z<1 on the support of the integrand, where 1-z s>0 for 0<s<1. The integral over s and the other variables is continued meromorphically in a and c from this domain; the principal branch of the Gauss function is the continuation from real z<1."|>;

(* <|"Without", "With", "Variable"|>: the terms free of the first admissible
   Gauss function, and the other terms with it replaced by its Euler density
   in the new variable. *)
outerGaussEulerSplit[f_,variables_List,domains_Association,validity_,facts_,functions_Association] := Module[
  {kernels,kernel=None,terms,with,without,factors,domain,elementary,groups,split,s,euler},
  If[!FreeQ[f,Inactive[Sum]],Return[None]];
  kernels=DeleteDuplicates@Cases[f,h_Hypergeometric2F1/;FreeQ[Take[List@@h,3],Alternatives@@variables] &&
    !FreeQ[h[[4]],Alternatives@@variables],{0,Infinity}];
  terms=If[Head[f]===Plus,List@@f,{f}];
  domain=And@@(domains[#][[1]]<#<domains[#][[2]]&/@variables);
  Do[
    with=Select[terms,!FreeQ[#,k]&];
    factors=If[Head[#]===Times,List@@#,{#}]&/@with;
    If[!AllTrue[factors,Count[#,k]===1 && FreeQ[DeleteCases[#,k],k]&],Continue[]];
    (* the supports of its terms, as the class integration forms them *)
    elementary=Expand[outerElementaryFunctions[Total[with],functions]/.
      r:(g_Symbol[___]/;MatchQ[functions[g],HoldPattern[Function[_,Piecewise[_,0]]]]):>
        r Boole[Or@@functions[g][[2,1,All,2]]/.Thread[functions[g][[1]]->List@@r]],_Boole];
    groups=KeyValueMap[(Times@@#1) Total[#2/.Thread[#1->1]]&,
      GroupBy[If[Head[elementary]===Plus,List@@elementary,{elementary}],Sort@DeleteDuplicates@Cases[#,_Boole,{0,Infinity}]&]];
    split=outerSupportSplit[ConditionalExpression[#,validity],variables]&/@groups;
    If[MemberQ[split,None] || !AllTrue[split,
        outerSignOn[Together[1-k[[4]]],facts && domain && #["Support"] && #["Validity"]]===1&],Continue[]];
    kernel=k;Break[],
    {k,kernels}];
  If[kernel===None,Return[None]];
  without=Total[Select[terms,FreeQ[#,kernel]&]];
  s=executionSymbol["euler"];
  euler=momentGaussEuler[kernel,s];
  Sow[Append[gaussEulerContinuation,"IdentityStartingDomains"->euler["Conditions"]],outerExactContinuation];
  <|"Without"->without,"With"->(Total[with]/.kernel->(euler["Value"]/.Power[base_,e_]/;!FreeQ[base,s]:>Together[base]^e)),
    "Variable"->s|>
];
