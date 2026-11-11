(* Mellin integral over a chamber of a measured variable. Between two
   adjacent zeros l < u of the letters, a product of powers of letters - the
   local solutions of an abelian system of differential equations times a
   measurement weight - is, with v = l + (u-l) xi, a combination of
   xi^a (1-xi)^b with xi-free coefficients and exact local exponents a, b:
     Integrate[xi^a (1-xi)^b,{xi,0,1}] = Gamma[a+1] Gamma[b+1]/Gamma[a+b+2],
   convergent for Re a > -1, Re b > -1 and continued meromorphically. A
   factor with a zero inside the chamber, or any other dependence on xi, is
   not of this form. *)
ClearAll[outerChamberFactor,outerChamberMonomial,outerChamberMellin];

(* base^e with base a polynomial in xi of fixed sign on (0,1) whose only
   roots are 0 and 1: {constant, power of xi, power of 1-xi}. *)
outerChamberFactor[q_,xi_Symbol,assumptions_] := Module[{base,e,m=0,n=0,constant,parts},
  If[FreeQ[q,xi],Return[{q,0,0}]];
  {base,e}=If[MatchQ[q,Power[_,_]],List@@q,{q,1}];
  If[!FreeQ[e,xi],Return[None]];
  base=Together[base];
  If[!PolynomialQ[Numerator[base],xi] || !PolynomialQ[Denominator[base],xi],Return[None]];
  (* A rational base of fixed sign is the quotient of its numerator and
     denominator, each of fixed sign on the chamber. *)
  If[!PolynomialQ[base,xi],
    If[outerSignOn[Numerator[base],assumptions]=!=1 || outerSignOn[Denominator[base],assumptions]=!=1,Return[None]];
    parts=outerChamberFactor[#,xi,assumptions]&/@{Numerator[base]^e,Denominator[base]^(-e)};
    Return[If[MemberQ[parts,None],None,{parts[[1,1]] parts[[2,1]],parts[[1,2]]+parts[[2,2]],parts[[1,3]]+parts[[2,3]]}]]];
  If[base===0,Return[None]];
  While[Together[base/.xi->0]===0,base=Cancel[base/xi];m++];
  While[Together[base/.xi->1]===0,base=Cancel[base/(1-xi)];n++];
  constant=Together[base];
  If[!FreeQ[constant,xi],Return[None]];
  Switch[outerSignOn[constant,assumptions],
    1,{constant^e,m e,n e},-1,{(-constant)^e Exp[I Pi e],m e,n e},_,None]
];

outerChamberMonomial[term_,xi_Symbol,assumptions_] := Module[{factors},
  factors=outerChamberFactor[#,xi,assumptions]&/@If[Head[term]===Times,List@@term,{term}];
  If[MemberQ[factors,None],None,{Times@@factors[[All,1]],Total[factors[[All,2]]],Total[factors[[All,3]]]}]];

outerChamberMellin[f_,v_Symbol,{l_,u_},assumptions_] := Module[
  {xi=executionSymbol["xi"],interval,h,terms,monomials,groups},
  If[!FreeQ[{l,u},Infinity|DirectedInfinity],Return[None]];
  If[!outerPowerAlgebraicQ[f,v],Return[None]];
  interval=assumptions&&0<xi<1;
  (* Resolve the branches on the original chamber before inserting its
     possibly algebraic endpoints into every power base. *)
  h=(u-l) (outerPositivePowers[f,assumptions]/.v->l+(u-l) xi);
  terms=If[Head[#]===Plus,List@@#,{#}]&[Expand[h,xi]];
  (* One term outside this form decides the route for the whole sum. *)
  monomials=Map[Function[term,With[{monomial=outerChamberMonomial[term,xi,interval]},
    If[monomial===None,Return[None,Module],monomial]]],terms];
  groups=GatherBy[monomials,{Expand[#[[2]]],Expand[#[[3]]]}&];
  <|"Value"->Total[Map[Total[#[[All,1]]] Gamma[#[[1,2]]+1] Gamma[#[[1,3]]+1]/Gamma[#[[1,2]]+#[[1,3]]+2]&,groups]],
    "Conditions"->Flatten[{Re[#[[1,2]]]>-1,Re[#[[1,3]]]>-1}&/@groups]|>
];
