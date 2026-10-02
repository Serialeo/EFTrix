(* Finite linearity at a common Euler endpoint. All terms use the same
   oriented interval and density. For ordinary densities the common Mellin
   multiplier (1-x)^delta is removed after the negative powers of the SUM
   vanish. Causal densities keep the original factor's i0 limit and its
   declared coefficient. No model regulator is expanded or introduced. *)
ClearAll[sourceEndpointEulerSum,sourceEndpointEulerFinitePart,sourceEndpointCausalEulerSum];

(* Gamma[a]/Gamma[a-m] is the polynomial P_m(a). Writing its derivative
   explicitly also covers a=1,...,m, where P_m(a) psi(a-m) is indeterminate.
   This is the exact common-endpoint limit, not a finite-part assignment
   to a separately divergent integral. *)
sourceEndpointEulerFinitePart[a_,m_Integer?NonNegative] := Module[{t,polynomial},
  polynomial=Product[t-k,{k,1,m}];
  (-1)^m/Factorial[m] ((polynomial/.t->a)(PolyGamma[0,m+1]-PolyGamma[0,a])+
    (D[polynomial,t]/.t->a))
];

sourceEndpointEulerSum[records_List,conditions_] := Module[
  {singular,regular,orders,largest,jets,convergence,value},
  singular=Select[records,IntegerQ[#["Beta"]]&&#["Beta"]<=0&];
  regular=Select[records,!IntegerQ[#["Beta"]]||#["Beta"]>0&];
  If[singular==={}||AnyTrue[records,
      NumberQ[#["Alpha"]]&&!TrueQ[Re[#["Alpha"]]>0]&]||
      AnyTrue[regular,NumberQ[#["Beta"]]&&!TrueQ[Re[#["Beta"]]>0]&],Return[None]];
  orders=-Lookup[singular,"Beta"];largest=Max[orders]+1;
  jets=Table[Total@MapThread[Function[{term,m},
    If[m+1<q,0,term["Coefficient"](-1)^(m+1-q)*
      Binomial[term["Alpha"]-1,m+1-q]]],{singular,orders}],{q,largest}];
  (* Vanishing of every negative power is the mathematical admission test.
     Cancellation of just the coefficient of 1/delta is insufficient. *)
  If[!AllTrue[jets,TrueQ[FullSimplify[Together[#]==0,conditions]]&],Return[None]];
  convergence=And@@Join[Re[#["Alpha"]]>0&/@records,
    Re[#["Beta"]]>0&/@regular];
  value=Total[#["Coefficient"]Gamma[#["Alpha"]]Gamma[#["Beta"]]/
      Gamma[#["Alpha"]+#["Beta"]]&/@regular]+
    Total@MapThread[#1["Coefficient"]sourceEndpointEulerFinitePart[#1["Alpha"],#2]&,
      {singular,orders}];
  <|"Expression"->value,"ConvergenceDomain"->convergence,"MellinOrbitUsed"->False|>
];

(* For x^(a-1)/(1-x+i s w tau)^q, q a positive integer, write
   x^(a-1)=Sum_p h_p (1-x)^p with h_p=(-1)^p Binomial[a-1,p].
   The endpoint layer has powers tau^(-n), n=q-p-1>0, followed by
   -h_(q-1) Log[tau]. All these coefficients must cancel in the SUM.
   The remaining exact boundary value includes the declared coefficients and the
   harmonic constant of the causal endpoint layer. No term receives an
   individual finite-part value and no auxiliary model parameter is added. *)
sourceEndpointCausalEulerSum[records_List,conditions_] := Module[
  {largest,jets,logarithm,value,convergence,q,p,h,z},
  If[records==={}||!AllTrue[records,IntegerQ[#["Order"]]&&#["Order"]>0&&
      MemberQ[{-1,1},#["Prescription"]]&&
      sourceEulerRealSign[#["BoundaryWeight"],conditions]===1&]||
      AnyTrue[records,NumberQ[#["Alpha"]]&&!TrueQ[Re[#["Alpha"]]>0]&],Return[None]];
  largest=Max[Lookup[records,"Order"]]-1;
  jets=Table[Total@Map[Function[term,
    q=term["Order"];p=q-n-1;
    If[p<0,0,term["Coefficient"](-1)^p Binomial[term["Alpha"]-1,p]*
      (I term["Prescription"]term["BoundaryWeight"])^-n*
      Factorial[p]Factorial[n-1]/Factorial[q-1]]],records],{n,largest}];
  logarithm=Total[(#["Coefficient"](-1)^(#["Order"]-1)*
    Binomial[#["Alpha"]-1,#["Order"]-1])&/@records];
  If[!AllTrue[Append[jets,logarithm],
      TrueQ[FullSimplify[Together[#]==0,conditions]]&],Return[None]];
  value=Total@Map[Function[term,
    q=term["Order"];h=(-1)^(q-1)Binomial[term["Alpha"]-1,q-1];
    z=I term["Prescription"]term["BoundaryWeight"];
    term["Coefficient"](sourceEndpointEulerFinitePart[term["Alpha"],q-1]-
      h*(Log[z]+HarmonicNumber[q-1]))],records];
  convergence=And@@(Re[#["Alpha"]]>0&/@records);
  <|"Expression"->value,"ConvergenceDomain"->convergence,
    "MellinOrbitUsed"->False|>
];
