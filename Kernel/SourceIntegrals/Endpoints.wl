(* Finite linearity at common Euler endpoints. The ordinary density uses
   the common auxiliary family x^delta0 (1-x)^delta1 on the positive real
   interval. Both auxiliary exponents are removed only after the SUM's
   nonintegrable endpoint terms cancel. Exact integer shifts of Euler
   powers are finite polynomial identities, not regulator expansions.
   Causal densities retain their original i0 and declared width weights. *)
ClearAll[sourceEndpointEulerNormalize,sourceEndpointEulerRationalRecords,
  sourceEndpointEulerSum,sourceEndpointEulerFinitePart,sourceEndpointCausalEulerSum];

(* Gamma[a]/Gamma[a-m] is the polynomial P_m(a). Its derivative also covers
   a=1,...,m. This constant is used only in the complete cancelled sum. *)
sourceEndpointEulerFinitePart[a_,m_Integer?NonNegative] := Module[{t,polynomial},
  polynomial=Product[t-k,{k,1,m}];
  (-1)^m/Factorial[m] ((polynomial/.t->a)(PolyGamma[0,m+1]-PolyGamma[0,a])+
    (D[polynomial,t]/.t->a))
];

(* Apart separates the two endpoints of a rational Euler density without
   assigning a value to either endpoint integral. *)
sourceEndpointEulerRationalRecords[expression_,coordinate_] := Module[
  {terms=Expand[Apart[expression,coordinate]],factors,alpha,beta,coefficient,base,power,records={}},
  terms=If[Head[terms]===Plus,List@@terms,{terms}];
  Do[
    factors=If[Head[term]===Times,List@@term,{term}];alpha=1;beta=1;coefficient=1;
    Do[
      {base,power}=If[Head[factor]===Power,List@@factor,{factor,1}];
      Which[FreeQ[factor,coordinate],coefficient*=factor,
        base===coordinate,alpha+=power,
        base===1-coordinate,beta+=power,
        base===coordinate-1,beta+=power;coefficient*=(-1)^power],{factor,factors}];
    AppendTo[records,<|"Alpha"->alpha,"Beta"->beta,"Coefficient"->coefficient|>],{term,terms}];
  records
];

sourceEndpointEulerNormalize[records_List,conditions_] := Module[
  {coordinate=Unique["sourceEndpointCoordinate$",{Temporary}],endpoint,groups,shifts,
   offsets,alpha,beta,polynomial,left,right,result={}},
  endpoint=Unique["sourceEndpointDistance$",{Temporary}];
  groups=Gather[records,AllTrue[Together/@(Lookup[#1,{"Alpha","Beta"}]-
    Lookup[#2,{"Alpha","Beta"}]),IntegerQ]&];
  Do[
    (* A single monomial has no endpoint polynomial to combine. Its
       coordinate-independent coefficient is already the current value. *)
    If[Length[group]===1,AppendTo[result,First[group]];Continue[]];
    shifts=(Together/@(Lookup[#,{"Alpha","Beta"}]-Lookup[First[group],{"Alpha","Beta"}]))&/@group;
    offsets=Min/@Transpose[shifts];
    {alpha,beta}=Lookup[First[group],{"Alpha","Beta"}]+offsets;
    (* The combination is exact: each power of the coordinate keeps the
       rational normal form of its coefficient. *)
    polynomial=Collect[Expand[Total@MapThread[
      #1["Coefficient"]coordinate^(#2[[1]]-offsets[[1]])(1-coordinate)^(#2[[2]]-offsets[[2]])&,
      {group,shifts}],coordinate],coordinate,Together];
    If[polynomial===0,Continue[]];
    left=Min[First/@(First/@CoefficientRules[polynomial,{coordinate}])];
    polynomial=Cancel[polynomial/coordinate^left];alpha+=left;
    right=Min[First/@(First/@CoefficientRules[Expand[polynomial/.coordinate->1-endpoint],{endpoint}])];
    polynomial=Expand[Cancel[polynomial/(1-coordinate)^right]];beta+=right;
    If[IntegerQ[alpha]&&alpha<=0&&IntegerQ[beta]&&beta<=0,
      result=Join[result,sourceEndpointEulerRationalRecords[
        polynomial coordinate^(alpha-1)(1-coordinate)^(beta-1),coordinate]],
      result=Join[result,(<|"Alpha"->Together[alpha+First[First[#]]],"Beta"->Together[beta],
        "Coefficient"->Last[#]|>&/@CoefficientRules[polynomial,{coordinate}])]],{group,groups}];
  result
];

sourceEndpointEulerSum[inputRecords_List,conditions_] := Module[
  {records=sourceEndpointEulerNormalize[inputRecords,conditions],left,right,regular,
   orders,largest,jets,convergence,value,total},
  left=Select[records,IntegerQ[#["Alpha"]]&&#["Alpha"]<=0&];
  right=Select[records,IntegerQ[#["Beta"]]&&#["Beta"]<=0&];
  regular=Select[records,!MemberQ[Join[left,right],#]&];
  If[AnyTrue[regular,Function[term,
      total=Together[term["Alpha"]+term["Beta"]];
      (IntegerQ[total]&&total<=0)||AnyTrue[Lookup[term,{"Alpha","Beta"}],
        NumberQ[#]&&!TrueQ[Re[#]>0]&]]]||
      AnyTrue[left,NumberQ[#["Beta"]]&&!TrueQ[Re[#["Beta"]]>0]&]||
      AnyTrue[right,NumberQ[#["Alpha"]]&&!TrueQ[Re[#["Alpha"]]>0]&],Return[None]];
  Do[
    If[singular==={},Continue[]];
    orders=-Lookup[singular,"Beta"];largest=Max[orders]+1;
    jets=Table[Total@MapThread[Function[{term,m},
      If[m+1<q,0,term["Coefficient"](-1)^(m+1-q)*
        Binomial[term["Alpha"]-1,m+1-q]]],{singular,orders}],{q,largest}];
    If[!AllTrue[jets,TrueQ[FullSimplify[Together[#]==0,conditions]]&],Return[None,Module]],
    {singular,{right,(<|"Alpha"->#["Beta"],"Beta"->#["Alpha"],"Coefficient"->#["Coefficient"]|>&/@left)}}];
  convergence=And@@Join[
    (Re[#["Alpha"]]>0&&Re[#["Beta"]]>0)&/@regular,
    Re[#["Beta"]]>0&/@left,Re[#["Alpha"]]>0&/@right];
  value=Total[#["Coefficient"]Gamma[#["Alpha"]]Gamma[#["Beta"]]/
      Gamma[#["Alpha"]+#["Beta"]]&/@regular]+
    Total[#["Coefficient"]sourceEndpointEulerFinitePart[#["Beta"],-#["Alpha"]]&/@left]+
    Total[#["Coefficient"]sourceEndpointEulerFinitePart[#["Alpha"],-#["Beta"]]&/@right];
  <|"Expression"->value,"ConvergenceDomain"->convergence|>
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
  <|"Expression"->value,"ConvergenceDomain"->convergence|>
];
