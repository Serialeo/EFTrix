(* Multiple polylogarithms of one variable,
     G(0^n; x) = Log[x]^n/n!,  G(a, w; x) = Integrate[G(w; t)/(t - a), {t, 0, x}],
   written mplG[w, x], with letters free of x; a letter on the path is
   a - I 0 (the path passes above it). Products are shuffles. The
   primitive from 0 of a rational function of x whose denominator factors
   into linear factors, times an MPL of x, is again such a combination;
   every boundary value is the finite part of the asymptotic expansion at
   that endpoint (the coefficient of the zeroth power with Log -> 0), so the
   integral over (0, 1) of a convergent integrand is the difference of the
   finite parts of its primitive. Values at 1 with letters depending on
   another variable y become MPLs of y by the total differential
     dG(a_1..a_n; a_0) = Sum[G(.. a_i omitted ..)(dlog(a_(i-1) - a_i) - dlog(a_(i+1) - a_i))],
   a_0 = 1, a_(n+1) = 0, integrated from y = 0 with the regularized limit
   there as the constant (mplRegularLimit); a difference with a factor of
   higher degree in y is admitted when its terms cancel in the sum over the
   words of the expression (mplFibrate). Values with letters 0 and 1
   are multiple zeta values
     zeta(s1,..,sk) = Sum[1/(n1^s1 .. nk^sk), n1 > .. > nk > 0],
   G(0^(s1-1) 1 .. 0^(sk-1) 1; 1) = (-1)^k zeta(s1,..,sk),
   reduced to products of single zeta values by the finite double shuffle
   and Hoffman relations, which give them all up to weight 7; values with
   letters in {0, ±1}, {0, 1, 2} or {0, 1/2, 1} are written as standard
   constants through harmonic polylogarithms at 1 (mplStandard). Components
   carrying mplGlue[..] are pieces glued along their first variable z,
   integrated piecewise at their breakpoints (mplGlueStep).

   A variable declared on the half-line ("HalfLine" in $mplDomains, the
   unit interval otherwise) is integrated over (0, Infinity). Its letters
   are the negative roots of polynomials with coefficients of one sign, off
   the path. The value at infinity is the regularized limit
     mplG[w, Infinity] = G(w; x) at x -> Infinity with Log[x] -> 0,
   a multiplicative operation; its expansion there follows from
   x = 1/s, d/ds G(a, w; 1/s) = (-1/s + 1/(s - 1/a)) G(w; 1/s)
   (mplSeriesInfinity). Its letters fibrate by the same total differential
   with no a_0 term, so only differences of letters and the letters
   themselves enter. The regularized limit at y -> 0 of a value at
   infinity splits the path at the scales y^k of its letters: on each
   scale the letters of that order keep their leading coefficient, the
   smaller ones are 0, and a larger one makes the part vanish
   (mplRegularLimitInfinity). Numeric values at infinity are values at 1
   of the inverted word (mplValueInfinity). *)
ClearAll[mplShuffle,mplShufflePositions,mplShuffleWords,mplShufflePower,mplFactors,mplAlgebraicNormalize,mplRationalValue,mplLog,mplNormal,mplSeries0,mplPowerLogIntegral,mplMappedFinitePart,mplFinite0,mplSeries1,mplFinite1,mplEndpointCorrection,mplValue1,
  mplValueInfinity,mplSeriesInfinity,mplFiniteInfinity,mplShapeValueInfinity,mplRegularLimitInfinity,
  mplPolynomialJet,mplPolynomialExpandedQ,mplPolynomialPoleJet,mplReciprocalJet,mplReversePolynomial,mplLinearParts,mplRationalNormalize,mplPoleScale,mplPolynomialPoleValue,mplApartReadyQ,
  mplLinearApart,mplPolynomialDivisibleQ,mplNonlinearSimplePoleQ,mplPrimitive,mplBasisParts,mplBasisExpression,mplComponent,mplIntegrate,mplIntegrateStep,mplIntegrateStepValue,mplGlueStep,mplWordAt,mplGlue,mplSpurious,mplConicMap,mplQuadraticCovers,mplIntegrateVariable,mplShapeKey,mplShapeIntegral,mplShapeValue,mplPoleMoment,mplLinearFactors,mplLeading,mplRegularLimit,mplRegularShuffle,mplRegularLarge,mplFibrate,mplFibrateWord,mplConstant,
  mplComposition,mplCompositionWord,mplStuffle,mplHoffman,mplMZVTable,mplMZVReduce,mplStandard,mplStandardValue,mplConjugate,mplConjugateCoefficients,$mplIntegrals,$mplCoordinateMaps,$mplFinalIntegration,$mplDomains,
  mplFibrationCached,$mplFibrationCache,$mplAlgebraicValues,$mplStepResults];
$mplIntegrals=None;
$mplAlgebraicValues=None;
$mplStepResults=None;
$mplCoordinateMaps=<||>;
$mplFinalIntegration=False;
$mplDomains=<||>;

mplG[{},_] := 1;

(* Factor over the existing constant field first. Univariate factors split
   over algebraic constants. A multivariate quadratic whose discriminant
   is a constant times a polynomial square splits by the quadratic formula.
   Retain that square from the discriminant factorization: sending the whole
   polynomial back to FactorList over its new constant root repeats an
   already solved factorization as a much larger algebraic-extension problem.
   Local helper definitions are explicitly released when a call ends: their
   DownValues otherwise retain the generated symbols and captured data. *)
mplFactors[p_] := Module[{polynomial=p,extensions,field,factors,factor,split},
 WithCleanup[
  factor[q_,field_] := With[{result=FactorList[q,Extension->field]},
    If[MatchQ[result,_FactorList|$Failed|_Failure],
      Throw[Failure["PolynomialFactorizationFailed",<|"Input"->q,"Result"->result|>],mplFactors]];result];
  extensions=DeleteDuplicates@Cases[p,a:(_Power|_Root|_AlgebraicNumber|_Complex)/;
    NumericQ[a]&&FreeQ[a,_Real]&&TrueQ[Element[a,Algebraics]],{0,Infinity}];
  (* Many different Root expressions can belong to the same small number
     field. Express them in one primitive element before factorization;
     otherwise the extension algorithm repeatedly adjoins equivalent roots. *)
  If[extensions=!={},field=ToNumberField[extensions];
    polynomial=polynomial/.Thread[extensions->field];
    extensions=DeleteDuplicates@Cases[field,AlgebraicNumber[root_,_]:>root,{0,Infinity}]];
  split[q_] := Module[{variables=Variables[q],df,odd,constant,square,cs,linear,content,left,right,normalize},WithCleanup[
    If[Length[variables]<=1,Return[factor[q,All]]];
    normalize[r_] := Total[Map[Function[cr,RootReduce[Last[cr]] Times@@MapThread[Power,{variables,First[cr]}]],
      CoefficientRules[Expand[r],variables]]];
    Do[If[Exponent[q,v]===2,
      df=factor[Discriminant[q,v],extensions];odd=First/@Select[df,OddQ[Last[#]]&];
      If[AllTrue[odd,FreeQ[#,Alternatives@@variables]&],
        constant=Times@@(First[#]^Last[#]&/@Select[df,FreeQ[First[#],Alternatives@@variables]&]);
        square=Times@@(First[#]^(Last[#]/2)&/@Select[df,!FreeQ[First[#],Alternatives@@variables]&]);
        cs=CoefficientList[q,v];linear=normalize[2cs[[3]] v+cs[[2]]+RootReduce[Sqrt[constant]] square];
        content=PolynomialGCD@@CoefficientList[linear,v];
        left=normalize[Together[linear/content]];right=normalize[Together[PolynomialQuotient[q,left,v]]];
        Return[{{left,1},{right,1}},Module]]],{v,variables}];
    {{q,1}},Clear[normalize]]];
  factors=Flatten[Map[Function[pe,{First[#],Last[#] Last[pe]}&/@split[First[pe]]],
    factor[polynomial,extensions]],1];
  List@@@Normal[GroupBy[factors,First->Last,Total]],Clear[factor,split]]
];

(* Exact algebraic numbers have a common representation before comparing
   letters or subtracting poles; different radical expressions may coincide. *)
mplRationalValue[p_] := With[{r=Together[p]},If[FreeQ[r,_Real],
  If[AssociationQ[$mplAlgebraicValues],
    Lookup[$mplAlgebraicValues,Key[r],$mplAlgebraicValues[r]=Together[RootReduce[r]]],Together[RootReduce[r]]],r]];

(* Reduce exact algebraic coefficients before rational normalization can
   distribute them through large parameter polynomials. Rational-only
   expressions need no number-field reduction. *)
mplAlgebraicNormalize[e_] := If[
  FreeQ[e,_Root|_AlgebraicNumber|_Complex|Power[_?NumericQ,_Rational]],e,
  If[AssociationQ[$mplAlgebraicValues],
    Lookup[$mplAlgebraicValues,Key[{"Coefficient",e}],$mplAlgebraicValues[{"Coefficient",e}]=RootReduce[e]],RootReduce[e]]];

(* The shuffles depend only on the lengths: they are computed once on
   positions and filled with the letters, so no letter enters a cache. *)
mplShuffle[u_List,v_List] := With[{letters=Join[u,v]},
  Map[letters[[#]]&,mplShufflePositions[Length[u],Length[v]]]];
mplShufflePositions[m_Integer,n_Integer] := mplShufflePositions[m,n] =
  mplShuffleWords[Range[m],m+Range[n]];
mplShuffleWords[{},v_List] := {v};
mplShuffleWords[u_List,{}] := {u};
mplShuffleWords[u_List,v_List] := mplShuffleWords[u,v] = Join[Prepend[#,First[u]]&/@mplShuffleWords[Rest[u],v],
  Prepend[#,First[v]]&/@mplShuffleWords[u,Rest[v]]];

(* The logarithm of a positive rational function of x, the sum of the
   logarithms of the absolute values of its factors; a linear factor c + d x
   without zero in (0, 1) gives Log[Abs[c]] + G(-c/d; x), or Log[Abs[d]] +
   G(0; x) when c = 0. Factor over exact algebraic constants; a factor
   still of higher degree in x stays. *)
mplLog[p_,x_Symbol] := With[{r=Together[p]},
  Total[Map[Function[pe,With[{f=pe[[1]],m=pe[[2]]},m Which[
      FreeQ[f,x] || Exponent[f,x]>1,Log[Abs[f]],
      (f/.x->0)===0,Log[Abs[Coefficient[f,x]]]+mplG[{0},x],
      True,Log[Abs[f/.x->0]]+mplG[{mplRationalValue[-(f/.x->0)/Coefficient[f,x]]},x]]]],
    Join[mplFactors[Numerator[r]],{#[[1]],-#[[2]]}&/@mplFactors[Denominator[r]]]]]];

(* The n-th shuffle power of a word as word -> multiplicity, equal words
   merged after every factor. *)
mplShufflePower[u_List,n_Integer] := Nest[Function[counts,
  Merge[KeyValueMap[Function[{w,m},m Counts[mplShuffle[w,u]]],counts],Total]],<|u->1|>,n-1];

(* Products of MPLs of x become sums of single MPLs; logarithms of positive
   functions of x, or of absolute values, become MPLs of x (mplLog). *)
mplNormal[e_,x_Symbol] := Module[{f=Expand[e/.Log[p_]/;!FreeQ[p,x]:>mplLog[p/.Abs[a_]:>a,x]]},
  f=Expand[f/.Power[mplG[u_,x],n_Integer/;n>1]:>Total[KeyValueMap[#2 mplG[#1,x]&,mplShufflePower[u,n]]]];
  FixedPoint[Expand[#/.mplG[u_,x] mplG[v_,x]:>Total[mplG[#,x]&/@mplShuffle[u,v]]]&,f]];

(* Expansion of G(w; t) at t -> 0 to order t^n as a polynomial in t = mplT
   and l = mplL standing for Log[t]. *)
mplPowerLogIntegral[i_Integer,j_Integer] := mplT^i Sum[(-1)^(j-k) j!/k! mplL^k/i^(j-k+1),{k,0,j}];
mplSeries0[{},_Integer] := 1;
mplSeries0[w_List,n_Integer] := mplSeries0[w,n] = Module[{inner,terms,a=First[w]},
  If[DeleteDuplicates[w]==={0},Return[mplL^Length[w]/Length[w]!]];
  inner=mplSeries0[Rest[w],n];
  terms=Select[Flatten[Table[{i,j,Coefficient[Coefficient[inner,mplT,i],mplL,j]},{i,0,n},{j,0,Length[w]}],1],#[[3]]=!=0&];
  Expand@Total@Map[Function[term,Module[{i=term[[1]],j=term[[2]],c=term[[3]]},
    If[a===0,
      If[i===0,c mplL^(j+1)/(j+1),c mplPowerLogIntegral[i,j]],
      (* 1/(t - a) = -Sum[t^m/a^(m+1)] *)
      -c Total[Table[mplPowerLogIntegral[i+m+1,j]/a^(m+1),{m,0,n-i-1}]]]]],terms]
];

(* Finite part at x -> 0: each MPL is expanded to the order of the pole of
   its coefficient, and Log[x] -> 0. Combine each word's rational
   coefficient before expanding at the endpoint: a sum of partial
   fractions can be much larger than its reduced rational function. *)
(* If u = phi(t) = t^k h(t), h(0)>0, the coefficient of u^0 Log[u]^0
   in a Laurent-log expression P is
     Res_t P(t, -Log[h(t)]/k) phi'(t)/phi(t) / k.
   This transports both power and logarithmic terms without inverting a
   series; ramified endpoints and non-unit endpoint slopes are included. *)
mplMappedFinitePart[p_,t_Symbol,l_Symbol,map_] := Module[{phi=Together[map],k,unit},
  If[phi===t,Return[SeriesCoefficient[p/.l->0,{t,0,0}]]];
  k=Exponent[Numerator[phi],t,Min]-Exponent[Denominator[phi],t,Min];
  unit=Cancel[phi/t^k];
  SeriesCoefficient[(p/.l->-Log[unit]/k) D[phi,t]/phi,{t,0,-1}]/k
];

mplFinite0[e_,x_Symbol] := Module[{f=mplNormal[e,x],groups,map=Lookup[$mplCoordinateMaps,x,x]},
  groups=GroupBy[If[Head[f]===Plus,List@@f,{f}],Cases[{#},mplG[w_,x]:>w,{0,Infinity}]&,Together[Total[#]/.mplG[_,x]->1]&];
  Total@KeyValueMap[Function[{words,r},Module[{order},
    order=Max[0,-Replace[Series[r,{x,0,0}],{s_SeriesData:>s[[4]],_->0}]];
    mplMappedFinitePart[(r/.x->mplT) If[words==={},1,mplSeries0[First[words],order]],
      mplT,mplL,map/.x->mplT]]],
    groups]
];

(* The value at 1, the finite part where the first letter is 1. *)
mplValue1[{}] := 1;
mplValue1[w_List] := mplValue1[w] = Module[{m,others},
  Which[
    DeleteDuplicates[w]==={0},0,
    First[w]===1,
      m=LengthWhile[w,#===1&];
      others=DeleteCases[mplShuffle[{1},Rest[w]],w];
      -Total[mplValue1/@others]/m,
    True,mplConstant[w]]
];

(* Expansion of G(w; x) at x -> 1 to order (1 - x)^n as a polynomial in
   s = mplS = 1 - x and m = mplM standing for Log[1 - x]:
   G(a, w; x) = G(a, w; 1) - Integrate[G(w; t)/(t - a), {t, x, 1}]. *)
mplSeries1[{},_Integer] := 1;
mplSeries1[w_List,n_Integer] := mplSeries1[w,n] = Module[{inner,terms,a=First[w],integral},
  inner=mplSeries1[Rest[w],n];
  terms=Select[Flatten[Table[{i,j,Coefficient[Coefficient[inner,mplS,i],mplM,j]},{i,0,n},{j,0,Length[w]}],1],#[[3]]=!=0&];
  (* Integrate[(1 - t)^p Log[1 - t]^j, {t, x, 1}] for p >= 0 *)
  integral[p_,j_] := mplPowerLogIntegral[p+1,j]/.{mplT->mplS,mplL->mplM};
  Expand[mplValue1[w]-Total@Map[Function[term,Module[{i=term[[1]],j=term[[2]],c=term[[3]]},
    If[a===1,
      (* 1/(t - 1) = -1/(1 - t) *)
      If[i===0,-c mplM^(j+1)/(j+1),-c integral[i-1,j]],
      c Total[Table[integral[i+m,j]/(1-a)^(m+1),{m,0,n-i}]]]]],terms]]
];

(* At the upper end the original cutoff is 1 - phi(1 - s). *)
mplFinite1[e_,x_Symbol] := Module[{f=mplNormal[e,x],groups,map=Lookup[$mplCoordinateMaps,x,x]},
  groups=GroupBy[If[Head[f]===Plus,List@@f,{f}],Cases[{#},mplG[w_,x]:>w,{0,Infinity}]&,Total[#]/.mplG[_,x]->1&];
  Total@KeyValueMap[Function[{words,r},Module[{order,local=Together[r/.x->1-mplS],endpoint},
    order=Max[0,-Replace[Series[local,{mplS,0,0}],{s_SeriesData:>s[[4]],_->0}]];
    endpoint=local If[words==={},1,mplSeries1[First[words],order]];
    mplMappedFinitePart[endpoint,mplS,mplM,1-(map/.x->1-mplS)]]],
    groups]
];

(* The regularized value at infinity. Trailing zeros are moved out by the
   shuffle with {0}, G(0; x) -> 0. With numeric letters and a last letter
   not 0, G(w; x) = G(w/x; 1), the limit of letters tending to 0
   (mplRegularLimit); other letters stay a value mplG[w, Infinity]. *)
mplValueInfinity[{}] := 1;
mplValueInfinity[w_List] := mplValueInfinity[w] = Which[
  DeleteDuplicates[w]==={0},0,
  Last[w]===0,With[{shuffles=mplShuffle[Most[w],{0}]},
    -Total[mplValueInfinity/@DeleteCases[shuffles,w]]/Count[shuffles,w]],
  AllTrue[w,NumericQ],With[{s=Unique["mplInverse"]},mplRegularLimit[s #&/@w,s]],
  True,mplG[w,Infinity]];

(* Expansion of G(w; x) at x -> Infinity to order s^n, s = mplT = 1/x,
   l = mplL standing for Log[s] = -Log[x]:
   G(a, w; 1/s) = G(a, w; Infinity) + Integrate[(-1/t + 1/(t - 1/a)) G(w; 1/t), {t, 0, s}],
   1/(t - 1/a) = -Sum[a^(m+1) t^m], and -1/t alone for a = 0. *)
mplSeriesInfinity[{},_Integer] := 1;
mplSeriesInfinity[w_List,n_Integer] := mplSeriesInfinity[w,n] = Module[{inner,terms,a=First[w]},
  inner=mplSeriesInfinity[Rest[w],n];
  terms=Select[Flatten[Table[{i,j,Coefficient[Coefficient[inner,mplT,i],mplL,j]},{i,0,n},{j,0,Length[w]}],1],#[[3]]=!=0&];
  Expand[mplValueInfinity[w]+Total@Map[Function[term,Module[{i=term[[1]],j=term[[2]],c=term[[3]]},
    -c If[i===0,mplL^(j+1)/(j+1),mplPowerLogIntegral[i,j]]-
      If[a===0,0,c Total[Table[a^(m+1) mplPowerLogIntegral[i+m+1,j],{m,0,n-i-1}]]]]],terms]]
];

(* Finite part at x -> Infinity, the cutoff x = 1/s: each word is expanded
   to the order of the growth of its coefficient, and Log[s] -> 0. *)
mplFiniteInfinity[e_,x_Symbol] := Module[{f=mplNormal[e,x],groups},
  groups=GroupBy[If[Head[f]===Plus,List@@f,{f}],Cases[{#},mplG[w_,x]:>w,{0,Infinity}]&,Total[#]/.mplG[_,x]->1&];
  Total@KeyValueMap[Function[{words,r},Module[{local=Together[r/.x->1/mplT],order},
    order=Max[0,-Replace[Series[local,{mplT,0,0}],{s_SeriesData:>s[[4]],_->0}]];
    SeriesCoefficient[(local If[words==={},1,mplSeriesInfinity[First[words],order]])/.mplL->0,{mplT,0,0}]]],
    groups]
];

(* Truncated polynomial Taylor coefficients are formed through sums,
   products and nonnegative powers. Only the required pole order is kept;
   the polynomials in the other variables need not be expanded. *)
mplPolynomialJet[e_,x_,a_,m_Integer] := Module[{go,multiply,power,unit=PadRight[{1},m+1]},
 WithCleanup[
 multiply[u_,v_] := Table[Sum[u[[j+1]] v[[k-j+1]],{j,0,k}],{k,0,m}];
 power[u_,n_] := Module[{r=unit,b=u,k=n},While[k>0,If[OddQ[k],r=multiply[r,b]];k=Quotient[k,2];If[k>0,b=multiply[b,b]]];r];
 go[q_] := Which[FreeQ[q,x],PadRight[{q},m+1],q===x,PadRight[Take[{a,1},UpTo[m+1]],m+1],
  Head[q]===Plus,Total[go/@(List@@q)],Head[q]===Times,Fold[multiply,unit,go/@(List@@q)],
  Head[q]===Power&&IntegerQ[q[[2]]]&&q[[2]]>=0,power[Together/@go[q[[1]]],q[[2]]],True,Throw[None,mplLinearParts]];
 go[e],Clear[go,multiply,power]]
];
mplReciprocalJet[h_List] := Module[{inverse=ConstantArray[0,Length[h]]},
 inverse[[1]]=1/First[h];
 Do[inverse[[k+1]]=-Sum[h[[j+1]] inverse[[k-j+1]],{j,1,k}]/First[h],{k,1,Length[h]-1}];inverse
];
mplReversePolynomial[e_,x_,t_] := Module[{go},
 WithCleanup[
 go[q_] := Which[FreeQ[q,x],{0,q},q===x,{1,1},
  Head[q]===Times,With[{ps=go/@(List@@q)},{Total[First/@ps],Times@@(Last/@ps)}],
  Head[q]===Plus,With[{ps=go/@(List@@q)},With[{d=Max[First/@ps]},{d,Total[t^(d-First[#]) Last[#]&/@ps]}]],
  Head[q]===Power&&IntegerQ[q[[2]]]&&q[[2]]>=0,With[{p=go[q[[1]]]},{q[[2]] First[p],Last[p]^q[[2]]}],
  True,Throw[None,mplLinearParts]];
 go[e],Clear[go]]
];
(* An expanded polynomial in x needs no expansion of its coefficient field.
   Sparse coefficients are shared by all poles of this rational term. *)
mplPolynomialExpandedQ[e_,x_] := AllTrue[If[Head[e]===Plus,List@@e,{e}],
 Function[t,AllTrue[If[Head[t]===Times,List@@t,{t}],
   FreeQ[#,x] || #===x || Head[#]===Power && #[[1]]===x &&
     IntegerQ[#[[2]]] && #[[2]]>=0&]]];

(* Homogeneous sparse Horner evaluation at a=P/Q. Each Taylor coefficient
   has one denominator Q^degree; monomials do not separately expand at the
   rational pole and then repeatedly combine their denominators. *)
mplPolynomialPoleJet[coefficients_List,point_,order_Integer] := Module[{p=Numerator[point],q=Denominator[point],terms,degree,previous,h},
 Table[terms=Select[coefficients,First[First[#]]>=j&];
 If[terms==={},0,
 terms=({First[First[#]]-j,Binomial[First[First[#]],j]Last[#]}&/@terms);
 terms=Reverse@SortBy[terms,First];degree=terms[[1,1]];previous=degree;h=terms[[1,2]];
 Do[h=h p^(previous-term[[1]])+term[[2]]q^(degree-term[[1]]);previous=term[[1]],{term,Rest[terms]}];
 Together[mplAlgebraicNormalize[If[previous===0,h,h p^previous]/q^degree]]],{j,0,order}]];

(* At a pole a of order m, d(x)=(x-a)^m h(x). The Taylor coefficients
   of h are coefficients m through 2m-1 of the original denominator at a.
   Inverting this jet avoids products of differences with every other
   algebraic root, and stays in the field of a and the input coefficients.
   The polynomial part uses the original denominator's jet at infinity. *)
mplLinearParts[r_,x_] := Catch[Module[{terms=If[Head[r]===Plus,List@@r,{r}],reaped,n,d,fl,poles,bases,powers,roots,orders,cs,co,m,a,rev,denrev,k,v,coefficients},
 reaped=Reap[Do[
  n=Numerator[t];d=Denominator[t];If[!PolynomialQ[d,x],Throw[None,mplLinearParts]];
  coefficients=If[mplPolynomialExpandedQ[n,x],CoefficientRules[n,{x}],None];
  fl=mplFactors[d];poles=Select[fl,!FreeQ[First[#],x]&];
  If[!AllTrue[poles,Exponent[First[#],x]===1&],Throw[None,mplLinearParts]];
  bases=First/@poles;powers=Last/@poles;
  roots=mplRationalValue[-Coefficient[#,x,0]/Coefficient[#,x]]&/@bases;
  orders=Merge[MapThread[Rule,{roots,powers}],Total];roots=Keys[orders];powers=Values[orders];
  Do[
   m=powers[[i]];a=roots[[i]];cs=If[coefficients===None,mplRationalNormalize[mplPolynomialJet[n,x,a,m-1]],
     mplPolynomialPoleJet[coefficients,a,m-1]];
   co=mplReciprocalJet[mplRationalNormalize[Drop[mplPolynomialJet[d,x,a,2m-1],m]]];
   cs=Table[Sum[cs[[l+1]] co[[j-l+1]],{l,0,j}],{j,0,m-1}];
   Do[Sow[{{"pole",a,m-j},cs[[j+1]]}],{j,0,m-1}],{i,Length[roots]}];
  rev=mplReversePolynomial[n,x,v];denrev=mplReversePolynomial[d,x,v];k=First[rev]-First[denrev];
  If[k>=0,
   cs=mplPolynomialJet[Last[rev],v,0,k];
   co=mplReciprocalJet[mplPolynomialJet[Last[denrev],v,0,k]];
   cs=Table[Sum[cs[[l+1]] co[[j-l+1]],{l,0,j}],{j,0,k}];
   Do[Sow[{{"poly",k-j},cs[[j+1]]}],{j,0,k}]],{t,terms}]][[2]];
 If[reaped==={},<||>,GroupBy[First[reaped],First->Last,Total]]
],mplLinearParts];

(* Repeated subexpressions share a normalized value under an integer id.
   Normalize sums, preserving products until their common factors cancel. *)
mplRationalNormalize[expressions_List] := Module[{ids=<||>,values=<||>,count=0,norm},
 WithCleanup[
 norm[q_] := Module[{id,value,product,part},
  If[AtomQ[q] || !MemberQ[{Plus,Times,Power},Head[q]] || Head[q]===Power && !IntegerQ[q[[2]]],Return[q]];
  id=Lookup[ids,Key[q],0];If[id>0,Return[values[id]]];id=++count;ids[q]=id;
  value=Switch[Head[q],
    Plus,Together[Total[norm/@(List@@q)]],
    Times,product=1;Do[part=norm[f];If[part===0,product=0;Break[]];product*=part,{f,List@@q}];product,
    Power,norm[q[[1]]]^q[[2]]];
  values[id]=value;value];
 Together[norm[mplAlgebraicNormalize[#]]]&/@expressions,Clear[norm,ids,values,count]]
];

mplPoleScale[key_] := If[First[key]==="pole",Denominator[key[[2]]]^key[[3]],1];
mplPolynomialPoleValue[parts_Association,x_] := Total@KeyValueMap[If[First[#1]==="pole",#2/(Denominator[#1[[2]]] x-Numerator[#1[[2]]])^#1[[3]],#2 x^#1[[2]] ]&,parts];
mplApartReadyQ[r_,x_] := AllTrue[If[Head[r]===Plus,List@@r,{r}],Function[q,
 PolynomialQ[q,x]||With[{fs=Select[If[Head[q]===Times,List@@q,{q}],!FreeQ[#,x]&]},
 MatchQ[fs,{Power[b_,k_Integer?Negative]/;PolynomialQ[b,x]&&Exponent[b,x]===1}]]]];

(* 线性极点统一用局部 Taylor 系数分解；输入含嵌套分式时先通分，
   仍复用同一路径。已展开的多变量分子也可能使通用 Apart 很慢，
   因此分解算法不再由分子的展开形式决定。已分解的项直接返回。 *)
mplLinearApart[r_,x_Symbol] := Module[{local,rat},
 If[mplApartReadyQ[r,x],Return[r]];
 local=mplLinearParts[r,x];
 If[local===None,
   rat=Together[r];
   If[rat=!=r,local=mplLinearParts[rat,x]]];
 If[!AssociationQ[local],Return[None]];
 mplPolynomialPoleValue[AssociationThread[Keys[local],
   mplRationalNormalize[MapThread[Times,{mplPoleScale/@Keys[local],Values[local]}]]],x]
];

(* Divisibility over the parameter field needs only a zero remainder.
   Fraction-free division keeps parameter coefficients polynomial rather
   than repeatedly cancelling rational functions in the leading coefficient.
   Algebraic constants are reduced before deciding whether it is zero. *)
mplPolynomialDivisibleQ[n_,q_,x_Symbol] := Module[{cs=CoefficientList[n,x],qs=CoefficientList[q,x],k,lc,top,variables},
  k=Length[qs]-1;lc=Last[qs];
  Do[top=Last[cs];cs=Expand[lc #]&/@Most[cs];
    Do[cs[[m-k+j+1]]=Expand[cs[[m-k+j+1]]-top qs[[j+1]]],{j,0,k-1}],
    {m,Length[cs]-1,k,-1}];
  variables=DeleteCases[Variables[{n,q}],x];
  AllTrue[cs,AllTrue[Last/@CoefficientRules[#,variables],RootReduce[#]===0&]&]
];

(* A surviving simple pole of an irreducible nonlinear factor cannot be
   the derivative of a rational function. Its primitive needs a logarithm
   outside the current linear-letter form. Decide this before full Apart;
   repeated factors still reach rational integration, since their rational
   primitives can cancel without introducing any new logarithm. *)
mplNonlinearSimplePoleQ[r_,x_Symbol] := Module[{n=Numerator[r],d=Denominator[r],poles},
  If[!PolynomialQ[n,x] || !PolynomialQ[d,x],Return[False]];
  poles=SortBy[Select[mplFactors[d],Last[#]===1 && Exponent[First[#],x]>1&],LeafCount];
  AnyTrue[poles,!mplPolynomialDivisibleQ[n,First[#],x]&]
];

(* The primitive from 0 of a combination of rational functions of x, whose
   denominators factor into linear factors, times MPLs of x: the simple
   poles give MPLs of one more letter; the rest is integrated by parts.
   Throw[$Failed] for another dependence on x. *)
mplPrimitive[e_,x_Symbol] := Module[{f=mplNormal[e,x],groups},
  groups=GroupBy[If[Head[f]===Plus,List@@f,{f}],Cases[{#},mplG[w_,x]:>w,{0,Infinity}]&,Total[#]/.mplG[_,x]->1&];
  Expand@Total@KeyValueMap[Function[{words,r},Module[{w=If[words==={},{},First[words]],parts,rat,simple,rest,restPrimitive},
    parts=mplLinearApart[r,x];If[parts===None,
      rat=Together[r];If[w==={} && mplNonlinearSimplePoleQ[rat,x],Throw[$Failed,mplPrimitive]];
      parts=Apart[rat,x]];
    parts=If[Head[parts]===Plus,List@@parts,{parts}];
    If[!AllTrue[parts,PolynomialQ[Numerator[#],x] && PolynomialQ[Denominator[#],x]&],Throw[$Failed,mplPrimitive]];
    simple=Select[parts,Exponent[Denominator[#],x]===1 && FreeQ[Numerator[#],x]&];
    rest=Total[Complement[parts,simple]];
    restPrimitive=If[rest===0,0,Integrate[rest,x]];
    If[!FreeQ[restPrimitive,_Integrate] ||
      !FreeQ[restPrimitive,(Log|ArcTan|RootSum)[a___]/;!FreeQ[{a},x]],Throw[$Failed,mplPrimitive]];
    Total[Map[Function[term,With[{den=Factor[Denominator[term]]},With[{root=x/.First@Solve[den==0,x]},
      Together[term*(x-root)] mplG[Prepend[w,root],x]]]],simple]]+
    If[restPrimitive===0,0,
      If[w==={},restPrimitive-mplFinite0[restPrimitive,x],
        restPrimitive mplG[w,x]-mplFinite0[restPrimitive mplG[w,x],x]-
          mplPrimitive[restPrimitive/(x-First[w]) mplG[Rest[w],x],x]]]]],groups]
];

(* Collect only the MPL/logarithm basis. Rational subexpressions remain
   coefficients throughout products and positive integer powers, so large
   parameter and spatial polynomials are not expanded just to normalize
   a logarithm or shuffle a word. *)
mplBasisParts[e_] := Module[{go,multiply,patt=_mplG|_Log|_mplComponent},
 WithCleanup[
 multiply[a_,b_] := Merge[Flatten[Outer[Function[{p,q},First[p] First[q]->Last[p] Last[q]],Normal[a],Normal[b],1]],Total];
 go[q_] := Which[
  FreeQ[q,patt],<|1->q|>,
  Head[q]===Times,Fold[multiply,<|1->1|>,go/@(List@@q)],
  Head[q]===Plus,Merge[go/@(List@@q),Total],
  Head[q]===Power && IntegerQ[q[[2]]] && q[[2]]>0,
   With[{a=go[q[[1]]]},Nest[multiply[#,a]&,<|1->1|>,q[[2]]]],
  True,Association[q->1]];
 Select[go[e],#=!=0&],Clear[go,multiply]]
];

(* Equal scalar coefficients remain shared by their basis elements. *)
mplBasisExpression[parts_Association] := Total[KeyValueMap[#1 Total[#2]&,
  GroupBy[Normal[Select[parts,#=!=0&]],Last->First]]];

(* Independent components share the integration. Quadratic letters give
   rational covers of their discriminants in remaining coordinates. Each
   cover removes a non-square discriminant; already rationalized roots
   stay rational under further covers. All components, letters and the
   measure transform together. Compose maps to retain the original
   coordinate for endpoint finite parts. domains gives "HalfLine" for a
   variable on (0, Infinity); the others are on (0, 1). *)
mplIntegrate[components_List,vars_List,domains_Association:<||>] := Block[
  {$mplCoordinateMaps=AssociationThread[vars,vars],$mplStepResults=<||>,$mplDomains=domains},
  With[{value=mplIntegrateStep[Total[MapIndexed[mplComponent[First[#2]] #1&,components]],vars,False]},
    If[value===None,None,Table[Coefficient[value,mplComponent[i]],{i,Length[components]}]]]
];
mplIntegrateStep[e_,{},_] := e;
(* Independent covers can reach the same state in different orders. Share
   both values and form rejections within this one integration attempt. *)
mplIntegrateStep[e_,vars_List,fibrate_] := If[!AssociationQ[$mplStepResults],mplIntegrateStepValue[e,vars,fibrate],
  With[{key={e,vars,fibrate,$mplCoordinateMaps}},
    Lookup[$mplStepResults,Key[key],$mplStepResults[key]=mplIntegrateStepValue[e,vars,fibrate]]]];
mplIntegrateStepValue[e_,vars_List,fibrate_] := Module[{x=First[vars],prepared,value,result,candidates,rules,maps,components,values,part},
  If[!FreeQ[e,_mplGlue],Return[mplGlueStep[e,vars,fibrate]]];
  prepared=If[TrueQ[fibrate],mplFibrate[e,x],e];
  If[prepared=!=None,
    value=Block[{$mplFinalIntegration=Length[vars]===1},mplIntegrateVariable[prepared,x]];
    If[value=!=$Failed,result=mplIntegrateStep[value,Rest[vars],True];If[result=!=None,Return[result]]]];
  (* Component markers are independent linear coefficients. If their joint
     form fails, each component uses the same remaining variable order and
     endpoint coordinates. Covers needed by other components cannot be a
     prerequisite for solving one component; do not impose a common cover
     on the union before the caller can try its next variable order. *)
  If[prepared===None || value===$Failed,
    components=SortBy[DeleteDuplicates@Cases[e,_mplComponent,{0,Infinity}],First];
    If[Length[components]>1,
      values=Table[part=mplIntegrateStep[Coefficient[e,c],vars,fibrate];
        If[part===None,Return[None,Module]];c part,{c,components}];
      Return[Total[values]]]];
  candidates=mplQuadraticCovers[If[prepared===None,e,prepared],x,vars];result=None;
  Do[rules=Normal[cover];
    maps=Association@Map[Function[r,First[r]->Together[Lookup[$mplCoordinateMaps,First[r],First[r]]/.r]],rules];
    result=Block[{$mplCoordinateMaps=Join[$mplCoordinateMaps,maps]},
      mplIntegrateStep[(Times@@(D[Last[#],First[#]]&/@rules)) (e/.rules),vars,fibrate]];
    If[result=!=None,Break[]],{cover,candidates}];
  result
];

(* 拼接片的第一步。最内变量 z 上各片按区间 (c_(k-1), c_k) 排列，
   余项 R_k 之和满足
     Sum[Integrate[R_k,{z,c_(k-1),c_k}]]
       = FP Integrate[R_m,{z,0,1}] + Sum[P[R_k - R_(k+1)](c_k), k < m],
   P 为正则原函数（mplPrimitive，Reg_0 P = 0）。各项正则化约定相同，
   R_m 延拓到其区间外即使含共振幂也精确抵消。乘 mplGlue["Full", z]
   的分量取第一项，乘 mplGlue["Interface", z, c] 的分量（相邻余项之差，
   主密度已相消）取正则原函数在 z = c 处的值；z 必须是第一积分变量，
   断点 c 只依赖其后的变量。 *)
mplGlueStep[e_,vars_List,fibrate_] := Module[{x=First[vars],marks,cuts,full,value,primitive},
  marks=DeleteDuplicates@Cases[e,_mplGlue,{0,Infinity}];
  cuts=Cases[marks,mplGlue["Interface",_,c_]:>c];
  If[TrueQ[fibrate] || !AllTrue[marks,#[[2]]===x&] ||
    !AllTrue[cuts,FreeQ[#,x] && SubsetQ[Rest[vars],Cases[{#},Alternatives@@vars,{0,Infinity}]]&],Return[None]];
  full=e/.{mplGlue["Interface",__]->0,mplGlue["Full",_]->1};
  value=Block[{$mplFinalIntegration=False},mplIntegrateVariable[full,x]];
  If[value===$Failed,Return[None]];
  Do[primitive=Catch[mplPrimitive[e/.{mplGlue["Full",_]->0,mplGlue["Interface",_,c]->1,mplGlue["Interface",__]->0},x],mplPrimitive];
    If[primitive===$Failed,Return[None,Module]];
    value+=Expand[primitive/.mplG[w_,x]:>mplWordAt[w,c]/.x->c],{c,cuts}];
  mplIntegrateStep[value,Rest[vars],True]
];

(* G(w; a) as a value at 1: G(w; a) = G(w/a; 1) when the last letter is
   not 0; trailing zeros are moved out by the shuffle with {0}. *)
mplWordAt[{},_] := 1;
mplWordAt[w_List,a_] := Which[
  DeleteDuplicates[w]==={0},Log[a]^Length[w]/Length[w]!,
  Last[w]=!=0,mplG[Together[#/a]&/@w,1],
  True,With[{shuffles=mplShuffle[Most[w],{0}]},
    (mplWordAt[Most[w],a] Log[a]-Total[mplWordAt[#,a]&/@DeleteCases[shuffles,w]])/Count[shuffles,w]]];

(* A real quadratic square class without an interior zero has a rational
   parametrization preserving the unit interval. The line through
   (0, sqrt(c)) with slope t on w^2 = a y^2 + b y + c gives
     y = (b - 2 sqrt(c) t)/(t^2 - a).
   Its endpoint slopes are b/(2 sqrt(c)) and sqrt(q(1))-sqrt(c).
   Interpolate between them. A zero at the base endpoint is handled by
   reflection; when both endpoints vanish use the rational cover of
   y(1-y). The sign of the square class has no effect on its cover. *)
mplConicMap[p_,y_Symbol] := Module[{q=Expand[p],a,b,c,end,mid,vertex,t0,t1,t,map},
  If[!PolynomialQ[q,y] || !MemberQ[{1,2},Exponent[q,y]] ||
    !AllTrue[CoefficientList[q,y],NumericQ[#]&&FreeQ[#,_Real]&&TrueQ[Im[#]==0]&],Return[None]];
  mid=Sign[q/.y->1/2];If[!MemberQ[{-1,1},mid],Return[None]];q=Expand[mid q];
  {c,b,a}=PadRight[CoefficientList[q,y],3];end=a+b+c;
  If[!TrueQ[c>=0&&end>=0],Return[None]];
  If[TrueQ[a>0],vertex=-b/(2a);
    If[TrueQ[0<vertex<1]&&!TrueQ[(q/.y->vertex)>0],Return[None]]];
  If[c===0,
    If[end===0,Return[y^2/(y^2+(1-y)^2)]];
    map=mplConicMap[q/.y->1-y,y];Return[Together[1-(map/.y->1-y)]]];
  t0=b/(2 Sqrt[c]);t1=Sqrt[end]-Sqrt[c];t=t0+(t1-t0)y;
  Together[(b-2 Sqrt[c] t)/(t^2-a)]
];

(* Quadratic factors of actual denominators, logarithms and letter
   differences supply discriminants. All letter pairs are included because
   deleting a letter creates new neighbours. After removing square factors,
   coordinate monomials use square covers; univariate quadratic square
   classes use mplConicMap. A later cover can rationalize another square
   class in the same remaining coordinate. *)
mplQuadraticCovers[e_,x_Symbol,vars_List] := Module[
  {remaining=Rest[vars],words,expressions,polynomials,quadratics,found,odd,q,involved,map},
  If[remaining==={},Return[{}]];
  words=DeleteDuplicates@Cases[e,mplG[w_List,1]:>w,{0,Infinity}];
  expressions=Join[
    Cases[e,Power[p_,k_Integer?Negative]/;!FreeQ[p,x]:>p,{0,Infinity}],
    Cases[e,Log[p_]/;!FreeQ[p,x]:>(p/.Abs[a_]:>a),{0,Infinity}],
    Join@@Map[Subtract@@#&/@Subsets[Join[{1},#,{0}],{2}]&,words]];
  polynomials=DeleteDuplicates@Flatten[Map[Function[q,With[{r=Together[q]},
    {Numerator[r],Denominator[r]}]],expressions],1];
  quadratics=DeleteDuplicates@Flatten[Map[Function[p,
    If[PolynomialQ[p,x],Select[First/@mplFactors[p],
      !FreeQ[#,x]&&PolynomialQ[#,x]&&Exponent[#,x]===2&],{}]],polynomials],1];
  found=Reap[Do[
    odd=First/@Select[mplFactors[Discriminant[p,x]],
      OddQ[Last[#]]&&!FreeQ[First[#],Alternatives@@remaining]&];
    If[odd=!={},
      If[AllTrue[odd,MemberQ[remaining,#]&],
        Sow[AssociationThread[odd,#^2&/@odd]],
        q=Times@@odd;involved=Select[remaining,!FreeQ[q,#]&];
        If[Length[involved]===1,
          map=mplConicMap[q,First[involved]];
          If[map=!=None,Sow[Association[First[involved]->map]]]]]],{p,quadratics}]][[2]];
  If[found==={},{},SortBy[DeleteDuplicates[First[found]],{Length,LeafCount}]]
];

(* Integral over the domain of x, (0, 1) or (0, Infinity) ($mplDomains),
   of a convergent combination. Keep rational
   blocks intact while distributing the logarithm/MPL factors, and move
   factors free of x into their coefficients. Equal blocks share one
   partial-fraction decomposition before their logarithms are normalized;
   factored blocks reach it without a common denominator.
   This avoids forming a common denominator separately for every word.
   Blocks outside the linear-pole form are combined by normalized word
   before retrying: their nonlinear denominators may cancel across blocks.
   All resulting kernels are combined before constructing primitives and
   taking finite parts. Parameter coefficients stay outside this work.
   Where $mplIntegrals is an association, each distinct shape is integrated
   once, shared by all calls and keyed by shape, domain and endpoint coordinate. $Failed when a
   primitive is not of this form. *)
mplIntegrateVariable[e_,x_Symbol] := Block[{$mplAlgebraicValues=<||>},Catch[Module[{factors,parts,groups,kernelPairs,kernels,monomials,output,multiply,go,splitRat,basisPairs,emit,unresolved,pieces,
    nonlinearLogQ,logPairs,normalize,coefficientNormalize,normalizationIds=<||>,normalizations=<||>,normalizationCount=0,patt=_mplG|_Log|_mplComponent},
 WithCleanup[
  (* Different words and poles often carry the same rational coefficient.
     Each coefficient is normalized once in this integration; integer ids
     address its value, and both tables are released with the call. *)
  normalize[q_] := Module[{id=Lookup[normalizationIds,Key[q],0]},
    If[id===0,id=++normalizationCount;normalizationIds[q]=id;normalizations[id]=Together[mplAlgebraicNormalize[q]]];
    normalizations[id]];
  factors[t_] := If[Head[t]===Times,List@@t,{t}];
  splitRat[q_] := With[{fs=factors[q]},
    {Times@@Select[fs,!FreeQ[#,x]&],Times@@Select[fs,FreeQ[#,x]&]}];
  multiply[a_,b_] := Merge[Flatten[Outer[Function[{p,q},First[p] First[q]->Last[p] Last[q]],Normal[a],Normal[b],1]],Total];
  go[q_] := Which[
    FreeQ[q,patt],With[{p=splitRat[q]},Association[First[p]->Last[p]]],
    Head[q]===Times,Fold[multiply,<|1->1|>,go/@(List@@q)],
    Head[q]===Plus,Merge[go/@(List@@q),Total],
    Head[q]===Power&&IntegerQ[q[[2]]]&&q[[2]]>0,With[{a=go[q[[1]]]},Nest[multiply[#,a]&,<|1->1|>,q[[2]]]],
    True,<|1->q|>];
  parts=go[e];
  basisPairs[b_] := KeyValueMap[{#1,#2}&,Select[GroupBy[Flatten[KeyValueMap[Function[{word,c},
    KeyValueMap[Function[{w,a},{w,c a}],mplBasisParts[mplNormal[word,x]]]],mplBasisParts[b]],1],First->Last,Total],#=!=0&]];
  (* A residual logarithm depending on x fails mplPrimitive's polynomial
     numerator form test. Combine its coefficients before making that same
     form decision, without first decomposing unrelated rational kernels. *)
  nonlinearLogQ[b_] := !FreeQ[b,Log[p_]/;!FreeQ[p,x]];
  parts=KeyValueMap[Function[{r,b},{r,If[r===0||b===0,{},basisPairs[b]]}],parts];
  logPairs=Flatten[Map[Function[part,({First[#],First[part] Last[#]}&/@
    Select[Last[part],nonlinearLogQ[First[#]]&])],parts],1];
  If[AnyTrue[Values[GroupBy[logPairs,First->Last,Total]],normalize[#]=!=0&],Throw[$Failed,mplIntegrateVariable]];
  parts=({First[#],Select[Last[#],!nonlinearLogQ[First[#]]&]}&/@parts);
  (* 非线性有理块保留完整分子，使其有理原函数中的跨项相消先发生；
     已约化的线性极点与多项式仍按原快路拆分并共享积分核。 *)
  emit[pf_,bs_] := With[{terms=If[mplApartReadyQ[pf,x],If[Head[#]===Plus,List@@#,{#}]&[Expand[pf,x]],{pf}]},
    Join@@Map[Function[b,Map[Function[t,With[{p=splitRat[First[b] t]},
      {First[p],Last[p] Last[b]}]],terms]],bs]];
  pieces=Map[Function[part,With[{r=First[part],bs=Last[part]},
    If[bs==={},{{},{}},With[{pf=mplLinearApart[r,x]},
      If[pf===None,{{},({First[#],r Last[#]}&/@bs)},{emit[pf,bs],{}}]]]]],parts];
  kernelPairs=Join@@(First/@pieces);unresolved=Join@@(Last/@pieces);
  groups=GroupBy[unresolved,First->Last,normalize[Total[#]]&];
  kernelPairs=Join[kernelPairs,Join@@KeyValueMap[Function[{r,bases},If[r===0,{},With[{pf=mplLinearApart[r,x]},
    emit[If[pf===None,r,pf],({#,1}&/@bases)]]]],GroupBy[Normal[groups],Last->First]]];
  kernels=GroupBy[kernelPairs,First->Last,Total];
  (* The kernel coefficients and endpoint values are expanded in the
     MPL/log basis. Combine their scalar coefficients before multiplying
     the monomials, then cancel equal monomials across kernels. This keeps
     parameter polynomials compact for the next integration variable. *)
  (* After the last integration, scalar coefficients are already exact
     results. Keep their algebraic expressions instead of constructing a
     common number field for coefficients from independent poles. Form
     decisions and pole identities above still use normalize. *)
  coefficientNormalize[q_] := If[TrueQ[$mplFinalIntegration],q,normalize[q]];
  monomials[a_] := If[FreeQ[a,patt],<|1->coefficientNormalize[a]|>,
    GroupBy[Map[Function[t,With[{fs=factors[t]},
      {Times@@Select[fs,!FreeQ[#,patt]&],Times@@Select[fs,FreeQ[#,patt]&]}]],
      If[Head[a]===Plus,List@@a,{a}]],First->Last,coefficientNormalize[Total[#]]&]];
  output=Join@@KeyValueMap[Function[{shape,c},If[c===0,{},
    With[{left=Normal[monomials[c]],right=Normal[monomials[mplShapeIntegral[shape,x]]]},
      Flatten[Outer[Function[{u,v},{First[u] First[v],Last[u] Last[v]}],left,right,1],1]]]],kernels];
  (* 后续变量仍需积分时合并有理系数；最后一步直接合并等值项，
     避免为已经求出的代数常数构造庞大公共分母。 *)
  output=GroupBy[output,First->Last,If[TrueQ[$mplFinalIntegration],Total,normalize[Total[#]]&]];
  mplBasisExpression[output],Clear[factors,monomials,multiply,go,splitRat,basisPairs,emit,
    nonlinearLogQ,normalize,coefficientNormalize,normalizationIds,normalizations,normalizationCount]]],mplIntegrateVariable]];
(* The same kernel can have different finite parts in different original
   coordinates and domains, so the shape key includes its coordinate map
   and a half-line domain. *)
mplShapeKey[s_,x_Symbol] := With[{shape=s/.x->mplX,map=Lookup[$mplCoordinateMaps,x,x]},
  Which[Lookup[$mplDomains,x,"Unit"]==="HalfLine",{shape,"HalfLine"},
    map===x,shape,True,{shape,"CoordinateMap"->(map/.x->mplX)}]];
mplShapeIntegral[s_,x_Symbol] := With[{key=mplShapeKey[s,x],
    value=If[Lookup[$mplDomains,x,"Unit"]==="HalfLine",mplShapeValueInfinity,mplShapeValue]},
  If[AssociationQ[$mplIntegrals],Lookup[$mplIntegrals,Key[key],$mplIntegrals[key]=value[s,x]],value[s,x]]];
(* Repeated-pole moments I_m(a,w) of a word. For w = {b, tail},
   (m-1) I_m is the integral of G(tail;x)/((x-a)^(m-1)(x-b)),
   minus the finite part of G(w;x)/(x-a)^(m-1) at 1, plus its finite
   part at 0. Integration by parts lowers the word length; partial
   fractions of the derivative kernel involve only
   lower pole orders, or the same pole order when the next letter equals a.
   At a = 0 or 1 the boundary term is the non-logarithmic Taylor coefficient
   of G, taken from its regularized endpoint series. Cache only the pole
   order and suffix index; no primitive or full endpoint product is built.
   On a half-line, the upper boundary vanishes for a repeated pole, since
   G grows only logarithmically. The lower boundary is zero for a nonempty
   word unless a=0, where its Taylor coefficient supplies the finite part. *)
mplPoleMoment[a_,w_List,m_Integer,domain_] := Module[{n=Length[w],half=domain==="HalfLine",suffixes,differences,cache=<||>,ends=<||>,endpoint,moment,atEnd},
 WithCleanup[
 suffixes=Table[Drop[w,k-1],{k,Length[w]+1}];differences=mplRationalValue[a-#]&/@w;
 atEnd[word_] := If[half,mplValueInfinity[word],mplValue1[word]];
 endpoint[k_] := Lookup[ends,k,ends[k]=If[a===0,mplSeries0[suffixes[[k]],m-1]/.mplL->0,mplSeries1[suffixes[[k]],m-1]/.mplM->0]];
 moment[j_,k_] := Lookup[cache,Key[{j,k}],cache[{j,k}]=Which[
 j===1,atEnd[Prepend[suffixes[[k]],a]],
 k>n,If[half,If[a===0,0,(-a)^(1-j)/(j-1)],Which[a===0,-1/(j-1),a===1,(-1)^(j+1)/(j-1),True,((-a)^(1-j)-(1-a)^(1-j))/(j-1)]],
 True,With[{v=atEnd[suffixes[[k]]],ab=differences[[k]]},
 (If[ab===0,moment[j,k+1],(-1)^(j-1)v/ab^(j-1)+Sum[(-1)^(j-1-l)moment[l,k+1]/ab^(j-l),{l,1,j-1}]]-
 If[half,If[a===0,-Coefficient[endpoint[k],mplT,j-1],0],Which[a===0,v-Coefficient[endpoint[k],mplT,j-1],a===1,(-1)^(j-1)Coefficient[endpoint[k],mplS,j-1],True,(1-a)^(1-j)v]])/(j-1)]]];
 moment[m,1],Clear[atEnd,endpoint,moment,cache,ends,suffixes,differences]]];

(* Only singular endpoint terms can change a finite part under a cover.
   Integrate their Laurent-log series locally and transport the cutoff at
   both ends. No full primitive is constructed. *)
mplEndpointCorrection[e_,x_Symbol,map_] := Module[{f=mplNormal[e,x],groups,t,l},
  groups=GroupBy[If[Head[f]===Plus,List@@f,{f}],Cases[{#},mplG[w_,x]:>w,{0,Infinity}]&,Total[#]/.mplG[_,x]->1&];
  Total@KeyValueMap[Function[{words,r},Total@Table[Module[{local,order,word,series,endpoint,cutoff},
    local=Together[r/.x->If[at===0,t,1-t]];
    order=Max[0,-Replace[Series[local,{t,0,0}],{s_SeriesData:>s[[4]],_->0}]];
    If[order===0,Return[0,Module]];
    word=If[words==={},1,If[at===0,
      mplSeries0[First[words],order-1]/.{mplT->t,mplL->l},
      mplSeries1[First[words],order-1]/.{mplS->t,mplM->l}]];
    series=Normal[Series[local word,{t,0,-1}]];
    endpoint=(1-2at) Total[Flatten[Table[Coefficient[Coefficient[series,t,i],l,j]*
      If[i===-1,l^(j+1)/(j+1),mplPowerLogIntegral[i+1,j]/.{mplT->t,mplL->l}],
      {i,-order,-1},{j,0,If[words==={},0,Length[First[words]]]}],1]];
    cutoff=If[at===0,map/.x->t,1-(map/.x->1-t)];
    (2at-1) mplMappedFinitePart[endpoint,t,l,cutoff]],{at,0,1}]],groups]
];

(* A simple pole prepends its letter. Polynomial moments need no primitive
   or endpoint series: with V(w) = G(w;1), integration by parts gives
   P_n(a,w) = ((1-a^(n+1)) V(a,w) - Sum[a^k P_(n-k)(w),k=0..n])/(n+1),
   starting at P_n({}) = 1/(n+1). Keep k=0 separate when a=0. Repeated
   linear poles use mplPoleMoment with the same finite parts and letter
   prescription. Other kernels retain the primitive and endpoint evaluation. *)
mplShapeValue[s_,x_Symbol] := Module[{factors,words,w,r,n,d,c,values,a,v,poles,linear,m,map=Lookup[$mplCoordinateMaps,x,x]},
  If[map=!=x,Return[Block[{$mplCoordinateMaps=Join[$mplCoordinateMaps,<|x->x|>]},mplShapeValue[s,x]]+
    mplEndpointCorrection[s,x,map]]];
  factors=If[Head[s]===Times,List@@s,{s}];
  words=Select[factors,MatchQ[#,mplG[_List,x]]&];
  If[Length[words]<=1,
    w=If[words==={},{},First[words][[1]]];
    If[FreeQ[w,x],
      w=mplRationalValue/@w;
      r=Together[Times@@Select[factors,!MatchQ[#,mplG[_List,x]]&]];
      n=Numerator[r];d=Denominator[r];
      If[FreeQ[d,x] && PolynomialQ[n,x],
        c=CoefficientList[n,x]/d;values=Table[1/(j+1),{j,0,Length[c]-1}];
        Do[a=w[[i]];v=mplValue1[Drop[w,i-1]];
          values=Table[((1-a^(j+1)) v-values[[j+1]]-Sum[a^k values[[j-k+1]],{k,1,j}])/(j+1),
            {j,0,Length[c]-1}],{i,Length[w],1,-1}];
        Return[Expand[c.values]]];
      If[FreeQ[n,x] && PolynomialQ[d,x] && Exponent[d,x]===1,
        v=mplRationalValue[-Coefficient[d,x,0]/Coefficient[d,x]];
        Return[Expand[Together[n/Coefficient[d,x]] * mplValue1[Prepend[w,v]]]]
      ];
      If[FreeQ[n,x]&&PolynomialQ[d,x],
        factors=mplFactors[d];poles=Select[factors,!FreeQ[First[#],x]&];
        If[Length[poles]===1&&Exponent[poles[[1,1]],x]===1&&poles[[1,2]]>1,
          {linear,m}=First[poles];a=mplRationalValue[-Coefficient[linear,x,0]/Coefficient[linear,x]];
          c=Together[n/(Coefficient[linear,x]^m (Times@@(First[#]^Last[#]&/@Select[factors,FreeQ[First[#],x]&])))];
          Return[Expand[c mplPoleMoment[a,w,m,"Unit"]]]]
      ]
    ]
  ];
  With[{p=Catch[mplPrimitive[s,x],mplPrimitive]},
    If[p===$Failed,Throw[$Failed,mplIntegrateVariable],Expand[mplFinite1[p,x]-mplFinite0[p,x]]]]
];

(* A shape on (0, Infinity): a simple pole prepends its letter to the value
   at infinity; a repeated linear pole uses the endpoint recurrence above.
   Other kernels use the primitive and its finite parts at both ends.
   A half-line variable has no cover. *)
mplShapeValueInfinity[s_,x_Symbol] := Module[{factors,words,w,r,n,d,poles,linear,m,a,c},
 If[Lookup[$mplCoordinateMaps,x,x]=!=x,Throw[$Failed,mplIntegrateVariable]];
 factors=If[Head[s]===Times,List@@s,{s}];words=Select[factors,MatchQ[#,mplG[_List,x]]&];
 If[Length[words]<=1,w=If[words==={},{},First[words][[1]]];
 r=Together[Times@@Select[factors,!MatchQ[#,mplG[_List,x]]&]];n=Numerator[r];d=Denominator[r];
 If[FreeQ[w,x]&&FreeQ[n,x]&&PolynomialQ[d,x],
 If[Exponent[d,x]===1,Return[Expand[Together[n/Coefficient[d,x]]mplValueInfinity[Prepend[mplRationalValue/@w,mplRationalValue[-Coefficient[d,x,0]/Coefficient[d,x]]]]]]];
 factors=mplFactors[d];poles=Select[factors,!FreeQ[First[#],x]&];
 If[Length[poles]===1&&Exponent[poles[[1,1]],x]===1&&poles[[1,2]]>1,
 {linear,m}=First[poles];a=mplRationalValue[-Coefficient[linear,x,0]/Coefficient[linear,x]];
 c=Together[n/(Coefficient[linear,x]^m(Times@@(First[#]^Last[#]&/@Select[factors,FreeQ[First[#],x]&])))];
 Return[Expand[c mplPoleMoment[a,mplRationalValue/@w,m,"HalfLine"]]]]]];
 With[{p=Catch[mplPrimitive[s,x],mplPrimitive]},If[p===$Failed,Throw[$Failed,mplIntegrateVariable],Expand[mplFiniteInfinity[p,x]-mplFinite0[p,x]]]]];

(* A value at 1 with letters 0 and 1 as multiple zeta values, one numeric
   letter as a logarithm; any other value stays mplG[w, 1]. *)
mplComposition[w_List] := Length/@Split[w,#1===0&];
mplCompositionWord[s_List] := Flatten[Append[ConstantArray[0,#-1],1]&/@s];
mplConstant[w_List] := Which[
  (* G(a; 1) = Log[1 - 1/a], at a - I 0 on the path *)
  MatchQ[w,{a_/;NumericQ[a] && Im[a]==0 && a=!=0 && a=!=1}],Log[Abs[1-1/First[w]]]-If[0<First[w]<1,I Pi,0],
  MatchQ[w,{a_/;NumericQ[a] && Im[a]!=0}],Log[1-1/First[w]],
  !SubsetQ[{0,1},w],mplG[w,1],
  (* trailing zeros: H(u)H(0) = sum of shuffles, H(0; 1) = 0 *)
  Last[w]===0,With[{m=Length[w]-Length[w/.{a___,1,0..}:>{a,1}],others=DeleteCases[mplShuffle[Most[w],{0}],w]},
    -Total[mplValue1/@others]/m],
  True,(-1)^Count[w,1] mplMZVReduce[mplComposition[w]]];

mplStuffle[{},t_List] := {t};
mplStuffle[s_List,{}] := {s};
mplStuffle[s_List,t_List] := mplStuffle[s,t] = Join[Prepend[#,First[s]]&/@mplStuffle[Rest[s],t],
  Prepend[#,First[t]]&/@mplStuffle[s,Rest[t]],Prepend[#,First[s]+First[t]]&/@mplStuffle[Rest[s],Rest[t]]];
mplHoffman[s_List] := Total[Table[mplZ[ReplacePart[s,i->s[[i]]+1]],{i,Length[s]}]]-
  Total[Flatten[Table[mplZ[Join[Take[s,i-1],{s[[i]]-j,j+1},Drop[s,i]]],{i,Length[s]},{j,0,s[[i]]-2}]]];
mplMZVTable[n_Integer] := mplMZVTable[n] = Module[{admissible,unknowns,relations,solution,lowerReduce},
  admissible[k_] := Select[Join@@Permutations/@IntegerPartitions[k],First[#]>=2&];
  unknowns=mplZ/@Select[admissible[n],Length[#]>=2&];
  lowerReduce[e_] := e/.mplZ[s_]:>mplMZVReduce[s];
  relations=Join[
    Flatten@Table[lowerReduce[mplZ[a]] lowerReduce[mplZ[b]]-
        Total[mplZ[mplComposition[#]]&/@mplShuffle[mplCompositionWord[a],mplCompositionWord[b]]],
      {k,2,n-2},{a,admissible[k]},{b,admissible[n-k]}],
    Flatten@Table[lowerReduce[mplZ[a]] lowerReduce[mplZ[b]]-Total[mplZ/@mplStuffle[a,b]],
      {k,2,n-2},{a,admissible[k]},{b,admissible[n-k]}],
    mplHoffman/@admissible[n-1]];
  relations=Expand[relations/.mplZ[{m_}]:>Zeta[m]];
  solution=Quiet@Solve[Thread[relations==0],unknowns];
  Association[First[solution]/.Rule[mplZ[s_],v_]:>Rule[s,Expand[v]]]
];
mplMZVReduce[{m_Integer}] := Zeta[m];
mplMZVReduce[s_List] := Lookup[mplMZVTable[Total[s]],Key[s]];

(* Values at 1 with letters in {0, ±1}, {0, 1, 2} or {0, 1/2, 1} as standard
   constants. Leading ones and trailing zeros are moved out by the shuffles
   with {1} and {0}, G(1; 1) = G(0; 1) = 0, so every word is finite at both
   ends. Letters in {0, ±1}: G(w; 1) = (-1)^(number of letters 1) H(w; 1),
   the harmonic polylogarithm at 1 (HarmonicPolyLog). Letters in {0, 1, 2}
   reflect into them, G(a_1..a_n; 1) = (-1)^n G(1 - a_n..1 - a_1; 1).
   Letters in {0, 1/2, 1} become b = 2 a - 1 in {-1, 0, 1} on a path from -1
   to 1 passing above 0 (a - I 0). Split at 0, its half circle gives
   (-I Pi)^k/k! for k letters 0, the piece from 0 to 1 the regularized
   G(b_1..b_i; 1), and the piece from -1 to 0, reversed under s -> -s,
   (-1)^(n-j) G(-b_n..-b_(j+1); 1). A value of another alphabet stays. *)
mplStandard[e_] := e/.mplG[w_List,1]:>mplStandardValue[w];
mplStandardValue[w_List] := mplStandardValue[w] = Module[{n=Length[w],m,b},
  Which[
    w==={},1,
    !(SubsetQ[{-1,0,1},w] || SubsetQ[{0,1,2},w] || SubsetQ[{0,1/2,1},w]),mplG[w,1],
    DeleteDuplicates[w]==={0},0,
    First[w]===1,m=LengthWhile[w,#===1&];
      -Total[mplStandardValue/@DeleteCases[mplShuffle[{1},Rest[w]],w]]/m,
    Last[w]===0,m=LengthWhile[Reverse[w],#===0&];
      -Total[mplStandardValue/@DeleteCases[mplShuffle[Most[w],{0}],w]]/m,
    SubsetQ[{-1,0,1},w],(-1)^Count[w,1] HarmonicPolyLog[w,1],
    SubsetQ[{0,1,2},w],(-1)^n mplStandardValue[Reverse[1-w]],
    True,b=2 w-1;
      Sum[If[AllTrue[b[[i+1;;j]],#===0&],
        mplStandardValue[Take[b,i]] (-I Pi)^(j-i)/(j-i)! (-1)^(n-j) mplStandardValue[Reverse[-Drop[b,j]]],0],
        {j,0,n},{i,0,j}]]];

(* The dlog of a rational function of y: {multiplicity, root} pairs of its
   factors linear in y, and {multiplicity, factor} pairs of its factors of
   higher degree, each with one sign. *)
mplLinearFactors[d_,y_Symbol] := Module[{p=Together[d],factors,linearQ},
  factors=Join[mplFactors[Numerator[p]],{#[[1]],-#[[2]]}&/@mplFactors[Denominator[p]]];
  factors=Select[factors,!FreeQ[#[[1]],y]&];
  linearQ=Function[f,PolynomialQ[f[[1]],y] && Exponent[f[[1]],y]===1];
  {{#[[2]],mplRationalValue[-(#[[1]]/.y->0)/Coefficient[#[[1]],y]]}&/@Select[factors,linearQ],
    {#[[2]],First[Sort[{Expand[#[[1]]],Expand[-#[[1]]]}]]}&/@Select[factors,!linearQ[#]&]}
];

(* The leading term {c, k} of a(y) ~ c y^k at y -> 0. *)
mplLeading[a_,y_Symbol] := Module[{s},
  If[FreeQ[a,y],Return[{mplRationalValue[a],0}]];
  Do[s=Series[a,{y,0,n}];If[Head[s]=!=SeriesData,Return[{s,0},Module]];If[s[[3]]=!={},Break[]],{n,0,12}];
  If[Head[s]=!=SeriesData || s[[3]]==={},Throw[None,mplFibrateWord]];
  {mplRationalValue[s[[3,1]]],s[[4]]/s[[6]]}
];

(* The regularized limit at y -> 0 of G(w(y); 1): its expansion in Log[y]
   taken at Log[y] -> 0, a multiplicative operation. A word with a letter
   tending to infinity tends to 0. Trailing zeros and a trailing block of
   letters tending to 0 after a regular letter are moved out by the shuffle
   with them. A word whose letters all tend to 0 is rescaled
   (mplRegularLarge). A leading block of letters tending to 1 is moved out
   by the shuffle with it; a word whose letters all tend to 1 is reflected,
   G(a_1..a_n; 1) = (-1)^n G(1 - a_n..1 - a_1; 1), which takes a - I 0 to
   1 - a + I 0. Conjugate the reflected letters before taking the limit,
   then conjugate its value to restore the declared prescription.
   Otherwise the word
   converges and is continuous in its letters there. *)
mplRegularLimit[{},_Symbol] := 1;
mplRegularLimit[w_List,y_Symbol] := mplFibrationCached[{"RegularLimit",w,y},Module[{n=Length[w],lead,small,block},
  lead=mplLeading[#,y]&/@w;
  small=MapThread[#1===0 || #2[[2]]>0&,{w,lead}];
  block=LengthWhile[Reverse[small],TrueQ];
  Which[
    AnyTrue[lead,#[[2]]<0&],0,
    Last[w]===0,mplRegularShuffle[Most[w],{0},w,0,y],
    0<block<n,mplRegularShuffle[Take[w,n-block],Take[w,-block],w,mplRegularLimit[Take[w,-block],y],y],
    block===n,mplRegularLarge[w,lead,y],
    Together[lead[[1,1]]-1]===0 && lead[[1,2]]===0,
      With[{m=LengthWhile[lead,Together[#[[1]]-1]===0 && #[[2]]===0&]},
        If[m===n,(-1)^n mplConjugate[mplRegularLimit[Reverse[Together[1-mplConjugateCoefficients[#]]&/@w],y]],
          mplRegularShuffle[Take[w,m],Drop[w,m],w,mplRegularLimit[Drop[w,m],y],y]]],
    True,mplValue1[If[#[[2]]>0,0,#[[1]]]&/@lead]]
]];

(* Conjugate constant coefficients while the integration variables and
   remaining real parameters stay fixed. Reflection then changes the
   conjugated letters from + I 0 back to the declared - I 0. *)
mplConjugateCoefficients[e_] := e/.{z_Complex:>Conjugate[z],z_Root:>Conjugate[z],z_AlgebraicNumber:>Conjugate[z]};
mplConjugate[e_] := e/.{z_Complex:>Conjugate[z],z_Root:>Conjugate[z],z_AlgebraicNumber:>Conjugate[z],
  mplG[u_List,1]:>(-1)^Length[u] mplValue1[Reverse[Together[1-mplConjugateCoefficients[#]]&/@u]]};

(* G(u) G(v) is the sum of their shuffles; w with its multiplicity. *)
mplRegularShuffle[u_List,v_List,w_List,value_,y_Symbol] := With[{shuffles=mplShuffle[u,v]},
  (mplRegularLimit[u,y] value-Total[mplRegularLimit[#,y]&/@DeleteCases[shuffles,w]])/Count[shuffles,w]];

(* A word whose letters all tend to 0, none identically 0 at its end, the
   largest as b y^K: G(w; 1) = G(w/y^K; Z), Z = y^-K, split at c, half the
   least positive b (1 when there is none or a b is not a number), so that
   no letter lies at c: on (0, c) the word w/(c y^K) at 1, on (c, Z) under
   u = c/tau (the path reversed) the form dlog(u - a) is
   dlog(tau - c/a) - dlog(tau) for a letter of the largest order and
   -dlog(tau) for a smaller one, with the limit Z -> oo as the value at
   tau -> 0: the lower limit c y^K leaves Log[c] for its logarithm, so a
   word W in tau is Sum[R(W without its last k letters 0) (-Log[c])^k/k!]
   over its trailing zeros, R the value from 0. A letter b - I 0 there is
   c/b + I 0 in tau, so R is taken by the reflection, which turns a + I 0
   into 1 - a - I 0 and holds for letters off the path. *)
mplRegularLarge[w_List,lead_List,y_Symbol] := Module[{n=Length[w],rate,largest,c,a,eta,tau},
  rate=Min[Cases[MapThread[If[#1===0,Nothing,#2[[2]]]&,{w,lead}],_?NumericQ]];
  largest=MapThread[#1=!=0 && #2[[2]]===rate&,{w,lead}];
  c=With[{b=Pick[lead[[All,1]],largest]},If[AllTrue[b,NumericQ[#] && Im[#]==0&] && AnyTrue[b,Positive],Min[Select[b,Positive]]/2,1]];
  a=Together[#/(c y^rate)]&/@w;
  (* the forms on (c, Z) in tau, as {sign, letter} sums *)
  eta=MapThread[If[#2,{{1,c/#1[[1]]},{-1,0}},{{-1,0}}]&,{lead,largest}];
  tau[word_] := Sum[(-1)^(Length[word]-k) mplValue1[Reverse[Together[1-#]&/@Drop[word,-k]]] If[k===0,1,(-Log[c])^k/k!],
    {k,0,LengthWhile[Reverse[word],#===0&]}];
  (* the path (c, Z) runs backwards in tau *)
  Sum[(-1)^j Total[Map[Function[choice,Times@@choice[[All,1]] tau[choice[[All,2]]]],
      Tuples[Reverse[Take[eta,j]]]]]*
    mplRegularLimit[Drop[a,j],y],{j,0,n}]
];

(* The regularized limit at y -> 0 of G(w(y); Infinity). The letters
   a_i ~ c_i y^k_i (k_i = Infinity for a letter 0) set the scales of the
   path; splitting it between consecutive scales, each piece rescaled by
   its y^k is a value at infinity in which a letter of that order is c_i, a
   smaller one is 0 and a larger one gives 0, the split points leaving only
   powers of Log[y]. The outermost letters lie on the largest scale. *)
mplRegularLimitInfinity[{},_Symbol] := 1;
mplRegularLimitInfinity[w_List,y_Symbol] := mplFibrationCached[{"RegularLimitInfinity",w,y},Module[{n=Length[w],lead,rates,letter,compositions},
  lead=If[#===0,{0,Infinity},mplLeading[#,y]]&/@w;
  rates=Sort[DeleteDuplicates[Select[lead[[All,2]],#=!=Infinity&]]];
  If[rates==={},Return[0,Module]];
  (* the letter of a in the piece of scale k, or None when it is larger *)
  letter[{c_,k_},scale_] := Which[k===Infinity || k>scale,0,k===scale,c,True,None];
  (* sizes of consecutive blocks, empty ones included, largest scale first *)
  compositions[m_,1] := {{m}};
  compositions[m_,parts_] := Join@@Table[Prepend[#,k]&/@compositions[m-k,parts-1],{k,0,m}];
  Total[Map[Function[sizes,Module[{start=0,value=1,part},
    Do[part=letter[#,rates[[j]]]&/@lead[[start+1;;start+sizes[[j]]]];
      start+=sizes[[j]];
      If[MemberQ[part,None],value=0;Break[]];
      value*=mplValueInfinity[part],{j,Length[rates]}];
    value]],compositions[n,Length[rates]]]]
]];

(* G(w(y); 1), or G(w(y); Infinity) for end Infinity, as MPLs of y with
   letters free of y, from the base point 0 by the total differential and
   the regularized limit there; at infinity the differential has no a_0
   term. Combine the dlog ratios of each lower word before taking their
   factors: common denominators cancel between the two neighbours and
   across equal lower words. A factor p of a ratio that is not linear in y
   has no letter free of y: its term, the integral from 0 of dlog p times
   the value of the lower word, is the word of the one letter
   mplSpurious[p, lower word, end], and that value is not fibrated. Such a
   letter is an ordinary letter under products and under the letters put
   before it; whether it remains is decided on the whole expression
   (mplFibrate). *)
mplFibrateWord[w_List,y_Symbol,end_:1] := mplFibrationCached[{"Word",w,y,end},Module[{n=Length[w],start,terms,ratios},
  If[FreeQ[w,y],Return[If[end===Infinity,mplValueInfinity[w],mplValue1[w]],Module]];
  start=If[end===Infinity,mplRegularLimitInfinity[w,y],mplRegularLimit[w,y]];
  (* {multiplicity, root, lower word}: +dlog(a_(i-1) - a_i) - dlog(a_(i+1) - a_i);
     {multiplicity, letter, None} for a factor of higher degree *)
  ratios=Table[With[{left=If[i===1 && end===Infinity,1,Together[If[i===1,1,w[[i-1]]]-w[[i]]]],
      right=Together[If[i===n,0,w[[i+1]]]-w[[i]]]},
    {Delete[w,i],If[left===0,1,left]/If[right===0,1,right]}],{i,n}];
  terms=Flatten[KeyValueMap[Function[{word,ratio},If[FreeQ[ratio,y],{},
    With[{factors=mplLinearFactors[ratio,y]},
      Join[{#[[1]],#[[2]],word}&/@First[factors],
        {#[[1]],mplSpurious[#[[2]],word,end],None}&/@Last[factors]]]]],GroupBy[ratios,First->Last,Together[Times@@#]&]],1];
  (* Integrate[G(u; t)/(t - r), {t, 0, y}] = G(r, u; y) *)
  Expand[start+Total[Map[Function[term,If[term[[3]]===None,term[[1]] mplG[{term[[2]]},y],
    With[{lower=mplNormal[mplFibrateWord[term[[3]],y,end],y]},
      term[[1]] Total[Map[Function[part,With[{u=Cases[{part},mplG[v_,y]:>v,{0,Infinity}]},
        (part/.mplG[_,y]->1) mplG[Prepend[If[u==={},{},First[u]],term[[2]]],y]]],
        If[Head[lower]===Plus,List@@lower,{lower}]]]]]],terms]]]
]];

(* Values of words in the variable of one fibration are shared within that
   fibration only; the variable is local to it, so nothing is kept after. *)
SetAttributes[mplFibrationCached,HoldRest];
mplFibrationCached[key_,value_] := If[!AssociationQ[$mplFibrationCache],value,
  If[KeyExistsQ[$mplFibrationCache,key],$mplFibrationCache[key],
    With[{result=value},AssociateTo[$mplFibrationCache,key->result];result]]];

(* Every value at 1 or at infinity whose letters depend on y as MPLs of y,
   or None. The compatibility of two polynomials is a letter of single
   words in one order of integration without being a singularity of the
   integral (the Fubini reduction of EulerIntegrals.wl intersects the
   orders): a factor of higher degree in y then cancels only in the sum
   over the words. The terms holding a letter mplSpurious are therefore
   written as single words of y, products as shuffles and everything free
   of these words kept as a coefficient, and the coefficients of each word
   are added over a common denominator. When every one vanishes
   identically the terms are zero and are left out; None when one
   remains. *)
mplFibrate[e_,y_Symbol] := Block[{$mplFibrationCache=<||>,$mplAlgebraicValues=<||>},
  Catch[Module[{value,spurious,words},
    value=e/.{mplG[w_,1]/;!FreeQ[w,y]:>mplFibrateWord[w,y],
      mplG[w_,Infinity]/;!FreeQ[w,y]:>mplFibrateWord[w,y,Infinity]};
    If[FreeQ[value,_mplSpurious],Return[value,Module]];
    words=Function[q,FixedPoint[Expand[#/.{
        Power[mplG[u_,y],k_Integer/;k>1]:>Total[KeyValueMap[#2 mplG[#1,y]&,mplShufflePower[u,k]]],
        mplG[u_,y] mplG[v_,y]:>Total[mplG[#,y]&/@mplShuffle[u,v]]},mplG[_,y]]&,Expand[q,mplG[_,y]]]];
    spurious=With[{expanded=Expand[value,mplG[_,y]]},
      words[Total[Select[If[Head[expanded]===Plus,List@@expanded,{expanded}],!FreeQ[#,_mplSpurious]&]]]];
    spurious=GroupBy[Select[If[Head[spurious]===Plus,List@@spurious,{spurious}],!FreeQ[#,_mplSpurious]&],
      (FirstCase[#,mplG[_,y],None,{0,Infinity}]&)->(#/.mplG[_,y]->1&),Together[Total[#]]&];
    If[AllTrue[spurious,#===0&],value/.mplG[w_,y]/;!FreeQ[w,_mplSpurious]->0,None]],mplFibrateWord]];
