(* Holomorphic weak moments on the observed fraction interval (0,1].
   In the Euler factor x=1-t, with measured fraction t or x and a=(D-4)/2.
   The null-line Euler factor is a x Integrate[w^(a-1)/(x+t w),{w,0,1}].
   Its Taylor coefficients follow by analytic continuation of the geometric
   series in -z/x. For the t measurement the full-jet contribution subtracts the x=0 endpoint.
   For the x measurement test functions vanish sufficiently at zero. *)
ClearAll[eulerFractionLog, eulerFractionWeight, eulerFractionAction, unitPlusPair];
UnitIntervalPlus::usage = "UnitIntervalPlus[z,f] is the plus distribution on the unit interval with interior density f[z] and subtraction at z=1.";
EulerFractionMoment::usage = "EulerFractionMoment[n,i,j,p,s,z] is the Taylor coefficient of the subtracted Euler measure of EulerFractionGerm. Normal gives its interior density and Dirac delta, with a plus prescription when needed, and PairDistribution gives its convergent test-function integral.";
EulerFractionGerm::usage = "EulerFractionGerm[a,k,i,j,p,s,z] differentiates the measure (1-t)^(i-1+3a) t^(3a) H(t) times (v^(-4a) phi(v)-v^p phi(1)) k times in a. The measured fraction v equals t for s=1 or 1-t for s=-1. H(t) is 1 for j=0 or 2F1(1,a;1+a;-t/(1-t)) for j=1. Test functions have support in (0,1].";
eulerFractionLog[0,_,_] := 1;
eulerFractionLog[n_Integer?Positive,0,_] := 0;
eulerFractionLog[n_Integer?Positive,1,w_] := (-1)^(n-1) PolyLog[n,-w/(1-w)];
eulerFractionWeight[n_,i_,j_,w_,b_,c_] := (1-w)^(i-1) Sum[
  (c Log[1-w]+b Log[w])^(n-k)/Factorial[n-k] eulerFractionLog[k,j,w],{k,0,n}];
(* Keep the two powers of log close to the endpoint factored as a
   difference when forming a test-function integral. *)
eulerFractionAction[n_,i_,j_,p_,s_,f_] := Module[{w,v,b,c},
  {v,b,c}=If[s===1,{w,-1,3},{1-w,3,-1}];
  Inactive[Integrate][eulerFractionWeight[n,i,j,w,b,c] f[v] -
    v^p eulerFractionWeight[n,i,j,w,3,3] f[1],{w,0,1}]];
(* In G(0,1;z) notation the coefficient at order n has words of length n.
   For H=1, the logarithmic derivative has residues b and c. For the
   Euler factor, t dH/dt = a(1/(1-t)-H), t=-z/(1-z), adds H0/z to
   the derivative and changes the diagonal residues to b-1 and c+1. *)
ClearAll[eulerFractionMonomialIntegral,eulerFractionPowerMoment,eulerFractionPair];
eulerFractionMonomialIntegral[n_,i_,j_,m_,b_,c_] := Module[
  {wordCoefficient, integral,weighted,boundary,words=Tuples[{0,1},n]},
  WithCleanup[
    boundary[word_] := If[Length[word]<=7,mplValue1[word],mplStandardValue[word]];
    wordCoefficient[_,_,{}]=1;
    wordCoefficient[power_,h_,word_List] := wordCoefficient[power,h,word]=With[{w=Rest[word]},
      If[First[word]===1,(c+h) wordCoefficient[power,h,w],
        (power-h)wordCoefficient[power,h,w]+h wordCoefficient[power,0,w]]];
    (* Finite part of Integrate[z^r G(word;z),{z,0,1}]. An integration
       by parts using (z^(r+1)-1)/(r+1) avoids upper boundary logarithms. *)
    integral[r_,{}] := 1/(r+1);
    integral[r_,word_List] := integral[r,word]=With[{v=Rest[word]},
      If[First[word]===0,boundary[Prepend[v,0]]-integral[r,v],
        -Total[Table[integral[k,v],{k,0,r}]]]/(r+1)];
    weighted[r_,word_] := If[i===0,-boundary[Prepend[word,1]]-
      Total[Table[integral[k,word],{k,0,r-1}]],
      Sum[(-1)^k Binomial[i-1,k] integral[k+r,word],{k,0,i-1}]];
    Expand[Total[(wordCoefficient[b,j,#] weighted[m,#])&/@words]],
    Clear[wordCoefficient,integral]]];
eulerFractionPowerMoment[n_,i_,j_,p_,1,m_] :=
  eulerFractionMonomialIntegral[n,i,j,m,-1,3]-eulerFractionMonomialIntegral[n,i,j,p,3,3];
eulerFractionPowerMoment[n_,i_,j_,p_,-1,m_] :=
  eulerFractionMonomialIntegral[n,i+m,j,0,3,-1]-eulerFractionMonomialIntegral[n,i+p,j,0,3,3];
eulerFractionPair[n_,i_,j_,p_,s_,f_] := Module[{w,poly},
  poly=f[w];
  If[PolynomialQ[poly,w] && (s===1 || i>0 || (poly/.w->0)===0),Return[Total[KeyValueMap[
    #2 eulerFractionPowerMoment[n,i,j,p,s,First[#1]]&,Association@CoefficientRules[poly,{w}]]]]];
  eulerFractionAction[n,i,j,p,s,f]];
UnitIntervalPlus[t_?NumericQ,f_]/;TrueQ[0<t<1]:=f[t];
EulerFractionMoment /: Normal[EulerFractionMoment[n_,i_,j_,p_,1,z_]] :=
  UnitIntervalPlus[z,Function[w,Evaluate[eulerFractionWeight[n,i,j,w,-1,3]]]] +
  DiracDelta[1-z] eulerFractionPowerMoment[n,i,j,p,1,0];
EulerFractionMoment /: Normal[EulerFractionMoment[n_,i_,j_,p_,-1,z_]] :=
  eulerFractionWeight[n,i,j,1-z,3,-1] -
    DiracDelta[1-z] eulerFractionMonomialIntegral[n,i+p,j,0,3,3];
EulerFractionGerm[0,k_Integer?NonNegative,i_,j_,p_,s_,z_] := k! EulerFractionMoment[k,i,j,p,s,z];
EulerFractionGerm /: Derivative[k_Integer?Positive,0,0,0,0,0,0][EulerFractionGerm] :=
  Function[{a,h,i,j,p,s,z},EulerFractionGerm[a,h+k,i,j,p,s,z]];
EulerFractionGerm /: Normal[EulerFractionGerm[a_,0,i_,j_,p_,s_,z_]] := Module[{w,h,bulk},
  h[t_] := If[j===0,1,Hypergeometric2F1[1,a,1+a,-t/(1-t)]];
  bulk[t_] := (1-t)^(i-1+3a) t^(-a) h[t];
  If[s===1,
    UnitIntervalPlus[z,Function[w,Evaluate[bulk[w]]]]+
      DiracDelta[1-z] Inactive[Integrate][bulk[w](1-w^(p+4a)),{w,0,1}],
    z^(i-1-a) (1-z)^(3a) h[1-z] -
      DiracDelta[1-z] Inactive[Integrate][(1-w)^(i+p-1+3a) w^(3a) h[w],{w,0,1}]]];
unitPlusPair[f_,test_] := Module[{w},Inactive[Integrate][f[w](test[w]-test[1]),{w,0,1}]];
(* Pair the density multiplying each distribution with the same test.
   A variable-dependent multiplier, for example z^m, is inside the
   subtraction. *)
PairDistribution[expr_,z_Symbol,test_]/;!FreeQ[expr,EulerFractionMoment[_,_,_,_,_,z]|UnitIntervalPlus[z,_]] :=
 Module[{atoms,vars,marked,rows,w,pair},
  atoms=DeleteDuplicates@Cases[expr,EulerFractionMoment[_,_,_,_,_,z]|UnitIntervalPlus[z,_]|
    DiracDelta[1-z]|DiracDelta[z-1]|SimplexDiskMoment[_,_,_,_,z,_]|FractionDistribution[z,_,_,_],{0,Infinity}];
  vars=Table[Unique["measure"],Length[atoms]];marked=expr/.Thread[atoms->vars];
  If[!PolynomialQ[marked,vars],Return[$Failed]];
  rows=CoefficientRules[marked,vars];
  If[AnyTrue[rows,Total[First[#]]>1&],Return[$Failed]];
  pair[EulerFractionMoment[n_,i_,j_,p_,s_,z],f_]:=eulerFractionPair[n,i,j,p,s,f];
  pair[UnitIntervalPlus[z,h_],f_]:=unitPlusPair[h,f];
  pair[_DiracDelta,f_]:=f[1];
  pair[m_SimplexDiskMoment,f_]:=Normal[m][[4]][f];
  pair[FractionDistribution[z,_,_,h_],f_]:=h[f];
  Total[Map[Function[row,With[{coef=Last[row],pos=FirstPosition[First[row],1]},
    Which[MissingQ[pos],Inactive[Integrate][(coef/.z->w)test[w],{w,0,1}],
      FreeQ[coef,z],coef pair[Extract[atoms,pos],test],
      True,pair[Extract[atoms,pos],Function[w,Evaluate[(coef/.z->w)test[w]]]]]]],rows]]];
analyticExpressionStructureQ[_EulerFractionGerm|_EulerFractionMoment] := True;
