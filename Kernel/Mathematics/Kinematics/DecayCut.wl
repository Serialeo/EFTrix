(* Four future massless particles of fixed total momentum P = c t,
   t = (n + nbar)/2, without other loop momenta, as Euler integrals over unit
   cubes. No reduction to master integrals is made: every denominator is a
   positive polynomial.

   Outer coordinates. With x_i = 2 P.p_i/P^2, z = (1 - cos)/2 between p_1 and
   p_2, R = P - p_1 - p_2, s = R^2/P^2 = 1 - x_1 - x_2 + x_1 x_2 z > 0 and
   O_k = 2 Pi^(k/2)/Gamma[k/2],
     Integral[Prod d^D p_i delta(p_i^2) theta(p_i^0) delta(n.P-c) delta(nbar.P-c) delta(P_perp)]
       = O_(D-1)^2 O_(D-2)/32 (c/2)^(2D-4) c^(D-4)
           Integral[(x_1 x_2)^(D-3) (z(1-z))^((D-4)/2) s^((D-4)/2), {x_1, x_2, z}] <..>,
   <..> the average over the direction k of p_3 = (R + Sqrt[R^2] k)/2 and over
   n. The region s > 0 has product charts (decayCharts):
     x_1, w, z with x_2 = w (1-x_1)/(1-x_1 z), s = (1-x_1)(1-w);
     the same with z = q/((1-x_1)(1-w)+(1-(1-x_1)(1-w)) q), q = (1-cos)/2
       between p_1 and p_2 in the rest frame of R;
     X_i = x_i/(1-x_i), r = X_1 X_2 (1-z) < 1, 1-z, with s = (1-r)/((1+X_1)(1+X_2)).
   With the half-line of the average over n in units of 1/x_2 its bases
   depend on z alone. Each integral takes the first chart in which it
   integrates (decayReducibleQ), the half-line of the average over k in units
   of 1, 1/x_1 or 1/x_2.

   Lines. Every invariant is affine in u_i = p_3.p_i, i = 1, 2, with numbers
   as coefficients of u. A numerator is written in two independent lines, or
   one line and one u, and cancels them; dependent lines with a constant
   combination Sum w_i l_i = C, 1 = Sum w_i l_i/C, are separated. At most two independent lines are left with
   a constant numerator, or one with a polynomial in one u.

   Averages (decaySphere). For lines l_i = V_i.k of energy a_i, products
   m_ij = V_i.V_j and c = (D-2)/2, the line k.t = 1 of power
   nu_0 = 2c - Sum nu_i makes the integrand projective,
     <Prod l_i^-nu_i> = Gamma[2c]/(Prod Gamma[nu_i] Gamma[nu_0])
       Integral[Prod t_i^(nu_i-1) (1 + 2 t.a + t.m.t)^-c, {t_i, 0, oo}];
   a massless line enters linearly and integrates to Gamma functions. A
   numerator u^e of a massless vector is (-d/dt_u)^e at t_u = 0. The powers
   of n.p_1, n.p_2 average in the same way over the direction of n. *)
ClearAll[decayCutData,decaySphere,decayReduceLines,decayCharts,decayReducibleQ,decayCube,decayChoice,decayCutValue,
  decayS,decayN,decayR,decayU];

(* The integrand on the cut in decayS[i, j] = p_i.p_j and decayN[i] = n.p_i,
   with the total P^2 = c^2, or None for another form. *)
decayCutData[input_Association] := Catch[Module[
  {frame=rotationAverageFrame[input],g,n,nbar,c,vars,classes,shells,momenta,thetas,rest,matrix,solution,basis,table,pair,
   component,products,density,dim,deltas},
  If[frame===None,Throw[None,decayCutData]];
  g=frame["Metric"];c=frame["Target"];vars=Lookup[input["Integration"]["Variables"],"Variable"];
  dim=input["Integration"]["Dimension"];
  If[Length[vars]=!=4 || NumericQ[dim],Throw[None,decayCutData]];
  classes=radialCutClasses[input["Expression"]];
  If[classes===None || Length[classes]=!=1,Throw[None,decayCutData]];
  {shells,density}=First[classes];
  If[!ContainsAll[shells,frame["Distributions"]],Throw[None,decayCutData]];
  shells=Complement[shells,frame["Distributions"]];
  momenta=Cases[shells,DiracDelta[Dot[p_,g,p_]]:>p];
  thetas=Cases[shells,HeavisideTheta[e_]:>(e/.Indexed[v_,{1}]:>v)];
  If[Length[momenta]=!=4 || Length[shells]=!=8 || Sort[Expand[thetas]]=!=Sort[Expand[momenta]] ||
      Expand[Total[momenta]-frame["Momentum"]]=!=0,Throw[None,decayCutData]];
  matrix=Table[Coefficient[Expand[p],v],{p,momenta},{v,vars}];
  If[Abs[Det[matrix]]=!=1 || Expand[momenta-matrix.vars]=!={0,0,0,0},Throw[None,decayCutData]];
  deltas=Cases[density,_DirectionDelta,{0,Infinity}];
  {n,nbar}=If[deltas==={},frame["Directions"],Take[List@@First[deltas],2]];
  If[FreeQ[density,_DirectionDelta] && !FreeQ[density,nbar] && FreeQ[density,n],{n,nbar}={nbar,n}];
  solution=Inverse[matrix];basis=Join[vars,{n,nbar}];
  pair[i_,j_] := If[i===j,0,decayS[Min[i,j],Max[i,j]]];
  (* nbar.p = 2 P.p/c - n.p *)
  table=Table[Which[i<=4 && j<=4,pair[i,j],i>4 && j>4,If[i===j,0,2],
      Max[i,j]===5,decayN[Min[i,j]],True,With[{k=Min[i,j]},2 Sum[pair[k,l],{l,4}]/c-decayN[k]]],{i,6},{j,6}];
  component[v_] := With[{row=radialCutVectorComponents[Expand[v],basis,decayCutData]},Join[Take[row,4].solution,Drop[row,4]]];
  products=Dispatch[Map[#->Expand[component[#[[1]]].table.component[#[[3]]]]&,Union@Cases[density,Dot[_,g,_],{0,Infinity}]]];
  (* a density of the direction of n, with nothing else depending on it *)
  density=density/.products/.{BoundaryValuePower[b_,p_Integer,_,_]:>b^p,
    DirectionDelta[__]->Gamma[(dim-1)/2]/(2 Pi^((dim-1)/2))};
  If[!FreeQ[density,Dot|BoundaryValuePower|Indexed|DiracDelta|HeavisideTheta] || !FreeQ[density,Alternatives@@basis] ||
      deltas=!={} && !FreeQ[density,_decayN],Throw[None,decayCutData]];
  <|"Density"->density,"Scale"->c,"Dimension"->dim|>],decayCutData];

(* {{base, power}.., rational factor, t} of the average of
   Prod l_i^-nu_i Sum c_ab u_1^a u_2^b; ua, um, ub are the energies of the u,
   their products with the lines and with each other. *)
decaySphere[nu_List,a_List,m_List,c_,numerator_Association,ua_List,um_List,ub_] := Module[
  {t=Table[executionSymbol["feynman"],{Length[nu]}],w,j,n0=2c-Total[nu],linear,zero,slope,sum,power},
  power[_,0]:=1;power[b_,e_]:=b^e;
  w=1+2 Total[t a]+Total[m Outer[Times,t,t],2];
  j=SelectFirst[Range[Length[nu]],Expand[m[[#,#]]]===0&,None];
  linear=Table[2(ua[[i]]+Total[t um[[i]]]),{i,Length[ua]}];
  If[j=!=None,zero=w/.t[[j]]->0;slope=2(a[[j]]+Total[Delete[t m[[j]],j]])];
  sum=Total[KeyValueMap[Function[{e,coefficient},With[{n=Total[e]},
    coefficient (-1)^n (Times@@(e!))/Pochhammer[n0,n] Sum[With[{k=n-l,
        p=power[linear[[1]],e[[1]]-l] power[linear[[2]],e[[2]]-l] power[2 ub,l]},
      (-1)^k/((e[[1]]-l)! (e[[2]]-l)! l!) If[j===None,Pochhammer[c,k] w^-k p,
        Total[MapIndexed[With[{q=First[#2]-1},If[#1===0,0,
          #1 Pochhammer[nu[[j]],q] Pochhammer[c-nu[[j]],k-q] zero^(q-k) slope^-q]]&,CoefficientList[p,t[[j]]]]]]],
      {l,0,Min[e]}]]],numerator]];
  {Join[{{Gamma[2c]/Gamma[n0],1}},
      If[j===None,Append[MapThread[Sequence@@{{#1,#2-1},{Gamma[#2],-1}}&,{t,nu}],{w,-c}],
        Join[Flatten[MapThread[{{#1,#2-1},{Gamma[#2],-1}}&,{Delete[t,j],Delete[nu,j]}],1],
          {{Gamma[c-nu[[j]]]/Gamma[c],1},{zero,nu[[j]]-c},{slope,-nu[[j]]}}]]],
    sum,If[j===None,t,Delete[t,j]]}];

(* A numerator over lines {line, power}, polynomials in decayU[1], decayU[2]
   and the outer invariants, as terms {numerator, lines, C-powers}. *)
decayReduceLines[numerator_,lines0_List,constants_List:{}] := Module[
  {u={decayU[1],decayU[2]},ls=Select[lines0,#[[2]]>0&],cs,lower,separate,pair,y,basis,poly,rest},
  If[Expand[numerator]===0,Return[{}]];
  If[ls==={},Return[{{Expand[numerator],{},constants}}]];
  cs=Table[Coefficient[l[[1]],#]&/@u,{l,ls}];
  lower[k_] := MapAt[#-1&,ls,{k,2}];
  (* None when the lines of a set have no constant combination of all *)
  separate[set_] := Module[{weights=NullSpace[Transpose[cs[[set]]]],sum},
    If[Length[weights]=!=1 || MemberQ[First[weights],0],Return[None]];
    weights=First[weights];sum=Expand[weights.ls[[set,1]]];If[sum===0,Return[None]];
    (* positive at x_1 = 1/2, x_2 = 1/3, z = 1/4 *)
    If[TrueQ[(sum/.{decayR["v"]->1/48,decayR[1]->11/48,decayR[2]->7/48,decayR["s"]->5/24})<0],{weights,sum}={-weights,Expand[-sum]}];
    Join@@MapThread[decayReduceLines[Expand[#1 numerator],lower[#2],Append[constants,sum]]&,{weights,set}]];
  Do[With[{r=separate[set]},If[r=!=None,Return[r,Module]]],{set,Subsets[Range[Length[ls]],{2,3}]}];
  pair=SelectFirst[Subsets[Range[Length[ls]],{2}],Det[cs[[#]]]=!=0&,None];
  y={Unique["line"],Unique["line"]};
  basis=If[pair===None,{ls[[1,1]],If[cs[[1,1]]===0,u[[1]],u[[2]]]},ls[[pair,1]]];
  poly=Expand[numerator/.First@Solve[Thread[basis==y],u]];
  rest=poly/.y[[1]]->0;
  Join[decayReduceLines[Expand[Expand[(poly-rest)/y[[1]]]/.Thread[y->basis]],lower[If[pair===None,1,pair[[1]]]],constants],
    If[pair===None,If[rest===0,{},{{Expand[rest/.y[[2]]->basis[[2]]],ls,constants}}],
      Join[decayReduceLines[Expand[Expand[(rest-(rest/.y[[2]]->0))/y[[2]]]/.Thread[y->basis]],lower[pair[[2]]],constants],
        With[{last=rest/.y[[2]]->0},If[last===0,{},{{last,ls,constants}}]]]]]];

(* The product charts, {half-line variables, {x_1, x_2, z}}. *)
decayCharts[h_List] := With[{x=h[[1]]/(1+h[[1]]),w=h[[2]]/(1+h[[2]]),z=h[[3]]/(1+h[[3]])},
  Map[Together,{{x,w(1-x)/(1-x z),z},
    With[{q=z/((1-x)(1-w)+(1-(1-x)(1-w))z)},{x,w(1-x)/(1-x q),q}],
    {x,w/(h[[1]] z+w),1-z}},{2}]];

(* Whether the factors {base, power}, positive on the half-lines t, have an
   order of the variables in which the integral over the unit cube is an
   iterated finite part through the ordered limits: the bases linearly
   reducible, then the integral with numerator 1 and regulated ends in its
   Mellin form (EulerIntegrals.wl). *)
decayReducibleQ[factors_List,t_List,limits_List] := Module[{bases=First/@factors,cube,x,delta,steps,point,terms,y},
  If[eulerFubiniReduction[Join[bases,t,1+t],t,Function[reduce,
      eulerOrderSearch[t,{},Function[prefix,If[Length[prefix]===Length[t],{},reduce[prefix]]],Function[order,True]]]]=!=True,Return[False]];
  If[limits==={},Return[True]];
  cube=pbCubeIntegral[<|"Variables"->t,"Constant"->1,"Factors"->factors|>];x=cube[[1]];delta=executionSymbol["delta"];
  steps=Prepend[limits,<|"Operation"->"Coefficient","Parameter"->delta,"Point"->0|>];point=eulerLimitPoint[steps];
  Block[{$eulerSigns=<||>,$eulerZeros=<||>,$eulerNewtonRays=<||>,$orderedLimitSeriesCache=<||>},
    terms=Catch[{eulerFactorize[<|"Variables"->x,"Coefficient"->1,"Numerator"->1,
      "Factors"->Join[List@@@Cases[If[Head[cube[[3]]]===Times,List@@cube[[3]],{cube[[3]]}],_Power],
        {#[[1]],#[[2]] delta}&/@outerEndWeights[x]]|>]},eulerIntegrate];
    If[terms===None,Return[False]];
    {y,terms}=eulerBetaCoordinates[terms,x];
    eulerMellinIntegrate[terms,y,Function[e,Together[e/.point]]]=!=None]];

(* An integral over the half-lines t of factors {base, power} positive on
   them and a rational sum, over the unit cube. That its bases with
   non-integer or negative powers are positive is stated in the properties:
   terms with the same bases are one integral. The sum is brought to normal
   form with its cube (outerCubeNormalTerms). *)
decayCube[t_List,factors_List,sum_] := Module[{cube,x,body},
  cube=pbCubeIntegral[<|"Variables"->t,"Constant"->1,"Factors"->factors|>];
  x=cube[[1]];body=sum/.Thread[t->x/(1-x)];
  ScalarIntegral[x,cube[[2]],cube[[3]] body,
    <|"ConvergenceConditions"->Sort[Cases[If[Head[cube[[3]]]===Times,List@@cube[[3]],{cube[[3]]}],
      Power[b_,e_]/;!(IntegerQ[e] && e>0):>b>0]]|>]];

(* The sum of the cube integrals. *)
decayCutValue[data_Association,limits_List:{}] := Catch[Module[
  {dim=data["Dimension"],scale=data["Scale"],density=data["Density"],powers,symbols,relabel,invariant,poles,marks,
   h=Table[executionSymbol["outer"],{3}],x1,x2,z,values,area,measure,charts,units,flip,swap,average,row,charted,c},
  c=(dim-2)/2;area[k_] := 2 Pi^(k/2)/Gamma[k/2];
  (* R.p_1, R.p_2, R^2, p_1.p_2 in units of P^2 *)
  values={decayR[1]->x1(1-x2 z)/2,decayR[2]->x2(1-x1 z)/2,decayR["s"]->1-x1-x2+x1 x2 z,decayR["v"]->x1 x2 z/2};
  measure={{area[dim-1]^2 area[dim-2]/32 2^(4-2dim),1},{x1 x2,dim-3},{z(1-z),(dim-4)/2},{decayR["s"],(dim-4)/2}};
  units={1,1/x1,1/x2};
  charts=Map[{Thread[{x1,x2,z}->#],Together[Det[D[#,{h}]]]}&,decayCharts[h]];
  relabel[e_,p_] := e/.{decayS[i_,j_]:>With[{a=Sort[p[[{i,j}]]]},decayS@@a],decayN[i_]:>decayN[p[[i]]]};
  invariant={decayS[1,2]->decayR["v"],decayS[1,3]->decayU[1],decayS[2,3]->decayU[2],decayS[1,4]->decayR[1]-decayU[1],
    decayS[2,4]->decayR[2]-decayU[2],decayS[3,4]->decayR["s"]/2};
  (* the exchanges p_3 <-> p_4 and p_1 <-> p_2 *)
  flip={decayU[i_]:>decayR[i]-decayU[i]};swap={decayU[i_]:>decayU[3-i],decayR[i_Integer]:>decayR[3-i]};
  (* non-integer powers and poles of the density as symbols: it is a
     polynomial in them *)
  powers=DeleteDuplicates@Cases[density,Power[b_,e_]/;!IntegerQ[e] && !FreeQ[b,_decayS|_decayN],{0,Infinity}];
  density=density/.Thread[powers->(symbols=Table[Unique["power"],{Length[powers]}])];
  poles=DeleteDuplicates@Cases[density,Power[b_,_Integer?Negative]/;!FreeQ[b,_decayS]:>b,{0,Infinity}];
  marks=Table[Unique["pole"],{Length[poles]}];
  density=density/.Power[b_,e_Integer?Negative]/;MemberQ[poles,b]:>marks[[First@FirstPosition[poles,b,None,{1},Heads->False]]]^-e;
  If[!PolynomialQ[density,Join[symbols,marks]],Throw[None,decayCutValue]];
  (* the average over n of Prod (n.p_i)^-nu_i, the half-line of p_2 in units of 1/x_2 *)
  average[nu_] := average[nu]=If[nu===<||>,{{},1,{}},Module[{i=Keys[nu],a},
    a=decaySphere[Values[nu],i/.{1->x1/2,2->x2/2},Table[If[k===j,0,x1 x2 z/2],{k,i},{j,i}],c,<|{0,0}->1|>,{0,0},ConstantArray[0,{2,Length[nu]}],0];
    If[a[[3]]==={},a,With[{y=a[[3,1]]},{Append[a[[1]]/.y->y/x2,{x2,-1}],a[[2]]/.y->y/x2,{y}}]]]];
  (* the integrand of a term {lines, constants, outer} with numerator num:
     {factors, sum, half-lines} in x1, x2, z *)
  row[{ls_,constants_,outer_},num_] := Module[{coefficients,energies,product,sphere},
    coefficients=Table[Coefficient[l[[1]],decayU[k]],{l,ls},{k,2}];
    energies=MapThread[Expand[(#1[[1]]/._decayU->0)+#2.{decayR[1],decayR[2]}/2]&,{ls,coefficients}];
    product[{a1_,c1_},{a2_,c2_}] := Expand[a1 a2-((c1.{decayR[1],decayR[2]})(c2.{decayR[1],decayR[2]})-
      decayR["s"]decayR["v"](c1[[1]]c2[[2]]+c1[[2]]c2[[1]]))/4];
    sphere=decaySphere[ls[[All,2]],energies,Outer[product,Transpose[{energies,coefficients}],Transpose[{energies,coefficients}],1],c,
      Association[CoefficientRules[num,{decayU[1],decayU[2]}]],{decayR[1],decayR[2]}/2,
      Table[product[{decayR[k]/2,UnitVector[2,k]},l],{k,2},{l,Transpose[{energies,coefficients}]}],decayR["s"]decayR["v"]/4];
    {Join[{#[[1]],-#[[2]]}&/@outer,{#,-1}&/@constants,sphere[[1]]],sphere[[2]],sphere[[3]]}];
  (* the factors in a chart, the first half-line of t in a unit:
     {constant, bases with their powers} *)
  charted[factors_,t_,chart_,unit_] := pbFactors[Map[{Together[#[[1]]/.If[t==={},{},First[t]->unit First[t]]/.values/.chart[[1]]],#[[2]]}&,
    Join[measure,factors,{{chart[[2]] unit,1}}]],Join[h,t],{},True];
  Total[Flatten[Map[Function[rule,Module[{detected,front,lines,outer,best,ps,nu,mean,symmetric,degree,rows},
      detected=Join@@MapThread[Function[{b,e},Map[{#[[1]],#[[2]] b[[2]] e}&,FactorList[Together[b[[1]]]]]],{powers,Take[First[rule],Length[powers]]}];
      detected=Select[detected,Together[#[[2]]]=!=0&];
      front=Times@@Power@@@Select[detected,FreeQ[#,_decayS|_decayN]&];detected=Select[detected,!FreeQ[#,_decayS|_decayN]&];
      lines=Select[Transpose[{poles,Drop[First[rule],Length[powers]]}],#[[2]]=!=0&];
      (* the labels: the detected powers hold p_1, p_2 and P only *)
      best=First[SortBy[DeleteMissing[Map[Function[p,Module[{d=relabel[detected,p]/.invariant,l=relabel[lines,p]/.invariant},
          If[!FreeQ[Expand[d],_decayU|decayN[3]|decayN[4]],Missing[],{Count[l,q_/;!FreeQ[Expand[q[[1]]],_decayU]],Sort[l],p}]]],
        Permutations[Range[4]]]],Identity]];
      If[!ListQ[best],Throw[None,decayCutValue]];
      {ps,lines}=Map[{Expand[#[[1]]],#[[2]]}&,{relabel[detected,Last[best]],relabel[lines,Last[best]]}/.invariant,{2}];
      (* the lines positive on the cut *)
      lines=Map[If[TrueQ[(#[[1]]/.decayU[k_]:>decayR[k]/2/.values/.{x1->1/2,x2->1/3,z->1/4})<0],front*=(-1)^#[[2]];{Expand[-#[[1]]],#[[2]]},#]&,lines];
      outer=Select[lines,FreeQ[#[[1]],_decayU]&];lines=Select[lines,!FreeQ[#[[1]],_decayU]&];
      nu=KeySort[Association[Cases[ps,{decayN[i_],e_}:>(i->-e)]]];ps=DeleteCases[ps,{_decayN,_}];mean=average[nu];
      symmetric=Sort[Join[List@@@Normal[nu],ps]]===Sort[Join[{3-#1,#2}&@@@Normal[nu],Expand[ps/.decayR[i_Integer]:>decayR[3-i]]]];
      rows=With[{num=relabel[Last[rule],Last[best]]/.invariant},
        degree=2 dim-4+dim-4-Total[nu]+2 Total[ps[[All,2]]]-2 Total[outer[[All,2]]]-2 Total[lines[[All,2]]]+
          2 With[{l=Unique["scale"]},Exponent[num/.{decayR[i_]:>l decayR[i],decayU[i_]:>l decayU[i]},l]];
        decayReduceLines[num,lines]];
      front*=scale^degree;
      Map[Function[term,Module[{images,chosen=None,density1,image,f,t,chart,unit},
        images=SortBy[Map[Function[e,{Sort[e[[2]]],Sort[e[[3]]],Sort[e[[4]]],e[[1]]}],
          With[{all={#,Expand[#/.flip]}&[Append[term,outer]]},If[symmetric,Join[all,Expand[all/.swap]],all]]],Most];
        (* the first unit, chart and image in which it integrates; the choice
           depends on the bases alone *)
        chosen=decayChoice[Map[First,Most/@images,{3}],First/@ps,Keys[nu]];
        If[!ListQ[chosen],chosen=None;
          Do[f=row[Most[images[[k]]],1];t=Join[f[[3]],mean[[3]]];
            If[f[[3]]==={} && l>1,Continue[]];
            density1=charted[Join[ps,f[[1]],mean[[1]]],t,charts[[j]],units[[l]]];
            If[density1=!=None && decayReducibleQ[density1[[2]],Join[h,t],limits],chosen={k,j,l};Break[]],
            {l,Length[units]},{j,Length[charts]},{k,Length[images]}];
          If[chosen===None,Throw[None,decayCutValue]];
          decayChoice[Map[First,Most/@images,{3}],First/@ps,Keys[nu]]=chosen];
        image=images[[chosen[[1]]]];chart=charts[[chosen[[2]]]];
        f=row[Most[image],Last[image]];t=Join[f[[3]],mean[[3]]];
        unit=units[[chosen[[3]]]];
        density1=charted[Join[ps,f[[1]],mean[[1]]],t,chart,unit];
        If[density1===None,Throw[None,decayCutValue]];
        front density1[[1]] decayCube[Join[h,t],density1[[2]],(f[[2]] mean[[2]])/.If[t==={},{},First[t]->unit First[t]]/.values/.chart[[1]]]]],
        rows]]],CoefficientRules[density,Join[symbols,marks]]]]]],decayCutValue];
