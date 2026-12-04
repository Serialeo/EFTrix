(* Coefficients in nu = transverse dimension minus two. The longitudinal
   density, its moment and the external normalization belong to the input.
   These identities integrate products of two inverse squared distances,
   or one inverse fourth power, on weighted disk comparison chambers.
   Numerical predicates on indicators leave the exact quadratures inert
   until their integration coordinates are supplied. *)
diskSets=Subsets[Range[3],{1,3}];
diskAll={1,2,3};
diskPairs=Table[Delete[diskAll,i],{i,3}];
diskPresent[s_,i_]:=Boole[s==={i}||s===diskPairs[[i]]];

(* Taylor coefficients of the exponential of a logarithmic jet. *)
diskExpCoefficient[n_,logs_]:=Module[{e={1}},
 Do[AppendTo[e,Sum[i logs[[i]] e[[j-i+1]],{i,j}]/j],{j,n}];Last[e]];
diskAngleLog[1]=Log[2];
diskAngleLog[j_]:=(-1)^j(2^(1-j)-1)Zeta[j]/j;
diskMoment[n_,t_,ang_]:=diskExpCoefficient[n,Table[If[j==1,t,0]+ang diskAngleLog[j],{j,n}]];
diskConv[a_,b_,n_]:=Sum[a[[j+1]] b[[n-j+1]],{j,0,n}];
(* Used only for explicit local elementary factors, never on measurements or integrals. *)
diskLocalJet[f_,v_,n_]:=CoefficientList[Normal[Series[f,{v,0,n}]]+v^(n+1),v][[1;;n+1]];
diskSlice[s_,z_,f_]:=Module[{v,w,x,jac},
 {x,jac}=radialSliceCoordinates[s,z,v,w];
 If[s===diskAll,Inactive[Integrate][jac f[x,s],{v,0,1},{w,0,1}],
   Inactive[Integrate][jac f[x,s],{v,0,1}]]];
diskWeight[x_,s_,power_]:=Total[(x[[s]]/Total[x[[s]]])^power];

(* Three jumps of the common squared radius. The last jump may coincide
   with the second; powers are taken BEFORE their difference. *)
diskBoundaries[x_,pos_,s_]:=Module[{d,hard,k,beam,merged,sw,other},
 d=Total[(Subtract@@pos[[#]])^2]&/@diskPairs;
 hard=First@Ordering[x,-1,Less];
 beam=Table[d[[i]](x[[hard]]/Max[x[[diskPairs[[i]]]]])^2,{i,3}];
 k=First@Ordering[beam,1,Less];sw=-Log[beam[[k]]];
 merged=-Log[Total[((x[[diskPairs[[k]]]].pos[[diskPairs[[k]]]])/Total[x[[diskPairs[[k]]]]]-pos[[k]])^2]];
 other=-Log[d[[hard]]];
 {{Boole[s===diskAll]-diskPresent[s,k],Min[sw,merged]},
  {diskPresent[s,k]-diskPresent[s,hard],sw},{diskPresent[s,hard]-Boole[Length[s]==1],Max[sw,other]}}];
diskRadialMoment[x:{__?NumericQ},r_?NumericQ,phi_?NumericQ,s_,b_,p_]:=Module[{terms},
 terms=diskBoundaries[x,{{0,0},{1,0},{r Cos[phi],r Sin[phi]}},s];
 (Total[(First[#] Last[#]^p)&/@Select[terms,First[#]!=0&]]-b (-2Log[r])^p)/p!];
diskCrossDensity[x_,s_,n_,scale_,density_,power_]:=Module[{r,phi,e,h,a,b,shape=0},
 e=Total[x[[s]]];h=2Log[scale/e]+Total[Log[x]];
 a=Boole[s===diskAll]-diskPresent[s,2];b=diskPresent[s,2]-Boole[Length[s]==1];
 If[n>=0,shape=Inactive[Integrate][2/(Pi r) Sum[
   diskMoment[n+1-p,h+Log[r Sin[phi]],1] diskRadialMoment[x,r,phi,s,b,p],{p,1,n+1}],
   {r,0,1},{phi,0,Pi}]];
 (density[x[[1]],x[[2]]]+density[x[[1]],x[[3]]]) diskWeight[x,s,power] (2(a-b)diskMoment[n+2,h,0]+shape)];
diskCrossCoefficient[n_Integer,z_,scale_,density_,power_]/;n>=-2:= Total[
 diskSlice[#,z,Function[{x,s},diskCrossDensity[x,s,n,scale,density,power]]]&/@If[TrueQ[z==1],{diskAll},Most[diskSets]]];

(* Absolute 12 opening a and spectator distance rho. Translation of the
   reference unit disk cancels the contribution below the lower a bound. *)
diskAreaDifference[x:{__?NumericQ},a_?NumericQ,rho_?NumericQ,phi_?NumericQ,s_]:=Module[
 {pos,d,beam,hard,k,axis,merge,measured,mid=diskPresent[s,3],one=Boole[Length[s]==1],full=Boole[s===diskAll]},
 pos={{0,0},{a,0},rho {Cos[phi],Sin[phi]}};
 d=Total[(Subtract@@pos[[#]])^2]&/@diskPairs;hard=First@Ordering[x,-1,Less];
 beam=Table[d[[i]](x[[hard]]/Max[x[[diskPairs[[i]]]]])^2,{i,3}];k=First@Ordering[beam,1,Less];
 axis[i_]:=x[[diskPairs[[i]]]].pos[[diskPairs[[i]]]]/Total[x[[diskPairs[[i]]]]]-pos[[i]];
 merge[i_]:=Total[axis[i]^2]<1;
 measured=If[beam[[k]]<1,If[merge[k],full,diskPresent[s,k]],If[d[[hard]]<1,diskPresent[s,hard],one]];
 measured-If[a<1,mid,one]-(full-mid)Boole[merge[3]]];
diskPairShape[x_,s_,n_]:=Module[{a,rho,phi,safe,tail},
 safe=Max[x[[1]],x[[2]]]/(4Max[x]);
 tail=diskPresent[s,1]+diskPresent[s,2]-2Boole[Length[s]==1]-Boole[s===diskAll]+diskPresent[s,3];
 (* 4 * 2^(nu-2)/((2+nu)(2-nu)) *)
 tail/4 Sum[Log[2]^(n-2j)/((n-2j)! 4^j),{j,0,Floor[n/2]}]+
 Inactive[Integrate][4rho/(Pi a^3) diskMoment[n,Log[a rho Sin[phi]],1] diskAreaDifference[x,a,rho,phi,s],
 {a,safe,1,2},{rho,Max[0,1-a],1+a},{phi,0,Pi}]];
diskPairProfile[1]={{1,1,1},0};
diskPairProfile[profile:{{_,_,_},_Integer}]:=profile;
diskPairBulkCoefficient[n_Integer,z_,scale_,power_,mask_,d_]/;n>=-2:=If[n<0,0,
 Total[diskSlice[#,z,Function[{x,s},(mask[[s]].(x[[s]]/Total[x[[s]]])^power) x[[3]]^(-d)(x[[3]]/(x[[1]]+x[[2]]))^2
   Sum[diskMoment[n-j,2Log[scale/z]+Total[Log[x]],0]diskPairShape[x,s,j],{j,0,n}]]]&/@Most[diskSets]]];

(* Taylor arrays for the two soft terms, and for the first moment of the
   hard jet. The angular normalization is a hemisphere measure. *)
diskSoftJets[y_,n_,kind_]:=Module[{v,t,c,u,l,q,terms=0,cap=0,angular,local,d},
 c=Cos[t];u=1/Max[y,1-y];
 Do[q=1-d;l=Min[c/d,u];
 Switch[kind,
 "A",terms+=4(d l^(2-v)/(2-v)+c(q u^(1-v)-l^(1-v))/(1-v)),
 "B",terms+=2((2v-1)d^2 l^(2-v)/(2-v)-(3v+1)d c l^(1-v)/(1-v)-c^2(l^(-v)-u^(-v)));
     cap-=d(1+q)u^(-v)/(2+v),
 "Member",terms+=4q(d l^(2-v)/(2-v)+c(u^(1-v)-l^(1-v))/(1-v))],{d,{y,1-y}}];
 angular=Table[diskMoment[j,Log[Sin[t]],1]/Pi,{j,0,n}];local=diskLocalJet[terms,v,n];
 Table[Inactive[Integrate][diskConv[angular,local,j],{t,0,Pi/2}],{j,0,n}]+diskLocalJet[cap,v,n]];

(* L(nu)=1/2 * 2^nu Gamma(1/2+nu/2)Gamma(1+nu/2)/
   (Sqrt[Pi] Gamma(1+nu)(1-nu)(1-nu/2)); duplication cancels the Gammas. *)
diskLens[j_]:=1-2^(-j-1);
diskJetExp[n_,t_]:=Table[t^j/j!,{j,0,n}];
diskOuterJet[n_,t_]:=Table[diskMoment[j,t,0],{j,0,n}];
diskIntK[low_,high_,k_]:=Inactive[Integrate][low,{k,0,1}]+Inactive[Integrate][high,{k,1,Infinity}];
diskPairAllJetCoefficient[n_Integer,scale_,power_,mask_,d_]/;n>=-2:=Module[
 {y,k,x,outer,aa,bb,vv,rigid,w,kv,regular=0,lo,hi,add,sub,j,p,ord=n+1},
 If[n== -2,Return[0]];
 x={k y,k(1-y),1}/(1+k);outer=diskOuterJet[ord,Log[y(1-y)]+2Log[scale]];
 aa=Last[mask] diskSoftJets[y,ord,"A"];bb=Last[mask] diskSoftJets[y,ord,"B"];
 vv=bb-(power+3-d)aa-3Prepend[Most[aa],0];rigid=Last[mask] Table[diskLens[j],{j,0,ord}];
 add=diskConv[outer,rigid/2+vv/3,ord];
 If[n>=0,
   add-=diskConv[outer,Table[Sum[3^(j-p)aa[[p+1]],{p,0,j}],{j,0,n}],n];
   w=(Last[mask]+k^power (Take[mask,2].{y^power,(1-y)^power}))/(1+k)^(power+3-d);
   kv=Table[diskPairShape[x,diskAll,j],{j,0,n}];
   hi=w diskConv[diskOuterJet[n,2Log[scale]+Log[y(1-y)]+2Log[k]-3Log[1+k]],kv,n]/k;
   sub=Table[rigid[[j+1]]+diskConv[diskJetExp[j,Log[k]],aa/k+vv,j],{j,0,n}];
   lo=hi-diskConv[diskOuterJet[n,2Log[scale]+Log[y(1-y)]+2Log[k]],sub,n]/k;
   regular=diskIntK[lo,hi,k]];
 Inactive[Integrate][add+regular,{y,0,1}]];

(* The constant part of g(z)=test(z) z^(-power-2nu) cancels on each partition.
   Subtract its linear soft moment before expanding in the regulator. *)
diskPairActionCoefficient[n_Integer,test_,scale_,power_,mask_,d_]/;n>=-2:=Module[
 {y,k,x,outer,aa,slope,soft,add,hi,lo,regular=0,ord=n+1,base,tagTerm},
 If[n== -2,Return[0]];
 x={k y,k(1-y),1}/(1+k);
 base=2Log[scale]+Log[y(1-y)];outer=diskOuterJet[ord,base];
 aa=Last[mask] diskSoftJets[y,ord,"Member"];
 slope=PadRight[Take[{Derivative[1][test][1]-power test[1],-2test[1]},UpTo[ord+1]],ord+1];
 soft=Table[diskConv[slope,aa,j],{j,0,ord}];add=diskConv[outer,soft,ord]/3;
 If[n>=0,
   tagTerm[s_]:=Module[{z=Total[x[[s]]],pref,shape},
     pref=(test[z]/z^power)diskOuterJet[n,base+2Log[k]-3Log[1+k]-2Log[z]]-
       test[1]diskOuterJet[n,base+2Log[k]-3Log[1+k]];
     shape=Table[diskPairShape[x,s,j],{j,0,n}];
     (mask[[s]].(x[[s]]^power)) diskConv[pref,shape,n]];
   hi=Total[tagTerm/@Most[diskSets]]/(k(1+k)^(3-d));
   lo=hi-diskConv[diskOuterJet[n,base+3Log[k]],soft,n]/k;
   regular=diskIntK[lo,hi,k]];
 Inactive[Integrate][add+regular,{y,0,1}]];

(* Each coefficient has an open-interval density, the mass from the full
   simplex support, and a weak action. In a power singularity the last
   also contains contact terms from the proper subsets. *)
FractionDistribution::usage="FractionDistribution[z,bulk,full,action] is a distribution on the unit fraction interval. bulk is its density function on the open interval, full the contribution of the full-simplex delta, and action a function of a smooth test function supported away from zero (or with sufficient vanishing there).";
FractionDistribution[v_?NumberQ,bulk_Function,_,_Function]/;0<v<1:=bulk[v];
PairDistribution::usage="PairDistribution[expression,z,test] pairs a linear combination of FractionDistribution objects in z with a test function, including all endpoint contact terms.";
PairDistribution[FractionDistribution[z_,_,_,action_],z_,test_]:=action[test];
PairDistribution[0,_,_]:=0;

SimplexDiskMoment::usage="SimplexDiskMoment[n,l,m,f,z,s] is the n-th Laurent coefficient in D-4 of the normalized disk-chamber integral with angular denominator multiplicity l, simplex moment m, longitudinal weight f and length s. For a repeated pole f={{w1,w2,w3},d} weights simplex points and multiplies the density by x3^(-d), where point 3 is opposite the repeated edge; f=1 is the unit weight. Normal gives its convergent quadratures and distribution action.";
SimplexDiskMoment /: Normal[SimplexDiskMoment[n_,1,m_,f_,z_,s_]] := Module[{q,bulk,full,test,w},
 bulk=Function[q,Evaluate[diskCrossCoefficient[n,q,s,f,m]]];
 full=diskCrossCoefficient[n,1,s,f,m];
 FractionDistribution[z,bulk,full,Function[test,Evaluate[full test[1]+Inactive[Integrate][bulk[w]test[w],{w,0,1}]]]]];
SimplexDiskMoment /: Normal[SimplexDiskMoment[n_,2,m_,profile_,z_,s_]] := Module[{q,test,mask,d},
 {mask,d}=diskPairProfile[profile];
 FractionDistribution[z,Function[q,Evaluate[diskPairBulkCoefficient[n,q,s,m,mask,d]]],diskPairAllJetCoefficient[n,s,m,mask,d],
   Function[test,Evaluate[diskPairActionCoefficient[n,test,s,m,mask,d]]]]];
(* The meromorphic germ is specified by its convergent Laurent expansion.
   j indexes ordinary derivatives of its holomorphic numerator. *)
SimplexDiskGerm::usage="SimplexDiskGerm[v,j,l,m,f,z,s] is the j-th derivative of the holomorphic numerator of the normalized disk integral in v=D-4. Normal gives its Taylor series in terms of the convergent disk moments.";
SimplexDiskGerm /: Normal[SimplexDiskGerm[v_,j_,l_,m_,f_,z_,s_]]:=Module[{k},
 Inactive[Sum][(k+j)!/k! v^k SimplexDiskMoment[k+j-(3-l),l,m,f,z,s],{k,0,Infinity}]];
SimplexDiskGerm[0,j_Integer?NonNegative,l_,m_,f_,z_,s_]:=
 j! SimplexDiskMoment[j-(3-l),l,m,f,z,s];
SimplexDiskGerm /: Derivative[k_Integer?Positive,0,0,0,0|{{0,0,0},0},0,0][SimplexDiskGerm]:=
 Function[{v,j,l,m,f,z,s},SimplexDiskGerm[v,j+k,l,m,f,z,s]];
diskGermValue[data_,dim_] := With[{nu=dim-4,l=data["Poles"]},
 data["Factor"]SimplexDiskGerm[nu,0,l,data["Moment"],data["Density"],data["Fraction"],data["Scale"]]/nu^(3-l)];
analyticExpressionStructureQ[SimplexDiskGerm[_,_Integer,1|2,_Integer,_,_,_]]:=True;
analyticExpressionStructureQ[_SimplexDiskMoment]:=True;

(* Expand each normalized moment only once, then use linearity in the
   common observation variable. The geometric delta is a component of
   the full action and is exposed separately for a support-resolved read. *)
FractionDistributionForm::usage="FractionDistributionForm[c,z] gives FractionDistribution[z,density,full,action] for a Laurent coefficient in SimplexDiskMoment objects. density[q] is its interior value, full the full-simplex endpoint, and action[test] its complete pairing.";
FractionDistributionForm[0,z_Symbol]:=FractionDistribution[z,Function[q,0],0,Function[f,0]];
FractionDistributionForm[expr:FractionDistribution[z_,_,_,_],z_]:=expr;
FractionDistributionForm[expr_,z_Symbol]:=Module[{atoms,weights,forms,q,test},
 atoms=DeleteDuplicates@Cases[expr,
   SimplexDiskMoment[_,_,_,_,z,_]|FractionDistribution[z,_,_,_],{0,Infinity}];
 If[atoms==={},Return[$Failed]];
 weights=Coefficient[expr,#]&/@atoms;
 If[!FreeQ[weights,_SimplexDiskMoment|_FractionDistribution] || !FreeQ[weights,z] ||
    Expand[expr-weights.atoms]=!=0,Return[$Failed]];
 forms=Replace[atoms,m_SimplexDiskMoment:>Normal[m],{1}];
 FractionDistribution[z,Function[q,Evaluate[weights.(#[[2]][q]&/@forms)]],weights.forms[[All,3]],
   Function[test,Evaluate[weights.(#[[4]][test]&/@forms)]]]];
PairDistribution[expr_,z_Symbol,test_]/;!FreeQ[expr,_SimplexDiskMoment|_FractionDistribution] &&
  FreeQ[expr,_EulerFractionMoment|_UnitIntervalPlus]:=
 With[{f=FractionDistributionForm[expr,z]},If[f===$Failed,$Failed,f[[4]][test]]];
