(* Continuation of symmetric Beta-moment sums. This module reads the
   mathematical series itself: its parity-weighted Beta moments, binomial
   coefficients and shifted Gauss function. It sums the binomial and Gauss
   Taylor series under their defining moment integral, then integrates a
   complete ellipsoidal fiber when its affine exponents sum to the sphere
   dimension. No parameter is specialized or expanded.

   Stereographic projection from a tangent form removes the sphere measure
   under this exponent relation. With one strictly positive affine form,
   the resulting Euclidean integral has one massive denominator and zero
   or one massless denominator. Its value is a Gamma ratio or a Gauss
   function. A subsequent Beta--Gauss convolution can remove the Euler
   coordinate. A remaining Gauss function is an Euler density, ready for
   the ordinary cube integration and endpoint continuation. *)
ClearAll[momentSeriesDensity,momentEllipsoidFiber,momentUniqueValue,
  momentBetaGauss,momentGaussEuler,outerMomentSeriesReduce,momentContinuation];

momentContinuation=<|"Definition"->"BetaMomentEllipsoidContinuation",
 "Continuation"->"A symmetric moment is integral from -1 to 1 of t^n (1-t^2)^(b-1) dt = (1+(-1)^n) Beta[(n+1)/2,b]/2. Binomial and Gauss Taylor series are summed in their common absolute-convergence domain, then continued analytically with the same branches. For P=r^2-(x-c).A.(x-c)>0 in m coordinates, P^mu dx is the projection of the sphere of dimension d=2 mu+m+1, with factor r^(2 mu+m) Gamma[mu+1]/(2 Sqrt[Det[A]] Pi^(mu+1)). When the sum of affine exponents is d, stereographic projection from a positive tangent form L_0=h_0(1-n_0.n), of exponent c_0, gives a Euclidean massive integral. Write s_ij=r^2 l_i.Inverse[A].l_j/(h_i h_j), B=1-s_m0 and M^2=(1-s_mm)/B^2 for the strictly positive form of exponent b. With no other tangent form the sphere integral is 2^(d-c_0) Pi^(d/2) (M^2)^(d/2-b) Gamma[b-d/2]/(h_0^c_0 h_m^b B^b Gamma[b]). With one further tangent form of exponent a, A_1=1-s_10, multiply 2^(d-c_0) Pi^(d/2) (M^2)^(d/2-a-b)/(h_1^a h_0^c_0 h_m^b A_1^a B^b) by Gamma[a+b-d/2] Gamma[d/2-a] Hypergeometric2F1[a,a+b-d/2,d/2,1-2(1-s_1m)B/(A_1(1-s_mm))]/(Gamma[b] Gamma[d/2]). Start with Re[mu]>-1 and tangent exponents of real part below Re[d]/2. All Gamma, Beta and Gauss identities mean their meromorphic continuations from independent endpoint exponents; only afterwards restrict to the exponents of the supplied density. Euler's Gauss transformation and the Beta convolution with one Gauss numerator parameter equal to the sum of the endpoint parameters preserve this continuation. The final Gauss Euler density uses its defining domain Re[c]>Re[b]>0 and the principal branch continued from argument less than one."|>;

(* Recover the continuous moment density from a single symmetric moment.
   Integer powers of complex bases are retained in their original branches;
   splitting an exponent into its index-independent part and its integer
   index coefficients does not split the base. *)
momentSeriesDensity[sum:Inactive[Sum][_,__List],t_Symbol] := Catch[Module[
 {indices,term=First[sum],moments,moment,n,j,parity,gausses,gauss,k,a,b,c,z,
  stripped,factors,poch,other,parameters={},coefficient=1,weights,phi,arg},
 indices=Cases[Rest[List@@sum],{v_Symbol,0,Infinity}:>v];
 If[Length[indices]=!=Length[sum]-1,Throw[None,momentSeriesDensity]];
 moments=Cases[term,_Beta,{0,Infinity}];
 If[Length[moments]=!=1,Throw[None,momentSeriesDensity]];moment=First[moments];
 n=Expand[2moment[[1]]-1];j=Expand[n-Total[indices]];
 If[!IntegerQ[j] || j<0 || !FreeQ[moment[[2]],Alternatives@@indices],Throw[None,momentSeriesDensity]];
 parity=1+(-1)^n;
 If[FreeQ[term,parity],Throw[None,momentSeriesDensity]];
 gausses=Cases[term,_Hypergeometric2F1,{0,Infinity}];
 If[Length[gausses]=!=1,Throw[None,momentSeriesDensity]];gauss=First[gausses];
 k=Select[indices,!FreeQ[gauss,#]&];If[Length[k]=!=1,Throw[None,momentSeriesDensity]];k=First[k];
 {a,b,c,z}=List@@gauss/.k->0;
 If[!And@@Thread[Expand[Take[List@@gauss,3]-{a,b,c}]==k] || !FreeQ[gauss[[4]],k],Throw[None,momentSeriesDensity]];
 stripped=Cancel[(term/.{moment->1,parity->2,gauss->1})*
   Pochhammer[c,k] Factorial[k]/(Pochhammer[a,k] Pochhammer[b,k])];
 other=DeleteCases[indices,k];
 Do[poch=Cases[stripped,Pochhammer[p_,v]:>p,{0,Infinity}];
   If[Length[poch]=!=1,Throw[None,momentSeriesDensity]];
   AppendTo[parameters,Expand[First[poch]]];
   stripped=Cancel[stripped Factorial[v]/Pochhammer[First[poch],v]],{v,other}];
 If[!FreeQ[stripped,Pochhammer|Factorial],Throw[None,momentSeriesDensity]];
 factors=If[Head[stripped]===Times,List@@stripped,{stripped}];
 weights=AssociationThread[indices,ConstantArray[1,Length[indices]]];
 Do[If[FreeQ[factor,Alternatives@@indices],coefficient*=factor,
   If[Head[factor]=!=Power || !FreeQ[factor[[1]],Alternatives@@indices] ||
     !PolynomialQ[factor[[2]],indices] || Max[Total/@Keys[CoefficientRules[factor[[2]],indices]]]>1,
     Throw[None,momentSeriesDensity]];
   coefficient*=factor[[1]]^(factor[[2]]/.Thread[indices->0]);
   Do[weights[v]*=factor[[1]]^Coefficient[factor[[2]],v],{v,indices}]],{factor,factors}];
 weights=Factor/@weights;
 If[!And@@(PolynomialQ[#,k] && Exponent[#,k]<=1 && FreeQ[#,Alternatives@@other]&/@parameters),Throw[None,momentSeriesDensity]];
 phi=Times@@MapThread[(1-weights[#1]t)^(-(#2/.k->0))&,{other,parameters}];
 arg=Factor[z+weights[k]t Times@@MapThread[(1-weights[#1]t)^(-Coefficient[#2,k])&,{other,parameters}]];
 <|"Density"->coefficient t^j (1-t^2)^(moment[[2]]-1) phi Hypergeometric2F1[a,b,c,arg],"Weights"->Values[weights]|>
],momentSeriesDensity];

(* Affine moments with one massive form, one or two tangent forms, and
   exponent sum d. Geometry is supplied by the ellipsoid form decision. *)
momentUniqueValue[mu_,forms_List,r2_,mat_,center_List,x_List,facts_] := Module[
 {h,gradient,sij,tangent,massive,m,pole,b,c,d,aa,bb,mass,a,k,z,value,inv=Inverse[mat]},
 If[!MemberQ[{2,3},Length[forms]],Return[None]];
 h=Factor[(#[[1]]/.Thread[x->center])]&/@forms;
 If[!AllTrue[h,outerSignOn[#,facts]===1&],Return[None]];
 gradient=D[#[[1]],{x}]&/@forms;
 sij=Table[Factor[r2 gradient[[i]].inv.gradient[[j]]/(h[[i]]h[[j]])],{i,Length[forms]},{j,Length[forms]}];
 tangent=Select[Range[Length[forms]],sij[[#,#]]===1&];massive=Complement[Range[Length[forms]],tangent];
 d=Expand[2mu+Length[x]+1];
 If[Length[massive]=!=1 || tangent==={} || Expand[Total[forms[[All,2]]]+d]=!=0,Return[None]];
 m=First[massive];pole=Last[tangent];b=-forms[[m,2]];c=-forms[[pole,2]];
 bb=Factor[1-sij[[m,pole]]];mass=Factor[(1-sij[[m,m]])/bb^2];
 If[outerSignOn[bb,facts]=!=1 || outerSignOn[mass,facts]=!=1,Return[None]];
 value=2^(d-c) Pi^(d/2) mass^(d/2-b) Gamma[b-d/2]/(h[[pole]]^c h[[m]]^b bb^b Gamma[b]);
 If[Length[tangent]===2,
   k=First[tangent];a=-forms[[k,2]];aa=Factor[1-sij[[k,pole]]];
   If[outerSignOn[aa,facts]=!=1,Return[None]];
   z=Factor[1-2(1-sij[[k,m]])bb/(aa*(1-sij[[m,m]]))];
   value=2^(d-c)Pi^(d/2)mass^(d/2-a-b)Gamma[a+b-d/2]Gamma[d/2-a]/(Gamma[b]Gamma[d/2])*
     Hypergeometric2F1[a,a+b-d/2,d/2,z]/(h[[k]]^a h[[pole]]^c h[[m]]^b aa^a bb^b)];
 <|"Value"->r2^(mu+Length[x]/2)/Sqrt[Det[mat]] Gamma[mu+1]/(2Pi^(mu+1)) value,
   "Conditions"->Join[{Re[mu]>-1},Re[-forms[[#,2]]]<Re[d]/2&/@tangent]|>
];

(* Factor each original rational base before raising its constant to its
   exponent. All variable factors are oriented positive on the ellipsoid;
   their combined constant retains the original principal branch. *)
momentEllipsoidFiber[f_,p_,x_List,facts_] := Catch[Module[
 {mat,center,r2,coefficient=1,pairs={},mu=0,factors,base,exponent,rat,baseCoefficient,fl,power,base2,ratio,h,sign,result},
 If[!PolynomialQ[p,x] || Max[Total/@Keys[CoefficientRules[p,x]]]=!=2,Throw[None,momentEllipsoidFiber]];
 mat=Map[Together,-D[p,{x,2}]/2,{2}];
 If[!FreeQ[mat,Alternatives@@x] || !AllTrue[Range[Length[x]],outerSignOn[Det[mat[[1;;#,1;;#]]],facts]===1&],Throw[None,momentEllipsoidFiber]];
 center=Together/@(Inverse[mat].(D[p,{x}]/.Thread[x->0])/2);r2=Factor[p/.Thread[x->center]];
 If[outerSignOn[r2,facts]=!=1,Throw[None,momentEllipsoidFiber]];
 factors=If[Head[f]===Times,List@@f,{f}];
 Do[If[FreeQ[factor,Alternatives@@x],coefficient*=factor;Continue[]];
   {base,exponent}=If[Head[factor]===Power,List@@factor,{factor,1}];rat=Together[base];baseCoefficient=1;
   If[!FreeQ[exponent,Alternatives@@x] || !AllTrue[{Numerator[rat],Denominator[rat]},PolynomialQ[#,x]&],Throw[None,momentEllipsoidFiber]];
   Do[fl=FactorList[component[[1]]];
     Do[power=exponent component[[2]] multiplicity[[2]];base2=multiplicity[[1]];
       Which[
         FreeQ[base2,Alternatives@@x],baseCoefficient*=base2^(component[[2]] multiplicity[[2]]),
         FreeQ[ratio=Factor[base2/p],Alternatives@@x],mu+=power;baseCoefficient*=ratio^(component[[2]] multiplicity[[2]]),
         Max[Total/@Keys[CoefficientRules[base2,x]]]===1,
           h=Factor[base2/.Thread[x->center]];sign=outerSignOn[h,facts];
           If[sign===0,Throw[None,momentEllipsoidFiber]];
           AppendTo[pairs,{sign base2,power}];baseCoefficient*=sign^(component[[2]] multiplicity[[2]]),
         True,Throw[None,momentEllipsoidFiber]],{multiplicity,fl}],
     {component,{{Numerator[rat],1},{Denominator[rat],-1}}}];
   coefficient*=baseCoefficient^exponent,{factor,factors}];
 pairs=Select[List@@@Normal@GroupBy[pairs,First->Last,Total],Expand[Last[#]]=!=0&];
 result=momentUniqueValue[mu,pairs,r2,mat,center,x,facts];
 If[result===None,None,Append[result,"Value"->coefficient result["Value"]]]
],momentEllipsoidFiber];

(* Euler's integral for one top-level Gauss factor. Its branches are the
   continuation from a real argument below one. *)
momentGaussEuler[f_,v_Symbol] := Module[{hg=Cases[If[Head[f]===Times,List@@f,{f}],_Hypergeometric2F1],a,b,c,z},
 If[Length[hg]=!=1,Return[None]];hg=First[hg];{a,b,c,z}=List@@hg;
 <|"Value"->(f/.hg->1)Gamma[c]/(Gamma[a]Gamma[c-a])v^(a-1)(1-v)^(c-a-1)(1-z v)^(-b),
   "Conditions"->{Re[c]>Re[a]>0}|>
];

(* A Beta integral, or its Gauss convolution when a numerator parameter
   equals the sum of the endpoint parameters. Try Euler's transformation
   as well; it can cancel a unit multiplying the Gauss function. *)
momentBetaGauss[f_,v_Symbol,facts_] := Module[
 {hg,forms={f},g,factors,own,a,b,index,kernel,coefficient},
 hg=DeleteDuplicates@Cases[f,h_Hypergeometric2F1/;!FreeQ[h,v],{0,Infinity}];
 If[Length[hg]>1,Return[None]];
 If[hg=!={},hg=First[hg];AppendTo[forms,outerPositivePowers[(f/.hg->1)(1-hg[[4]])^(hg[[3]]-hg[[1]]-hg[[2]]),facts]*
   Hypergeometric2F1[hg[[3]]-hg[[1]],hg[[3]]-hg[[2]],hg[[3]],hg[[4]]]]];
 Do[g=form/.Power[base_,exponent_]:>base^Expand[exponent];
   kernel=Cases[If[Head[g]===Times,List@@g,{g}],h_Hypergeometric2F1/;!FreeQ[h,v]];
   If[Length[kernel]>1,Continue[]];
   factors=If[Head[#]===Times,List@@#,{#}]&[g/.If[kernel==={},{},First[kernel]->1]];
   own=Select[factors,!FreeQ[#,v]&];
   If[!AllTrue[own,MatchQ[#,Power[v|1-v,e_]/;FreeQ[e,v]]&],Continue[]];
   a=Expand[1+Total[Cases[own,Power[v,e_]:>e]]];b=Expand[1+Total[Cases[own,Power[1-v,e_]:>e]]];
   coefficient=Times@@Select[factors,FreeQ[#,v]&];
   If[kernel==={},Return[<|"Value"->coefficient Gamma[a]Gamma[b]/Gamma[Expand[a+b]],"Conditions"->{Re[a]>0,Re[b]>0}|>,Module]];
   kernel=First[kernel];
   If[!FreeQ[Take[List@@kernel,3],v] || !FreeQ[Together[kernel[[4]]/v],v],Continue[]];
   index=SelectFirst[{1,2},Expand[kernel[[#]]-a-b]===0&,None];If[index===None,Continue[]];
   Return[<|"Value"->coefficient Gamma[a]Gamma[b]/Gamma[Expand[a+b]] Hypergeometric2F1[kernel[[3-index]],a,kernel[[3]],Together[kernel[[4]]/v]],
     "Conditions"->{Re[a]>0,Re[b]>0}|>,Module],{form,forms}];
 None
];

(* Only a successful exact fiber reduction changes the supplied integral.
   Other moment sums keep their original representation. *)
outerMomentSeriesReduce[f_,variables_List,domains_Association,facts_] := Module[
 {sums,t=executionSymbol["moment"],y=executionSymbol["fiber"],u=executionSymbol["euler"],w=executionSymbol["euler"],
  data,roots,r,delta,p,domain,body,gauss,expanded,pairs,rest,outer,result,continued,conditions,value,marker,coefficient},
 sums=DeleteDuplicates@Cases[f,Inactive[Sum][___],{0,Infinity}];
 If[Length[sums]=!=1 || !FreeQ[f/.First[sums]->1,Inactive[Sum]],Return[None]];
 coefficient=f/.First[sums]->marker;
 If[!PolynomialQ[coefficient,marker] || Exponent[coefficient,marker]=!=1 ||
   (coefficient/.marker->0)=!=0,Return[None]];
 coefficient=coefficient/.marker->1;
 data=momentSeriesDensity[First[sums],t];If[data===None,Return[None]];
 domain=And@@(domains[#][[1]]<#<domains[#][[2]]&/@variables);
 roots=DeleteDuplicates@Cases[data["Weights"],Power[q_,1/2],{0,Infinity}];
 Do[delta=Together[r^2];
   If[!PolynomialQ[delta,variables] || outerSignOn[delta,facts && domain]=!=1,Continue[]];
   body=(coefficient data["Density"]/.t->y/r)/r;
   gauss=momentGaussEuler[body,u];If[gauss===None,Continue[]];
   p=delta-y^2;
   expanded=outerPositivePowers[gauss["Value"]/.Power[base_,exponent_]:>Factor[base]^Expand[exponent],
     facts && domain && p>0 && 0<u<1];
   Do[pairs={v,y};rest=DeleteCases[variables,v];
     outer=And@@(domains[#][[1]]<#<domains[#][[2]]&/@rest) && 0<u<1;
     If[!outerScaleEmptyQ[Xor[domain && p>0 && 0<u<1,outer && p>0],facts],Continue[]];
     result=momentEllipsoidFiber[expanded,p,pairs,facts && outer];If[result===None,Continue[]];
     value=outerPositivePowers[result["Value"],facts && outer];
     continued=momentBetaGauss[value,u,facts && outer];If[continued===None,Continue[]];
     value=continued["Value"]/.Beta[a_,b_]:>Gamma[a]Gamma[b]/Gamma[Expand[a+b]];
     conditions={gauss["Conditions"],result["Conditions"],continued["Conditions"]};
     If[value=!=0 && !FreeQ[value,_Hypergeometric2F1],
       gauss=momentGaussEuler[value,w];If[gauss===None,Continue[]];
       value=outerPositivePowers[gauss["Value"],facts && outer && 0<w<1];
       rest=Append[rest,w];AppendTo[conditions,gauss["Conditions"]]];
     (* These are the separate defining regions of successively continued
        identities, not a simultaneous restriction on their final value. *)
     Sow[Append[momentContinuation,"IdentityStartingDomains"->conditions],outerExactContinuation];
     Return[<|"Variables"->rest,"Domains"->Join[KeyTake[domains,rest],<|w->{0,1}|>],
       "Integrand"->value,"Conditions"->{}|>,Module],
     {v,Select[variables,Exponent[delta,#]===2&]}],{r,roots}];
 None
];
