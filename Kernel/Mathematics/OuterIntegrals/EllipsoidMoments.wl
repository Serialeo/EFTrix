(* Moments of tangent affine forms on an ellipsoid. With
     P(x)=r^2-(x-c).A.(x-c), d=2 mu+m+1,
   the measure P^mu dx is the m-coordinate projection of the sphere S^d.
   An affine form L=h+l.(x-c) has a positive normalized form L/h
   when l/h is real and tangent; h retains its principal complex power.
   A positive affine form is tangent when
     r^2 l.Inverse[A].l=h^2.
   Zero, one and two tangent factors give a sphere volume, a Beta integral
   and the Gauss angular integral, respectively (Somogyi, arXiv:1101.3557,
   Eq. 49). Exponents remain independent in that formula; restrictions such
   as a+b=d are taken only in its meromorphic continuation. The starting
   domain is Re[mu]>-1 and Re[a_i]<Re[d]/2, with distinct tangent points.
   No regulator expansion is made here. *)
ClearAll[ellipsoidTangentMoment,outerEllipsoidReduce,ellipsoidContinuation];
ellipsoidContinuation=<|"Definition"->"EllipsoidTangentMoments",
  "Continuation"->"For P(x)=r^2-(x-c).A.(x-c)>0 in m coordinates, P(x)^mu dx is the projection of the sphere of dimension d=2 mu+m+1, with factor r^(2 mu+m) Gamma[mu+1]/(2 Sqrt[Det[A]] Pi^(mu+1)). For two affine tangent forms L_i=h_i+l_i.(x-c) with nonzero h_i and real normalized gradients l_i/h_i, L_i/h_i is positive on the open ellipsoid. Keep each principal power h_i^(-a_i), since multiplying h_i by L_i/h_i preserves its argument. With q=(1-r^2 l_1.Inverse[A].l_2/(h_1 h_2))/2, the sphere moment is 2^(d-a-b) Pi^(d/2) Gamma[d/2-a] Gamma[d/2-b] Hypergeometric2F1[a,b,d/2,1-q]/(h_1^a h_2^b Gamma[d/2] Gamma[d-a-b]). Its defining domain has Re[mu]>-1, Re[a]<Re[d]/2, Re[b]<Re[d]/2 and distinct tangent points. Continue this function meromorphically in the independent exponents mu,a,b first, then restrict them to the exponents in the supplied integrand. In particular a+b=d is a restriction of that continuation, not a claim that the unregulated integral converges on this hyperplane."|>;

ellipsoidTangentMoment[p_,mu_,forms_List,x_List,facts_] := Module[
  {m=Length[x],a,inv,c,r2,h,grad,alpha,d,q,angular,scale},
  If[!PolynomialQ[p,x] || Max[Total/@Keys[CoefficientRules[p,x]]]=!=2 || Length[forms]>2,Return[None]];
  a=Map[Together,-D[p,{x,2}]/2,{2}];
  If[!FreeQ[a,Alternatives@@x] || !AllTrue[Range[m],outerSignOn[Det[a[[1;;#,1;;#]]],facts]===1&],Return[None]];
  inv=Map[Together,Inverse[a],{2}];
  c=Together/@(inv.(D[p,{x}]/.Thread[x->0])/2);
  r2=Together[p/.Thread[x->c]];
  If[outerSignOn[r2,facts]=!=1,Return[None]];
  If[!AllTrue[forms,PolynomialQ[#[[1]],x] && Max[Total/@Keys[CoefficientRules[#[[1]],x]]]===1&],Return[None]];
  h=Together[(#[[1]]/.Thread[x->c])]&/@forms;
  If[MemberQ[h,0],Return[None]];
  (* On the ellipsoid, 1+(l/h).(x-c) is positive except at its tangent
     point. Multiplication by this positive real number preserves Arg[h],
     so L^p=h^p (L/h)^p on the principal branch even for negative or complex h. *)
  grad=MapThread[Together/@(D[#1[[1]],{x}]/#2)&,{forms,h}];
  If[!AllTrue[Flatten[grad],TrueQ[Refine[Element[#,Reals],facts]]&] ||
      !AllTrue[grad,Together[r2 #.inv.#-1]===0&],Return[None]];
  alpha=-forms[[All,2]];d=Expand[2mu+m+1];
  q=If[Length[forms]===2,Together[(1-r2 grad[[1]].inv.grad[[2]])/2],None];
  If[q=!=None && outerSignOn[q,facts]=!=1,Return[None]];
  scale=r2^(mu+m/2)/Sqrt[Det[a]] Gamma[mu+1]/(2 Pi^(mu+1));
  angular=Switch[Length[forms],
    0,2 Pi^((d+1)/2)/Gamma[(d+1)/2],
    1,2^(d-First[alpha]) Pi^(d/2) Gamma[d/2-First[alpha]]/Gamma[d-First[alpha]]/First[h]^First[alpha],
    2,2^(d-Total[alpha]) Pi^(d/2) Times@@(Gamma[d/2-#]&/@alpha)/
      (Gamma[d/2] Gamma[d-Total[alpha]]) Hypergeometric2F1[alpha[[1]],alpha[[2]],d/2,1-q]/Times@@(h^alpha)];
  <|"Value"->scale angular,"Conditions"->If[angular===0,{},Join[{Re[mu]>-1},Re[#]<Re[d]/2&/@alpha]]|>
];

(* Recognize a complete ellipsoidal fiber in the supplied support. The
   equivalence decision is mathematical form routing: additional cuts of
   the ellipsoid require a different integral. Other coordinates remain
   symbolic and retain their outer support. *)
outerEllipsoidReduce[split_Association,variables_List,facts_] := Module[
  {f=split["Integrand"],terms,pairs,rest,outer,local,polynomials,p,mu,values,parse},
  If[Length[variables]<2 || !FreeQ[f,Inactive|ScalarIntegral|Hypergeometric0F1|Hypergeometric2F1],Return[None]];
  If[!TrueQ[outerValidityOn[split["Validity"],variables,facts && split["Support"]]],Return[None]];
  parse[term_,x_,polynomial_] := Module[{factors,gram,power,remaining,coefficient,forms,result},
    factors=If[Head[term]===Times,List@@term,{term}];
    gram=Select[factors,MatchQ[#,Power[polynomial,_]]&];
    If[Length[gram]=!=1,Return[None,Module]];
    power=First[gram][[2]];
    If[!FreeQ[power,Alternatives@@x],Return[None,Module]];
    remaining=DeleteCases[factors,First[gram]];
    coefficient=Times@@Select[remaining,FreeQ[#,Alternatives@@x]&];
    forms=If[Head[#]===Power,List@@#,{#,1}]&/@Select[remaining,!FreeQ[#,Alternatives@@x]&];
    result=ellipsoidTangentMoment[polynomial,power,forms,x,local];
    If[result===None,None,<|"Value"->coefficient result["Value"],"Conditions"->result["Conditions"]|>]
  ];
  Do[rest=Complement[variables,pairs];
    terms=With[{expanded=Expand[f,Alternatives@@pairs]},If[Head[expanded]===Plus,List@@expanded,{expanded}]];
    outer=And@@Select[If[Head[split["Support"]]===And,List@@split["Support"],{split["Support"]}],FreeQ[#,Alternatives@@pairs]&];
    local=facts && outer;
    polynomials=DeleteDuplicates@Cases[First[terms],Power[b_,e_]/;
      !FreeQ[b,Alternatives@@pairs] && FreeQ[e,Alternatives@@pairs] && PolynomialQ[b,pairs] &&
      Max[Total/@Keys[CoefficientRules[b,pairs]]]===2:>b,{0,Infinity}];
    Do[values=parse[#,pairs,p]&/@terms;
      If[MemberQ[values,None],Continue[]];
      If[!outerScaleEmptyQ[Xor[split["Support"],p>0 && outer],facts],Continue[]];
      Sow[ellipsoidContinuation,outerExactContinuation];
      Return[<|"Variables"->rest,"Integrand"->Total[values[[All,"Value"]]],
        "Support"->outer,"Conditions"->Join@@values[[All,"Conditions"]]|>,Module],{p,polynomials}],
    {pairs,Subsets[variables,{2}]}];
  None
];
