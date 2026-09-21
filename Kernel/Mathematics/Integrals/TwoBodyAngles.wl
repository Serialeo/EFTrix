(* Uniform two-body massless angular moments in D dimensions. The variables
   u,v are the two normalized projections of one daughter on two null rays;
   y is the pair invariant divided by the product of total projections.
   Their rest-frame direction cosine is 1-2 y. Rational angular input is
   decomposed algebraically; no color structure or amplitude is supplied. *)
ClearAll[twoBodyAngleFailure,twoBodyDirectionMoment,twoBodyPolynomialMoment,
  twoBodySinglePoleMoment,twoBodyAngularAverage,twoBodyPhaseSpaceVolume,
  twoBodyEndpointMonomials,kampeDeFerietPochhammerProduct,
  KampeDeFerietSeriesTerm];
twoBodyAngleFailure[tag_,data_:<||>] := Failure[tag,data];

(* Standard Kampé de Fériet double hypergeometric series:

     Sum_{m,n>=0}
       prod_i (a_i)_(m+n) prod_j (b_j)_m prod_k (c_k)_n
       --------------------------------------------------- x^m y^n/(m! n!).
       prod_i (d_i)_(m+n) prod_j (e_j)_m prod_k (f_k)_n

   IRKampeDeFeriet is an inert exact special-function head. Its physical uses
   below are derived first on a nonempty absolutely convergent double-series
   domain and then continued meromorphically in the parameters and along the
   negative real finite-regulator argument, without crossing the Gauss cut. *)
kampeDeFerietPochhammerProduct[list_List,k_Integer?NonNegative] :=
  Times@@(Pochhammer[#,k]&/@list);

KampeDeFerietSeriesTerm[
  IRKampeDeFeriet[
    combinedNumerator_List,
    firstNumerator_List,
    secondNumerator_List,
    combinedDenominator_List,
    firstDenominator_List,
    secondDenominator_List,
    x_,
    y_
  ],
  m_Integer?NonNegative,
  n_Integer?NonNegative
] := Together[
  kampeDeFerietPochhammerProduct[combinedNumerator,m+n] *
  kampeDeFerietPochhammerProduct[firstNumerator,m] *
  kampeDeFerietPochhammerProduct[secondNumerator,n] *
  x^m y^n /
  (
    kampeDeFerietPochhammerProduct[combinedDenominator,m+n] *
    kampeDeFerietPochhammerProduct[firstDenominator,m] *
    kampeDeFerietPochhammerProduct[secondDenominator,n] *
    m! n!
  )
];
KampeDeFerietSeriesTerm[___] :=
  twoBodyAngleFailure["KampeDeFerietFunctionAndNonnegativeIndicesRequired"];

twoBodyDirectionMoment[a_Integer?NonNegative,b_Integer?NonNegative,w_,d_] := Module[{r},
  If[OddQ[a+b],Return[0]];
  Sum[If[EvenQ[a-r]&&EvenQ[b-r],
    Binomial[a,r]Binomial[b,r]r! Factorial2[a-r-1]Factorial2[b-r-1]w^r,
    0],{r,0,Min[a,b]}]/(2^((a+b)/2)Pochhammer[d/2,(a+b)/2])
];
twoBodyPolynomialMoment[i_Integer?NonNegative,j_Integer?NonNegative,y_,dim_] :=
  Expand[Sum[Binomial[i,a]Binomial[j,b](-1)^(a+b)
    twoBodyDirectionMoment[a,b,1-2y,dim-1],{a,0,i},{b,0,j}]/2^(i+j)];

twoBodySinglePoleMoment[j_Integer?NonNegative,r_Integer?Positive,endpoint_,y_,dim_] := Module[
  {H=(dim-2)/2,w=1-2y,u,x,poly,coefficients},
  If[!MemberQ[{0,1},endpoint],Return[twoBodyAngleFailure["AngularEndpointRequired"]]];
  x=1-2u;
  poly=Expand[Sum[Binomial[j,a](-1)^a Sum[
    Binomial[a,2h](w x)^(a-2h)((1-w^2)(1-x^2))^h
      Pochhammer[1/2,h]/Pochhammer[H,h],{h,0,Floor[a/2]}],{a,0,j}]/2^j];
  If[endpoint===1,poly=Expand[poly/.u->1-u]];
  coefficients=CoefficientList[poly,u];
  Sum[coefficients[[k+1]]Beta[H+k-r,H]/Beta[H,H],{k,0,Length[coefficients]-1}]
];

(* In the pair rest frame, u=(1-a.h)/2 and v=(1-b.h)/2 with a^2=b^2=h^2=1 and a.b=1-2 y. Polynomial moments are the isotropic Wick-pair contractions divided by d(d+2)..., d=D-1. Conditional transverse-sphere moments and a marginal Beta(H,H) density give single-pole polynomial moments. Combining two null inverse powers by a Feynman parameter and the same angular Beta integral gives Beta(H-r,H-s)/Beta(H,H) times 2F1(r,s;H;1-y); reversing one direction changes 1-y to y. These identities are continued only after their initial endpoint convergence domains are specified. *)
twoBodyAngularAverage[expression_,{u_,v_},y_,dim_] := Catch[Module[
  {H=(dim-2)/2,apart,terms,fail,evaluate,answer,plainResidual,
   initialPowers={}},
  fail[tag_,data_:<||>] := Throw[twoBodyAngleFailure[tag,data],twoBodyAngleTag];
  apart=Expand[Apart[Together[expression],u]];
  apart=Expand[Total[Apart[#,v]&/@If[Head[apart]===Plus,List@@apart,{apart}]]];
  plainResidual=Cancel[Together[expression-apart]];
  If[plainResidual=!=0,fail["AngularPartialFractionReconstructionFailed"]];
  terms=If[Head[apart]===Plus,List@@apart,{apart}];
  evaluate[term_] := Module[{num,den,factors,constant=1,p={0,0,0,0},base,pow,a,
      normDen,coeffs,ru,rv,eu,ev,contribution,val,i,j},
    If[term===0,Return[0]];
    num=Numerator[Together[term]];den=Denominator[Together[term]];
    If[!PolynomialQ[num,{u,v}],fail["PolynomialAngularNumeratorRequired"]];
    factors=FactorList[den];
    Do[base=factor[[1]];pow=factor[[2]];
      Which[
        FreeQ[base,u|v],constant*=base^pow,
        !FreeQ[base,u]&&FreeQ[base,v],
          a=Coefficient[base,u];
          Which[Expand[base-a u]===0,constant*=a^pow;p[[1]]+=pow,
            Expand[base-a(u-1)]===0,constant*=(-a)^pow;p[[2]]+=pow,
            True,fail["OnlyEndpointAngularPolesSupported",<|"Factor"->base|>]],
        !FreeQ[base,v]&&FreeQ[base,u],
          a=Coefficient[base,v];
          Which[Expand[base-a v]===0,constant*=a^pow;p[[3]]+=pow,
            Expand[base-a(v-1)]===0,constant*=(-a)^pow;p[[4]]+=pow,
            True,fail["OnlyEndpointAngularPolesSupported",<|"Factor"->base|>]],
        True,fail["SeparatedProjectionPolesRequired",<|"Factor"->base|>]],{factor,factors}];
    normDen=constant u^p[[1]](1-u)^p[[2]]v^p[[3]](1-v)^p[[4]];
    If[Cancel[Together[den-normDen]]=!=0,fail["AngularDenominatorReconstructionFailed"]];
    If[p[[1]]p[[2]]=!=0||p[[3]]p[[4]]=!=0,fail["OneEndpointPerProjectionAfterPartialFractionsRequired"]];
    ru=p[[1]]+p[[2]];rv=p[[3]]+p[[4]];eu=If[p[[1]]>0,0,1];ev=If[p[[3]]>0,0,1];
    AppendTo[initialPowers,{ru,rv}];coeffs=CoefficientRules[num,{u,v}];
    val=Total[Map[Function[c,
      {i,j}=First[c];
      Which[
        ru===0&&rv===0,contribution=twoBodyPolynomialMoment[i,j,y,dim],
        ru>0&&rv===0&&i===0,contribution=twoBodySinglePoleMoment[j,ru,eu,y,dim],
        ru===0&&rv>0&&j===0,contribution=twoBodySinglePoleMoment[i,rv,ev,y,dim],
        ru>0&&rv>0&&i===0&&j===0,
          contribution=Beta[H-ru,H-rv]/Beta[H,H]
            Hypergeometric2F1[ru,rv,H,If[eu===ev,1-y,y]],
        True,fail["ReducedAngularPoleNumeratorRequired",<|"Term"->term,"Powers"->First[c]|>]];
      If[FailureQ[contribution],Throw[contribution,twoBodyAngleTag]];
      Last[c]contribution/constant],coeffs]];
    val
  ];
  answer=Total[evaluate/@terms];
  <|"Expression"->answer,"SourceExpression"->expression,
    "ReconstructionResidual"->plainResidual,
    "InitialAngularDomain"->(0<y<1&&Re[H]>Max[0,Sequence@@Flatten[initialPowers]])|>
],twoBodyAngleTag];

twoBodyPhaseSpaceVolume[dim_] := Module[{omega},
  omega=2Pi^((dim-1)/2)/Gamma[(dim-1)/2];
  <|"Coefficient"->(2Pi)^(2-dim)omega/(8*2^(dim-4)),"InvariantPower"->(dim-4)/2,
    "Definition"->"Integral [dk1][dk2] (2 Pi)^D delta^D(K-k1-k2), [dk]=d^Dk delta_+(k^2)/(2 Pi)^(D-1). In the rest frame the energy delta fixes |k1|=sqrt(K^2)/2 with Jacobian 1/2; the displayed coefficient multiplies (K^2)^((D-4)/2)."|>
];

(* Preserve common endpoint zeros before expanding a polynomial numerator.
   In particular (1-y) F(y) is not split into separately nonintegrable Euler
   moments. This is ordinary rational algebra with exact reconstruction. *)
twoBodyEndpointMonomials[expression_,y_] := Module[
  {num,den,factors,constant=1,a=0,b=0,residual=1,base,pow,c,poly,rows,check},
  num=Numerator[Together[expression]];den=Denominator[Together[expression]];
  If[num===0,Return[{}]];
  factors=Join[FactorList[num],({#[[1]],-#[[2]]}&/@FactorList[den])];
  Do[base=f[[1]];pow=f[[2]];
    Which[FreeQ[base,y],constant*=base^pow,
      Expand[base-Coefficient[base,y]y]===0,
        c=Coefficient[base,y];a+=pow;constant*=c^pow,
      Expand[base-Coefficient[base,y](y-1)]===0,
        c=Coefficient[base,y];b+=pow;constant*=(-c)^pow,
      pow>=0,residual*=base^pow,
      True,Return[twoBodyAngleFailure["EulerEndpointRationalFactorsRequired",<|"Factor"->base|>],Module]],{f,factors}];
  poly=Expand[residual];If[!PolynomialQ[poly,y],Return[twoBodyAngleFailure["PolynomialEulerEndpointRemainderRequired"]]];
  rows=MapIndexed[<|"Coefficient"->constant #1,"Powers"->{a+First[#2]-1,b}|>&,CoefficientList[poly,y]];
  rows=Select[rows,#["Coefficient"]=!=0&];
  check=Cancel[Together[expression-Total[#["Coefficient"]y^#["Powers"][[1]](1-y)^#["Powers"][[2]]&/@rows]]];
  If[check=!=0,twoBodyAngleFailure["EulerEndpointMonomialReconstructionFailed"],rows]
];

(* Explicitly limited subtraction theorem for unit transverse powers. The
   template is a mathematical rational density, not a process/color channel.
   Its angular image is derived by the same general sphere-moment algorithm;
   no hypergeometric parameter tuple or integrated coefficient is supplied. *)
ClearAll[twoBodyUnitEndpointSplit];
twoBodyUnitEndpointSplit[input_, angular_Association, variables : {u_,v_}, y_, dim_, power_] := Module[
  {template, image, basis, candidate, numerator, denominator, coefficient,
   connected, remainder, residual, commonDomain},
  If[!SameQ[angular["SourceExpression"],input] ||
      angular["ReconstructionResidual"]=!=0,
    Return[twoBodyAngleFailure["UnitEndpointAngularSourceMismatch"]]];
  template=1/(u(1-u)v(1-v));
  image=twoBodyAngularAverage[template,variables,y,dim];
  If[FailureQ[image],Return[image]];
  basis=DeleteDuplicates@Cases[image["Expression"],g_Hypergeometric2F1 /; g[[4]]===y :> g,{0,Infinity}];
  If[Length[basis]=!=1,Return[twoBodyAngleFailure["UnitEndpointAngularImageUnresolved"]]];
  candidate=First[basis];
  numerator=Together[Coefficient[Expand[angular["Expression"]],candidate]];
  denominator=Together[Coefficient[Expand[image["Expression"]],candidate]];
  coefficient=FullSimplify[FunctionExpand[Limit[numerator/denominator,y->1]]];
  If[!FreeQ[coefficient,_Limit|Indeterminate|ComplexInfinity|_DirectedInfinity],
    Return[twoBodyAngleFailure["FiniteUnitEndpointCoefficientRequired"]]];
  If[coefficient=!=0 && power=!=-2,
    Return[twoBodyAngleFailure["OutsideUnitTransverseEndpointScope",<|"InvariantPower"->power|>]]];
  connected=Expand[angular["Expression"]-coefficient image["Expression"]];
  (* The same sphere measure acts linearly on the common initial domain.
     Subtract its already computed template image; do not integrate the
     remainder a second time. Check both algebraic decompositions exactly. *)
  remainder=Together[input-coefficient template];
  residual=Cancel[Together[input-remainder-coefficient template]];
  If[residual=!=0 ||
      Expand[angular["Expression"]-connected-coefficient image["Expression"]]=!=0,
    Return[twoBodyAngleFailure["UnitEndpointAngularReconstructionFailed"]]];
  commonDomain=angular["InitialAngularDomain"] && image["InitialAngularDomain"];
  <|"Coefficient"->coefficient,"RationalTemplate"->template,
    "TemplateAngularImage"->image["Expression"],"ConnectedAngularDensity"->connected,
    "ReconstructionResidual"->residual,"InitialAngularDomain"->commonDomain,
    "Scope"->"Only the nonuniform family W^(-2)/(u(1-u)v(1-v))=1/(k1perp^2 k2perp^2) is subtracted. Other unsuppressed endpoint families must fail the caller's uniformity check."|>
];
