(* One full Lorentz integral with two massless quadratic endpoints and two
   null linear families. All scalar products are coordinates; no graph or EFT
   identity enters. The boundary phases follow from Schwinger parameters and
   the Lorentzian Gaussian. Polynomial numerators are reduced by an exact
   affine change of scalar coordinates, not by a table of master answers. *)
ClearAll[nullEulerFailure,nullEulerMaster,nullEulerLinearApart,
  nullEulerTermAdmission,nullEulerAdmission,nullEulerEvaluateAdmitted,nullEulerEvaluate,neQuad,nePlus,neMinus,neScalarCoordinate];
nullEulerFailure[tag_,d_:<||>] := Failure[tag,d];

(* Integral measure here is d^D l, without a (2 Pi)^(-D) factor. That factor
   already belongs to the source density. cp,cm are roots 0 or -1 after a
   translation of l and positive rescaling of the external null momentum. *)
nullEulerMaster[a_Integer,b_Integer,r_Integer,s_Integer,cp_,cm_,sp_,sm_,branch_,kp_,km_,dim_] := Module[
  {lambda,delta,kapp,kamm,X,Y,sigp,sigm,sgwp,sgwm,angle,gammaFactor},
  If[!MemberQ[{0,-1},cp]||!MemberQ[{0,-1},cm]||
      !AllTrue[{sp,sm,branch},MemberQ[{-1,1},#]&],
    Return[nullEulerFailure["ExplicitNullEulerEndpointsAndCausalSignsRequired"]]];
  (* With a missing null denominator, the remaining denominators contain only
     one null direction and the null transfer. Lorentz null rescaling and full
     loop dilation give incompatible nonzero generic-D characters. Polynomial
     tensor numerators do not add a scalar scale. This is the meromorphic
     massless on-shell integral, not a limit of an off-shell renormalized one. *)
  If[r<=0 || s<=0,Return[0]];
  lambda=a+b;delta=dim/2-lambda;kapp=r-delta;kamm=s-delta;
  X=b-If[cp===0,kapp,0]-If[cm===0,kamm,0];
  Y=a-If[cp===-1,kapp,0]-If[cm===-1,kamm,0];
  (* Cancel identical endpoint Gamma factors BEFORE integer indices are
     substituted. This is the analytic continuation of the Feynman simplex
     distribution and also handles polynomial quadratic numerators. *)
  gammaFactor=Which[
    cp===0&&cm===0,If[b<=0,0,Gamma[X]/Gamma[b]],
    cp===-1&&cm===-1,If[a<=0,0,Gamma[Y]/Gamma[a]],
    True,If[a<=0||b<=0,0,Gamma[X]Gamma[Y]/(Gamma[a]Gamma[b])]
  ];
  If[gammaFactor===0,Return[0]];
  gammaFactor*=Gamma[delta]Gamma[kapp]Gamma[kamm]/(Gamma[r]Gamma[s]Gamma[X+Y]);
  sigp=branch sp;sigm=branch sm;
  sgwp=sigp If[cp===0,1,-1];sgwm=sigm If[cm===0,1,-1];
  angle=-lambda-(r+s)/2-If[sigp sigm===1,delta,0]+(kapp sgwp+kamm sgwm)/2;
  branch I Pi^(dim/2) sigp^r sigm^s Exp[branch I Pi angle] kp^-kapp km^-kamm gammaFactor
];

(* Parallel affine denominators with distinct real roots can be decomposed by
   ordinary partial fractions. Their coefficients have a finite boundary limit
   because the root differences are nonzero multiples of a positive external
   projection. Same-root same-side products share their meromorphic boundary
   power; coincident opposite sides are rejected, never canceled silently. *)
nullEulerLinearApart[expr_,head_,variable_,scale_,loopVariables_List] := Catch[Module[
  {dens,roots,plain,result,restore,normalized,root},
  dens=DeleteDuplicates@Cases[expr,d:head[_,_]:>d,{0,Infinity}];
  If[dens==={},Return[expr,Module]];
  roots=First/@dens;
  If[!DuplicateFreeQ[roots],Throw[nullEulerFailure["CoincidentOppositeNullBoundaryValues",<|"Denominators"->dens|>],nullEulerApartTag]];
  plain=expr/.d:head[root_,sign_]:>variable+root scale;
  result=Apart[plain,variable];
  If[Cancel[Together[result-plain]]=!=0,
    Throw[nullEulerFailure["ParallelNullPartialFractionReconstructionFailed"],nullEulerApartTag]];
  restore[Power[base_,power_Integer?Negative]] /; !FreeQ[base,variable] := Module[{c,v,hit},
    v=Expand[base];c=Coefficient[v,variable];
    If[c===0 || !FreeQ[c,variable] || Exponent[v,variable]=!=1,
      Throw[nullEulerFailure["LinearNullPartialFractionPoleRequired",<|"Base"->base|>],nullEulerApartTag]];
    root=Cancel[Together[(v-c variable)/(c scale)]];
    hit=Select[dens,SameQ[First[#],root]&];
    If[Length[hit]=!=1,Throw[nullEulerFailure["NullPoleRestorationFailed",<|"Root"->root|>],nullEulerApartTag]];
    c^power First[hit]^power
  ];
  restore[e_] := e;
  result=Expand[result]/.p:Power[_,_Integer?Negative]:>restore[p];
  If[Cancel[Together[(result/.d:head[root_,sign_]:>variable+root scale)-plain]]=!=0,
    Throw[nullEulerFailure["NullPoleRestorationReconstructionFailed"],nullEulerApartTag]];
  result
],nullEulerApartTag];

nullEulerTermAdmission[term_,coordinates_List,projections_List,dim_] := Catch[Module[
  {l2,lk,lp,lm,kp,km,fail,normalize,normalized,quad,pl,mi,branch,
   c,root,roots,lo,hi,gap,cp,cm,sp,sm,z0=neScalarCoordinate[1],z1=neScalarCoordinate[2],
   zp=neScalarCoordinate[3],zm=neScalarCoordinate[4],z,transformed,
   denom,numer,degree,monomial,coef,rules,indices,result,records={},static,
   inverseCoordinates,unprescribed,affineResidual,laurentResidual},
  {l2,lk,lp,lm}=coordinates;{kp,km}=projections;
  fail[tag_,d_:<||>] := Throw[nullEulerFailure[tag,d],nullEulerTermTag];
  normalize[d:lcDen[base_,sign_,width_]] := Module[{p=Expand[base],a,shift},
    If[!MemberQ[{-1,1},sign] || !TrueQ[NumericQ[width]&&width>0],fail["SignedPositiveBoundaryWidthRequired"]];
    If[FreeQ[p,Alternatives@@coordinates],Return[d,Module]];
    a=Coefficient[p,l2];
    If[a=!=0,
      shift=Cancel[Together[Coefficient[p,lk]/(2a)]];
      If[!MatchQ[a,_Integer|_Rational]||!TrueQ[a>0]||!MatchQ[shift,_Integer|_Rational]||
          Expand[p-a(l2+2shift lk)]=!=0,fail["MasslessNullTransferQuadraticRequired",<|"Base"->p|>]];
      Return[a neQuad[shift,sign],Module]];
    a=Coefficient[p,lp];
    If[a=!=0,
      shift=Cancel[Together[(p-a lp)/(a kp)]];
      If[!MatchQ[a,_Integer|_Rational]||!MatchQ[shift,_Integer|_Rational],fail["NullPlusAffineFamilyRequired",<|"Base"->p|>]];
      Return[a nePlus[shift,sign Sign[a]],Module]];
    a=Coefficient[p,lm];
    If[a=!=0,
      shift=Cancel[Together[(p-a lm)/(a km)]];
      If[!MatchQ[a,_Integer|_Rational]||!MatchQ[shift,_Integer|_Rational],fail["NullMinusAffineFamilyRequired",<|"Base"->p|>]];
      Return[a neMinus[shift,sign Sign[a]],Module]];
    fail["UnsupportedNullEulerDenominator",<|"Base"->p|>]
  ];
  normalized=term/.d_lcDen:>normalize[d];
  normalized=nullEulerLinearApart[normalized,nePlus,lp,kp,coordinates];If[FailureQ[normalized],Return[normalized,Module]];
  normalized=nullEulerLinearApart[normalized,neMinus,lm,km,coordinates];If[FailureQ[normalized],Return[normalized,Module]];
  result=Total[Map[Function[t,Module[{value},
    quad=DeleteDuplicates@Cases[t,q_neQuad:>q,{0,Infinity}];
    pl=DeleteDuplicates@Cases[t,q_nePlus:>q,{0,Infinity}];
    mi=DeleteDuplicates@Cases[t,q_neMinus:>q,{0,Infinity}];
    static=DeleteDuplicates@Cases[t,q_lcDen:>q,{0,Infinity}];
    If[Length[pl]>1||Length[mi]>1,fail["SingleParallelPolePerPartialFractionRequired"]];
    If[quad==={} || pl==={} || mi==={},
      AppendTo[records,<|"Kind"->"NullScalelessTensorIntegral","Term"->t,
        "RetainedStaticBoundaries"->static,"Reason"->"No quadratic scale or at most one null linear denominator family at null transfer; polynomial tensors preserve the incompatible generic-D dilation and null-rescaling characters."|>];Return[0,Module]];
    branch=DeleteDuplicates[Last/@quad];If[Length[branch]=!=1,fail["UniformQuadraticCausalSideRequired"]];branch=First[branch];
    roots=Sort[DeleteDuplicates[First/@Join[quad,pl,mi]]];
    If[Length[roots]===1,
      AppendTo[records,<|"Kind"->"TranslatedMasslessScalelessIntegral","Term"->t,"Translation"->First[roots],"RetainedStaticBoundaries"->static|>];Return[0,Module]];
    If[Length[roots]=!=2,fail["TwoNullTransferEndpointsRequired",<|"Endpoints"->roots|>]];
    {lo,hi}=roots;gap=hi-lo;cp=(First[First[pl]]-hi)/gap;cm=(First[First[mi]]-hi)/gap;
    sp=Last[First[pl]];sm=Last[First[mi]];z={z0,z1,zp,zm};
    transformed=t/.{neQuad[hi,branch]->z0,neQuad[lo,branch]->z1,First[pl]->zp,First[mi]->zm};
    transformed=transformed/.{l2->z0-hi(z0-z1)/gap,lk->(z0-z1)/(2gap),
      lp->zp-First[First[pl]]kp,lm->zm-First[First[mi]]km};
    transformed=Together[transformed];denom=Denominator[transformed];numer=Numerator[transformed];
    inverseCoordinates={z0->l2+2hi lk,z1->l2+2lo lk,
      zp->lp+First[First[pl]]kp,zm->lm+First[First[mi]]km};
    unprescribed=t/.{neQuad[x_,_]:>l2+2x lk,nePlus[x_,_]:>lp+x kp,neMinus[x_,_]:>lm+x km};
    affineResidual=Cancel[Together[(transformed/.inverseCoordinates)-unprescribed]];
    If[affineResidual=!=0,fail["NullEulerAffineCoordinateReconstructionFailed",<|"Residual"->affineResidual|>]];
    If[!PolynomialQ[numer,z]||!PolynomialQ[denom,z],fail["PolynomialNullEulerNumeratorRequired"]];
    degree=Exponent[denom,#]&/@z;monomial=Times@@MapThread[Power,{z,degree}];
    coef=Cancel[Together[denom/monomial]];If[!FreeQ[coef,Alternatives@@z],fail["MonomialNullEulerDenominatorRequired"]];
    rules=CoefficientRules[numer,z];
    laurentResidual=Cancel[Together[transformed-Total[
      (Last[#]/coef)(Times@@MapThread[Power,{z,First[#]-degree}])&/@rules]]];
    If[laurentResidual=!=0,fail["NullEulerLaurentReconstructionFailed",<|"Residual"->laurentResidual|>]];
    value=Map[Function[rule,<|"Coefficient"->Last[rule]/coef,
      "Arguments"->Join[degree-First[rule],{cp,cm,sp,sm,branch,gap kp,gap km,dim}]|>],rules];
    AppendTo[records,<|"Kind"->"NullEulerGammaSimplex","Term"->t,
      "Endpoints"->roots,"PositiveTransferScale"->gap,"QuadraticSide"->branch,
      "LinearSides"->{sp,sm},"CanonicalEndpointRoots"->{cp,cm},
      "AffineScalarCoordinates"->transformed,"AffineReconstructionResidual"->affineResidual,
      "LaurentReconstructionResidual"->laurentResidual,"LaurentIndices"->(degree-First[#]&/@rules),
      "MasterTerms"->value,"RetainedStaticBoundaries"->static|>];0
  ]],If[Head[Expand[normalized]]===Plus,List@@Expand[normalized],{Expand[normalized]}]]];
  <|"Terms"->records|>
],nullEulerTermTag];

nullEulerAdmission[expression_,coordinates_List,projections_List,dim_] := Module[
  {expanded,terms,results,failure,value},
  If[Length[coordinates]=!=4||!DuplicateFreeQ[coordinates]||Length[projections]=!=2,
    Return[nullEulerFailure["FourLoopScalarCoordinatesAndTwoPositiveProjectionsRequired"]]];
  expanded=Expand[expression];terms=If[Head[expanded]===Plus,List@@expanded,{expanded}];
  results=nullEulerTermAdmission[#,coordinates,projections,dim]&/@terms;
  failure=SelectFirst[results,FailureQ,None];If[FailureQ[failure],Return[failure]];
  <|"Terms"->Flatten[Lookup[results,"Terms"],1]|>
];

nullEulerEvaluateAdmitted[admission_Association] /;
    ListQ[Lookup[admission,"Terms",None]] && AllTrue[admission["Terms"],
      AssociationQ[#] && KeyExistsQ[#,"Kind"]&] := Module[{results,failure,value},
  results=Map[Function[record,Module[{terms,v},
    If[MemberQ[{"NullScalelessTensorIntegral","TranslatedMasslessScalelessIntegral"},record["Kind"]],
      Return[Join[record,<|"Value"->0|>],Module]];
    If[record["Kind"]=!="NullEulerGammaSimplex",
      Return[nullEulerFailure["InvalidNullEulerTermAdmission"],Module]];
    If[!ListQ[Lookup[record,"MasterTerms",None]] || !KeyExistsQ[record,"Term"] ||
        !AllTrue[record["MasterTerms"],AssociationQ[#] && ContainsAll[Keys[#],{"Coefficient","Arguments"}] &&
          ListQ[#["Arguments"]] && Length[#["Arguments"]]===12&],
      Return[nullEulerFailure["InvalidNullEulerMasterAdmission"],Module]];
    terms=Map[Function[row,With[{master=Apply[nullEulerMaster,row["Arguments"]]},
      If[FailureQ[master],master,row["Coefficient"]master]]],record["MasterTerms"]];
    failure=SelectFirst[terms,FailureQ,None];If[FailureQ[failure],Return[failure,Module]];
    v=Total[terms];
    If[!FreeQ[v,lcDen[0,_,_]]&&v=!=0,
      Return[nullEulerFailure["NonzeroIntegralWithNullExternalPropagator",<|"Term"->record["Term"]|>],Module]];
    Join[KeyDrop[record,"MasterTerms"],<|"Value"->v|>]
  ]],admission["Terms"]];
  failure=SelectFirst[results,FailureQ,None];If[FailureQ[failure],Return[failure]];
  value=Total[Lookup[results,"Value"]];
  <|"Expression"->value,"TermEvaluations"->results,
    "Measure"->"d^D l; no additional (2 Pi)^(-D)",
    "Derivation"->"Combine the two translated massless quadratics by the Euler simplex; the null transfer removes its mass polynomial. The Lorentzian Fourier transform of (l^2+i0)^(-lambda), followed by two signed null Schwinger rays, gives Gamma(delta) Gamma(r-delta) Gamma(s-delta) and their explicitly retained phases. The remaining Euler simplex gives Gamma(X) Gamma(Y)/Gamma(X+Y). Integer numerator powers are limits of this meromorphic family after identical endpoint Gamma factors are canceled. The opposite quadratic side is the complex conjugate at real dimension and then meromorphically continued.",
    "InitialDomain"->"Positive Feynman indices and convergent Schwinger/simplex exponents in their initial complex-frequency domains; boundary values and integer numerator indices are taken only by meromorphic continuation. Coincident opposite null poles and mixed quadratic causal sides are excluded.",
    "StaticZeroBoundaryConvention"->"A null external propagator retains a strictly nonzero imaginary width while the full virtual integral is evaluated. Only an identically zero virtual integral at generic dimension permits removal of that width; a nonzero result with a null external propagator is rejected."|>
];
nullEulerEvaluateAdmitted[_] := nullEulerFailure["InvalidNullEulerAdmission"];

nullEulerEvaluate[expression_,coordinates_List,projections_List,dim_] := Module[{admission},
  admission=nullEulerAdmission[expression,coordinates,projections,dim];
  If[FailureQ[admission],admission,nullEulerEvaluateAdmitted[admission]]
];
