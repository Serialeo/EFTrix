(* Positive-ray Laplace/Fourier moments. These formulas concern explicit
   scalar exponents and Euclidean dimension, not a diagram or a perturbative
   coefficient. Source density and normalization belong to the caller. *)
ClearAll[laplaceFourierFailure,laplaceFourierMoment,laplaceFourierBoundaryData,
  laplaceFourierMonomialData];
laplaceFourierFailure[tag_,data_:<||>] := Failure[tag,data];

(* Off-domain signed poles admit a pointwise majorant. Removing their width
   still requires the caller's common initial-dimensional convergence proof. *)
laplaceFourierBoundaryData[expression_,assumptions_] := Module[
  {poles,records,failed,result},
  poles=DeleteDuplicates@Cases[expression,p_lcDen:>p,{0,Infinity}];
  records=Map[Function[p,
    If[!MemberQ[{-1,1},p[[2]]] || !TrueQ[NumericQ[p[[3]]]&&p[[3]]>0] ||
        !TrueQ[FullSimplify[Element[p[[1]],Reals]&&p[[1]]!=0,Assumptions->assumptions]],
      laplaceFourierFailure["RealCutPoleIsNotOffTheOpenDomain",<|"Pole"->p|>],
      <|"Pole"->p,"OrdinaryBase"->p[[1]],"PointwiseBound"->
        "For every real nonzero x and positive width, Abs[1/(x+i sign width)] <= 1/Abs[x]. Products obey the product bound; boundary removal is used only with the subsequent initial-dimensional convergence certificate."|>]
  ],poles];
  failed=SelectFirst[records,FailureQ,None];If[FailureQ[failed],Return[failed]];
  result=expression/.Thread[poles->(First/@poles)];
  <|"Expression"->result,"BoundaryRecords"->records|>
];

laplaceFourierMoment[a_,c_,dimension_,A_,B_,distanceSquared_,assumptions_] := Module[
  {H,U,V,j,ratio,expectedRatio,check,result},
  If[!TrueQ[FullSimplify[A>0&&B>0&&distanceSquared>0,Assumptions->assumptions]],
    Return[laplaceFourierFailure["PositiveLaplaceRatesAndDistanceRequired"]]];
  H=dimension/2;U=H+c+a+1;V=H+c;
  ratio=FunctionExpand[Gamma[U+j+1]Gamma[V+j+1]Gamma[H+j]Gamma[j+1]/
    (Gamma[H+j+1]Gamma[j+2]Gamma[U+j]Gamma[V+j])];
  expectedRatio=(U+j)(V+j)/((H+j)(j+1));check=FullSimplify[ratio-expectedRatio];
  If[check=!=0,Return[laplaceFourierFailure["GaussMomentCoefficientRecurrenceFailed",<|"Residual"->check|>]]];
  result=Pi^H Gamma[U]Gamma[V]/Gamma[H] A^-U B^-V
    Hypergeometric2F1[U,V,H,-distanceSquared/(4A B)];
  <|"Expression"->result,"Powers"->{a,c},"TransverseDimension"->dimension,
    "UpperParameters"->{U,V},"LowerParameter"->H,
    "Rates"->{A,B},"SquaredDistance"->distanceSquared,
    "InitialDomain"->(Re[H]>0&&Re[U]>0&&Re[V]>0&&A>0&&B>0),
    "SeriesRecurrenceResidual"->check,
    "Derivation"->"For integral dq q^a d^m p (p^2)^c exp(-A q-B p^2/q+i b.p), the Euclidean angular Fourier series followed by the radial and positive-q Gamma integrals has coefficient Gamma(U+j) Gamma(V+j)/(Gamma(H+j) j!), H=m/2, U=H+c+a+1, V=H+c. Its recurrence fixes the Gauss function on the initial disk. Continuation to the negative real argument crosses no Gauss branch cut; the positive rates provide the original convergent integral in its initial dimension strip."|>
];

laplaceFourierMonomialData[expression_,variables:{_,_},assumptions_] := Module[
  {q,t,terms,rows,powers,coefficient,reconstructed,residual},
  {q,t}=variables;terms=If[Head[Expand[expression]]===Plus,List@@Expand[expression],{Expand[expression]}];
  rows=Map[Function[term,Module[{},
    If[term===0,Return[Nothing,Module]];
    powers=FullSimplify[{q D[term,q]/term,t D[term,t]/term},Assumptions->assumptions];
    If[!FreeQ[powers,q|t],Return[laplaceFourierFailure["SeparablePowerDensityRequired",<|"Term"->term,"LogarithmicDerivatives"->powers|>],Module]];
    coefficient=FullSimplify[term/(q^powers[[1]]t^powers[[2]]),Assumptions->assumptions];
    If[!FreeQ[coefficient,q|t],Return[laplaceFourierFailure["PowerDensityCoefficientStillActive"],Module]];
    <|"Powers"->powers,"Coefficient"->coefficient|>
  ]],terms];
  If[!FreeQ[rows,_Failure],Return[FirstCase[rows,f_Failure:>f]]];
  (* Combine equal exponents before invoking special functions. This is an
     exact coefficient sum, with no reference to color or source identities. *)
  rows=(<|"Powers"->First[#]["Powers"],"Coefficient"->Total[Lookup[#,"Coefficient"]]|>&)/@GatherBy[rows,#["Powers"]&];
  reconstructed=Total[#["Coefficient"]q^#["Powers"][[1]]t^#["Powers"][[2]]&/@rows];
  residual=FullSimplify[expression-reconstructed,Assumptions->assumptions];
  If[residual=!=0,Return[laplaceFourierFailure["PowerDensityReconstructionFailed",<|"Residual"->residual|>]]];
  <|"Terms"->rows,"ReconstructionResidual"->residual|>
];
