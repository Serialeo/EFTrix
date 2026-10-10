(* A cut of rank one with one independent virtual momentum. Integrate the
   virtual Gaussian in Schwinger parameters. Measured real cuts use their
   real Gram or light-cone chart; an unmeasured two-body cut retains its full sphere.
   These are parameter charts of Symbolic, selected before evaluation.

   For Q_i=l^2+2 l.r_i+c_i, U=Sum x_i, R=Sum x_i r_i,
   F=U Sum x_i c_i-R^2. A null linear factor n.l+c becomes
   E=c U-n.R. Its own power prescription is retained independently of the
   quadratic Gaussian phase. Each null direction has no beta^2 term; a pair
   contributes -beta_1 beta_2 n_1.n_2/2 to the Gaussian polynomial.
   No cut, dimension or regulator is expanded. *)
ClearAll[ibpRealVirtualCutRank,ibpRealVirtualSplit,ibpRealVirtualEuler,
  ibpRealVirtualMoments,ibpRealVirtualAngularInput,ibpRealVirtualNullPairInput];

ibpRealVirtualCutRank[data_Association] := Module[{energy,physical},
  energy=Lookup[data,"CutEnergyMomenta",ConstantArray[0,Length[data["Cut"]]]];
  physical=Select[Flatten@Position[data["Cut"],1],energy[[#]]=!=0&];
  If[physical==={},Return[0]];
  MatrixRank[Table[Coefficient[energy[[i]],l],{i,physical},{l,data["LoopMomenta"]}]]
];

ibpRealVirtualSplit[problem_?(RecordQ["IBPProblem"]),integral:Inactive[Integrate][_?(RecordQ["FamilyIntegral"])]] := Module[
  {data=problem[[2]],loops,external,cut,physical,powers,energy,k,l,matrix,inverse,
   shift,replacements,propagators,monomials,coordinates,scalarRules,solution,
   onCut,dot,active,quadratic,linear,coefficients,directions,constants,eta,
   xi,u,r,f,terms,weights,omega,e={},h=0,direction,constant,linearDirections,
   linearConstants,linearCoefficients,beta,polynomial,
   realData,realIntegral,total,invariant,i,j,real,denominators,numerators,numerator,
   cutScales,angular,virtual,activeExternal,valueScalarProducts,prescriptions,sign=1},
  WithCleanup[
  loops=data["LoopMomenta"];external=data["ExternalMomenta"];
  If[Length[loops]=!=2 || ibpRealVirtualCutRank[data]=!=1,Return[None]];
  cut=Flatten@Position[data["Cut"],1];energy=data["CutEnergyMomenta"];
  physical=Select[cut,energy[[#]]=!=0&];
  powers=ibpIntegralEffectivePowers[integral,data];
  If[!MemberQ[{1,2},Length[physical]] || AnyTrue[powers[[cut]],#=!=1&],Return[None]];
  k=executionSymbol["realCutMomentum"];
  l=executionSymbol["virtualMomentum"];
  matrix=SelectFirst[Table[{Coefficient[energy[[First[physical]]],#]&/@loops,
      UnitVector[2,i]},{i,2}],Det[#]=!=0&,None];
  If[matrix===None,Return[None]];
  inverse=Inverse[matrix];shift={Expand[energy[[First[physical]]]/.Thread[loops->0]],0};
  replacements=Thread[loops->Expand[inverse.({k,l}-shift)]];
  propagators=Expand[Expand[data["Propagators"]/.replacements]/.data["ScalarProducts"]];
  energy=Expand[data["CutEnergyMomenta"]/.replacements];
  If[!FreeQ[propagators[[cut]],l],Return[None]];
  active=Select[Complement[Range[Length[powers]],cut],powers[[#]]=!=0&];
  activeExternal=Select[external,!FreeQ[{propagators[[Join[cut,active]]],energy[[cut]]},#]&];
  (* Solve only the coordinates fixed by the active cut geometry.
     Unmeasured projections remain scalar products of k. *)
  monomials=Prepend[k activeExternal,k^2];
  coordinates=Table[executionSymbol["realCutScalar"],Length[monomials]];
  scalarRules=Thread[monomials->coordinates];
  solution=Quiet@Solve[Thread[(propagators[[cut]]/.scalarRules)==0],coordinates];
  If[!MatchQ[solution,{{__Rule}}],Return[None]];
  angular=Length[cut]===2;
  If[!angular && Sort[First/@First[solution]]=!=Sort[coordinates],Return[None]];
  onCut[value_] := Together[Expand[value]/.data["ScalarProducts"]/.scalarRules/.
    First[solution]/.Thread[coordinates->monomials]];
  dot[a_,b_] := onCut[a b];
  total=Expand[Total[energy[[physical]]]];
  If[Length[physical]===2 && !FreeQ[total,k|l],Return[None]];
  (* Physical cuts are massless causal shells, including a single shell. *)
  Do[With[{scale=Coefficient[propagators[[i]],k,2]/Coefficient[energy[[i]],k]^2},
    If[scale===0 || onCut[Expand[energy[[i]]^2-propagators[[i]]/scale]]=!=0,
      Return[None,Module]]],{i,physical}];
  invariant=dot[total,total];
  valueScalarProducts=Select[data["ScalarProducts"],
    FreeQ[First[#],Alternatives@@Complement[external,activeExternal]]&];
  real=Select[active,FreeQ[propagators[[#]],l]&];
  denominators=Select[Complement[active,real],IntegerQ[powers[[#]]]&&powers[[#]]>0&];
  numerators=Select[Complement[active,real],IntegerQ[powers[[#]]]&&powers[[#]]<0&];
  If[Sort@Join[real,denominators,numerators]=!=Sort[active] ||
      (!angular && (real=!={} || numerators=!={})),Return[None]];
  quadratic=Select[denominators,Exponent[propagators[[#]],l]===2&];
  linear=Complement[denominators,quadratic];
  (* A linear factor whose prescription is opposite to the common quadratic
     one is the same boundary value written with the opposite sign:
     (-A+i s 0)^-h=(-1)^-h (A-i s 0)^-h for integer h. *)
  prescriptions=data["Prescription"];
  eta=DeleteDuplicates[prescriptions[[quadratic]]];
  If[MatchQ[eta,{1}|{-1}],
    Do[If[prescriptions[[i]]===-First[eta] && IntegerQ[powers[[i]]],
        propagators[[i]]=-propagators[[i]];prescriptions[[i]]=First[eta];sign*=(-1)^powers[[i]]],
      {i,linear}]];
  If[Length[quadratic]<2 || Length[linear]>If[Length[physical]===1,2,1] ||
      !AllTrue[linear,Exponent[propagators[[#]],l]===1&],Return[None]];
  coefficients=Coefficient[propagators[[#]],l,2]&/@quadratic;
  If[!AllTrue[coefficients,NumberQ[#]&&TrueQ[#>0]&],Return[None]];
  eta=DeleteDuplicates[prescriptions[[quadratic]]];
  If[!MatchQ[eta,{1}|{-1}] ||
      !AllTrue[prescriptions[[linear]],MemberQ[{0,First[eta]},#]&] ||
      AnyTrue[prescriptions[[real]],#=!=0&],Return[None]];
  eta=First[eta];
  directions=MapThread[Coefficient[propagators[[#1]],l]/(2 #2)&,{quadratic,coefficients}];
  constants=MapThread[onCut[propagators[[#1]]/.l->0]/#2&,{quadratic,coefficients}];
  If[!FreeQ[directions,l],Return[None]];
  xi=Table[executionSymbol["virtualParameter"],Length[quadratic]];
  u=Total[xi];r=xi.directions;
  f=Expand[onCut[u*(xi.constants)-r^2]];
  terms=CoefficientRules[f,xi];
  If[f=!=0 && (Length[terms]=!=1 || Count[First[First[terms]],1]=!=2 ||
      !AllTrue[First[First[terms]],MemberQ[{0,1},#]&]),Return[None]];
  If[angular && f=!=0 && !FreeQ[Last[First[terms]],k],Return[None]];
  If[angular && !AllTrue[onCut/@propagators[[real]],Exponent[#,k]<=1&],Return[None]];
  omega=Total[powers[[quadratic]]]-data["Dimension"]/2;
  weights=If[f===0,{},powers[[quadratic]]-omega First[First[terms]]];
  direction=0;constant=0;
  If[Length[linear]===1,
    direction=Coefficient[propagators[[First[linear]]],l];
    If[dot[direction,direction]=!=0,Return[None]];
    constant=onCut[propagators[[First[linear]]]/.l->0];
    e=Table[onCut[constant-dot[direction,directions[[i]]]],{i,Length[xi]}];
    h=powers[[First[linear]]]];
  numerator=Times@@(propagators[[#]]^-powers[[#]]&/@numerators);
  If[Length[physical]===1,
    If[angular || f=!=0 || Length[quadratic]=!=2 || Length[linear]=!=2 ||
        !AllTrue[prescriptions[[linear]],#===eta&],Return[None]];
    linearDirections=Coefficient[propagators[[#]],l]&/@linear;
    If[AnyTrue[linearDirections,dot[#,#]=!=0&],Return[None]];
    linearConstants=onCut[propagators[[#]]/.l->0]&/@linear;
    linearCoefficients=Table[onCut[linearConstants[[j]]-
      dot[linearDirections[[j]],directions[[i]]]],{j,2},{i,Length[xi]}];
    beta=Table[executionSymbol["nullParameter"],2];
    polynomial=Expand[beta.linearCoefficients.xi-
      beta[[1]]beta[[2]]dot[linearDirections[[1]],linearDirections[[2]]]/2]];
  cutScales=Coefficient[propagators[[#]],k,2]&/@physical;
  If[!AllTrue[cutScales,NumberQ[#]&&TrueQ[#>0]&],Return[None]];
  virtual=<|"Weights"->weights,"LinearCoefficients"->e,"LinearPower"->h,
    "Coefficient"->If[f===0,0,Last[First[terms]]],
    "Monomial"->If[f===0,{},First[First[terms]]],
    "Omega"->omega,"Dimension"->data["Dimension"],"Parameters"->xi,
    "QuadraticPowers"->powers[[quadratic]],"Shift"->r,
    "LinearDirection"->direction,"LinearConstant"->constant,
    "LinearPrescription"->If[linear==={},1,Replace[prescriptions[[First[linear]]],0->1]],
    "LinearBoundaryPrescription"->If[linear==={},0,prescriptions[[First[linear]]]],
    "Numerator"->numerator,"Momentum"->l,
    "GaussianPrefactor"->sign Abs[Det[matrix]]^-data["Dimension"] *
      Times@@MapThread[#1^-#2&,{coefficients,powers[[quadratic]]}] *
      I eta Exp[-I eta Pi data["Dimension"]/2] Pi^(data["Dimension"]/2)/
        Times@@(Gamma/@powers[[quadratic]])|>;
  realIntegral=Inactive[Integrate][<|"Family"->integral[[1,"Family"]],"Powers"->powers[[cut]]|>];
  realData=Join[data,<|"Propagators"->propagators[[cut]],"LoopMomenta"->{k},
    "Cut"->ConstantArray[1,Length[cut]],"Prescription"->ConstantArray[0,Length[cut]],
    "CutEnergyMomenta"->energy[[cut]],"TopSector"->ConstantArray[1,Length[cut]],
    "Targets"->{realIntegral}|>];
  If[Length[physical]===1,
    Return[<|"Chart"->"NullPair","Problem"-><|"ProblemID"->problem[[1]],"Specification"->realData|>,
      "Integral"->realIntegral,"ValueConditions"->Element[Last/@valueScalarProducts,Reals],
      "Virtual"->Join[virtual,<|"LinearPowers"->powers[[linear]],
        "LinearParameters"->beta,"Polynomial"->polynomial,"Eta"->eta|>]|>,Module]];
  If[angular || f===0,
    Return[<|"Chart"->"DirichletSphere","Virtual"->virtual,
      "RealMomentum"->k,"TotalMomentum"->total,"Invariant"->invariant,
      "ScalarProducts"->data["ScalarProducts"],"ExternalMomenta"->external,
      "CutRules"->(First[solution]/.Thread[coordinates->monomials]),
      "RealFactors"->Transpose[{onCut/@propagators[[real]],powers[[real]]}],
      "CutNormalization"->Times@@(cutScales^-1),
      "ValueConditions"->Element[Last/@valueScalarProducts,Reals],
      "Support"->Apply[Times,{HeavisideTheta[Indexed[total,1]],HeavisideTheta[invariant]}]|>,Module]];
  <|"Problem"-><|"ProblemID"->problem[[1]],"Specification"->realData|>,"Integral"->realIntegral,
    "Conditions"->{invariant>0},
    "ValueConditions"->Element[Last/@valueScalarProducts,Reals],
    "Virtual"->Append[virtual,"Prefactor"->virtual["GaussianPrefactor"] Gamma[omega]]|>,
  Clear[onCut,dot]]
];

ibpRealVirtualEuler[virtual_Association,assumptions_] := Module[{mb},
  If[!TrueQ[Simplify[virtual["Coefficient"]>0,assumptions]],Return[None]];
  mb=eulerMellinBarnesDirichlet[virtual["Weights"],virtual["LinearCoefficients"],
    virtual["LinearPower"],assumptions,Re[virtual["Omega"]]>0,virtual["LinearPrescription"]];
  If[mb===None,Return[None]];
  Append[mb,"Prefactor"->mb["Prefactor"] virtual["Prefactor"] *
    virtual["Coefficient"]^-virtual["Omega"]]
];

(* Two nonorthogonal null directions retain their mixed Schwinger term.
   On the real-cut cone their two affine coefficients have opposite signs.
   Rotating the negative coefficient's beta contour by -eta Pi gives the
   positive Euler polynomial and its original causal power phase. *)
ibpRealVirtualNullPairInput[chart_Association,requirements_Association,backend_] := Module[
  {virtual=chart["Virtual"],gram,input,inputs,results={},xi,beta,h,omega,linearTerms,
   coefficients,cross,cone,assumptions,rotations,polynomial,mb,form,domains={}},
  gram=ibpGramCutChart[chart["Problem"],chart["Integral"],And@@requirements["KinematicConditions"]];
  If[!AssociationQ[gram],Return[gram]];
  input=ibpGramCutInput[gram,requirements,backend];
  If[!AssociationQ[input],Return[input]];
  inputs=Lookup[input["Input"],"Inputs",{input["Input"]}];
  xi=virtual["Parameters"];beta=virtual["LinearParameters"];h=virtual["LinearPowers"];
  omega=virtual["Omega"]+Total[h];
  linearTerms=CoefficientRules[Coefficient[virtual["Polynomial"],#]/.Thread[beta->0],xi]&/@beta;
  If[AnyTrue[linearTerms,Length[#]=!=1 || !MemberQ[IdentityMatrix[Length[xi]],First[First[#]]]&] ||
      First[First[linearTerms[[1]]]]===First[First[linearTerms[[2]]]],Return[None]];
  coefficients=Last[First[#]]&/@linearTerms;
  cross=-Coefficient[Coefficient[virtual["Polynomial"],beta[[1]]],beta[[2]]];
  cone=And@@Cases[gram["Support"],HeavisideTheta[value_]:>value>0,{0,Infinity}];
  Do[
    assumptions=gram["Conditions"]&&chart["ValueConditions"];
    If[Reduce[assumptions&&((cone&&And@@sector["SectorConditions"])/.
        {Greater->GreaterEqual,Less->LessEqual}),Complexes]===False,
      AppendTo[results,Append[sector,"Form"-><|"Factor"->0,"Forms"->{},"Conditions"->True|>]];
      Continue[]];
    assumptions=assumptions&&cone&&And@@sector["SectorConditions"];
    If[!TrueQ[Simplify[cross>0,assumptions]],Return[None,Module]];
    rotations=Map[Which[TrueQ[Simplify[#>0,assumptions]],1,
      TrueQ[Simplify[#<0,assumptions]],-1,True,None]&,coefficients];
    If[Sort[rotations]=!={-1,1},Return[None,Module]];
    polynomial=Expand[virtual["Polynomial"]/.Thread[beta->rotations beta]];
    mb=eulerMellinBarnes[<|"Projective"->Join[xi,beta],"Fraction"->None,"Mellin"->None,
      "Assumptions"->assumptions,"ValueConditions"->gram["MellinBarnes"]["ValueConditions"]&&chart["ValueConditions"],
      "ConvergenceConditions"->Re[omega]>0&&gram["ConvergenceDomain"],
      "Prefactor"->virtual["GaussianPrefactor"] Gamma[omega] *
        Exp[-I virtual["Eta"] Pi Total[Pick[h,rotations,-1]]]/Times@@(Gamma/@h),
      "Integrand"->Times@@MapThread[#1^(#2-1)&,{xi,virtual["QuadraticPowers"]}] *
        Times@@MapThread[#1^(#2-1)&,{beta,h}] *
        Total[xi]^(Total[virtual["QuadraticPowers"]]+Total[h]-virtual["Dimension"]) polynomial^-omega|>];
    If[mb===None || FailureQ[mb],Return[mb,Module]];
    mb=Append[mb,"Prefactor"->mb["Prefactor"] gram["MellinBarnes"]["Prefactor"]];
    form=mellinBarnesAnalyticForm[mb,assumptions];
    If[form===None,Return[None,Module]];
    AppendTo[results,Append[sector,"Form"->form]];AppendTo[domains,mb["Conditions"]],
    {sector,inputs}];
  Join[input,<|"Input"->If[Length[results]===1,First[results],
      <|"Operation"->"Batch","CommonInput"-><||>,"Inputs"->results|>],
    "ConvergenceDomain"->And@@domains,"AnalyticContinuation"-><|
      "Definition"->"JointMeromorphicContinuationOfTheCausalGaussianAndMeasuredGramRepresentation",
      "Boundary"->"OriginalQuadraticAndNullLinearPowerPrescriptions"|>|>]
];

(* Finite Gaussian tensor moments. In scalar coordinates q=l^2, y_i=l.v_i,
   Box=4q d_q^2+2D d_q+4 Sum y_i d_q d_y_i+Sum(v_i.v_j)d_y_i d_y_j.
   A null linear denominator shifts the Gaussian mean along n. Each trace
   or null-direction derivative lowers omega by one; its coefficient is
     (-1/2)^j (h)_j Gamma[omega-p-j]/(4^p p! j!).
   This is a finite polynomial identity, not a regulator expansion. *)
ibpRealVirtualMoments[chart_Association] := Module[
  {virtual=chart["Virtual"],l,xi,r,n,h,dimension,basis,q,y,rules,polynomial,
   degree,dot,onCut,box,along,trace,derivative,omega,value,result={},p,j},
  WithCleanup[
  l=virtual["Momentum"];xi=virtual["Parameters"];r=virtual["Shift"];
  n=virtual["LinearDirection"];h=virtual["LinearPower"];dimension=virtual["Dimension"];
  basis=Prepend[chart["ExternalMomenta"],chart["RealMomentum"]];
  q=executionSymbol["virtualSquare"];
  y=Table[executionSymbol["virtualScalar"],Length[basis]];
  rules=Thread[Prepend[l basis,l^2]->Prepend[y,q]];
  onCut[a_] := Together[Expand[a]/.chart["ScalarProducts"]/.chart["CutRules"]];
  dot[a_,b_] := onCut[a b];
  polynomial=Expand[virtual["Numerator"]]/.rules;
  If[!PolynomialQ[polynomial,Prepend[y,q]] || !FreeQ[polynomial,l],Return[None]];
  degree=Max[(First[#].Prepend[ConstantArray[1,Length[y]],2])&/@
    CoefficientRules[polynomial,Prepend[y,q]]];
  box[a_] := Expand[4 q D[a,{q,2}]+2 dimension D[a,q]+
    4 Sum[y[[i]] D[a,q,y[[i]]],{i,Length[y]}]+
    Sum[dot[basis[[i]],basis[[j]]] D[a,y[[i]],y[[j]]],{i,Length[y]},{j,Length[y]}]];
  along[a_] := Expand[2 (Expand[n l]/.rules) D[a,q]+
    Sum[dot[n,basis[[i]]] D[a,y[[i]]],{i,Length[y]}]];
  Do[
    trace=Nest[box,polynomial,p];
    Do[If[h===0 && j>0,Continue[]];derivative=Nest[along,trace,j];
      If[derivative===0,Continue[]];
      value=onCut[derivative/.Thread[Prepend[y,q]->Prepend[-dot[r,#]&/@basis,dot[r,r]]]];
      omega=virtual["Omega"]-p-j;
      AppendTo[result,<|"Polynomial"->value,
        "Weights"->virtual["QuadraticPowers"]-omega virtual["Monomial"],
        "LinearPower"->h+j,"Prefactor"->virtual["GaussianPrefactor"] *
          (-1/2)^j Pochhammer[h,j] Gamma[omega]/(4^p p! j!) *
          virtual["Coefficient"]^-omega|>],{j,0,degree-2 p}],{p,0,Floor[degree/2]}];
  result,
  Clear[dot,onCut,box,along]]
];

ibpRealVirtualAngularInput[chart_Association,requirements_Association,backend_] := Module[
  {virtual=chart["Virtual"],s=chart["Invariant"],dimension,k,total,external,xi,
   scalar,dot,gram,center,direction,monomials,coordinates,scalarRules,moments,
   factors,baseFactors,terms,term,polynomial,weights,mb,form,forms={},
   conditions,restGram,realDensity,expression,power,i},
  WithCleanup[
  dimension=virtual["Dimension"];k=chart["RealMomentum"];total=chart["TotalMomentum"];
  external=Select[chart["ExternalMomenta"],!FreeQ[
    {total,chart["RealFactors"],virtual["Numerator"],virtual["Shift"],
      virtual["LinearDirection"],virtual["LinearConstant"],virtual["Coefficient"]},#]&];
  xi=virtual["Parameters"];
  scalar[a_] := Together[Expand[a]/.chart["ScalarProducts"]/.chart["CutRules"]];
  dot[a_,b_] := scalar[a b];
  gram[a_,b_] := Together[(dot[total,a] dot[total,b]-s dot[a,b])/4];
  center[a_] := Together[scalar[a]/.Thread[k external->(dot[total,#]/2&/@external)]];
  direction[a_] := Coefficient[Expand[scalar[a]],k];
  restGram=Table[gram[a,b],{a,external},{b,external}];
  conditions=chart["ValueConditions"]&&s>0&&And@@(#>=0&/@
    (Together[Det[restGram[[#,#]]]]&/@Rest[Subsets[Range[Length[external]]]]));
  (* Complete Gaussian exponent has neither tau F nor beta^2 n^2/tau.
     Every polynomial moment leaves a pure power of the independent tau.
     DR continues its two endpoint integrals as T^z/z and -T^z/z, hence 0.
     No solver failure or family label participates in this identity. *)
  If[virtual["Coefficient"]===0,
    Return[<|"Input"-><|"Operation"->"MellinBarnes","Form"->
        <|"Factor"->0,"Forms"->{},"Conditions"->conditions|>,
        "SectorConditions"->{},"Conditions"->And@@requirements["KinematicConditions"]|>,
      "Prefactor"->1,"Support"->chart["Support"],"Backend"->backend,
      "KinematicConditions"->requirements["KinematicConditions"],"ConvergenceDomain"->True,
      "AnalyticContinuation"->"DimensionalContinuationOfTheHomogeneousScalelessGaussian"|>,Module]];
  conditions=conditions&&virtual["Coefficient"]>0;
  moments=ibpRealVirtualMoments[chart];If[moments===None,Return[None]];
  baseFactors=Map[Function[factor,<|"Center"->center[First[factor]],
    "Direction"->direction[First[factor]],"Power"->Last[factor],"Prescription"->1,
    "BoundaryPrescription"->0|>],
    chart["RealFactors"]];
  monomials=k external;
  coordinates=Table[executionSymbol["realScalar"],Length[external]];
  scalarRules=Thread[monomials->coordinates];
  Do[
    factors=baseFactors;
    If[moment["LinearPower"]=!=0,
      expression=scalar[virtual["LinearConstant"]-dot[virtual["LinearDirection"],virtual["Shift"]]];
      AppendTo[factors,<|"Center"->center[expression],"Direction"->direction[expression],
        "Power"->moment["LinearPower"],"Prescription"->virtual["LinearPrescription"],
        "BoundaryPrescription"->virtual["LinearBoundaryPrescription"]|>]];
    polynomial=Expand[moment["Polynomial"]/.scalarRules];
    If[!PolynomialQ[polynomial,Join[xi,coordinates]],Return[None,Module]];
    terms=CoefficientRules[polynomial,Join[xi,coordinates]];
    Do[
      weights=moment["Weights"]+Take[First[term],Length[xi]];
      power=Drop[First[term],Length[xi]];
      mb=eulerMellinBarnesDirichletSphere[weights,Join[factors,
        Table[If[power[[i]]===0,Nothing,<|"Center"->dot[total,external[[i]]]/2,
          "Direction"->external[[i]],"Power"->-power[[i]],"Prescription"->1,
          "BoundaryPrescription"->0|>],
          {i,Length[external]}]],xi,dimension-1,Function[{a,b},gram[a,b]],conditions];
      If[mb===None,Return[None,Module]];
      mb=Append[mb,"Prefactor"->mb["Prefactor"] moment["Prefactor"] Last[term]];
      form=mellinBarnesAnalyticForm[mb,And@@requirements["KinematicConditions"]];
      If[form===None,Return[None,Module]];
      AppendTo[forms,form],
      {term,terms}],{moment,moments}];
  realDensity=chart["CutNormalization"] s^(dimension/2-2)/2^(dimension-1) *
    2 Pi^((dimension-1)/2)/Gamma[(dimension-1)/2];
  <|"Input"-><|"Operation"->"MellinBarnes","Form"->
      <|"Kind"->"FiniteSum","Factor"->realDensity,"Forms"->forms,"Conditions"->conditions|>,
      "SectorConditions"->{},"Conditions"->And@@requirements["KinematicConditions"]|>,
    "Prefactor"->1,"Support"->chart["Support"],"Backend"->backend,
    "KinematicConditions"->requirements["KinematicConditions"],"ConvergenceDomain"->True,
    "AnalyticContinuation"-><|"Definition"->"DimensionallyRegularizedGaussianAndDirichletSphereHypergeometricGerm",
      "Boundary"->"OriginalUncutPowerPrescriptions"|>|>,
  Clear[scalar,dot,gram,center,direction]]
];
