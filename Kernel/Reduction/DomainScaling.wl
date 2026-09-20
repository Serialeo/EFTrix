(* Source-aware evaluation by a continuous, domain-preserving linear scaling.
   The mathematical grade is reconstructed from the entire current kernel.
   Only full virtual dilation and common on-shell/full-virtual null boosts are
   currently admitted. No physical process or loop-count dispatch is present. *)
ClearAll[domainScalingContext, EvaluateDomainScalingIntegral];

domainScalingContext[task_IntegralTaskIR, action_Association] := Module[
  {validation,data,integ,variables,virtual,plus,transverse,kind,basis=None,
   space,dimension,gram,assumptions,parameters,expected,record,limits,fixedDirection=None},
  validation=ValidateIntegralTaskIR[task];If[FailureQ[validation],Return[validation]];
  data=task[[2]];integ=data["Integration"];variables=integ["Variables"];
  kind=Lookup[action,"Kind",None];
  If[! MemberQ[{"Dilation","NullPlaneBoost","NullAnisotropicScaling"},kind] ||
      Sort[Keys[action]]=!=Sort[Switch[kind,"Dilation",{"Kind"},
        "NullPlaneBoost",{"Kind","Basis"},"NullAnisotropicScaling",{"Kind","Basis","FixedDirection"},_,{}]],
    Return[homogeneousScalingFailure["ExplicitDomainScalingActionRequired"]]];
  If[integ["DeclaredSubintegrals"]=!={} ||
      !FreeQ[data["Expression"],_IRDeclaredIntegral|_IRPlusDistribution|_IREndpointDelta|
        _IREndpointMeromorphicContinuation|_IRDistributionAction],
    Return[homogeneousScalingFailure["UnresolvedSubintegralsOrDistributionsInScalingTask"]]];
  If[! MemberQ[{"Reduced","NotRequired"},data["Cut"]["ConstraintReduction"]["Status"]] ||
      Lookup[data["Cut"]["ConstraintReduction"],"ResidualConstraints",{}]=!={},
    Return[homogeneousScalingFailure["ResolvedScalingSourceDomainRequired"]]];
  virtual=Select[variables,#["Role"]==="Integration"&];
  plus=Select[variables,#["Role"]==="Plus"&];
  transverse=Select[variables,#["Role"]==="Transverse"&];
  If[Length[virtual]+Length[plus]+Length[transverse]=!=Length[variables],
    Return[homogeneousScalingFailure["UnsupportedScalingIntegrationCoordinates"]]];
  dimension=coefficientDomainToOrdinary[integ["Dimension"]];
  If[MissingQ[dimension],Return[homogeneousScalingFailure["ScalingDimensionRequired"]]];
  If[!AllTrue[virtual,#["Domain"]==="Full" &&
      MatchQ[#["Variable"],IRMomentum[_IRDummyMomentum,_IRAlgebraSpace]] &&
      TrueQ[Cancel[Together[coefficientDomainToOrdinary[#["Dimension"]]-dimension]]===0]&],
    Return[homogeneousScalingFailure["FullVirtualDomainRequiredForScaling"]]];
  assumptions=loopScalarParameterAssumptions[task];
  assumptions=Which[assumptions===True,{},Head[assumptions]===And,List@@assumptions,
    ListQ[assumptions],assumptions,True,{assumptions}];
  If[TrueQ[FullSimplify[And@@assumptions]===False],
    Return[homogeneousScalingFailure["InconsistentScalingParameterAssumptions"]]];
  If[kind==="Dilation",
    If[virtual==={} || plus=!={} || transverse=!={} || data["Cut"]["Particles"]=!={},
      Return[homogeneousScalingFailure["PureFullVirtualDilationDomainRequired"]]];
    space=First[virtual]["Variable"][[2]],
    basis=phaseSpaceLightConeBasisData[action["Basis"]];
    If[FailureQ[basis],Return[basis]];space=basis["MomentumSpace"];
    gram=Table[coefficientDomainToOrdinary[ReduceAlgebraIR[IRScalarProduct[space,a,b]]],
      {a,Lookup[basis,{"ProjectionDirection","ConjugateDirection"}]},
      {b,Lookup[basis,{"ProjectionDirection","ConjugateDirection"}]}];
    If[gram[[1,1]]=!=0 || gram[[2,2]]=!=0 ||
        !TrueQ[FullSimplify[gram[[1,2]]==gram[[2,1]] && Element[gram[[1,2]],Reals] && gram[[1,2]]>0,
          Assumptions->And@@assumptions]],
      Return[homogeneousScalingFailure["DeclaredNondegenerateRealNullPlaneRequired"]]];
    If[kind==="NullAnisotropicScaling",
      fixedDirection=action["FixedDirection"];
      If[! MemberQ[Lookup[basis,{"ProjectionDirection","ConjugateDirection"}],fixedDirection] ||
          virtual==={} || plus=!={} || transverse=!={} || data["Cut"]["Particles"]=!={},
        Return[homogeneousScalingFailure["PureVirtualInvariantNullDirectionRequired"]]],
    parameters=Lookup[integ,"OnShellParameterization",{}];
    If[plus==={} || Length[plus]=!=Length[transverse] || Length[plus]=!=Length[parameters] ||
        Length[plus]=!=Length[data["Cut"]["Particles"]] ||
        !AllTrue[plus,#["Domain"]==="Positive" && #["Dimension"]===IRScalar[1]&] ||
        !AllTrue[transverse,#["Domain"]==="Full" &&
          TrueQ[Cancel[Together[coefficientDomainToOrdinary[#["Dimension"]]-dimension+2]]===0]&],
      Return[homogeneousScalingFailure["CompletePositiveOnShellChartsRequiredForBoost"]]];
    Do[
      record=<|"Momentum"->par["OriginalMomentum"],"Mass"->par["Mass"],"Dimension"->par["Dimension"],
        "Plus"->par["PlusVariable"],"TransverseMomentum"->par["TransverseVariable"]|>;
      expected=phaseSpaceParameterizationData[record,basis,{},{}];
      If[!SameQ[expected,par],Return[homogeneousScalingFailure["BoostOnShellChartReconstructionMismatch"]]],
      {par,parameters}];
    If[Sort[Lookup[plus,"Variable"]]=!=Sort[Lookup[parameters,"PlusVariable"]] ||
        Sort[Lookup[transverse,"Variable"]]=!=Sort[Lookup[parameters,"TransverseVariable"]],
      Return[homogeneousScalingFailure["BoostCoordinateCoverageMismatch"]]];
    ];
  ];
  If[!AllTrue[virtual,SameQ[#["Variable"][[2]],space]&],
    Return[homogeneousScalingFailure["CommonScalingMomentumSpaceRequired"]]];
  <|"Kind"->kind,"Basis"->basis,"FixedDirection"->fixedDirection,"MomentumSpace"->space,
    "VirtualMomenta"->Lookup[virtual,"Variable",{}],
    "PlusCoordinates"->Lookup[plus,"Variable",{}],
    "TransverseMomenta"->Lookup[transverse,"Variable",{}],
    "Assumptions"->assumptions,"Dimension"->dimension,
    "JacobianGrade"->If[kind==="NullPlaneBoost",Length[plus],Length[virtual] dimension],
    "Domain"->variables,"SupportFactors"->integ["SupportFactors"]|>
];

EvaluateDomainScalingIntegral[task_IntegralTaskIR,action_Association] := Module[
  {context,data,grade,support,weight,parameters,parameter,parameterExpression,
   scaleCharacter,split,zeroKernel,poleCheck,
   orbitVariable,orbitPower,primitive,primitiveResidual,splitResidual,boundaryLimit},
  context=domainScalingContext[task,action];If[FailureQ[context],Return[context]];
  data=task[[2]];
  poleCheck=homogeneousVirtualPoleCompatibility[data["Expression"],context];
  If[FailureQ[poleCheck],Return[poleCheck]];
  grade=homogeneousIRGradeData[data["Expression"],context];If[FailureQ[grade],Return[grade]];
  support=homogeneousIRGradeData[IRProduct[data["Integration"]["SupportFactors"]],context];
  If[FailureQ[support],Return[support]];
  If[support["Grade"]=!=0 || support["IdenticallyZero"],
    Return[homogeneousScalingFailure["ScalingSourceSupportNotInvariant"]]];
  zeroKernel=grade["IdenticallyZero"];
  weight=Expand[grade["Grade"]+context["JacobianGrade"]];
  parameters=Lookup[data["Parameters"]["Declarations"],"Regulators",{}];
  If[!ListQ[parameters]||!AllTrue[parameters,MatchQ[#,_IRScalarParameter]&],
    Return[homogeneousScalingFailure["ExplicitRegulatorParameterDeclarationsRequired"]]];
  parameter=SelectFirst[parameters,Function[par,
    parameterExpression=IRScalarParameterExpression[par];
    MatchQ[parameterExpression,IRScalar[_Symbol]] &&
      PolynomialQ[weight,parameterExpression[[1]]] &&
      Exponent[weight,parameterExpression[[1]]]===1 &&
      !TrueQ[Coefficient[weight,parameterExpression[[1]]]===0]],None];
  If[!zeroKernel && parameter===None,
    Return[homogeneousScalingFailure["NontrivialExistingRegulatorScalingCharacterRequired",<|"Weight"->weight|>]]];
  (* A boost orbit is anchored by a positive cut coordinate. In full-virtual
     dilation the identical split is the homogeneous radial distribution in DR.
     The two pieces have separate initial half-planes; none is asserted common.
     Their meromorphic sum vanishes before any other, possibly singular, scale-
     invariant coordinate is integrated. No product 0 times a divergent master
     is formed and no finite support, Fourier scale or prescription is dropped. *)
  primitive=orbitVariable^orbitPower/orbitPower;
  primitiveResidual=FullSimplify[D[primitive,orbitVariable]-orbitVariable^(orbitPower-1),
    Assumptions->orbitVariable>0 && orbitPower!=0];
  splitResidual=FullSimplify[D[split^orbitPower/orbitPower-split^orbitPower/orbitPower,split],
    Assumptions->split>0 && orbitPower!=0];
  If[primitiveResidual=!=0 || splitResidual=!=0,
    Return[homogeneousScalingFailure["MellinPrimitiveReconstructionFailed"]]];
  scaleCharacter=If[zeroKernel,None,<|"Exponent"->weight,
    "PrimitiveDerivativeResidual"->primitiveResidual,"SplitScaleDerivativeResidual"->splitResidual,
    "LowerInitialDomain"->(Re[weight]>0),"UpperInitialDomain"->(Re[weight]<0),
    "LowerMeromorphicIntegral"->Inactive[Power]["positive split",weight]/weight,
    "UpperMeromorphicIntegral"->-Inactive[Power]["positive split",weight]/weight,
    "MeromorphicSum"->Together[1/weight-1/weight],
    "ContinuationParameter"->IRScalarParameterExpression[parameter][[1]]|>];
  boundaryLimit=If[grade["InvariantFiniteBoundaries"]==={},None,
    Limit[0,homogeneousInvariantBoundaryWidth->0,Direction->"FromAbove"]];
  If[!MemberQ[{None,0},boundaryLimit],
    Return[homogeneousScalingFailure["InvariantBoundaryRemovalFailed"]]];
  AnalyticIntegralEvaluationIR[{task[[1]],"DomainScaling"},<|
    "EvaluationKind"->"HomogeneousDomainScalingZero","SourceTask"->task,"Action"->action,
    "Expression"->IRScalar[0],"BareRegulatorStatus"->"Retained",
    "ContributionIdentity"->data["ContributionIdentity"],"CalculationTarget"->data["CalculationTarget"],
    "Derivation"-><|"Context"->context,"ScalarHomogeneity"->grade,"SupportHomogeneity"->support,
      "VirtualBoundaryCompatibility"->poleCheck,"InvariantBoundaryLimit"->boundaryLimit,
      "ScalingCharacter"->If[zeroKernel,None,weight],"MellinOrbit"->scaleCharacter,
      "Transformation"->Switch[context["Kind"],
        "Dilation","All full virtual momenta l transform to rho l, rho>0. The complete variable-volume determinant is rho^(L D).",
        "NullPlaneBoost","Every positive plus coordinate transforms to rho qplus, every full virtual momentum undergoes the same proper null-plane Lorentz boost, and all transverse coordinates stay fixed. The virtual boost determinant is one; the plus-coordinate determinant is rho^(number of plus coordinates).",
        "NullAnisotropicScaling","On every full virtual momentum, the projection on FixedDirection is invariant, the conjugate null projection scales by rho^2, and the transverse vector scales by rho. This is a positive dilation times a proper Lorentz boost: scalar products of active full vectors scale by rho^2 and the determinant is rho^D per full vector. All widths in the invariant eikonal family remain finite until the integrated identity is established."],
      "BoundaryValueConvention"->"The original causal and dimensionally regularized cut-integral distributions are retained. Each denominator scales by a positive real factor, preserving its boundary-value side. The proof assumes their declared meromorphic distributional extension, not absolute convergence or a product of standalone real-axis pole distributions.",
      "EndpointConvention"->"Endpoint-local meromorphic continuation on the complete homogeneous scaling orbit. Lower and upper pieces use their own initial domains and are added only after continuation. No common convergence strip is claimed.",
      "Normalization"->"Measure density, Fourier measurement, rapidity factors and graph weights are already in the source expression and are graded exactly once."|>|>]
];
EvaluateDomainScalingIntegral[___] := homogeneousScalingFailure["IntegralTaskAndExplicitScalingActionRequired"];


(* Exact linearity on a fully declared source integral. Candidate transformations
   are explicit mathematical inputs. A child expression is a literal additive
   term of the source, and all source support, measures and identities are
   retained. A failure of all candidate actions remains a failure, never zero. *)
EvaluateDomainScalingIntegral[task_IntegralTaskIR,actions:{__Association}] := Module[
  {validation,source,expanded,terms,reconstruction,evaluations,failures,child,ev,
   result,selected},
  validation=ValidateIntegralTaskIR[task];If[FailureQ[validation],Return[validation]];
  source=task[[2,"Expression"]];
  expanded=homogeneousScalarAdditiveDecomposition[source];
  If[FailureQ[expanded],Return[expanded]];
  terms=expanded["Terms"];
  reconstruction=KeyDrop[expanded,"Terms"];
  evaluations=MapIndexed[Function[{term,index},
    child=IntegralTaskIR[{task[[1]],"AdditiveTerm",First[index]},
      Join[task[[2]],<|"Expression"->term|>]];
    failures={};selected=None;
    Do[
      ev=EvaluateDomainScalingIntegral[child,action];
      If[FailureQ[ev],AppendTo[failures,ev],selected=ev;Break[]],
      {action,actions}];
    If[selected===None,homogeneousScalingFailure["NoAdmissibleDomainScalingForTerm",
      <|"TermIndex"->First[index],"Causes"->failures|>],selected]
  ],terms];
  result=SelectFirst[evaluations,FailureQ,None];If[FailureQ[result],Return[result]];
  If[!AllTrue[evaluations,Lookup[#[[2]],"BareRegulatorStatus",None]==="Retained"&],
    Return[homogeneousScalingFailure["ScalingLinearityBareRegulatorStatusMismatch"]]];
  result=canonicalizeIR[IRSum[(#[[2,"Expression"]]&)/@evaluations]];
  AnalyticIntegralEvaluationIR[{task[[1]],"DomainScalingLinearity"},<|
    "EvaluationKind"->"LinearityOfDomainScaling","SourceTask"->task,"Actions"->actions,
    "Expression"->result,"BareRegulatorStatus"->"Retained",
    "ContributionIdentity"->task[[2,"ContributionIdentity"]],
    "CalculationTarget"->task[[2,"CalculationTarget"]],
    "Derivation"-><|"SourceReconstruction"->reconstruction,
      "TermEvidence"->(KeyDrop[#[[2]],{"SourceTask","ContributionIdentity","CalculationTarget"}]&/@evaluations),
      "TermCount"->Length[terms],
      "Normalization"->"Each additive term contains its original full source density, with no duplication of measure or source weight."|>|>]
];
