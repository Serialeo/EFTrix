(* Source-aware evaluation by a continuous, domain-preserving linear scaling.
   The mathematical grade is reconstructed from the entire current kernel.
   Only full virtual dilation and common on-shell/full-virtual null boosts are
   currently admitted. No physical process or loop-count dispatch is present. *)
ClearAll[domainScalingContext,domainScalingAdmission,domainScalingEvaluateAdmitted,domainScalingEvaluation,
  domainScalingLinearityAdmission,domainScalingEvaluateTerms,domainScalingLinearity, EvaluateDomainScalingIntegral];

domainScalingContext[data_Association, action_Association] := Module[
  {integ,variables,virtual,plus,transverse,kind,basis=None,
   space,dimension,gram,assumptions,parameters,expected,record,limits,fixedDirection=None},
  integ=data["Integration"];variables=integ["Variables"];
  kind=Lookup[action,"Kind",None];
  If[! MemberQ[{"Dilation","NullPlaneBoost","NullAnisotropicScaling"},kind] ||
      Sort[Keys[action]]=!=Sort[Switch[kind,"Dilation",{"Kind"},
        "NullPlaneBoost",{"Kind","Basis"},"NullAnisotropicScaling",{"Kind","Basis","FixedDirection"},_,{}]],
    Return[homogeneousScalingFailure["ExplicitDomainScalingActionRequired"]]];
  If[integ["DeclaredSubintegrals"]=!={} ||
      !FreeQ[data["Expression"],_IRDeclaredIntegral|_IRPlusDistribution|_IREndpointDelta|
        _IREndpointMeromorphicContinuation|_IRDistributionAction],
    Return[homogeneousScalingFailure["UnresolvedSubintegralsOrDistributionsInScalingTask"]]];
  If[data["ResidualConstraints"]=!={},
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
  assumptions=data["Assumptions"];
  assumptions=Which[assumptions===True,{},Head[assumptions]===And,List@@assumptions,
    ListQ[assumptions],assumptions,True,{assumptions}];
  If[TrueQ[FullSimplify[And@@assumptions]===False],
    Return[homogeneousScalingFailure["InconsistentScalingParameterAssumptions"]]];
  If[kind==="Dilation",
    If[virtual==={} || plus=!={} || transverse=!={} || data["CutCount"]=!=0,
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
          virtual==={} || plus=!={} || transverse=!={} || data["CutCount"]=!=0,
        Return[homogeneousScalingFailure["PureVirtualInvariantNullDirectionRequired"]]],
    parameters=Lookup[integ,"OnShellParameterization",{}];
    If[plus==={} || Length[plus]=!=Length[transverse] || Length[plus]=!=Length[parameters] ||
        Length[plus]=!=data["CutCount"] ||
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

domainScalingAdmission[data_Association,action_Association] := Module[
  {context,grade,support,weight,parameters,parameter,parameterExpression,
   scaleCharacter,split,zeroKernel,poleCheck,
   orbitVariable,orbitPower,primitive,primitiveResidual,splitResidual,boundaryLimit},
  context=domainScalingContext[data,action];If[FailureQ[context],Return[context]];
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
  <|"Context"->context,"Grade"->grade,"Weight"->weight,
    "ZeroKernel"->zeroKernel,"Parameter"->parameter|>
];

domainScalingEvaluation[data_Association,action_Association] := Module[{admission},
  admission=domainScalingAdmission[data,action];If[FailureQ[admission],Return[admission]];
  domainScalingEvaluateAdmitted[data,admission]
];

domainScalingEvaluateAdmitted[data_Association,admission_Association] := Module[
  {context=admission["Context"],grade=admission["Grade"],weight=admission["Weight"],
   zeroKernel=admission["ZeroKernel"],parameter=admission["Parameter"],
   primitive,orbitVariable,orbitPower,primitiveResidual,splitResidual,split,scaleCharacter,boundaryLimit},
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
  BareIntegralEvaluationIR[{data["SourceBinding"]["ID"],"DomainScaling"},<|
    "EvaluationKind"->"HomogeneousDomainScalingZero",
    "Sources"->{data["SourceBinding"]},
    "Expression"->IRScalar[0],
    "AnalyticContext"->bareMergeAnalyticContexts[{data["AnalyticContext"],
      bareAnalyticContext[{},{},context["Assumptions"],
        {"Scaleless integral defined by dimensional-regularization meromorphic continuation on the complete source domain."},{}]}],
    "BareRegulatorStatus"->"Retained",
    "CalculationTarget"->data["CalculationTarget"]
  |>]
];
EvaluateDomainScalingIntegral[___] := homogeneousScalingFailure["IntegralTaskAndExplicitScalingActionRequired"];


(* Exact linearity on a fully declared source integral. Candidate transformations
   are explicit mathematical inputs. A child expression is a literal additive
   term of the source, and all source support, measures and identities are
   retained. A failure of all candidate actions remains a failure, never zero. *)
domainScalingLinearityAdmission[data_Association,actions:{__Association}] := Module[
  {source,expanded,terms,evaluations,failures,child,ev,
   result,selected},
  source=data["Expression"];
  expanded=homogeneousScalarAdditiveDecomposition[source];
  If[FailureQ[expanded],Return[expanded]];
  terms=expanded["Terms"];
  evaluations=MapIndexed[Function[{term,index},
    child=Join[data,<|"Expression"->term|>];
    failures={};selected=None;
    Do[
      ev=domainScalingAdmission[child,action];
      If[FailureQ[ev],AppendTo[failures,ev],selected=ev;Break[]],
      {action,actions}];
    If[selected===None,homogeneousScalingFailure["NoAdmissibleDomainScalingForTerm",
      <|"TermIndex"->First[index],"Causes"->failures|>],<|"Expression"->term,"Admission"->selected|>]
  ],terms];
  result=SelectFirst[evaluations,FailureQ,None];If[FailureQ[result],Return[result]];
  DomainScalingSourceIR[data["SourceBinding"]["ID"],
    <|"Data"->KeyDrop[data,"Expression"],"Terms"->evaluations|>]
];

domainScalingEvaluateTerms[DomainScalingSourceIR[_,prepared_Association]] := Module[
  {data=prepared["Data"],evaluations,result},
  evaluations=Map[Function[row,domainScalingEvaluateAdmitted[
    Join[data,<|"Expression"->row["Expression"]|>],row["Admission"]]],prepared["Terms"]];
  result=SelectFirst[evaluations,FailureQ,None];If[FailureQ[result],Return[result]];
  If[!AllTrue[evaluations,Lookup[#[[2]],"BareRegulatorStatus",None]==="Retained"&],
    Return[homogeneousScalingFailure["ScalingLinearityBareRegulatorStatusMismatch"]]];
  result=canonicalizeIR[IRSum[(#[[2,"Expression"]]&)/@evaluations]];
  BareIntegralEvaluationIR[{data["SourceBinding"]["ID"],"DomainScalingLinearity"},<|
    "EvaluationKind"->"LinearityOfDomainScaling",
    "Sources"->{data["SourceBinding"]},
    "Expression"->result,
    "AnalyticContext"->bareMergeAnalyticContexts[#[[2,"AnalyticContext"]]&/@evaluations],
    "BareRegulatorStatus"->"Retained",
    "CalculationTarget"->data["CalculationTarget"]
  |>]
];

domainScalingLinearity[data_Association,actions:{__Association}] := Module[{prepared},
  prepared=domainScalingLinearityAdmission[data,actions];
  If[FailureQ[prepared],prepared,domainScalingEvaluateTerms[prepared]]
];

EvaluateDomainScalingIntegral[task_IntegralTaskIR,action_Association] := Module[{valid},
  valid=ValidateIntegralTaskIR[task];If[FailureQ[valid],Return[valid]];
  domainScalingEvaluation[integralTaskMathematicalInput[task,bareEvaluationSourceBinding[task]],action]
];
EvaluateDomainScalingIntegral[task_IntegralTaskIR,actions:{__Association}] := Module[{valid},
  valid=ValidateIntegralTaskIR[task];If[FailureQ[valid],Return[valid]];
  domainScalingLinearity[integralTaskMathematicalInput[task,bareEvaluationSourceBinding[task]],actions]
];
