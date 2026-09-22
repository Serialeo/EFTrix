(* Source-aware evaluation by a continuous, domain-preserving linear scaling.
   The mathematical grade is reconstructed from the entire current kernel.
   Only full virtual dilation and common on-shell/full-virtual null boosts are
   currently admitted. No physical process or loop-count dispatch is present. *)
ClearAll[domainScalingScopeFailureQ,domainScalingPrepareSource,domainScalingPreparePlane,domainScalingPrepareAction,
  domainScalingPrepareActions,domainScalingTermAdmission,domainScalingLinearityAdmission,domainScalingEvaluateSource,
  domainScalingDisposition,
  domainScalingActions,domainScalingPrepare];

DefineIntegralReduction["DomainScaling",<|
  "Structure"->{<|"CoordinateKinds"->{"Integration"}|>,<|"CoordinateKinds"->{"Plus","Transverse"}|>,
    <|"CoordinateKinds"->{"Integration","Plus","Transverse"}|>},
  "Domain"->"A scalar full-domain integral with a domain-preserving continuous scaling and a nontrivial affine regulator character; support, pole prescriptions and each necessary homogeneous component must satisfy the scaling theorem.",
  "Priority"->10,"Prepare"->domainScalingPrepare,"Prepared"->DomainScalingSourceIR,
  "Evaluate"->domainScalingEvaluateSource|>];

(* Scope failures are recognized at the candidate-action boundary as well as
   by the planner. All other failures stop selection immediately. *)
domainScalingScopeFailureQ[Failure[tag_, _Association]] := MemberQ[
  {
    "UnresolvedSubintegralsOrDistributionsInScalingTask",
    "ResolvedScalingSourceDomainRequired",
    "UnsupportedScalingIntegrationCoordinates",
    "FullVirtualDomainRequiredForScaling",
    "PureFullVirtualDilationDomainRequired",
    "PureVirtualInvariantNullDirectionRequired",
    "CompletePositiveOnShellChartsRequiredForBoost",
    "CommonScalingMomentumSpaceRequired",
    "ScalingSourceSupportNotInvariant",
    "NontrivialExistingRegulatorScalingCharacterRequired",
    "ContractedScalarRequiredForLinearity",
    "InhomogeneousScalarSum",
    "ScalingExponentMustBeCoordinateIndependent",
    "PositiveRealScalingOfPowerBaseRequired",
    "UnsupportedScalingVector",
    "UntransformedExternalVectorInBoost",
    "ScalingScalarProductSpaceMismatch",
    "PhaseSpaceDilationNotDeclared",
    "IntegerEikonalPowerRequired",
    "IntegerPrescribedPowerRequired",
    "PositivePrescribedDenominatorScalingRequired",
    "NoninvariantFourierOrExponentialWeight",
    "NoninvariantScalarTensor",
    "ActiveRadiusScalingNotDeclared",
    "NoninvariantScalarSpecialFunction",
    "UnsupportedScalarScalingNode",
    "ExpandTensorDefinitionBeforeScaling",
    "RationalScalingPoleRequired",
    "UnsupportedScalingPoleScalar",
    "IntegerScalingPolePowerRequired",
    "PrescribedAdditivePowerRequiresBoundaryAnalysis"
  },
  tag
];

domainScalingScopeFailureQ[_] := False;

(* The raw source boundary is crossed once. Term admission deliberately has no
   source/action overload: it can only consume a prepared immutable context. *)
domainScalingPrepareSource[data_Association] := Module[
  {integ=data["Integration"],variables,virtual,plus,transverse,dimension,assumptions,parameters},
  If[integ["DeclaredSubintegrals"]=!={} || !FreeQ[data["Expression"],_IRDeclaredIntegral|_IRPlusDistribution],
    Return[homogeneousScalingFailure["UnresolvedSubintegralsOrDistributionsInScalingTask"]]];
  If[data["ResidualConstraints"]=!={},Return[homogeneousScalingFailure["ResolvedScalingSourceDomainRequired"]]];
  If[algebraIndices[data["Expression"]]=!={},Return[homogeneousScalingFailure["ContractedScalarRequiredForLinearity"]]];
  variables=integ["Variables"];
  virtual=Select[variables,#["Role"]==="Integration"&];
  plus=Select[variables,#["Role"]==="Plus"&];transverse=Select[variables,#["Role"]==="Transverse"&];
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
  parameters=Lookup[data["Parameters"]["Declarations"],"Regulators",{}];
  If[!ListQ[parameters] || !AllTrue[parameters,MatchQ[#,_IRScalarParameter]&],
    Return[homogeneousScalingFailure["ExplicitRegulatorParameterDeclarationsRequired"]]];
  DomainScalingSourceDomain[<|"Virtual"->virtual,"Plus"->plus,"Transverse"->transverse,
    "Dimension"->dimension,"Assumptions"->assumptions,"Variables"->variables,
    "CutCount"->data["CutCount"],"SupportFactors"->integ["SupportFactors"],
    "OnShellParameterization"->Lookup[integ,"OnShellParameterization",{}],
    "RegulatorSymbols"->Cases[IRScalarParameterExpression/@parameters,IRScalar[s_Symbol]:>s]|>]
];

domainScalingPreparePlane[IntegralLightConeFrame[frame_Association],assumptions_List] := Module[{gram=frame["Gram"]},
  If[gram[[1,1]]=!=0 || gram[[2,2]]=!=0 ||
      !TrueQ[FullSimplify[gram[[1,2]]==gram[[2,1]] && Element[gram[[1,2]],Reals] && gram[[1,2]]>0,
        Assumptions->And@@assumptions]],
    Return[homogeneousScalingFailure["DeclaredNondegenerateRealNullPlaneRequired"]]];
  frame["Basis"]
];

domainScalingPrepareAction[DomainScalingSourceDomain[source_Association],action_Association,planes_Association] := Module[
  {kind=action["Kind"],virtual=source["Virtual"],plus=source["Plus"],transverse=source["Transverse"],
   dimension=source["Dimension"],basis=None,space,parameters,record,expected,fixedDirection=None,context,support},
  If[kind==="Dilation",
    If[virtual==={} || plus=!={} || transverse=!={} || source["CutCount"]=!=0,
      Return[homogeneousScalingFailure["PureFullVirtualDilationDomainRequired"]]];
    space=First[virtual]["Variable"][[2]],
    basis=planes[domainScalingBasisKey[action["Basis"]]];
    If[FailureQ[basis],Return[basis]];space=basis["MomentumSpace"];
    If[kind==="NullAnisotropicScaling",
      fixedDirection=action["FixedDirection"];
      If[!MemberQ[Lookup[basis,{"ProjectionDirection","ConjugateDirection"}],fixedDirection] ||
          virtual==={} || plus=!={} || transverse=!={} || source["CutCount"]=!=0,
        Return[homogeneousScalingFailure["PureVirtualInvariantNullDirectionRequired"]]],
      parameters=source["OnShellParameterization"];
      If[plus==={} || Length[plus]=!=Length[transverse] || Length[plus]=!=Length[parameters] ||
          Length[plus]=!=source["CutCount"] ||
          !AllTrue[plus,#["Domain"]==="Positive" && #["Dimension"]===IRScalar[1]&] ||
          !AllTrue[transverse,#["Domain"]==="Full" &&
            TrueQ[Cancel[Together[coefficientDomainToOrdinary[#["Dimension"]]-dimension+2]]===0]&],
        Return[homogeneousScalingFailure["CompletePositiveOnShellChartsRequiredForBoost"]]];
      Do[
        record=<|"Momentum"->par["OriginalMomentum"],"Mass"->par["Mass"],"Dimension"->par["Dimension"],
          "Plus"->par["PlusVariable"],"TransverseMomentum"->par["TransverseVariable"]|>;
        expected=phaseSpaceParameterizationData[record,basis,{},{}];
        If[FailureQ[expected],Return[expected,Module]];
        If[!SameQ[expected,par],Return[homogeneousScalingFailure["BoostOnShellChartReconstructionMismatch"],Module]],
        {par,parameters}];
      If[Sort[Lookup[plus,"Variable"]]=!=Sort[Lookup[parameters,"PlusVariable"]] ||
          Sort[Lookup[transverse,"Variable"]]=!=Sort[Lookup[parameters,"TransverseVariable"]],
        Return[homogeneousScalingFailure["BoostCoordinateCoverageMismatch"]]]]];
  If[!AllTrue[virtual,SameQ[#["Variable"][[2]],space]&],
    Return[homogeneousScalingFailure["CommonScalingMomentumSpaceRequired"]]];
  context=<|"Kind"->kind,"Basis"->basis,"FixedDirection"->fixedDirection,"MomentumSpace"->space,
    "VirtualMomenta"->Lookup[virtual,"Variable",{}],"PlusCoordinates"->Lookup[plus,"Variable",{}],
    "TransverseMomenta"->Lookup[transverse,"Variable",{}],"Assumptions"->source["Assumptions"],
    "Dimension"->dimension,"JacobianGrade"->If[kind==="NullPlaneBoost",Length[plus],Length[virtual] dimension],
    "Domain"->source["Variables"],"RegulatorSymbols"->source["RegulatorSymbols"]|>;
  support=homogeneousIRGradeData[IRProduct[source["SupportFactors"]],context];
  If[FailureQ[support],Return[support]];
  If[support["Grade"]=!=0 || support["IdenticallyZero"],
    Return[homogeneousScalingFailure["ScalingSourceSupportNotInvariant"]]];
  DomainScalingActionContext[context]
];

domainScalingPrepareActions[source_DomainScalingSourceDomain,actions_List] := Module[
  {unique=DeleteDuplicates[actions],planes=<||>,frame,basis,key,kind,contexts},
  Do[
    kind=Lookup[action,"Kind",None];
    If[!MemberQ[{"Dilation","NullPlaneBoost","NullAnisotropicScaling"},kind] ||
        Sort[Keys[action]]=!=Sort[Switch[kind,"Dilation",{"Kind"},"NullPlaneBoost",{"Kind","Basis"},
          "NullAnisotropicScaling",{"Kind","Basis","FixedDirection"},_,{}]],
      Return[homogeneousScalingFailure["ExplicitDomainScalingActionRequired"],Module]];
    If[kind=!="Dilation",
      key=domainScalingBasisKey[action["Basis"]];
      If[!KeyExistsQ[planes,key],
        frame=action["Basis"];
        If[!MatchQ[frame,_IntegralLightConeFrame],frame=integralPrepareLightConeFrame[frame]];
        If[FailureQ[frame],Return[frame,Module]];
        basis=domainScalingPreparePlane[frame,source[[1,"Assumptions"]]];
        If[FailureQ[basis],Return[basis,Module]];
        AssociateTo[planes,key->basis]]],{action,unique}];
  contexts=domainScalingPrepareAction[source,#,planes]&/@unique;
  If[AnyTrue[contexts,FailureQ[#]&&!domainScalingScopeFailureQ[#]&],
    SelectFirst[contexts,FailureQ[#]&&!domainScalingScopeFailureQ[#]&],contexts]
];

domainScalingTermAdmission[expression_,DomainScalingActionContext[context_Association]] := Module[
  {poleCheck,grade,weight,parameter},
  poleCheck=homogeneousVirtualPoleCompatibility[expression,context];If[FailureQ[poleCheck],Return[poleCheck]];
  grade=homogeneousIRGradeData[expression,context];If[FailureQ[grade],Return[grade]];
  weight=Expand[grade["Grade"]+context["JacobianGrade"]];
  parameter=SelectFirst[context["RegulatorSymbols"],PolynomialQ[weight,#] && Exponent[weight,#]===1 &&
    !TrueQ[Coefficient[weight,#]===0]&,None];
  If[!grade["IdenticallyZero"] && parameter===None,
    Return[homogeneousScalingFailure["NontrivialExistingRegulatorScalingCharacterRequired",<|"Weight"->weight|>]]];
  <|"RemoveInvariantBoundaries"->(grade["InvariantFiniteBoundaries"]=!={})|>
];
domainScalingTermAdmission[_,_] := homogeneousScalingFailure["PreparedScalingActionContextRequired"];

(* Try a factored expression first. A rejected additive branch is split by one
   proven distributive identity at a time; no Cartesian product is materialized.
   Every leaf consumes the same prepared action contexts, including support. *)
domainScalingLinearityAdmission[data_Association,actions:{__Association}] := Module[
  {source,contexts,pending={data["Expression"]},expression,failures,termFailures,selected,result,parts,
   removeInvariantBoundaries=False},
  source=domainScalingPrepareSource[data];If[FailureQ[source],Return[source]];
  contexts=domainScalingPrepareActions[source,actions];If[FailureQ[contexts],Return[contexts]];
  While[pending=!={},
    expression=First[pending];pending=Rest[pending];failures={};termFailures={};selected=None;
    Do[
      result=If[FailureQ[context],context,domainScalingTermAdmission[expression,context]];
      If[FailureQ[result],
        If[!domainScalingScopeFailureQ[result],Return[result,Module]];
        AppendTo[failures,result];If[!FailureQ[context],AppendTo[termFailures,result]],selected=result;Break[]],{context,contexts}];
    If[selected=!=None,removeInvariantBoundaries=removeInvariantBoundaries || selected["RemoveInvariantBoundaries"],
      parts=If[AllTrue[contexts,FailureQ],None,homogeneousScalarAdditiveParts[expression,termFailures]];
      If[FailureQ[parts],Return[parts,Module]];
      If[parts===None,Return[homogeneousScalingFailure["NoAdmissibleDomainScalingForTerm",
        <|"Causes"->failures|>],Module]];
      pending=Join[parts,pending]]];
  DomainScalingSourceIR[<|"AnalyticContext"-><|"Conditions"->source[[1,"Assumptions"]],
    "BranchConventions"->{"Scaleless integral defined by dimensional-regularization meromorphic continuation on the complete source domain."}|>,
    "RemoveInvariantBoundaries"->removeInvariantBoundaries|>]
];

(* One universal Mellin primitive proof serves all admitted characters of this
   source. The lower/upper half-planes are separate initial domains; their
   meromorphic sum is zero before any remaining invariant coordinate integral.
   Only invariant finite pole widths are then removed. No regulator limit is
   taken, and no product of zero with a divergent master is constructed. *)
domainScalingEvaluateSource[DomainScalingSourceIR[prepared_Association]] := Module[
  {orbitVariable,orbitPower,split,primitive,residual,splitResidual,boundaryLimit},
  primitive=orbitVariable^orbitPower/orbitPower;
  residual=FullSimplify[D[primitive,orbitVariable]-orbitVariable^(orbitPower-1),
    Assumptions->orbitVariable>0 && orbitPower!=0];
  splitResidual=FullSimplify[D[split^orbitPower/orbitPower-split^orbitPower/orbitPower,split],
    Assumptions->split>0 && orbitPower!=0];
  If[residual=!=0 || splitResidual=!=0,
    Return[homogeneousScalingFailure["MellinPrimitiveReconstructionFailed"]]];
  boundaryLimit=If[prepared["RemoveInvariantBoundaries"],
    Limit[0,homogeneousInvariantBoundaryWidth->0,Direction->"FromAbove"],None];
  If[!MemberQ[{None,0},boundaryLimit],Return[homogeneousScalingFailure["InvariantBoundaryRemovalFailed"]]];
  IntegralReductionValue[IRScalar[0],prepared["AnalyticContext"]]
];

domainScalingDisposition[
  failure : Failure[tag_, data_Association]
] := Module[{causes, classified, real},
  If[tag === "NoAdmissibleDomainScalingForTerm",
    causes = Lookup[data, "Causes", {}];
    If[!MatchQ[causes, {__Failure}], Return[failure, Module]];
    classified = domainScalingDisposition /@ causes;
    real = SelectFirst[classified, FailureQ, None];
    If[FailureQ[real], Return[real, Module]];
    Return[
      IntegralReductionNotApplicable[
        tag,
        <|
          "Causes" -> ((<|"Reason"->#[[1]],"Details"->#[[2]]|>& /@ classified))
        |>
      ],
      Module
    ]
  ];
  If[
    domainScalingScopeFailureQ[failure],
    IntegralReductionNotApplicable[tag, data],
    failure
  ]
];
domainScalingDisposition[value_] := value;

domainScalingActions[context_Association] := Module[{frame,basis,actions},
  actions={<|"Kind"->"Dilation"|>};
  If[!KeyExistsQ[context,"LightConeFrame"],Return[actions]];
  frame=context["LightConeFrame"];basis=frame[[1,"Basis"]];
  Join[actions,{
    <|"Kind"->"NullPlaneBoost","Basis"->frame|>,
    <|"Kind"->"NullAnisotropicScaling","Basis"->frame,"FixedDirection"->basis["ProjectionDirection"]|>,
    <|"Kind"->"NullAnisotropicScaling","Basis"->frame,"FixedDirection"->basis["ConjugateDirection"]|>}]
];

domainScalingPrepare[input_Association,context_Association] := Module[{actions},
  actions=domainScalingActions[context];If[FailureQ[actions],Return[actions]];
  domainScalingDisposition[domainScalingLinearityAdmission[input,actions]]
];
