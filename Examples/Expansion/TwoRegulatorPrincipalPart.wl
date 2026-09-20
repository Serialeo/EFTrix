(* Process-independent two-regulator fixture for PrincipalPart.

   The Bare input is a closed meromorphic expression built from Gamma
   functions and regulator-dependent powers.  No Laurent pole is written into
   the Bare expression by hand.  The existing expansion layer first produces
   an already-computed mixed Laurent expression.

   PrincipalPart is then used only as a small mathematical operation:

     PrincipalPart[series, etaLocal]

   projects that finite Laurent expression onto negative powers of etaLocal,
   keeping epsLocal dependence inside the coefficients.  The user remains in
   control of what to do with the result.  This Example manually subtracts the
   returned principal part and takes etaLocal -> 0, then applies PrincipalPart
   again to the resulting epsLocal series.

   No operator basis, counterterm, Z factor, subtraction scheme or
   renormalization interpretation is inferred by PrincipalPart. *)

Needs["EFTrix`"];
ClearAll[TwoRegulatorPrincipalPartExample];

TwoRegulatorPrincipalPartExample[] := Module[
  {
    etaParameter,epsParameter,xParameter,
    transverseFactor,bareExpression,structureTag,metadata,task,
    taskValidation,evaluation,bare,bareValidation,closedBareView,closedBare,
    request,expanded,expansionValidation,etaStage,mixedSeries,
    etaResidueExact,expectedEtaPrincipalPart,etaPrincipalPart,
    m1Exact,m1SeriesFromMixed,m1SeriesIndependent,
    expectedEpsPrincipalPart,epsPrincipalPart,m2Series,finalOrderedLimit
  },

  etaParameter=IRScalarParameter[
    "ExpansionFixture.eta",
    <|
      "Expression"->IRScalar[eta],
      "Domain"->Reals,
      "Assumptions"->{},
      "MassDimension"->0
    |>
  ];
  epsParameter=IRScalarParameter[
    "ExpansionFixture.eps",
    <|
      "Expression"->IRScalar[eps],
      "Domain"->Reals,
      "Assumptions"->{},
      "MassDimension"->0
    |>
  ];
  xParameter=IRScalarParameter[
    "ExpansionFixture.x",
    <|
      "Expression"->IRScalar[x],
      "Domain"->Reals,
      "Assumptions"->{x>0},
      "MassDimension"->0
    |>
  ];

  (* A typical integrated transverse factor: the dimensional pole is encoded
     in Gamma[-eps], while x^eps keeps an exact scale dependence. *)
  transverseFactor=
    Exp[EulerGamma eps] Gamma[-eps] x^eps;

  (* Closed Bare expression.  Gamma[eta] generates the first regulator pole,
     and the power (1+eta)^eps couples the two regulators without inserting
     any explicit 1/eta or 1/eps term.  The second term leaves a genuine
     dimensional double pole after the eta subtraction. *)
  bareExpression=
    transverseFactor Gamma[eta] (1+eta)^eps+
      transverseFactor^2;

  structureTag="CutParticles=0;BranchLoops(T=0,AntiT=0)";
  metadata=<|
    "MetadataScope"->"CutGraphStructure",
    "CutParticleMultiplicity"->0,
    "TotalBranchLoopOrder"->0,
    "BranchLoopOrders"-><|"T"->0,"AntiT"->0|>,
    "ForwardGraphLoopOrder"->0,
    "PerturbativeOrder"-><|"ExampleOrder"->1|>,
    "SubtractionRegion"->"None",
    "ContributionStatus"->"Original",
    "StructureTag"->structureTag,
    "Tags"->{structureTag}
  |>;

  task=IntegralTaskIR[
    "ExpansionFixture.Source",
    <|
      "Expression"->IRScalar[bareExpression],
      "Integration"-><|
        "Variables"->{},
        "Measure"->IRScalar[1],
        "MeasureApplication"->"IncludedInExpression",
        "SupportFactors"->{},
        "SupportApplication"->"IncludedInExpression",
        "DeclaredSubintegrals"->{},
        "Dimension"->IRScalar[4]
      |>,
      "Parameters"-><|
        "Declarations"-><|
          "Request"->{xParameter},
          "Regulators"->{etaParameter,epsParameter}
        |>,
        "Domains"->{},
        "Assumptions"->{x>0}
      |>,
      "Cut"-><|
        "Particles"->{},
        "MeasureData"->{},
        "ConstraintReduction"->None,
        "MomentumBases"-><|"Cut"->{},"T"->{},"AntiT"->{}|>
      |>,
      "Poles"-><|"All"->{},"T"->{},"AntiT"->{}|>,
      "Regulators"-><|
        "Factors"->{},
        "FactorApplication"->"IncludedInExpression",
        "Binding"->None,
        "Prescription"->None
      |>,
      "Transforms"-><|
        "SourceMomentumRouting"->{},
        "MeasurementFactors"->{},
        "WeightApplication"->"IncludedInExpression"
      |>,
      "CalculationTarget"-><|
        "Stage"->"Bare",
        "AnalyticTarget"-><|
          "Kind"->"MatrixElement",
          "Representation"->"Algebraic"
        |>,
        "Renormalization"->None
      |>,
      "ContributionIdentity"-><|
        "OnShellPhaseSpaceID"->"ExpansionFixture.ZeroVariable",
        "ProblemID"->"ExpansionFixture",
        "ContributionMetadata"->metadata,
        "RealizationKey"->"ExpansionFixture.Realization"
      |>,
      "RegionExpansion"->None,
      "Provenance"-><|
        "Purpose"->"TwoRegulatorPrincipalPartFixture"
      |>,
      "Diagnostics"->{}
    |>
  ];

  taskValidation=ValidateIntegralTaskIR[task];
  If[FailureQ[taskValidation],Return[taskValidation,Module]];

  evaluation=EvaluateZeroVariableIntegral[task];
  If[FailureQ[evaluation],Return[evaluation,Module]];

  bare=AssembleBareMatrixElement[{task},{evaluation}];
  If[FailureQ[bare],Return[bare,Module]];
  bareValidation=ValidateBareMatrixElementIR[bare];
  If[FailureQ[bareValidation],Return[bareValidation,Module]];

  closedBareView=MathematicalExpressionView[bare];
  If[FailureQ[closedBareView],Return[closedBareView,Module]];
  closedBare=Replace[closedBareView,IRScalar[value_]:>value];
  If[
    !TrueQ[
      FullSimplify[
        closedBare-bareExpression,
        Assumptions->x>0
      ]===0
    ],
    Return[
      Failure[
        "ExpansionFixtureBareExpressionMismatch",
        <|"Actual"->closedBareView,"Expected"->IRScalar[bareExpression]|>
      ],
      Module
    ]
  ];

  (* Ask the existing expansion layer for a genuine mixed Laurent
     representation.  The positive orders are retained as ordinary algebraic
     data; this Example does not assign them any counterterm or operator-basis
     interpretation. *)
  request=ExpressionExpansionRequest[
    "ExpansionFixture.MixedLaurentSeries",
    {
      SeriesAt["ExpansionFixture.eta",0,1,"Variable"->etaLocal],
      SeriesAt["ExpansionFixture.eps",0,1,"Variable"->epsLocal]
    }
  ];
  expanded=ExpandAnalyticExpression[bare,request];
  If[FailureQ[expanded],Return[expanded,Module]];
  expansionValidation=ValidateExpressionExpansionIR[expanded];
  If[FailureQ[expansionValidation],Return[expansionValidation,Module]];

  etaStage=ExpansionStageExpression[expanded,1];
  mixedSeries=ExpansionStageExpression[expanded,2];

  (* Independent first principal part from the exact Bare residue.
     This check is external to PrincipalPart: it verifies that the already
     computed mixed Laurent expression contains the correct eta pole. *)
  etaResidueExact=FullSimplify[
    Limit[eta closedBare,eta->0],
    Assumptions->x>0
  ];
  expectedEtaPrincipalPart=
    Normal@Series[
      etaResidueExact/.eps->epsLocal,
      {epsLocal,0,1}
    ]/etaLocal;

  etaPrincipalPart=PrincipalPart[mixedSeries,etaLocal];
  If[FailureQ[etaPrincipalPart],Return[etaPrincipalPart,Module]];

  If[
    !TrueQ[
      FullSimplify[
        etaPrincipalPart-expectedEtaPrincipalPart,
        Assumptions->x>0
      ]===0
    ],
    Return[
      Failure[
        "ExpansionFixtureEtaPrincipalPartMismatch",
        <|
          "Actual"->etaPrincipalPart,
          "Expected"->expectedEtaPrincipalPart
        |>
      ],
      Module
    ]
  ];

  (* Everything after PrincipalPart is deliberately ordinary user-controlled
     algebra.  The primitive itself does not subtract or take a limit. *)
  m1SeriesFromMixed=FullSimplify[
    Limit[
      mixedSeries-etaPrincipalPart,
      etaLocal->0
    ],
    Assumptions->x>0
  ];

  (* Independent exact route used only as an Example cross-check. *)
  m1Exact=FullSimplify[
    Limit[
      closedBare-etaResidueExact/eta,
      eta->0
    ],
    Assumptions->x>0
  ];
  m1SeriesIndependent=Normal@Series[
    m1Exact/.eps->epsLocal,
    {epsLocal,0,1}
  ];

  If[
    !TrueQ[
      FullSimplify[
        m1SeriesFromMixed-m1SeriesIndependent,
        Assumptions->x>0
      ]===0
    ],
    Return[
      Failure[
        "ExpansionFixtureSecondSeriesMismatch",
        <|
          "FromMixedSeries"->m1SeriesFromMixed,
          "IndependentSeries"->m1SeriesIndependent
        |>
      ],
      Module
    ]
  ];

  expectedEpsPrincipalPart=
    Coefficient[m1SeriesIndependent,epsLocal,-2]/epsLocal^2+
      Coefficient[m1SeriesIndependent,epsLocal,-1]/epsLocal;
  epsPrincipalPart=PrincipalPart[m1SeriesFromMixed,epsLocal];
  If[FailureQ[epsPrincipalPart],Return[epsPrincipalPart,Module]];

  If[
    !TrueQ[
      FullSimplify[
        epsPrincipalPart-expectedEpsPrincipalPart,
        Assumptions->x>0
      ]===0
    ],
    Return[
      Failure[
        "ExpansionFixtureEpsPrincipalPartMismatch",
        <|
          "Actual"->epsPrincipalPart,
          "Expected"->expectedEpsPrincipalPart
        |>
      ],
      Module
    ]
  ];

  m2Series=FullSimplify[
    m1SeriesFromMixed-epsPrincipalPart,
    Assumptions->x>0
  ];
  finalOrderedLimit=FullSimplify[
    Limit[m2Series,epsLocal->0],
    Assumptions->x>0
  ];

  <|
    "BareMatrixElement"->bare,
    "ClosedBareExpression"->closedBareView,
    "ExpansionRequest"->request,
    "Expansion"->expanded,
    "EtaExpansionStage"->etaStage,
    "MixedLaurentSeries"->mixedSeries,
    "PrincipalPartFixture"->{
      <|
        "Step"->1,
        "Variable"->etaLocal,
        "InputExpression"->mixedSeries,
        "PrincipalPart"->etaPrincipalPart,
        "OtherVariableRetained"->
          !FreeQ[etaPrincipalPart,epsLocal],
        "UserRemainderBeforeLimit"->
          FullSimplify[mixedSeries-etaPrincipalPart],
        "UserResultAfterLimit"->m1SeriesFromMixed
      |>,
      <|
        "Step"->2,
        "Variable"->epsLocal,
        "InputExpression"->m1SeriesFromMixed,
        "PrincipalPart"->epsPrincipalPart,
        "UserRemainderBeforeLimit"->m2Series,
        "UserResultAfterLimit"->finalOrderedLimit
      |>
    },
    "IndependentChecks"-><|
      "EtaPrincipalPart"->expectedEtaPrincipalPart,
      "SecondSeries"->m1SeriesIndependent,
      "EpsPrincipalPart"->expectedEpsPrincipalPart
    |>,
    "Semantics"-><|
      "PrincipalPartInfersOperatorBasis"->False,
      "PrincipalPartInfersCounterterm"->False,
      "PrincipalPartTakesLimit"->False,
      "PrincipalPartExpandsClosedFunctions"->False,
      "BareContainsExplicitLaurentPoles"->False
    |>
  |>
];

(* Example:
   result=TwoRegulatorPrincipalPartExample[];

   The Bare object contains only Gamma functions and regulator-dependent
   powers; the Laurent expression is generated by the expansion module.

   PrincipalPart is then applied to the already-computed series.  The user,
   not PrincipalPart, decides whether to subtract the result, take a limit,
   interpret it as a counterterm, or use it to explore new operator
   structures. *)
