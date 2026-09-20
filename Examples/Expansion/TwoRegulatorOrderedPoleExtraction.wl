(* Process-independent two-regulator fixture for the post-Bare expansion
   layer.  The Bare input is a closed meromorphic expression built from Gamma
   functions and regulator-dependent powers.  No Laurent pole is written into
   the Bare expression by hand.

   This Example fixes the ordered one-loop scalar semantics with tree
   normalization M^(0)=1:

     Bare(eta,eps)
       -> one requested mixed Laurent representation
       -> Z_eta from the eta principal part
       -> subtract Z_eta M^(0), then eta->0
       -> M1(eps)
       -> expand M1 in eps again
       -> Z_eps from the eps principal part
       -> subtract Z_eps M^(0)
       -> M2(eps).

   The first counterterm is allowed to depend on the regulator that has not yet
   been removed.  Thus Z_eta(eta,eps) may contain eps dependence.  After the
   eta subtraction and ordered eta->0 limit, M1 and the later Z_eps contain no
   eta.

   This is an executable mathematical fixture, not a production Z-factor
   solver.  Higher perturbative orders and operator mixing also require the
   appropriate lower-order counterterm products and Born/mixing structures. *)

Needs["EFTrix`"];
ClearAll[TwoRegulatorOrderedPoleExtractionExample];

TwoRegulatorOrderedPoleExtractionExample[] := Module[
  {
    etaParameter,epsParameter,xParameter,
    transverseFactor,bareExpression,structureTag,metadata,task,
    taskValidation,evaluation,bare,bareValidation,closedBareView,closedBare,
    request,expanded,expansionValidation,etaStage,mixedSeries,
    etaResidueExact,zEtaExact,zEtaSeries,zEtaFromMixed,
    m1Exact,m1SeriesFromMixed,m1SeriesIndependent,
    zEps,m2Series,finalOrderedLimit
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
        "Purpose"->"TwoRegulatorOrderedPoleExtractionFixture"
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
     data; this one-loop fixture does not claim to determine the depth required
     by a future higher-loop counterterm recursion. *)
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

  (* Independent first-regulator residue from the exact Bare expression. *)
  etaResidueExact=FullSimplify[
    Limit[eta closedBare,eta->0],
    Assumptions->x>0
  ];
  zEtaExact=etaResidueExact/eta;

  (* The mixed Laurent representation contains the same Z_eta, now itself
     expanded in eps through the requested eps order. *)
  zEtaSeries=Normal@Series[
    etaResidueExact/.eps->epsLocal,
    {epsLocal,0,1}
  ];
  zEtaSeries=zEtaSeries/etaLocal;
  zEtaFromMixed=
    Coefficient[mixedSeries,etaLocal,-1]/etaLocal;

  If[
    !TrueQ[
      FullSimplify[
        zEtaFromMixed-zEtaSeries,
        Assumptions->x>0
      ]===0
    ],
    Return[
      Failure[
        "ExpansionFixtureEtaCountertermMismatch",
        <|"FromMixedSeries"->zEtaFromMixed,"Independent"->zEtaSeries|>
      ],
      Module
    ]
  ];

  (* Subtract the exact first counterterm, then take the ordered eta->0 limit.
     The object passed to the second extraction contains no eta. *)
  m1Exact=FullSimplify[
    Limit[closedBare-zEtaExact,eta->0],
    Assumptions->x>0
  ];
  If[!FreeQ[m1Exact,eta],
    Return[
      Failure[
        "ExpansionFixtureEtaSurvivedOrderedLimit",
        <|"ResidualMatrixElement"->m1Exact|>
      ],
      Module
    ]
  ];

  (* The same M1 is recovered from the complete mixed Laurent representation:
     remove its eta principal part and then set etaLocal=0. *)
  m1SeriesFromMixed=FullSimplify[
    Limit[mixedSeries-zEtaFromMixed,etaLocal->0],
    Assumptions->x>0
  ];

  (* "Expand again": independently expand M1, not Bare, in the second
     regulator. *)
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
        "ExpansionFixtureSecondExpansionMismatch",
        <|
          "FromMixedSeries"->m1SeriesFromMixed,
          "IndependentSecondExpansion"->m1SeriesIndependent
        |>
      ],
      Module
    ]
  ];

  (* M1 has a double dimensional pole.  With M^(0)=1, the one-loop fixture
     identifies Z_eps with the complete eps principal part. *)
  zEps=
    Coefficient[m1SeriesIndependent,epsLocal,-2]/epsLocal^2+
      Coefficient[m1SeriesIndependent,epsLocal,-1]/epsLocal;

  If[!FreeQ[zEps,Alternatives[eta,etaLocal]],
    Return[
      Failure[
        "ExpansionFixtureSecondCountertermContainsFirstRegulator",
        <|"Zeps"->zEps|>
      ],
      Module
    ]
  ];

  m2Series=FullSimplify[
    m1SeriesIndependent-zEps,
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
    "OrderedExtractionFixture"->{
      <|
        "Step"->1,
        "CoordinateID"->"ExpansionFixture.eta",
        "ExactZ"->zEtaExact,
        "ZInMixedSeries"->zEtaSeries,
        "PrincipalPartFromMixedSeries"->zEtaFromMixed,
        "CountertermContribution"->-zEtaExact,
        "OrderedLimit"->HoldForm[eta->0],
        "ResidualMatrixElement"->m1Exact
      |>,
      <|
        "Step"->2,
        "CoordinateID"->"ExpansionFixture.eps",
        "InputMatrixElement"->m1Exact,
        "SecondExpansion"->m1SeriesIndependent,
        "SameSeriesRecoveredFromMixedExpansion"->m1SeriesFromMixed,
        "Z"->zEps,
        "CountertermContribution"->-zEps,
        "ResidualMatrixElement"->m2Series
      |>
    },
    "FinalOrderedLimit"->finalOrderedLimit,
    "Semantics"-><|
      "FirstZMayDependOnLaterRegulator"->True,
      "FirstResidualContainsFirstRegulator"->False,
      "SecondZContainsFirstRegulator"->False,
      "SecondExpansionInput"->
        "ResidualMatrixElementAfterFirstSubtractionAndOrderedLimit",
      "BareContainsExplicitLaurentPoles"->False
    |>
  |>
];

(* Example:
   result=TwoRegulatorOrderedPoleExtractionExample[];

   The Bare object contains only Gamma functions and regulator-dependent
   powers; the Laurent poles are generated by the expansion module.

   The first Z_eta is allowed to depend on eps.  Only after subtracting it and
   taking eta->0 do we obtain M1(eps).  The second expansion is performed on
   M1, so Z_eps contains no eta.

   No production ordered-extraction API is called by this Example. *)
