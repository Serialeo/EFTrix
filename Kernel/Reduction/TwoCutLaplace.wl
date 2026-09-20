(* Exact two-massless-cut Laplace/Fourier integration at generic regulator
   parameters. The current mathematical scope is the unit-transverse endpoint
   family identified by twoBodyUnitEndpointSplit. The separable endpoint part
   factorizes into two exact one-body moments. The connected part is integrated
   exactly over the pair invariant: ordinary terms give 3F2, while a remaining
   angular Gauss function times the finite-regulator Gauss function gives a
   Kampé de Fériet double hypergeometric function. No regulator limit,
   asymptotic expansion or Laurent expansion is performed here. *)

ClearAll[
  ReduceTwoCutUnitEndpointLaplaceIntegral,
  twoCutLaplaceData,
  twoCutCharacter,
  twoCutExactEulerMoment,
  twoCutTotalPlus,
  twoCutTotalProduct,
  twoCutFractionPlus,
  twoCutFractionMinus,
  twoCutInvariantRatio
];

twoCutCharacter[context_Association] := Module[
  {qs,ts,zs,arg,fs,As,Bs,residual},
  qs={lcPlus[1],lcPlus[2]};
  ts={lcGram[1,1],lcGram[2,2]};
  zs={lcFourier[1,1],lcFourier[1,2]};
  arg=Expand[context["Data"]["CharacterArgument"]];
  fs=Coefficient[arg,#]/I&/@zs;
  As=-Coefficient[arg,#]&/@qs;
  Bs=MapThread[FullSimplify[-#1 Coefficient[arg,#2]]&,{qs,ts}];
  residual=Together[
    Expand[
      arg-Total[
        MapThread[
          I #1 #2-#3 #4-#5 #6/#4&,
          {fs,zs,As,qs,Bs,ts}
        ]
      ]
    ]
  ];
  If[
    residual=!=0 ||
      !SameQ@@fs ||
      !SameQ@@As ||
      !SameQ@@Bs ||
      !FreeQ[{fs,As,Bs},Alternatives@@Join[qs,ts,zs]] ||
      !TrueQ[
        FullSimplify[
          First[As]>0 &&
            First[Bs]>0 &&
            Element[First[fs],Reals] &&
            First[fs]!=0,
          Assumptions->context["Assumptions"]
        ]
      ],
    Return[
      twoBodyAngleFailure[
        "CommonTotalMomentumLaplaceCharacterRequired",
        <|"Argument"->arg|>
      ]
    ]
  ];
  <|
    "Rates"->{First[As],First[Bs]},
    "FourierCoefficient"->First[fs],
    "ReconstructionResidual"->residual
  |>
];

twoCutExactEulerMoment[
  coefficient_,
  powers_List,
  gauss_,
  alpha_,
  beta_,
  radial_Association,
  y_
] := Module[
  {
    a,b,radialUpper,radialLower,radialPower,radialArgument,
    gaussUpper,gaussLower,gaussArgument,value,series,initialDomain
  },
  If[
    Length[powers]=!=2 ||
      !ContainsAll[
        Keys[radial],
        {
          "UpperParameters","LowerParameter","OneMinusYPower",
          "Argument"
        }
      ],
    Return[
      twoBodyAngleFailure[
        "ExactTwoCutMomentParametersRequired",
        <|"Powers"->powers,"RadialData"->radial|>
      ]
    ]
  ];
  radialUpper=radial["UpperParameters"];
  radialLower=radial["LowerParameter"];
  radialPower=radial["OneMinusYPower"];
  radialArgument=radial["Argument"];
  If[Length[radialUpper]=!=2,
    Return[
      twoBodyAngleFailure["TwoUpperRadialGaussParametersRequired"]
    ]
  ];
  a=alpha+powers[[1]]+1;
  b=beta+powers[[2]]+radialPower+1;

  (* Termwise integration is an identity on the common absolute-convergence
     domain.  For an angular Gauss in y,

       Beta[a+m,b+n]/Beta[a,b]
         = (a)_m (b)_n/(a+b)_(m+n),

     while for an angular Gauss in 1-y,

       Beta[a,b+m+n]/Beta[a,b]
         = (b)_(m+n)/(a+b)_(m+n).

     These are exactly the two Kampé de Fériet parameter patterns below. *)

  If[
    gauss===None,
    value=Beta[a,b] HypergeometricPFQ[
      Append[radialUpper,b],
      {radialLower,a+b},
      radialArgument
    ];
    initialDomain=Re[a]>0 && Re[b]>0;
    Return[
      <|
        "Coefficient"->coefficient,
        "EndpointPowers"->powers,
        "EulerParameters"->{a,b},
        "AngularGauss"->None,
        "MomentFunction"->value,
        "InitialDomain"->initialDomain,
        "SeriesInitialArgumentDomain"->Abs[radialArgument]<1,
        "Continuation"->
          "The 3F2 is first obtained by termwise integration for |z|<1 and then analytically continued to the physical negative real z without crossing the Gauss cut."
      |>
    ]
  ];

  If[
    Head[Unevaluated[gauss]] =!= Hypergeometric2F1 || Length[List@@gauss] =!= 4,
    Return[
      twoBodyAngleFailure[
        "AngularGaussFunctionRequired",
        <|"Function"->gauss,"Head"->Head[Unevaluated[gauss]]|>
      ]
    ]
  ];
  gaussUpper=Take[List@@gauss,2];
  gaussLower=gauss[[3]];
  gaussArgument=gauss[[4]];

  Which[
    SameQ[gaussArgument,y],
      series=IRKampeDeFeriet[
        {},
        Join[gaussUpper,{a}],
        Join[radialUpper,{b}],
        {a+b},
        {gaussLower},
        {radialLower},
        1,
        radialArgument
      ];
      initialDomain=
        Re[a]>0 &&
        Re[b]>0 &&
        Re[b+gaussLower-Total[gaussUpper]]>0,

    SameQ[gaussArgument,1-y],
      series=IRKampeDeFeriet[
        {b},
        gaussUpper,
        radialUpper,
        {a+b},
        {gaussLower},
        {radialLower},
        1,
        radialArgument
      ];
      initialDomain=
        Re[a]>0 &&
        Re[b]>0 &&
        Re[a+gaussLower-Total[gaussUpper]]>0,

    True,
      Return[
        twoBodyAngleFailure[
          "EulerGaussEndpointArgumentRequired",
          <|"Function"->gauss|>
        ]
      ]
  ];

  value=Beta[a,b] series;
  <|
    "Coefficient"->coefficient,
    "EndpointPowers"->powers,
    "EulerParameters"->{a,b},
    "AngularGauss"->gauss,
    "MomentFunction"->value,
    "InitialDomain"->initialDomain,
    "SeriesInitialArgumentDomain"->Abs[radialArgument]<1,
    "Continuation"->
      "The Kampé de Fériet double series follows from the two Gauss series and the Euler beta integral on their common absolute-convergence domain. The result is then continued meromorphically in the parameters and from -1<z<0 along the negative real finite-regulator axis; this path crosses no Gauss branch cut."
  |>
];

twoCutLaplaceData[sources_List,requirements_Association] := Catch[Module[
  {
    fail,contexts,data,common,context,chars,char,dim,dimSymbol,H,b2,
    assumptions,ids,P=twoCutTotalPlus,W=twoCutTotalProduct,
    u=twoCutFractionPlus,v=twoCutFractionMinus,y=twoCutInvariantRatio,
    scalarMap,rawMatrix,boundary,matrices,matrix,wPower,f,
    angular,avg,gausses,split,sepCoefficient,sepRational,connected,residual,
    sepMoment,sepFinite,alpha,beta,c,outerMoment,radialUpper,radialLower,
    radialPower,radialArgument,radialPrefactor,radialRateResidual,
    radialArgumentResidual,
    radialData,phaseVolume,prefactor,coefficients,records={},rows,gauss,
    reconstructed,record,conditions,domain,connectedExact,total,
    regulatorSemantics,sourceTasks,targets,identities
  },

  fail[tag_,d_:<||>] :=
    Throw[twoBodyAngleFailure[tag,d],twoCutLaplaceTag];

  If[
    sources==={} ||
      !AllTrue[sources,MatchQ[#,_LightConeScalarKernelIR]&],
    fail["NonemptyCurrentScalarCutSourceListRequired"]
  ];
  ids=First/@sources;
  If[!DuplicateFreeQ[ids],fail["DuplicateTwoCutIntegralSources"]];

  contexts=laplaceCutContext[#,requirements]&/@sources;
  If[!FreeQ[contexts,_Failure],
    Return[FirstCase[contexts,x_Failure:>x],Module]
  ];
  data=Lookup[contexts,"Data"];
  context=First[contexts];
  sourceTasks=Lookup[data,"SourceTask"];

  If[
    !AllTrue[data,#["CutCount"]===2&&#["LoopCount"]===0&],
    fail["ExactlyTwoMasslessCutsWithoutVirtualLoopsRequired"]
  ];

  regulatorSemantics=(#[[2,"Regulators"]]&) /@ sourceTasks;
  common=MapThread[
    Function[{x,regulators},
      {
        x["Dimension"],
        x["Positions"],
        x["Frame"],
        x["SourceTask"][[2,"Parameters"]],
        regulators,
        x["SourceTask"][[2,"CalculationTarget"]]
      }
    ],
    {data,regulatorSemantics}
  ];
  If[!SameQ@@common,fail["TwoCutSourceParameterOrDomainMismatch"]];

  targets=#[[2,"CalculationTarget"]]&/@sourceTasks;
  If[
    !SameQ@@targets ||
      Lookup[First[targets],"Stage",None]=!="Bare" ||
      Lookup[First[targets],"Renormalization",Missing["NotSpecified"]]=!=None,
    fail["CommonBareTwoCutTargetRequired"]
  ];

  chars=twoCutCharacter/@contexts;
  If[!FreeQ[chars,_Failure],
    Return[FirstCase[chars,x_Failure:>x],Module]
  ];
  If[!SameQ@@chars,fail["TwoCutSourceCharacterMismatch"]];
  char=First[chars];

  dim=context["Dimension"];
  dimSymbol=context["DimensionSymbol"];
  H=(dim-2)/2;
  b2=context["SquaredDistance"] char["FourierCoefficient"]^2;
  assumptions=And[
    context["Assumptions"],
    P>0,W>0,0<u<1,0<v<1,0<y<1
  ];

  scalarMap={
    lcPlus[1]->u P,
    lcPlus[2]->(1-u)P,
    lcGram[1,1]->u v W,
    lcGram[2,2]->(1-u)(1-v)W,
    lcGram[1,2]->(u+v-2u v-y)W/2
  };

  matrices=MapIndexed[
    Function[{d,index},
      rawMatrix=(
        d["Kernel"] 4 lcPlus[1] lcPlus[2] (2Pi)^(2(dim-1))
      )/.scalarMap;
      boundary=laplaceCutRealBoundaryData[
        rawMatrix,{u,v,y,P,W},assumptions
      ];
      If[FailureQ[boundary],Throw[boundary,twoCutLaplaceTag]];
      <|
        "SourceKernelID"->ids[[First[index]]],
        "Matrix"->Factor[Together[boundary["Expression"]]],
        "BoundaryRemoval"->boundary
      |>
    ],
    data
  ];

  matrix=Factor[Total[Lookup[matrices,"Matrix"]]];
  If[!FreeQ[matrix,P],
    fail["BoostInvariantPairMatrixDensityRequired"]
  ];
  If[
    matrix===0,
    wPower=-2;
    f=0,
    wPower=Cancel[Together[W D[matrix,W]/matrix]];
    If[!FreeQ[wPower,u|v|y|W],
      fail["HomogeneousTotalInvariantPowerRequired"]
    ];
    f=FullSimplify[matrix/W^wPower,Assumptions->assumptions];
    If[!FreeQ[f,W],fail["InvariantPowerSeparationFailed"]]
  ];

  angular=twoBodyAngularAverage[f,{u,v},y,dim];
  If[FailureQ[angular],Return[angular,Module]];
  avg=angular["Expression"];
  gausses=DeleteDuplicates@Cases[
    avg,g_Hypergeometric2F1:>g,{0,Infinity}
  ];

  split=twoBodyUnitEndpointSplit[
    f,angular,{u,v},y,dim,wPower
  ];
  If[FailureQ[split],Return[split,Module]];
  sepCoefficient=split["Coefficient"];
  sepRational=sepCoefficient split["RationalTemplate"];
  connected=Collect[
    split["ConnectedAngularDensity"],
    gausses,
    FunctionExpand
  ];
  residual=split["ReconstructionResidual"];

  sepMoment=laplaceFourierMoment[
    -1,-1,dim-2,
    Sequence@@char["Rates"],
    b2,
    context["Assumptions"]
  ];
  If[FailureQ[sepMoment],Return[sepMoment,Module]];
  sepFinite=sepCoefficient(
    sepMoment["Expression"]/(2(2Pi)^(dim-1))
  )^2;

  alpha=(dim-4)/2;
  beta=-2-alpha-wPower;
  c=1+alpha+wPower;

  outerMoment=laplaceFourierMoment[
    -1,c,dim-2,
    char["Rates"][[1]],
    char["Rates"][[2]]/(1-y),
    b2,
    assumptions
  ];
  If[FailureQ[outerMoment],Return[outerMoment,Module]];

  radialUpper=outerMoment["UpperParameters"];
  radialLower=outerMoment["LowerParameter"];
  radialPower=radialUpper[[2]];
  radialArgument=FullSimplify[
    -b2/(4 Times@@char["Rates"]),
    Assumptions->context["Assumptions"]
  ];
  If[
    !TrueQ[
      FullSimplify[
        radialArgument<0,
        Assumptions->context["Assumptions"]
      ]
    ],
    fail[
      "NegativeFiniteRegulatorGaussArgumentRequired",
      <|"Argument"->radialArgument|>
    ]
  ];

  radialPrefactor=FullSimplify[
    Pi^radialLower *
      Gamma[radialUpper[[1]]] *
      Gamma[radialUpper[[2]]] /
      Gamma[radialLower] *
      char["Rates"][[1]]^-radialUpper[[1]] *
      char["Rates"][[2]]^-radialUpper[[2]],
    Assumptions->assumptions
  ];

  radialRateResidual=Together[
    outerMoment["Rates"][[2]]-
      char["Rates"][[2]]/(1-y)
  ];
  radialArgumentResidual=Together[
    -outerMoment["SquaredDistance"]/
      (4 Times@@outerMoment["Rates"])-
      radialArgument(1-y)
  ];
  If[
    radialRateResidual=!=0 ||
      radialArgumentResidual=!=0,
    fail[
      "FiniteRegulatorOuterMomentReconstructionFailed",
      <|
        "RateResidual"->radialRateResidual,
        "ArgumentResidual"->radialArgumentResidual
      |>
    ]
  ];

  radialData=<|
    "UpperParameters"->radialUpper,
    "LowerParameter"->radialLower,
    "OneMinusYPower"->radialPower,
    "Argument"->radialArgument,
    "Prefactor"->radialPrefactor,
    "RateFactorizationResidual"->radialRateResidual,
    "ArgumentFactorizationResidual"->radialArgumentResidual,
    "PositiveBranchFactorization"->
      "Because the second Laplace rate and 1-y are strictly positive on the initial integration domain, (B/(1-y))^(-V)=B^(-V)(1-y)^V on the principal branch."
  |>;

  phaseVolume=twoBodyPhaseSpaceVolume[dim];
  prefactor=
    phaseVolume["Coefficient"] radialPrefactor /
    (2(2Pi)^dim);

  coefficients=Table[
    {
      g,
      Together[
        FunctionExpand[
          Coefficient[Expand[connected],g]
        ]
      ]
    },
    {g,gausses}
  ];
  AppendTo[
    coefficients,
    {
      None,
      Together[
        FunctionExpand[
          connected/.
            Thread[
              gausses->
                ConstantArray[0,Length[gausses]]
            ]
        ]
      ]
    }
  ];

  reconstructed=Total[
    #[[2]] If[#[[1]]===None,1,#[[1]]]&/@coefficients
  ];
  If[
    FullSimplify[
      FunctionExpand[reconstructed-connected]
    ]=!=0,
    fail["LinearGaussCoefficientReconstructionFailed"]
  ];

  Do[
    gauss=piece[[1]];
    rows=twoBodyEndpointMonomials[piece[[2]],y];
    If[FailureQ[rows],Return[rows,Module]];
    Do[
      record=twoCutExactEulerMoment[
        row["Coefficient"],
        row["Powers"],
        gauss,
        alpha,
        beta,
        radialData,
        y
      ];
      If[FailureQ[record],
        Throw[record,twoCutLaplaceTag]
      ];
      AppendTo[records,record],
      {row,rows}
    ],
    {piece,coefficients}
  ];

  conditions=Join[
    Lookup[records,"InitialDomain",{}],
    {
      Re[radialLower]>0,
      Re[radialUpper[[1]]]>0,
      Re[radialUpper[[2]]]>0,
      FullSimplify[
        angular["InitialAngularDomain"],
        Assumptions->0<y<1
      ]
    }
  ];
  domain=FullSimplify[
    Reduce[And@@conditions,dimSymbol,Reals]
  ];
  If[
    domain===False ||
      !FreeQ[domain,_Reduce|$Failed],
    fail[
      "CommonPairMomentConvergenceStripUnproven",
      <|"Conditions"->conditions|>
    ]
  ];

  connectedExact=prefactor Total[
    Lookup[records,"Coefficient"] *
    Lookup[records,"MomentFunction"]
  ];
  total=sepFinite+connectedExact;

  If[
    !FreeQ[
      total,
      Alternatives[
        P,W,u,v,y,
        _Integrate,_Inactive,_IRDeclaredIntegral,
        _Failure,$Failed,Indeterminate,ComplexInfinity
      ]
    ],
    fail[
      "TwoCutExactIntegralUnfinished",
      <|"Expression"->HoldForm[total]|>
    ]
  ];

  identities=#[[2,"ContributionIdentity"]]&/@sourceTasks;

  <|
    "EvaluationKind"->"TwoRealLaplaceExact",
    "SourceKernels"->sources,
    "Requirements"->requirements,
    "Expression"->IRScalar[total],
    "BareRegulatorStatus"->"Retained",
    "ContributionIdentity"-><|
      "SourceIdentities"->identities
    |>,
    "CalculationTarget"->First[targets],
    "Derivation"-><|
      "Context"->
        KeyDrop[context,{"Data","Task","Source"}],
      "Character"->char,
      "ScalarMap"->scalarMap,
      "TotalInvariantConvention"-><|
        "NullNormalization"->
          coefficientDomainToOrdinary[
            context["Frame"]["Normalization"]
          ],
        "Definition"->
          "W=2 Kplus Kminus/(n.nbar); K^2=y W and Kperp^2=(1-y) W.",
        "LorentzVolume"->
          "dKplus dKminus dperpK/(n.nbar) = dP ds dperpK/(2P)."
      |>,
      "MatrixReconstructions"->matrices,
      "MatrixDensity"->matrix,
      "InvariantPower"->wPower,
      "AngularInput"->f,
      "AngularReduction"->angular,
      "EndpointSplit"->split,
      "SeparableRationalDensity"->sepRational,
      "SeparableAngularResidual"->residual,
      "SeparableExactExpression"->sepFinite,
      "ConnectedAngularDensity"->connected,
      "OuterFiniteRegulatorMoment"->outerMoment,
      "FiniteRegulatorRadialData"->radialData,
      "PhaseSpaceVolume"->phaseVolume,
      "ConnectedPrefactor"->prefactor,
      "ExactEulerGaussMoments"->records,
      "CommonInitialDimensionDomain"->domain,
      "DoubleSeriesInitialArgumentDomain"->
        (Abs[radialArgument]<1),
      "PhysicalArgumentContinuation"-><|
        "Argument"->radialArgument,
        "Condition"->(radialArgument<0),
        "Path"->
          "Continue from -1<z<0 along the negative real axis to the physical finite-regulator value; no Gauss branch cut is crossed."
      |>,
      "RegulatorTreatment"->
        "All regulator dependence is retained in the exact integrated expression. No regulator limit, asymptotic expansion, Laurent expansion, subtraction or renormalization is performed."
    |>
  |>
],twoCutLaplaceTag];

ReduceTwoCutUnitEndpointLaplaceIntegral[
  sources_List,
  requirements_Association
] := Module[{data},
  data=twoCutLaplaceData[sources,requirements];
  If[
    FailureQ[data],
    data,
    AnalyticIntegralEvaluationIR[
      {First/@sources,"TwoRealLaplaceExact"},
      data
    ]
  ]
];

ReduceTwoCutUnitEndpointLaplaceIntegral[___] :=
  twoBodyAngleFailure[
    "ScalarSourceListAndSquaredDistanceRequired"
  ];
