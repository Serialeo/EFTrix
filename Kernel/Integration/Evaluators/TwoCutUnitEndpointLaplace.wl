(* Exact two-massless-cut Laplace/Fourier integration at generic regulator
   parameters. The current mathematical scope is the unit-transverse endpoint
   family identified by twoBodyUnitEndpointSplit. The separable endpoint part
   factorizes into two exact one-body moments. The connected part is integrated
   exactly over the pair invariant: ordinary terms give 3F2, while a remaining
   angular Gauss function times the finite-regulator Gauss function gives a
   Kampé de Fériet double hypergeometric function. No regulator limit,
   asymptotic expansion or Laurent expansion is performed here. *)

ClearAll[
  EvaluateTwoCutUnitEndpointLaplaceIntegral,
  twoCutLaplaceSourceContext,
  twoCutLaplacePreparedGroup,
  evaluatePreparedTwoCutLaplaceGroup,
  prepareTwoCutLaplaceSource,
  evaluateTwoCutLaplaceSources,
  twoCutLaplaceCharacter,
  twoCutLaplaceEulerMoment,
  twoCutLaplaceTotalPlus,
  twoCutLaplaceTotalProduct,
  twoCutLaplaceFractionPlus,
  twoCutLaplaceFractionMinus,
  twoCutLaplaceInvariantRatio
];

twoCutLaplaceCharacter[context_Association] := Module[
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

twoCutLaplaceEulerMoment[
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

(* This is the mathematical summation boundary, shared by collection
   scheduling and the evaluator. Admission fixes full positive massless-cut
   charts, no virtual loop or residual support, and a common total-momentum
   character. Keep every density with the same key together: cancellation may
   be necessary before endpoint integration. Graph/report identities and the
   density itself cannot split this class. Exact equality is conservative;
   no unproved regulator or parameter equivalence is inferred. Parameter
   declarations are merged in AnalyticContext (including conflict checks).
   Materialized regulators and signed boundary values remain in each Kernel;
   their upstream record layout is not a summation condition. *)
twoCutLaplaceSourceContext[source_, requirements_Association] := Module[
  {context, data, target, character, compactData, compactContext},
  context = cutLaplaceContext[source, requirements];
  If[FailureQ[context], Return[context, Module]];
  data = context["Data"];
  If[data["CutCount"] =!= 2 || data["LoopCount"] =!= 0,
    Return[twoBodyAngleFailure[
      "ExactlyTwoMasslessCutsWithoutVirtualLoopsRequired"], Module]];
  target = data["CalculationTarget"];
  If[Lookup[target, "Stage", None] =!= "Bare" ||
      Lookup[target, "Renormalization", Missing["NotSpecified"]] =!= None,
    Return[twoBodyAngleFailure["CommonBareTwoCutTargetRequired"], Module]];
  character = twoCutLaplaceCharacter[context];
  If[FailureQ[character], Return[character, Module]];
  (* Admission has consumed the full LightConeScalarKernelIR.  The exact
     two-real evaluator only needs the scalar density plus its current source binding
     and common analytic context.  Do not keep the full coordinate/witness
     object alive while the work unit waits in the scheduler. *)
  compactData = <|
    "SourceBinding" -> data["SourceBinding"],
    "CalculationTarget" -> target,
    "Dimension" -> data["Dimension"],
    "Positions" -> data["Positions"],
    "Frame" -> data["Frame"],
    "Kernel" -> data["Kernel"]
  |>;
  compactContext = Join[
    KeyTake[
      context,
      {
        "DistanceParameter","SquaredDistance","Assumptions","AnalyticContext",
        "Dimension","DimensionSymbol","Frame"
      }
    ],
    <|"Data" -> compactData|>
  ];
  <|
    "SourceID" -> source[[1]],
    "Context" -> compactContext,
    "Character" -> character,
    "SummationKey" -> {
      data["Dimension"], data["Positions"], context["Frame"],
      target, context["SquaredDistance"], context["Assumptions"], character
    }
  |>
];

(* Once a mathematical class is complete, retain its common context once.
   Each entry carries only its actual density and source needed for coverage. *)
twoCutLaplacePreparedGroup[prepared_List] := Module[{context,analyticContext},
  If[prepared==={} || !AllTrue[prepared,AssociationQ[#] &&
      ContainsAll[Keys[#],{"SourceID","Context","Character","SummationKey"}] &],
    Return[twoBodyAngleFailure["NonemptyPreparedTwoCutSourceListRequired"],Module]];
  If[!SameQ@@Lookup[prepared,"SummationKey"],
    Return[twoBodyAngleFailure["TwoCutSourceParameterDomainOrCharacterMismatch"],Module]];
  context=First[prepared]["Context"];
  analyticContext=bareMergeAnalyticContexts[#["Context"]["AnalyticContext"]&/@prepared];
  If[FailureQ[analyticContext],Return[analyticContext]];
  <|"Context"->Join[KeyTake[context,{"Assumptions","Dimension","DimensionSymbol","SquaredDistance"}],
      <|"AnalyticContext"->analyticContext|>],
    "Character"->First[prepared]["Character"],
    "CalculationTarget"->First[prepared]["Context"]["Data"]["CalculationTarget"],
    "Sources"->Map[Function[entry,
      Join[<|"SourceID"->entry["SourceID"]|>,
        KeyTake[entry["Context"]["Data"],{"SourceBinding","Kernel"}]]],prepared]|>
];

(* Evaluate one complete admitted mathematical group: sum current densities,
   resolve prescription boundaries, separate homogeneous factors, integrate
   angles and endpoint moments, and assemble the exact analytic result. *)
evaluatePreparedTwoCutLaplaceGroup[group_Association] := Catch[Module[
  {
    fail,data,context,char,dim,dimSymbol,H,b2,
    assumptions,ids,P=twoCutLaplaceTotalPlus,W=twoCutLaplaceTotalProduct,
    u=twoCutLaplaceFractionPlus,v=twoCutLaplaceFractionMinus,y=twoCutLaplaceInvariantRatio,
    scalarMap,boundary,matrix,wPower,f,
    angular,avg,gausses,split,sepCoefficient,connected,angularDomain,
    sepMoment,sepFinite,alpha,beta,c,outerMoment,radialUpper,radialLower,
    radialPower,radialArgument,radialPrefactor,radialRateResidual,
    radialArgumentResidual,
    radialData,phaseVolume,prefactor,coefficients, expandedConnected,records={},rows,gauss,
    reconstructed,record,conditions,domain,connectedExact,total,
    sourceBindings,target,rawMatrices
  },

  fail[tag_,d_:<||>] :=
    Throw[twoBodyAngleFailure[tag,d],twoCutLaplaceTag];

  data=group["Sources"];
  context=group["Context"];
  ids=Lookup[data,"SourceID"];
  If[!DuplicateFreeQ[ids],fail["DuplicateTwoCutIntegralSources"]];
  sourceBindings=Lookup[data,"SourceBinding"];
  target=group["CalculationTarget"];
  char=group["Character"];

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

  rawMatrices=(
    (#["Kernel"] 4 lcPlus[1] lcPlus[2] (2Pi)^(2(dim-1)))/.scalarMap
  )&/@data;
  (* Certify cancellation before removing prescribed boundary values. All
     sources already have the same domain, parameters and character. A zero
     density has no homogeneous degree and needs no nonzero endpoint theorem. *)
  matrix=Factor[Together[Total[rawMatrices]]];
  If[matrix===0,
    Return[<|
      "EvaluationKind"->"ExactSourceSumZero",
      "Sources"->sourceBindings,
      "Expression"->IRScalar[0],
      "AnalyticContext"->context["AnalyticContext"],
      "BareRegulatorStatus"->"Retained",
      "CalculationTarget"->target
    |>,Module]
  ];

  (* Boundary removal is local to each prescribed density. Consume it without
     storing a second matrix/evidence tree alongside the summed matrix. *)
  matrix=Factor[Total[Map[
    Function[rawMatrix,
      boundary=cutLaplaceBoundaryData[rawMatrix,{u,v,y,P,W},assumptions];
      If[FailureQ[boundary],Throw[boundary,twoCutLaplaceTag]];
      Factor[Together[boundary["Expression"]]]],rawMatrices]]];
  rawMatrices=.; boundary=.; data=.;
  If[!FreeQ[matrix,P],
    fail["BoostInvariantPairMatrixDensityRequired"]
  ];
  If[matrix===0,
    fail["TwoCutBoundaryCancellationRequiresExactSourceIdentity"]
  ];
  wPower=Cancel[Together[W D[matrix,W]/matrix]];
  If[!FreeQ[wPower,u|v|y|W],
    fail["HomogeneousTotalInvariantPowerRequired"]
  ];
  f=FullSimplify[matrix/W^wPower,Assumptions->assumptions];
  If[!FreeQ[f,W],fail["InvariantPowerSeparationFailed"]];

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
  connected=Collect[
    split["ConnectedAngularDensity"],
    gausses,
    FunctionExpand
  ];
  angularDomain=split["InitialAngularDomain"];
  angular=.; avg=.; split=.; matrix=.; f=.;

  conditions={FullSimplify[angularDomain,Assumptions->0<y<1]};
  (* Exact zero coefficients remove a whole linear summand before invoking
     its moment theorem; never form zero times a potentially singular value. *)
  If[sepCoefficient===0,
    sepFinite=0,
    sepMoment=laplaceFourierMoment[-1,-1,dim-2,
      Sequence@@char["Rates"],b2,context["Assumptions"]];
    If[FailureQ[sepMoment],Return[sepMoment,Module]];
    sepFinite=sepCoefficient(sepMoment["Expression"]/(2(2Pi)^(dim-1)))^2;
    AppendTo[conditions,FullSimplify[sepMoment["InitialDomain"],Assumptions->context["Assumptions"]]];
    sepMoment=.
  ];

  If[connected===0,
    connectedExact=0,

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

  expandedConnected=Expand[connected];
  coefficients=Table[
    {
      g,
      Together[
        FunctionExpand[
          Coefficient[expandedConnected,g]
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
      record=twoCutLaplaceEulerMoment[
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

  conditions=Join[conditions,Lookup[records,"InitialDomain",{}],
    {Re[radialLower]>0,Re[radialUpper[[1]]]>0,Re[radialUpper[[2]]]>0}];
  connectedExact=prefactor Total[
    Lookup[records,"Coefficient"] * Lookup[records,"MomentFunction"]];
  ];
  (* Every nonzero summand and the angular subtraction share an initial strip.
     A vanished summand contributes no extra convergence requirement. *)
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

  <|
    "EvaluationKind"->"TwoRealLaplaceExact",
    "Sources"->sourceBindings,
    "Expression"->IRScalar[total],
    "AnalyticContext"->context["AnalyticContext"],
    "BareRegulatorStatus"->"Retained",
    "CalculationTarget"->target
  |>],twoCutLaplaceTag];

(* Admission retains the scalar Kernel and SourceBinding, target, dimension,
   positions/frame, resolved distance, assumptions, AnalyticContext, character
   and SummationKey. It does not perform the group integral. *)
prepareTwoCutLaplaceSource[source_LightConeScalarKernelIR,requirements_Association] := Module[{data},
  data=twoCutLaplaceSourceContext[source,requirements];
  If[FailureQ[data],data,TwoCutLaplaceSourceIR[source[[1]],data]]
];

integralPipelineGroupKey[evaluateTwoCutLaplaceSources,TwoCutLaplaceSourceIR[_,data_Association]] := data["SummationKey"];
integralPipelinePreparedBinding[TwoCutLaplaceSourceIR[_,data_Association]] := data["Context"]["Data"]["SourceBinding"];

evaluateTwoCutLaplaceSources[sources:{__TwoCutLaplaceSourceIR}] := Module[{group,data},
  group=twoCutLaplacePreparedGroup[#[[2]]&/@sources];If[FailureQ[group],Return[group]];
  data=evaluatePreparedTwoCutLaplaceGroup[group];
  If[FailureQ[data],data,BareIntegralEvaluationIR[{First/@sources,data["EvaluationKind"]},data]]
];
evaluateTwoCutLaplaceSources[___] := twoBodyAngleFailure["PreparedTwoCutSourcesRequired"];

EvaluateTwoCutUnitEndpointLaplaceIntegral[sources_List,requirements_Association] := Module[{prepared,failure},
  If[sources==={} || !AllTrue[sources,MatchQ[#,_LightConeScalarKernelIR]&],
    Return[twoBodyAngleFailure["NonemptyCurrentScalarCutSourceListRequired"]]];
  prepared=RunIntegralPipeline[#,{IntegralPipelineStep[prepareTwoCutLaplaceSource,{requirements}]}]&/@sources;
  failure=SelectFirst[prepared,FailureQ,None];If[FailureQ[failure],Return[failure]];
  RunIntegralPipeline[prepared,{IntegralPipelineStep[evaluateTwoCutLaplaceSources,{}]}]
];
EvaluateTwoCutUnitEndpointLaplaceIntegral[___] := twoBodyAngleFailure["ScalarSourceListAndSquaredDistanceRequired"];
