(* Exact unit-transverse endpoint and connected angular moments at generic regulator parameters. The supported analytic results retain all meromorphic poles. *)
ClearAll[twoCutUnitEndpointPrepare,evaluateTwoCutEndpointIntegral,twoCutUnitEndpointEulerMoment,twoCutUnitEndpointTag];

DefineIntegralReduction["TwoCutUnitEndpoint",<|
  "Input"->TwoCutAngularIntegralIR,
  "Domain"->"A fully summed homogeneous two-body angular integral admitting the proved unit-transverse endpoint decomposition, with the endpoint and connected angular convergence conditions retained.",
  "Prepare"->twoCutUnitEndpointPrepare,"Prepared"->TwoCutEndpointIntegralIR,
  "Evaluate"->evaluateTwoCutEndpointIntegral|>];

twoCutUnitEndpointEulerMoment[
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

(* This method owns its endpoint hypothesis. An alternative endpoint theorem
   can register on TwoCutAngularIntegralIR without repeating source summation,
   boundary analysis, homogeneity or angular integration. *)
twoCutUnitEndpointPrepare[input:TwoCutAngularIntegralIR[data_Association],_Association] := Module[
  {angular=data["Angular"],coordinates=data["Coordinates"],split,valid},
  valid=ValidateTwoCutAngularIntegralIR[input];If[FailureQ[valid],Return[valid]];
  split=twoBodyUnitEndpointSplit[angular["SourceExpression"],angular,
    coordinates["Fractions"],coordinates["InvariantRatio"],
    data["Context"]["Dimension"],data["InvariantPower"]];
  If[MatchQ[split,Failure["OutsideUnitTransverseEndpointScope",_Association]],
    Return[IntegralReductionNotApplicable[split[[1]],split[[2]]]]];
  If[FailureQ[split],Return[split]];
  TwoCutEndpointIntegralIR[Join[KeyDrop[data,{"Angular"}],<|
      "Coefficient"->split["Coefficient"],"ConnectedAngularDensity"->split["ConnectedAngularDensity"],
      "InitialAngularDomain"->split["InitialAngularDomain"]|>]]
];
evaluateTwoCutEndpointIntegral[TwoCutEndpointIntegralIR[data_Association]] := Catch[Module[
  {
    fail,context=data["Context"],char=data["Character"],dim,dimSymbol,H,b2,
    assumptions,P,W,u,v,y,
    wPower=data["InvariantPower"],gausses,sepCoefficient=data["Coefficient"],
    connected=data["ConnectedAngularDensity"],angularDomain=data["InitialAngularDomain"],
    sepMoment,sepFinite,alpha,beta,c,outerMoment,radialUpper,radialLower,
    radialPower,radialArgument,radialPrefactor,radialRateResidual,radialArgumentResidual,
    radialData,phaseVolume,prefactor,coefficients,expandedConnected,records={},rows,gauss,
    reconstructed,record,conditions,domain,connectedExact,total
  },
  fail[tag_,d_:<||>] := Throw[twoBodyAngleFailure[tag,d],twoCutUnitEndpointTag];
  {P,W,{u,v},y}=Lookup[data["Coordinates"],{"TotalPlus","TotalProduct","Fractions","InvariantRatio"}];
  dim=context["Dimension"];dimSymbol=context["DimensionSymbol"];H=(dim-2)/2;
  b2=context["SquaredDistance"] char["FourierCoefficient"]^2;
  assumptions=And[context["Assumptions"],P>0,W>0,0<u<1,0<v<1,0<y<1];
  gausses=DeleteDuplicates@Cases[connected,g_Hypergeometric2F1:>g,{0,Infinity}];
  connected=Collect[connected,gausses,FunctionExpand];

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

  phaseVolume=data["PhaseSpaceVolume"];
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
      record=twoCutUnitEndpointEulerMoment[
        row["Coefficient"],
        row["Powers"],
        gauss,
        alpha,
        beta,
        radialData,
        y
      ];
      If[FailureQ[record],
        Throw[record,twoCutUnitEndpointTag]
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

  IntegralReductionValue[IRScalar[total]]],twoCutUnitEndpointTag];
