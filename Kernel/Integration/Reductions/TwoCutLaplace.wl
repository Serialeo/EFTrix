(* Complete compatible two-body densities are combined before boundary and angular integration. The actual angular result is handed to the endpoint reductions. *)

ClearAll[
  twoCutLaplaceSourceContext,
  prepareTwoCutAngularIntegral,twoCutLaplacePrepare,twoCutLaplacePreparedKey,
  evaluateTwoCutLaplaceSources,
  twoCutLaplaceCharacter,
  twoCutLaplaceTotalPlus,
  twoCutLaplaceTotalProduct,
  twoCutLaplaceFractionPlus,
  twoCutLaplaceFractionMinus,
  twoCutLaplaceInvariantRatio
];

DefineIntegralReduction["TwoCutLaplace",<|
  "Input"->CutLaplaceContextIR,
  "Structure"-><|"CutCount"->2,"LoopCount"->0|>,
  "Domain"->"Two massless positive cut coordinates, no remaining virtual integral, and a common total-momentum Laplace/Fourier character; complete compatible sources must be summed before angular integration.",
  "Prepare"->twoCutLaplacePrepare,"Prepared"->Association,
  "Summation"->twoCutLaplacePreparedKey,"Evaluate"->evaluateTwoCutLaplaceSources|>];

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

twoCutLaplaceSourceContext[context_Association] := Module[
  {data=context["Data"],character},
  If[data["CutCount"] =!= 2 || data["LoopCount"] =!= 0,
    Return[twoBodyAngleFailure[
      "ExactlyTwoMasslessCutsWithoutVirtualLoopsRequired"], Module]];
  character = twoCutLaplaceCharacter[context];
  If[FailureQ[character], Return[character, Module]];
  (* Retain only the density and the mathematical data needed after the
     complete compatible class arrives. The framework owns source context. *)
  <|
    "Kernel" -> data["Kernel"],
    "Context" -> KeyTake[context,{"SquaredDistance","Assumptions","Dimension","DimensionSymbol"}],
    "Character" -> character,
    "SummationKey" -> {
      data["Dimension"], data["Positions"], context["Frame"],
      context["SquaredDistance"], context["Assumptions"], character
    }
  |>
];

(* Sum a complete admitted class, resolve boundaries and compute its angular
   representation once. Endpoint methods consume this current result. *)
prepareTwoCutAngularIntegral[prepared:{__Association}] := Catch[Module[
  {
    fail,context=First[prepared]["Context"],char=First[prepared]["Character"],dim,b2,
    assumptions,P=twoCutLaplaceTotalPlus,W=twoCutLaplaceTotalProduct,
    u=twoCutLaplaceFractionPlus,v=twoCutLaplaceFractionMinus,y=twoCutLaplaceInvariantRatio,
    scalarMap,boundary,matrix,wPower,f,angular,rawMatrices
  },

  fail[tag_,d_:<||>] :=
    Throw[twoBodyAngleFailure[tag,d],twoCutLaplaceTag];

  dim=context["Dimension"];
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
  )&/@prepared;
  (* Certify cancellation before removing prescribed boundary values. All
     sources already have the same domain, parameters and character. A zero
     density has no homogeneous degree and needs no nonzero endpoint theorem. *)
  matrix=Factor[Together[Total[rawMatrices]]];
  If[matrix===0,
    Return[IntegralReductionValue[IRScalar[0]],Module]
  ];

  (* Boundary removal is local to each prescribed density. Consume it without
     storing a second matrix/evidence tree alongside the summed matrix. *)
  matrix=Factor[Total[Map[
    Function[rawMatrix,
      boundary=laplaceFourierBoundaryData[rawMatrix,assumptions];
      If[FailureQ[boundary],Throw[boundary,twoCutLaplaceTag]];
      Factor[Together[boundary["Expression"]]]],rawMatrices]]];
  rawMatrices=.; boundary=.;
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
  TwoCutAngularIntegralIR[<|
    "Context"->context,"Character"->char,"InvariantPower"->wPower,
    "PhaseSpaceVolume"->KeyTake[twoBodyPhaseSpaceVolume[dim],{"Coefficient","InvariantPower"}],
    "Coordinates"-><|"TotalPlus"->P,"TotalProduct"->W,"Fractions"->{u,v},"InvariantRatio"->y|>,
    "Angular"->angular
  |>]],twoCutLaplaceTag];

evaluateTwoCutLaplaceSources[prepared:{__Association}] := Module[{data},
  data=prepareTwoCutAngularIntegral[prepared];
  If[FailureQ[data] || MatchQ[data,_IntegralReductionValue],data,IntegralReductionRemainder[data]]
];
evaluateTwoCutLaplaceSources[___] := twoBodyAngleFailure["PreparedTwoCutSourcesRequired"];

twoCutLaplacePrepare[CutLaplaceContextIR[context_Association],_Association] :=
  Replace[twoCutLaplaceSourceContext[context],
    Failure["CommonTotalMomentumLaplaceCharacterRequired",details_Association] :>
      IntegralReductionNotApplicable["CommonTotalMomentumLaplaceCharacterRequired",details]];
twoCutLaplacePreparedKey[data_Association] := data["SummationKey"];
