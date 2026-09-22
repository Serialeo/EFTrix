(* Source-aware use of the null-transfer Euler integral. The result is a
   still-to-be-integrated cut kernel, never a final soft function. *)

ClearAll[
  nullEikonalLoopAdmission, nullEikonalLoopEvaluateAdmitted,
  nullEikonalLoopPrepare,
  evaluateAdmittedNullEikonalLoop
];

DefineIntegralReduction["NullEikonalEuler",<|
  "Input"->CutLaplaceContextIR,
  "Structure"-><|"CutCount"->1,"LoopCount"->1|>,
  "Domain"->"One massless cut coordinate and one null-eikonal Euler loop with consistent causal sides, supported affine denominators and a loop-independent cut character. The resulting cut integral is admitted separately from its actual kernel.",
  "Prepare"->nullEikonalLoopPrepare,"Prepared"->NullEikonalLoopSourceIR,
  "Evaluate"->evaluateAdmittedNullEikonalLoop|>];

nullEikonalLoopAdmission[
  data_Association
] := Module[
  {
    frame,normalization,coordinates,projections,eval,
    canonicalKernel,forwardRule,inverseRule,residual
  },
  If[data["LoopCount"]=!=1 || data["CutCount"]=!=1,
    Return[nullEulerFailure["OneFullLoopAndOneMasslessCutRequired"]]
  ];

  frame=data["Frame"][[1,"Basis"]];
  normalization=coefficientDomainToOrdinary[frame["Normalization"]];

  (* Keep n fixed and set nbarCanonical=2 nbar/(n.nbar). This changes
     scalar coordinates, not the Lorentz integration variable or its measure.
     A null cut then has kminusCanonical=pperp^2/kplus. *)
  forwardRule=lcLoopMinus[1]->(normalization/2)lcLoopMinus[1];
  inverseRule=lcLoopMinus[1]->(2/normalization)lcLoopMinus[1];
  canonicalKernel=data["Kernel"]/.forwardRule;
  residual=FullSimplify[(canonicalKernel/.inverseRule)-data["Kernel"]];
  If[
    residual=!=0,
    Return[
      nullEulerFailure[
        "NullFrameCoordinateReconstructionFailed",
        <|"Residual"->residual|>
      ]
    ]
  ];

  coordinates={
    lcLoopSquare[1],lcLoopCut[1,1],lcLoopPlus[1],lcLoopMinus[1]
  };
  projections={lcPlus[1],lcGram[1,1]/lcPlus[1]};

  If[
    !FreeQ[data["Character"],Alternatives@@coordinates] ||
      !FreeQ[data["Expression"],_lcLoopPosition|_lcLoopPair] ||
      data["SupportFactors"]=!={},
    Return[
      nullEulerFailure[
        "UnconstrainedVirtualKernelAndIndependentCutCharacterRequired"
      ]
    ]
  ];

  eval=nullEulerAdmission[
    canonicalKernel,
    coordinates,
    projections,
    data["Dimension"]
  ];
  If[FailureQ[eval],Return[eval]];

  <|"Data"->KeyTake[data,{"Assumptions","SupportFactors","Frame","Dimension","Positions",
    "Character","CharacterArgument","Coordinates"}],"Coordinates"->coordinates,"EulerAdmission"->eval|>
];

nullEikonalLoopEvaluateAdmitted[admission_Association] := Module[
  {data=admission["Data"],coordinates=admission["Coordinates"],eval,expr,remaining},
  eval=nullEulerEvaluateAdmitted[admission["EulerAdmission"]];If[FailureQ[eval],Return[eval]];
  expr=eval["Expression"];
  If[
    !FreeQ[
      expr,
      Alternatives@@Join[
        coordinates,
        {_neQuad,_nePlus,_neMinus}
      ]
    ],
    Return[nullEulerFailure["NullEulerVirtualCoordinatesRemain"]]
  ];

  remaining=DeleteCases[
    data["Coordinates"],
    Alternatives@@coordinates
  ];

  IntegralReductionValue[
    Join[KeyDrop[data,{"Coordinates"}],
      <|"Expression"->expr data["Character"],"Kernel"->expr,
        "CutCount"->1,"LoopCount"->0,"Coordinates"->remaining|>],
    <|"BranchConventions"->{eval["StaticZeroBoundaryConvention"],
      "Null-transfer virtual integral uses signed Schwinger boundary values with the causal phases retained explicitly, then meromorphic continuation in the dimension."}|>]

];

evaluateAdmittedNullEikonalLoop[NullEikonalLoopSourceIR[admission_Association]] := Module[{evaluated},
  evaluated=nullEikonalLoopEvaluateAdmitted[admission];If[FailureQ[evaluated],Return[evaluated]];
  (* Loop integration preserves the cut geometry and assumptions. Its new
     kernel and analytic continuation replace only the dependent fields. *)
  IntegralReductionRemainder[CutLaplaceContextIR[Append[admission["CutContext"],"Data"->evaluated[[1]]]],
    evaluated[[2]]]
];

nullEikonalLoopPrepare[CutLaplaceContextIR[context_Association],_Association] := Module[
  {admission},
  admission=Replace[nullEikonalLoopAdmission[context["Data"]],Failure[tag:(
    "UnconstrainedVirtualKernelAndIndependentCutCharacterRequired"|
    "MasslessNullTransferQuadraticRequired"|"MonomialNullEulerDenominatorRequired"|
    "NullMinusAffineFamilyRequired"|"NullPlusAffineFamilyRequired"|
    "PolynomialNullEulerNumeratorRequired"|"SingleParallelPolePerPartialFractionRequired"|
    "TwoNullTransferEndpointsRequired"|"UniformQuadraticCausalSideRequired"|
    "UnsupportedNullEulerDenominator"|"LinearNullPartialFractionPoleRequired"),details_Association] :>
      IntegralReductionNotApplicable[tag,details]];
  If[FailureQ[admission] || MatchQ[admission,_IntegralReductionNotApplicable],Return[admission]];
  NullEikonalLoopSourceIR[Append[admission,"CutContext"->KeyTake[context,
    {"DistanceParameter","SquaredDistance","Assumptions","Dimension","DimensionSymbol","Frame"}]]]
];
