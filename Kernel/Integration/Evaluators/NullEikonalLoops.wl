(* Source-aware use of the null-transfer Euler integral. The result is a
   still-to-be-integrated cut kernel, never a final soft function. *)

ClearAll[
  IntegrateNullEikonalLoop,
  ValidateLoopIntegratedCutKernelIR
];

IntegrateNullEikonalLoop[
  source:LightConeScalarKernelIR[id_,data_Association]
] := Module[
  {
    valid,frame,normalization,coordinates,projections,eval,expr,remaining,
    canonicalKernel,forwardRule,inverseRule,residual
  },
  valid=ValidateLightConeScalarKernelIR[source];
  If[FailureQ[valid],Return[valid]];

  If[data["LoopCount"]=!=1 || data["CutCount"]=!=1,
    Return[nullEulerFailure["OneFullLoopAndOneMasslessCutRequired"]]
  ];

  frame=phaseSpaceLightConeBasisData[data["Frame"]];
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
      data["SourceTask"][[2,"Integration","SupportFactors"]]=!={},
    Return[
      nullEulerFailure[
        "UnconstrainedVirtualKernelAndIndependentCutCharacterRequired"
      ]
    ]
  ];

  eval=nullEulerEvaluate[
    canonicalKernel,
    coordinates,
    projections,
    data["Dimension"]
  ];
  If[FailureQ[eval],Return[eval]];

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

  LoopIntegratedCutKernelIR[
    id,
    <|
      "SourceScalarKernel"->source,
      "Expression"->expr data["Character"],
      "Kernel"->expr,
      "Character"->data["Character"],
      "CharacterArgument"->data["CharacterArgument"],
      "CutCount"->1,
      "LoopCount"->0,
      "Dimension"->data["Dimension"],
      "Positions"->data["Positions"],
      "Coordinates"->remaining,
      "VirtualEvaluation"->eval,
      "NullFrameConversion"-><|
        "SourceNormalization"->normalization,
        "DirectionMap"->
          "n unchanged; nbarCanonical=2 nbar/SourceNormalization",
        "KernelMap"->forwardRule,
        "InverseKernelMap"->inverseRule,
        "ReconstructionResidual"->residual,
        "LorentzMeasureJacobian"->1
      |>,
      "Normalization"->
        "The complete source density includes (2 Pi)^(-D) for the virtual loop; the Euler theorem integrates d^D l, so that normalization is neither dropped nor duplicated."
    |>
  ]
];

IntegrateNullEikonalLoop[___] :=
  nullEulerFailure["CurrentLightConeScalarKernelRequired"];

ValidateLoopIntegratedCutKernelIR[
  object:LoopIntegratedCutKernelIR[id_,data_Association]
] := Module[
  {required,source,validated,conversion,evaluation},
  required={
    "SourceScalarKernel","Expression","Kernel","Character",
    "CharacterArgument","CutCount","LoopCount","Dimension","Positions",
    "Coordinates","VirtualEvaluation","NullFrameConversion",
    "Normalization"
  };

  If[
    !ContainsAll[Keys[data],required],
    Return[
      nullEulerFailure[
        "IncompleteLoopIntegratedCutKernelIR",
        <|"MissingKeys"->Complement[required,Keys[data]]|>
      ],
      Module
    ]
  ];

  source=data["SourceScalarKernel"];
  If[!MatchQ[source,_LightConeScalarKernelIR],
    Return[nullEulerFailure["SourceScalarKernelRequired"],Module]
  ];
  validated=ValidateLightConeScalarKernelIR[source];
  If[FailureQ[validated],Return[validated,Module]];

  conversion=data["NullFrameConversion"];
  evaluation=data["VirtualEvaluation"];

  If[
    !SameQ[id,source[[1]]] ||
      source[[2,"CutCount"]]=!=1 ||
      source[[2,"LoopCount"]]=!=1 ||
      data["CutCount"]=!=1 ||
      data["LoopCount"]=!=0 ||
      !SameQ[data["Character"],source[[2,"Character"]]] ||
      !SameQ[
        data["CharacterArgument"],
        source[[2,"CharacterArgument"]]
      ] ||
      !SameQ[data["Dimension"],source[[2,"Dimension"]]] ||
      !SameQ[data["Positions"],source[[2,"Positions"]]] ||
      !ListQ[data["Coordinates"]] ||
      !AssociationQ[conversion] ||
      Lookup[
        conversion,
        "ReconstructionResidual",
        Missing["NotSpecified"]
      ]=!=0 ||
      Lookup[
        conversion,
        "LorentzMeasureJacobian",
        Missing["NotSpecified"]
      ]=!=1 ||
      !AssociationQ[evaluation] ||
      !KeyExistsQ[evaluation,"Expression"] ||
      !SameQ[data["Kernel"],evaluation["Expression"]] ||
      !SameQ[
        data["Expression"],
        data["Kernel"] data["Character"]
      ] ||
      !FreeQ[
        {
          data["Expression"],data["Kernel"],evaluation,
          conversion
        },
        _Failure|$Failed|$Aborted
      ],
    Return[
      nullEulerFailure[
        "InvalidLoopIntegratedCutKernelIRStructure"
      ],
      Module
    ]
  ];

  object
];

ValidateLoopIntegratedCutKernelIR[_] :=
  nullEulerFailure["InvalidLoopIntegratedCutKernelIR"];
