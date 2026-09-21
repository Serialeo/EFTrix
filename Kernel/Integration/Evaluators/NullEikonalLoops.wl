(* Source-aware use of the null-transfer Euler integral. The result is a
   still-to-be-integrated cut kernel, never a final soft function. *)

ClearAll[
  nullEikonalLoopAdmission, nullEikonalLoopEvaluateAdmitted, IntegrateNullEikonalLoop,
  ValidateLoopIntegratedCutKernelIR
];

nullEikonalLoopAdmission[
  source:LightConeScalarKernelIR[id_,data_Association]
] := Module[
  {
    valid,frame,normalization,coordinates,projections,eval,expr,remaining,
    canonicalKernel,forwardRule,inverseRule,residual,analyticContext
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

  <|"SourceID"->id,"Data"->data,"Coordinates"->coordinates,"EulerAdmission"->eval|>
];

nullEikonalLoopEvaluateAdmitted[admission_Association] := Module[
  {id=admission["SourceID"],data=admission["Data"],coordinates=admission["Coordinates"],
   eval,expr,remaining,analyticContext},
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

  analyticContext=bareMergeAnalyticContexts[{data["AnalyticContext"],
    bareAnalyticContext[{},{},{},{eval["StaticZeroBoundaryConvention"],
      "Null-transfer virtual integral uses signed Schwinger boundary values with the causal phases retained explicitly, then meromorphic continuation in the dimension."},{}]}];
  If[FailureQ[analyticContext],Return[analyticContext]];

  LoopIntegratedCutKernelIR[
    id,
    Join[KeyTake[data,{"SourceBinding","CalculationTarget","Assumptions","AnalyticContext",
      "SupportFactors","ParameterDomain","Frame","Dimension","Positions","Character","CharacterArgument"}],
      <|"AnalyticContext"->analyticContext,"Expression"->expr data["Character"],"Kernel"->expr,
        "CutCount"->1,"LoopCount"->0,"Coordinates"->remaining|>]

  ]
];

IntegrateNullEikonalLoop[source_LightConeScalarKernelIR] := Module[{admission},
  admission=nullEikonalLoopAdmission[source];
  If[FailureQ[admission],admission,nullEikonalLoopEvaluateAdmitted[admission]]
];
IntegrateNullEikonalLoop[___] :=
  nullEulerFailure["CurrentLightConeScalarKernelRequired"];

ValidateLoopIntegratedCutKernelIR[object:LoopIntegratedCutKernelIR[id_,data_Association]] :=
  If[lightConeScalarStructureQ[data] && id===data["SourceBinding"]["ID"] &&
      data["CutCount"]===1 && data["LoopCount"]===0 &&
      data["Expression"]===data["Kernel"] data["Character"],
    object,nullEulerFailure["InvalidLoopIntegratedCutKernelIRStructure"]];
ValidateLoopIntegratedCutKernelIR[_] := nullEulerFailure["InvalidLoopIntegratedCutKernelIR"];
