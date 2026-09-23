(* Exact source-integral-to-family construction. Source integrals and algebraic scratch data are consumed here; the result retains only reduction inputs and
   the coefficients needed to reconstruct the source integral. *)

ClearAll[
  ibpProjectionIneligible,
  ibpFamilyProjection,
  BuildIBPFamilyProjection
];

ibpProjectionIneligible[tag_String, data_Association : <||>] :=
  loopScalarFailure[tag, data];

(* The mathematical input of a source integral (as consumed by integral
   reduction modules) determines the projection; the task boundary converts
   once. *)
BuildIBPFamilyProjection[task_IntegralTaskIR] := With[
  {validation = ValidateIntegralTaskIR[task]},
  If[FailureQ[validation], validation,
    ibpFamilyProjection[integralTaskMathematicalInput[task, bareEvaluationSourceBinding[task]]]]];

ibpFamilyProjection[input_Association] := Module[
  {
    sourceID, context, loops, externalFactor, loopIntegrand, loopSymbols,
    externalData, externalRecords, scalarRules, uVariables, denominatorRecords,
    decompositionData, rawSubfamilies,
    subfamilies, families, dimension, parameters, excludedSymbols,
    parameterDimensions, dimensionSymbols, kinematicParameters,
    kinematicDimensions,
    problems, problemValidations, projection, projectionValidation,
    branchConditions, externalMomenta, integralCombination, familyPolynomials,
    cutBases, cutMomenta
  },
  sourceID = input["SourceBinding"]["ID"];
  context = If[
    AnyTrue[input["Integration"]["Variables"],
      Lookup[#, "Role", None] === "CutIntegration" &],
    loopScalarFullDimensionalFamilyContext[input],
    loopScalarFullVirtualFamilyContext[input]
  ];
  If[FailureQ[context], Return[context, Module]];
  loops = context["Loops"];
  cutBases = Lookup[context, "CutBases", {}];
  cutMomenta = Lookup[context, "CutMomenta", {}];
  externalFactor = context["ExternalFactor"];
  loopIntegrand = context["LoopIntegrand"];
  loopSymbols = Array[
    Unique["EFTrix`Private`ibpl$"] &,
    Length[loops]
  ];
  externalData = loopScalarExternalData[input, loops, loopIntegrand];
  If[FailureQ[externalData], Return[externalData, Module]];
  externalRecords = externalData["Records"];
  scalarRules = loopScalarExternalScalarRules[externalRecords];
  If[FailureQ[scalarRules], Return[scalarRules, Module]];
  uVariables = Array[
    Unique["EFTrix`Private`ibpu$"] &,
    loopScalarScalarCoordinateCount[loops, externalRecords]
  ];
  denominatorRecords = loopScalarDenominatorRecords[
    loopIntegrand, loops, loopSymbols, externalRecords, uVariables, input,
    cutBases
  ];
  If[FailureQ[denominatorRecords], Return[denominatorRecords, Module]];
  decompositionData = ibpFamilyRelatedDenominatorDecomposition[
    loopIntegrand,
    loops,
    loopSymbols,
    externalRecords,
    uVariables,
    denominatorRecords,
    scalarRules
  ];
  If[FailureQ[decompositionData], Return[decompositionData, Module]];
  rawSubfamilies = decompositionData["Subfamilies"];
  (* The decomposition checks the zero-kernel boundary before returning an empty list. *)
  If[! ListQ[rawSubfamilies],
    Return[ibpProjectionIneligible[
      "IBPProjectionNonemptySubfamilyDecompositionRequired"
    ], Module]
  ];
  (* Integral labels distinguish subfamilies within this projection. Reduction
     results are bound to the complete problem definition and target set. *)
  subfamilies = MapIndexed[
    Function[{subfamily, index},
      Module[{family, integralData},
        family = "eftrix_ibp_" <> ToString[First[index]];
        integralData = ibpFamilyIntegralCombinationFromScalarU[
          subfamily["ScalarUExpression"],
          uVariables,
          subfamily["FamilyData"],
          family
        ];
        If[
          FailureQ[integralData],
          integralData,
          Join[subfamily, <|
            "Family" -> family,
            "IntegralData" -> integralData
          |>]
        ]
      ]
    ],
    rawSubfamilies
  ];
  If[AnyTrue[subfamilies, FailureQ],
    Return[SelectFirst[subfamilies, FailureQ], Module]
  ];
  (* A subfamily whose integrals all vanish on the cut contributes zero. *)
  subfamilies = Select[subfamilies, #["IntegralData"]["Targets"] =!= {} &];
  families = (#["Family"] &) /@ subfamilies;
  integralCombination = Total[
    (#["IntegralData"]["Combination"] &) /@ subfamilies
  ];
  dimension = coefficientDomainToOrdinary[input["Integration"]["Dimension"]];
  If[MissingQ[dimension],
    Return[ibpProjectionIneligible[
      "IBPProjectionDimensionUnsupported",
      <|"Dimension" -> HoldForm[input["Integration"]["Dimension"]]|>
    ], Module]
  ];
  externalMomenta = loopScalarExternalBackendMomenta[externalRecords];
  excludedSymbols = Join[loopSymbols, externalMomenta];
  familyPolynomials = Flatten[
    (#["FamilyData"]["ProblemPolynomials"] &) /@ subfamilies,
    1
  ];
  parameters = With[{used = {dimension, familyPolynomials, Last /@ scalarRules}},
    Sort@DeleteDuplicates@Join[
      loopScalarUserSymbols[used, excludedSymbols],
      Select[loopScalarDeclaredSymbols[input], ! FreeQ[used, #] &]]];
  parameterDimensions = loopScalarParameterDimensions[parameters, input];
  If[FailureQ[parameterDimensions], Return[parameterDimensions, Module]];
  dimensionSymbols = Select[parameters, ! FreeQ[dimension, #] &];
  kinematicParameters = Select[parameters, ! MemberQ[dimensionSymbols, #] &];
  kinematicDimensions = KeyTake[parameterDimensions, kinematicParameters];
  branchConditions = DeleteDuplicates@Join[
    externalData["BranchConditions"],
    Flatten[Lookup[denominatorRecords, "BranchConditions"], 1],
    decompositionData["BranchConditions"],
    Flatten[
      (#["IntegralData"]["BranchConditions"] &) /@ subfamilies,
      1
    ]
  ];
  problems = MapIndexed[
    Function[{subfamily, index},
      Module[{familyData, integralData, topSector, cut, active,
        cutEnergyMomenta, base, position, loopPosition},
        familyData = subfamily["FamilyData"];
        integralData = subfamily["IntegralData"];
        topSector = familyData["TopSector"];
        cut = familyData["Cut"];
        active = subfamily["ActiveDenominatorIndices"];
        cutEnergyMomenta = ConstantArray[0, Length[cut]];
        Do[
          If[cut[[i]] === 1,
            If[i > Length[active],
              Return[ibpProjectionIneligible[
                "IBPProjectionCutAuxiliaryLine",
                <|"Family" -> subfamily["Family"], "Index" -> i|>
              ], Module]
            ];
            base = denominatorRecords[[active[[i]], "SourceBase"]];
            position = FirstPosition[cutBases, base, Missing["NotFound"]];
            If[MissingQ[position],
              Return[ibpProjectionIneligible[
                "IBPProjectionCutSourceMismatch",
                <|"Family" -> subfamily["Family"], "Index" -> i|>
              ], Module]
            ];
            loopPosition = FirstPosition[
              loops, cutMomenta[[First[position]]], Missing["NotFound"]
            ];
            If[MissingQ[loopPosition],
              Return[ibpProjectionIneligible[
                "IBPProjectionCutMomentumMismatch",
                <|"Family" -> subfamily["Family"], "Index" -> i|>
              ], Module]
            ];
            cutEnergyMomenta[[i]] = loopSymbols[[First[loopPosition]]]
          ],
          {i, Length[cut]}
        ];
        IBPReductionProblemIR[
          {sourceID, "IBPFamilyProjection", First[index]},
          Join[<|
            "Family" -> subfamily["Family"],
            "Dimension" -> dimension,
            "Propagators" -> familyData["ProblemPolynomials"],
            "LoopMomenta" -> loopSymbols,
            "ExternalMomenta" -> externalMomenta,
            "MomentumConservation" -> {},
            "ScalarProducts" -> scalarRules,
            "TopSector" -> topSector,
            "NumericRules" -> {},
            "Cut" -> cut,
            "Prescription" -> familyData["Prescription"],
            "Targets" -> integralData["Targets"],
            "PreferredIntegrals" -> {},
            "Parameters" -> parameters,
            "BranchConditions" -> branchConditions,
            "KinematicInvariantDimensions" -> kinematicDimensions
          |>, If[cutMomenta === {}, <||>,
            <|"CutEnergyMomenta" -> cutEnergyMomenta|>]]
        ]
      ]
    ],
    subfamilies
  ];
  If[AnyTrue[problems, FailureQ],
    Return[SelectFirst[problems, FailureQ], Module]
  ];
  problemValidations = ValidateIBPReductionProblemIR /@ problems;
  If[AnyTrue[problemValidations, FailureQ],
    Return[SelectFirst[problemValidations, FailureQ], Module]
  ];
  projection = IBPFamilyProjectionIR[
    {sourceID, "IBPFamilyProjection"},
    <|
      "Problems" -> problems,
      "ExternalFactor" -> externalFactor,
      "IntegralCombination" -> integralCombination,
      "FamilyMeasure" -> "MinkowskiDMeasure",
      "BoundaryValueWeights" -> decompositionData["BoundaryValueWeights"]
    |>
  ];
  projectionValidation = ValidateIBPFamilyProjectionIR[projection];
  If[FailureQ[projectionValidation], projectionValidation, projection]
];

BuildIBPFamilyProjection[task_] := loopScalarFailure[
  "InvalidIBPFamilyProjectionInput",
  <|"Task" -> HoldForm[task]|>
];

integralPipelineContract[BuildIBPFamilyProjection] = {{IntegralTaskIR},IBPFamilyProjectionIR,0};
