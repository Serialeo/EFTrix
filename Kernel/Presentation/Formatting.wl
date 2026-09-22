(* User-facing formatting for public EFTrix result objects.
   Formatting is deliberately read-only: it inspects only small, already
   materialized fields and never validates, computes, traverses a rule database,
   runs a backend, or writes files. InputForm and FullForm remain untouched. *)

ClearAll[
  eftrixPresentationValueQ,
  eftrixPresentationField,
  eftrixPresentationSummaryBoxes,
  eftrixPresentationOutputBoxes,
  eftrixPresentationOutputString,
  eftrixPresentationLoopOrder,
  eftrixPresentationLeadingPower,
  eftrixPresentationRequestName,
  eftrixPresentationPrescriptionID,
  eftrixPresentationExpressionState,
  eftrixPresentationOnShellStage,
  eftrixPresentationOnShellState
];

eftrixPresentationValueQ[value_] :=
  ! MissingQ[value] && value =!= None && value =!= $Failed && ! FailureQ[value];

eftrixPresentationField[label_String, value_] := If[
  eftrixPresentationValueQ[value],
  {label, value},
  Nothing
];

eftrixPresentationSummaryBoxes[
  head_Symbol,
  object_,
  primary_List,
  details_List,
  form_
] := If[
  $FrontEnd === Null,
  InterpretationBox[eftrixPresentationOutputBoxes[head, primary], object],
  BoxForm`ArrangeSummaryBox[
    head,
    object,
    None,
    Map[
      BoxForm`SummaryItem[{#[[1]] <> ": ", #[[2]]}] &,
      primary
    ],
    Map[
      BoxForm`SummaryItem[{#[[1]] <> ": ", #[[2]]}] &,
      details
    ],
    form,
    "Interpretable" -> True
  ]
];

eftrixPresentationOutputBoxes[head_Symbol, fields_List] := Module[
  {parts},
  parts = Map[
    RowBox[{
      #[[1]],
      "=",
      MakeBoxes[#[[2]], StandardForm]
    }] &,
    fields
  ];
  RowBox[{
    SymbolName[Unevaluated[head]],
    "[",
    RowBox[Riffle[parts, ", "]],
    "]"
  }]
];

eftrixPresentationOutputString[head_Symbol, fields_List] := StringJoin[
  SymbolName[Unevaluated[head]],
  "[",
  StringRiffle[
    Map[
      #[[1]] <> "=" <> ToString[#[[2]], InputForm] &,
      fields
    ],
    ", "
  ],
  "]"
];

eftrixPresentationLoopOrder[
  EFTrix`ResolvedCalculationSpecification[_, data_Association]
] := Lookup[data, "LoopOrder", Missing["NotAvailable"]];

eftrixPresentationLoopOrder[
  EFTrix`CompiledMatrixElementProblem[_, data_Association]
] := Replace[
  Lookup[data, "CalculationSpecification", Missing["NotAvailable"]],
  specification_EFTrix`ResolvedCalculationSpecification :>
    eftrixPresentationLoopOrder[specification]
];

eftrixPresentationLoopOrder[_] := Missing["NotAvailable"];

eftrixPresentationLeadingPower[
  EFTrix`ResolvedCalculationSpecification[_, data_Association]
] := Replace[
  Lookup[data, "PowerCounting", Missing["NotAvailable"]],
  EFTrix`ResolvedPowerCounting[_, powerData_Association] :>
    Lookup[powerData, "LeadingPower", Missing["NotAvailable"]]
];

eftrixPresentationLeadingPower[
  EFTrix`CompiledMatrixElementProblem[_, data_Association]
] := Replace[
  Lookup[data, "CalculationSpecification", Missing["NotAvailable"]],
  specification_EFTrix`ResolvedCalculationSpecification :>
    eftrixPresentationLeadingPower[specification]
];

eftrixPresentationLeadingPower[
  EFTrix`BareIntegrandIR[_, data_Association]
] := Lookup[data, "EFTPower", Missing["NotAvailable"]];

eftrixPresentationLeadingPower[_] := Missing["NotAvailable"];

eftrixPresentationRequestName[data_Association] := Replace[
  Lookup[data, "RequestID", Missing["NotAvailable"]],
  value_ /; StringQ[value] :> value
];

eftrixPresentationPrescriptionID[data_Association] := Replace[
  Lookup[data, "RapidityRegulatorContext", Missing["NotAvailable"]],
  context_Association :>
    Lookup[context, "PrescriptionID", Missing["NotAvailable"]]
];

eftrixPresentationExpressionState[_Missing] := "incomplete: expression unavailable";
eftrixPresentationExpressionState[_Failure | $Failed | $Aborted] :=
  "failed: expression evaluation did not complete";
eftrixPresentationExpressionState[EFTrix`IRScalar[0]] := "zero";
eftrixPresentationExpressionState[_] := "symbolic expression available";

eftrixPresentationOnShellStage[data_Association] := If[
  KeyExistsQ[data, "RegionExpansion"],
  "region-expanded on-shell phase space",
  "on-shell phase space"
];

eftrixPresentationOnShellState[data_Association] := Module[
  {constraintData, constraintStatus},
  constraintData = Lookup[data, "ConstraintReduction", <||>];
  constraintStatus = If[
    AssociationQ[constraintData],
    Lookup[constraintData, "Status", Missing["NotAvailable"]],
    Missing["NotAvailable"]
  ];
  Which[
    constraintStatus === "Unreduced",
      "incomplete: unresolved phase-space constraints",
    True,
      eftrixPresentationExpressionState[
        Lookup[data, "Expression", Missing["NotAvailable"]]
      ]
  ]
];

EFTrix`CalculationRequest /: MakeBoxes[
  object : EFTrix`CalculationRequest[id_, data_Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  EFTrix`CalculationRequest,
  object,
  {
    eftrixPresentationField["Name", If[StringQ[id], id, Missing["NotAvailable"]]],
    eftrixPresentationField["Loop order", Lookup[data, "LoopOrder", Missing["NotAvailable"]]],
    eftrixPresentationField["Target stage", Lookup[data, "TargetStage", Missing["NotAvailable"]]],
    {"Stage", "calculation request"}
  },
  {{"Details", "Use InputForm or FullForm for the complete request."}},
  StandardForm
];

EFTrix`CalculationRequest /: Format[
  object : EFTrix`CalculationRequest[id_, data_Association],
  OutputForm
] := eftrixPresentationOutputString[
  EFTrix`CalculationRequest,
  {
    eftrixPresentationField["Name", If[StringQ[id], id, Missing["NotAvailable"]]],
    eftrixPresentationField["LoopOrder", Lookup[data, "LoopOrder", Missing["NotAvailable"]]],
    eftrixPresentationField["TargetStage", Lookup[data, "TargetStage", Missing["NotAvailable"]]],
    {"Stage", "request"}
  }
];

EFTrix`ResolvedCalculationSpecification /: MakeBoxes[
  object : EFTrix`ResolvedCalculationSpecification[_, data_Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  EFTrix`ResolvedCalculationSpecification,
  object,
  {
    eftrixPresentationField["Name", eftrixPresentationRequestName[data]],
    eftrixPresentationField["Loop order", eftrixPresentationLoopOrder[object]],
    eftrixPresentationField["Target stage", Lookup[data, "TargetStage", Missing["NotAvailable"]]],
    eftrixPresentationField["Leading power", eftrixPresentationLeadingPower[object]],
    {"Stage", "resolved calculation request"}
  },
  {
    eftrixPresentationField["Model", Lookup[data, "ModelID", Missing["NotAvailable"]]],
    {"Details", "Internal perturbative bookkeeping is available in InputForm."}
  },
  StandardForm
];

EFTrix`ResolvedCalculationSpecification /: Format[
  object : EFTrix`ResolvedCalculationSpecification[_, data_Association],
  OutputForm
] := eftrixPresentationOutputString[
  EFTrix`ResolvedCalculationSpecification,
  {
    eftrixPresentationField["Name", eftrixPresentationRequestName[data]],
    eftrixPresentationField["LoopOrder", eftrixPresentationLoopOrder[object]],
    eftrixPresentationField["LeadingPower", eftrixPresentationLeadingPower[object]],
    {"Stage", "resolved"}
  }
];

EFTrix`RuleDatabase /: MakeBoxes[
  object : EFTrix`RuleDatabase[modelID_, _Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  EFTrix`RuleDatabase,
  object,
  {
    eftrixPresentationField["Model", If[StringQ[modelID], modelID, Missing["NotAvailable"]]],
    {"Stage", "compiled rule database"}
  },
  {{"Details", "Use InputForm or the rule accessors to inspect compiled rules."}},
  StandardForm
];

EFTrix`RuleDatabase /: Format[
  object : EFTrix`RuleDatabase[modelID_, _Association],
  OutputForm
] := eftrixPresentationOutputString[
  EFTrix`RuleDatabase,
  {
    eftrixPresentationField["Model", If[StringQ[modelID], modelID, Missing["NotAvailable"]]],
    {"Stage", "compiled-rules"}
  }
];

EFTrix`SourceVertexCatalog /: MakeBoxes[
  object : EFTrix`SourceVertexCatalog[_, _Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  EFTrix`SourceVertexCatalog,
  object,
  {{"Stage", "compiled source-vertex catalog"}},
  {{"Details", "Use InputForm for the complete source-vertex definitions."}},
  StandardForm
];

EFTrix`SourceVertexCatalog /: Format[
  object : EFTrix`SourceVertexCatalog[_, _Association],
  OutputForm
] := eftrixPresentationOutputString[
  EFTrix`SourceVertexCatalog,
  {{"Stage", "source-vertex-catalog"}}
];

EFTrix`CompiledMatrixElementProblem /: MakeBoxes[
  object : EFTrix`CompiledMatrixElementProblem[_, data_Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  EFTrix`CompiledMatrixElementProblem,
  object,
  {
    eftrixPresentationField["Loop order", eftrixPresentationLoopOrder[object]],
    eftrixPresentationField["Leading power", eftrixPresentationLeadingPower[object]],
    {"Stage", "compiled calculation definition"},
    {"Physical result", "not yet evaluated"}
  },
  {
    eftrixPresentationField["Rapidity prescription", eftrixPresentationPrescriptionID[data]],
    {"Details", "Use InputForm for the model, rules, source catalog, and internal identifiers."}
  },
  StandardForm
];

EFTrix`CompiledMatrixElementProblem /: Format[
  object : EFTrix`CompiledMatrixElementProblem[_, _Association],
  OutputForm
] := eftrixPresentationOutputString[
  EFTrix`CompiledMatrixElementProblem,
  {
    eftrixPresentationField["LoopOrder", eftrixPresentationLoopOrder[object]],
    eftrixPresentationField["LeadingPower", eftrixPresentationLeadingPower[object]],
    {"Stage", "compiled-definition"},
    {"PhysicalResult", "not-evaluated"}
  }
];

EFTrix`MeasurementOperator /: MakeBoxes[
  object : EFTrix`MeasurementOperator[id_, data_Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  EFTrix`MeasurementOperator,
  object,
  {
    eftrixPresentationField["Name", If[StringQ[id], id, Missing["NotAvailable"]]],
    {"Stage", "measurement definition"}
  },
  {
    eftrixPresentationField[
      "Lorentz spin",
      Lookup[Lookup[data, "Parameters", <||>], "LorentzSpin", Missing["NotAvailable"]]
    ],
    {"Details", "Use InputForm for the complete measurement expression."}
  },
  StandardForm
];

EFTrix`MeasurementOperator /: Format[
  object : EFTrix`MeasurementOperator[id_, _Association],
  OutputForm
] := eftrixPresentationOutputString[
  EFTrix`MeasurementOperator,
  {
    eftrixPresentationField["Name", If[StringQ[id], id, Missing["NotAvailable"]]],
    {"Stage", "measurement-definition"}
  }
];

EFTrix`CompiledMeasurementIR /: MakeBoxes[
  object : EFTrix`CompiledMeasurementIR[id_, _Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  EFTrix`CompiledMeasurementIR,
  object,
  {
    eftrixPresentationField["Name", If[StringQ[id], id, Missing["NotAvailable"]]],
    {"Stage", "compiled measurement"}
  },
  {{"Details", "Use InputForm for the materialized measurement expression."}},
  StandardForm
];

EFTrix`CompiledMeasurementIR /: Format[
  object : EFTrix`CompiledMeasurementIR[id_, _Association],
  OutputForm
] := eftrixPresentationOutputString[
  EFTrix`CompiledMeasurementIR,
  {
    eftrixPresentationField["Name", If[StringQ[id], id, Missing["NotAvailable"]]],
    {"Stage", "compiled-measurement"}
  }
];

EFTrix`QGRAF36Job /: MakeBoxes[
  object : EFTrix`QGRAF36Job[_, _Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  EFTrix`QGRAF36Job,
  object,
  {
    {"Stage", "QGRAF job prepared"},
    {"Backend result", "not yet generated"}
  },
  {{"Details", "Use InputForm for backend paths and generated input text."}},
  StandardForm
];

EFTrix`QGRAF36Job /: Format[
  object : EFTrix`QGRAF36Job[_, _Association],
  OutputForm
] := eftrixPresentationOutputString[
  EFTrix`QGRAF36Job,
  {{"Stage", "qgraf-job-prepared"}}
];

EFTrix`QGRAFDiagramRecord /: MakeBoxes[
  object : EFTrix`QGRAFDiagramRecord[_, data_Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  EFTrix`QGRAFDiagramRecord,
  object,
  {
    eftrixPresentationField["Diagram", Lookup[data, "DiagramNumber", Missing["NotAvailable"]]],
    {"Stage", "QGRAF diagram"}
  },
  {{"Details", "Use InputForm for rays, propagators, and raw backend records."}},
  StandardForm
];

EFTrix`QGRAFDiagramRecord /: Format[
  object : EFTrix`QGRAFDiagramRecord[_, data_Association],
  OutputForm
] := eftrixPresentationOutputString[
  EFTrix`QGRAFDiagramRecord,
  {
    eftrixPresentationField["Diagram", Lookup[data, "DiagramNumber", Missing["NotAvailable"]]],
    {"Stage", "qgraf-diagram"}
  }
];

EFTrix`ForwardGraphIR /: MakeBoxes[
  object : EFTrix`ForwardGraphIR[_, data_Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  EFTrix`ForwardGraphIR,
  object,
  {
    eftrixPresentationField["Loop order", Lookup[data, "LoopOrder", Missing["NotAvailable"]]],
    {"Stage", "forward graph"}
  },
  {{"Details", "Use InputForm for graph vertices, edges, and provenance."}},
  StandardForm
];

EFTrix`ForwardGraphIR /: Format[
  object : EFTrix`ForwardGraphIR[_, data_Association],
  OutputForm
] := eftrixPresentationOutputString[
  EFTrix`ForwardGraphIR,
  {
    eftrixPresentationField["LoopOrder", Lookup[data, "LoopOrder", Missing["NotAvailable"]]],
    {"Stage", "forward-graph"}
  }
];

EFTrix`CutGraphIR /: MakeBoxes[
  object : EFTrix`CutGraphIR[_, _Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  EFTrix`CutGraphIR,
  object,
  {{"Stage", "physical cut graph"}},
  {{"Details", "Use InputForm for cut assignments, particles, and canonical data."}},
  StandardForm
];

EFTrix`CutGraphIR /: Format[
  object : EFTrix`CutGraphIR[_, _Association],
  OutputForm
] := eftrixPresentationOutputString[
  EFTrix`CutGraphIR,
  {{"Stage", "physical-cut-graph"}}
];

EFTrix`MomentumRoutingIR /: MakeBoxes[
  object : EFTrix`MomentumRoutingIR[_, _Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  EFTrix`MomentumRoutingIR,
  object,
  {{"Stage", "momentum routing"}},
  {{"Details", "Use InputForm for momentum bases and routing maps."}},
  StandardForm
];

EFTrix`MomentumRoutingIR /: Format[
  object : EFTrix`MomentumRoutingIR[_, _Association],
  OutputForm
] := eftrixPresentationOutputString[
  EFTrix`MomentumRoutingIR,
  {{"Stage", "momentum-routing"}}
];

EFTrix`CompiledCutStateKinematicsIR /: MakeBoxes[
  object : EFTrix`CompiledCutStateKinematicsIR[_Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  EFTrix`CompiledCutStateKinematicsIR,
  object,
  {{"Stage", "compiled cut-state kinematics"}},
  {{"Details", "Use InputForm for constraints and their materialized factors."}},
  StandardForm
];

EFTrix`CompiledCutStateKinematicsIR /: Format[
  object : EFTrix`CompiledCutStateKinematicsIR[_Association],
  OutputForm
] := eftrixPresentationOutputString[
  EFTrix`CompiledCutStateKinematicsIR,
  {{"Stage", "compiled-cut-kinematics"}}
];

EFTrix`BareIntegrandIR /: MakeBoxes[
  object : EFTrix`BareIntegrandIR[_, data_Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  EFTrix`BareIntegrandIR,
  object,
  {
    {"Stage", "bare momentum-space integrand"},
    eftrixPresentationField["Leading power", eftrixPresentationLeadingPower[object]],
    eftrixPresentationField[
      "Result",
      eftrixPresentationExpressionState[
        Lookup[data, "Expression", Missing["NotAvailable"]]
      ]
    ],
    {"Physical result", "not integrated"}
  },
  {
    eftrixPresentationField["Measurement", Lookup[data, "MeasurementID", Missing["NotAvailable"]]],
    {"Details", "Use InputForm for the full expression, declared cut measure, bases, and provenance."}
  },
  StandardForm
];

EFTrix`BareIntegrandIR /: Format[
  object : EFTrix`BareIntegrandIR[_, data_Association],
  OutputForm
] := eftrixPresentationOutputString[
  EFTrix`BareIntegrandIR,
  {
    {"Stage", "bare-integrand"},
    eftrixPresentationField["LeadingPower", eftrixPresentationLeadingPower[object]],
    eftrixPresentationField[
      "Result",
      eftrixPresentationExpressionState[
        Lookup[data, "Expression", Missing["NotAvailable"]]
      ]
    ],
    {"PhysicalResult", "not-integrated"}
  }
];

EFTrix`CutPhaseSpaceIntegrandIR /: MakeBoxes[
  object : EFTrix`CutPhaseSpaceIntegrandIR[_, data_Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  EFTrix`CutPhaseSpaceIntegrandIR,
  object,
  {
    {"Stage", "materialized cut phase-space integrand"},
    eftrixPresentationField[
      "Result",
      eftrixPresentationExpressionState[
        Lookup[data, "Expression", Missing["NotAvailable"]]
      ]
    ],
    {"Physical result", "not integrated"}
  },
  {
    eftrixPresentationField[
      "Rapidity prescription",
      Replace[
        Lookup[data, "RapidityRegulatorPrescription", Missing["NotAvailable"]],
        {
          None -> "none",
          EFTrix`RapidityRegulatorPrescription[prescriptionID_, _Association] :>
            prescriptionID
        }
      ]
    ],
    {"Details", "Use InputForm for the materialized expression, cut measure, and phase-space data."}
  },
  StandardForm
];

EFTrix`CutPhaseSpaceIntegrandIR /: Format[
  object : EFTrix`CutPhaseSpaceIntegrandIR[_, data_Association],
  OutputForm
] := eftrixPresentationOutputString[
  EFTrix`CutPhaseSpaceIntegrandIR,
  {
    {"Stage", "materialized-cut-phase-space"},
    eftrixPresentationField[
      "Result",
      eftrixPresentationExpressionState[
        Lookup[data, "Expression", Missing["NotAvailable"]]
      ]
    ],
    {"PhysicalResult", "not-integrated"}
  }
];

EFTrix`OnShellPhaseSpaceIR /: MakeBoxes[
  object : EFTrix`OnShellPhaseSpaceIR[_, data_Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  EFTrix`OnShellPhaseSpaceIR,
  object,
  {
    {"Stage", eftrixPresentationOnShellStage[data]},
    {"State", eftrixPresentationOnShellState[data]},
    {"Physical result", "not integrated"}
  },
  {
    eftrixPresentationField[
      "Constraint status",
      Replace[
        Lookup[data, "ConstraintReduction", Missing["NotAvailable"]],
        constraint_Association :>
          Lookup[constraint, "Status", Missing["NotAvailable"]]
      ]
    ],
    {"Details", "Use InputForm for the expression, measure, support, variables, and provenance."}
  },
  StandardForm
];

EFTrix`OnShellPhaseSpaceIR /: Format[
  object : EFTrix`OnShellPhaseSpaceIR[_, data_Association],
  OutputForm
] := eftrixPresentationOutputString[
  EFTrix`OnShellPhaseSpaceIR,
  {
    {"Stage", eftrixPresentationOnShellStage[data]},
    {"State", eftrixPresentationOnShellState[data]},
    {"PhysicalResult", "not-integrated"}
  }
];

(* The graph-stage result is a data object, but its ordinary display is for
   the person inspecting the stage. FullForm remains an explicit data view. *)
EFTrix`GraphGenerationResult /: MakeBoxes[
  object:EFTrix`GraphGenerationResult[data_Association],StandardForm
] := With[{count=Length[Lookup[data,"ForwardGraphs",{}]]},
  InterpretationBox[ToBoxes[Panel[Column[{
    Style["Diagram generation",Bold],Row[{"Forward diagrams: ",count}],
    Row[{"Cut contributions: ",Length[Lookup[data,"CutGraphs",{}]]}]
  }]],StandardForm],object,Editable->False]
];
EFTrix`GraphGenerationResult /: Format[
  EFTrix`GraphGenerationResult[data_Association],OutputForm
] := "Diagram generation: "<>ToString[Length[Lookup[data,"ForwardGraphs",{}]]]<>" forward diagrams, "<>ToString[Length[Lookup[data,"CutGraphs",{}]]]<>" cut contributions.";

EFTrix`BareIntegralAssemblyResult /: MakeBoxes[
  object:EFTrix`BareIntegralAssemblyResult[data_Association],StandardForm
] := With[{count=Length[Lookup[data,"IntegralTasks",{}]],cuts=Length[Lookup[data,"Contributions",{}]]},
  InterpretationBox[ToBoxes[Panel[Column[{
    Style["Integral assembly",Bold],Row[{"Contributions: ",cuts,"; integrals: ",count}]
  }]],StandardForm],object,Editable->False]
];
EFTrix`BareIntegralAssemblyResult /: Format[
  EFTrix`BareIntegralAssemblyResult[data_Association],OutputForm
] := "Integral assembly: "<>ToString[Length[Lookup[data,"IntegralTasks",{}]]]<>" integrals.";

EFTrix`BareIntegralReductionResult /: MakeBoxes[
  object:EFTrix`BareIntegralReductionResult[data_Association],StandardForm
] := With[{kinds=Lookup[#[[2]],"Kind",None]&/@Lookup[data,"Outcomes",{}]},
  InterpretationBox[ToBoxes[Panel[Column[{
    Style["Integral reduction",Bold],
    Row[{"Analytic values: ",Count[kinds,"Value"],"; remaining integrals: ",Count[kinds,"Remainder"]}]
  }]],StandardForm],object,Editable->False]
];
EFTrix`BareIntegralReductionResult /: Format[
  EFTrix`BareIntegralReductionResult[data_Association],OutputForm
] := With[{kinds=Lookup[#[[2]],"Kind",None]&/@Lookup[data,"Outcomes",{}]},
  "Integral reduction: "<>ToString[Count[kinds,"Value"]]<>" analytic values, "<>
    ToString[Count[kinds,"Remainder"]]<>" remaining integrals."];

EFTrix`BareMatrixElementResult /: MakeBoxes[
  object:EFTrix`BareMatrixElementResult[data_Association],StandardForm
] := With[{context=Lookup[data,"ReportContext",<||>]},
  InterpretationBox[ToBoxes[Panel[Column[{
    Style["Bare matrix element",Bold],Row[{"Loop order: ",Lookup[context,"LoopOrder","—"]}]
  }]],StandardForm],object,Editable->False]
];
EFTrix`BareMatrixElementResult /: Format[
  EFTrix`BareMatrixElementResult[data_Association],OutputForm
] := "Bare matrix element, loop order "<>ToString[Lookup[Lookup[data,"ReportContext",<||>],"LoopOrder","—"]]<>".";
