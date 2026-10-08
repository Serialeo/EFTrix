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
  ResolvedCalculationSpecification[_, data_Association]
] := Lookup[data, "LoopOrder", Missing["NotAvailable"]];

eftrixPresentationLoopOrder[
  CompiledMatrixElementProblem[_, data_Association]
] := Replace[
  Lookup[data, "CalculationSpecification", Missing["NotAvailable"]],
  specification_ResolvedCalculationSpecification :>
    eftrixPresentationLoopOrder[specification]
];

eftrixPresentationLoopOrder[_] := Missing["NotAvailable"];

eftrixPresentationLeadingPower[
  ResolvedCalculationSpecification[_, data_Association]
] := Replace[
  Lookup[data, "PowerCounting", Missing["NotAvailable"]],
  ResolvedPowerCounting[_, powerData_Association] :>
    Lookup[powerData, "LeadingPower", Missing["NotAvailable"]]
];

eftrixPresentationLeadingPower[
  CompiledMatrixElementProblem[_, data_Association]
] := Replace[
  Lookup[data, "CalculationSpecification", Missing["NotAvailable"]],
  specification_ResolvedCalculationSpecification :>
    eftrixPresentationLeadingPower[specification]
];

eftrixPresentationLeadingPower[
  BareIntegrandIR[_, data_Association]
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
eftrixPresentationExpressionState[IRScalar[0]] := "zero";
eftrixPresentationExpressionState[_] := "symbolic expression available";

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

CalculationRequest /: MakeBoxes[
  object : CalculationRequest[id_, data_Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  CalculationRequest,
  object,
  {
    eftrixPresentationField["Name", If[StringQ[id], id, Missing["NotAvailable"]]],
    eftrixPresentationField["Loop order", Lookup[data, "LoopOrder", Missing["NotAvailable"]]],
    {"Stage", "calculation request"}
  },
  {{"Details", "Use InputForm or FullForm for the complete request."}},
  StandardForm
];

CalculationRequest /: Format[
  object : CalculationRequest[id_, data_Association],
  OutputForm
] := eftrixPresentationOutputString[
  CalculationRequest,
  {
    eftrixPresentationField["Name", If[StringQ[id], id, Missing["NotAvailable"]]],
    eftrixPresentationField["LoopOrder", Lookup[data, "LoopOrder", Missing["NotAvailable"]]],
    {"Stage", "request"}
  }
];

ResolvedCalculationSpecification /: MakeBoxes[
  object : ResolvedCalculationSpecification[_, data_Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  ResolvedCalculationSpecification,
  object,
  {
    eftrixPresentationField["Name", eftrixPresentationRequestName[data]],
    eftrixPresentationField["Loop order", eftrixPresentationLoopOrder[object]],
    eftrixPresentationField["Leading power", eftrixPresentationLeadingPower[object]],
    {"Stage", "resolved calculation request"}
  },
  {
    eftrixPresentationField["Model", Lookup[data, "ModelID", Missing["NotAvailable"]]],
    {"Details", "Internal perturbative bookkeeping is available in InputForm."}
  },
  StandardForm
];

ResolvedCalculationSpecification /: Format[
  object : ResolvedCalculationSpecification[_, data_Association],
  OutputForm
] := eftrixPresentationOutputString[
  ResolvedCalculationSpecification,
  {
    eftrixPresentationField["Name", eftrixPresentationRequestName[data]],
    eftrixPresentationField["LoopOrder", eftrixPresentationLoopOrder[object]],
    eftrixPresentationField["LeadingPower", eftrixPresentationLeadingPower[object]],
    {"Stage", "resolved"}
  }
];

RuleDatabase /: MakeBoxes[
  object : RuleDatabase[modelID_, _Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  RuleDatabase,
  object,
  {
    eftrixPresentationField["Model", If[StringQ[modelID], modelID, Missing["NotAvailable"]]],
    {"Stage", "compiled rule database"}
  },
  {{"Details", "Use InputForm or the rule accessors to inspect compiled rules."}},
  StandardForm
];

RuleDatabase /: Format[
  object : RuleDatabase[modelID_, _Association],
  OutputForm
] := eftrixPresentationOutputString[
  RuleDatabase,
  {
    eftrixPresentationField["Model", If[StringQ[modelID], modelID, Missing["NotAvailable"]]],
    {"Stage", "compiled-rules"}
  }
];

SourceVertexCatalog /: MakeBoxes[
  object : SourceVertexCatalog[_, _Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  SourceVertexCatalog,
  object,
  {{"Stage", "compiled source-vertex catalog"}},
  {{"Details", "Use InputForm for the complete source-vertex definitions."}},
  StandardForm
];

SourceVertexCatalog /: Format[
  object : SourceVertexCatalog[_, _Association],
  OutputForm
] := eftrixPresentationOutputString[
  SourceVertexCatalog,
  {{"Stage", "source-vertex-catalog"}}
];

CompiledMatrixElementProblem /: MakeBoxes[
  object : CompiledMatrixElementProblem[_, data_Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  CompiledMatrixElementProblem,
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

CompiledMatrixElementProblem /: Format[
  object : CompiledMatrixElementProblem[_, _Association],
  OutputForm
] := eftrixPresentationOutputString[
  CompiledMatrixElementProblem,
  {
    eftrixPresentationField["LoopOrder", eftrixPresentationLoopOrder[object]],
    eftrixPresentationField["LeadingPower", eftrixPresentationLeadingPower[object]],
    {"Stage", "compiled-definition"},
    {"PhysicalResult", "not-evaluated"}
  }
];

MeasurementOperator /: MakeBoxes[
  object : MeasurementOperator[id_, data_Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  MeasurementOperator,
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

MeasurementOperator /: Format[
  object : MeasurementOperator[id_, _Association],
  OutputForm
] := eftrixPresentationOutputString[
  MeasurementOperator,
  {
    eftrixPresentationField["Name", If[StringQ[id], id, Missing["NotAvailable"]]],
    {"Stage", "measurement-definition"}
  }
];

CompiledMeasurementIR /: MakeBoxes[
  object : CompiledMeasurementIR[id_, _Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  CompiledMeasurementIR,
  object,
  {
    eftrixPresentationField["Name", If[StringQ[id], id, Missing["NotAvailable"]]],
    {"Stage", "compiled measurement"}
  },
  {{"Details", "Use InputForm for the materialized measurement expression."}},
  StandardForm
];

CompiledMeasurementIR /: Format[
  object : CompiledMeasurementIR[id_, _Association],
  OutputForm
] := eftrixPresentationOutputString[
  CompiledMeasurementIR,
  {
    eftrixPresentationField["Name", If[StringQ[id], id, Missing["NotAvailable"]]],
    {"Stage", "compiled-measurement"}
  }
];

QGRAF4Job /: MakeBoxes[
  object : QGRAF4Job[_, _Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  QGRAF4Job,
  object,
  {
    {"Stage", "QGRAF job prepared"},
    {"Backend result", "not yet generated"}
  },
  {{"Details", "Use InputForm for backend paths and generated input text."}},
  StandardForm
];

QGRAF4Job /: Format[
  object : QGRAF4Job[_, _Association],
  OutputForm
] := eftrixPresentationOutputString[
  QGRAF4Job,
  {{"Stage", "qgraf-job-prepared"}}
];

QGRAFDiagramRecord /: MakeBoxes[
  object : QGRAFDiagramRecord[{_, number_}, _Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  QGRAFDiagramRecord,
  object,
  {
    eftrixPresentationField["Diagram", number],
    {"Stage", "QGRAF diagram"}
  },
  {{"Details", "Use InputForm for vertices and propagators."}},
  StandardForm
];

QGRAFDiagramRecord /: Format[
  object : QGRAFDiagramRecord[{_, number_}, _Association],
  OutputForm
] := eftrixPresentationOutputString[
  QGRAFDiagramRecord,
  {
    eftrixPresentationField["Diagram", number],
    {"Stage", "qgraf-diagram"}
  }
];

ForwardGraphIR /: MakeBoxes[
  object : ForwardGraphIR[_, data_Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  ForwardGraphIR,
  object,
  {
    eftrixPresentationField["Loop order", Lookup[data, "LoopOrder", Missing["NotAvailable"]]],
    {"Stage", "forward graph"}
  },
  {{"Details", "Use InputForm for graph vertices, edges, and provenance."}},
  StandardForm
];

ForwardGraphIR /: Format[
  object : ForwardGraphIR[_, data_Association],
  OutputForm
] := eftrixPresentationOutputString[
  ForwardGraphIR,
  {
    eftrixPresentationField["LoopOrder", Lookup[data, "LoopOrder", Missing["NotAvailable"]]],
    {"Stage", "forward-graph"}
  }
];

CutGraphIR /: MakeBoxes[
  object : CutGraphIR[_, _Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  CutGraphIR,
  object,
  {{"Stage", "physical cut graph"}},
  {{"Details", "Use InputForm for cut assignments, particles, and canonical data."}},
  StandardForm
];

CutGraphIR /: Format[
  object : CutGraphIR[_, _Association],
  OutputForm
] := eftrixPresentationOutputString[
  CutGraphIR,
  {{"Stage", "physical-cut-graph"}}
];

MomentumRoutingIR /: MakeBoxes[
  object : MomentumRoutingIR[_, _Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  MomentumRoutingIR,
  object,
  {{"Stage", "momentum routing"}},
  {{"Details", "Use InputForm for momentum bases and routing maps."}},
  StandardForm
];

MomentumRoutingIR /: Format[
  object : MomentumRoutingIR[_, _Association],
  OutputForm
] := eftrixPresentationOutputString[
  MomentumRoutingIR,
  {{"Stage", "momentum-routing"}}
];

CompiledCutStateKinematicsIR /: MakeBoxes[
  object : CompiledCutStateKinematicsIR[_Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  CompiledCutStateKinematicsIR,
  object,
  {{"Stage", "compiled cut-state kinematics"}},
  {{"Details", "Use InputForm for constraints and their materialized factors."}},
  StandardForm
];

CompiledCutStateKinematicsIR /: Format[
  object : CompiledCutStateKinematicsIR[_Association],
  OutputForm
] := eftrixPresentationOutputString[
  CompiledCutStateKinematicsIR,
  {{"Stage", "compiled-cut-kinematics"}}
];

BareIntegrandIR /: MakeBoxes[
  object : BareIntegrandIR[_, data_Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  BareIntegrandIR,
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

BareIntegrandIR /: Format[
  object : BareIntegrandIR[_, data_Association],
  OutputForm
] := eftrixPresentationOutputString[
  BareIntegrandIR,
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

CutPhaseSpaceIntegrandIR /: MakeBoxes[
  object : CutPhaseSpaceIntegrandIR[_, data_Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  CutPhaseSpaceIntegrandIR,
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
          RapidityRegulatorPrescription[prescriptionID_, _Association] :>
            prescriptionID
        }
      ]
    ],
    {"Details", "Use InputForm for the materialized expression, cut measure, and phase-space data."}
  },
  StandardForm
];

CutPhaseSpaceIntegrandIR /: Format[
  object : CutPhaseSpaceIntegrandIR[_, data_Association],
  OutputForm
] := eftrixPresentationOutputString[
  CutPhaseSpaceIntegrandIR,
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

OnShellPhaseSpaceIR /: MakeBoxes[
  object : OnShellPhaseSpaceIR[_, data_Association],
  StandardForm
] := eftrixPresentationSummaryBoxes[
  OnShellPhaseSpaceIR,
  object,
  {
    {"Stage", "on-shell phase space"},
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

OnShellPhaseSpaceIR /: Format[
  object : OnShellPhaseSpaceIR[_, data_Association],
  OutputForm
] := eftrixPresentationOutputString[
  OnShellPhaseSpaceIR,
  {
    {"Stage", "on-shell phase space"},
    {"State", eftrixPresentationOnShellState[data]},
    {"PhysicalResult", "not-integrated"}
  }
];

(* The graph-stage result is a data object, but its ordinary display is for
   the person inspecting the stage. FullForm remains an explicit data view. *)
GraphGenerationResult /: MakeBoxes[
  object:GraphGenerationResult[data_Association],StandardForm
] := With[{count=Length[Lookup[data,"ForwardGraphs",{}]]},
  InterpretationBox[ToBoxes[Panel[Column[{
    Style["Diagram generation",Bold],Row[{"Contributing forward diagrams: ",count}],
    Row[{"Cut contributions: ",Length[Lookup[data,"CutGraphs",{}]]}]
  }]],StandardForm],object,Editable->False]
];
GraphGenerationResult /: Format[
  GraphGenerationResult[data_Association],OutputForm
] := "Diagram generation: "<>ToString[Length[Lookup[data,"ForwardGraphs",{}]]]<>" contributing forward diagrams, "<>ToString[Length[Lookup[data,"CutGraphs",{}]]]<>" cut contributions.";

BareIntegralAssemblyResult /: MakeBoxes[
  object:BareIntegralAssemblyResult[data_Association],StandardForm
] := With[{count=Length[Lookup[data,"IntegralTasks",{}]],cuts=Length[Lookup[data,"Contributions",{}]]},
  InterpretationBox[ToBoxes[Panel[Column[{
    Style["Integral assembly",Bold],Row[{"Contributions: ",cuts,"; integrals: ",count}]
  }]],StandardForm],object,Editable->False]
];
BareIntegralAssemblyResult /: Format[
  BareIntegralAssemblyResult[data_Association],OutputForm
] := "Integral assembly: "<>ToString[Length[Lookup[data,"IntegralTasks",{}]]]<>" integrals.";

BareIntegralReductionResult /: MakeBoxes[
  object:BareIntegralReductionResult[data_Association],StandardForm
] := With[{kinds=Lookup[#[[2]],"Kind",None]&/@Lookup[data,"Outcomes",{}]},
  InterpretationBox[ToBoxes[Panel[Column[{
    Style["Integral reduction",Bold],
    Row[{"IBP master combinations: ",Count[kinds,"MasterCombination"],
      "; analytic values: ",Count[kinds,"Value"],"; remaining integrals: ",Count[kinds,"Remainder"]}]
  }]],StandardForm],object,Editable->False]
];
BareIntegralReductionResult /: Format[
  BareIntegralReductionResult[data_Association],OutputForm
] := With[{kinds=Lookup[#[[2]],"Kind",None]&/@Lookup[data,"Outcomes",{}]},
  "Integral reduction: "<>ToString[Count[kinds,"MasterCombination"]]<>" IBP master combinations, "<>
    ToString[Count[kinds,"Value"]]<>" analytic values, "<>
    ToString[Count[kinds,"Remainder"]]<>" remaining integrals."];

BareOuterIntegralResult /: MakeBoxes[
  object:BareOuterIntegralResult[data_Association],StandardForm
] := With[{kinds=Lookup[#[[2]],"Kind",None]&/@Lookup[data,"Outcomes",{}]},
  InterpretationBox[ToBoxes[Panel[Column[{
    Style["Outer integral groups",Bold],
    Row[{"Loop order: ",Lookup[Lookup[data,"Request",<||>],"LoopOrder","—"],
      "; outer integral groups: ",Count[kinds,"Remainder"],"; analytic values: ",Count[kinds,"Value"]}]
  }]],StandardForm],object,Editable->False]
];
BareOuterIntegralResult /: Format[
  BareOuterIntegralResult[data_Association],OutputForm
] := With[{kinds=Lookup[#[[2]],"Kind",None]&/@Lookup[data,"Outcomes",{}]},
  "Outer integral groups, loop order "<>ToString[Lookup[Lookup[data,"Request",<||>],"LoopOrder","—"]]<>": "<>
    ToString[Count[kinds,"Remainder"]]<>" groups, "<>ToString[Count[kinds,"Value"]]<>" analytic values."];

BareOrderedExpansionResult /: MakeBoxes[
  object:BareOrderedExpansionResult[data_Association],StandardForm
] := With[{kinds=Lookup[#[[2]],"Kind",None]&/@Lookup[data,"Outcomes",{}]},
  InterpretationBox[ToBoxes[Panel[Column[{
    Style["Outer integrals and ordered expansion",Bold],
    Row[{"Loop order: ",Lookup[Lookup[data,"Request",<||>],"LoopOrder","—"],
      "; analytic values: ",Count[kinds,"Value"],"; outer integrals not completed: ",Count[kinds,"Remainder"],
      "; ordered expansion: ",Which[!KeyExistsQ[data,"OrderedExpansion"],"—",
        FailureQ[data["OrderedExpansion"]],"failed",True,"complete"]}]
  }]],StandardForm],object,Editable->False]
];
BareOrderedExpansionResult /: Format[
  BareOrderedExpansionResult[data_Association],OutputForm
] := With[{kinds=Lookup[#[[2]],"Kind",None]&/@Lookup[data,"Outcomes",{}]},
  "Outer integrals and ordered expansion, loop order "<>ToString[Lookup[Lookup[data,"Request",<||>],"LoopOrder","—"]]<>": "<>
    ToString[Count[kinds,"Value"]]<>" analytic values, "<>ToString[Count[kinds,"Remainder"]]<>" outer integrals not completed."];
