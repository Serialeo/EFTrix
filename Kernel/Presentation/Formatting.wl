(* User-facing formatting for public EFTrix result objects.
   Formatting is deliberately read-only: it inspects only small, already
   materialized fields and never validates, computes, traverses a rule database,
   runs a backend, or writes files. InputForm and FullForm remain untouched. *)

ClearAll[
  presentationValueQ,
  presentationField,
  presentationSummaryBoxes,
  presentationOutputBoxes,
  presentationOutputString,
  presentationLeadingPower,
  presentationExpressionState,
  presentationOnShellState
];

presentationValueQ[value_] :=
  ! MissingQ[value] && value =!= None && value =!= $Failed && ! FailureQ[value];

presentationField[label_String, value_] := If[
  presentationValueQ[value],
  {label, value},
  Nothing
];

presentationSummaryBoxes[
  head_Symbol,
  object_,
  primary_List,
  details_List,
  form_
] := If[
  $FrontEnd === Null,
  InterpretationBox[presentationOutputBoxes[head, primary], object],
  BoxForm`ArrangeSummaryBox[
    head,
    object,
    None,
    Map[
      BoxForm`SummaryItem[{ObjectPart[#, 1] <> ": ", ObjectPart[#, 2]}] &,
      primary
    ],
    Map[
      BoxForm`SummaryItem[{ObjectPart[#, 1] <> ": ", ObjectPart[#, 2]}] &,
      details
    ],
    form,
    "Interpretable" -> True
  ]
];

presentationOutputBoxes[head_Symbol, fields_List] := Module[
  {parts},
  parts = Map[
    RowBox[{
      ObjectPart[#, 1],
      "=",
      MakeBoxes[ObjectPart[#, 2], StandardForm]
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

presentationOutputString[head_Symbol, fields_List] := StringJoin[
  SymbolName[Unevaluated[head]],
  "[",
  StringRiffle[
    Map[
      ObjectPart[#, 1] <> "=" <> ToString[ObjectPart[#, 2], InputForm] &,
      fields
    ],
    ", "
  ],
  "]"
];

presentationLeadingPower[
  (KeyValuePattern[{"CalculationID" -> _, "Request" -> data_Association}]?(RecordQ["Request"]))
] := Replace[
  Lookup[data, "PowerCounting", Missing["NotAvailable"]],
  (KeyValuePattern[{"ModelID" -> _, "Scaling" -> powerData_Association}]?(RecordQ["Scaling"])) :>
    Lookup[powerData, "LeadingPower", Missing["NotAvailable"]]
];

presentationLeadingPower[
  (KeyValuePattern[{"CalculationID" -> _, "Declarations" -> data_Association}]?(RecordQ["Calculation"]))
] := Replace[
  Lookup[data, "CalculationSpecification", Missing["NotAvailable"]],
  specification_?(RecordQ["Request"]) :>
    presentationLeadingPower[specification]
];

presentationLeadingPower[
  BareIntegrandIR[_, data_Association]
] := Lookup[data, "EFTPower", Missing["NotAvailable"]];

presentationLeadingPower[_] := Missing["NotAvailable"];

presentationExpressionState[_Missing] := "incomplete: expression unavailable";
presentationExpressionState[_Failure | $Failed | $Aborted] :=
  "failed: expression evaluation did not complete";
presentationExpressionState[0] := "zero";
presentationExpressionState[_] := "symbolic expression available";

presentationOnShellState[data_Association] := Module[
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
      presentationExpressionState[
        Lookup[data, "Expression", Missing["NotAvailable"]]
      ]
  ]
];

CompiledMeasurementIR /: MakeBoxes[
  object : CompiledMeasurementIR[id_, _Association],
  StandardForm
] := presentationSummaryBoxes[
  CompiledMeasurementIR,
  object,
  {
    presentationField["Name", If[StringQ[id], id, Missing["NotAvailable"]]],
    {"Stage", "compiled measurement"}
  },
  {{"Details", "Use InputForm for the materialized measurement expression."}},
  StandardForm
];

CompiledMeasurementIR /: Format[
  object : CompiledMeasurementIR[id_, _Association],
  OutputForm
] := presentationOutputString[
  CompiledMeasurementIR,
  {
    presentationField["Name", If[StringQ[id], id, Missing["NotAvailable"]]],
    {"Stage", "compiled-measurement"}
  }
];

QGRAF4Job /: MakeBoxes[
  object : QGRAF4Job[_, _Association],
  StandardForm
] := presentationSummaryBoxes[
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
] := presentationOutputString[
  QGRAF4Job,
  {{"Stage", "qgraf-job-prepared"}}
];

QGRAFDiagramRecord /: MakeBoxes[
  object : QGRAFDiagramRecord[{_, number_}, _Association],
  StandardForm
] := presentationSummaryBoxes[
  QGRAFDiagramRecord,
  object,
  {
    presentationField["Diagram", number],
    {"Stage", "QGRAF diagram"}
  },
  {{"Details", "Use InputForm for vertices and propagators."}},
  StandardForm
];

QGRAFDiagramRecord /: Format[
  object : QGRAFDiagramRecord[{_, number_}, _Association],
  OutputForm
] := presentationOutputString[
  QGRAFDiagramRecord,
  {
    presentationField["Diagram", number],
    {"Stage", "qgraf-diagram"}
  }
];

MomentumRoutingIR /: MakeBoxes[
  object : MomentumRoutingIR[_, _Association],
  StandardForm
] := presentationSummaryBoxes[
  MomentumRoutingIR,
  object,
  {{"Stage", "momentum routing"}},
  {{"Details", "Use InputForm for momentum bases and routing maps."}},
  StandardForm
];

MomentumRoutingIR /: Format[
  object : MomentumRoutingIR[_, _Association],
  OutputForm
] := presentationOutputString[
  MomentumRoutingIR,
  {{"Stage", "momentum-routing"}}
];

CompiledCutStateKinematicsIR /: MakeBoxes[
  object : CompiledCutStateKinematicsIR[_Association],
  StandardForm
] := presentationSummaryBoxes[
  CompiledCutStateKinematicsIR,
  object,
  {{"Stage", "compiled cut-state kinematics"}},
  {{"Details", "Use InputForm for constraints and their materialized factors."}},
  StandardForm
];

CompiledCutStateKinematicsIR /: Format[
  object : CompiledCutStateKinematicsIR[_Association],
  OutputForm
] := presentationOutputString[
  CompiledCutStateKinematicsIR,
  {{"Stage", "compiled-cut-kinematics"}}
];

BareIntegrandIR /: MakeBoxes[
  object : BareIntegrandIR[_, data_Association],
  StandardForm
] := presentationSummaryBoxes[
  BareIntegrandIR,
  object,
  {
    {"Stage", "bare momentum-space integrand"},
    presentationField["Leading power", presentationLeadingPower[object]],
    presentationField[
      "Result",
      presentationExpressionState[
        Lookup[data, "Expression", Missing["NotAvailable"]]
      ]
    ],
    {"Physical result", "not integrated"}
  },
  {
    presentationField["Measurement", Lookup[data, "MeasurementID", Missing["NotAvailable"]]],
    {"Details", "Use InputForm for the full expression, declared cut measure, bases, and provenance."}
  },
  StandardForm
];

BareIntegrandIR /: Format[
  object : BareIntegrandIR[_, data_Association],
  OutputForm
] := presentationOutputString[
  BareIntegrandIR,
  {
    {"Stage", "bare-integrand"},
    presentationField["LeadingPower", presentationLeadingPower[object]],
    presentationField[
      "Result",
      presentationExpressionState[
        Lookup[data, "Expression", Missing["NotAvailable"]]
      ]
    ],
    {"PhysicalResult", "not-integrated"}
  }
];

CutPhaseSpaceIntegrandIR /: MakeBoxes[
  object : CutPhaseSpaceIntegrandIR[_, data_Association],
  StandardForm
] := presentationSummaryBoxes[
  CutPhaseSpaceIntegrandIR,
  object,
  {
    {"Stage", "materialized cut phase-space integrand"},
    presentationField[
      "Result",
      presentationExpressionState[
        Lookup[data, "Expression", Missing["NotAvailable"]]
      ]
    ],
    {"Physical result", "not integrated"}
  },
  {
    presentationField[
      "Rapidity prescription",
      Replace[
        Lookup[data, "RapidityRegulatorPrescription", Missing["NotAvailable"]],
        {
          None -> "none",
          (KeyValuePattern[{"PrescriptionID" -> prescriptionID_, "Regulator" -> _Association}]?(RecordQ["RapidityRegulatorPrescription"])) :>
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
] := presentationOutputString[
  CutPhaseSpaceIntegrandIR,
  {
    {"Stage", "materialized-cut-phase-space"},
    presentationField[
      "Result",
      presentationExpressionState[
        Lookup[data, "Expression", Missing["NotAvailable"]]
      ]
    ],
    {"PhysicalResult", "not-integrated"}
  }
];

OnShellPhaseSpaceIR /: MakeBoxes[
  object : OnShellPhaseSpaceIR[_, data_Association],
  StandardForm
] := presentationSummaryBoxes[
  OnShellPhaseSpaceIR,
  object,
  {
    {"Stage", "on-shell phase space"},
    {"State", presentationOnShellState[data]},
    {"Physical result", "not integrated"}
  },
  {
    presentationField[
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
] := presentationOutputString[
  OnShellPhaseSpaceIR,
  {
    {"Stage", "on-shell phase space"},
    {"State", presentationOnShellState[data]},
    {"PhysicalResult", "not-integrated"}
  }
];
