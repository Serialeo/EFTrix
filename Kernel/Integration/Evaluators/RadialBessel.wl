(* Exact radial integration. Proof records live only while their transform is constructed. *)

ClearAll[
  radialBesselData,
  ReduceRadialBessel,
  ValidateRadialBesselReductionIR
];

radialBesselData[
  source : TransverseFourierReductionIR[sourceID_, data_Association]
] := Module[
  {
    validated, integral, records, radialRecords, radialRecord, radial,
    assumptions, expanded, monomials, termData, remainingRecords,
    targetExpression,
    supportFactors, regulatorFactors, branches, branchDomain, context
  },
  validated = ValidateTransverseFourierReductionIR[source];
  If[FailureQ[validated], Return[validated, Module]];
  integral = data["Integral"];
  records = data["Variables"];
  radialRecords = Select[records, #["Role"] === "Radial" &];
  If[
    Length[radialRecords] =!= 1 ||
      radialRecords[[1, "Domain"]] =!= "NonNegative" ||
      radialRecords[[1, "Dimension"]] =!= IRScalar[1],
    Return[radialBesselFailure[
      "SingleNonNegativeRadialIntegrationRequired",
      <|"Variables" -> records|>
    ], Module]
  ];
  radialRecord = First[radialRecords];
  radial = radialRecord["Variable"];
  assumptions = data["Assumptions"];
  (* Radial qualification is termwise.  Exact algebraic sums may remain
     nested inside products after an upstream gauge-complete aggregation; put
     the current scalar kernel into distributive additive normal form before
     classifying radial factors.  This is an exact representation change, not
     a physical contribution selection or an integration step. *)
  expanded = canonicalizeIR[algebraExpandProducts[integral[[3]]]];
  monomials = If[Head[expanded] === IRSum, expanded[[1]], {expanded}];
  monomials = Select[monomials, ! radialBesselZeroMonomialQ[#] &];
  termData = radialBesselTermData[
      #, radial, assumptions
    ] & /@ monomials;
  If[AnyTrue[termData, FailureQ],
    Return[SelectFirst[termData, FailureQ], Module]
  ];
  remainingRecords = DeleteCases[records, radialRecord];
  targetExpression = If[
    termData === {},
    IRScalar[0],
    radialBesselSum[Lookup[termData, "Expression"]]
  ];
  supportFactors = data["SupportFactors"];
  regulatorFactors = data["RegulatorFactors"];
  If[
    ! FreeQ[supportFactors, radial] ||
      ! FreeQ[regulatorFactors, radial],
    Return[radialBesselFailure[
      "RadialDependentSupportOrRegulatorWitnessUnsupported",
      <|
        "SupportFactors" -> supportFactors,
        "RegulatorFactors" -> regulatorFactors
      |>
    ], Module]
  ];
  branches=If[termData==={}, {}, Join[
    Lookup[termData,"FourierScaleBranch"],
    DeleteDuplicates@Flatten[Lookup[Lookup[termData,"RationalNormalForm"],"BranchConditions"],1],
    DeleteDuplicates@Flatten[Lookup[Flatten[Lookup[termData,"PieceIntegrals"],1],"KinematicConditions"],1]]];
  branches=KeyTake[#,{"Condition","Expression"}]&/@branches;
  (* These are conditions over the remaining integration domain, not free
     assumptions on an unbound chart coordinate in the eventual result. *)
  branchDomain=With[{variables=Lookup[remainingRecords,"Variable"],
      domains=Lookup[remainingRecords,"Domain"],support=supportFactors,conditions=branches},
    Inactive[Function][variables,<|"Scope"->"RadialIntegrationDomain","Domains"->domains,"SupportFactors"->support,
      "BranchConditions"->conditions|>]];
  context=bareMergeAnalyticContexts[{data["AnalyticContext"],bareAnalyticContext[{},{},{},
    {branchDomain,"The exact Hankel/Bessel result is continued meromorphically in dimensional parameters after the common initial convergence domain and causal/contact-term identities have been proved; poles are retained."},{}]}];
  If[FailureQ[context],Return[context]];
  Join[KeyTake[data,{"SourceBinding","CalculationTarget","RegulatorParameters",
      "ParameterAssumptions","BindingAssumptions"}],
    <|"Expression"->targetExpression,"Variables"->remainingRecords,
      "SupportFactors"->supportFactors,"RegulatorFactors"->regulatorFactors,
      "Assumptions"->assumptions,"AnalyticContext"->context|>]

];

ReduceRadialBessel[source_TransverseFourierReductionIR] := Module[{data},
  data = radialBesselData[source];
  If[
    FailureQ[data],
    data,
    RadialBesselReductionIR[
      {source[[1]], "RadialBesselTransform"},
      data
    ]
  ]
];

ReduceRadialBessel[source_] := radialBesselFailure[
  "InvalidRadialBesselReductionInput",
  <|"Source" -> HoldForm[source]|>
];

ValidateRadialBesselReductionIR[object:RadialBesselReductionIR[_,data_Association]] :=
  If[integralParameterContextQ[data] &&
      ContainsAll[Keys[data],{"Expression","Variables","SupportFactors","RegulatorFactors","Assumptions"}] &&
      AllTrue[Lookup[data,{"Variables","SupportFactors","RegulatorFactors","Assumptions"}],ListQ] &&
      AllTrue[data["Variables"],AssociationQ] && FreeQ[data,_Failure|_Missing|$Failed|$Aborted],
    object,radialBesselFailure["InvalidRadialBesselReductionIRData"]];
ValidateRadialBesselReductionIR[_] := radialBesselFailure["InvalidRadialBesselReductionIR"];
