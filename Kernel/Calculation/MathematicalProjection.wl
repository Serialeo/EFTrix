(* The stage-02 physical-to-mathematical compiler. No integral evaluation. *)

(* Coefficient expressions *)
(* Physical-to-mathematical coefficient expression conversion. This boundary
   is consumed before native coefficient-domain classification. *)

ClearAll[coefficientDomainToOrdinary];

coefficientDomainToOrdinary[(value_?ordinaryCoefficientQ)] := value;

coefficientDomainToOrdinary[Inactive[Total][terms_List]] := Module[{converted},
  converted = coefficientDomainToOrdinary /@ terms;
  If[AnyTrue[converted, MissingQ], Missing["Unsupported"], Total[converted]]
];

coefficientDomainToOrdinary[Inactive[Apply][Times, factors_List]] := Module[{converted},
  converted = coefficientDomainToOrdinary /@ factors;
  If[AnyTrue[converted, MissingQ], Missing["Unsupported"], Times @@ converted]
];

coefficientDomainToOrdinary[Inactive[Power][base_, exponent_]] := Module[
  {convertedBase, convertedExponent},
  convertedBase = coefficientDomainToOrdinary[base];
  convertedExponent = coefficientDomainToOrdinary[exponent];
  If[
    MissingQ[convertedBase] || MissingQ[convertedExponent],
    Missing["Unsupported"],
    If[
      TrueQ[convertedBase === 0] && IntegerQ[convertedExponent] &&
        TrueQ[convertedExponent < 0],
      Missing["ZeroDenominator"],
      Power[convertedBase, convertedExponent]
    ]
  ]
];

coefficientDomainToOrdinary[value_Plus] := Module[{converted},
  converted = coefficientDomainToOrdinary /@ (ExpressionArguments[value]);
  If[AnyTrue[converted, MissingQ], Missing["Unsupported"], Total[converted]]
];

coefficientDomainToOrdinary[value_Times] := Module[{converted},
  converted = coefficientDomainToOrdinary /@ (ExpressionArguments[value]);
  If[AnyTrue[converted, MissingQ], Missing["Unsupported"], Times @@ converted]
];

coefficientDomainToOrdinary[value_Power] := Module[
  {convertedBase, convertedExponent},
  convertedBase = coefficientDomainToOrdinary[ObjectPart[value, 1]];
  convertedExponent = coefficientDomainToOrdinary[ObjectPart[value, 2]];
  If[
    MissingQ[convertedBase] || MissingQ[convertedExponent],
    Missing["Unsupported"],
    If[
      TrueQ[convertedBase === 0] && IntegerQ[convertedExponent] &&
        TrueQ[convertedExponent < 0],
      Missing["ZeroDenominator"],
      Power[convertedBase, convertedExponent]
    ]
  ]
];

coefficientDomainToOrdinary[value_Integer] := value;
coefficientDomainToOrdinary[value_Rational] := value;
coefficientDomainToOrdinary[value_Symbol] := value;
coefficientDomainToOrdinary[_] := Missing["Unsupported"];

(* Linear vector expressions *)
(* Physical vector-term decomposition before mathematical projection. *)

ClearAll[physicalCombineVectorTerms, physicalVectorTerms];

(* Coefficients keep their form; only those of one vector are added. *)
physicalCombineVectorTerms[terms_List] := Module[{groups},
  groups = GatherBy[terms, FirstArgument];
  DeleteCases[
    ({ObjectPart[#, 1, 1], algebraCoefficientSum[ObjectPart[#, All, 2]]} &) /@ groups,
    {_, 0}
  ]
];

physicalVectorTerms[expression_, loop_] := Module[
  {factors, vectorPositions, scalar, converted, nested},
  Which[
    SameQ[expression, (0)], {},
    MatchQ[expression, (_?(RecordQ["Momentum"])) | (_?(RecordQ["ExternalVector"]))], {{expression, 1}},
    MatchQ[expression, Inactive[Total][_List]],
      nested = physicalVectorTerms[#, loop] & /@ ObjectPart[expression, 1];
      If[AnyTrue[nested, FailureQ], SelectFirst[nested, FailureQ],
        physicalCombineVectorTerms[Flatten[nested, 1]]],
    MatchQ[expression, Inactive[Apply][Times, _List]],
      factors = ObjectPart[expression, 1];
      vectorPositions = Select[Range[Length[factors]], ! FreeQ[ObjectPart[factors, #], (_?(RecordQ["Momentum"])) | (_?(RecordQ["ExternalVector"]))] &];
      If[Length[vectorPositions] =!= 1,
        Return[Failure[
          "IBPProjectionNonlinearMomentumExpression",
          <|"Expression" -> HoldForm[expression]|>
        ]]
      ];
      scalar = canonicalizeIRProduct[Delete[factors, FirstArgument[vectorPositions]]];
      scalar = ReduceAlgebraIR[scalar];
      If[FailureQ[scalar], Return[scalar]];
      converted = coefficientDomainToOrdinary[scalar];
      If[MissingQ[converted],
        Return[Failure[
          "IBPProjectionMomentumCoefficientUnsupported",
          <|"Coefficient" -> scalar|>
        ]]
      ];
      nested = physicalVectorTerms[ObjectPart[factors, FirstArgument[vectorPositions]], loop];
      If[FailureQ[nested], nested,
        physicalCombineVectorTerms[({ObjectPart[#, 1], converted ObjectPart[#, 2]} &) /@ nested]],
    True,
      Failure[
        "IBPProjectionLinearMomentumExpressionRequired",
        <|"Expression" -> HoldForm[expression]|>
      ]
  ]
];

(* Declared parameters and assumptions *)
(* Physical parameter declarations and assumptions are prepared before the
   mathematical input of a source task. *)
ClearAll[physicalParameterDeclarations,physicalParameterAssumptions];

physicalParameterDeclarations[source_Association] := DeleteDuplicates@Cases[
  source["Parameters"],
  parameter_?(RecordQ["ScalarParameter"]) :> parameter,
  Infinity
];

physicalParameterAssumptions[source_Association] := Module[
  {declarations, assumptions, explicitAssumptions, binding,
   bindingAssumptions = {}},
  declarations = physicalParameterDeclarations[source];
  assumptions = Flatten@Map[
    Function[parameter,
      With[{data = ObjectPart[parameter, 2], scalar = ObjectPart[parameter, 2, "Expression"]},
        Join[
          Lookup[data, "Assumptions", {}],
          If[SameQ[Lookup[data, "Domain", Missing["NotSpecified"]], Reals],
            {Element[scalar, Reals]},
            {}
          ]
        ]
      ]
    ],
    declarations
  ];
  explicitAssumptions = Lookup[source, "Assumptions", True];
  If[explicitAssumptions =!= True,
    assumptions = Join[
      assumptions,
      If[ListQ[explicitAssumptions], explicitAssumptions, {explicitAssumptions}]
    ]
  ];
  binding = Lookup[Lookup[source, "Regulators", <||>], "Binding", None];
  If[MatchQ[binding, (KeyValuePattern[{"BindingID" -> _, "Binding" -> _Association}]?(RecordQ["RapidityRegulatorBinding"]))],
    bindingAssumptions = Join[
      {Element[ObjectPart[binding, 2, "Scale"], ObjectPart[binding, 2, "ScaleDomain"]]},
      ObjectPart[binding, 2, "ScaleAssumptions"]
    ]
  ];
  assumptions = Join[assumptions, bindingAssumptions];
  assumptions = FixedPoint[
    Flatten[Replace[#, condition_And :> ExpressionArguments[condition], {1}], 1] &,
    assumptions
  ];
  assumptions = DeleteDuplicates[assumptions];
  If[assumptions === {}, True, And @@ assumptions]
];

(* Geometry, constraints, scalar lowering and presentation *)
(* Assembly ends physical notation here. No family construction or integral
   evaluation occurs in this compiler. Geometry and measures are explicit. *)
ClearAll[physicalScalarLower,physicalScalarLowerValue,physicalVectorLower,physicalMetricLower,
  physicalConstraintLower,physicalMomentumConstraintLower,physicalGeometryData,
  physicalCompileIntegral,physicalParameterData];
physicalMetricLower[space_?(RecordQ["AlgebraSpace"])] :=
  Symbol["EFTrix`Mathematics`Metrics`g"<>IntegerString[Hash[space,"SHA256"],36]];
physicalVectorLower[v_?(RecordQ["Momentum"])] :=
  Symbol["EFTrix`Mathematics`Vectors`v"<>IntegerString[Hash[v,"SHA256"],36]];
physicalVectorLower[(KeyValuePattern[{"ExternalVector" -> id_, "VectorSpace" -> space_, "Declaration" -> _Association}]?(RecordQ["ExternalVector"]))] :=
  Symbol["EFTrix`Mathematics`Vectors`v"<>IntegerString[Hash[{"ExternalVector",id,space},"SHA256"],36]];
physicalVectorLower[Inactive[Total][x_List]] := Total[physicalVectorLower/@x];
physicalVectorLower[Inactive[Apply][Times, x_List]] := Times@@(physicalVectorLower/@x);
physicalVectorLower[(KeyValuePattern[{"LeftPosition" -> left_, "RightPosition" -> right_}]?(RecordQ["PositionDifference"]))] := physicalVectorLower[left]-physicalVectorLower[right];
physicalVectorLower[x_] := physicalScalarLower[x];
(* physicalCompileIntegral temporarily memoizes physicalScalarLower over this value. *)
physicalScalarLower[x_] := physicalScalarLowerValue[x];
physicalScalarLowerValue[Inactive[Total][x_List]] := Total[physicalScalarLower/@x];
physicalScalarLowerValue[Inactive[Apply][Times, x_List]] := Times@@(physicalScalarLower/@x);
physicalScalarLowerValue[Inactive[Power][x_, n_]] := physicalScalarLower[x]^physicalScalarLower[n];
physicalScalarLowerValue[Inactive[Abs][x_]] := Abs[physicalScalarLower[x]];
physicalScalarLowerValue[Inactive[Exp][x_]] := Exp[physicalScalarLower[x]];
physicalScalarLowerValue[Inactive[Log][x_]] := Log[physicalScalarLower[x]];
physicalScalarLowerValue[Inactive[Gamma][x_]] := Gamma[physicalScalarLower[x]];
physicalScalarLowerValue[Inactive[BesselJ][n_, x_]] := BesselJ[physicalScalarLower[n],physicalScalarLower[x]];
physicalScalarLowerValue[Inactive[BesselK][n_, x_]] := BesselK[physicalScalarLower[n],physicalScalarLower[x]];
physicalScalarLowerValue[Inactive[HeavisideTheta][x_]] := HeavisideTheta[physicalScalarLower[x]];
physicalScalarLowerValue[Inactive[DiracDelta][x_]] := DiracDelta[physicalScalarLower[x]];
physicalScalarLowerValue[Inactive[DiracDelta][(KeyValuePattern[{"Tensor" -> "MomentumConstraint", "Indices" -> {}, "Arguments" -> {difference_}, "Properties" -> d_Association}]?(RecordQ["Tensor"]))]] :=
  Inactive[DiracDelta][<|"Vector"->physicalVectorLower[difference],
    "Dimension"->physicalScalarLower[algebraSpaceData[d["MomentumSpace"]]["Dimension"]]|>];
physicalScalarLowerValue[Inactive[DiracDelta][(KeyValuePattern[{"Tensor" -> "DirectionDelta", "Indices" -> {}, "Arguments" -> {n_, nbar_, v_}, "Properties" -> d_Association}]?(RecordQ["Tensor"]))]] :=
  DirectionDelta[physicalVectorLower[n],physicalVectorLower[nbar],physicalVectorLower[v],physicalMetricLower[d["MomentumSpace"]]];
physicalScalarLowerValue[(KeyValuePattern[{"ParameterID" -> _, "Declaration" -> d_Association}]?(RecordQ["ScalarParameter"]))] := physicalScalarLower[d["Expression"]];
physicalScalarLowerValue[v:((_?(RecordQ["Momentum"]))|(_?(RecordQ["ExternalVector"])))] := physicalVectorLower[v];
physicalScalarLowerValue[v_?(RecordQ["PositionDifference"])] := physicalVectorLower[v];
physicalScalarLowerValue[g_?(RecordQ["AlgebraSpace"])] := physicalMetricLower[g];
physicalScalarLowerValue[(KeyValuePattern[{"Metric" -> g_, "LeftVector" -> p_, "RightVector" -> q_}]?(RecordQ["ScalarProduct"]))] :=
  Dot[physicalVectorLower[p],physicalMetricLower[g],physicalVectorLower[q]];
physicalScalarLowerValue[(KeyValuePattern[{"PositiveEnergyVector" -> p_}]?(RecordQ["PositiveEnergyTheta"]))] := HeavisideTheta[Indexed[physicalVectorLower[p],1]];
physicalScalarLowerValue[(KeyValuePattern[{"Base" -> b_, "Multiplicity" -> n_, "Prescription" -> (KeyValuePattern[{"BoundarySign" -> s_}]?(RecordQ["PolePrescription"]))}]?(RecordQ["ScalarPropagatorDenominator"]))] :=
  BoundaryValuePower[physicalScalarLower[b],-physicalScalarLower[n],s,1];
physicalScalarLowerValue[(KeyValuePattern[{"Momentum" -> p_, "Mass" -> m_, "Multiplicity" -> n_, "Prescription" -> (KeyValuePattern[{"BoundarySign" -> s_}]?(RecordQ["PolePrescription"]))}]?(RecordQ["PropagatorDenominator"]))] := With[
  {g=FirstArgument@DeleteDuplicates@Cases[p,(KeyValuePattern[{"VectorLabel" -> _, "VectorSpace" -> g_}]?(RecordQ["Momentum"]))|(KeyValuePattern[{"ExternalVector" -> _, "VectorSpace" -> g_, "Declaration" -> _Association}]?(RecordQ["ExternalVector"])):>g,{0,Infinity}]},
  BoundaryValuePower[physicalScalarLower[<|"Metric" -> g, "LeftVector" -> p, "RightVector" -> p|>]-physicalScalarLower[m]^2,-physicalScalarLower[n],s,1]];
physicalScalarLowerValue[tensor:(KeyValuePattern[{"Tensor" -> _, "Indices" -> {}, "Arguments" -> a_List, "Properties" -> d_Association}]?(RecordQ["Tensor"]))] /;
    MemberQ[{"LinearDenominator","ScalarDenominator"},Lookup[tensor["Properties"],"AlgebraRole",None]] :=
  With[{b=If[d["AlgebraRole"]==="LinearDenominator",<|"Metric" -> d["TensorSpace"], "LeftVector" -> ObjectPart[a, 1], "RightVector" -> ObjectPart[a, 2]|>,FirstArgument[a]]},
    BoundaryValuePower[physicalScalarLower[b],1,ObjectPart[Last[a], 1],physicalScalarLower[Lookup[d,"BoundaryWidthWeight",1]]]];
(* The differential is recorded in Integration.Variables; its 2 Pi factors
   already occur in the scalar density and are preserved there exactly once. *)
physicalScalarLowerValue[(KeyValuePattern[{"Tensor" -> _, "Indices" -> {}, "Arguments" -> {_}, "Properties" -> KeyValuePattern["AlgebraRole"->"MomentumMeasure"]}]?(RecordQ["Tensor"]))] := 1;
physicalScalarLowerValue[(KeyValuePattern[{"OnShellMomentum" -> p_, "Mass" -> m_}]?(RecordQ["OnShellDelta"]))] := With[
  {g=FirstArgument@DeleteDuplicates@Cases[p,(KeyValuePattern[{"VectorLabel" -> _, "VectorSpace" -> g_}]?(RecordQ["Momentum"]))|(KeyValuePattern[{"ExternalVector" -> _, "VectorSpace" -> g_, "Declaration" -> _Association}]?(RecordQ["ExternalVector"])):>g,{0,Infinity}]},
  DiracDelta[physicalScalarLower[<|"Metric" -> g, "LeftVector" -> p, "RightVector" -> p|>]-physicalScalarLower[m]^2]];
physicalScalarLowerValue[c_?(RecordQ["CutStateConstraintDelta"])] := physicalConstraintLower[c]["Distribution"];
(* A kernel of the current cut: its external points are numbered after the
   internal ones and enter through the invariants of their directions. *)
physicalScalarLowerValue[(KeyValuePattern[{"CelestialPoints" -> internal_List, "CelestialEdges" -> edges_List,
    "CelestialFourierPoint" -> fourier_, "CelestialFourierScale" -> scale_, "CelestialFourierVector" -> b_,
    "CelestialDirections" -> {n_, nbar_}, "CelestialScaling" -> _}]?(RecordQ["CelestialKernel"]))] := Module[
  {points, external, number, g = physicalMetricLower[ObjectPart[n, 2]], direction, normal, lowered},
  points = Lookup[edges, "EdgePoints"];
  external = SortBy[DeleteDuplicates@Select[Flatten[points, 1], !MemberQ[internal, #] &], physicalVectorLower];
  number = AssociationThread[Join[internal, external], Range[Length[internal] + Length[external]]];
  direction = physicalVectorLower[n];
  normal = physicalVectorLower[nbar];
  lowered = physicalVectorLower /@ external;
  CelestialFourierKernel[
    physicalScalarLower[algebraSpaceData[ObjectPart[b, 2]]["Dimension"]],
    -physicalScalarLower[scale]^2 Dot[physicalVectorLower[b], g, physicalVectorLower[b]],
    {Length[internal], number[fourier]},
    MapThread[Sort[Lookup[number, #1]] ~Join~ {physicalScalarLower[#2]} &, {points, Lookup[edges, "EdgeExponent"]}],
    Dot[normal, g, #]/Dot[direction, g, #] & /@ lowered,
    2 Dot[#[[1]], g, #[[2]]]/(Dot[direction, g, #[[1]]] Dot[direction, g, #[[2]]]) & /@ Subsets[lowered, {2}]]
];
physicalScalarLowerValue[(KeyValuePattern[{"CelestialRemainderOf" -> kernel_}]?(RecordQ["CelestialRemainder"]))] :=
  CelestialFourierRemainder @@ physicalScalarLower[kernel];
physicalScalarLowerValue[x_?AtomQ] /; !AssociationQ[x] := x;
physicalScalarLowerValue[x_Association] := Association@KeyValueMap[physicalScalarLower[#1]->physicalScalarLower[#2]&,x];
physicalScalarLowerValue[x_] := Map[physicalScalarLower,x];

physicalConstraintLower[(KeyValuePattern[{"Mode" -> _, "Projection" -> (KeyValuePattern[{"ProjectionDirection" -> n_}]?(RecordQ["CutStateLightConeProjection"])), "Target" -> t_, "Momenta" -> momenta_List}]?(RecordQ["CutStateConstraintDelta"]))] :=
 Module[{v=physicalVectorLower/@momenta,g=physicalMetricLower[ObjectPart[n, 2]],direction=physicalVectorLower[n],a},
  a=Dot[direction,g,Total[v]];If[t=!=0,a=physicalScalarLower[t]-a];
  <|"Distribution"->DiracDelta[a],"MomentumArgument"->Total[v],"Target"->physicalScalarLower[t],
    "Projection"-><|"Kind"->"LinearFunctional","Vector"->direction,"Metric"->g,"Dimension"->1|>|>];
physicalConstraintLower[(KeyValuePattern[{"Mode" -> _, "Projection" -> (KeyValuePattern[{"TransverseSpace" -> space_}]?(RecordQ["CutStateTransverseProjection"])), "Target" -> t_, "Momenta" -> momenta_List}]?(RecordQ["CutStateConstraintDelta"]))] :=
 Module[{d=algebraSpaceData[space],g,basis,gram,inverse,projector,v,a},
  g=physicalMetricLower[d["ParentSpace"]];
  basis=physicalVectorLower[<|"VectorLabel" -> #, "VectorSpace" -> d["ParentSpace"]|>]&/@d["OrthogonalTo"];
  gram=Table[physicalScalarLower@ReduceLorentzAlgebraIR[<|"Metric" -> d["ParentSpace"], "LeftVector" -> <|"VectorLabel" -> a, "VectorSpace" -> d["ParentSpace"]|>, "RightVector" -> <|"VectorLabel" -> b, "VectorSpace" -> d["ParentSpace"]|>|>],{a,d["OrthogonalTo"]},{b,d["OrthogonalTo"]}];
  inverse=Inverse[gram];
  projector=Inactive[IdentityMatrix][physicalScalarLower[algebraSpaceData[d["ParentSpace"]]["Dimension"]]]-
    Sum[ObjectPart[inverse, i, j] Dot[Inactive[TensorProduct][ObjectPart[basis, i],ObjectPart[basis, j]],g],
      {i,Length[basis]},{j,Length[basis]}];
  v=physicalVectorLower/@momenta;a=Dot[projector,Total[v]];If[t=!=0,a=physicalScalarLower[t]-a];
  <|"Distribution"->Inactive[DiracDelta][<|"Vector"->a,"Dimension"->physicalScalarLower[d["Dimension"]]|>],
    "MomentumArgument"->Total[v],"Target"->physicalScalarLower[t],
    "Projection"-><|"Kind"->"OrthogonalProjection","Matrix"->projector,"Metric"->g,
      "KernelBasis"->basis,"KernelGram"->gram,
      "Dimension"->physicalScalarLower[d["Dimension"]]|>|>];

physicalMomentumConstraintLower[
  Inactive[DiracDelta][(KeyValuePattern[{"Tensor" -> "MomentumConstraint", "Indices" -> {}, "Arguments" -> {difference_}, "Properties" -> d_Association}]?(RecordQ["Tensor"]))],variables_List] := With[
  {dimension=physicalScalarLower[algebraSpaceData[d["MomentumSpace"]]["Dimension"]],
   metric=physicalMetricLower[d["MomentumSpace"]],vector=physicalVectorLower[difference]},
  <|"Distribution"->Inactive[DiracDelta][<|"Vector"->vector,"Dimension"->dimension|>],
    "Variables"->Select[variables,!FreeQ[vector,#]&],"MomentumArgument"->vector,"Target"->0,
    "Projection"-><|"Kind"->"Identity","Matrix"->Inactive[IdentityMatrix][dimension],
      "Metric"->metric,"Dimension"->dimension|>|>
];
physicalParameterData[parameters_List] := Association@Map[
  physicalScalarLower[ObjectPart[#, 2, "Expression"]]->physicalScalarLower@KeyTake[ObjectPart[#, 2],
    {"Domain","Assumptions","MassDimension"}]&,parameters];

physicalGeometryData[source_Association] := Module[{spaces,vectors,metrics,vectorData,directions,d},
  spaces=DeleteDuplicates@Cases[source,(_?(RecordQ["AlgebraSpace"])),{0,Infinity}];
  spaces=FixedPoint[Union[#,Cases[algebraSpaceData/@#,(_?(RecordQ["AlgebraSpace"])),Infinity]]&,spaces];
  spaces=Select[spaces,Lookup[algebraSpaceData[#],"AlgebraKind",None]==="Bilinear"&];
  vectors=DeleteDuplicates@Cases[source,(_?(RecordQ["Momentum"]))|(_?(RecordQ["ExternalVector"])),{0,Infinity}];
  vectors=Union[vectors,Flatten[Function[space,<|"VectorLabel" -> #, "VectorSpace" -> space|>&/@DeleteDuplicates@Flatten[
    Take[#,2]&/@Lookup[algebraSpaceData[space],"BasisScalarProducts",{}],1]]/@spaces,1]];
  metrics=Association@Map[Function[space,d=algebraSpaceData[space];physicalMetricLower[space]->Join[
    physicalScalarLower@KeyTake[d,{"Dimension","Symmetric","Signature","ParentSpace","EuclideanNormFactor"}],
    <|"OrthogonalTo"->(physicalVectorLower[<|"VectorLabel" -> #, "VectorSpace" -> Lookup[d,"ParentSpace",space]|>]&/@Lookup[d,"OrthogonalTo",{}]),
      "GramRules"->Map[Function[row,Dot[physicalVectorLower[<|"VectorLabel" -> ObjectPart[row, 1], "VectorSpace" -> space|>],
        physicalMetricLower[space],physicalVectorLower[<|"VectorLabel" -> ObjectPart[row, 2], "VectorSpace" -> space|>]]->physicalScalarLower[ObjectPart[row, 3]]],
        Lookup[d,"BasisScalarProducts",{}]]|>]],spaces];
  directions=Lookup[source["ConstraintReduction"],"PositiveEnergyProjectionDirections",{}];
  vectorData=Association@Map[Function[v,physicalVectorLower[v]->Join[
    <|"Metric"->physicalMetricLower[ObjectPart[v, 2]],"Domain"->Reals,
      "MassDimension"->If[ExpressionForm[v]==="ExternalVector",ObjectPart[v, 3, "MassDimension"],If[MatchQ[ObjectPart[v, 1],(_?(RecordQ["LightConeDirection"]))],0,1]]|>,
    If[ExpressionForm[v]==="ExternalVector",KeyTake[ObjectPart[v, 3],{"Domain"}],<||>]]],vectors];
  <|"Metrics"->metrics,"Vectors"->vectorData,"FutureDirections"->(physicalVectorLower/@directions)|>];

(* The same records recur across the terms of one integrand: lower each once
   for this integral. Block restores the ordinary definition afterwards. *)
physicalCompileIntegral[data_Association,request_Association] := Block[{physicalScalarLower},
  physicalScalarLower[x_] := physicalScalarLower[x] = physicalScalarLowerValue[x];
  Module[
  {g,p,v,c,e,a,parameters,regulators,identity,residual,momentumConstraints,momentumData},
  g=physicalGeometryData[data];
  parameters={request["Parameters"],request["Regulators"],data["Parameters"]};
  p=physicalParameterData[DeleteDuplicates@Cases[parameters,(_?(RecordQ["ScalarParameter"])),Infinity]];
  v=Map[Function[r,<|"Variable"->physicalVectorLower[ObjectPart[r, 1]],
    "Dimension"->physicalScalarLower[ObjectPart[r, 2]],"Metric"->physicalMetricLower[ObjectPart[r, 1, 2]],
    "Domain"->Reals,"Measure"->"Lebesgue"|>],data["IntegrationVariables"]];
  residual=data["ConstraintReduction"]["ResidualConstraints"];
  c=Map[Function[constraint,With[{lowered=physicalConstraintLower[constraint]},
    Append[lowered,"Variables"->Select[Lookup[v,"Variable",{}],!FreeQ[lowered["Distribution"],#]&]]]],residual];
  momentumConstraints=DeleteDuplicates@Cases[data["Expression"],
    delta:Inactive[DiracDelta][(KeyValuePattern[{"Tensor" -> "MomentumConstraint", "Indices" -> {}, "Arguments" -> {_}, "Properties" -> _Association}]?(RecordQ["Tensor"]))]:>delta,{0,Infinity}];
  momentumData=physicalMomentumConstraintLower[#,Lookup[v,"Variable",{}]]&/@momentumConstraints;
  (* Each constraint distribution of the expression is lowered once, by the
     same rules as its constraint record. *)
  e=physicalScalarLower[data["Expression"]];
  (* Deltas depending only on external parameters stay in the density; they
     do not constrain an integration variable. *)
  c=Select[Join[c,momentumData],#["Variables"]=!={}&];
  regulators=<|"Binding"->data["Provenance"]["RapidityRegulatorBinding"]|>;
  a=physicalScalarLower[physicalParameterAssumptions[<|"Parameters"->parameters,"Regulators"->regulators|>]];
  identity=Hash[data["Provenance"]["CutGraphID"],"SHA256"];
  <|"Expression"->e,"Integration"-><|"Variables"->v,"Dimension"->physicalScalarLower[data["Dimension"]],
      "Measure"->"Lebesgue"|>,"Geometry"->g,"Parameters"->p,"Constraints"->c,
    "Assumptions"->a,
    "AnalyticContext"-><|"Parameters"->Keys[p],"Definitions"->{},"Conditions"->analyticConditionList[a],
      "BranchConventions"->{}|>,
    "Origin"-><|"CutGraphSignature"->identity|>|>
]];

(* Freeze presentation alongside, never inside, mathematical kernels. This is
   the last reader of the model's notation and algebra-space registry. *)
physicalMathematicalPresentation[declarations_Association] := Module[
  {spaces=declarations["Spaces"],parameters,symbols,metrics,geometry},
  parameters=Map[Function[p,Join[
    <|"Expression"->physicalScalarLower[If[ExpressionForm[p]==="ScalarParameter",ObjectPart[p, 2, "Expression"],p]]|>,
    physicalScalarLower@KeyTake[p["Declaration"],{"Domain","Assumptions","MassDimension","Presentation"}]]],declarations["Parameters"]];
  symbols=Map[Function[s,Append[s,"Expression"->If[MatchQ[s["Expression"],(_?(RecordQ["LightConeDirection"]))],
    With[{space=SelectFirst[spaces,!FreeQ[algebraSpaceData[#],s["Expression"]]&]},
      physicalVectorLower[<|"VectorLabel" -> s["Expression"], "VectorSpace" -> space|>]],physicalScalarLower[s["Expression"]]]]],declarations["Symbols"]];
  (* A space's own symbol list is lowered once, with the other symbols above. *)
  metrics=Map[Function[g,Join[<|"Expression"->physicalMetricLower[g]|>,
    KeyDrop[reportPresentation[g],"Symbols"]]],spaces];
  geometry=Map[Function[space,With[{d=algebraSpaceData[space]},
    <|"GramRules"->Map[Function[row,Dot[physicalVectorLower[<|"VectorLabel" -> ObjectPart[row, 1], "VectorSpace" -> space|>],
      physicalMetricLower[space],physicalVectorLower[<|"VectorLabel" -> ObjectPart[row, 2], "VectorSpace" -> space|>]]->physicalScalarLower[ObjectPart[row, 3]]],
      Lookup[d,"BasisScalarProducts",{}]],
      "OrthogonalTo"->(physicalVectorLower[<|"VectorLabel" -> #, "VectorSpace" -> Lookup[d,"ParentSpace",space]|>]&/@Lookup[d,"OrthogonalTo",{}]),
      "EuclideanNormFactor"->physicalScalarLower[Lookup[d,"EuclideanNormFactor",1]]|>]],spaces];
  Join[declarations,<|"Parameters"->parameters,"Symbols"->Join[symbols,metrics],
    "Positions"->physicalScalarLower[declarations["Positions"]],"Spaces"->geometry|>]
];

(* Integral task construction *)
(* The single physical-to-mathematical boundary, at the end of 02. *)
ClearAll[integralTaskFromContract];
integralTaskFromContract[(KeyValuePattern[{"IntegralID" -> id_, "OnShellPhaseSpace" -> data_Association}]?(RecordQ["OnShellPhaseSpace"])),problemID_,request_Association] :=
  <|"IntegralID"->{"MathematicalIntegral",Hash[{problemID,id},"SHA256"]},"Integral"->physicalCompileIntegral[data,request]|>;
