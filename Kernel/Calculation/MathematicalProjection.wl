(* The stage-02 physical-to-mathematical compiler. No integral evaluation. *)

(* Coefficient expressions *)
(* Physical-to-mathematical coefficient expression conversion. This boundary
   is consumed before native coefficient-domain classification. *)

ClearAll[coefficientDomainToOrdinary];

coefficientDomainToOrdinary[IRScalar[value_]] := value;

coefficientDomainToOrdinary[IRSum[terms_List]] := Module[{converted},
  converted = coefficientDomainToOrdinary /@ terms;
  If[AnyTrue[converted, MissingQ], Missing["Unsupported"], Total[converted]]
];

coefficientDomainToOrdinary[IRProduct[factors_List]] := Module[{converted},
  converted = coefficientDomainToOrdinary /@ factors;
  If[AnyTrue[converted, MissingQ], Missing["Unsupported"], Times @@ converted]
];

coefficientDomainToOrdinary[IRPower[base_, exponent_]] := Module[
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
  converted = coefficientDomainToOrdinary /@ (List @@ value);
  If[AnyTrue[converted, MissingQ], Missing["Unsupported"], Total[converted]]
];

coefficientDomainToOrdinary[value_Times] := Module[{converted},
  converted = coefficientDomainToOrdinary /@ (List @@ value);
  If[AnyTrue[converted, MissingQ], Missing["Unsupported"], Times @@ converted]
];

coefficientDomainToOrdinary[value_Power] := Module[
  {convertedBase, convertedExponent},
  convertedBase = coefficientDomainToOrdinary[value[[1]]];
  convertedExponent = coefficientDomainToOrdinary[value[[2]]];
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

physicalCombineVectorTerms[terms_List] := Module[{groups},
  groups = GatherBy[terms, First];
  DeleteCases[
    ({#[[1, 1]], Expand[Total[#[[All, 2]]]]} &) /@ groups,
    {_, 0}
  ]
];

physicalVectorTerms[expression_, loop_] := Module[
  {factors, vectorPositions, scalar, converted, nested},
  Which[
    SameQ[expression, IRScalar[0]], {},
    MatchQ[expression, _IRMomentum | _IRExternalVector], {{expression, 1}},
    MatchQ[expression, IRSum[_List]],
      nested = physicalVectorTerms[#, loop] & /@ expression[[1]];
      If[AnyTrue[nested, FailureQ], SelectFirst[nested, FailureQ],
        physicalCombineVectorTerms[Flatten[nested, 1]]],
    MatchQ[expression, IRProduct[_List]],
      factors = expression[[1]];
      vectorPositions = Select[Range[Length[factors]], ! FreeQ[factors[[#]], _IRMomentum | _IRExternalVector] &];
      If[Length[vectorPositions] =!= 1,
        Return[Failure[
          "IBPProjectionNonlinearMomentumExpression",
          <|"Expression" -> HoldForm[expression]|>
        ]]
      ];
      scalar = canonicalizeIRProduct[Delete[factors, First[vectorPositions]]];
      scalar = Quiet@Check[ReduceAlgebraIR[scalar], scalar];
      converted = coefficientDomainToOrdinary[scalar];
      If[MissingQ[converted],
        Return[Failure[
          "IBPProjectionMomentumCoefficientUnsupported",
          <|"Coefficient" -> scalar|>
        ]]
      ];
      nested = physicalVectorTerms[factors[[First[vectorPositions]]], loop];
      If[FailureQ[nested], nested,
        physicalCombineVectorTerms[({#[[1]], Expand[converted #[[2]]]} &) /@ nested]],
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
  parameter_IRScalarParameter :> parameter,
  Infinity
];

physicalParameterAssumptions[source_Association] := Module[
  {declarations, assumptions, explicitAssumptions, binding,
   bindingAssumptions = {}},
  declarations = physicalParameterDeclarations[source];
  assumptions = Flatten@Map[
    Function[parameter,
      With[{data = parameter[[2]], scalar = parameter[[2, "Expression", 1]]},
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
  If[MatchQ[binding, RapidityRegulatorBinding[_, _Association]],
    bindingAssumptions = Join[
      {Element[binding[[2, "Scale"]], binding[[2, "ScaleDomain"]]]},
      binding[[2, "ScaleAssumptions"]]
    ]
  ];
  assumptions = Join[assumptions, bindingAssumptions];
  assumptions = FixedPoint[
    Flatten[Replace[#, condition_And :> List @@ condition, {1}], 1] &,
    assumptions
  ];
  assumptions = DeleteDuplicates[assumptions];
  If[assumptions === {}, True, And @@ assumptions]
];

(* Geometry, constraints, scalar lowering and presentation *)
(* Assembly ends physical notation here. No family construction or integral
   evaluation occurs in this compiler. Geometry and measures are explicit. *)
ClearAll[physicalScalarLower,physicalVectorLower,physicalMetricLower,
  physicalConstraintLower,physicalMomentumConstraintLower,physicalGeometryData,
  physicalCompileIntegral,physicalParameterData];
physicalMetricLower[space_IRAlgebraSpace] :=
  Symbol["EFTrix`Mathematics`Metrics`g"<>IntegerString[Hash[space,"SHA256"],36]];
physicalVectorLower[v_IRMomentum] :=
  Symbol["EFTrix`Mathematics`Vectors`v"<>IntegerString[Hash[v,"SHA256"],36]];
physicalVectorLower[IRExternalVector[id_,space_,_Association]] :=
  Symbol["EFTrix`Mathematics`Vectors`v"<>IntegerString[Hash[{IRExternalVector,id,space},"SHA256"],36]];
physicalVectorLower[IRSum[x_List]] := Total[physicalVectorLower/@x];
physicalVectorLower[IRProduct[x_List]] := Times@@(physicalVectorLower/@x);
physicalVectorLower[IRPositionDifference[left_,right_]] := physicalVectorLower[left]-physicalVectorLower[right];
physicalVectorLower[IRScalar[x_]] := physicalScalarLower[x];
physicalVectorLower[x_] := physicalScalarLower[x];
physicalScalarLower[IRScalar[x_]] := physicalScalarLower[x];
physicalScalarLower[IRSum[x_List]] := Total[physicalScalarLower/@x];
physicalScalarLower[IRProduct[x_List]] := Times@@(physicalScalarLower/@x);
physicalScalarLower[IRPower[x_,n_]] := physicalScalarLower[x]^physicalScalarLower[n];
physicalScalarLower[IRAbs[x_]] := Abs[physicalScalarLower[x]];
physicalScalarLower[IRExp[x_]] := Exp[physicalScalarLower[x]];
physicalScalarLower[IRLog[x_]] := Log[physicalScalarLower[x]];
physicalScalarLower[IRGamma[x_]] := Gamma[physicalScalarLower[x]];
physicalScalarLower[IRBesselJ[n_,x_]] := BesselJ[physicalScalarLower[n],physicalScalarLower[x]];
physicalScalarLower[IRBesselK[n_,x_]] := BesselK[physicalScalarLower[n],physicalScalarLower[x]];
physicalScalarLower[IRTheta[x_]] := HeavisideTheta[physicalScalarLower[x]];
physicalScalarLower[IRDelta[x_]] := DiracDelta[physicalScalarLower[x]];
physicalScalarLower[IRDelta[IRTensor["MomentumConstraint",{},{difference_},d_Association]]] :=
  VectorDelta[physicalVectorLower[difference],
    physicalScalarLower[algebraSpaceData[d["MomentumSpace"]]["Dimension"]]];
physicalScalarLower[IRScalarParameter[_,d_Association]] := physicalScalarLower[d["Expression"]];
physicalScalarLower[v:(_IRMomentum|_IRExternalVector)] := physicalVectorLower[v];
physicalScalarLower[v_IRPositionDifference] := physicalVectorLower[v];
physicalScalarLower[g_IRAlgebraSpace] := physicalMetricLower[g];
physicalScalarLower[IRScalarProduct[g_,p_,q_]] :=
  Dot[physicalVectorLower[p],physicalMetricLower[g],physicalVectorLower[q]];
physicalScalarLower[IRPositiveEnergyTheta[p_]] := HeavisideTheta[Indexed[physicalVectorLower[p],1]];
physicalScalarLower[IRScalarPropagatorDenominator[b_,n_,IRPolePrescription[s_]]] :=
  BoundaryValuePower[physicalScalarLower[b],-physicalScalarLower[n],s,1];
physicalScalarLower[IRPropagatorDenominator[p_,m_,n_,IRPolePrescription[s_]]] := With[
  {g=First@DeleteDuplicates@Cases[p,IRMomentum[_,g_]|IRExternalVector[_,g_,_Association]:>g,{0,Infinity}]},
  BoundaryValuePower[physicalScalarLower[IRScalarProduct[g,p,p]]-physicalScalarLower[m]^2,-physicalScalarLower[n],s,1]];
physicalScalarLower[IRTensor[_,{},a_List,d_Association]] /;
    MemberQ[{"LinearDenominator","ScalarDenominator"},Lookup[d,"AlgebraRole",None]] :=
  With[{b=If[d["AlgebraRole"]==="LinearDenominator",IRScalarProduct[d["TensorSpace"],a[[1]],a[[2]]],First[a]]},
    BoundaryValuePower[physicalScalarLower[b],1,Last[a][[1]],physicalScalarLower[Lookup[d,"BoundaryWidthWeight",1]]]];
(* The differential is recorded in Integration.Variables; its 2 Pi factors
   already occur in the scalar density and are preserved there exactly once. *)
physicalScalarLower[IRTensor[_,{},{_},KeyValuePattern["AlgebraRole"->"MomentumMeasure"]]] := 1;
physicalScalarLower[IROnShellDelta[p_,m_]] := With[
  {g=First@DeleteDuplicates@Cases[p,IRMomentum[_,g_]|IRExternalVector[_,g_,_Association]:>g,{0,Infinity}]},
  DiracDelta[physicalScalarLower[IRScalarProduct[g,p,p]]-physicalScalarLower[m]^2]];
physicalScalarLower[c_IRCutStateConstraintDelta] := physicalConstraintLower[c]["Distribution"];
physicalScalarLower[x_?AtomQ] /; !AssociationQ[x] := x;
physicalScalarLower[x_Association] := Association@KeyValueMap[physicalScalarLower[#1]->physicalScalarLower[#2]&,x];
physicalScalarLower[x_] := Map[physicalScalarLower,x];

physicalConstraintLower[IRCutStateConstraintDelta[_,CutStateLightConeProjection[n_],t_,momenta_List]] :=
 Module[{v=physicalVectorLower/@momenta,g=physicalMetricLower[n[[2]]],direction=physicalVectorLower[n],a},
  a=Dot[direction,g,Total[v]];If[t=!=0,a=physicalScalarLower[t]-a];
  <|"Distribution"->DiracDelta[a],"Variables"->v,"Target"->physicalScalarLower[t],
    "Projection"-><|"Kind"->"LinearFunctional","Vector"->direction,"Metric"->g,"Dimension"->1|>|>];
physicalConstraintLower[IRCutStateConstraintDelta[_,CutStateTransverseProjection[space_],t_,momenta_List]] :=
 Module[{d=algebraSpaceData[space],g,basis,gram,inverse,projector,v,a},
  g=physicalMetricLower[d["ParentSpace"]];
  basis=physicalVectorLower[IRMomentum[#,d["ParentSpace"]]]&/@d["OrthogonalTo"];
  gram=Table[physicalScalarLower@ReduceLorentzAlgebraIR[IRScalarProduct[d["ParentSpace"],
    IRMomentum[a,d["ParentSpace"]],IRMomentum[b,d["ParentSpace"]]]],{a,d["OrthogonalTo"]},{b,d["OrthogonalTo"]}];
  inverse=Inverse[gram];
  projector=Inactive[IdentityMatrix][physicalScalarLower[algebraSpaceData[d["ParentSpace"]]["Dimension"]]]-
    Sum[inverse[[i,j]] Dot[Inactive[TensorProduct][basis[[i]],basis[[j]]],g],
      {i,Length[basis]},{j,Length[basis]}];
  v=physicalVectorLower/@momenta;a=Dot[projector,Total[v]];If[t=!=0,a=physicalScalarLower[t]-a];
  <|"Distribution"->VectorDelta[a,physicalScalarLower[d["Dimension"]]],"Variables"->v,"Target"->physicalScalarLower[t],
    "Projection"-><|"Kind"->"OrthogonalProjection","Matrix"->projector,"Metric"->g,
      "KernelBasis"->basis,"KernelGram"->gram,
      "Dimension"->physicalScalarLower[d["Dimension"]]|>|>];

physicalMomentumConstraintLower[
  IRDelta[IRTensor["MomentumConstraint",{},{difference_},d_Association]],variables_List] := With[
  {dimension=physicalScalarLower[algebraSpaceData[d["MomentumSpace"]]["Dimension"]],
   metric=physicalMetricLower[d["MomentumSpace"]],vector=physicalVectorLower[difference]},
  <|"Distribution"->VectorDelta[vector,dimension],
    "Variables"->Select[variables,!FreeQ[vector,#]&],"Target"->0,
    "Projection"-><|"Kind"->"Identity","Matrix"->Inactive[IdentityMatrix][dimension],
      "Metric"->metric,"Dimension"->dimension|>|>
];
physicalParameterData[parameters_List] := Association@Map[
  physicalScalarLower[#[[2,"Expression"]]]->physicalScalarLower@KeyTake[#[[2]],
    {"Domain","Assumptions","MassDimension"}]&,parameters];

physicalGeometryData[source_Association] := Module[{spaces,vectors,metrics,vectorData,directions,d},
  spaces=DeleteDuplicates@Cases[source,_IRAlgebraSpace,{0,Infinity}];
  spaces=FixedPoint[Union[#,Cases[algebraSpaceData/@#,_IRAlgebraSpace,Infinity]]&,spaces];
  spaces=Select[spaces,Lookup[algebraSpaceData[#],"AlgebraKind",None]==="Bilinear"&];
  vectors=DeleteDuplicates@Cases[source,_IRMomentum|_IRExternalVector,{0,Infinity}];
  vectors=Union[vectors,Flatten[Function[space,IRMomentum[#,space]&/@DeleteDuplicates@Flatten[
    Take[#,2]&/@Lookup[algebraSpaceData[space],"BasisScalarProducts",{}],1]]/@spaces,1]];
  metrics=Association@Map[Function[space,d=algebraSpaceData[space];physicalMetricLower[space]->Join[
    physicalScalarLower@KeyTake[d,{"Dimension","Symmetric","Signature","ParentSpace","EuclideanNormFactor"}],
    <|"OrthogonalTo"->(physicalVectorLower[IRMomentum[#,Lookup[d,"ParentSpace",space]]]&/@Lookup[d,"OrthogonalTo",{}]),
      "GramRules"->Map[Function[row,Dot[physicalVectorLower[IRMomentum[row[[1]],space]],
        physicalMetricLower[space],physicalVectorLower[IRMomentum[row[[2]],space]]]->physicalScalarLower[row[[3]]]],
        Lookup[d,"BasisScalarProducts",{}]]|>]],spaces];
  directions=Lookup[source["ConstraintReduction"],"PositiveEnergyProjectionDirections",{}];
  vectorData=Association@Map[Function[v,physicalVectorLower[v]->Join[
    <|"Metric"->physicalMetricLower[v[[2]]],"Domain"->Reals,
      "MassDimension"->If[Head[v]===IRExternalVector,v[[3,"MassDimension"]],If[MatchQ[v[[1]],_IRLightConeDirection],0,1]]|>,
    If[Head[v]===IRExternalVector,KeyTake[v[[3]],{"Domain"}],<||>]]],vectors];
  <|"Metrics"->metrics,"Vectors"->vectorData,"FutureDirections"->(physicalVectorLower/@directions)|>];

physicalCompileIntegral[data_Association,request_Association] := Module[
  {g,p,v,c,e,a,parameters,regulators,identity,residual,momentumConstraints,momentumData},
  g=physicalGeometryData[data];
  parameters={request["Parameters"],request["Regulators"],data["Parameters"]};
  p=physicalParameterData[DeleteDuplicates@Cases[parameters,_IRScalarParameter,Infinity]];
  v=Map[Function[r,<|"Variable"->physicalVectorLower[r[[1]]],
    "Dimension"->physicalScalarLower[r[[2]]],"Metric"->physicalMetricLower[r[[1,2]]],
    "Domain"->Reals,"Measure"->"Lebesgue"|>],data["IntegrationVariables"]];
  residual=data["ConstraintReduction"]["ResidualConstraints"];
  c=physicalConstraintLower/@residual;
  momentumConstraints=DeleteDuplicates@Cases[data["Expression"],
    delta:IRDelta[IRTensor["MomentumConstraint",{},{_},_Association]]:>delta,{0,Infinity}];
  momentumData=physicalMomentumConstraintLower[#,Lookup[v,"Variable",{}]]&/@momentumConstraints;
  e=physicalScalarLower[data["Expression"]/.Join[
    Thread[residual->Lookup[c,"Distribution",{}]],
    Thread[momentumConstraints->Lookup[momentumData,"Distribution",{}]]]];
  c=Join[c,momentumData];
  regulators=<|"Binding"->data["Provenance"]["RapidityRegulatorBinding"]|>;
  a=physicalScalarLower[physicalParameterAssumptions[<|"Parameters"->parameters,"Regulators"->regulators|>]];
  identity=Hash[data["Provenance"]["CutGraphID"],"SHA256"];
  <|"Expression"->e,"Integration"-><|"Variables"->v,"Dimension"->physicalScalarLower[data["Dimension"]],
      "Measure"->"Lebesgue"|>,"Geometry"->g,"Parameters"->p,"Constraints"->c,
    "Assumptions"->a,
    "AnalyticContext"-><|"Parameters"->Keys[p],"Definitions"->{},"Conditions"->analyticConditionList[a],
      "BranchConventions"->{}|>,
    "Origin"-><|"CutGraphSignature"->identity|>|>
];

(* Freeze presentation alongside, never inside, mathematical kernels. This is
   the last reader of the model's notation and algebra-space registry. *)
physicalMathematicalPresentation[declarations_Association] := Module[
  {spaces=declarations["Spaces"],parameters,symbols,metrics,geometry},
  parameters=Map[Function[p,Join[
    <|"Expression"->physicalScalarLower[If[Head[p]===IRScalarParameter,p[[2,"Expression"]],p]]|>,
    physicalScalarLower@KeyTake[Last[p],{"Domain","Assumptions","MassDimension","Presentation"}]]],declarations["Parameters"]];
  symbols=Map[Function[s,Append[s,"Expression"->If[MatchQ[s["Expression"],_IRLightConeDirection],
    With[{space=SelectFirst[spaces,!FreeQ[algebraSpaceData[#],s["Expression"]]&]},
      physicalVectorLower[IRMomentum[s["Expression"],space]]],physicalScalarLower[s["Expression"]]]]],declarations["Symbols"]];
  (* A space's own symbol list is lowered once, with the other symbols above. *)
  metrics=Map[Function[g,Join[<|"Expression"->physicalMetricLower[g]|>,
    KeyDrop[reportPresentation[g],"Symbols"]]],spaces];
  geometry=Map[Function[space,With[{d=algebraSpaceData[space]},
    <|"GramRules"->Map[Function[row,Dot[physicalVectorLower[IRMomentum[row[[1]],space]],
      physicalMetricLower[space],physicalVectorLower[IRMomentum[row[[2]],space]]]->physicalScalarLower[row[[3]]]],
      Lookup[d,"BasisScalarProducts",{}]],
      "OrthogonalTo"->(physicalVectorLower[IRMomentum[#,Lookup[d,"ParentSpace",space]]]&/@Lookup[d,"OrthogonalTo",{}]),
      "EuclideanNormFactor"->physicalScalarLower[Lookup[d,"EuclideanNormFactor",1]]|>]],spaces];
  Join[declarations,<|"Parameters"->parameters,"Symbols"->Join[symbols,metrics],
    "Positions"->physicalScalarLower[declarations["Positions"]],"Spaces"->geometry|>]
];

(* Integral task construction *)
(* The single physical-to-mathematical boundary, at the end of 02. *)
ClearAll[integralTaskFromContract];
integralTaskFromContract[OnShellPhaseSpaceIR[id_,data_Association],problemID_,request_Association] :=
  MathematicalIntegral[{"MathematicalIntegral",Hash[{problemID,id},"SHA256"]},physicalCompileIntegral[data,request]];
