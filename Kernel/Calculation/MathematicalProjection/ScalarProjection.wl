(* Assembly ends physical notation here. No family construction or integral
   evaluation occurs in this compiler. Geometry and measures are explicit. *)
ClearAll[physicalScalarLower,physicalVectorLower,physicalMetricLower,
  physicalConstraintLower,physicalGeometryData,
  physicalCompileIntegral,physicalParameterData];
physicalMetricLower[space_IRAlgebraSpace] :=
  Symbol["EFTrix`Mathematics`Metrics`g"<>IntegerString[Hash[space,"SHA256"],36]];
physicalVectorLower[v:(_IRMomentum|_IRExternalVector)] :=
  Symbol["EFTrix`Mathematics`Vectors`v"<>IntegerString[Hash[v,"SHA256"],36]];
physicalVectorLower[IRSum[x_List]] := Total[physicalVectorLower/@x];
physicalVectorLower[IRProduct[x_List]] := Times@@(physicalVectorLower/@x);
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
physicalScalarLower[IRScalarParameter[_,d_Association]] := physicalScalarLower[d["Expression"]];
physicalScalarLower[v:(_IRMomentum|_IRExternalVector)] := physicalVectorLower[v];
physicalScalarLower[g_IRAlgebraSpace] := physicalMetricLower[g];
physicalScalarLower[IRScalarProduct[g_,p_,q_]] :=
  Dot[physicalVectorLower[p],physicalMetricLower[g],physicalVectorLower[q]];
physicalScalarLower[IRPositiveEnergyTheta[p_]] := HeavisideTheta[Indexed[physicalVectorLower[p],1]];
physicalScalarLower[IRScalarPropagatorDenominator[b_,n_,IRPolePrescription[s_]]] :=
  BoundaryValuePower[physicalScalarLower[b],-n,s,1];
physicalScalarLower[IRPropagatorDenominator[p_,m_,n_,IRPolePrescription[s_]]] := With[
  {g=First@DeleteDuplicates@Cases[p,IRMomentum[_,g_]|IRExternalVector[_,g_,_Association]:>g,{0,Infinity}]},
  BoundaryValuePower[physicalScalarLower[IRScalarProduct[g,p,p]]-physicalScalarLower[m]^2,-n,s,1]];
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
 Module[{d=algebraSpaceData[space],g,basis,gram,projector,v,a},
  g=physicalMetricLower[d["ParentSpace"]];
  basis=physicalVectorLower[IRMomentum[#,d["ParentSpace"]]]&/@d["OrthogonalTo"];
  gram=Table[physicalScalarLower@ReduceLorentzAlgebraIR[IRScalarProduct[d["ParentSpace"],
    IRMomentum[a,d["ParentSpace"]],IRMomentum[b,d["ParentSpace"]]]],{a,d["OrthogonalTo"]},{b,d["OrthogonalTo"]}];
  projector=Inactive[IdentityMatrix][physicalScalarLower[algebraSpaceData[d["ParentSpace"]]["Dimension"]]]-
    Sum[Inverse[gram][[i,j]] Dot[Inactive[TensorProduct][basis[[i]],basis[[j]]],g],
      {i,Length[basis]},{j,Length[basis]}];
  v=physicalVectorLower/@momenta;a=Dot[projector,Total[v]];If[t=!=0,a=physicalScalarLower[t]-a];
  <|"Distribution"->VectorDelta[a,physicalScalarLower[d["Dimension"]]],"Variables"->v,"Target"->physicalScalarLower[t],
    "Projection"-><|"Kind"->"OrthogonalProjection","Matrix"->projector,"Metric"->g,
      "SubspaceMetric"->physicalMetricLower[space],"KernelBasis"->basis,"KernelGram"->gram,
      "Dimension"->physicalScalarLower[d["Dimension"]]|>|>];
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
      "MassDimension"->If[Head[v]===IRExternalVector,v[[3,"MassDimension"]],If[MatchQ[v[[1]],_IRLightConeDirection],0,1]],
      "FutureDirected"->MemberQ[directions,v]|>,
    If[Head[v]===IRExternalVector,KeyTake[v[[3]],{"Domain","GeometricRole"}],<||>]]],vectors];
  <|"Metrics"->metrics,"Vectors"->vectorData,"FutureDirections"->(physicalVectorLower/@directions)|>];

physicalCompileIntegral[data_Association,request_Association] := Module[
  {g,p,v,c,e,a,parameters,regulators,identity},
  g=physicalGeometryData[data];
  parameters={request["Parameters"],request["Regulators"],data["Parameters"]};
  p=physicalParameterData[DeleteDuplicates@Cases[parameters,_IRScalarParameter,Infinity]];
  v=Map[Function[r,<|"Variable"->physicalVectorLower[r[[1]]],
    "Dimension"->physicalScalarLower[r[[2]]],"Metric"->physicalMetricLower[r[[1,2]]],
    "Domain"->Reals,"Measure"->"Lebesgue"|>],data["IntegrationVariables"]];
  c=physicalConstraintLower/@data["ConstraintReduction"]["ResidualConstraints"];
  e=physicalScalarLower[data["Expression"]];
  regulators=<|"Binding"->data["Provenance"]["RapidityRegulatorBinding"]|>;
  a=physicalScalarLower[physicalParameterAssumptions[<|"Parameters"->parameters,"Regulators"->regulators|>]];
  identity=Hash[data["Provenance"]["CutGraphID"],"SHA256"];
  <|"Expression"->e,"Integration"-><|"Variables"->v,"Dimension"->physicalScalarLower[data["Dimension"]],
      "Measure"->"Lebesgue"|>,"Geometry"->g,"Parameters"->p,"Constraints"->c,
    "Assumptions"->a,
    "AnalyticContext"-><|"Parameters"->Keys[p],"Definitions"->{},"Conditions"->analyticConditionList[a],
      "BranchConventions"->{}|>,
    "Origin"-><|"CutGraphSignature"->identity,"ContributionMetadata"->data["ContributionMetadata"],
      "BasisEdges"-><|"Cut"->(First/@data["CutMomentumBasis"]),"T"->(First/@data["TLoopMomentumBasis"]),
        "AntiT"->(First/@data["AntiTLoopMomentumBasis"])|>|>|>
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
