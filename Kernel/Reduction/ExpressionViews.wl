(* Read-only mathematical payloads. No backend loading, integration, series,
   source selection or mutation. Domain/support/measure witnesses stay on the
   validated source object; no factor is multiplied into the payload again. *)
ClearAll[mathematicalViewSpec, MathematicalExpressionView];
mathematicalViewSpec[IRDeclaredIntegral] := {ValidateIRDeclaredIntegral, {3}};
mathematicalViewSpec[IntegralTaskIR] := {ValidateIntegralTaskIR, {2,"Expression"}};
mathematicalViewSpec[BareIntegrandIR] := {ValidateBareIntegrandIR, {2,"Expression"}};
mathematicalViewSpec[PhaseSpaceParameterizationIR] :=
  {ValidatePhaseSpaceParameterizationIR, {2,"Integral",3}};
mathematicalViewSpec[TransverseFourierReductionIR] :=
  {ValidateTransverseFourierReductionIR, {2,"Integral",3}};
mathematicalViewSpec[CoupledTransverseRepresentationIR] :=
  {ValidateCoupledTransverseRepresentationIR, {2,"Integral",3}};
mathematicalViewSpec[RadialBesselReductionIR] :=
  {ValidateRadialBesselReductionIR, {2,"Expression"}};
mathematicalViewSpec[ScalarEndpointParameterizationIR] :=
  {ValidateScalarEndpointParameterizationIR, {2,"Integral",3}};
mathematicalViewSpec[LightConeScalarKernelIR] :=
  {ValidateLightConeScalarKernelIR, {2,"Expression"}};
mathematicalViewSpec[LoopIntegratedCutKernelIR] :=
  {ValidateLoopIntegratedCutKernelIR, {2,"Expression"}};
mathematicalViewSpec[AnalyticIntegralEvaluationIR] :=
  {ValidateAnalyticIntegralEvaluationIR, {2,"Expression"}};
mathematicalViewSpec[BareMatrixElementIR] :=
  {ValidateBareMatrixElementIR, {2,"Expression"}};
mathematicalViewSpec[IBPFamilyProjectionIR] :=
  {ValidateIBPFamilyProjectionIR, {2,"IntegralCombination"}};
mathematicalViewSpec[IBPMasterEvaluationIR] :=
  {ValidateIBPMasterEvaluationIR, {2,"SourceIntegratedExpression"}};
mathematicalViewSpec[ExpansionStageIR] :=
  {ValidateExpansionStageIR, {2,"Expression"}};
mathematicalViewSpec[ExpressionExpansionIR] :=
  {ValidateExpressionExpansionIR, {2,"Expression"}};
mathematicalViewSpec[_] := None;

MathematicalExpressionView[
  _ExpressionExpansionAtlasIR
] := Failure[
  "ExpressionExpansionAtlasHasNoSingleMathematicalExpression",
  <|"Accessor"->"ExpansionChartExpression"|>
];

MathematicalExpressionView[object_] := Module[{spec, checked, result},
  spec=mathematicalViewSpec[Head[object]];
  If[spec===None, Return[object]];
  checked=spec[[1]][object];
  If[FailureQ[checked], Return[checked]];
  If[!SameQ[checked,object], Return[Failure["ExpressionViewValidationUnresolved",
    <|"ObjectHead"->Head[object]|>]]];
  result=Quiet@Check[Extract[object,spec[[2]]],$Failed];
  If[result===$Failed,Failure["ExpressionViewPayloadMissing",
    <|"ObjectHead"->Head[object],"Path"->spec[[2]]|>],result]
];
