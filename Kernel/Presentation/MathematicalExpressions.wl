(* Read-only mathematical payloads. No backend loading, integration, series,
   source selection or mutation. Domain/support/measure witnesses stay on the
   validated source object; no factor is multiplied into the payload again. *)
ClearAll[mathematicalViewSpec, MathematicalExpressionView];
mathematicalViewSpec[IRDeclaredIntegral] := {3};
mathematicalViewSpec[IntegralTaskIR | BareIntegrandIR | CutPhaseSpaceIntegrandIR |
    RadialBesselReductionIR | LightConeScalarKernelIR | LoopIntegratedCutKernelIR |
    FamilyIntegralEvaluationIR | BareIntegralEvaluationIR | BareMatrixElementIR] := {2,"Expression"};
mathematicalViewSpec[PhaseSpaceParameterizationIR | TransverseFourierReductionIR |
    CoupledTransverseRepresentationIR | ScalarEndpointParameterizationIR] := {2,"Integral",3};
mathematicalViewSpec[IBPFamilyProjectionIR] := {2,"IntegralCombination"};
mathematicalViewSpec[IBPSourceEvaluationIR] := {2,"SourceIntegratedExpression"};
mathematicalViewSpec[_] := None;

(* Reading a payload cannot audit or rebuild the transformation that produced
   it. Public transformation constructors and explicit Validate... calls own
   that obligation. Check just the representation needed to extract it. *)
MathematicalExpressionView[object_BareMatrixElementResult] := Module[{bare=BareMatrixElementValue[object]},
  If[FailureQ[bare],bare,MathematicalExpressionView[bare]]
];
MathematicalExpressionView[object_] := Module[{path,result},
  path=mathematicalViewSpec[Head[object]];
  If[path===None,Return[object,Module]];
  If[Length[path] > 1 && (Length[object]=!=2 || !AssociationQ[object[[2]]]),
    Return[Failure["InvalidExpressionViewObject",<|"ObjectHead"->Head[object]|>],Module]];
  If[Length[path]===3 &&
      !MatchQ[Lookup[object[[2]],"Integral",None],_IRDeclaredIntegral],
    Return[Failure["ExpressionViewIntegralPayloadRequired",<|"ObjectHead"->Head[object]|>],Module]];
  result=Quiet@Check[Extract[object,path],$Failed];
  If[result===$Failed || MissingQ[result],
    Failure["ExpressionViewPayloadMissing",<|"ObjectHead"->Head[object],"Path"->path|>],
    result]
];
