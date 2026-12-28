(* Four massless particles of fixed total momentum: Euler integrals of
   positive polynomials, taken before a reduction to master integrals
   (Kernel/Mathematics/Kinematics/DecayCut.wl). *)
ClearAll[decayCutPrepare,decayCutEvaluate];
DefineIntegralReduction["DecayCut",<|
  "Structure"-><|"CoordinateRoles"->{"VectorIntegration"}|>,"Priority"->-60,
  "Prepare"->decayCutPrepare,"Evaluate"->decayCutEvaluate|>];
decayCutPrepare[input_Association,context_Association] := With[{data=decayCutData[input]},
  If[data===None,None,<|"Data"->data,"OrderedLimits"->Lookup[context,"OrderedLimits",{}],"Integral"->KeyDrop[input,{"Expression","IntegralBinding","IntegralBindings"}]|>]];
decayCutEvaluate[prepared_Association] := With[{data=prepared["Integral"],value=decayCutValue[prepared["Data"],prepared["OrderedLimits"]]},
  If[value===None,Failure["DecayCutFormUnsupported",<||>],
    IntegralReductionRemainder[Join[data,<|"Integration"->Append[data["Integration"],"Variables"->{}],"Constraints"->{},
      "Expression"->value,"AnalyticDomain"->{}|>]]]];
