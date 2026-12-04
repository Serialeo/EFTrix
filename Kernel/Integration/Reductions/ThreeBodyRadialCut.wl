(* A homogeneous radial variable with affine cuts on three future shells.
   Each input integral keeps its own binding through the scalar remainder. *)
ClearAll[threeBodyRadialPrepare,threeBodyRadialEvaluate];
DefineIntegralReduction["ThreeBodyRadialCut",<|
  "Structure"-><|"CoordinateRoles"->{"VectorIntegration"}|>,"Priority"->-15,
  "Prepare"->threeBodyRadialPrepare,"Evaluate"->threeBodyRadialEvaluate|>];

threeBodyRadialPrepare[input_Association,_Association] := Module[{chart=threeBodyRadialChart[input]},
  If[chart===None,Return[None]];
  <|"Chart"->chart,"Integral"->KeyDrop[input,{"Expression","IntegralBinding","IntegralBindings"}]|>
];

threeBodyRadialEvaluate[prepared_Association] := With[{data=prepared["Integral"]},
  IntegralReductionRemainder[Join[data,<|
    "Integration"->Append[data["Integration"],"Variables"->{}],"Constraints"->{},
    "Expression"->threeBodyRadialIntegral[prepared["Chart"]],"AnalyticDomain"->{}|>]]];
