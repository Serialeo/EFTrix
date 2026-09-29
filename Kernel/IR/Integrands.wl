(* Measure factors consumed by bare assembly and cut phase-space materialization. *)
ClearAll[bareIntegrandCutMeasure, CutMeasurePhaseSpaceFactors];

bareIntegrandCutMeasure[records_List] := IRProduct[
  Lookup[records, "Measure", {}]
];

CutMeasurePhaseSpaceFactors[records_List] :=
  Cases[Lookup[records, "Measure"], factor_IRCutPhaseSpaceFactor :> factor, Infinity];
