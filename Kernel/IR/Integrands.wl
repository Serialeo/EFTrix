(* Atomic momentum-space bare integrand: accessors used by the assembly and
   cut phase-space stages. *)

ClearAll[
  bareIntegrandFailure,
  bareIntegrandRealizationKeyQ,
  bareIntegrandCutMeasure
];
Clear[CutMeasurePhaseSpaceFactors];

bareIntegrandFailure[tag_, data_Association] := Failure[tag, data];

bareIntegrandRealizationKeyQ[key_] :=
  MatchQ[
    key,
    {
      _,
      {"SourceChoices", _List},
      {"BulkVertexChoices", _List},
      {"VirtualEdgeChoices", _List}
    }
  ] &&
    FreeQ[key, _Failure | $Failed | _Missing];

bareIntegrandCutMeasure[records_List] := IRProduct[
  Lookup[records, "Measure", {}]
];

CutMeasurePhaseSpaceFactors[records_List] :=
  Cases[Lookup[records, "Measure"], factor_IRCutPhaseSpaceFactor :> factor, Infinity];
