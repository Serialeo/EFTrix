(* A measurement acts on cut-state kernels as a sum of scalar weights: every
   term of its expanded sum multiplies the kernels. *)
ClearAll[ApplyCutStateMeasurement,cutMeasurementTerms];

cutMeasurementTerms[Inactive[Total][terms_List]] := Flatten[cutMeasurementTerms /@ terms, 1];
cutMeasurementTerms[Inactive[Apply][Times, factors_List]] :=
  Flatten[Map[Function[tuple, {Inactive[Apply][Times, tuple]}], Tuples[cutMeasurementTerms /@ factors]], 1];
cutMeasurementTerms[expr_] := {expr};

ApplyCutStateMeasurement[kernels_List, measurement_] :=
  Inactive[Total][Inactive[Apply][Times, Join[kernels, {#}]] & /@ cutMeasurementTerms[measurement]];
