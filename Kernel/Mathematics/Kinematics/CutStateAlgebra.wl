(* A measurement acts on cut-state kernels as a sum of scalar weights: every
   term of its expanded sum multiplies the kernels. *)
ClearAll[ApplyCutStateMeasurement,cutMeasurementTerms,cutColorTerms,cutColorKernels];

cutMeasurementTerms[Inactive[Total][terms_List]] := Flatten[cutMeasurementTerms /@ terms, 1];
cutMeasurementTerms[Inactive[Apply][Times, factors_List]] :=
  Flatten[Map[Function[tuple, {Inactive[Apply][Times, tuple]}], Tuples[cutMeasurementTerms /@ factors]], 1];
cutMeasurementTerms[expr_] := {expr};

(* Color charges act between the conjugate amplitude and the amplitude: each
   line's charge matrix replaces the color identity of its cut kernel. *)
cutColorKernels[kernels_List, lines_List] := Fold[Function[{current, line},
  With[{indices = line["LineIndices"]},
    current /. tensor_?(RecordQ["Tensor"][#] && algebraTensorRole[#] === "IdentityTensor" &&
        Sort[ObjectPart[#, 2]] === Sort[indices] &) :>
      colorChargeMatrix[indices[[1]], indices[[2]], line["LineCharges"]]]], kernels, lines];

(* The terms of a measurement grouped by their color insertions: each group
   is one matrix element times a scalar measurement; None without insertions.
   Lines are in a fixed order, the charges on each in their declared order. *)
cutColorTerms[measurement_] /; FreeQ[measurement, _?(RecordQ["CutColorInsertion"])] := None;
cutColorTerms[measurement_] := KeyValueMap[<|"Lines" -> #1, "Scalars" -> #2|> &,
  GroupBy[DeleteCases[cutMeasurementTerms[measurement], 0],
    SortBy[Join @@ Lookup[Cases[#, _?(RecordQ["CutColorInsertion"]), {0, Infinity}], "ColorInsertionLines", {}], First] & ->
      (# /. _?(RecordQ["CutColorInsertion"]) -> (1) &)]];

ApplyCutStateMeasurement[kernels_List, measurement_] :=
  Inactive[Total][Inactive[Apply][Times, Join[kernels, {#}]] & /@ cutMeasurementTerms[measurement]];
