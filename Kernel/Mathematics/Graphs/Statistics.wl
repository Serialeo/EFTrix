(* Exact Wick-pairing parity for explicit ordered Grassmann occurrences and
   oriented two-point kernels. No graph/loop/process label supplies a sign.
   A virtual closed-fermion-loop minus follows from pairing/orientation parity;
   a cycle crossing positive Wightman cuts is not assigned that sign blindly. *)
ClearAll[statisticsOccurrencePairs,statisticsPairCrossingQ,statisticsSignFromResolvedGraph];
statisticsOccurrencePairs[occurrences_List] := Module[{labels},
 labels=Lookup[occurrences,"EdgeLabel",{}];
 (Flatten[Position[labels,#,{1}]]&) /@ DeleteDuplicates[labels]
];
statisticsPairCrossingQ[{{a_,b_},{c_,d_}}] := (a<c<b<d)||(c<a<d<b);
statisticsSignFromResolvedGraph[data_Association] := Module[
 {occurrences=data["Occurrences"],orders=data["ContractionOrders"],pairs,crossings,reversals},
 pairs=statisticsOccurrencePairs[occurrences];
 crossings=Count[statisticsPairCrossingQ/@Subsets[pairs,{2}],True];
 reversals=Count[Map[Function[pair,With[
   {edge=occurrences[[First[pair],"EdgeLabel"]],actual=Lookup[occurrences[[pair]],"Endpoint"]},
   actual =!= SelectFirst[orders,#["EdgeLabel"]===edge&]["OrderedEndpoints"]]],pairs],True];
 data["PairingCrossingFactor"]^(crossings+reversals)
];
