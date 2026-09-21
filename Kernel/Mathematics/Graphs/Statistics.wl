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
 {required,occurrences,orders,labels,pairs,crossings,orientationRecords,reversals,value},
 required={"CutGraphID","ConventionID","BranchOrder","ExternalSourceOrder",
   "PairingCrossingFactor","Occurrences","OddEdgeLabels","ContractionOrders"};
 If[!ContainsAll[Keys[data],required],Return[Failure["IncompleteResolvedStatisticsGraph",<||>]]];
 occurrences=data["Occurrences"];orders=data["ContractionOrders"];
 If[!ListQ[occurrences]||!ListQ[orders]||!AllTrue[occurrences,AssociationQ]||!AllTrue[orders,AssociationQ],
   Return[Failure["InvalidWickOccurrenceData",<||>]]];
 labels=Lookup[occurrences,"EdgeLabel",{}];pairs=statisticsOccurrencePairs[occurrences];
 If[!AllTrue[pairs,Length[#]===2&]||Sort[DeleteDuplicates[labels]]=!=Sort[data["OddEdgeLabels"]]||
    Sort[Lookup[orders,"EdgeLabel",{}]]=!=Sort[data["OddEdgeLabels"]]||
    !AllTrue[orders,Sort[Lookup[#,"OrderedEndpoints",{}]]==={"Source","Target"}&]||
    !MemberQ[{-1,1},data["PairingCrossingFactor"]],
   Return[Failure["IncompleteOrInconsistentWickPairing",<|"Pairs"->pairs,"Orders"->orders|>]]];
 crossings=Count[statisticsPairCrossingQ/@Subsets[pairs,{2}],True];
 orientationRecords=Map[Function[pair,Module[{actual,preferred,edge},
   edge=occurrences[[First[pair],"EdgeLabel"]];
   actual=Lookup[occurrences[[pair]],"Endpoint"];
   preferred=First[Select[orders,#["EdgeLabel"]===edge&]]["OrderedEndpoints"];
   If[Sort[actual]=!=Sort[preferred],Return[Failure["WickEndpointCoverageMismatch",<|"Edge"->edge|>],Module]];
   <|"EdgeLabel"->edge,"Positions"->pair,"ActualEndpoints"->actual,
     "KernelEndpoints"->preferred,"Reversed"->(actual=!=preferred)|>
 ]],pairs];
 If[!FreeQ[orientationRecords,_Failure],Return[FirstCase[orientationRecords,f_Failure:>f,None,Infinity]]];
 reversals=Count[Lookup[orientationRecords,"Reversed",{}],True];
 value=data["PairingCrossingFactor"]^(crossings+reversals);
 StatisticsSignIR[value,<|"CutGraphID"->data["CutGraphID"],"ConventionID"->data["ConventionID"],
   "BranchOrder"->data["BranchOrder"],"ExternalSourceOrder"->data["ExternalSourceOrder"],
   "Occurrences"->occurrences,"Pairings"->pairs,"CrossingCount"->crossings,
   "ContractionOrderRecords"->orientationRecords,"ContractionReversalCount"->reversals,
   "Derivation"->"Wick pairing crossings plus reversals relative to explicitly oriented two-point kernels"|>]
];
