(* Exact Wick-pairing parity for explicit ordered Grassmann occurrences and
   oriented two-point kernels. No graph/loop/process label supplies a sign.
   Every occurrence is Grassmann odd, so each crossing of two pairings and
   each pairing contracted against its kernel order gives -1.
   A virtual closed-fermion-loop minus follows from pairing/orientation parity;
   a cycle crossing positive Wightman cuts is not assigned that sign blindly. *)
ClearAll[statisticsOccurrencePairs,statisticsCrossingCount,statisticsSignFromResolvedGraph];
statisticsOccurrencePairs[occurrences_List] := Module[{labels},
 labels=Lookup[occurrences,"EdgeLabel",{}];
 (Flatten[Position[labels,#,{1}]]&) /@ DeleteDuplicates[labels]
];
(* The number of crossing pairs a < c < b < d among the chords {a, b} of the
   occurrence positions. Positions are read in order; when a chord closes,
   the chords opened inside it and still open cross it, counted with a
   Fenwick tree over the opening positions. *)
statisticsCrossingCount[pairs_List] := Module[
 {chords=Cases[pairs,{_Integer,_Integer}],n,tree,add,prefix,opening,count=0},
 If[chords==={},Return[0]];
 n=Max[chords];tree=ConstantArray[0,n];
 add[i_,v_] := Module[{j=i},While[j<=n,tree[[j]]+=v;j+=BitAnd[j,-j]]];
 prefix[i_] := Module[{j=i,total=0},While[j>0,total+=tree[[j]];j-=BitAnd[j,-j]];total];
 opening=Association[(Last[#]->First[#])&/@chords];
 Do[Which[
   KeyExistsQ[opening,position],
     count+=prefix[position-1]-prefix[opening[position]];add[opening[position],-1],
   True,add[position,1]],
  {position,Sort[Flatten[chords]]}];
 count
];
statisticsSignFromResolvedGraph[data_Association] := Module[
 {occurrences=data["Occurrences"],orders,pairs,crossings,reversals},
 pairs=statisticsOccurrencePairs[occurrences];
 crossings=statisticsCrossingCount[pairs];
 orders=GroupBy[data["ContractionOrders"],#["EdgeLabel"]&,First];
 reversals=Count[Map[Function[pair,With[
   {edge=occurrences[[First[pair],"EdgeLabel"]],actual=Lookup[occurrences[[pair]],"Endpoint"]},
   actual =!= orders[edge]["OrderedEndpoints"]]],pairs],True];
 (-1)^(crossings+reversals)
];
