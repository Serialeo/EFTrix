(* An integral over three cut particles of a kernel minus its local limits:
   no loop is left to reduce. Its exact Gaussian Euler integrals on the
   half-line are decomposed exactly at the point of the declared ordered
   limits (Kernel/Mathematics/OuterIntegrals/CelestialRemainders.wl).
   All sources share one collection of distinct Euler pieces. A piece is
   computed and recorded once; each source restores its own coefficients,
   and sources that need the same pieces are assembled as one outcome.
   Failed pieces retain their inputs without delaying unrelated sources. *)
ClearAll[celestialRemainderPrepare,celestialRemainderCollectionPrepare,
  celestialRemainderCollectionEvaluate,celestialRemainderItemMembers,
  celestialRemainderAssemblyData,celestialRemainderAssemble];

DefineIntegralReduction["CelestialRemainder",<|
  "Priority"->-30,"Prepare"->celestialRemainderPrepare,
  "Collection"-><|"Prepare"->celestialRemainderCollectionPrepare,
    "Evaluate"->celestialRemainderCollectionEvaluate,
    "ItemMembers"->celestialRemainderItemMembers,
    "AssemblyData"->celestialRemainderAssemblyData,"Assemble"->celestialRemainderAssemble|>|>];

celestialRemainderPrepare[input_Association,context_Association] := Module[{records,kernels,pieces},
  If[FreeQ[input["Expression"],_CelestialFourierRemainder],Return[None]];
  kernels=DeleteDuplicatesBy[Cases[input["Expression"],_CelestialFourierRemainder,{0,Infinity}],
    {#[[1]],#[[2]],Sort[#[[4]]]}&];
  If[Length[kernels]=!=1 || celestialRemainderForm[First[kernels]]===None,Return[None]];
  records=psdRemainderRecords[input];
  If[!ListQ[records] || records==={} || !AllTrue[records,#["Contour"]===None && Length[#["Simplices"]]===2 && Length[#["Simplices"][[2]]]===3&],Return[None]];
  pieces=Flatten[celestialRemainderPieces/@Select[records,#["Prefactor"]=!=0&]];
  If[MemberQ[pieces,None],Return[None]];
  <|"Pieces"->pieces,"OrderedLimits"->Lookup[context,"OrderedLimits",{}]|>
];

(* Common bound variables expose exact equality across sources. The item
   includes the ordered limits that define its endpoint finite parts; only
   the parameter-only overall coefficient belongs to the source. *)
celestialRemainderCollectionPrepare[prepared_List] := Module[
  {variables,count,groups,items,index,memberItems},
  count=Max[0,Length/@Lookup[Flatten[Lookup[prepared,"Pieces"]],"Variables",{}]];
  (* The coordinate index precedes Unique's session suffix. Its lexical
     order therefore survives changes of grouping or counter width, as
     required by the canonical item and polynomial-factor ordering. *)
  variables=Table[executionSymbol["y"<>IntegerString[i,10,IntegerLength[count]]],{i,count}];
  groups=Map[Function[source,Map[Function[piece,With[
      {content=eulerPieceContent[piece,Take[variables,Length[piece["Variables"]]]]},
      {content[[1]],<|"Piece"->content[[2]],"Steps"->source["OrderedLimits"]|>}]],source["Pieces"]]],prepared];
  items=DeleteDuplicates[Flatten[groups,1][[All,2]]];
  index=AssociationThread[items,Range[Length[items]]];
  memberItems=Map[Function[group,{#[[1]],index[#[[2]]]}&/@group],groups];
  <|"Inputs"->items,"Context"-><|"MemberItems"->memberItems,
    "Members"->Lookup[GroupBy[Flatten[MapIndexed[Function[{group,k},
      {#,First[k]}&/@DeleteDuplicates[group[[All,2]]]],memberItems],1],First->Last],Range[Length[items]],{}]|>|>
];

celestialRemainderItemMembers[context_Association] := context["Members"];

celestialRemainderCollectionEvaluate[input_Association] := With[
  {computed=eulerCubeIntegrate[input["Piece"],input["Steps"]]},
  If[computed===None,Failure["CelestialRemainderFormRequired",<|"Piece"->input["Piece"]|>],computed]];

(* Members that need the same items are one outcome, the sum of their
   values: they complete or fail together in any case. Each item enters
   once with the sum of its coefficients; the worker that assembles it
   writes equal regular integrals of different items once. *)
celestialRemainderAssemblyData[context_Association,results_Association,members_List] :=
  Map[Function[group,With[{terms=Join@@context["MemberItems"][[group]]},<|"Members"->group,"Data"-><|
    "Value"->Total[KeyValueMap[#2 results[#1]["Value"]&,GroupBy[terms,Last->First,Total]]],
    "Functions"->Join[<||>,Sequence@@(results[#]["Functions"]&/@DeleteDuplicates[terms[[All,2]]])],
    "Conditions"->DeleteDuplicates[Join@@(results[#]["Conditions"]&/@DeleteDuplicates[terms[[All,2]]])]|>|>]],
    GatherBy[members,Union[context["MemberItems"][[#,All,2]]]&]];

celestialRemainderAssemble[data_Association,{__Association}] :=
 Block[{$scalarFunctions=data["Functions"]},With[{value=eulerCollectRegular[data["Value"]]},
  IntegralReductionValue[value,<|"Conditions"->data["Conditions"],
    "BranchConventions"->{<|"Definition"->"CelestialRemainders",
      "Remainder"->"Each record is the sum of exact Gaussian Euler integrals of its graph and local terms on the half-line, at the point of the declared ordered limits; all parameters remain symbolic."|>,eulerTruncation}|>,
    integralReferencedFunctions[value,$scalarFunctions]]]];
