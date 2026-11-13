(* An integral over three cut particles of a kernel minus its local limits:
   no loop is left to reduce. Each source is a sum of Gaussian integrals of
   graphs on the axis of its pair
   (Kernel/Mathematics/OuterIntegrals/CelestialRemainders.wl). Sources with
   the same kernel, scale exponent and ordered limits are one outcome, the
   sum of their values: their terms with the same lines and powers add, and
   the terms with the same lines are one Euler integral on one cube, an item
   of the collection, decomposed exactly at the point of the declared
   ordered limits. A failed item retains its input without delaying the
   sources of other outcomes. *)
ClearAll[celestialRemainderPrepare,celestialRemainderCollectionPrepare,
  celestialRemainderCollectionEvaluate,celestialRemainderItemMembers,
  celestialRemainderAssemblyData,celestialRemainderAssemble];

DefineIntegralReduction["CelestialRemainder",<|
  "Priority"->-30,"Prepare"->celestialRemainderPrepare,
  "Collection"-><|"Prepare"->celestialRemainderCollectionPrepare,
    "Evaluate"->celestialRemainderCollectionEvaluate,
    "ItemMembers"->celestialRemainderItemMembers,
    "AssemblyData"->celestialRemainderAssemblyData,"Assemble"->celestialRemainderAssemble|>|>];

celestialRemainderPrepare[input_Association,context_Association] := Module[{records,kernels,entries},
  If[FreeQ[input["Expression"],_CelestialFourierRemainder],Return[None]];
  kernels=DeleteDuplicatesBy[Cases[input["Expression"],_CelestialFourierRemainder,{0,Infinity}],
    {#[[1]],#[[2]],Sort[#[[4]]]}&];
  If[Length[kernels]=!=1 || celestialRemainderForm[First[kernels]]===None,Return[None]];
  records=psdRemainderRecords[input];
  If[!ListQ[records] || records==={} || !AllTrue[records,#["Contour"]===None && Length[#["Simplices"]]===2 && Length[#["Simplices"][[2]]]===3&],Return[None]];
  entries=celestialRemainderEntries[Select[records,#["Prefactor"]=!=0&]];
  If[entries===None,Return[None]];
  Append[entries,"OrderedLimits"->Lookup[context,"OrderedLimits",{}]]
];

(* The sources of one outcome share the weights (x_t, z). An item is the
   merged entries with the same lines for the graph of the kernel or one
   local limit. *)
celestialRemainderCollectionPrepare[prepared_List] := Module[{classes,items={},outcomes},
  classes=GatherBy[Range[Length[prepared]],{prepared[[#]]["Data"],prepared[[#]]["OrderedLimits"]}&];
  outcomes=Map[Function[members,Module[{coordinates={executionSymbol["y1"],executionSymbol["y2"]},entries,first=Length[items]},
    entries=celestialRemainderMerge[Join@@Map[Function[source,
      source["Entries"]/.Thread[source["Coordinates"]->coordinates]],prepared[[members]]]];
    items=Join[items,Join@@Map[Function[group,Map[<|"Entries"->group,"Data"->prepared[[First[members]]]["Data"],
        "Coordinates"->coordinates,"Kind"->#,"Steps"->prepared[[First[members]]]["OrderedLimits"]|>&,{"Graph","LocalR","LocalS"}]],
      GatherBy[entries,Positive/@#["Lines"]&]]];
    <|"Members"->members,"Items"->Range[first+1,Length[items]]|>]],classes];
  <|"Inputs"->items,"Context"-><|"Outcomes"->outcomes,
    "Members"->Join@@Map[ConstantArray[#["Members"],Length[#["Items"]]]&,outcomes]|>|>
];

celestialRemainderItemMembers[context_Association] := context["Members"];

(* The cube in the chart on the unit square; when it has no linearly
   reducible order, in the chart on the half-line. The parameter-only
   coefficient its terms share stays outside the integral: the coefficient
   of a regular integral is then one sum for each cube. *)
celestialRemainderCollectionEvaluate[input_Association] := Module[{cube,content,computed=None},
  Do[cube=celestialRemainderCube[input["Entries"],input["Data"],input["Coordinates"],input["Kind"],chart];
    If[cube=!=None,
      computed=If[cube["Terms"]==={},<|"Value"->0,"Functions"-><||>,"Conditions"->{}|>,
        content=eulerPieceContent[cube,cube["Variables"]];
        With[{value=eulerCubeIntegrate[content[[2]],input["Steps"]]},
          If[AssociationQ[value],Append[value,"Value"->content[[1]] value["Value"]],value]]];
      If[computed=!=None,Break[]]],{chart,{"Unit","HalfLine"}}];
  If[computed===None,Failure["CelestialRemainderFormRequired",<|"Lines"->input["Entries"][[1]]["Lines"],"Kind"->input["Kind"]|>],computed]];

(* The sources of an outcome complete or fail together; the worker that
   assembles it writes equal regular integrals of different items once. *)
celestialRemainderAssemblyData[context_Association,results_Association,members_List] :=
  Map[Function[outcome,<|"Members"->outcome["Members"],"Data"-><|
    "Value"->Total[results[#]["Value"]&/@outcome["Items"]],
    "Functions"->Join[<||>,Sequence@@(results[#]["Functions"]&/@outcome["Items"])],
    "Conditions"->DeleteDuplicates[Join@@(results[#]["Conditions"]&/@outcome["Items"])]|>|>],
    Select[context["Outcomes"],SubsetQ[members,#["Members"]]&]];

celestialRemainderAssemble[data_Association,{__Association}] :=
 Block[{$scalarFunctions=data["Functions"]},With[{value=eulerCollectRegular[data["Value"]]},
  IntegralReductionValue[value,<|"Conditions"->data["Conditions"],
    "BranchConventions"->{<|"Definition"->"CelestialRemainders",
      "Remainder"->"The sum of the sources of one kernel is the sum of exact Euler integrals of Gaussian graphs on the axis of the pair, one for the kernel and one for each local limit of every set of spectator lines, at the point of the declared ordered limits; all parameters remain symbolic."|>,eulerTruncation}|>,
    integralReferencedFunctions[value,$scalarFunctions]]]];
