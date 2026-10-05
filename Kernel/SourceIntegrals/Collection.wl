(* A common source endpoint is resolved before any member is called a value.
   The mathematical collection uses only actual binders, measures, domains,
   conditions and prescriptions. The executor owns source provenance. *)
ClearAll[sourceIntegrationPrepare,sourceIntegrationEvaluate,sourceIntegrationKey,
  sourceIntegrationDomainKey,sourceIntegrationClosedMomentumDomainQ,
  sourceIntegrationBinderKeys,sourceIntegrationCollectionPrepare,
  sourceIntegrationCollectionEvaluate,sourceIntegrationAssemblyData,sourceIntegrationItemMembers,
  sourceIntegrationAssemble,sourceIntegrationJointInput,sourceIntegrationKeyCoordinates];

sourceIntegrationKey[input_Association] := {"SourceIntegration",
  KeyDrop[input,{"Sources","SourceBinding","RegulatorExpansion","ContributionKey"}]};
(* Remaining momentum measures and constraints can be common before their
   scalarization. Compare the complete remaining mathematical domain; the
   expression and its inner-value continuation records are merged below. *)
sourceIntegrationDomainKey[input_Association] := KeySort@Join[
  KeyDrop[input,{"Expression","Sources","SourceBinding","RegulatorExpansion",
    "ContributionKey","AnalyticDomain","AnalyticContext"}],
  <|"Integration"->KeySort@KeyDrop[input["Integration"],"DeclaredSubintegrals"],
    "Assumptions"->analyticDomainCondition[Lookup[input,"Assumptions",True]]|>];

(* Once all momentum measures have been consumed, the scalar binders and
   kernels contain the complete remaining measure and weights. Historical
   source routing records cannot prevent finite linearity on that measure. *)
sourceIntegrationClosedMomentumDomainQ[input_Association] :=
  input["Integration"]["Variables"]==={} && input["ResidualConstraints"]==={} &&
    input["CutCount"]===0 && input["Integration"]["SupportFactors"]==={} &&
    input["Integration"]["Measure"]===IRScalar[1];

(* Binder keys of different sources are compared, so every source renames
   its binders to the same named coordinates. *)
sourceIntegrationKeyCoordinates[n_Integer] :=
  Table[Symbol["EFTrix`Private`sourceIntegrationKeyCoordinate$"<>ToString[k]],{k,n}];

(* Admission prepares the actual integral and its comparison keys, source by
   source; it does not close individual endpoint poles before the other
   members have reached this collection. *)
sourceIntegrationPrepare[input_Association,_Association] := Module[{expression,integrals,mathematical,prepared},
  If[integralUnresolvedWorkQ[sourceIntegrationKey[input]],Return[None]];
  expression=analyticFunctionForm[Extract[input,Key["Expression"],HoldComplete]];
  expression=sourceIntegrationCombine[expression,Lookup[input,"Assumptions",True]];
  If[FailureQ[expression],Return[expression]];
  integrals=DeleteDuplicates@Cases[expression,
    integral_IRDeclaredIntegral/;FreeQ[integral[[3]],_IRDeclaredIntegral]&&
      Lookup[integral[[4]],"Measure",None]==="Lebesgue"&&
      MatchQ[integral[[1]],{__Symbol}]:>integral,{0,Infinity}];
  If[integrals==={},Return[None]];
  mathematical=KeyDrop[input,{"Sources","SourceBinding","RegulatorExpansion","ContributionKey"}];
  prepared=<|"Input"->Append[mathematical,"Expression"->expression]|>;
  Join[prepared,<|"BinderKeys"->sourceIntegrationBinderKeys[integrals,
      sourceIntegrationKeyCoordinates[Max[Length[First[#]]&/@integrals]],
      Lookup[input,"Assumptions",True]],
    "DomainKey"->sourceIntegrationDomainKey[prepared["Input"]]|>]
];

(* Only free momentum names in the density affect a binder key. Preserve
   that scope on a small IR skeleton; coordinate changes and alpha-renaming
   do not need to copy the density merely to discard it afterwards. *)
sourceIntegrationBinderKeys[integrals_List,coordinates_List,conditions_] :=
  Map[Function[integral,With[{key=sourceIntegrationRename[
    ReplacePart[integral,3->IRProduct[sourceIntegrationSkeletonBody[integral]]],
    Take[coordinates,Length[integral[[1]]]],conditions]},
    {Length[key[[1]]],key[[2]],key[[4]]}]],integrals];

sourceIntegrationJointInput[prepared_List] := Module[{inputs,expression,context},
  inputs=Lookup[prepared,"Input"];
  If[Length[inputs]===1,Return[First[inputs]]];
  expression=sourceIntegrationCombine[canonicalizeIRSum[Lookup[inputs,"Expression"]],
    And@@Lookup[inputs,"Assumptions",True]];
  If[FailureQ[expression],Return[expression]];
  context=bareMergeAnalyticContexts[Lookup[inputs,"AnalyticContext",
    bareAnalyticContext[{},{},{},{},{}]]];
  If[FailureQ[context],Return[context]];
  Join[First[inputs],<|"Expression"->expression,"Assumptions"->And@@Lookup[inputs,"Assumptions",True],
    "AnalyticContext"->context,
    "AnalyticDomain"->DeleteDuplicates@Flatten[Lookup[inputs,"AnalyticDomain",{}],1],
    "Integration"->Join[First[inputs]["Integration"],<|"DeclaredSubintegrals"->
      DeleteDuplicates@Cases[expression,_IRDeclaredIntegral,{0,Infinity}]|>]|>]
];

(* Grouping compares the keys computed at admission. Each group is one
   item; its members are combined by linearity when that item is evaluated. *)
sourceIntegrationCollectionPrepare[collection_List] := Module[
  {prepared=collection,keys,domains,closed,inputs,edges,groups},
  keys=Lookup[prepared,"BinderKeys"];
  domains=Lookup[prepared,"DomainKey"];
  closed=sourceIntegrationClosedMomentumDomainQ[#["Input"]]&/@prepared;
  inputs=KeyTake[#,{"Input"}]&/@prepared;
  edges=UndirectedEdge@@#&/@Select[Subsets[Range[Length[keys]],{2}],
    (SameQ[domains[[First[#]]],domains[[Last[#]]]] ||
      (And@@closed[[#]]&&
        SameQ[domains[[First[#]]]["Assumptions"],domains[[Last[#]]]["Assumptions"]]))&&
      !DisjointQ[keys[[First[#]]],keys[[Last[#]]]]&];
  groups=SortBy[ConnectedComponents[Graph[Range[Length[keys]],edges]],Min];
  <|"Inputs"->Map[<|"Members"->inputs[[#]]|>&,groups],
    "Context"-><|"Members"->groups|>|>
];

sourceIntegrationCollectionEvaluate[item_Association] := Module[{input,result},
  input=sourceIntegrationJointInput[item["Members"]];
  If[FailureQ[input],Return[input]];
  result=sourceIntegrationCompute[input];
  If[FailureQ[result],Return[result]];
  If[result===None,
    integralRecordUnresolvedWork[sourceIntegrationKey[input]];
    Return[IntegralReductionRemainder[input]]];
  sourceIntegrationResultValue[result]
];

sourceIntegrationItemMembers[context_Association] := context["Members"];

sourceIntegrationAssemblyData[context_Association,results_Association,members_List] :=
  Map[<|"Members"->context["Members"][[#]],"Data"->results[#]|>&,
    Select[Range[Length[context["Members"]]],SubsetQ[members,context["Members"][[#]]]&]];
(* Each item is one group of members. A failed item is its group's value,
   so only that group keeps its input; the other groups complete. *)
sourceIntegrationAssemble[value_,_List] := value;

sourceIntegrationEvaluate[prepared_Association] := sourceIntegrationCollectionEvaluate[<|"Members"->{prepared}|>];
