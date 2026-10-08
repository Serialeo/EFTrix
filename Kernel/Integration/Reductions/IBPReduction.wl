(* Integration-by-parts evaluation of a full-dimensional integral over virtual
   loop momenta and reverse-unitarity cut momenta. The integral is projected
   exactly onto polynomial families, each family is reduced by an explicitly
   configured compatible backend, and the
   resulting masters define a completed exact source combination. Analytic
   evaluation of this combination is a separate mathematical operation. *)

ClearAll[
  ibpOrderedLimitsContext,
  ibpReductionPrepare,
  ibpReductionKinematicConditions,
  ibpReductionPrepareCollection,
  ibpReductionEvaluateFamily,
  ibpReductionResultForProblem,
  ibpReductionAssemblyData,
  ibpReductionAssembleSource,
  ibpReductionItemMembers
];

DefineIntegralReduction["IBPReduction", <|
  "Context" -> <|"IBPBackend" -> ibpBackendContext, "OrderedLimits" -> ibpOrderedLimitsContext|>,
  "Priority" -> -10,
  "Prepare" -> ibpReductionPrepare,
  "Collection" -> <|
    "Prepare" -> ibpReductionPrepareCollection,
    "Evaluate" -> ibpReductionEvaluateFamily,
    "AssemblyData" -> ibpReductionAssemblyData,
    "Assemble" -> ibpReductionAssembleSource,
    "ItemMembers" -> ibpReductionItemMembers
  |>
|>];

(* Each item reduces one family class; it is needed by exactly the sources
   with a member in that class, so a failed family leaves only those waiting. *)
ibpReductionItemMembers[context_Association] :=
  Map[DeleteDuplicates[#["InputIndex"]&/@#["Members"]]&,context["Classes"]];

(* Project the mathematical integral onto polynomial families and choose a
   backend that consumes their actual representation. *)
(* The ordered limits of the request decide which weights are regulated. *)
ibpOrderedLimitsContext[limits_List] := limits;
ibpOrderedLimitsContext[limits_] := Failure["OrderedLimitsListRequired",<|"OrderedLimits"->limits|>];

ibpReductionPrepare[input_Association,context_Association] := Module[{projection,backends,mathematical},
  mathematical=ibpNativeProjection[input,Lookup[context,"OrderedLimits",{}]];
  If[mathematical===None||FailureQ[mathematical],Return[mathematical]];
  projection=mathematical["Projection"];
  If[!KeyExistsQ[context,"IBPBackend"],Return[Failure["IBPBackendRequired",<||>]]];
  backends=If[ListQ[context["IBPBackend"]],context["IBPBackend"],{context["IBPBackend"]}];
  If[!AllTrue[projection[[2,"Problems"]],Function[problem,
    AnyTrue[backends,ibpBackendAcceptsQ[problem,#]&]]],Return[None]];
  <|"Projection"->projection,"Backend"->context["IBPBackend"],
    "Conditions"->(ibpReductionKinematicConditions[input,#]&/@projection[[2,"Problems"]]),
    "SourceIntegrationData"->mathematical["SourceIntegrationData"],
    "RegulatorLimit"->mathematical["RegulatorLimit"]|>
];

ibpReductionKinematicConditions[
  input_Association,
  problem_IBPProblem
] := Module[{conditions, permitted},
  conditions = DeleteDuplicates@Join[
    analyticConditionList[Lookup[input, "Assumptions", True]],
    Lookup[Lookup[input, "AnalyticContext", <||>], "Conditions", {}],
    problem[[2,"BranchConditions"]]
  ];
  permitted = Union[
    problem[[2, "Parameters"]],
    analyticExpressionScalarSymbols[problem[[2, "Dimension"]]]
  ];
  Select[
    conditions,
    ContainsAll[permitted, analyticExpressionScalarSymbols[#]] &
  ]
];

(* Admission has already projected each source. Classify those projections,
   retaining only extracted conditions and the remaining outer data.
   Collection data is local to this request, not a new stage format. *)

ibpReductionPrepareCollection[prepared_List] := Module[{invariants,inventory,classes},
  invariants=ibpCommonFamilyInvariants[Lookup[prepared,"Projection"]];
  inventory=BuildIBPFamilyInventory[invariants["Projections"]];
  classes=inventory[[2,"Classes"]];
  <|"Inputs"->Table[<|"Problem"->class["MergedProblem"],
      "Backend"->prepared[[First[class["Members"]]["InputIndex"],"Backend"]]|>,{class,classes}],
    "Context"-><|"Classes"->classes,"InverseInvariantRules"->invariants["InverseRules"]|>|>
];

(* Restrict an exact reduction to the requested targets. Every target that is
   already a master receives its identity rule. Keep precisely the masters
   used by these rules, so unrelated unsolved integrals do not block a source. *)
ibpReductionResultForProblem[problem_IBPProblem, rules_List,
    masters_List] := Module[
  {index, selected, used},
  index = Association[Join[(# -> #) & /@ masters, rules]];
  selected = Map[Function[target, target -> index[target]],
    problem[[2, "Targets"]]];
  used = DeleteDuplicates@Cases[Last /@ selected, _FamilyIntegral, Infinity];
  used = Select[masters, MemberQ[used, #] &];
  IBPReductionResult[
    StringRiffle[ToString /@ Flatten[{problem[[1]]}], "-"], <|
      "Results" -> selected, "Masters" -> used|>]
];

ibpReductionEvaluateFamily[input_Association] := Module[{problem=input["Problem"],job,result},
  job=ibpCompileReductionJob[StringRiffle[ToString/@Flatten[{problem[[1]]}],"-"],problem,input["Backend"]];
  If[FailureQ[job],Return[job]];result=ibpRunReductionJob[job];
  If[FailureQ[result],result,<|"Reduction"->result|>]
];

(* Complete the exact source/cut coefficient contraction as soon as its
   families have returned. Each source needs only the families that contain it:
   its member records, their representative cores and reductions. Sources are
   then contracted independently. Master evaluation is the next existing
   mathematical remainder operation, not an eager side effect of one family. *)
ibpReductionAssemblyData[context_Association,results_Association,members_List] := Module[
  {entries=AssociationThread[members,ConstantArray[{},Length[members]]],classes=context["Classes"],index},
  Do[Do[index=member["InputIndex"];If[KeyExistsQ[entries,index],
    AssociateTo[entries,index->Append[entries[index],<|"Member"->member,
      "RepresentativeCore"->classes[[i,"RepresentativeCore"]],
      "Reduction"->results[i]["Reduction"]|>]]],
    {member,classes[[i,"Members"]]}],{i,Sort[Keys[results]]}];
  Table[<|"Members"->{k},"Data"-><|"Entries"->entries[k],
    "InverseInvariantRules"->context["InverseInvariantRules"][[k]]|>|>,{k,members}]
];

(* A family taken at the limit of its regulated powers is recorded in the
   analytic context of its source. *)
ibpReductionAssembleSource[data_Association,{prepared_Association}] := Module[
  {reductions,member,problem,rules,masters,red,projection,pairs,conditions,combination,additions},
  additions=If[prepared["RegulatorLimit"]===None,<||>,<|"BranchConventions"->{Join[
    <|"Definition"->"RegulatedPowersAtTheirFirstOrderedLimit"|>,prepared["RegulatorLimit"]]}|>];
  reductions=ConstantArray[None,Length[prepared["Projection"][[2,"Problems"]]]];
  Do[member=entry["Member"];
    problem=prepared["Projection"][[2,"Problems",member["ProjectionProblemIndex"]]];
    rules=Normal@KeyTake[Association[entry["Reduction"][[2,"Results"]]],member["MappingToRepresentative"]["MappedTargets"]];
    rules=ibpFamilySourceBackMap[rules,member,entry]/.data["InverseInvariantRules"];
    masters=ibpFamilySourceBackMap[entry["Reduction"][[2,"Masters"]],member,entry];
    red=ibpReductionResultForProblem[problem,rules,masters];
    reductions[[member["ProjectionProblemIndex"]]]=red,
    {entry,data["Entries"]}];
  {projection,pairs}=ibpSourceNetProjection[prepared["Projection"],reductions];
  If[projection[[2,"Components"]]==={},Return[IntegralReductionValue[0],Module]];
  If[pairs==={},Return[ibpFinishSourceEvaluation[projection,{},prepared["SourceIntegrationData"]]/.
    (head:IntegralReductionValue|IntegralReductionRemainder)[x_,a_Association]:>
      head[x,Merge[{a,additions},Flatten[#,1]&]],Module]];
  conditions=prepared["Conditions"][[First@FirstPosition[
    First/@prepared["Projection"][[2,"Problems"]],#[[1]]]]]&/@projection[[2,"Problems"]];
  combination=MasterIntegralCombination[{projection[[1,1]],"IBPMasterCombination"},<|
    "Projection"->projection,"Reductions"->pairs,"MasterResults"->{},"KinematicConditions"->conditions,
    "SourceIntegrationData"->prepared["SourceIntegrationData"]|>];
  IntegralReductionMasterCombination[combination,additions]
];
