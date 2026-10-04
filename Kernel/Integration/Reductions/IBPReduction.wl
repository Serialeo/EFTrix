(* Integration-by-parts evaluation of a full-dimensional integral over virtual
   loop momenta and reverse-unitarity cut momenta. The integral is projected
   exactly onto polynomial families, each family is reduced by an explicitly
   configured compatible backend, and the
   resulting masters define a completed exact source combination. Analytic
   evaluation of this combination is a separate mathematical operation. *)

ClearAll[
  ibpReductionPrepare,
  ibpReductionPrepareRepresentation,
  ibpReductionKinematicConditions,
  ibpReductionPrepareCollection,
  ibpReductionEvaluateFamily,
  ibpReductionResultForProblem,
  ibpReductionAssemblyData,
  ibpReductionAssembleSource,
  ibpReductionEvaluate,
  ibpReductionItemMembers
];

DefineIntegralReduction["IBPReduction", <|
  "Context" -> <|"IBPBackend" -> ibpBackendContext|>,
  "Priority" -> -10,
  "Prepare" -> ibpReductionPrepare,
  "Evaluate" -> ibpReductionEvaluate,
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

(* Keep symbolic propagator powers in the family when that representation is
   supported. If it is not, introduce their scalar projections before asking
   another integration method to act. *)
ibpReductionPrepare[input_Association,context_Association] := loopScalarWithOrientationTable[Module[{prepared},
  Do[prepared=loopScalarProjectionScope[ibpReductionPrepareRepresentation[input,context,liftPowers]];
    If[prepared=!=None,Return[prepared,Module]],{liftPowers,{False,True}}];
  None
]];

ibpReductionPrepareRepresentation[input_Association,context_Association,liftPowers_] := Module[
  {projection,conditions,data,backends},
  data=loopScalarDistributionData[input,liftPowers];
  If[data===None || FailureQ[data],Return[data,Module]];
  projection = ibpFamilyProjection[data["Input"],data["Context"]];
  If[projection === None || FailureQ[projection], Return[projection,Module]];
  If[! KeyExistsQ[context, "IBPBackend"], Return[Failure["IBPBackendRequired", <||>],Module]];
  backends=If[ListQ[context["IBPBackend"]],context["IBPBackend"],{context["IBPBackend"]}];
  If[!AllTrue[projection[[2,"Problems"]],
      Function[problem,AnyTrue[backends,ibpBackendAcceptsQ[problem,#]&]]],Return[None,Module]];
  conditions=ibpReductionKinematicConditions[input,#]& /@ projection[[2,"Problems"]];
  <|
    "Projection" -> projection,
    "Backend" -> context["IBPBackend"],
    "Conditions" -> conditions,
    "SourceIntegrationData" -> ibpSourceIntegrationData[data["Input"]]
  |>
];

ibpReductionKinematicConditions[
  input_Association,
  problem_IBPReductionProblemIR
] := Module[{conditions, permitted},
  conditions = DeleteDuplicates@Join[
    analyticConditionList[Lookup[input, "Assumptions", True]],
    Lookup[Lookup[input, "AnalyticContext", <||>], "Conditions", {}]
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
ibpReductionResultForProblem[problem_IBPReductionProblemIR, rules_List,
    masters_List, backend_Association] := Module[
  {index, selected, used},
  index = Association[Join[(# -> #) & /@ masters, rules]];
  selected = Map[Function[target, target -> index[target]],
    problem[[2, "Targets"]]];
  used = DeleteDuplicates@Cases[Last /@ selected, _IBPIntegralIR, Infinity];
  used = Select[masters, MemberQ[used, #] &];
  IBPReductionResultIR[
    StringRiffle[ToString /@ Flatten[{problem[[1]]}], "-"], <|
      "ProblemID" -> problem[[1]],
      "Results" -> selected, "Masters" -> used,
      "Backend" -> backend|>]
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

ibpReductionAssembleSource[data_Association,{prepared_Association}] := Module[
  {reductions,member,problem,rules,masters,red,projection,pairs,conditions,combination},
  reductions=ConstantArray[None,Length[prepared["Projection"][[2,"Problems"]]]];
  Do[member=entry["Member"];
    problem=prepared["Projection"][[2,"Problems",member["ProjectionProblemIndex"]]];
    rules=Normal@KeyTake[Association[entry["Reduction"][[2,"Results"]]],member["MappingToRepresentative"]["MappedTargets"]];
    rules=ibpFamilySourceBackMap[rules,member,entry]/.data["InverseInvariantRules"];
    masters=ibpFamilySourceBackMap[entry["Reduction"][[2,"Masters"]],member,entry];
    red=ibpReductionResultForProblem[problem,rules,masters,entry["Reduction"][[2,"Backend"]]];
    reductions[[member["ProjectionProblemIndex"]]]=red,
    {entry,data["Entries"]}];
  {projection,pairs}=ibpSourceNetProjection[prepared["Projection"],reductions];
  If[projection[[2,"Components"]]==={},Return[IntegralReductionValue[IRScalar[0]],Module]];
  If[pairs==={},Return[ibpFinishSourceEvaluation[projection,{},prepared["SourceIntegrationData"]],Module]];
  conditions=prepared["Conditions"][[First@FirstPosition[
    First/@prepared["Projection"][[2,"Problems"]],#[[1]]]]]&/@projection[[2,"Problems"]];
  combination=IBPMasterCombinationIR[{projection[[1,1]],"IBPMasterCombination"},<|
    "Projection"->projection,"Reductions"->pairs,"MasterResults"->{},"KinematicConditions"->conditions,
    "SourceIntegrationData"->prepared["SourceIntegrationData"]|>];
  IntegralReductionMasterCombination[combination]
];

(* Direct single-integral calls use exactly the same mathematical operations. *)
ibpReductionEvaluate[prepared_Association] := integralWithEvaluationScope[Module[{collection, results},
  collection = ibpReductionPrepareCollection[{prepared}];
  results=Table[With[{value=ibpReductionEvaluateFamily[input]},
    If[FailureQ[value],Return[value,Module]];value],{input,collection["Inputs"]}];
  ibpReductionAssembleSource[First[ibpReductionAssemblyData[collection["Context"],
    AssociationThread[Range[Length[results]],results],{1}]]["Data"], {prepared}]
]];
