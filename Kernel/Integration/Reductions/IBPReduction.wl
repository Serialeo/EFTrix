(* Integration-by-parts evaluation of a full-dimensional integral over virtual
   loop momenta and reverse-unitarity cut momenta. The integral is projected
   exactly onto polynomial families, each family is reduced by an explicitly
   configured compatible backend, and the
   resulting masters enter the structure-driven analytic evaluator registry.
   Complete values are reassembled immediately; unsupported masters remain an
   exact source-level mathematical remainder. *)

ClearAll[
  ibpReductionPrepare,
  ibpReductionPrepareRepresentation,
  ibpReductionKinematicConditions,
  ibpReductionPrepareCollection,
  ibpReductionEvaluateFamily,
  ibpReductionResultForProblem,
  ibpReductionAssemblyData,
  ibpReductionAssembleSource,
  ibpReductionEvaluate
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
    "Assemble" -> ibpReductionAssembleSource
  |>
|>];

(* Keep symbolic propagator powers in the family when that representation is
   supported. If it is not, introduce their scalar projections before asking
   another integration method to act. *)
ibpReductionPrepare[input_Association,context_Association] := loopScalarWithOrientationTable[Module[{prepared},
  Do[prepared=loopScalarProjectionScope[ibpReductionPrepareRepresentation[input,context,liftPowers]];
    If[prepared=!=None,Return[prepared,Module]],{liftPowers,{False,True}}];
  None
]];

ibpReductionPrepareRepresentation[input_Association,context_Association,liftPowers_] := Module[
  {projection,conditions,data,backends,compatible,preparedBackend},
  data=loopScalarDistributionData[input,liftPowers];
  If[data===None || FailureQ[data],Return[data,Module]];
  projection = ibpFamilyProjection[data["Input"],data["Context"]];
  If[FailureQ[projection], Return[projection,Module]];
  If[! KeyExistsQ[context, "IBPBackend"], Return[Failure["IBPBackendRequired", <||>],Module]];
  backends=If[ListQ[context["IBPBackend"]],context["IBPBackend"],{context["IBPBackend"]}];
  Do[compatible=False;
    Do[preparedBackend=ibpBackendPrepare[problem,backend];
      If[FailureQ[preparedBackend],Return[preparedBackend,Module]];
      If[preparedBackend=!=None,compatible=True;Break[]],{backend,backends}];
    If[!compatible,Return[None,Module]],{problem,projection[[2,"Problems"]]}];
  conditions=ibpReductionKinematicConditions[input,#]& /@ projection[[2,"Problems"]];
  <|
    "Projection" -> projection,
    "Backend" -> context["IBPBackend"],
    "Execution" -> KeyTake[context, {"IBPBackend", "AnalyticBackend"}],
    "Conditions" -> conditions,
    "RemainingIntegralData" -> ibpSourceRemainingIntegralData[data["Input"]]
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
  inventory=BuildIBPFamilyInventory[invariants["Projections"]];If[FailureQ[inventory],Return[inventory]];
  If[inventory[[2,"FailureRecords"]]=!={} || inventory[[2,"UnclassifiedProblems"]]=!={},
    Return[Failure["IBPCollectionClassificationFailed",KeyTake[inventory[[2]],{"FailureRecords","UnclassifiedProblems"}]]]];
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
  index = Association[rules];
  selected = Map[Function[target, target -> Lookup[index, target, target]],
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

(* Complete the exact source/cut coefficient contraction after ALL independent
   families have returned. Each source needs only the families that contain it:
   its member records, their representative cores and reductions. Sources are
   then contracted independently. Master evaluation is the next existing
   mathematical remainder operation, not an eager side effect of one family. *)
ibpReductionAssemblyData[context_Association,results_List,count_Integer] := Module[
  {entries=ConstantArray[{},count],classes=context["Classes"]},
  Do[Do[AppendTo[entries[[member["InputIndex"]]],<|"Member"->member,
      "RepresentativeCore"->classes[[i,"RepresentativeCore"]],"Reduction"->results[[i,"Reduction"]]|>],
    {member,classes[[i,"Members"]]}],{i,Length[classes]}];
  Table[<|"Entries"->entries[[k]],"InverseInvariantRules"->context["InverseInvariantRules"][[k]]|>,{k,count}]
];

ibpReductionAssembleSource[data_Association,prepared_Association] := Module[
  {reductions,member,problem,rules,masters,red,projection,net,pairs,masterResults,requirements,remainder},
  reductions=ConstantArray[None,Length[prepared["Projection"][[2,"Problems"]]]];
  Do[member=entry["Member"];
    problem=prepared["Projection"][[2,"Problems",member["ProjectionProblemIndex"]]];
    rules=Normal@KeyTake[Association[entry["Reduction"][[2,"Results"]]],member["MappingToRepresentative"]["MappedTargets"]];
    rules=ibpFamilySourceBackMap[rules,member,entry]/.data["InverseInvariantRules"];
    masters=ibpFamilySourceBackMap[entry["Reduction"][[2,"Masters"]],member,entry];
    red=ibpReductionResultForProblem[problem,rules,masters,entry["Reduction"][[2,"Backend"]]];
    If[FailureQ[red],Return[red,Module]];
    reductions[[member["ProjectionProblemIndex"]]]=red,
    {entry,data["Entries"]}];
  net=ibpSourceNetProjection[prepared["Projection"],reductions];If[FailureQ[net],Return[net,Module]];
  {projection,pairs}=net;
  If[pairs==={},Return[ibpFinishSourceEvaluation[projection,{},{},prepared["RemainingIntegralData"]],Module]];
  masterResults=MapThread[Function[{p,r},
    requirements=ibpMasterEvaluationConditions[p,<|"Normalization"->projection[[2,"FamilyMeasure"]],
      "KinematicConditions"->prepared["Conditions"][[First@FirstPosition[First/@prepared["Projection"][[2,"Problems"]],p[[1]]]]]|>];
    IBPMasterEvaluationRemainderIR[{p[[1]],"IBPMasterEvaluationRemainder"},<|
      "Problem"->p,"Reduction"->r,"Evaluations"->{},"RemainingMasters"->ibpRequiredMasters[p,r],
      "Normalization"->requirements["Normalization"],"KinematicConditions"->requirements["KinematicConditions"],
      "RegulatorExpansion"->prepared["RemainingIntegralData"]["Regulators"]["Expansion"],
      "ExpansionOrders"->ibpMasterExpansionOrders[projection[[2,"Components"]],ibpRequiredMasters[p,r],
        prepared["RemainingIntegralData"]["Regulators"]["Expansion"]]|>]],
    {projection[[2,"Problems"]],pairs}];
  remainder=IBPSourceEvaluationRemainderIR[{projection[[1,1]],"IBPSourceEvaluationRemainder"},<|
    "Projection"->projection,"Reductions"->pairs,"MasterResults"->masterResults,
    "RemainingIntegralData"->prepared["RemainingIntegralData"]|>];
  IntegralReductionRemainder[remainder]
];

(* Direct single-integral calls use exactly the same mathematical operations. *)
ibpReductionEvaluate[prepared_Association] := integralWithEvaluationScope[Module[{collection, results, assembled, failure},
  collection = ibpReductionPrepareCollection[{prepared}];
  If[FailureQ[collection], Return[collection]];
  results=Table[With[{value=ibpReductionEvaluateFamily[input]},
    If[FailureQ[value],Return[value,Module]];value],{input,collection["Inputs"]}];
  ibpReductionAssembleSource[First[ibpReductionAssemblyData[collection["Context"], results, 1]], prepared]
]];
