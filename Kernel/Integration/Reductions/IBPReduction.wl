(* Integration-by-parts evaluation of a full-dimensional integral over virtual
   loop momenta and reverse-unitarity cut momenta. The integral is projected
   exactly onto polynomial families, each family is reduced by an explicitly
   configured compatible backend, and the
   resulting masters enter the structure-driven analytic evaluator registry.
   Complete values are reassembled immediately; unsupported masters remain an
   exact source-level mathematical remainder. *)

ClearAll[
  ibpReductionPrepare,
  ibpReductionKinematicConditions,
  ibpReductionPrepareCollection,
  ibpReductionEvaluateFamily,
  ibpReductionResultForProblem,
  ibpReductionAssembleCollection,
  ibpReductionEvaluate
];

DefineIntegralReduction["IBPReduction", <|
  "Structure" -> (<|"CoordinateKinds" -> #|> & /@ {{"Integration"}, {"CutIntegration"},
    {"CutIntegration", "Integration"}, {"Integration", "Outer"}, {"CutIntegration", "Outer"},
    {"CutIntegration", "Integration", "Outer"}}),
  "Context" -> <|"IBPBackend" -> ibpBackendContext|>,
  "Priority" -> 50,
  "Prepare" -> ibpReductionPrepare,
  "Evaluate" -> ibpReductionEvaluate,
  "Collection" -> <|
    "Prepare" -> ibpReductionPrepareCollection,
    "Evaluate" -> ibpReductionEvaluateFamily,
    "Assemble" -> ibpReductionAssembleCollection
  |>
|>];

ibpReductionPrepare[input_Association, context_Association] := Module[{projection,conditions},
  projection = ibpFamilyProjection[input];
  If[FailureQ[projection], Return[projection]];
  If[! KeyExistsQ[context, "IBPBackend"], Return[Failure["IBPBackendRequired", <||>]]];
  conditions=ibpReductionKinematicConditions[input,#]& /@ projection[[2,"Problems"]];
  If[AnyTrue[conditions,FailureQ],Return[SelectFirst[conditions,FailureQ]]];
  <|
    "Projection" -> projection,
    "Backend" -> context["IBPBackend"],
    "Execution" -> KeyTake[context, {"IBPBackend", "AnalyticBackend"}],
    "Conditions" -> conditions,
    "RemainingIntegralData" -> ibpSourceRemainingIntegralData[input]
  |>
];

ibpReductionKinematicConditions[
  input_Association,
  problem_IBPReductionProblemIR
] := Module[{conditions, invalid, permitted},
  conditions = DeleteDuplicates@Join[
    analyticConditionList[Lookup[input, "Assumptions", True]],
    Lookup[Lookup[input, "AnalyticContext", <||>], "Conditions", {}]
  ];
  invalid = Select[conditions, ! analyticConditionStructureQ[#] &];
  If[invalid =!= {},
    Return[Failure[
      "InvalidIBPMasterSourceConditions",
      <|"Conditions" -> HoldForm[invalid]|>
    ], Module]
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
  {index, selected, missing, used, validation, result},
  index = Association[rules];
  selected = Map[Function[target, target -> Lookup[index, target,
    If[MemberQ[masters, target], target, Missing["UnreducedTarget", target]]]],
    problem[[2, "Targets"]]];
  missing = Cases[selected, _Missing, Infinity];
  If[missing =!= {}, Return[Failure["IBPCollectionTargetMissing", <|"Targets" -> missing|>]]];
  used = DeleteDuplicates@Cases[Last /@ selected, _IBPIntegralIR, Infinity];
  used = Select[masters, MemberQ[used, #] &];
  validation = ibpValidateReductionRules[selected, used, problem];
  If[FailureQ[validation], Return[validation]];
  result = IBPReductionResultIR[
    StringRiffle[ToString /@ Flatten[{problem[[1]]}], "-"], <|
      "ProblemID" -> problem[[1]], "ProblemSignature" -> Hash[problem, "SHA256"],
      "Results" -> validation["Results"], "Masters" -> validation["Masters"],
      "Backend" -> backend|>];
  ValidateIBPReductionResultIR[result]
];

ibpReductionEvaluateFamily[input_Association] := Module[{problem=input["Problem"],job,result},
  job=ibpCompileReductionJob[StringRiffle[ToString/@Flatten[{problem[[1]]}],"-"],problem,input["Backend"]];
  If[FailureQ[job],Return[job]];result=ibpRunReductionJob[job];
  If[FailureQ[result],result,<|"Reduction"->result|>]
];

(* Complete the exact source/cut coefficient contraction after ALL independent
   families have returned. Master evaluation is the next existing mathematical
   remainder operation, not an eager side effect of one family's IBP job. *)
ibpReductionAssembleCollection[context_Association,results_List,prepared_List] := Module[
  {classes=context["Classes"],reductions,member,problem,rules,masters,red,projection,net,
   pairs,masterResults,requirements,remainder},
  reductions=ConstantArray[None,Length[#["Projection"][[2,"Problems"]]]]&/@prepared;
  Do[
    Do[problem=prepared[[member["InputIndex"],"Projection",2,"Problems",member["ProjectionProblemIndex"]]];
      rules=Normal@KeyTake[Association[results[[i,"Reduction",2,"Results"]]],member["MappingToRepresentative"]["MappedTargets"]];
      rules=ibpFamilySourceBackMap[rules,member,classes[[i]]]/.context["InverseInvariantRules"][[member["InputIndex"]]];
      masters=ibpFamilySourceBackMap[results[[i,"Reduction",2,"Masters"]],member,classes[[i]]];
      red=ibpReductionResultForProblem[problem,rules,masters,results[[i,"Reduction",2,"Backend"]]];
      If[FailureQ[red],Return[red,Module]];
      reductions[[member["InputIndex"],member["ProjectionProblemIndex"]]]=red,
      {member,classes[[i,"Members"]]}],{i,Length[classes]}];
  Table[
    net=ibpSourceNetProjection[prepared[[i,"Projection"]],reductions[[i]]];If[FailureQ[net],Return[net,Module]];
    {projection,pairs}=net;
    If[pairs==={},ibpFinishSourceEvaluation[projection,{},{},prepared[[i,"RemainingIntegralData"]]],
      masterResults=MapThread[Function[{p,r},
        requirements=ibpMasterEvaluationRequirements[p,<|"Normalization"->projection[[2,"FamilyMeasure"]],
          "KinematicConditions"->prepared[[i,"Conditions",First@FirstPosition[First/@prepared[[i,"Projection",2,"Problems"]],p[[1]]]]]|>];
        If[FailureQ[requirements],Return[requirements,Module]];
        IBPMasterEvaluationRemainderIR[{p[[1]],"IBPMasterEvaluationRemainder"},<|
          "Problem"->p,"Reduction"->r,"Evaluations"->{},"RemainingMasters"->ibpRequiredMasters[p,r],
          "Normalization"->requirements["Normalization"],"KinematicConditions"->requirements["KinematicConditions"]|>]],
        {projection[[2,"Problems"]],pairs}];
      remainder=IBPSourceEvaluationRemainderIR[{projection[[1,1]],"IBPSourceEvaluationRemainder"},<|
        "Projection"->projection,"Reductions"->pairs,"MasterResults"->masterResults,
        "RemainingIntegralData"->prepared[[i,"RemainingIntegralData"]]|>];
      IntegralReductionRemainder[remainder]],{i,Length[prepared]}]
];

(* Direct single-integral calls use exactly the same mathematical operations. *)
ibpReductionEvaluate[prepared_Association] := integralWithEvaluationScope[Module[{collection, results, assembled, failure},
  collection = ibpReductionPrepareCollection[{prepared}];
  If[FailureQ[collection], Return[collection]];
  results=Table[With[{value=ibpReductionEvaluateFamily[input]},
    If[FailureQ[value],Return[value,Module]];value],{input,collection["Inputs"]}];
  assembled = ibpReductionAssembleCollection[collection["Context"], results, {prepared}];
  If[FailureQ[assembled], assembled, First[assembled]]
]];
