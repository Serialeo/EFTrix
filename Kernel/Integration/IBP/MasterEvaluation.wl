(* Structure-driven analytic evaluation of the masters declared by one exact
   IBP reduction. Evaluators are mathematical capabilities: None means their
   form does not match, Failure means a matched calculation failed, and a
   FamilyIntegralEvaluationIR is a complete analytic value. *)

ClearAll[
  ibpDefineMasterEvaluator,
  ibpMasterEvaluatorDefinitions,
  ibpMasterEvaluationRequirements,
  ibpMasterEvaluationConditions,
  ibpMasterExecutionContext,
  ibpMasterCandidateResult,
  ibpEvaluateMasterBasis, ibpMasterWorkKey, ibpRememberMasterRemainder,
  ibpMasterRemainder, ibpMasterEvaluationWork,
  ibpOrderMasterEvaluations,
  EvaluateIBPMasters
];

$ibpMasterEvaluators = <||>;

ibpMasterExecutionContext[execution_Association] := Module[
  {allowed = {"IBPBackend", "AnalyticBackend"}, validation},
  If[Complement[Keys[execution], allowed] =!= {},
    Return[Failure["InvalidIBPMasterExecution", <||>], Module]
  ];
  Do[
    validation = Switch[key,
      "IBPBackend", ibpBackendContext[execution[key]],
      "AnalyticBackend", wolframAnalyticBackendValidation[execution[key]]
    ];
    If[FailureQ[validation], Return[validation, Module]],
    {key, Keys[execution]}
  ];
  execution
];

ibpDefineMasterEvaluator[name_String, declaration_Association] :=
  (AssociateTo[$ibpMasterEvaluators, name -> declaration]; name);

ibpMasterEvaluatorDefinitions[] := SortBy[
  KeyValueMap[Append[#2, "Name" -> #1] &, $ibpMasterEvaluators],
  {Lookup[#, "Priority"] &, Lookup[#, "Name"] &}
];

(* The problem's branch conditions join the requested kinematic conditions. *)
ibpMasterEvaluationConditions[problem_IBPReductionProblemIR, requirements_Association] :=
  Join[requirements, <|"KinematicConditions" -> DeleteDuplicates@Join[
    Lookup[problem[[2]], "BranchConditions", {}],
    requirements["KinematicConditions"]
  ]|>];

(* Requirements supplied to the public entry are user input. *)
ibpMasterEvaluationRequirements[
  problem_IBPReductionProblemIR,
  requirements_Association
] := Module[{required, conditions, permittedSymbols, conditionSymbols},
  required = {"Normalization", "KinematicConditions"};
  If[Sort[Keys[requirements]] =!= Sort[required] ||
      ! MemberQ[
        {"MinkowskiDMeasure", "MinkowskiIPiNormalized"},
        requirements["Normalization"]
      ],
    Return[Failure["InvalidIBPMasterEvaluationRequirements", <||>], Module]
  ];
  conditions = DeleteDuplicates@Join[
    Lookup[problem[[2]], "BranchConditions", {}],
    requirements["KinematicConditions"]
  ];
  If[! ListQ[conditions] || ! analyticConditionStructureQ[conditions] ||
      MemberQ[conditions, False],
    Return[Failure["InvalidIBPMasterEvaluationConditions", <||>], Module]
  ];
  permittedSymbols = Union[
    problem[[2, "Parameters"]],
    analyticExpressionScalarSymbols[problem[[2, "Dimension"]]]
  ];
  conditionSymbols = analyticExpressionScalarSymbols[conditions];
  If[! ContainsAll[permittedSymbols, conditionSymbols],
    Return[Failure[
      "IBPMasterEvaluationConditionsUseUndeclaredParameters",
      <|"Undeclared" -> Complement[conditionSymbols, permittedSymbols]|>
    ], Module]
  ];
  Join[requirements, <|"KinematicConditions" -> conditions|>]
];

(* Every evaluator receives the complete reduction basis and completed
   members once. None means its mathematical form is inapplicable; a list
   (possibly empty) means that this evaluator consumed the work. Unresolved
   execution never backtracks into a different algorithm. *)
ibpMasterCandidateResult[evaluator_Association,problem_IBPReductionProblemIR,
    reduction_IBPReductionResultIR,known_List,requirements_Association,
    execution_Association] := Module[{result,validation},
  result=evaluator["Evaluate"][problem,reduction,known,requirements,execution];
  If[result===None || FailureQ[result],Return[result]];
  validation=integralReductionCheckFailure[evaluator["Name"],result,"MasterBasis"];
  If[FailureQ[validation],Return[validation]];
  result
];

(* Include the actual remaining mathematics, completed values and configured
   capabilities. Different conditions, a new basis or new capabilities cannot
   collide merely because a source ID or family name happens to agree. *)
ibpMasterWorkKey[problem_,reduction_,known_List,requirements_,execution_] :=
  ibpMasterEvaluationWork[problem,reduction,
    SortBy[known,ibpMasterEvaluationIntegral],requirements,execution,
    ibpMasterEvaluatorDefinitions[]];

ibpEvaluateMasterBasis[problem_IBPReductionProblemIR,reduction_IBPReductionResultIR,
    known_List,requirements_Association,execution_Association] := Module[{result,key},
  key=ibpMasterWorkKey[problem,reduction,known,requirements,execution];
  If[integralUnresolvedWorkQ[key],Return[{}]];
  Do[
    result=Block[{$executionLogContext=Append[$executionLogContext,"Method"->evaluator["Name"]]},
      executionLogSpan["MasterMethod",<||>,
        ibpMasterCandidateResult[evaluator,problem,reduction,known,requirements,execution]]];
    If[result===None,Continue[]];
    Return[result,Module],{evaluator,ibpMasterEvaluatorDefinitions[]}];
  {}
];

ibpRememberMasterRemainder[input_IBPMasterEvaluationRemainderIR,execution_Association] :=
 Module[{data=input[[2]],requirements},
  requirements=ibpMasterEvaluationConditions[data["Problem"],
    KeyTake[data,{"Normalization","KinematicConditions"}]];
  integralRecordUnresolvedWork[ibpMasterWorkKey[data["Problem"],data["Reduction"],
    data["Evaluations"],requirements,execution]]
];

ibpMasterRemainder[problem_IBPReductionProblemIR,reduction_IBPReductionResultIR,
    known_List,requirements_Association,execution_Association] := Block[
  {$executionLogDirectory=wolframAnalyticLogDirectory[Lookup[execution,"AnalyticBackend",None]],
   $executionLogContext=Join[$executionLogContext,<|"ProblemID"->ToString[problem[[1]],InputForm],
     "Family"->ToString[problem[[2,"Family"]],InputForm]|>]},
  executionLogSpan["MasterBasis",<|"KnownCount"->Length[known]|>,Module[
  {new,evaluations,remaining,result,event,masters=ibpRequiredMasters[problem,reduction]},
  remaining=Complement[masters,ibpMasterEvaluationIntegral/@known];
  event=executionLogEvent["MasterBasisPrepared",<|"MasterCount"->Length[masters],
    "KnownCount"->Length[known],"Masters"->(ToString[#,InputForm]&/@masters),
    "RemainingMasterIndices"->Flatten[Position[masters,#,{1}]&/@remaining]|>];
  If[FailureQ[event],Return[event]];
  If[remaining==={},Return[ibpOrderMasterEvaluations[masters,known]]];
  new=ibpEvaluateMasterBasis[problem,reduction,known,requirements,execution];
  If[FailureQ[new],Return[new]];
  evaluations=Join[known,new];
  remaining=Select[masters,!MemberQ[ibpMasterEvaluationIntegral/@evaluations,#]&];
  evaluations=DeleteCases[ibpOrderMasterEvaluations[masters,evaluations],_Missing];
  event=executionLogEvent["MasterBasisEvaluated",<|"MasterCount"->Length[masters],
    "CompletedCount"->Length[evaluations],"RemainingCount"->Length[remaining]|>];
  If[FailureQ[event],Return[event]];
  If[remaining==={},Return[evaluations]];
  result=IBPMasterEvaluationRemainderIR[{problem[[1]],"IBPMasterEvaluationRemainder"},<|
    "Problem"->problem,"Reduction"->reduction,"Evaluations"->evaluations,
    "RemainingMasters"->remaining,"Normalization"->requirements["Normalization"],
    "KinematicConditions"->requirements["KinematicConditions"]|>];
  (* This exact partition introduces no new reduction rules. *)
  ibpRememberMasterRemainder[result,execution];result
]]];

ibpOrderMasterEvaluations[masters_List,evaluations_List] :=
  Lookup[AssociationThread[ibpMasterEvaluationIntegral/@evaluations,evaluations],masters,Missing["NotFound"]];

EvaluateIBPMasters[problem_IBPReductionProblemIR,reduction_IBPReductionResultIR,
    requirements_Association,execution_Association] := integralWithEvaluationScope[Module[
  {checkedRequirements,checkedExecution},
  checkedExecution=ibpMasterExecutionContext[execution];If[FailureQ[checkedExecution],Return[checkedExecution]];
  checkedRequirements=ibpMasterEvaluationRequirements[problem,requirements];
  If[FailureQ[checkedRequirements],Return[checkedRequirements]];
  ibpMasterRemainder[problem,reduction,{},checkedRequirements,checkedExecution]
]];

EvaluateIBPMasters[input_IBPMasterEvaluationRemainderIR,execution_Association] :=
 integralWithEvaluationScope[Module[{data,requirements,checkedExecution},
  checkedExecution=ibpMasterExecutionContext[execution];If[FailureQ[checkedExecution],Return[checkedExecution]];
  data=input[[2]];
  requirements=ibpMasterEvaluationConditions[data["Problem"],KeyTake[data,{"Normalization","KinematicConditions"}]];
  If[integralUnresolvedWorkQ[ibpMasterWorkKey[data["Problem"],data["Reduction"],data["Evaluations"],
      requirements,checkedExecution]],Return[input]];
  ibpMasterRemainder[data["Problem"],data["Reduction"],data["Evaluations"],requirements,checkedExecution]
]];

EvaluateIBPMasters[arguments___] := Failure[
  "InvalidIBPMasterEvaluationInput",
  <|"Arguments" -> HoldForm[{arguments}]|>
];
