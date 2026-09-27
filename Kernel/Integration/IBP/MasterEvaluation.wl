(* Structure-driven analytic evaluation of the masters declared by one exact
   IBP reduction. Evaluators are mathematical capabilities: None means their
   form does not match, Failure means a matched calculation failed, and a
   FamilyIntegralEvaluationIR is a complete analytic value. *)

ClearAll[
  ibpDefineMasterEvaluator,
  ibpMasterEvaluatorDefinitions,
  ibpMasterEvaluationRequirements,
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

ibpDefineMasterEvaluator[name_String, declaration_Association] := Module[
  {required = {"Priority", "Evaluate"}},
  If[StringTrim[name] === "" || KeyExistsQ[$ibpMasterEvaluators, name] ||
      Sort[Keys[declaration]] =!= Sort[required] ||
      ! IntegerQ[declaration["Priority"]] ||
      ! MatchQ[declaration["Evaluate"], _Symbol],
    Return[Failure[
      "InvalidIBPMasterEvaluatorDeclaration",
      <|"Name" -> name, "Declaration" -> HoldForm[declaration]|>
    ], Module]
  ];
  AssociateTo[$ibpMasterEvaluators, name -> declaration];
  name
];

ibpDefineMasterEvaluator[arguments___] := Failure[
  "InvalidIBPMasterEvaluatorDeclaration",
  <|"Arguments" -> HoldForm[{arguments}]|>
];

ibpMasterEvaluatorDefinitions[] := SortBy[
  KeyValueMap[Append[#2, "Name" -> #1] &, $ibpMasterEvaluators],
  {Lookup[#, "Priority"] &, Lookup[#, "Name"] &}
];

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
    execution_Association] := Module[{result,validation,integrals,remaining},
  result=evaluator["Evaluate"][problem,reduction,known,requirements,execution];
  If[result===None || FailureQ[result],Return[result]];
  validation=integralReductionCheckFailure[evaluator["Name"],result,"MasterBasis"];
  If[FailureQ[validation],Return[validation]];
  If[!ListQ[result],Return[Failure["IBPMasterEvaluatorContractViolation",
    <|"Evaluator"->evaluator["Name"],"Actual"->Head[result]|>]]];
  remaining=Complement[ibpRequiredMasters[problem,reduction],ibpMasterEvaluationIntegral/@known];
  integrals=ibpMasterEvaluationIntegral/@result;
  If[!DuplicateFreeQ[integrals] || !ContainsAll[remaining,integrals],
    Return[Failure["IBPMasterEvaluatorIdentityMismatch",<|"Evaluator"->evaluator["Name"]|>]]];
  Do[
    validation=ValidateFamilyIntegralEvaluationIR[value];
    If[FailureQ[validation],Return[validation,Module]];
    If[value[[2,"ProblemID"]]=!=problem[[1]] ||
        value[[2,"ProblemSignature"]]=!=Hash[problem,"SHA256"] ||
        value[[2,"Normalization"]]=!=requirements["Normalization"],
      Return[Failure["IBPMasterEvaluatorIdentityMismatch",<|"Evaluator"->evaluator["Name"]|>],Module]],
    {value,result}];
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
    result=ibpMasterCandidateResult[evaluator,problem,reduction,known,requirements,execution];
    If[result===None,Continue[]];
    Return[result,Module],{evaluator,ibpMasterEvaluatorDefinitions[]}];
  {}
];

ibpRememberMasterRemainder[input_IBPMasterEvaluationRemainderIR,execution_Association] :=
 Module[{data=input[[2]],requirements},
  requirements=ibpMasterEvaluationRequirements[data["Problem"],
    KeyTake[data,{"Normalization","KinematicConditions"}]];
  If[FailureQ[requirements],Return[requirements]];
  integralRecordUnresolvedWork[ibpMasterWorkKey[data["Problem"],data["Reduction"],
    data["Evaluations"],requirements,execution]]
];

ibpMasterRemainder[problem_IBPReductionProblemIR,reduction_IBPReductionResultIR,
    known_List,requirements_Association,execution_Association] := Module[
  {new,evaluations,remaining,result,masters=ibpRequiredMasters[problem,reduction]},
  remaining=Complement[masters,ibpMasterEvaluationIntegral/@known];
  If[remaining==={},Return[ibpOrderMasterEvaluations[masters,known]]];
  new=ibpEvaluateMasterBasis[problem,reduction,known,requirements,execution];
  If[FailureQ[new],Return[new]];
  evaluations=Join[known,new];
  remaining=Select[masters,!MemberQ[ibpMasterEvaluationIntegral/@evaluations,#]&];
  evaluations=DeleteCases[ibpOrderMasterEvaluations[masters,evaluations],_Missing];
  If[remaining==={},Return[evaluations]];
  result=IBPMasterEvaluationRemainderIR[{problem[[1]],"IBPMasterEvaluationRemainder"},<|
    "Problem"->problem,"Reduction"->reduction,"Evaluations"->evaluations,
    "RemainingMasters"->remaining,"Normalization"->requirements["Normalization"],
    "KinematicConditions"->requirements["KinematicConditions"]|>];
  (* The input pair and every new value were checked at their producing
     boundaries. This exact partition introduces no new reduction rules. *)
  ibpRememberMasterRemainder[result,execution];result
];

ibpOrderMasterEvaluations[masters_List,evaluations_List] :=
  Lookup[AssociationThread[ibpMasterEvaluationIntegral/@evaluations,evaluations],masters,Missing["NotFound"]];

EvaluateIBPMasters[problem_IBPReductionProblemIR,reduction_IBPReductionResultIR,
    requirements_Association,execution_Association] := integralWithEvaluationScope[Module[
  {record,checkedRequirements,checkedExecution},
  checkedExecution=ibpMasterExecutionContext[execution];If[FailureQ[checkedExecution],Return[checkedExecution]];
  record=ibpMasterEvaluationReductionRecord[problem,reduction];If[FailureQ[record],Return[record]];
  checkedRequirements=ibpMasterEvaluationRequirements[problem,requirements];
  If[FailureQ[checkedRequirements],Return[checkedRequirements]];
  ibpMasterRemainder[problem,reduction,{},checkedRequirements,checkedExecution]
]];

EvaluateIBPMasters[input_IBPMasterEvaluationRemainderIR,execution_Association] :=
 integralWithEvaluationScope[Module[{validated,data,requirements,checkedExecution},
  checkedExecution=ibpMasterExecutionContext[execution];If[FailureQ[checkedExecution],Return[checkedExecution]];
  validated=ValidateIBPMasterEvaluationRemainderIR[input];If[FailureQ[validated],Return[validated]];
  data=validated[[2]];
  requirements=ibpMasterEvaluationRequirements[data["Problem"],KeyTake[data,{"Normalization","KinematicConditions"}]];
  If[FailureQ[requirements],Return[requirements]];
  If[integralUnresolvedWorkQ[ibpMasterWorkKey[data["Problem"],data["Reduction"],data["Evaluations"],
      requirements,checkedExecution]],Return[input]];
  ibpMasterRemainder[data["Problem"],data["Reduction"],data["Evaluations"],requirements,checkedExecution]
]];

EvaluateIBPMasters[arguments___] := Failure[
  "InvalidIBPMasterEvaluationInput",
  <|"Arguments" -> HoldForm[{arguments}]|>
];
