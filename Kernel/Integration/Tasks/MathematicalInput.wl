(* Called after the source task boundary has validated the current task.
   This projection omits the enclosing task and contribution metadata but keeps
   Parameters, Regulators and SourceMomentumRouting as current nested records. *)
ClearAll[integralTaskMathematicalInput];
integralTaskMathematicalInput[task_IntegralTaskIR,binding_Association] := Module[{data=task[[2]]},
  <|"Expression"->data["Expression"],
    "Integration"->KeyTake[data["Integration"],{"Variables","SupportFactors","DeclaredSubintegrals",
      "OnShellParameterization","Dimension"}],
    "CutCount"->Length[data["Cut"]["Particles"]],
    "ResidualConstraints"->data["Cut"]["ConstraintReduction"]["ResidualConstraints"],
    "Parameters"->data["Parameters"],"Regulators"->data["Regulators"],
    "SourceMomentumRouting"->data["Transforms"]["SourceMomentumRouting"],
    "RegionExpansion"->data["RegionExpansion"],"CalculationTarget"->data["CalculationTarget"],
    "SourceBinding"->binding,"Assumptions"->loopScalarParameterAssumptions[task],
    "AnalyticContext"->bareAnalyticContext[{task},{},{},{},{}]|>
];

(* Scalar integration stages retain parameter semantics, not the source task.
   This boundary is called only after the task and any added scales are checked. *)
ClearAll[integralParameterContext,integralParameterContextQ];
integralParameterContext[task_IntegralTaskIR,extraParameters_List] := Module[
  {context,parameters,assumptions,binding,bindingAssumptions={}},
  context=bareAnalyticContext[{task},{},{},{},extraParameters];
  parameters=Cases[context["Parameters"],_IRScalarParameter];
  assumptions=DeleteDuplicates@Flatten[Map[Function[p,
    Join[{Element[p[[2,"Expression",1]],p[[2,"Domain"]]]},p[[2,"Assumptions"]]]],parameters],1];
  binding=task[[2,"Regulators","Binding"]];
  If[MatchQ[binding,RapidityRegulatorBinding[_,_Association]],
    bindingAssumptions=Join[{Element[binding[[2,"Scale"]],binding[[2,"ScaleDomain"]]]},
      binding[[2,"ScaleAssumptions"]]]];
  <|"SourceBinding"->bareEvaluationSourceBinding[task],
    "CalculationTarget"->task[[2,"CalculationTarget"]],"AnalyticContext"->context,
    "RegulatorParameters"->task[[2,"Parameters","Declarations","Regulators"]],
    "ParameterAssumptions"->assumptions,"BindingAssumptions"->bindingAssumptions|>
];
integralParameterContextQ[data_Association] :=
  ContainsAll[Keys[data],{"SourceBinding","CalculationTarget","AnalyticContext",
    "RegulatorParameters","ParameterAssumptions","BindingAssumptions"}] &&
  AssociationQ[data["SourceBinding"]] &&
  Sort[Keys[data["SourceBinding"]]]==={"ID","Signature"} &&
  IntegerQ[data["SourceBinding"]["Signature"]] && AssociationQ[data["CalculationTarget"]] &&
  bareAnalyticContextQ[data["AnalyticContext"]] &&
  AllTrue[Lookup[data,{"RegulatorParameters","ParameterAssumptions","BindingAssumptions"}],ListQ] &&
  AllTrue[data["RegulatorParameters"],MatchQ[#,_IRScalarParameter]&];
