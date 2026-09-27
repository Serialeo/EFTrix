(* Called after the source task boundary has validated the current task.
   This projection omits the enclosing task and contribution metadata but keeps
   Parameters, Regulators and SourceMomentumRouting as current nested records. *)
ClearAll[integralTaskMathematicalInput];
integralTaskMathematicalInput[task_IntegralTaskIR,binding_Association] := Module[{data=task[[2]]},
  <|"Expression"->data["Expression"],
    "Integration"->KeyTake[data["Integration"],{"Variables","SupportFactors","DeclaredSubintegrals",
      "OnShellParameterization","Dimension","Measure"}],
    "CutCount"->Length[data["Cut"]["Particles"]],
    "ResidualConstraints"->data["Cut"]["ConstraintReduction"]["ResidualConstraints"],
    "ConstraintReduction"->data["Cut"]["ConstraintReduction"],
    "MomentumBases"->data["Cut"]["MomentumBases"],
    "MeasurementFactors"->data["Transforms"]["MeasurementFactors"],
    "Parameters"->data["Parameters"],"Regulators"->data["Regulators"],
    "SourceMomentumRouting"->data["Transforms"]["SourceMomentumRouting"],
    "RegionExpansion"->data["RegionExpansion"],"CalculationTarget"->data["CalculationTarget"],
    "SourceBinding"->binding,
    "ContributionKey"->data["ContributionIdentity"]["CutGraphSignature"],
    "Assumptions"->loopScalarParameterAssumptions[data],
    "AnalyticContext"->bareAnalyticContext[{task},{},{},{},{}]|>
];

(* Scalar integration stages retain parameter semantics, not the source task.
   This boundary is called only after the task and any added scales are checked. *)
ClearAll[integralParameterContext,integralParameterContextQ];
integralParameterContext[input_Association,extraParameters_List] := Module[
  {context,parameters,assumptions,binding,bindingAssumptions={}},
  context=bareMergeAnalyticContexts[{input["AnalyticContext"],
    bareAnalyticContext[{},{},{},{},extraParameters]}];
  If[FailureQ[context],Return[context]];
  parameters=Cases[context["Parameters"],_IRScalarParameter];
  assumptions=DeleteDuplicates@Flatten[Map[Function[p,
    Join[{Element[p[[2,"Expression",1]],p[[2,"Domain"]]]},p[[2,"Assumptions"]]]],parameters],1];
  binding=input["Regulators"]["Binding"];
  If[MatchQ[binding,RapidityRegulatorBinding[_,_Association]],
    bindingAssumptions=Join[{Element[binding[[2,"Scale"]],binding[[2,"ScaleDomain"]]]},
      binding[[2,"ScaleAssumptions"]]]];
  <|"SourceBinding"->input["SourceBinding"],
    "CalculationTarget"->input["CalculationTarget"],"AnalyticContext"->context,
    "RegulatorParameters"->input["Parameters"]["Declarations"]["Regulators"],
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

(* Compute structural discrimination once, without inspecting the expression
   or using physical labels. The exact role multiset is an optional narrower
   bucket for methods with coordinate-specific mathematical hypotheses. *)
integralReductionStructureFields[Association] = {"CoordinateKinds","CoordinateRoles","CutCount","LoopCount"};
integralReductionStructure[input_Association] := Module[{integration,variables,roles},
  integration=Lookup[input,"Integration",None];
  If[!AssociationQ[integration],Return[Failure["MathematicalIntegralDomainRequired",<||>]]];
  variables=Lookup[integration,"Variables",None];
  If[!MatchQ[variables,{___Association}] || !IntegerQ[Lookup[input,"CutCount",None]] || input["CutCount"]<0,
    Return[Failure["MathematicalIntegralCoordinatesRequired",<||>]]];
  roles=Lookup[#,"Role",None]&/@variables;
  If[!MatchQ[roles,{___String}],Return[Failure["ExplicitIntegralCoordinateRolesRequired",<||>]]];
  <|"CoordinateKinds"->roles,"CoordinateRoles"->roles,
    "CutCount"->input["CutCount"],"LoopCount"->Count[roles,"Integration"]|>
];

(* Finite linearity is performed within an explicitly identified physical cut
   and identical full mathematical domains, before family projection. This
   key only separates independently delivered contributions; it never selects
   a solver, assigns a value or merges different cuts. Source content bindings
   remain the original list, not a fabricated aggregate signature. *)
ClearAll[integralCollectCutSources];
integralCollectCutSources[inputs_List] := Module[{records,groups},
  records=MapIndexed[Function[{input,index},Module[{key},
    key=If[AssociationQ[input] && KeyExistsQ[input,"ContributionKey"],
      With[{data=Join[KeyDrop[input,{"Expression","SourceBinding","Sources"}],<|
        "Integration"->KeyDrop[input["Integration"],"DeclaredSubintegrals"]|>]},HoldComplete[data]],
      First[index]];
    <|"Key"->key,"Input"->input|>]],inputs];
  groups=GatherBy[records,#["Key"]&];
  Table[If[Length[group]===1,If[AssociationQ[First[group]["Input"]],
      KeyDrop[First[group]["Input"],"ContributionKey"],First[group]["Input"]],
    Module[{members=Lookup[group,"Input"],base,expression,bindings},
      base=First[members];bindings=Flatten[Lookup[integralReductionOrigin/@members,"Sources"],1];
      expression=canonicalizeIRSum[Lookup[members,"Expression"]];If[FailureQ[expression],Return[expression,Module]];
      Join[KeyDrop[base,"ContributionKey"],<|"Sources"->bindings,"Expression"->expression,
        "Integration"->Append[base["Integration"],"DeclaredSubintegrals"->
          DeleteDuplicates@Cases[expression,_IRDeclaredIntegral,{0,Infinity}]]|>]]],{group,groups}]
];
