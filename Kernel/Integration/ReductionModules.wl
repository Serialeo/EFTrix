(* Mathematical modules declare the structure of the integrals they compute.
   The loader discovers implementation files; this boundary derives the index
   and operation contract. A module either computes an integral of its form or
   reports that the integral is not of its form (None). *)
ClearAll[DefineIntegralReduction,integralModuleAdmission,integralReductionStructure,
  integralReductionStructureFields,integralReductionKeys,
  integralNormalizeReductionStructure,integralCompileReductionRule,integralEvaluateReductionRule,
  integralCompileReduction,integralCompileReductionModules,integralLoadReductionModule,integralReductionReady];
$integralReductionModules=<||>;
$integralReductionDeclarations=<||>;
$integralReductionStructures=<||>;
$integralReductionCompilationStatus=Missing["SourceLoadInProgress"];

integralReductionReady[] := If[FailureQ[$integralReductionCompilationStatus],
  $integralReductionCompilationStatus, True];

integralReductionStructure[_] := <||>;
integralReductionStructureFields[_] := {};
integralNormalizeReductionStructure[_Symbol,structure_Association] := Module[{result=structure},
  If[KeyExistsQ[result,"CoordinateKinds"],
    AssociateTo[result,"CoordinateKinds"->Sort[DeleteDuplicates[result["CoordinateKinds"]]]]];
  If[KeyExistsQ[result,"CoordinateRoles"],
    AssociateTo[result,"CoordinateRoles"->Sort[result["CoordinateRoles"]]]];
  KeySort[result]
];
integralReductionKeys[head_Symbol,facts_Association] := Module[{templates,normalized},
  normalized=integralNormalizeReductionStructure[head,facts];
  templates=Lookup[$integralReductionStructures,head,{}];
  integralReductionStructureKey[KeyTake[normalized,#]]&/@
    Select[templates,ContainsAll[Keys[normalized],#]&]
];
integralMethodKeys[input_] := Module[{facts=integralReductionStructure[input]},
  If[FailureQ[facts],facts,integralReductionKeys[Head[input],facts]]
];

(* Each discovered implementation file declares one module. Declarations are
   collected while the files load and compiled once all of them are present. *)
integralLoadReductionModule[file_String] := With[
  {loaded=CheckAbort[Check[Get[file],$Failed],$Aborted]},
  If[loaded===$Failed || loaded===$Aborted,
    Failure["IntegralReductionSourceLoadFailed",<|"File"->file,"Result"->loaded|>],True]];

DefineIntegralReduction[name_String,spec_Association] := (
  AssociateTo[$integralReductionDeclarations,name->Join[<|"Input"->Association,
    "Target"->BareIntegralEvaluationIR|>,spec]];
  IntegralReductionDefinition[name]);

integralCompileReductionModules[] := (
  KeyValueMap[integralCompileReduction,$integralReductionDeclarations];
  $integralReductionDeclarations=<||>;
  $integralReductionCompilationStatus=True);

integralCompileReduction[name_String,spec_Association] := Module[
  {scopes,priority,definition,templates,contexts},
  scopes=Lookup[spec,"Structure",<||>];If[AssociationQ[scopes],scopes={scopes}];
  scopes=DeleteDuplicates[integralNormalizeReductionStructure[spec["Input"],#]&/@scopes];
  priority=Lookup[spec,"Priority",100];
  contexts=Lookup[spec,"Context",<||>];
  definition=Join[spec,<|"Name"->name,"Structure"->scopes,"Priority"->priority|>];
  If[KeyExistsQ[spec,"Rule"],
    AssociateTo[definition,"PreparedRule"->integralCompileReductionRule[name,spec["Rule"]]]];
  AssociateTo[$integralReductionModules,name->definition];
  templates=DeleteDuplicates@Join[Lookup[$integralReductionStructures,spec["Input"],{}],Keys/@scopes];
  AssociateTo[$integralReductionStructures,spec["Input"]->templates];
  KeyValueMap[If[!KeyExistsQ[$integralContextFields,#1],AssociateTo[$integralContextFields,#1->#2]]&,contexts];
  Scan[integralIndexReduction[name,spec["Input"],spec["Target"],integralReductionStructureKey[#],priority]&,scopes];
  IntegralReductionDefinition[name]
];

(* The rule matches structure only; an explicit When predicate carries its
   conditions. The RHS is held until execution and is never rematched or
   pre-evaluated. *)
integralCompileReductionRule[name_String,rule_RuleDelayed] := (
  With[{moduleName=name},rule/.HoldPattern[RuleDelayed[pattern_,body_]] :>
    RuleDelayed[pattern,IntegralReductionRuleMatch[moduleName,HoldComplete[body]]]]);
integralEvaluateReductionRule[IntegralReductionRuleMatch[_String,body_HoldComplete]] := ReleaseHold[body];

integralModuleAdmission[name_String][input_,context_Association,origin_Association,target_Symbol] := Module[
  {definition,prepared,condition,work,failure},
  definition=$integralReductionModules[name];
  If[KeyExistsQ[definition,"Rule"],
    prepared=Replace[{input,context},definition["PreparedRule"]];
    If[!MatchQ[prepared,IntegralReductionRuleMatch[name,_HoldComplete]],Return[None]];
    If[KeyExistsQ[definition,"When"],
      condition=definition["When"][input,context];
      If[FailureQ[condition],Return[condition]];
      If[condition=!=True,Return[None]]]
    ,prepared=definition["Prepare"][input,context]];
  (* A delayed rule stores executable code, including unchosen error branches.
     Check its actual result only after execution, never its held RHS. *)
  If[!KeyExistsQ[definition,"Rule"],
    failure=integralReductionCheckFailure[name,prepared,"Preparation"];
    If[FailureQ[failure],Return[failure]]];
  If[prepared===None,Return[None]];
  If[MatchQ[prepared,_IntegralReductionRemainder],
    If[SameQ[input,prepared[[1]]],Return[Failure["IntegralReductionMadeNoProgress",<|"Method"->name|>]]];
    Return[If[target===IntegralReductionOutcome && !TrueQ[$integralReductionContinueOutcomes],
      integralReductionOutcomePlan[prepared,origin,name],
      integralReductionSelectRemainder[prepared,target,context,origin]]]];
  work=IntegralReductionWork[name,prepared,origin];
  <|"Input"->work,"Steps"->{IntegralPipelineStep[integralExecuteReduction,{target}]}|>
];
