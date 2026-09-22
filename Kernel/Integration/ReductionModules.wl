(* Mathematical modules declare capabilities, never routing decisions. The
   loader discovers implementation files; this boundary derives the index and
   operation contract. A declaration alone never proves applicability. *)
ClearAll[DefineIntegralReduction,DescribeIntegralReduction,ExplainIntegralReduction,
  IntegralReductionNotApplicable,integralDefineRepresentation,integralModuleAdmission,integralReductionStructure,
  integralReductionStructureFields,integralReductionKeys,integralReductionDefinitionFailure,
  integralNormalizeReductionStructure,integralCompileReductionRule,integralEvaluateReductionRule,
  integralCompileReduction,integralCompileReductionModules,integralLoadReductionModule,integralReductionReady];
$integralReductionModules=<||>;
$integralReductionDeclarations=<||>;
$integralReductionStructures=<||>;
$integralAdmissionTrace=False;
$integralReductionDeclarationOpen=True;
$integralReductionSourceFile=None;
$integralReductionSourceFailure=None;
$integralReductionCompilationStatus=Missing["SourceLoadInProgress"];

integralReductionReady[] := Which[
  FailureQ[$integralReductionCompilationStatus],$integralReductionCompilationStatus,
  !TrueQ[$integralReductionCompilationStatus],Failure["IntegralReductionModulesNotCompiled",<||>],
  !AssociationQ[$EFTrixLoadedSourceIdentity],Failure["EFTrixSourceLoadNotVerified",<||>],
  True,True
];

integralReductionStructure[_] := <||>;
integralReductionStructureFields[_] := {};
integralNormalizeReductionStructure[_Symbol,structure_Association] := Module[{result=structure},
  If[!AllTrue[Intersection[Keys[result],{"CoordinateKinds","CoordinateRoles"}],
      MatchQ[result[#],{___String}]&],Return[Failure["CoordinateRoleListRequired",<||>]]];
  If[KeyExistsQ[result,"CoordinateKinds"],
    AssociateTo[result,"CoordinateKinds"->Sort[DeleteDuplicates[result["CoordinateKinds"]]]]];
  If[KeyExistsQ[result,"CoordinateRoles"],
    AssociateTo[result,"CoordinateRoles"->Sort[result["CoordinateRoles"]]]];
  KeySort[result]
];
integralReductionKeys[head_Symbol,facts_Association] := Module[{templates,normalized},
  normalized=integralNormalizeReductionStructure[head,facts];
  If[FailureQ[normalized],Return[normalized]];
  templates=Lookup[$integralReductionStructures,head,{}];
  integralReductionStructureKey[KeyTake[normalized,#]]&/@
    Select[templates,ContainsAll[Keys[normalized],#]&]
];
integralMethodKeys[input_] := Module[{facts=integralReductionStructure[input]},
  If[FailureQ[facts],facts,integralReductionKeys[Head[input],facts]]
];

DefineIntegralReduction::invalid="Invalid integral reduction module `1`: `2`.";
integralReductionDefinitionFailure[name_,reason_,details_:<||>] := Module[{failure},
  failure=Failure["InvalidIntegralReductionModule",Join[<|"Name"->name,"Reason"->reason|>,details]];
  If[StringQ[$integralReductionSourceFile] && !FailureQ[$integralReductionSourceFailure],
    $integralReductionSourceFailure=failure];
  Message[DefineIntegralReduction::invalid,name,reason];
  failure
];

(* Each discovered file owns one declaration. Keep a local failure even if
   source code suppresses its message or discards its return value. This is a
   declaration boundary for trusted Wolfram source, not a code sandbox. *)
integralLoadReductionModule[file_String] := Module[{before,result,names},
  If[!TrueQ[$integralReductionDeclarationOpen],Return[integralReductionDefinitionFailure[file,
    "DeclareInAReductionSourceFileAndStartAFreshKernel"]]];
  before=$integralReductionDeclarations;
  result=Block[{$integralReductionSourceFile=file,$integralReductionSourceFailure=None},
    With[{loaded=CheckAbort[Check[Get[file],$Failed],$Aborted]},Which[
      FailureQ[$integralReductionSourceFailure],$integralReductionSourceFailure,
      loaded===$Failed || loaded===$Aborted,
        Failure["IntegralReductionSourceLoadFailed",<|"File"->file,"Result"->loaded|>],
      FailureQ[loaded],loaded,
      True,True]]];
  names=Complement[Keys[$integralReductionDeclarations],Keys[before]];
  If[!FailureQ[result] && Length[names]=!=1,
    result=integralReductionDefinitionFailure[file,"OneDeclarationPerReductionSourceFileRequired",
      <|"Declarations"->names|>]];
  If[FailureQ[result],$integralReductionDeclarations=before];
  result
];

(* Collect declarations while every module defines its mathematics. Compile
   only after all source files have loaded, so filenames cannot determine
   whether a representation's structural schema is visible to an author. *)
DefineIntegralReduction[name_String,spec_Association] := Module[{},
  If[!TrueQ[$integralReductionDeclarationOpen],Return[integralReductionDefinitionFailure[name,
    "DeclareInAReductionSourceFileAndStartAFreshKernel"]]];
  If[!StringQ[$integralReductionSourceFile] || $InputFileName=!=$integralReductionSourceFile,
    Return[integralReductionDefinitionFailure[name,"DeclareInTheDiscoveredReductionSourceFile"]]];
  If[KeyExistsQ[spec,"Plan"],Return[integralReductionDefinitionFailure[name,
    "UseMathematicalPreparationEvaluationAndSummation"]]];
  If[name==="" || KeyExistsQ[$integralReductionDeclarations,name],
    Return[integralReductionDefinitionFailure[name,"UniqueNonemptyNameRequired"]]];
  AssociateTo[$integralReductionDeclarations,name->Join[<|"Input"->Association,
    "Target"->BareIntegralEvaluationIR|>,spec]];
  IntegralReductionDefinition[name]
];
DefineIntegralReduction[args___] := integralReductionDefinitionFailure[HoldForm[{args}],"NameAndDeclarationRequired"];

(* Representation adapters belong to the framework. Their explicit pipelines
   are not part of the author-facing mathematical reduction declaration. *)
integralDefineRepresentation[name_String,spec_Association] :=
  If[TrueQ[$integralReductionDeclarationOpen] && $integralReductionSourceFile===None &&
      !KeyExistsQ[$integralReductionDeclarations,name] &&
      Sort[Keys[KeyDrop[spec,{"Structure","Priority","Context"}]]]==={"Domain","Input","Plan","Target"},
    AssociateTo[$integralReductionDeclarations,name->spec];IntegralReductionDefinition[name],
    integralReductionDefinitionFailure[name,"InvalidRepresentationAdapterDeclaration"]];

integralCompileReductionModules[] := Module[{result,saved,tag},
  $integralReductionDeclarationOpen=False;
  saved={$integralReductionModules,$integralReductionStructures,$integralMethodIndex,
    $integralMethodCandidates,$integralContextFields};
  result=Catch[KeyValueMap[Function[{name,spec},Module[{compiled=integralCompileReduction[name,spec]},
    If[FailureQ[compiled],Throw[compiled,tag]]]],$integralReductionDeclarations];True,tag];
  $integralReductionDeclarations=<||>;
  If[FailureQ[result],
    {$integralReductionModules,$integralReductionStructures,$integralMethodIndex,
      $integralMethodCandidates,$integralContextFields}=saved];
  $integralReductionCompilationStatus=result;
  result
];

integralCompileReduction[name_String,spec_Association] := Module[
  {required,allowed,scopes,fields,priority,definition,templates,contexts,forms,rule},
  If[name==="" || KeyExistsQ[$integralReductionModules,name],
    Return[integralReductionDefinitionFailure[name,"UniqueNonemptyNameRequired"]]];
  required={"Input","Target","Domain"};
  allowed=Join[required,{"Structure","Priority","Context","Prepare","Prepared","Evaluate","Summation","Plan","Rule","When"}];
  If[!ContainsAll[Keys[spec],required] || Complement[Keys[spec],allowed]=!={} ||
      !MatchQ[Lookup[spec,"Input",None],_Symbol] || !MatchQ[Lookup[spec,"Target",None],_Symbol] ||
      !StringQ[spec["Domain"]] || spec["Domain"]==="",
    Return[integralReductionDefinitionFailure[name,"InputTargetAndMathematicalDomainRequired"]]];
  forms=Boole[KeyExistsQ[spec,#]]&/@{"Plan","Rule","Prepare"};
  If[Total[forms]=!=1 ||
      (KeyExistsQ[spec,"Plan"] && !MatchQ[spec["Plan"],_Symbol]) ||
      (KeyExistsQ[spec,"Rule"] && !MatchQ[spec["Rule"],_RuleDelayed]) ||
      (!KeyExistsQ[spec,"Prepare"] && Intersection[Keys[spec],{"Prepared","Evaluate","Summation"}]=!={}),
    Return[integralReductionDefinitionFailure[name,"OnePreparationContractOrDelayedRuleRequired"]]];
  If[KeyExistsQ[spec,"Prepare"] &&
      (!KeyExistsQ[spec,"Evaluate"] ||
        !AllTrue[Lookup[spec,{"Prepare","Evaluate"}],MatchQ[#,_Symbol]&] ||
        (KeyExistsQ[spec,"Prepared"] && !MatchQ[spec["Prepared"],_Symbol]) ||
        (KeyExistsQ[spec,"Summation"] && (!MatchQ[spec["Summation"],_Symbol] || spec["Target"]=!=BareIntegralEvaluationIR))),
    Return[integralReductionDefinitionFailure[name,"MathematicalPreparationEvaluationOrSummationRequired"]]];
  If[KeyExistsQ[spec,"When"] && (!KeyExistsQ[spec,"Rule"] || !MatchQ[spec["When"],_Symbol]),
    Return[integralReductionDefinitionFailure[name,"RulePredicateSymbolRequired"]]];
  If[KeyExistsQ[spec,"Rule"],
    rule=integralCompileReductionRule[name,spec["Rule"]];
    If[FailureQ[rule],Return[integralReductionDefinitionFailure[name,rule[[1]]]]]];
  scopes=Lookup[spec,"Structure",<||>];If[AssociationQ[scopes],scopes={scopes}];
  fields=integralReductionStructureFields[spec["Input"]];
  If[!MatchQ[scopes,{__Association}] ||
      !AllTrue[scopes,Complement[Keys[#],fields]==={}&],
    Return[integralReductionDefinitionFailure[name,"UnknownMathematicalStructureFields",<|"AllowedFields"->fields|>]]];
  scopes=DeleteDuplicates[integralNormalizeReductionStructure[spec["Input"],#]&/@scopes];
  If[AnyTrue[scopes,FailureQ],Return[integralReductionDefinitionFailure[name,"InvalidMathematicalStructure"]]];
  priority=Lookup[spec,"Priority",100];
  If[!IntegerQ[priority],Return[integralReductionDefinitionFailure[name,"IntegerPriorityRequired"]]];
  contexts=Lookup[spec,"Context",<||>];
  If[AssociationQ[contexts] && KeyExistsQ[contexts,"Endpoint"],
    Return[integralReductionDefinitionFailure[name,"ReservedIntegrationContextField",
      <|"Field"->"Endpoint"|>]]];
  If[!AssociationQ[contexts] || !AllTrue[Keys[contexts],StringQ] ||
      !AllTrue[Values[contexts],MatchQ[#,_Symbol]&] ||
      !AllTrue[Intersection[Keys[contexts],Keys[$integralContextFields]],
        contexts[#]===$integralContextFields[#]&],
    Return[integralReductionDefinitionFailure[name,"ConsistentContextConstructorsRequired"]]];
  definition=Join[spec,<|"Name"->name,"Structure"->scopes,"Priority"->priority|>];
  If[KeyExistsQ[spec,"Rule"],
    AssociateTo[definition,"PreparedRule"->rule]];
  AssociateTo[$integralReductionModules,name->definition];
  templates=DeleteDuplicates@Join[Lookup[$integralReductionStructures,spec["Input"],{}],Keys/@scopes];
  AssociateTo[$integralReductionStructures,spec["Input"]->templates];
  KeyValueMap[If[!KeyExistsQ[$integralContextFields,#1],integralRegisterContextField[#1,#2]]&,contexts];
  Scan[integralIndexReduction[name,spec["Input"],spec["Target"],integralReductionStructureKey[#],priority]&,scopes];
  IntegralReductionDefinition[name]
];
IntegralReductionNotApplicable[reason_String] := IntegralReductionNotApplicable[reason,<||>];

(* The rule matches structure only. Its explicit When predicate has the same
   error semantics as Prepare; the matcher must never hide a failed proof.
   The RHS is held until execution and is never rematched or pre-evaluated. *)
integralCompileReductionRule[name_String,rule_RuleDelayed] := Module[{left,right},
  left=Extract[rule,1,HoldComplete];right=Extract[rule,2,HoldComplete];
  If[!FreeQ[left,_Condition|_PatternTest] || !FreeQ[right,_Condition],
    Return[Failure["UseWhenForRuleConditionsOrExplicitPrepare",<||>]]];
  With[{moduleName=name},rule/.HoldPattern[RuleDelayed[pattern_,body_]] :>
    RuleDelayed[pattern,IntegralReductionRuleMatch[moduleName,HoldComplete[body]]]]
];
integralEvaluateReductionRule[IntegralReductionRuleMatch[_String,body_HoldComplete]] := ReleaseHold[body];

integralModuleAdmission[name_String][input_,context_Association,origin_Association,target_Symbol] := Module[
  {definition,prepared,condition,key=None,work,failure,adapterInput},
  definition=$integralReductionModules[name];
  If[KeyExistsQ[definition,"Plan"],
    adapterInput=integralReductionAdapterInput[input,origin];
    Return[If[FailureQ[adapterInput],adapterInput,definition["Plan"][adapterInput,context,target]]]];
  If[KeyExistsQ[definition,"Rule"],
    prepared=Replace[{input,context},definition["PreparedRule"]];
    If[!MatchQ[prepared,IntegralReductionRuleMatch[name,_HoldComplete]],
      Return[integralAdmissionNotApplicable[name,"IntegralPatternNotMatched"]]];
    If[KeyExistsQ[definition,"When"],
      condition=definition["When"][input,context];
      If[FailureQ[condition],Return[condition]];
      If[condition===False,Return[integralAdmissionNotApplicable[name,"MathematicalConditionNotSatisfied"]]];
      If[condition=!=True,Return[Failure["IntegralReductionConditionNotBoolean",
        <|"Method"->name,"Result"->condition|>]]]]
    ,prepared=definition["Prepare"][input,context]];
  (* A delayed rule stores executable code, including unchosen error branches.
     Check its actual result only after execution, never its held RHS. *)
  If[!KeyExistsQ[definition,"Rule"],
    failure=integralReductionCheckFailure[name,prepared,"Preparation"];
    If[FailureQ[failure],Return[failure]]];
  If[MatchQ[prepared,IntegralReductionNotApplicable[_String,_Association]],
    Return[integralAdmissionNotApplicable[name,prepared[[1]],prepared[[2]]]]];
  If[MatchQ[prepared,_IntegralReductionRemainder],
    If[SameQ[input,prepared[[1]]],Return[Failure["IntegralReductionMadeNoProgress",<|"Method"->name|>]]];
    Return[If[target===IntegralReductionOutcome,integralReductionOutcomePlan[prepared,origin,name],
      integralReductionSelectRemainder[prepared,target,context,origin]]]];
  If[KeyExistsQ[definition,"Prepared"] && Head[prepared]=!=definition["Prepared"],Return[Failure["IntegralReductionPreparationTypeMismatch",
    <|"Method"->name,"Expected"->definition["Prepared"],"Actual"->Head[prepared]|>]]];
  If[KeyExistsQ[definition,"Summation"],
    key=definition["Summation"][prepared];
    failure=integralReductionCheckFailure[name,key,"SummationDomain"];
    If[FailureQ[failure],Return[failure]];
    key=IntegralReductionGroup[Lookup[definition,"Prepared",All],definition["Summation"],key]];
  work=IntegralReductionWork[name,prepared,origin,key];
  If[key===None,
    <|"Input"->work,"Steps"->{IntegralPipelineStep[integralExecuteReduction,{target}]},"Summation"->None|>,
    <|"Input"->work,"Steps"->{},"Summation"-><|
      "Key"->key,"PreparedHead"->IntegralReductionWork,"PreparedKey"->integralReductionWorkKey,
      "Sources"->integralReductionWorkSources,
      "Steps"->{IntegralPipelineStep[integralExecuteReductionGroup,{definition["Evaluate"],target}]}|>|>]
];

DescribeIntegralReduction[] := Module[{ready=integralReductionReady[]},
  If[FailureQ[ready],ready,KeyDrop[#,{"PreparedRule"}]&/@Values[$integralReductionModules]]];
DescribeIntegralReduction[name_String] := Module[{ready=integralReductionReady[]},
  If[FailureQ[ready],Return[ready]];
  If[KeyExistsQ[$integralReductionModules,name],KeyDrop[$integralReductionModules[name],{"PreparedRule"}],
    Failure["UnknownIntegralReductionModule",<|"Name"->name|>]]];

(* Explicit admission inspection of a current integral, never an accessor of
   an already evaluated result. It proves scope/prepares representations, but
   does not run a selected evaluation pipeline or return a completion claim. *)
ExplainIntegralReduction[input_,target_Symbol,context_Association:<||>] := Module[
  {prepared,selection,trace,facts,keys,candidates,candidateSet,declared,excluded,attempted,ready=integralReductionReady[]},
  If[FailureQ[ready],Return[ready]];
  If[MemberQ[{BareIntegralEvaluationIR,BareMatrixElementIR},Head[input]],
    Return[Failure["UnevaluatedMathematicalIntegralRequired",<||>]]];
  prepared=integralPrepareContext[context];If[FailureQ[prepared],Return[prepared]];
  prepared=Append[prepared,"Endpoint"->Unique["scalarEndpoint$"]];
  facts=integralReductionStructure[input];If[FailureQ[facts],Return[facts]];
  keys=integralReductionKeys[Head[input],facts];
  If[FailureQ[keys],Return[keys]];
  candidates=Lookup[integralMethodCandidates[Head[input],target,keys],"Name",{}];
  candidateSet=AssociationMap[True&,candidates];
  declared=Select[Values[$integralReductionModules],#["Input"]===Head[input] && #["Target"]===target&];
  excluded=KeyTake[#,{"Name","Domain","Structure"}]&/@Select[declared,!KeyExistsQ[candidateSet,#["Name"]]&];
  trace=Reap[selection=Block[{$integralAdmissionTrace=True},integralSelectMethod[input,target,prepared]],
    integralAdmissionTrace][[2]];
  trace=If[trace==={}, {},First[trace]];
  attempted=AssociationMap[True&,
    Lookup[Select[trace,#["Input"]===Head[input] && #["Target"]===target&],"Name",{}]];
  <|"Input"->Head[input],"Target"->target,
    "MathematicalStructure"->integralNormalizeReductionStructure[Head[input],facts],
    "ExcludedByStructure"->excluded,"Admissions"->trace,
    "NotReached"->Select[candidates,!KeyExistsQ[attempted,#]&],
    "Decision"->Which[FailureQ[selection],selection,integralAdmissionNotApplicableQ[selection],
      integralAdmissionNotApplicableData[selection],True,"Admitted"],"EvaluationExecuted"->False|>
];
ExplainIntegralReduction[task_IntegralTaskIR,context_Association:<||>] := Module[{valid},
  valid=ValidateIntegralTaskIR[task];If[FailureQ[valid],Return[valid]];
  ExplainIntegralReduction[integralTaskMathematicalInput[task,bareEvaluationSourceBinding[task]],BareIntegralEvaluationIR,context]
];
