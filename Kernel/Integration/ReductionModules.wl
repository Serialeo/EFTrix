(* Mathematical modules declare the structure of the integrals they compute.
   The loader discovers implementation files; this boundary derives the index
   and operation contract. A module either computes an integral of its form or
   reports that the integral is not of its form (None). *)
ClearAll[DefineIntegralReduction,integralModuleAdmission,integralReductionStructure,
  integralReductionKeys,integralInputForm,integralMethodKeys,
  integralNormalizeReductionStructure,integralCompileReductionRule,integralEvaluateReductionRule,
  integralCompileReduction,integralCompileReductionModules,integralLoadReductionModule,integralReductionReady];
$integralReductionModules=<||>;
$integralReductionDeclarations=<||>;
$integralReductionStructures=<||>;
$integralReductionCompilationStatus=Missing["SourceLoadInProgress"];

integralReductionReady[] := If[FailureQ[$integralReductionCompilationStatus],
  $integralReductionCompilationStatus, True];

integralReductionStructure[_] := <||>;
integralNormalizeReductionStructure[structure_Association] := Module[{result=structure},
  If[KeyExistsQ[result,"CoordinateRoles"],
    AssociateTo[result,"CoordinateRoles"->Sort[result["CoordinateRoles"]]]];
  KeySort[result]
];
integralReductionKeys[form_,facts_Association] := Module[{templates,normalized},
  normalized=integralNormalizeReductionStructure[facts];
  templates=Lookup[$integralReductionStructures,form,{}];
  KeyTake[normalized,#]&/@
    Select[templates,ContainsAll[Keys[normalized],#]&]
];
(* A module's input form is the record form of its input; an integral is a
   plain association. *)
integralInputForm[input_] := If[AssociationQ[input],recordForm[input],Head[input]];
integralMethodKeys[input_] := Module[{facts=integralReductionStructure[input]},
  If[FailureQ[facts],facts,integralReductionKeys[integralInputForm[input],facts]]
];

(* Each discovered implementation file declares one module. Declarations are
   collected while the files load and compiled once all of them are present. *)
integralLoadReductionModule[file_String] := With[
  {loaded=CheckAbort[Check[Get[file],$Failed],$Aborted]},
  Which[loaded===$Failed || loaded===$Aborted,
      Failure["IntegralReductionSourceLoadFailed",<|"File"->file,"Result"->loaded|>],
    FailureQ[loaded],loaded,
    True,True]];

DefineIntegralReduction[name_String,spec_Association] := (
  AssociateTo[$integralReductionDeclarations,name->Join[<|"Input"->Association|>,spec]];
  Null);

integralCompileReductionModules[] := (
  KeyValueMap[integralCompileReduction,$integralReductionDeclarations];
  $integralReductionDeclarations=<||>;
  $integralReductionCompilationStatus=True);

integralCompileReduction[name_String,spec_Association] := Module[
  {scopes,priority,definition,templates,contexts},
  scopes=Lookup[spec,"Structure",<||>];If[AssociationQ[scopes],scopes={scopes}];
  scopes=DeleteDuplicates[integralNormalizeReductionStructure/@scopes];
  priority=Lookup[spec,"Priority",100];
  contexts=Lookup[spec,"Context",<||>];
  definition=KeyTake[spec,{"Prepare","When","Evaluate","Collection"}];
  If[KeyExistsQ[spec,"Rule"],
    AssociateTo[definition,"PreparedRule"->integralCompileReductionRule[name,spec["Rule"]]]];
  AssociateTo[$integralReductionModules,name->definition];
  templates=DeleteDuplicates@Join[Lookup[$integralReductionStructures,spec["Input"],{}],Keys/@scopes];
  AssociateTo[$integralReductionStructures,spec["Input"]->templates];
  KeyValueMap[If[!KeyExistsQ[$integralContextFields,#1],AssociateTo[$integralContextFields,#1->#2]]&,contexts];
  Scan[integralIndexReduction[name,spec["Input"],#,priority]&,scopes];
  Null
];

(* The rule matches structure only; an explicit When predicate carries its
   conditions. The RHS is held until execution and is never rematched or
   pre-evaluated. *)
integralCompileReductionRule[name_String,rule_RuleDelayed] := (
  With[{moduleName=name},rule/.HoldPattern[RuleDelayed[pattern_,body_]] :>
    RuleDelayed[pattern,<|"Method"->moduleName,"Body"->HoldComplete[body]|>]]);
integralEvaluateReductionRule[KeyValuePattern[{"Method"->_String,"Body"->body_HoldComplete}]] := ReleaseHold[body];

integralModuleAdmission[name_String][input_,context_Association,origin_Association] := Module[
  {definition,prepared,condition,work},
  definition=$integralReductionModules[name];
  If[KeyExistsQ[definition,"PreparedRule"],
    prepared=Replace[{input,context},definition["PreparedRule"]];
    If[!MatchQ[prepared,KeyValuePattern[{"Method"->name,"Body"->_HoldComplete}]],Return[None]];
    If[KeyExistsQ[definition,"When"],
      condition=definition["When"][input,context];
      If[FailureQ[condition],Return[condition]];
      If[condition=!=True,Return[None]]]
    ,prepared=definition["Prepare"][input,context]];
  If[FailureQ[prepared],Return[prepared]];
  If[prepared===$Failed || prepared===$Aborted,
    Return[Failure["IntegralReductionPreparationFailed",<|"Method"->name,"Cause"->prepared|>]]];
  If[prepared===None,Return[None]];
  If[RecordQ["IntegralReductionRemainder"][prepared],
    If[SameQ[input,prepared["RemainingIntegral"]],Return[Failure["IntegralReductionMadeNoProgress",<|"Method"->name|>]]];
    Return[If[TrueQ[$integralReductionContinueOutcomes],
      integralReductionSelectRemainder[prepared,context,origin],
      integralReductionOutcomePlan[prepared,origin,name]]]];
  work=<|"Method"->name,"Prepared"->prepared,"Origin"->origin|>;
  <|"Input"->work,"Steps"->{{integralExecuteReduction,{}}}|>
];
