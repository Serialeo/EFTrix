(* The family stage follows source transformations until a shared collection,
   a completed value or an integral no method accepts. Shared collections
   stop after classification; their items are executed by the reduction stage
   that consumes this inventory. Completed values are carried forward verbatim.
   A reduction result may also carry shared collections whose items are not
   all complete. A member with an outcome continues in its collection; a
   member without one, from a family stage, is represented by it. *)
ClearAll[bareContinueReductions,
  bareReductionResult,bareZeroOutcomeQ,bareOutcomeStage,bareReduceFamilies,bareMasterCombinationOutcome,
  bareMasterCombinationConstantQ,bareMasterCombinationValue,bareCompleteMasterReduction,
  bareReduceRound,bareCollectionSourceIDs,bareCollectionStage,bareProjectFamilies,bareOuterGroups,
  bareSimplifyValues];

bareMasterCombinationOutcome[outcome_IntegralReductionOutcome] := If[outcome[[2,"Kind"]]==="Value",
  IntegralReductionOutcome[outcome[[1]],Join[KeyDrop[outcome[[2]],{"Kind","Expression"}],
    <|"Kind"->"MasterCombination","Combination"->MasterIntegralCombination[
      {Lookup[outcome[[2,"Sources"]],"ID"],"MasterCombination"},
      KeyTake[outcome[[2]],{"Expression"}]]|>]],outcome];

bareMasterCombinationConstantQ[outcome_IntegralReductionOutcome] :=
  outcome[[2,"Kind"]]==="MasterCombination" && KeyExistsQ[outcome[[2,"Combination",2]],"Expression"];
bareMasterCombinationValue[outcome_IntegralReductionOutcome] :=
  IntegralReductionOutcome[outcome[[1]],Join[KeyDrop[outcome[[2]],{"Kind","Combination"}],
    outcome[[2,"Combination",2]],<|"Kind"->"Value"|>]];

(* An absent source outcome is zero. An identically zero value, constant
   combination or integrand is known at the operation that produced it and
   is not recorded, so no later stage or report carries it. *)
bareZeroOutcomeQ[IntegralReductionOutcome[_,data_Association]] := Switch[data["Kind"],
  "Value",data["Expression"]===0,
  "MasterCombination",Lookup[data["Combination"][[2]],"Expression",None]===0,
  "Remainder",AssociationQ[data["Integral"]] && data["Integral"]["Expression"]===0,
  _,False];

(* The stage an unfinished outcome waits for: reduction of a source integral,
   evaluation of its masters, or the outer integration of a source integral
   whose masters are evaluated (it carries their analytic domain). *)
bareOutcomeStage[IntegralReductionOutcome[_,data_Association]] := Which[
  data["Kind"]==="MasterCombination" ||
    (data["Kind"]==="Remainder" && !AssociationQ[data["Integral"]]),"Masters",
  data["Kind"]==="Remainder" && KeyExistsQ[data["Integral"],"AnalyticDomain"],"Outer",
  data["Kind"]==="Remainder","Reduction",
  True,None];

bareReductionResult[metadata_Association,sourceData_Association,outcomes_List,collections_List:{}] := With[
  {nonzero=Select[outcomes,!bareZeroOutcomeQ[#]&]},
  BareIntegralReductionResult[Join[KeyDrop[metadata,"MasterCatalog"],<|
    "IntegrationContext"->bareMathematicalContext[metadata["IntegrationContext"]],
    "SourceBindings"->sourceData["SourceBindings"],
    "Outcomes"->
      If[metadata["Request"]["Goal"]==="IBPMasterCombination",bareMasterCombinationOutcome/@nonzero,nonzero]|>,
    If[collections==={},<||>,<|"Collections"->collections|>]]]];

(* The members a carried collection has not completed. *)
bareCollectionSourceIDs[record_Association] := integralSourceIDs[record["MemberSources"][[
  Complement[Range[Length[record["MemberSources"]]],Lookup[record,"Completed",{}]]]]];

(* A carried collection waits for the stage of the round that prepared it. *)
bareCollectionStage[record_Association,remaining_List,stage_] := Which[
  KeyExistsQ[record,"Stage"],record["Stage"],
  stage=!=All,stage,
  True,Replace[SelectFirst[remaining,IntersectingQ[Lookup[#[[2,"Sources"]],"ID"],bareCollectionSourceIDs[record]]&,None],
    {None->"Reduction",outcome_:>bareOutcomeStage[outcome]}]];

(* Every target in these net projections is an ACTUAL returned master. The
   inventory classifies that basis once; no native reduction is repeated. *)
bareCompleteMasterReduction[result_BareIntegralReductionResult] := Module[
  {data=result[[1]],indices,projections,invariants,inventory},
  If[KeyExistsQ[data,"MasterCatalog"],Return[result]];
  indices=Select[Range[Length[data["Outcomes"]]],
    KeyExistsQ[data["Outcomes"][[#,2,"Combination",2]],"Projection"]&];
  projections=data["Outcomes"][[#,2,"Combination",2,"Projection"]]&/@indices;
  invariants=ibpCommonFamilyInvariants[projections];
  inventory=BuildIBPFamilyInventory[invariants["Projections"]];
  BareIntegralReductionResult[Append[data,"MasterCatalog"-><|
    "Families"->Map[Function[class,<|"Problem"->class["MergedProblem"],
      "Masters"->class["MergedProblem"][[2,"Targets"]],
      "RepresentativeCore"->class["RepresentativeCore"],"Members"->class["Members"]|>],
      inventory[[2,"Classes"]]],
    "SourceOutcomeIndices"->indices,"InverseInvariantRules"->invariants["InverseRules"]|>]]
];

(* The family stage executes items with isolation. A source whose item
   failed keeps its own integral, as a remainder no method has produced, for
   a later invocation. FamilyProgress of an assembly stage holds the sources
   an interrupted family stage completed; they are not executed again. *)
bareProjectFamilies[assembly_BareIntegralAssemblyResult,workers_Integer,context_Association,
    run_Association] := Module[{data=assembly[[1]],sourceData,inputs,progress,paused,outcomes},
  sourceData=bareSourceCollectionData[data["IntegralTasks"]];
  inputs=MapThread[integralTaskInput,{data["IntegralTasks"],sourceData["SourceBindings"]}];
  progress=Lookup[data,"FamilyProgress",<||>];
  paused=integralExecuteCollection[inputs,context,workers,IntegralReductionOutcome,True,
    <|"Isolate"->True,"ItemTimeSeconds"->Lookup[run,"ItemTimeSeconds",Infinity],
      "Completed"->Lookup[progress,"Completed",{}]|>];
  If[FailureQ[paused],Return[paused]];
  outcomes=Join[paused["Evaluations"],Association@KeyValueMap[
    {#1}->integralReductionOutcome[IntegralReductionRemainder[#2],integralReductionOrigin[#2],None]&,
    paused["FailedInputs"]]];
  If[AnyTrue[outcomes,FailureQ],Return[SelectFirst[outcomes,FailureQ]]];
  <|"Result"->BareIntegralFamilyInventoryResult[Join[
      KeyTake[data,{"Request","Presentation"}],
      <|"IntegrationContext"->bareMathematicalContext[data["IntegrationContext"]],
        "SourceBindings"->sourceData["SourceBindings"],
        "Bindings"->paused["Bindings"],"Outcomes"->KeySort@Select[outcomes,!bareZeroOutcomeQ[#]&],
        "Collections"->paused["Collections"]|>]],
    "Failures"->paused["Failures"],"Used"->{}|>
];

(* A round executes items with isolation: a failed item keeps its input and
   its failure is returned beside the result; a failed collection is carried
   with its completed items. Run options: Exclude lists source IDs this
   invocation no longer executes; ItemTimeSeconds bounds one item;
   ItemResults offers recorded collection item results, and the identities
   used are returned. *)
bareReduceFamilies[inventory_BareIntegralFamilyInventoryResult,workers_Integer,context_Association,
    run_Association] := Module[{data=inventory[[1]],outcomes},
  outcomes=integralResumeCollections[<|"Bindings"->data["Bindings"],"Evaluations"->data["Outcomes"],
    "Collections"->data["Collections"]|>,context,workers,IntegralReductionOutcome,
    <|"Isolate"->True,"ItemTimeSeconds"->Lookup[run,"ItemTimeSeconds",Infinity],
      "ItemResults"->Lookup[run,"ItemResults",<||>]|>];
  If[FailureQ[outcomes],Return[outcomes]];
  <|"Result"->bareReductionResult[KeyTake[data,{"Request","IntegrationContext","Presentation"}],
      bareReductionSourceData[data],Values[outcomes["Evaluations"]],
      Append[#,"Stage"->"Reduction"]&/@outcomes["Collections"]],
    "Failures"->outcomes["Failures"],"Used"->outcomes["UsedItemResults"]|>
];

(* A stage acts only on the outcomes and carried collections waiting for it;
   every other unfinished outcome is carried unchanged to the stage it waits
   for. *)
bareContinueReductions[reduction_BareIntegralReductionResult,workers_Integer,context_Association,
    stage_,run_Association] := Module[
  {data=reduction[[1]],complete,pending,remaining,held,inputs,outcomes,analytic,exclude,
   excludedQ,waitingQ,collections,restoredQ,restored,kept,failed,carried,outcomeIDs,waitingIDs,progress,resuming},
  analytic=data["Request"]["Goal"]==="AnalyticValue";
  progress=Lookup[data,"ReductionProgress",<||>];
  resuming=KeyExistsQ[progress,"Stage"] && (stage===All || progress["Stage"]===stage);
  exclude=Union[Lookup[run,"Exclude",{}],If[resuming,progress["CompletedSources"],{}]];
  excludedQ[ids_List] := IntersectingQ[ids,exclude];
  waitingQ[outcome_] := (stage===All || bareOutcomeStage[outcome]===stage) &&
    !excludedQ[Lookup[outcome[[2,"Sources"]],"ID"]];
  complete=Select[data["Outcomes"],#[[2,"Kind"]]==="Value" ||
    (#[[2,"Kind"]]==="MasterCombination" && (!analytic || bareMasterCombinationConstantQ[#]))&];
  If[analytic,complete=If[bareMasterCombinationConstantQ[#],bareMasterCombinationValue[#],#]&/@complete];
  pending=Select[data["Outcomes"],#[[2,"Kind"]]==="Remainder" ||
    (analytic && #[[2,"Kind"]]==="MasterCombination" && !bareMasterCombinationConstantQ[#])&];
  remaining=Select[pending,waitingQ];
  held=Select[pending,!waitingQ[#]&];
  collections=Lookup[data,"Collections",{}];
  (* A collection continues only from members waiting in this round, or
     from members that have no outcome of their own. *)
  outcomeIDs=integralSourceIDs[#[[2,"Sources"]]&/@data["Outcomes"]];
  waitingIDs=integralSourceIDs[#[[2,"Sources"]]&/@remaining];
  restoredQ[record_] := (stage===All || record["Stage"]===stage) && !excludedQ[bareCollectionSourceIDs[record]] &&
    !IntersectingQ[Complement[bareCollectionSourceIDs[record],waitingIDs],outcomeIDs];
  restored=Select[collections,restoredQ];
  kept=Select[collections,!restoredQ[#]&];
  inputs=IntegralReductionInput[If[#[[2,"Kind"]]==="MasterCombination",#[[2,"Combination"]],#[[2,"Integral"]]],KeyTake[#[[2]],
    {"Sources","AnalyticContext"}]]&/@remaining;
  outcomes=If[inputs==={} && restored==={},
    <|"Evaluations"-><||>,"Failures"->{},"FailedIndices"->{},"Collections"->{},"UsedItemResults"->{}|>,
    integralExecuteCollection[inputs,context,workers,IntegralReductionOutcome,False,<|"Isolate"->True,
      "Restored"->restored,"ItemTimeSeconds"->Lookup[run,"ItemTimeSeconds",Infinity],
      "ItemResults"->Lookup[run,"ItemResults",<||>]|>]];
  If[FailureQ[outcomes],Return[outcomes]];
  failed=remaining[[Select[outcomes["FailedIndices"],#<=Length[remaining]&]]];
  carried=Append[#,"Stage"->bareCollectionStage[#,remaining,stage]]&/@outcomes["Collections"];
  <|"Result"->bareReductionResult[KeyDrop[data,Join[{"SourceBindings","Outcomes",
        "Collections","ItemResults"},If[resuming,{"ReductionProgress"},{}]]],
      bareReductionSourceData[data],Join[complete,held,failed,Values[outcomes["Evaluations"]]],Join[kept,carried]],
    "Failures"->outcomes["Failures"],"Used"->outcomes["UsedItemResults"]|>
];

(* The groups of the outer integration are the items its shared collection
   classifies: sources whose integrals share binders and domains are combined
   by linearity. Classification pauses before any item is evaluated; only the
   source IDs of each group are returned, and a source that reaches no shared
   collection is its own group. *)
bareOuterGroups[reduction_BareIntegralReductionResult,workers_Integer,context_Association,exclude_List] := Module[
  {outcomes,inputs,paused,grouped={},ids,rest},
  outcomes=Select[reduction[[1,"Outcomes"]],bareOutcomeStage[#]==="Outer" &&
    !IntersectingQ[Lookup[#[[2,"Sources"]],"ID"],exclude]&];
  If[outcomes==={},Return[{}]];
  inputs=IntegralReductionInput[#[[2,"Integral"]],KeyTake[#[[2]],{"Sources","AnalyticContext"}]]&/@outcomes;
  paused=Block[{$integralItemRecorder=None},
    integralExecuteCollection[inputs,context,workers,IntegralReductionOutcome,True,<|"Isolate"->True|>]];
  If[FailureQ[paused],Return[paused]];
  Do[grouped=Join[grouped,Map[Function[members,
      Sort@integralSourceIDs[Lookup[paused["Bindings"],Flatten[record["SourceGroups"][[members]]]]]],
      $integralReductionModules[record["Method"]]["Collection"]["ItemMembers"][record["Context"]]]],
    {record,paused["Collections"]}];
  ids=Lookup[#[[2,"Sources"]],"ID"]&/@outcomes;
  rest=Select[ids,!IntersectingQ[#,Flatten[grouped,1]]&];
  Join[grouped,Sort/@rest]
];

(* The completed values of a group are simplified exactly under the
   conditions of their analytic context before the stage is written. *)
bareSimplifyValues[reduction_BareIntegralReductionResult,group_List] := BareIntegralReductionResult[
  Append[reduction[[1]],"Outcomes"->Map[Function[outcome,
    If[outcome[[2,"Kind"]]==="Value" && SubsetQ[group,Lookup[outcome[[2,"Sources"]],"ID"]],
      IntegralReductionOutcome[outcome[[1]],Append[outcome[[2]],"Expression"->analyticValueSimplify[
        outcome[[2,"Expression"]],And@@Lookup[outcome[[2,"AnalyticContext"]],"Conditions",{}]]]],
      outcome]],reduction[[1,"Outcomes"]]]]];

bareReduceRound[input_,workers_Integer,context_Association,stage_,run_Association] := Switch[Head[input],
  BareIntegralAssemblyResult,bareProjectFamilies[input,workers,context,run],
  BareIntegralFamilyInventoryResult,bareReduceFamilies[input,workers,context,run],
  _,bareContinueReductions[input,workers,context,stage,run]];

(* Accessors of the reduction stage. The stage is consumed as produced. *)
ClearAll[bareReductionSourceData,BareIntegralReductionOutcomes,BareIntegralMasterCatalog];
bareReductionSourceData[data_Association] := KeyTake[data,{"SourceBindings"}];
BareIntegralReductionOutcomes[BareIntegralReductionResult[data_Association]] := data["Outcomes"];
BareIntegralReductionOutcomes[___] := Failure["BareIntegralReductionResultRequired",<||>];
BareIntegralMasterCatalog[BareIntegralReductionResult[data_Association]] :=
  Lookup[data,"MasterCatalog",Failure["CompletedMasterReductionRequired",<||>]];
BareIntegralMasterCatalog[___] := Failure["BareIntegralReductionResultRequired",<||>];
