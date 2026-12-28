(* Bare stages 03-06: family/reduction results, master continuation, outer grouping and the
   outer integration with its ordered expansion. *)

(* Family inventory and reduction results *)
(* The family stage follows the transformations of each integral until a shared collection,
   a completed value or an integral no method accepts. Shared collections
   stop after classification; their items are executed by the reduction stage
   that consumes this inventory. Completed values are carried forward verbatim.
   A reduction result may also carry shared collections whose items are not
   all complete. A member with an outcome continues in its collection; a
   member without one, from a family stage, is represented by it. *)
ClearAll[bareContinueReductions,
  bareReductionResult,bareZeroOutcomeQ,bareOutcomeStage,bareReduceFamilies,bareMasterCombinationOutcome,
  bareMasterCombinationConstantQ,bareMasterCombinationValue,bareCompleteMasterReduction,
  bareReduceRound,bareCollectionIntegralIDs,bareCollectionStage,bareProjectFamilies];

bareMasterCombinationOutcome[outcome_?(RecordQ["IntegralReductionOutcome"])] := If[outcome[[2,"Kind"]]==="Value",
  <|"Method"->outcome[[1]],"Outcome"->Join[KeyDrop[outcome[[2]],{"Kind","Expression"}],
    <|"Kind"->"MasterCombination","Combination"-><|
      "CombinationID"->{Lookup[outcome[[2,"IntegralBindings"]],"ID"],"MasterCombination"},
      "Combination"->KeyTake[outcome[[2]],{"Expression"}]|>|>]|>,outcome];

bareMasterCombinationConstantQ[outcome_?(RecordQ["IntegralReductionOutcome"])] :=
  outcome[[2,"Kind"]]==="MasterCombination" && KeyExistsQ[outcome[[2,"Combination",2]],"Expression"];
bareMasterCombinationValue[outcome_?(RecordQ["IntegralReductionOutcome"])] :=
  <|"Method"->outcome[[1]],"Outcome"->Join[KeyDrop[outcome[[2]],{"Kind","Combination"}],
    outcome[[2,"Combination",2]],<|"Kind"->"Value"|>]|>;

(* An integral without an outcome is zero. An identically zero value, constant
   combination or integrand is known at the operation that produced it and
   is not recorded, so no later stage or report carries it. *)
bareZeroOutcomeQ[outcome_?(RecordQ["IntegralReductionOutcome"])] := With[{data=outcome["Outcome"]},Switch[data["Kind"],
  "Value",data["Expression"]===0,
  "MasterCombination",Lookup[data["Combination"][[2]],"Expression",None]===0,
  "Remainder",integralPlainQ[data["Integral"]] && data["Integral"]["Expression"]===0,
  _,False]];

(* The stage an unfinished outcome waits for: reduction of an integral,
   evaluation of its masters, or the outer grouping of an integral whose
   masters are evaluated (it carries their analytic domain). *)
bareOutcomeStage[outcome_?(RecordQ["IntegralReductionOutcome"])] := With[{data=outcome["Outcome"]},Which[
  data["Kind"]==="MasterCombination" ||
    (data["Kind"]==="Remainder" && !integralPlainQ[data["Integral"]]),"Masters",
  data["Kind"]==="Remainder" && KeyExistsQ[data["Integral"],"AnalyticDomain"],"Outer",
  data["Kind"]==="Remainder","Reduction",
  True,None]];

bareReductionResult[metadata_Association,bindings_List,outcomes_List,collections_List:{}] := With[
  {nonzero=Select[outcomes,!bareZeroOutcomeQ[#]&]},
  Join[KeyDrop[metadata,"MasterCatalog"],<|
    "IntegralBindings"->bindings,
    "Outcomes"->
      If[metadata["Request"]["Goal"]==="IBPMasterCombination",bareMasterCombinationOutcome/@nonzero,nonzero]|>,
    If[collections==={},<||>,<|"Collections"->collections|>]]];

(* The members a carried collection has not completed. *)
bareCollectionIntegralIDs[record_Association] := integralBindingIDs[record["MemberIntegralBindings"][[
  Complement[Range[Length[record["MemberIntegralBindings"]]],Lookup[record,"Completed",{}]]]]];

(* A carried collection waits for the stage of the round that prepared it. *)
bareCollectionStage[record_Association,remaining_List,stage_] := Which[
  KeyExistsQ[record,"Stage"],record["Stage"],
  stage=!=All,stage,
  True,Replace[SelectFirst[remaining,IntersectingQ[Lookup[#[[2,"IntegralBindings"]],"ID"],bareCollectionIntegralIDs[record]]&,None],
    {None->"Reduction",outcome_:>bareOutcomeStage[outcome]}]];

(* Every target in these net projections is an ACTUAL returned master. The
   inventory classifies that basis once; no native reduction is repeated. *)
bareCompleteMasterReduction[data_?(RecordQ["ReductionStage"])] := Module[
  {indices,projections,invariants,inventory},
  If[KeyExistsQ[data,"MasterCatalog"],Return[data]];
  indices=Select[Range[Length[data["Outcomes"]]],
    KeyExistsQ[data["Outcomes"][[#,2,"Combination",2]],"Projection"]&];
  projections=data["Outcomes"][[#,2,"Combination",2,"Projection"]]&/@indices;
  invariants=ibpCommonFamilyInvariants[projections];
  inventory=BuildIBPFamilyInventory[invariants["Projections"]];
  Append[data,"MasterCatalog"-><|
    "Families"->Map[Function[class,<|"Problem"->class["MergedProblem"],
      "Masters"->class["MergedProblem"][[2,"Targets"]],
      "RepresentativeCore"->class["RepresentativeCore"],"Members"->class["Members"]|>],
      inventory[[2,"Classes"]]],
    "IntegralOutcomeIndices"->indices,"InverseInvariantRules"->invariants["InverseRules"]|>]
];

(* The family stage executes items with isolation. An integral whose item
   failed keeps its own form, as a remainder no method has produced, for
   a later invocation. FamilyProgress of an assembly stage holds the integrals
   an interrupted family stage completed; they are not executed again. *)
bareProjectFamilies[data_?(RecordQ["AssemblyStage"]),workers_Integer,context_Association,
    run_Association] := Module[{bindings,inputs,progress,paused,outcomes},
  bindings=bareIntegralBindings[data["Integrals"]];
  inputs=MapThread[integralInput,{data["Integrals"],bindings}];
  progress=Lookup[data,"FamilyProgress",<||>];
  paused=integralExecuteCollection[inputs,context,workers,True,
    <|"Isolate"->True,"ItemTimeSeconds"->Lookup[run,"ItemTimeSeconds",Infinity],
      "Completed"->Lookup[progress,"Completed",{}]|>];
  If[FailureQ[paused],Return[paused]];
  outcomes=Join[paused["Evaluations"],Association@KeyValueMap[
    {#1}->integralReductionOutcome[IntegralReductionRemainder[#2],integralReductionOrigin[#2],None]&,
    paused["FailedInputs"]]];
  If[AnyTrue[outcomes,FailureQ],Return[SelectFirst[outcomes,FailureQ]]];
  <|"Result"->Join[
      KeyTake[data,{"Request","Presentation","Declarations"}],
      <|"IntegrationContext"->data["IntegrationContext"],
        "IntegralBindings"->bindings,
        "InputIntegralBindings"->paused["InputIntegralBindings"],"Outcomes"->KeySort@Select[outcomes,!bareZeroOutcomeQ[#]&],
        "Collections"->paused["Collections"]|>],
    "Failures"->paused["Failures"],"Used"->{}|>
];

(* A round executes items with isolation: a failed item keeps its input and
   its failure is returned beside the result; a failed collection is carried
   with its completed items. Run options: Exclude lists integral IDs this
   invocation no longer executes; ItemTimeSeconds bounds one item;
   ItemResults offers recorded collection item results, and the identities
   used are returned. *)
bareReduceFamilies[data_?(RecordQ["FamilyStage"]),workers_Integer,context_Association,
    run_Association] := Module[{outcomes},
  outcomes=integralResumeCollections[<|"InputIntegralBindings"->data["InputIntegralBindings"],"Evaluations"->data["Outcomes"],
    "Collections"->data["Collections"]|>,context,workers,
    <|"Isolate"->True,"ItemTimeSeconds"->Lookup[run,"ItemTimeSeconds",Infinity],
      "ItemResults"->Lookup[run,"ItemResults",<||>]|>];
  If[FailureQ[outcomes],Return[outcomes]];
  <|"Result"->bareReductionResult[KeyTake[data,{"Request","IntegrationContext","Presentation","Declarations"}],
      data["IntegralBindings"],Values[outcomes["Evaluations"]],
      Append[#,"Stage"->"Reduction"]&/@outcomes["Collections"]],
    "Failures"->outcomes["Failures"],"Used"->outcomes["UsedItemResults"]|>
];

(* A stage acts only on the outcomes and carried collections waiting for it;
   every other unfinished outcome is carried unchanged to the stage it waits
   for. *)
bareContinueReductions[data_?(RecordQ["ReductionStage"]),workers_Integer,context_Association,
    stage_,run_Association] := Module[
  {complete,pending,remaining,held,inputs,outcomes,analytic,exclude,
   excludedQ,waitingQ,collections,restoredQ,restored,kept,failed,carried,outcomeIDs,waitingIDs,progress,resuming},
  analytic=MemberQ[{"OuterIntegrals","OrderedExpansion"},data["Request"]["Goal"]];
  progress=Lookup[data,"ReductionProgress",<||>];
  resuming=KeyExistsQ[progress,"Stage"] && (stage===All || progress["Stage"]===stage);
  exclude=Union[Lookup[run,"Exclude",{}],If[resuming,progress["CompletedIntegrals"],{}]];
  excludedQ[ids_List] := IntersectingQ[ids,exclude];
  waitingQ[outcome_] := (stage===All || bareOutcomeStage[outcome]===stage) &&
    !excludedQ[Lookup[outcome[[2,"IntegralBindings"]],"ID"]];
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
  outcomeIDs=integralBindingIDs[#[[2,"IntegralBindings"]]&/@data["Outcomes"]];
  waitingIDs=integralBindingIDs[#[[2,"IntegralBindings"]]&/@remaining];
  restoredQ[record_] := (stage===All || record["Stage"]===stage) && !excludedQ[bareCollectionIntegralIDs[record]] &&
    !IntersectingQ[Complement[bareCollectionIntegralIDs[record],waitingIDs],outcomeIDs];
  restored=Select[collections,restoredQ];
  kept=Select[collections,!restoredQ[#]&];
  inputs=<|"Input"->If[#[[2,"Kind"]]==="MasterCombination",#[[2,"Combination"]],#[[2,"Integral"]]],
    "Origin"->KeyTake[#[[2]],{"IntegralBindings","AnalyticContext"}]|>&/@remaining;
  outcomes=If[inputs==={} && restored==={},
    <|"Evaluations"-><||>,"Failures"->{},"FailedIndices"->{},"Collections"->{},"UsedItemResults"->{}|>,
    integralExecuteCollection[inputs,context,workers,False,<|"Isolate"->True,
      "Restored"->restored,"ItemTimeSeconds"->Lookup[run,"ItemTimeSeconds",Infinity],
      "ItemResults"->Lookup[run,"ItemResults",<||>]|>]];
  If[FailureQ[outcomes],Return[outcomes]];
  failed=remaining[[Select[outcomes["FailedIndices"],#<=Length[remaining]&]]];
  carried=Append[#,"Stage"->bareCollectionStage[#,remaining,stage]]&/@outcomes["Collections"];
  <|"Result"->bareReductionResult[KeyDrop[data,Join[{"IntegralBindings","Outcomes",
        "Collections","ItemResults"},If[resuming,{"ReductionProgress"},{}]]],
      data["IntegralBindings"],Join[complete,held,failed,Values[outcomes["Evaluations"]]],Join[kept,carried]],
    "Failures"->outcomes["Failures"],"Used"->outcomes["UsedItemResults"]|>
];

bareReduceRound[input_,workers_Integer,context_Association,stage_,run_Association] := Switch[ExpressionForm[input],
  "AssemblyStage",bareProjectFamilies[input,workers,context,run],
  "FamilyStage",bareReduceFamilies[input,workers,context,run],
  "OuterStage",bareIntegrateOuterRound[input,workers,context,run],
  "ReductionStage",bareContinueReductions[input,workers,context,stage,run]];

(* Linear grouping of the outer integrals *)
(* Stage 05 ends after grouping the outer integrals of evaluated masters.
   The Bare matrix element is the sum of the outcomes of a reduction in which
   every integral I_k is a value or an outer integral of evaluated masters.
   The outer integrals are grouped by their binders and domains and each
   group is combined by linearity into one outcome of all its integrals, its
   integrand in normal form. The OuterIntegrals goal delivers these groups;
   the OrderedExpansion goal integrates them in stage 06. *)
ClearAll[bareOuterGroup,bareOuterIntegralResult];
(* The normal form can cancel every term of a master function, so a group
   declares only the functions its integrand still refers to. *)
bareOuterGroup[outcomes_List,backend_Association] := Module[{integral,functions},
  integral=outerGroupNormal[integralLinearJoin[Append[#[[2,"Integral"]],"AnalyticContext"->#[[2,"AnalyticContext"]]]&/@outcomes],backend];
  If[FailureQ[integral],Return[integral]];
  functions=integralReferencedFunctions[integral["Expression"],Lookup[integral,"Functions",<||>]];
  integral=If[functions===<||>,KeyDrop[integral,{"Functions","FunctionIdentities"}],
    Join[integral,<|"Functions"->functions,"FunctionIdentities"->KeyTake[integral["FunctionIdentities"],Keys[functions]]|>]];
  <|"Method"->"LinearGrouping","Outcome"-><|
    "IntegralBindings"->Join@@(#[[2,"IntegralBindings"]]&/@outcomes),"AnalyticContext"->integral["AnalyticContext"],
    "Kind"->"Remainder","Integral"->KeyDrop[integral,"AnalyticContext"]|>|>
];

ClearAll[GroupBareOuterIntegrals];
GroupBareOuterIntegrals::usage = "GroupBareOuterIntegrals[outcomes, backend] joins one compatible group of outer integral reduction outcomes by linearity and normalizes its common integral using the supplied IBP backend. GroupBareOuterIntegrals[outcomes, backend, transform] applies transform to each outcome before joining.";
GroupBareOuterIntegrals[outcomes:{__Association},backend_Association] := bareOuterGroup[outcomes,backend];
GroupBareOuterIntegrals[outcomes:{__Association},backend_Association,transform_] := Module[
  {members=transform/@outcomes,failure},
  failure=SelectFirst[members,FailureQ,None];
  If[FailureQ[failure],Return[failure]];
  If[!AllTrue[members,RecordQ["IntegralReductionOutcome"]],
    Return[Failure["OuterIntegralTransformOutcomeRequired",<||>]]];
  bareOuterGroup[members,backend]
];

(* All normalization factors already occur in the expressions of the
   integrals; the Bare contribution is the sum of the outcomes. The master functions of all
   outcomes are declared once, in Functions, and the identities they satisfy
   in FunctionIdentities. *)
bareOuterIntegralResult[data_?(RecordQ["ReductionStage"]),backend_Association,transform_:Identity] := Module[
  {outer,group,groups,outcomes,inputs,mathematics,functions,identities},
  outer=Select[data["Outcomes"],bareOutcomeStage[#]==="Outer"&];
  group=If[transform===Identity,bareOuterGroup[#,backend]&,GroupBareOuterIntegrals[#,backend,transform]&];
  groups=group[outer[[#]]]&/@
    integralLinearGroups[Append[#[[2,"Integral"]],"AnalyticContext"->#[[2,"AnalyticContext"]]]&/@outer];
  If[AnyTrue[groups,FailureQ],Return[SelectFirst[groups,FailureQ]]];
  outcomes=Join[Select[data["Outcomes"],bareOutcomeStage[#]=!="Outer"&],groups];
  inputs=Map[Function[outcome,If[outcome[[2,"Kind"]]==="Value",
    Join[data["Declarations"],KeyTake[outcome[[2]],{"Expression","AnalyticContext","Functions"}],
      <|"Integration"-><|"Variables"->{}|>,"Constraints"->{},"Assumptions"->True|>],
    Append[outcome[[2,"Integral"]],"AnalyticContext"->outcome[[2,"AnalyticContext"]]]]],outcomes];
  mathematics=integralRepresentationData[inputs,data["Declarations"]];
  (* Seed association-valued merges with their identity, including no inputs. *)
  functions=Join[<||>,Sequence@@Lookup[mathematics["Inputs"],"Functions",<||>]];
  identities=Join[<||>,Sequence@@Lookup[mathematics["Inputs"],"FunctionIdentities",<||>]];
  outcomes=MapThread[Function[{outcome,input},<|"Method"->outcome[[1]],"Outcome"->
    Join[KeyDrop[outcome[[2]],"Functions"],<|"AnalyticContext"->input["AnalyticContext"]|>,
      If[outcome[[2,"Kind"]]==="Value",KeyTake[input,{"Expression"}],
        <|"Integral"->KeyDrop[input,{"AnalyticContext","Functions","FunctionIdentities"}]|>]]|>],{outcomes,mathematics["Inputs"]}];
  Join[KeyDrop[data,{"ReductionProgress","ItemResults","Declarations"}],
    KeyDrop[mathematics,"Inputs"],<|
    "Outcomes"->outcomes,"Normalization"->1,"Functions"->functions,"FunctionIdentities"->identities,
    "Request"->KeyDrop[data["Request"],"Regulators"],"Regulators"->data["Request"]["Regulators"],
    "FunctionDefinitions"->integralRepresentationFunctions[integralRepresentationExpression/@mathematics["Inputs"]],
    "Presentation"->Append[data["Presentation"],"Symbols"->Join[data["Presentation"]["Symbols"],
      MapIndexed[<|"Expression"->First[#1],"TeX"->("u_{"<>ToString[First[#2]]<>"}"),
        "Name"->"Scalar invariant"|>&,mathematics["Definitions"]]]]|>]
];

(* Outer integration and ordered expansion *)
(* Stage 06 integrates the outer integral groups of 05 in one collection
   whose items are the scalar integrals of the term classes of their
   outermost integrals (Integration/Reductions/OuterIntegration.wl). A group
   whose integrations no form completes, or one of whose items failed, keeps
   the integrals left in its integrated part; a group whose admission or
   assembly failed keeps its integral. A group that advanced without being
   completed is integrated again in the same invocation. A group refers to the master functions
   declared once at the stage, so only its items are recorded; a continued
   06 retains the completed groups and integrates the current remainders,
   with recorded item results offered by identity. When the exact sum of the outcomes has no integral left to do,
   the declared ordered limits act on it, its regular integrals as atoms.
   Every step is linear, so the summands that share a regular integral are
   one item, taken through all steps at once on a mathematical worker
   (eulerOrderedExpansion): its expansion, the Taylor coefficients of its
   atoms that the expansion needs, integrated by multiple polylogarithms,
   and its tree with these values in real form. An item is recorded when done and offered again by identity;
   the tree of the value is the sum of the item trees. An expansion that
   waits for a failed item is returned as a failure in place of the tree. *)
ClearAll[bareIntegrateOuterRound,bareOrderedExpansionResult,bareOrderedExpansionItems];
bareIntegrateOuterRound[data_?(RecordQ["OuterStage"]),workers_Integer,context_Association,run_Association] := Module[
  {waitingQ,pending,held,functions,dependencies,inputs,executed,evaluated,open,done={},failures={},used={},expansion},
  waitingQ[outcome_] := outcome[[2,"Kind"]]==="Remainder" &&
    !IntersectingQ[Lookup[outcome[[2,"IntegralBindings"]],"ID"],Lookup[run,"Exclude",{}]];
  pending=Select[data["Outcomes"],waitingQ];
  held=Select[data["Outcomes"],!waitingQ[#]&];
  functions=Lookup[data,"Functions",<||>];
  (* A group is integrated with the master functions it refers to, their
     identities and the declared ordered limits. A group that comes back
     with integrals left, in a form other than the one it was given, is
     given again with the functions its integration introduced, until every
     group has its value or returns unchanged. *)
  While[pending=!={},
    dependencies=integralFunctionDependencies[functions];
    inputs=<|"Input"-><|"OuterIntegral"->With[{referenced=integralReferencedFunctions[#[[2,"Integral"]]["Expression"],
          functions,dependencies]},Join[KeyDrop[#[[2,"Integral"]],"Functions"],<|"Functions"->referenced,
          "FunctionIdentities"->KeyTake[Lookup[data,"FunctionIdentities",<||>],Keys[referenced]],
          "OrderedLimits"->Lookup[data["Request"],"OrderedLimits",{}]|>]],
        "AnalyticContext"->#[[2,"AnalyticContext"]]|>,
      "Origin"->KeyTake[#[[2]],{"IntegralBindings","AnalyticContext"}]|>&/@pending;
    executed=integralExecuteCollection[inputs,context,workers,False,<|"Isolate"->True,
      "ItemTimeSeconds"->Lookup[run,"ItemTimeSeconds",Infinity],"ItemResults"->Lookup[run,"ItemResults",<||>]|>];
    If[FailureQ[executed],Return[executed]];
    failures=Join[failures,executed["Failures"]];used=Join[used,executed["UsedItemResults"]];
    (* a group no method admits comes back as its input *)
    evaluated=Map[If[#[[2,"Kind"]]==="Remainder" && KeyExistsQ[#[[2,"Integral"]],"OuterIntegral"],
      MapAt[Function[input,input["OuterIntegral"]],#,{2,Key["Integral"]}],#]&,Values[executed["Evaluations"]]];
    open=Select[evaluated,#[[2,"Kind"]]==="Remainder" &&
      !MemberQ[#[[2,"Integral"]]["Expression"]&/@pending,#[[2,"Integral"]]["Expression"]]&];
    done=Join[done,pending[[Select[executed["FailedIndices"],#<=Length[pending]&]]],Complement[evaluated,open]];
    functions=Join[functions,Sequence@@(Lookup[#[[2,"Integral"]],"Functions",<||>]&/@open)];
    pending=open];
  expansion=bareOrderedExpansionResult[KeyDrop[data,"ItemResults"],Join[held,done],workers,run,Length[failures]];
  If[FailureQ[expansion],Return[expansion]];
  <|"Result"->expansion["Result"],"Failures"->Join[failures,expansion["Failures"]],
    "Used"->Join[used,expansion["Used"]]|>
];

bareOrderedExpansionResult[data_Association,outcomes_List,workers_Integer,run_Association,failureOffset_Integer] := Module[
  {terms,expression,functions,result,leaves=<|"Failures"->{},"Used"->{}|>,tree=None},
  terms=If[#[[2,"Kind"]]==="Value",#[[2,"Expression"]],#[[2,"Integral"]]["Expression"]]&/@outcomes;
  (* A master value carries its kinematic conditions; with no outer integral
     left, those implied by the declared assumptions hold everywhere. *)
  expression=Total[terms]/.ConditionalExpression[e_,c_]/;TrueQ[Simplify[c,data["Assumptions"]]]:>e;
  functions=integralReferencedFunctions[expression,Join[Lookup[data,"Functions",<||>],
    Join[<||>,Sequence@@Map[Lookup[If[#[[2,"Kind"]]==="Value",#[[2]],#[[2,"Integral"]]],
      "Functions",<||>]&,outcomes]]]];
  result=Join[KeyDrop[data,{"Outcomes","FunctionDefinitions","Functions","FunctionIdentities"}],<|
    "Outcomes"->Map[<|"Method"->#[[1]],"Outcome"->If[#[[2,"Kind"]]==="Value",
      KeyDrop[#[[2]],"Functions"],Append[#[[2]],"Integral"->KeyDrop[#[[2,"Integral"]],"Functions"]]]|>&,outcomes],
    "Functions"->functions,"FunctionIdentities"->KeyTake[Lookup[data,"FunctionIdentities",<||>],Keys[functions]],
    "FunctionDefinitions"->integralRepresentationFunctions[expression],
    "BranchConventions"->Join[data["BranchConventions"],<|
      "OuterIntegrals"->"The value of each integrated outer integral group is the meromorphic continuation from the ConvergenceDomain stated in the BranchConventions of its AnalyticContext.",
      "OrderedLimits"->"The steps of Request.OrderedLimits act in order. Laurent: the series in its coordinate about its point up to its order, all other parameters fixed. PrincipalParts: the principal parts at the poles in the parameter that coincide with its point when every later Laurent coordinate is at its point; the residues of a pole at a distance of positive order in a later Laurent coordinate from the point of a later step in the parameter are expanded beyond that coordinate's order, through the order at which the series of the part about that point holds through it. Limit: the parameter at its point in the remainder of its principal parts. A regular integral RegularFactor[ScalarIntegral[...]] of the outcomes is expanded under the integral sign, and its Taylor coefficients at integer exponents are integrated by multiple polylogarithms.",
      "Constants"->"Multiple polylogarithms G(a_1..a_n; 1) = Integrate[G(a_2..a_n; t)/(t - a_1), {t, 0, 1}], G(; t) = 1, with a letter a in (0, 1) taken at a - I 0, are written through standard constants and HarmonicPolyLog[w, 1] where their letters lie in {0, ±1}, {0, 1, 2} or {0, 1/2, 1}; any other one remains mplG[{a_1..a_n}, 1]."|>]|>];
  (* An integral still to be done in the expression or in a function it
     reaches leaves the value incomplete; only a complete value is expanded.
     Its coefficients are written in a manifestly real form under the
     declared assumptions. *)
  If[!scalarIntegralPendingQ[{expression,Values[functions]}],
    leaves=bareOrderedExpansionItems[expression,functions,data["Request"]["OrderedLimits"],data["Assumptions"],
      Join[{},Sequence@@(#[[2,"IntegralBindings"]]&/@outcomes)],workers,run,failureOffset];
    If[FailureQ[leaves],Return[leaves]];
    tree=leaves["Tree"]];
  <|"Result"->Append[result,"OrderedExpansion"->tree],"Failures"->leaves["Failures"],"Used"->leaves["Used"]|>
];

(* The ordered limits of an exact value with its regular integrals as atoms.
   Every step is linear, so the items are the linear summands
   (orderedLimitLinearSummands): a factor times a large sum is one summand
   per term of the sum. Summands joined by shared atoms form one item, its atoms
   numbered within the item, so each regular integral is integrated once and
   an item's identity does not depend on the other items. The item trees are
   added in batches, the sum kept in real form. The tree, or a failure while
   an item is missing; the item failures, numbered after the round's, and
   the offered item results used. The controller holds the summands and the
   table of integrals once: an item's input is put together when its key is
   taken, when it is sent and when its result is recorded, and is not kept. *)
bareOrderedExpansionItems[expression_,functions_Association,steps_List,assumptions_,bindings_List,workers_Integer,
    run_Association,failureOffset_Integer] := Block[{$scalarFunctions=functions},Module[
  {atomic,table,terms,termAtoms,parent,find,owner=<||>,groups,dependencies,input,keys,sizes,offered=Lookup[run,"ItemResults",<||>],
    tree=None,batch={},add,fold,failures={},used={},pending,started=<||>,details,prepare,accept,worker,queue,logged,restored},
  {atomic,table}=orderedLimitRegularAtoms[expression,steps];
  logged=executionLogEvent["RegularIntegralsPrepared",<|"Round"->"06-outer","Items"->Length[table]|>];
  If[FailureQ[logged],Return[logged]];
  terms=orderedLimitLinearSummands[atomic];
  termAtoms=DeleteDuplicates[Cases[#,_orderedLimitRegularAtom,{0,Infinity},Heads->True]]&/@terms;
  parent=Range[Length[terms]];
  find[i_] := Module[{j=i},While[parent[[j]]=!=j,j=parent[[j]]];j];
  Do[Scan[Function[r,If[KeyExistsQ[owner,r],parent[[find[i]]]=find[owner[r]],owner[r]=i]],termAtoms[[i]]],{i,Length[terms]}];
  groups=GatherBy[Range[Length[terms]],find];
  dependencies=integralFunctionDependencies[functions];
  input[i_] := Module[{atoms=DeleteDuplicates[Join@@termAtoms[[groups[[i]]]]],local,value},
    local=Array[orderedLimitRegularAtom,Length[atoms]];
    value=Total[terms[[groups[[i]]]]]/.Dispatch[Thread[atoms->local]];
    <|"Expression"->value,"Atoms"->AssociationThread[local,Lookup[table,atoms]],"Steps"->steps,"Assumptions"->assumptions,
      "Functions"->integralReferencedFunctions[{value,Lookup[Lookup[table,atoms],"Integral",{}]},functions,dependencies]|>];
  {keys,sizes}=Transpose[Table[With[{item=input[i]},{integralItemKey["OrderedExpansion",item,{}],LeafCount[item]}],{i,Length[groups]}]];
  fold[] := If[batch=!={},
    tree=orderedLimitRealForm[orderedLimitTreeSum[If[tree===None,batch,Prepend[batch,tree]]],assumptions,True];batch={}];
  add[value_] := (AppendTo[batch,value];If[Length[batch]>=1024,fold[]]);
  details[i_] := <|"Round"->"06-outer","Kind"->"OrderedExpansion","Item"->i,"Items"->Length[groups],
    "Atoms"->Length[DeleteDuplicates[Join@@termAtoms[[groups[[i]]]]]]|>;
  Do[If[KeyExistsQ[offered,keys[[i]]],
      restored=integralItemRestoreResult[input[i],offered[keys[[i]]],{}];
      If[FailureQ[restored],Return[restored,Module]];
      add[restored];AppendTo[used,keys[[i]]];
      logged=integralRecordItem["CollectionItem",keys[[i]],offered[keys[[i]]]];
      If[FailureQ[logged],Return[logged,Module]]],{i,Length[groups]}];
  pending=Select[Range[Length[groups]],!KeyExistsQ[offered,keys[[#]]]&];
  pending=Reverse@SortBy[pending,sizes[[#]]&];
  logged=executionLogEvent["OrderedItemsPrepared",<|"Round"->"06-outer","Items"->Length[groups],"Pending"->Length[pending]|>];
  If[FailureQ[logged],Return[logged]];
  prepare=Function[{index,i},Module[{event},
    AssociateTo[started,index->AbsoluteTime[]];
    event=executionLogEvent["ItemStarted",details[i]];
    If[FailureQ[event],event,<|"Item"->i,"Input"->input[i]|>]]];
  worker=With[{limit=Lookup[run,"ItemTimeSeconds",Infinity]},Function[packet,
    <|"Item"->packet["Item"],"Value"->CheckAbort[TimeConstrained[eulerOrderedExpansion[packet["Input"]],limit,
      Failure["ItemTimeExhausted",<|"ItemTimeSeconds"->limit|>]],Failure["OrderedExpansionAborted",<||>]]|>]];
  accept=Function[{index,response},Module[{i=response["Item"],value=response["Value"],entry,written,event},
    If[FailureQ[value],
      entry=<|"Kind"->"CollectionItem","Method"->"OrderedExpansion","IntegralBindings"->bindings,"Failure"->value,
        "Input"->input[i]|>;AppendTo[failures,entry];
      written=integralRecordItem["ItemFailed",failureOffset+Length[failures],entry],
      add[value];
      written=integralRecordItem["CollectionItem",keys[[i]],integralItemCanonicalResult[input[i],value,{}]]];
    If[FailureQ[written],Return[written,Module]];
    event=executionLogEvent[If[FailureQ[value],"ItemFailed","ItemFinished"],
      Append[details[i],"ElapsedSeconds"->Round[AbsoluteTime[]-started[index],0.01]]];
    KeyDropFrom[started,index];event]];
  queue=If[pending==={},Null,executionRunBoundedQueue[pending,worker,workers,prepare,accept,<|"UseWorkers"->(workers>1)|>]];
  If[FailureQ[queue],Return[queue]];
  fold[];
  <|"Tree"->If[failures==={},tree,
      Failure["OrderedExpansionItemsIncomplete",<|"Failed"->Length[failures],"Items"->Length[groups]|>]],
    "Failures"->failures,"Used"->used|>
]];

ClearAll[ExpandBareOrderedItems];
ExpandBareOrderedItems::usage = "ExpandBareOrderedItems[expr, functions, steps, assumptions, workers:1] expands an exact outer integral contribution in independently scheduled groups of summands and returns its \"Tree\" and item \"Failures\".";
ExpandBareOrderedItems[expr_,functions_Association,steps_List,assumptions_,Optional[workers_Integer?Positive,1]] :=
  bareOrderedExpansionItems[expr,functions,steps,assumptions,{},workers,<||>,0];
