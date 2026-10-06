(* Compact machine-readable state of a reduction stage: for every source
   outcome its integrals I_k, result class, the method that produced it,
   whether no method accepts it, the integrations it retains, its size and
   the form of a remaining integral; pending shared operations; zero
   integrals; and the item failures of the invocation so far. It describes
   the stage result; it selects nothing. *)
ClearAll[stageSummaryText,stageSummaryNumbers,stageSummaryOutcome,stageSummaryData,writeStageSummary,
  stageSummaryForm,$stageSummaryArithmeticHeads];

(* Heads that only build sums, products, powers, conditions and names say
   nothing about the kind of integrand and are omitted from the form. *)
$stageSummaryArithmeticHeads={List,Association,Rule,RuleDelayed,Times,Plus,Power,Rational,Complex,
  Dot,Indexed,BoundaryValuePower,ScalarIntegral,And,Or,Not,Equal,Unequal,Greater,GreaterEqual,
  Less,LessEqual,Inequality,Element,DirectedInfinity};

(* Expressions are written with the short names of their generated symbols:
   the generated contexts present are put on the context path while writing. *)
stageSummaryText[expression_] := Block[{$ContextPath=Join[DeleteDuplicates@Cases[expression,
    s_Symbol/;StringStartsQ[Context[s],"EFTrix`Generated`"]:>Context[s],{0,Infinity},Heads->True],
    {"EFTrix`Mathematics`Vectors`","EFTrix`Mathematics`Metrics`"},$ContextPath]},
  ToString[expression,InputForm]];

(* A remaining integral by its declared binders, their domains and the
   functions, distributions and momentum objects in its integrand. *)
stageSummaryForm[payload_Association] := Module[{expression=payload["Expression"],integrals},
  integrals=DeleteDuplicates@Cases[expression,_ScalarIntegral,{0,Infinity}];
  <|"DeclaredIntegrals"->Length[integrals],
    "Binders"->Sort@DeleteDuplicates[Length[First[#]]&/@integrals],
    "Domains"->Take[Sort@DeleteDuplicates[stageSummaryText[#[[2]]]&/@integrals],UpTo[5]],
    "MomentumIntegrations"->Length[payload["Integration"]["Variables"]],
    "Functions"->Sort@DeleteDuplicates@Cases[expression,
      (head_Symbol)[___]/;!MemberQ[$stageSummaryArithmeticHeads,head]:>SymbolName[head],{0,Infinity}]|>];
stageSummaryForm[_] := <||>;

stageSummaryNumbers[index_Association,sources_List] :=
  Sort@DeleteDuplicates@Lookup[index,integralSourceIDs[sources],0];

stageSummaryOutcome[outcome_IntegralReductionOutcome,index_Association] := Module[
  {class=reductionReportOutcomeClass[outcome],masters=reductionReportUnevaluatedMasters[outcome],payload,sizePayload},
  payload=If[outcome[[2,"Kind"]]==="Value",outcome[[2,"Expression"]],reductionReportPayload[outcome]];
  sizePayload=If[AssociationQ[payload]&&KeyExistsQ[payload,"Expression"],payload["Expression"],payload];
  Join[<|"Integrals"->stageSummaryNumbers[index,outcome[[2,"Sources"]]],"Class"->class,
      "Method"->If[StringQ[outcome[[1]]],outcome[[1]],"None"],
      "Blocked"->(outcome[[2,"Kind"]]==="Remainder" && outcome[[1]]===None),
      "Retained"->reductionReportDimensions[outcome],
      "Size"->LeafCount[sizePayload]|>,
    If[masters===None,<||>,<|"UnevaluatedMasters"->First[masters],"Masters"->Last[masters]|>],
    If[outcome[[2,"Kind"]]==="Remainder" && AssociationQ[reductionReportPayload[outcome]],
      <|"Form"->stageSummaryForm[reductionReportPayload[outcome]]|>,<||>]]];

(* An integral whose item failed in this invocation is not one no method
   accepts: it keeps its input with no producing method. *)
stageSummaryData[result_BareIntegralReductionResult,stage_String,failures_List] := Module[
  {data=result[[1]],index,outcomes,collections,numbers,failed,pending},
  index=AssociationThread[integralSourceIDs[data["SourceBindings"]],Range[Length[data["SourceBindings"]]]];
  failed=Flatten[Lookup[failures,"Integrals",{}]];
  outcomes=stageSummaryOutcome[#,index]&/@data["Outcomes"];
  outcomes=If[#["Blocked"] && IntersectingQ[#["Integrals"],failed],Append[#,"Blocked"->False],#]&/@outcomes;
  collections=Lookup[data,"Collections",{}];
  numbers=Join[Flatten[Lookup[outcomes,"Integrals",{}]],
    Flatten[stageSummaryNumbers[index,#["MemberSources"]]&/@collections]];
  pending[record_] := Sort@DeleteDuplicates@Lookup[index,bareCollectionSourceIDs[record],0];
  <|"Stage"->stage,"SourceIntegrals"->Length[data["SourceBindings"]],
    "Counts"->Counts[Lookup[outcomes,"Class",{}]],
    "Blocked"->Flatten[Lookup[Select[outcomes,#["Blocked"]&],"Integrals",{}]],
    "Outcomes"->SortBy[outcomes,First[#["Integrals"]]&],
    "Pending"->Map[<|"Method"->#["Method"],"Stage"->#["Stage"],
      "CompletedItems"->Length[Lookup[#,"Results",<||>]],"Items"->Length[#["Inputs"]],
      "Integrals"->pending[#]|>&,collections],
    "Zero"->Complement[Range[Length[data["SourceBindings"]]],numbers],
    "Failures"->failures|>
];

writeStageSummary[path_String,result_BareIntegralReductionResult,stage_String,failures_List] :=
  stageWriteFile[path,stageSummaryData[result,stage,failures],"RawJSON"];
