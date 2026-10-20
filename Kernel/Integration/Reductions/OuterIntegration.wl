(* Outer integration of the grouped outer integrals of 05 (stage 06). A
   group has no vector binder or constraint left. By linearity it is a sum
   of independent scalar integrals, one for each term class (the same Dirac
   distributions, that is the same measure) of each outermost scalar
   integral. The groups form one collection whose items are these distinct
   scalar integrals, each integrated by
   Kernel/Mathematics/OuterIntegrals under the facts of its group's declared
   parameters, assumptions and analytic-context conditions, with the master
   functions it refers to (Functions), their identities
   (FunctionIdentities) and the ordered limits of the request
   (OrderedLimits) for an expansion under the integral; exact normal forms
   of rational expressions are taken by the Fermat of the configured IBP
   backend (IBPBackend). A group is assembled
   as soon as its items have returned: the values are substituted, and the
   group's value is the meromorphic continuation from the convergence domain
   the integrations state, with any truncation stated in its branch
   conventions. A part no form accepts stays an integral; an item that failed
   leaves its integral in place, its failure reported with the item. The
   functions stay declared at the stage.
   An Euler integral is a sum of independent cube integrals, and a cube a
   sum of independent leaf integrals (one ordered Mellin node, or the leaves
   of one sector dimension). Each of them is an item of its own (Phase Cube
   or Leaves): an item that reaches one whose value is not known names it
   (Deferred), and is evaluated again with the values of the items it named
   (Supplied), so that every cube and leaf integral is scheduled, recorded
   and resumed by itself. *)
ClearAll[outerIntegrationFacts,outerVectorComponents,outerIntegrationPrepare,outerIntegrationCollectionPrepare,
  outerIntegrationEvaluateScalar,outerIntegrationEvaluate,outerIntegrationAdvance,outerIntegrationChainEnd,
  outerIntegrationOutcome,outerIntegrationItemMembers,outerIntegrationAssemblyData,outerIntegrationAssemble];

DefineIntegralReduction["OuterIntegration",<|
  "Input"->"OuterIntegration",
  "Prepare"->outerIntegrationPrepare,
  "Collection"-><|"Prepare"->outerIntegrationCollectionPrepare,
    "Evaluate"->outerIntegrationEvaluate,"Advance"->outerIntegrationAdvance,
    "ItemMembers"->outerIntegrationItemMembers,
    "AssemblyData"->outerIntegrationAssemblyData,"Assemble"->outerIntegrationAssemble,
    "FailedItems"->"Route"|>|>];

(* The facts include the positive time component of every declared future
   direction in the realization whose time direction their sum fixes. *)
outerIntegrationFacts[integral_Association,context_Association] := integral["Assumptions"] &&
  And@@KeyValueMap[Element[#1,#2["Domain"]] && And@@Lookup[#2,"Assumptions",{}]&,integral["Parameters"]] &&
  And@@Lookup[context,"Conditions",{}] &&
  And@@Flatten[{Indexed[#,1]>0,Indexed[#,{1}]>0}&/@Lookup[Lookup[integral,"Geometry",<||>],"FutureDirections",{}]];

(* A component of a linear combination of declared vectors is the
   combination of their components. *)
outerVectorComponents[expression_,vectors_List] := If[vectors==={},expression,
  expression/.Indexed[e_,i_]/;!MemberQ[vectors,e] && !FreeQ[e,Alternatives@@vectors] &&
      PolynomialQ[e,vectors] && Max[Total/@Keys[CoefficientRules[e,vectors]]]===1 &&
      Expand[e/.Thread[vectors->0]]===0:>
    Total[(Coefficient[Expand[e],#] Indexed[#,i])&/@vectors]];

(* A group, written as the sum of the integrals of the term classes of its
   outermost scalar integrals, and the item of each class integral. *)
outerIntegrationPrepare[data_?(RecordQ["OuterIntegration"]),context_Association] := Module[
  {integral=data["OuterIntegral"],expression,facts,functions,dependencies,integrals,classes},
  If[integral["Integration"]["Variables"]=!={} || integral["Constraints"]=!={} ||
    FreeQ[integral["Expression"],ScalarIntegral[_,{{_,_}..},_,_]],Return[None]];
  If[!KeyExistsQ[context,"IBPBackend"],Return[Failure["IBPBackendRequired",<||>]]];
  expression=outerVectorComponents[integral["Expression"],
    Keys[Lookup[Lookup[integral,"Geometry",<||>],"Vectors",<||>]]];
  facts=outerIntegrationFacts[integral,data["AnalyticContext"]];
  functions=Lookup[integral,"Functions",<||>];
  dependencies=integralFunctionDependencies[functions];
  integrals=outerScalarIntegrals[expression];
  classes=outerScalarClasses/@integrals;
  <|"Integral"->KeyDrop[integral,{"Functions","FunctionIdentities","OrderedLimits"}],
    "Expression"->expression/.Thread[integrals->Total/@classes],
    "Facts"->facts,"Items"->Map[Function[scalar,With[{used=integralReferencedFunctions[scalar,functions,dependencies]},
      <|"Integral"->scalar,"Facts"->facts,"Functions"->used,
        "FunctionIdentities"->KeyTake[Lookup[integral,"FunctionIdentities",<||>],Keys[used]],
        "OrderedLimits"->Lookup[integral,"OrderedLimits",{}],"IBPBackend"->context["IBPBackend"]|>]],Join@@classes]|>
];

(* The distinct scalar integrals of all groups are the first items;
   MemberItems lists those of each group. The context keeps every item's
   input, the groups that need it (Members), the item that evaluates it
   again (Next), the identity of each named cube or leaf integral (Keys), the items
   waiting for the items they named (Waiting) and the failures they
   inherit (Outcomes). *)
outerIntegrationCollectionPrepare[prepared_List] := Module[{items,index,memberItems,inputs},
  items=DeleteDuplicates[Join@@Lookup[prepared,"Items"]];
  index=AssociationThread[items,Range[Length[items]]];
  memberItems=Map[Function[group,Lookup[index,Key[#]]&/@group["Items"]],prepared];
  inputs=Join[#,<|"Phase"->"Integral","Supplied"-><||>|>]&/@items;
  <|"Inputs"->inputs,"Context"-><|"MemberItems"->memberItems,"Inputs"->inputs,
    "Members"->Lookup[GroupBy[Flatten[MapIndexed[Function[{group,k},{#,First[k]}&/@group],memberItems],1],
      First->Last,DeleteDuplicates],Range[Length[items]]],
    "Next"->ConstantArray[None,Length[items]],"Keys"-><||>,"Waiting"-><||>,"Outcomes"-><||>,"Seen"-><||>|>|>
];

(* Exact normal forms of rational expressions are taken by the Fermat of the
   configured IBP backend, and by Together for an expression with more
   variables than Fermat adjoins; a failed process fails the item. *)
outerIntegrationEvaluateScalar[input_Association] := Catch[Block[{$outerRationalNormal=Function[expressions,
    With[{forms=fermatNormalForms[expressions,input["IBPBackend"]]},
      If[FailureQ[forms],Throw[forms,outerIntegrationEvaluateScalar],
        MapThread[If[#2===None,Together[#1],#2]&,{expressions,forms}]]]]},
  AssociationThread[{"Value","Conditions","Truncation"},
    outerIntegrateScalar[input["Integral"],input["Facts"],input["Functions"],input["FunctionIdentities"],
      input["OrderedLimits"]]]],outerIntegrationEvaluateScalar];

(* An item evaluates its own integral. A cube or leaf integral it reaches is taken
   from Supplied by its identity, or else named and left deferred; an item
   that named any returns them instead of its value. *)
outerIntegrationEvaluate[input_Association] := Module[{supplied=Lookup[input,"Supplied",<||>],defer,reaped},
  defer[part_Association] := With[{key=integralItemKey["OuterIntegration",part,{}]},
    If[KeyExistsQ[supplied,key],integralItemRestoreResult[part,supplied[key],{}]["Value"],
      Sow[<|"Key"->key,"Input"->part|>,outerIntegrationEvaluate];eulerDeferred[key]]];
  reaped=Reap[Block[{$eulerCubeIntegral=defer[<|"Phase"->"Cube","Piece"->#1,"Steps"->#2|>]&,
      $eulerLeafIntegral=defer[<|"Phase"->"Leaves","Pairs"->#1,"Variables"->#2,"Steps"->#3,"Order"->#4|>]&},
    Switch[input["Phase"],
      "Integral",outerIntegrationEvaluateScalar[input],
      "Cube",<|"Value"->eulerCubeIntegrate[input["Piece"],input["Steps"]]|>,
      "Leaves",<|"Value"->eulerLeafIntegrate[input["Pairs"],input["Variables"],input["Steps"],input["Order"]]|>]],
    outerIntegrationEvaluate];
  If[FailureQ[First[reaped]] || Last[reaped]==={},First[reaped],
    <|"Deferred"->DeleteDuplicatesBy[Join@@Last[reaped],#["Key"]&]|>]
];

(* The item that last evaluated the chain started by item i, and the
   chain's outcome: Missing while it waits or has not returned. *)
outerIntegrationChainEnd[context_Association,i_Integer] :=
  If[context["Next"][[i]]===None,i,outerIntegrationChainEnd[context,context["Next"][[i]]]];
outerIntegrationOutcome[context_Association,results_Association,i_Integer] := With[
  {j=outerIntegrationChainEnd[context,i]},Which[
    KeyExistsQ[context["Outcomes"],j],context["Outcomes"][j],
    !KeyExistsQ[results,j] || KeyExistsQ[context["Waiting"],j],Missing["Pending"],
    True,results[j]]];

(* Named cubes and leaf integrals become items once, by identity. An item waiting
   for them is evaluated again, with the values of all it named, as soon as
   they are final; a failure of one of them is its outcome. A group is
   ready when the chains of all its integrals are final. *)
outerIntegrationAdvance[context0_Association,results_Association] := Module[
  {context=context0,inputs={},add,keys,named,outcomes,failed,changed=True},
  add[input_,members_List] := (AppendTo[inputs,input];
    context["Inputs"]=Append[context["Inputs"],input];context["Members"]=Append[context["Members"],members];
    context["Next"]=Append[context["Next"],None];Length[context["Inputs"]]);
  Do[If[!KeyExistsQ[context["Seen"],i],
      context["Seen"]=Append[context["Seen"],i->True];
      If[AssociationQ[results[i]] && KeyExistsQ[results[i],"Deferred"],
        Do[If[KeyExistsQ[context["Keys"],part["Key"]],
            With[{j=context["Keys"][part["Key"]]},
              context[["Members",j]]=Union[context["Members"][[j]],context["Members"][[i]]]],
            context["Keys"]=Append[context["Keys"],
              part["Key"]->add[Append[part["Input"],"Supplied"-><||>],context["Members"][[i]]]]],
          {part,results[i]["Deferred"]}];
        context["Waiting"]=Append[context["Waiting"],i->Lookup[results[i]["Deferred"],"Key"]]]],
    {i,Keys[results]}];
  While[changed,changed=False;
    Do[keys=context["Waiting"][i];named=Lookup[context["Keys"],keys];
      outcomes=outerIntegrationOutcome[context,results,#]&/@named;
      If[!MemberQ[outcomes,_Missing],
        context["Waiting"]=KeyDrop[context["Waiting"],i];changed=True;
        failed=SelectFirst[outcomes,FailureQ,None];
        If[failed=!=None,
          context["Outcomes"]=Append[context["Outcomes"],i->Failure["OuterIntegrationPartFailed",
            <|"Phase"->context["Inputs"][[i]]["Phase"],"Cause"->failed|>]],
          context[["Next",i]]=add[Append[context["Inputs"][[i]],"Supplied"->Join[context["Inputs"][[i]]["Supplied"],
            AssociationThread[keys,MapThread[integralItemCanonicalResult[KeyDrop[context["Inputs"][[#1]],"Supplied"],#2,{}]&,
              {named,outcomes}]]]],context["Members"][[i]]]]],
      {i,Keys[context["Waiting"]]}]];
  <|"Inputs"->inputs,"Context"->context,
    "ReadyMembers"->Select[Range[Length[context["MemberItems"]]],Function[k,
      NoneTrue[context["MemberItems"][[k]],MissingQ[outerIntegrationOutcome[context,results,#]]&]]]|>
];

outerIntegrationItemMembers[context_Association] := context["Members"];

outerIntegrationAssemblyData[context_Association,results_Association,members_List] :=
  Table[<|"Members"->{k},"Data"-><|"Results"->
    (outerIntegrationOutcome[context,results,#]&/@context["MemberItems"][[k]])|>|>,{k,members}];

(* A group none of whose integrals changed keeps its integral. *)
outerIntegrationAssemble[data_Association,{prepared_Association}] := Module[
  {integral=prepared["Integral"],integrals=Lookup[prepared["Items"],"Integral"],values,result,continuation},
  values=MapThread[If[FailureQ[#2],{#1,{},{}},Lookup[#2,{"Value","Conditions","Truncation"}]]&,
    {integrals,data["Results"]}];
  If[values[[All,1]]===integrals,Return[IntegralReductionRemainder[integral]]];
  result=outerSubstituteIntegrals[prepared["Expression"],integrals,values,prepared["Facts"]];
  continuation=<|"BranchConventions"->Join[{<|"Definition"->"MeromorphicContinuationOfTheOuterIntegrals",
    "ConvergenceDomain"->And@@result["Conditions"]|>},result["Truncation"]]|>;
  If[result["Complete"],IntegralReductionValue[result["Expression"],continuation],
    IntegralReductionRemainder[Append[integral,"Expression"->result["Expression"]],continuation]]
];
