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
   functions stay declared at the stage. *)
ClearAll[outerIntegrationFacts,outerVectorComponents,outerIntegrationPrepare,outerIntegrationCollectionPrepare,
  outerIntegrationEvaluateScalar,outerIntegrationItemMembers,outerIntegrationAssemblyData,outerIntegrationAssemble];

DefineIntegralReduction["OuterIntegration",<|
  "Input"->"OuterIntegration",
  "Prepare"->outerIntegrationPrepare,
  "Collection"-><|"Prepare"->outerIntegrationCollectionPrepare,
    "Evaluate"->outerIntegrationEvaluateScalar,"ItemMembers"->outerIntegrationItemMembers,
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

(* The distinct items of all groups; MemberItems lists the items of each
   group, ItemMembers the groups that need each item. *)
outerIntegrationCollectionPrepare[prepared_List] := Module[{items,index,memberItems},
  items=DeleteDuplicates[Join@@Lookup[prepared,"Items"]];
  index=AssociationThread[items,Range[Length[items]]];
  memberItems=Map[Function[group,Lookup[index,Key[#]]&/@group["Items"]],prepared];
  <|"Inputs"->items,"Context"-><|"MemberItems"->memberItems,
    "ItemMembers"->Lookup[GroupBy[Flatten[MapIndexed[Function[{group,k},{#,First[k]}&/@group],memberItems],1],
      First->Last,DeleteDuplicates],Range[Length[items]]]|>|>
];

(* Exact normal forms of rational expressions are taken by the Fermat of the
   configured IBP backend, or Together when its variable limit is exceeded; a failed process fails the item. *)
outerIntegrationEvaluateScalar[input_Association] := Catch[Block[{$outerRationalNormal=Function[expressions,
    With[{forms=fermatNormalForms[expressions,input["IBPBackend"]]},
      If[FailureQ[forms],Throw[forms,outerIntegrationEvaluateScalar],
        MapThread[If[#2===None,Together[#1],#2]&,{expressions,forms}]]]]},
  AssociationThread[{"Value","Conditions","Truncation"},
    outerIntegrateScalar[input["Integral"],input["Facts"],input["Functions"],input["FunctionIdentities"],
      input["OrderedLimits"]]]],outerIntegrationEvaluateScalar];

outerIntegrationItemMembers[context_Association] := context["ItemMembers"];

outerIntegrationAssemblyData[context_Association,results_Association,members_List] :=
  Table[<|"Members"->{k},"Data"-><|"Results"->Lookup[results,context["MemberItems"][[k]]]|>|>,{k,members}];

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
