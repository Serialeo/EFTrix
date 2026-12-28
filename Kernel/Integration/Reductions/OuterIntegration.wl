(* Outer integration of the grouped outer integrals of 05 (stage 06). A
   group has no vector binder left; its distributions are in its scalar
   density. By linearity it is a sum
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
   the integrations state, the form of its Euler integrals stated in its
   branch conventions. A part no form accepts stays an integral; an item that failed
   leaves its integral in place, its failure reported with the item. The
   functions stay declared at the stage.
   An integral item computes everything but its Euler integrals once; each
   of these comes back as a plan (MasterEulerForms.wl): its groups with
   their candidate orders and the class results on success and on failure,
   a symbol standing for the value in the item's result. The cubes of the
   evaluated candidates of every group are formed in parallel (Phase
   Pieces), and ranked (outerEulerRanking); the
   cubes of the first are items of their own (Phase Cube), each with its
   group's integrand, which the pieces do not carry. A group with a
   cube of no value goes on with its next candidate, its cubes formed when
   they are not yet, and when it has none left the Euler integral takes its
   failure result; when every group has a value their sum is taken at
   delta^0 (Phase Sum). The item's value is final when all its Euler
   integrals are. Every item is recorded and resumed by itself. *)
ClearAll[outerIntegrationFacts,outerVectorComponents,outerIntegrationPrepare,outerIntegrationCollectionPrepare,
  outerIntegrationNormal,outerNormalIntegrand,outerGroupNormal,outerIntegrationEvaluateScalar,outerIntegrationEvaluate,outerIntegrationAdvance,
  outerIntegrationOutcome,outerIntegrationItemMembers,outerIntegrationAssemblyData,outerIntegrationAssemble,outerIntegrationResumeItem];

DefineIntegralReduction["OuterIntegration",<|
  "Input"->"OuterIntegration",
  "Prepare"->outerIntegrationPrepare,
  "Collection"-><|"Prepare"->outerIntegrationCollectionPrepare,
    "Evaluate"->outerIntegrationEvaluate,"Advance"->outerIntegrationAdvance,
    "ResumeItem"->outerIntegrationResumeItem,
    "ItemMembers"->outerIntegrationItemMembers,
    "AssemblyData"->outerIntegrationAssemblyData,"Assemble"->outerIntegrationAssemble,
    "FailedItems"->"Route"|>|>];

(* An unchanged scalar integral is still the pending mathematical input.
   A later continuation may now accept its form. Completed transformations,
   including parents with Euler subitems, are reused without recomputation.
   This is the same no-progress completion decision used at group assembly. *)
outerIntegrationResumeItem[input_Association,result_Association] :=
  input["Phase"]=!="Integral" || KeyExistsQ[result,"Pending"] || result["Value"]=!=input["Integral"];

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
  {integral=data["OuterIntegral"],expression,facts,functions,dependencies,integrals,classes,steps,dim,disks},
  facts=outerIntegrationFacts[integral,data["AnalyticContext"]];
  functions=Lookup[integral,"Functions",<||>];
  expression=outerConstantMasters[integral["Expression"],facts,functions];
  If[integral["Integration"]["Variables"]=!={} ||
    FreeQ[expression,ScalarIntegral[_,{{_,_}..},_,_]],Return[None]];
  If[!KeyExistsQ[context,"IBPBackend"],Return[Failure["IBPBackendRequired",<||>]]];
  (* Constraint records annotate deltas already present in Expression.
     Scalar integration consumes those deltas in their bound scope; the
     vector-constraint labels do not impose additional factors. *)
  integral=Append[integral,"Constraints"->{}];
  expression=outerVectorComponents[expression,
    Keys[Lookup[Lookup[integral,"Geometry",<||>],"Vectors",<||>]]];
  steps=Lookup[integral,"OrderedLimits",{}];
  If[!FreeQ[expression,_RadialSliceDensity],
    dim=DeleteDuplicates@Cases[expression,RadialSliceDensity[_,_,_,d_,_]:>d,Infinity];
    disks=If[Length[dim]===1 && Length[steps]===1 && AnyTrue[steps,Function[step,step["Operation"]==="Laurent" &&
        step["Parameter"]===First[dim] && (Lookup[step,"Relation",First[dim]]/.
          Lookup[step,"Coordinate",First[dim]]->step["Point"])===4]],
       simplexDiskData[expression,First[dim],facts],None];
    If[AssociationQ[disks],Return[<|"Integral"->KeyDrop[integral,{"Functions","FunctionIdentities","OrderedLimits"}],
      "Expression"->expression,"Facts"->facts,"Items"->{<|"Integral"->expression,"Functions"->functions,
        "DiskData"->disks,"Dimension"->First[dim]|>}|>]];
    expression=expression/.s_RadialSliceDensity:>Normal[s]];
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
   input and the groups that need it (Members), the items already seen
   (Seen), the integral items with Euler integrals pending (Pending) and
   the final outcomes of the integral items (Outcomes). *)
outerIntegrationCollectionPrepare[prepared_List] := Module[{items,index,memberItems,inputs},
  items=DeleteDuplicates[Join@@Lookup[prepared,"Items"]];
  index=AssociationThread[items,Range[Length[items]]];
  memberItems=Map[Function[group,Lookup[index,Key[#]]&/@group["Items"]],prepared];
  inputs=Append[#,"Phase"->"Integral"]&/@items;
  <|"Inputs"->inputs,"Context"-><|"MemberItems"->memberItems,"Inputs"->inputs,
    "Members"->Lookup[GroupBy[Flatten[MapIndexed[Function[{group,k},{#,First[k]}&/@group],memberItems],1],
      First->Last,DeleteDuplicates],Range[Length[items]]],
    "Seen"-><||>,"Pending"-><||>,"Outcomes"-><||>|>|>
];

(* Exact normal forms of rational expressions are taken by the Fermat of the
   configured IBP backend, and by Together for an expression with more
   variables than Fermat adjoins; a failed process fails the item. *)
SetAttributes[outerIntegrationNormal,HoldRest];
outerIntegrationNormal[backend_Association,expression_] := Catch[Block[{$outerRationalNormal=Function[expressions,
    With[{forms=fermatNormalForms[expressions,backend]},
      If[FailureQ[forms],Throw[forms,outerIntegrationNormal],
        MapThread[If[#2===None,Together[#1],#2]&,{expressions,forms}]]]]},expression],outerIntegrationNormal];

(* An integrand as a sum over products of master functions, kernels and
   distributions, each coefficient in normal form (outerNormalForms). These
   atoms stay top-level factors, as the outer integration reads them. *)
outerNormalIntegrand[ConditionalExpression[e_,c_],functions_Association] :=
  ConditionalExpression[outerNormalIntegrand[e,functions],c];
outerNormalIntegrand[e_,functions_Association] := Module[{atoms,markers,rows},
  atoms=DeleteDuplicates@Cases[e,(g_Symbol[___]/;KeyExistsQ[functions,g])|_Hypergeometric0F1|_Hypergeometric2F1|_CelestialFourierKernel|_CelestialFourierRemainder|_RadialSliceDensity|_DiracDelta|_HeavisideTheta,{0,Infinity}];
  markers=Table[executionSymbol["atom"],Length[atoms]];
  rows=Catch[eulerPolynomialCoefficients[e/.Thread[atoms->markers],markers],eulerMellinIntegrate];
  If[rows===None,Return[e]];
  Total[MapThread[(Times@@(atoms^#1)) #2&,{rows[[All,1]],outerNormalForms[rows[[All,2]]]}]]
];

(* The integral of a group of 05 with its integrands in normal form: the sum
   of its integrals cancels there, and the stored form is much larger. An
   integral given on the unit cube is normalized with its cube. *)
outerGroupNormal[integral_Association,backend_Association] := Module[{functions=Lookup[integral,"Functions",<||>]},
  outerIntegrationNormal[backend,Append[integral,"Expression"->(integral["Expression"]/.
    ScalarIntegral[v_,d_,b_,p_]/;!outerCubeIntegralQ[ScalarIntegral[v,d,b,p]]:>With[{normal=outerNormalIntegrand[b,functions]},ScalarIntegral[v,d,normal,p]])]]];

outerIntegrationEvaluateScalar[input_Association]/;KeyExistsQ[input,"DiskData"] :=
 <|"Value"->diskGermValue[input["DiskData"],input["Dimension"]],"Functions"->input["Functions"],
   "Conditions"->{},"Truncation"->{<|"Definition"->"SimplexDiskMellinContinuation",
     "Continuation"->"Signed radial boundary moments with collinear subtraction. For a repeated distance pole the translated disk and the longitudinal soft Taylor term are subtracted before expansion against a test function."|>}|>;

outerIntegrationEvaluateScalar[input_Association] := outerIntegrationNormal[input["IBPBackend"],
  With[{computed=Reap[
    outerIntegrateScalar[input["Integral"],input["Facts"],input["Functions"],input["FunctionIdentities"],
      input["OrderedLimits"]],{eulerConvergence,scalarFunctionDefinitions}]},
    Append[AssociationThread[{"Value","Conditions","Truncation"},
      ReplacePart[First[computed],2->Join[First[computed][[2]],Join@@Flatten[computed[[2,1]],1]]]],
      "Functions"->Join[input["Functions"],Sequence@@Flatten[computed[[2,2]],1]]]]];

(* An integral item returns its result with the plans of its Euler
   integrals (Pending); a cube, the next cubes of a group and the sum of a
   plan return their Value. *)
outerIntegrationEvaluate[input_Association] := Switch[input["Phase"],
  "Integral",With[{reaped=Reap[Block[{$outerEulerPending=True},outerIntegrationEvaluateScalar[input]],outerEulerPending]},
    If[FailureQ[First[reaped]] || Last[reaped]==={},First[reaped],Append[First[reaped],"Pending"->First[Last[reaped]]]]],
  "Cube",With[{terms=outerIntegrationNormal[input["IBPBackend"],
      outerCubeNormalTerms[Prepend[input["Piece"]["Cube"],input["Integrand"]]]]},
    If[Head[terms]===Failure,terms,
      With[{computed=eulerCubeIntegrate[<|"Variables"->input["Piece"]["Variables"],"Terms"->terms|>,input["Steps"]]},
        If[computed===None,<|"Value"->None,"Functions"-><||>,"Conditions"->{}|>,computed]]]],
  "Pieces",With[{pieces=outerIntegrationNormal[input["IBPBackend"],
      outerEulerCandidatePieces[input["Chamber"],input["Candidate"],input["Regulator"],input["Facts"]]]},
    If[Head[pieces]===Failure,pieces,<|"Value"->pieces|>]],
  "Sum",Block[{$scalarFunctions=input["Functions"]},With[{value=outerEulerValue[input["Values"],input["Delta"]]},
    <|"Value"->value,"Functions"->integralReferencedFunctions[value,$scalarFunctions],
      "Conditions"->input["Conditions"]|>]]];

(* The final outcome of an item: Missing while it or its Euler integrals are
   pending. *)
outerIntegrationOutcome[context_Association,results_Association,i_Integer] := Which[
  KeyExistsQ[context["Outcomes"],i],context["Outcomes"][i],
  !KeyExistsQ[results,i] || KeyExistsQ[context["Pending"],i],Missing["Pending"],
  True,results[i]];

(* The state of every pending plan of an integral item advances as its
   later items return: the cubes of the evaluated candidates of each group,
   then the cubes of its candidates in their ranking until one has a value
   for every cube, then the sum of the groups. An integral item is final
   when all its plans are: their symbols are replaced by their values, or
   by the failure results of plans with a group that has no candidate left.
   A failed later item fails its integral item. *)
outerIntegrationAdvance[context0_Association,results_Association] := Module[
  {context=context0,inputs={},add,piecesItem,next,step,finish,changed=True},
  add[input_,parent_Integer] := (AppendTo[inputs,input];
    context["Inputs"]=Append[context["Inputs"],input];
    context["Members"]=Append[context["Members"],context["Members"][[parent]]];
    Length[context["Inputs"]]);
  piecesItem[i_,r_,g_,k_] := With[{plan=context["Pending"][i]["Plans"][[r]]["Plan"]},
    add[<|"Phase"->"Pieces","Chamber"->plan["Chambers"][[g]]["Chamber"],"Candidate"->k,
      "Regulator"->plan["Regulator"],"Facts"->plan["Facts"],"IBPBackend"->context["Inputs"][[i]]["IBPBackend"]|>,i]];
  (* group g of plan r goes on with the head of its queue *)
  next[i_,r_,g_,queue_List] := With[{plan=context["Pending"][i]["Plans"][[r]]["Plan"]},Which[
    queue==={},context[["Pending",Key[i],"Plans",r,"Value"]]=None,
    MissingQ[queue[[1,2]]],context[["Pending",Key[i],"Plans",r,"Groups",g]]=<|"Wait"->"Pieces",
      "Item"->piecesItem[i,r,g,queue[[1,1]]],"Queue"->Rest[queue]|>,
    True,context[["Pending",Key[i],"Plans",r,"Groups",g]]=<|"Wait"->"Cubes","Queue"->Rest[queue],
      "Items"->Map[add[<|"Phase"->"Cube","Piece"->#,"Integrand"->plan["Chambers"][[g]]["Chamber"]["Integrand"][[2]],
        "Steps"->plan["Steps"],"IBPBackend"->context["Inputs"][[i]]["IBPBackend"]|>,i]&,
        queue[[1,2]]]|>]];
  (* advance plan r of item i; True when something changed *)
  step[i_,r_] := Module[{plan=context["Pending"][i]["Plans"][[r]],values,done=False},
    If[KeyExistsQ[plan,"Value"] || KeyExistsQ[plan,"Sum"] && !KeyExistsQ[results,plan["Sum"]],Return[False,Module]];
    If[KeyExistsQ[plan,"Sum"],
      If[FailureQ[results[plan["Sum"]]],context[["Outcomes",Key[i]]]=results[plan["Sum"]];Return[True,Module]];
      context[["Pending",Key[i],"Plans",r,"Value"]]=results[plan["Sum"]]["Value"];
      context[["Pending",Key[i],"Plans",r,"Functions"]]=results[plan["Sum"]]["Functions"];
      context[["Pending",Key[i],"Plans",r,"Conditions"]]=Lookup[results[plan["Sum"]],"Conditions",{}];Return[True,Module]];
    Do[With[{group=context["Pending"][i]["Plans"][[r]]["Groups"][[g]]},Switch[group["Wait"],
      "Ranking",If[AllTrue[Values[group["Items"]],KeyExistsQ[results,#]&],
        values=Lookup[results,Values[group["Items"]]];done=True;
        If[AnyTrue[values,FailureQ],context[["Outcomes",Key[i]]]=SelectFirst[values,FailureQ];Return[True,Module]];
        next[i,r,g,outerEulerRanking[Transpose[{Keys[group["Items"]],#["Value"]&/@values}],
          Length[plan["Plan"]["Chambers"][[g]]["Chamber"]["Candidates"]]]]],
      "Pieces",If[KeyExistsQ[results,group["Item"]],done=True;
        With[{pieces=results[group["Item"]]},Which[
          FailureQ[pieces],context[["Outcomes",Key[i]]]=pieces;Return[True,Module],
          pieces["Value"]===None,next[i,r,g,group["Queue"]],
          True,next[i,r,g,Prepend[group["Queue"],{0,pieces["Value"]}]]]]],
      "Cubes",If[AllTrue[group["Items"],KeyExistsQ[results,#]&],
        values=Lookup[results,group["Items"]];done=True;
        Which[
          AnyTrue[values,FailureQ],context[["Outcomes",Key[i]]]=SelectFirst[values,FailureQ];Return[True,Module],
          MemberQ[#["Value"]&/@values,None],next[i,r,g,group["Queue"]],
          True,context[["Pending",Key[i],"Plans",r,"Groups",g]]=<|"Wait"->"Done","Value"->Total[#["Value"]&/@values],
            "Functions"->Join[<||>,Sequence@@(#["Functions"]&/@values)],
            "Conditions"->Join@@Lookup[values,"Conditions",{}]|>]]]],
      {g,Length[plan["Groups"]]}];
    plan=context["Pending"][i]["Plans"][[r]];
    If[!KeyExistsQ[plan,"Value"] && AllTrue[plan["Groups"],#["Wait"]==="Done"&],done=True;
      context[["Pending",Key[i],"Plans",r,"Sum"]]=add[<|"Phase"->"Sum","Values"->(#["Value"]&/@plan["Groups"]),
        "Functions"->Join[<||>,Sequence@@(#["Functions"]&/@plan["Groups"])],
        "Conditions"->Join@@Lookup[plan["Groups"],"Conditions",{}],"Delta"->plan["Plan"]["Delta"]|>,i]];
    done];
  (* the result of item i with the values or failure results of its plans *)
  finish[i_] := Module[{pending=context["Pending"][i],result,chosen},
    result=pending["Result"];
    chosen=Map[If[#["Value"]===None,#["Record"]["Fallback"],
      {#["Value"],Join[#["Record"]["Success"][[1]],Lookup[#,"Conditions",{}]],#["Record"]["Success"][[2]]}]&,pending["Plans"]];
    context[["Outcomes",Key[i]]]=<|"Value"->(result["Value"]/.Thread[Lookup[pending["Plans"][[All,"Record"]],"Id"]->chosen[[All,1]]]),
      "Functions"->Join[result["Functions"],Sequence@@Lookup[pending["Plans"],"Functions",<||>]],
      "Conditions"->Join[result["Conditions"],Join@@chosen[[All,2]]],
      "Truncation"->DeleteDuplicates[Join[result["Truncation"],Join@@chosen[[All,3]]]]|>];
  Do[If[!KeyExistsQ[context["Seen"],i],
      context["Seen"]=Append[context["Seen"],i->True];
      If[AssociationQ[results[i]] && KeyExistsQ[results[i],"Pending"],
        context["Pending"]=Append[context["Pending"],i-><|"Result"->KeyDrop[results[i],"Pending"],
          "Plans"->Map[<|"Record"->KeyDrop[#,"Plan"],"Plan"->#["Plan"],"Groups"->ConstantArray[None,Length[#["Plan"]["Chambers"]]]|>&,
            results[i]["Pending"]]|>];
        Do[Do[With[{chamber=results[i]["Pending"][[r]]["Plan"]["Chambers"][[g]]["Chamber"]},
            With[{evaluated=Select[Range[Length[chamber["Candidates"]]],chamber["Candidates"][[#,3]]=!=None&]},
              If[evaluated==={},next[i,r,g,{#,Missing[]}&/@Range[Length[chamber["Candidates"]]]],
                context[["Pending",Key[i],"Plans",r,"Groups",g]]=<|"Wait"->"Ranking",
                  "Items"->AssociationMap[piecesItem[i,r,g,#]&,evaluated]|>]]],
          {g,Length[results[i]["Pending"][[r]]["Plan"]["Chambers"]]}],{r,Length[results[i]["Pending"]]}]]],
    {i,Keys[results]}];
  While[changed,changed=False;
    Do[Which[
        KeyExistsQ[context["Outcomes"],i],context["Pending"]=KeyDrop[context["Pending"],i];changed=True,
        AllTrue[context["Pending"][i]["Plans"],KeyExistsQ[#,"Value"]&],finish[i];context["Pending"]=KeyDrop[context["Pending"],i];changed=True,
        True,Do[If[step[i,r],changed=True],{r,Length[context["Pending"][i]["Plans"]]}]],
      {i,Keys[context["Pending"]]}]];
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
  {integral=prepared["Integral"],integrals=Lookup[prepared["Items"],"Integral"],values,result,continuation,functions},
  values=MapThread[If[FailureQ[#2],{#1,{},{}},Lookup[#2,{"Value","Conditions","Truncation"}]]&,
    {integrals,data["Results"]}];
  functions=Join[<||>,Sequence@@Lookup[prepared["Items"],"Functions",<||>],
    Sequence@@Lookup[Select[data["Results"],AssociationQ],"Functions",<||>]];
  If[values[[All,1]]===integrals,Return[IntegralReductionRemainder[
    Append[integral,"Functions"->integralReferencedFunctions[integral["Expression"],functions]]]]];
  result=outerSubstituteIntegrals[prepared["Expression"],integrals,values,prepared["Facts"]];
  functions=integralReferencedFunctions[result["Expression"],functions];
  continuation=<|"BranchConventions"->Join[{<|"Definition"->"MeromorphicContinuationOfTheOuterIntegrals",
    "ConvergenceDomain"->And@@result["Conditions"]|>},result["Truncation"]]|>;
  If[result["Complete"],IntegralReductionValue[result["Expression"],continuation,functions],
    IntegralReductionRemainder[Join[integral,<|"Expression"->result["Expression"],"Functions"->functions|>],continuation]]
];
