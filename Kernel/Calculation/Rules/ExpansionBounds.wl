(* Bound template multiplicities before expanding their kernels. Grades are
   balanced over the entire cut graph, including both sources and propagators.
   The grade domain is a relaxation: finite maxima are safe even for nonlinear
   slot/EFT templates. When necessary, affine field inventories and EFT powers
   tighten it; no loop-order cutoff is inferred from a local grade. *)
ClearAll[ruleExpansionSourceProfiles, ruleExpansionInsertionProfiles,
  ruleExpansionConjugateSlots, ruleExpansionSlotCounts, ruleExpansionMaximum,
  ruleExpansionCountDomain, compileRuleExpansionBounds];

ruleExpansionSourceProfiles[model_, expression_?(RecordQ["LocalField"]), names_List] := Module[{value},
  value=localFieldContribution[model,expression["SlotID"],expression["LocalField"]];
  If[FailureQ[value],Return[value]];
  {<|"Order"->Lookup[value["PerturbativeOrder"],names,0],"Power"->value["EFTPowerShift"],
    "Slots"->value["RaySlots"],"Variables"->{},"Emissions"-><||>|>}
];
ruleExpansionSourceProfiles[model_, expression_?(RecordQ["WilsonLine"]), names_List] := Module[
  {line,rules},
  line=sourceWilsonLineData[model,expression["LineID"],expression["Path"]];
  If[FailureQ[line],Return[line]];
  rules=sourceEmissionRuleByID[model,#]&/@line["EmissionRuleIDs"];
  If[AnyTrue[rules,FailureQ],Return[SelectFirst[rules,FailureQ]]];
  Map[Function[rule,Module[{data=rule[[2]],count,variables,substitution},
    count=If[IntegerQ[data["Multiplicity"]],data["Multiplicity"],executionSymbol["emissionCount"]];
    variables=If[IntegerQ[count],{},{count}];
    substitution=If[variables==={},{},{data["Multiplicity"]->count}];
    <|"Order"->(Lookup[data["PerturbativeOrder"],names,0]/.substitution),
      "Power"->data["EFTPowerShift"],"Slots"->(data["RaySlots"]/.substitution),
      "Variables"->variables,"Emissions"-><|calculationIndexKey[FirstArgument[rule]]->{count}|>|>]],rules]
];
ruleExpansionSourceProfiles[model_, expression_?(RecordQ["OrderedProduct"]), names_List] := Module[{factors},
  If[expression["OrderedOperators"]==={},Return[Failure["EmptyOrderedSourceOperatorProduct",<||>]]];
  factors=ruleExpansionSourceProfiles[model,#,names]&/@expression["OrderedOperators"];
  If[AnyTrue[factors,FailureQ],Return[SelectFirst[factors,FailureQ]]];
  Map[Function[terms,<|"Order"->Total[Prepend[Lookup[terms,"Order"],ConstantArray[0,Length[names]]]],
    "Power"->Total[Lookup[terms,"Power"]],"Slots"->Lookup[terms,"Slots"],
    "Variables"->Join@@Lookup[terms,"Variables"],"Emissions"->Merge[Lookup[terms,"Emissions"],Flatten]|>],Tuples[factors]]
];
ruleExpansionSourceProfiles[_, expression_, _] := Failure["InvalidSourceOperatorExpression",<|"Expression"->HoldForm[expression]|>];

ruleExpansionConjugateSlots[slots_, fields_Association] := slots/.
  (slot_Association/;KeyExistsQ[slot,"Field"]):>Append[slot,"Field"->
    If[KeyExistsQ[fields,slot["Field"]],fields[slot["Field"]],slot["Field"]]];

ruleExpansionInsertionProfiles[model_, insertion_, names_List] := Module[{data=insertion[[2]],operator,profiles},
  operator=Lookup[data,"Operator",None];
  If[!RecordQ["SourceOperator"][operator],Return[Failure["InvalidSourceOperator",<|"Operator"->operator|>]]];
  If[!KeyExistsQ[operator[[2]],"Expression"] || !NumberQ[Lookup[operator[[2]],"EFTPower",None]],
    Return[Failure["IncompleteSourceOperatorDeclaration",<|"OperatorID"->FirstArgument[operator]|>]]];
  profiles=ruleExpansionSourceProfiles[model,operator[[2,"Expression"]],names];
  If[FailureQ[profiles],Return[profiles]];
  Map[Join[#,<|"Power"->(#["Power"]+operator[[2,"EFTPower"]]),
    "Slots"->If[TrueQ[Lookup[data,"Conjugate",False]],
      ruleExpansionConjugateSlots[#["Slots"],model[[2,"BranchConjugation",2,"Fields"]]],#["Slots"]]|>]&,profiles]
];

(* Count a declared finite-list template symbolically, without materializing
   any kernel or guessing its degree from samples. None denotes a form for
   which this inventory reduction does not produce a count expression. *)
ruleExpansionSlotCounts[slots_List, fields_List, assumptions_] := Module[{counts},
  counts=ruleExpansionSlotCounts[#,fields,assumptions]&/@slots;
  If[MemberQ[counts,None],None,Total[Prepend[counts,ConstantArray[0,Length[fields]]]]]
];
ruleExpansionSlotCounts[slot_Association, fields_List, assumptions_] := Module[{range,body,count,index},
  If[KeyExistsQ[slot,"Field"],
    Return[If[MemberQ[fields,slot["Field"]],Boole[#===slot["Field"]]&/@fields,None]]];
  If[!RecordQ["EmissionList"][slot],Return[None]];
  range=slot["IndexRange"];index=Indexed[Indices`i,{slot["ListIndex"]}];body=slot["Body"];
  count=ruleExpansionSlotCounts[body,fields,assumptions];
  If[count===None || !FreeQ[count,index],Return[None]];
  Simplify[count Max[0,Floor[range[[2]]-range[[1]]]+1],assumptions]
];
ruleExpansionSlotCounts[_,_,_] := None;

ruleExpansionMaximum[objective_,domain_,variables_List] := Module[{result},
  If[FreeQ[objective,Alternatives@@variables],Return[If[domain===False,-Infinity,objective]]];
  result=Maximize[{objective,domain},variables,Integers];
  If[MatchQ[result,{_,_List}],First[result],result]
];

ruleExpansionCountDomain[model_, context_, pair_List, fixed_List, families_List, domain_, variables_List] := Module[
  {fields=Lookup[model[[2,"Fields"]],"FieldID"],sourceCounts,fixedCounts,familyCounts={},
   powers={},extra={},constraints={},cuts,cutCounts,cutVariables,template,m,n,count,power,lower,
   zero,vertexInventory,edgeInventory,totalPower},
  zero=ConstantArray[0,Length[fields]];
  sourceCounts=ruleExpansionSlotCounts[#["Slots"],fields,
    Element[#["Variables"],Integers] && And@@Thread[#["Variables"]>=0]]&/@pair;
  fixedCounts=ruleExpansionSlotCounts[#["Slots"],fields,True]&/@fixed;
  If[MemberQ[Join[sourceCounts,fixedCounts],None],Return[None]];
  Do[
    m=executionSymbol["multiplicity"];n=executionSymbol["familyCount"];
    lower=family["Minimum"];template=family["Template"]/.family["Parameter"]->m;
    count=ruleExpansionSlotCounts[template["Slots"],fields,Element[m,Integers] && m>=lower];power=template["EFTPower"];
    If[count===None || !AllTrue[Append[count,power],PolynomialQ[#,m] && Exponent[#,m]<=1&],Return[None,Module]];
    AppendTo[familyCounts,(count/.m->0) n+(Coefficient[#,m]&/@count) family["Multiplicity"]];
    AppendTo[powers,(power/.m->0) n+Coefficient[power,m] family["Multiplicity"]];
    AppendTo[extra,n];AppendTo[constraints,n>=0 && family["Multiplicity"]>=lower n && (n>0 || family["Multiplicity"]==0)],
    {family,families}];
  cuts=DeleteDuplicates[calculationCutRuleFieldPair/@model[[2,"CutRules"]]];
  cutCounts=Table[Count[cut,field],{cut,cuts},{field,fields}];
  cutVariables=Table[executionSymbol["cutCount"],{Length[cuts]}];
  vertexInventory=Total[Prepend[Join[sourceCounts,familyCounts,
    MapThread[If[#1["Kind"]==="Vertex",#1["Count"] #2,zero]&,{fixed,fixedCounts}]],zero]];
  edgeInventory=Total[Prepend[Join[MapThread[Times,{cutVariables,cutCounts}],
    MapThread[If[#1["Kind"]==="Edge",#1["Count"] #2,zero]&,{fixed,fixedCounts}]],zero]];
  totalPower=Total[Lookup[pair,"Power"]]+Total[powers]+Total[#["Count"] #["Power"]&/@fixed];
  <|"Domain"->(domain && And@@constraints && And@@Thread[cutVariables>=0] &&
    And@@Thread[vertexInventory==edgeInventory] && totalPower==context["Specification"][[2,"PowerCounting",2,"LeadingPower"]]),
    "Variables"->Join[variables,extra,cutVariables]|>
];

compileRuleExpansionBounds[model_,contract_,context_Association] := Module[
  {data=model[[2]],target=context["PerturbativeOrder"],names,profiles,pairs,fixed={},families={},
   conjugation,declaredFamilies,validation,template,variants,variables,domain,objectives,values,
   tightened,calculate,caseResults={},familyKeys,emissionKeys,sourceOrders,sourceEmissions,result,
   zero,normalize,powerRules},
  names=Keys[target];zero=ConstantArray[0,Length[names]];
  profiles=ruleExpansionInsertionProfiles[model,contract[[2,#]],names]&/@{"TInsertion","AntiTInsertion"};
  If[AnyTrue[profiles,FailureQ],Return[SelectFirst[profiles,FailureQ]]];
  pairs=Tuples[profiles];conjugation=data["BranchConjugation"][[2,"Fields"]];
  powerRules=Join[data["BulkVertexRules"],data["BulkPropagatorRules"]];
  validation=validateBulkRulePowers[powerRules];If[FailureQ[validation],Return[validation]];
  Do[Do[
    variants=DeleteDuplicates[{rule[[2,"Slots"]],ruleExpansionConjugateSlots[rule[[2,"Slots"]],conjugation]}];
    Do[AppendTo[fixed,<|"Count"->executionSymbol["ruleCount"],"Kind"->kind,
      "Order"->Lookup[rule[[2,"PerturbativeOrder"]],names,0],"Power"->rule[[2,"EFTPower"]],"Slots"->slots|>],{slots,variants}],
    {rule,If[kind==="Vertex",data["BulkVertexRules"],data["BulkPropagatorRules"]]}],{kind,{"Vertex","Edge"}}];
  declaredFamilies=Lookup[data,"BulkVertexFamilies",{}];
  If[!MatchQ[declaredFamilies,{(___?(RecordQ["BulkVertexFamily"]))}] || !DuplicateFreeQ[FirstArgument/@declaredFamilies],
    Return[Failure["InvalidBulkVertexFamilies",<||>]]];
  Do[
    validation=bulkFamilyMultiplicities[family[[1]],family[[2]],target,0];If[FailureQ[validation],Return[validation,Module]];
    template=Lookup[family[[2]],"RuleTemplate",None];
    If[!AssociationQ[template] || !MatchQ[Lookup[family[[2]],"MultiplicityParameter",None],Indexed[Parameters`n,{_}]],
      Return[Failure["InvalidBulkVertexFamilyTemplate",<|"FamilyID"->family[[1]]|>],Module]];
    variants=DeleteDuplicates[{template,Append[template,"Slots"->ruleExpansionConjugateSlots[template["Slots"],conjugation]]}];
    Do[AppendTo[families,<|"Key"->calculationIndexKey[family[[1]]],"Multiplicity"->executionSymbol["familyMultiplicity"],
      "Minimum"->family[[2,"MinimumMultiplicity"]],"Order"->Lookup[family[[2,"PerturbativeOrderPerMultiplicity"]],names,0],
      "Parameter"->family[[2,"MultiplicityParameter"]],"Template"->variant|>],{variant,variants}],{family,declaredFamilies}];
  familyKeys=calculationIndexKey[FirstArgument[#]]&/@declaredFamilies;
  emissionKeys=DeleteDuplicates[Flatten[Keys[#["Emissions"]]&/@Flatten[profiles,1],1]];
  normalize[value_] := If[value===-Infinity,0,Max[0,value]];
  Do[
    sourceEmissions=Merge[Lookup[pair,"Emissions"],Flatten];
    variables=Join[Flatten[Lookup[pair,"Variables"]],Lookup[fixed,"Count",{}],Lookup[families,"Multiplicity",{}]];
    domain=And@@Join[Thread[variables>=0],
      MapThread[Equal,{Total[Prepend[Join[Lookup[pair,"Order"],#["Count"] #["Order"]&/@fixed,
        #["Multiplicity"] #["Order"]&/@families],zero]],Lookup[target,names]}],
      (#["Multiplicity"]==0 || #["Multiplicity"]>=#["Minimum"])&/@families];
    objectives=Join[Table[Total[Lookup[Select[families,#["Key"]===key&],"Multiplicity",{}]],{key,familyKeys}],
      Flatten[Lookup[pair,"Order"]],Flatten[Values[sourceEmissions]]];
    calculate[d_,v_] := ruleExpansionMaximum[#,d,v]&/@objectives;
    values=calculate[domain,variables];
    If[!AllTrue[values,MatchQ[#,_Integer|_Rational|_Real] || #===-Infinity&],
      tightened=ruleExpansionCountDomain[model,context,pair,fixed,families,domain,variables];
      If[AssociationQ[tightened],values=calculate[tightened["Domain"],tightened["Variables"]]]];
    If[!AllTrue[values,MatchQ[#,_Integer|_Rational|_Real] || #===-Infinity&],
      Return[Failure["RuleExpansionBoundCalculationFailed",<|"Objectives"->objectives,"Bounds"->values|>],Module]];
    values=normalize/@values;
    sourceOrders=If[names==={},{{},{}},
      Partition[Take[values,{Length[familyKeys]+1,Length[familyKeys]+2 Length[names]}],Length[names]]];
    sourceEmissions=Association@MapThread[#1->Max[#2]&,{
      Keys[sourceEmissions],TakeList[Drop[values,Length[familyKeys]+2 Length[names]],Length/@Values[sourceEmissions]]}];
    AppendTo[caseResults,<|"Families"->AssociationThread[familyKeys,Take[values,Length[familyKeys]]],
      "Sources"->AssociationThread[{"TInsertion","AntiTInsertion"},AssociationThread[names,#]&/@sourceOrders],
      "Emissions"->sourceEmissions|>],{pair,pairs}];
  result=<|"Families"->Merge[Prepend[Lookup[caseResults,"Families",{}],AssociationThread[familyKeys,ConstantArray[0,Length[familyKeys]]]],Max],
    "Emissions"->Merge[Prepend[Lookup[caseResults,"Emissions",{}],AssociationThread[emissionKeys,ConstantArray[0,Length[emissionKeys]]]],Max],
    "Sources"->Association@Table[key->Merge[Prepend[#["Sources"][key]&/@caseResults,AssociationThread[names,zero]],Max],
      {key,{"TInsertion","AntiTInsertion"}}]|>;
  result
];
