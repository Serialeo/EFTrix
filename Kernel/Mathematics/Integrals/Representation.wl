(* Linear grouping of mathematical integrals and complete mathematical representation data. *)

(* Grouping by binders and mathematical structure *)
(* Finite linearity of scalar integrals; nothing is integrated. A term is an
   exact coefficient times one scalar integral, whose integrand may contain
   further integrals. Terms whose integrals have the same number of binders,
   ordered domains and properties are one integral over common coordinates.
   Integrals form a group when they share such an integral after renaming
   their binders, with the same binder assumptions, and when their remaining
   momentum domains are equal or closed; a group is combined into one input. *)
ClearAll[integralLinearCombine,integralLinearKeys,integralLinearGroups,
  integralMergeData,integralLinearJoin,integralLinearRenameInput,integralLinearTopIntegrals,
  integralExpandFunctions,integralFunctionIndex,integralFunctionReferences,integralIndexReferences,integralFunctionDependencies,
  integralReferencedFunctions];

(* Master functions: an expression refers to f[arguments] for a function
   f -> Function[...] declared once (field Functions, the identities it
   satisfies in FunctionIdentities); a function may refer to others. Expanding substitutes
   them; the functions an expression refers to are those it reaches through
   the definitions. The direct references of every definition can be built
   once and passed to each closure of the same functions. *)
integralExpandFunctions[expression_,functions_Association] :=
  If[functions===<||>,expression,expression//.Normal[functions]];
integralFunctionIndex[functions_Association] := With[{names=Keys[functions]},
  <|"Symbols"->Association[(HoldComplete[#]->#)&/@Select[names,Head[#]===Symbol&]],
    "Other"->Select[names,Head[#]=!=Symbol&]|>];
integralFunctionReferences[expression_,functions_Association] :=
  integralIndexReferences[expression,integralFunctionIndex[functions]];
integralIndexReferences[expression_,index_Association] := Join[
  DeleteDuplicates@Lookup[index["Symbols"],
    Cases[expression,s_Symbol:>HoldComplete[s],{0,Infinity},Heads->True],Nothing],
  Select[index["Other"],!FreeQ[expression,#]&]];
integralFunctionDependencies[functions_Association] := With[{index=integralFunctionIndex[functions]},
  Association@KeyValueMap[#1->integralIndexReferences[#2,index]&,functions]];
integralReferencedFunctions[expression_,functions_Association] :=
  integralReferencedFunctions[expression,functions,integralFunctionDependencies[functions]];
integralReferencedFunctions[expression_,functions_Association,dependencies_Association] := Module[
  {reached=<||>,next},
  next=integralFunctionReferences[expression,functions];
  While[next=!={},
    Scan[(reached[#]=True)&,next];
    next=Select[DeleteDuplicates[Flatten[dependencies[#]&/@next,1]],!KeyExistsQ[reached,#]&]];
  KeyTake[functions,Sort[Keys[reached]]]];

integralLinearTopIntegrals[expression_] := DeleteDuplicates@Flatten[
  Cases[If[Head[#]===Times,List@@#,{#}],_ScalarIntegral,{1}]&/@
    If[Head[expression]===Plus,List@@expression,{expression}],1];

(* Rename the expression and its declarations together, including parameter
   keys. Conditions on a bound coordinate must follow that same coordinate
   when it is renamed. Nested integrations retain their own scopes. *)
integralLinearRenameInput[input_Association,variables_List] := Module[{integrals,rules,local,free,declarations,bound,expression},
  integrals=integralLinearTopIntegrals[input["Expression"]];
  rules=DeleteDuplicates@Flatten[Thread[#[[1]]->Take[variables,Length[#[[1]]]]]&/@integrals,1];
  free=analyticExpressionScalarSymbols[input["Expression"]];
  local=Select[rules,!MemberQ[free,First[#]]&];
  declarations=Join[integralRenameBound[KeyDrop[input,{"Expression","Functions","FunctionIdentities"}]/.
    Association->Inactive[Association],local]/.Inactive[Association]->Association,KeyTake[input,{"Functions","FunctionIdentities"}]];
  bound=integralMergeData[Map[Function[integral,
    integralRenameBound[KeyTake[input["Parameters"],integral[[1]]]/.Association->Inactive[Association],
      Thread[integral[[1]]->Take[variables,Length[integral[[1]]]]]]/.Inactive[Association]->Association],integrals]];
  declarations=Append[declarations,"Parameters"->Join[declarations["Parameters"],bound]];
  expression=input["Expression"]/.integral_ScalarIntegral/;AnyTrue[integrals,SameQ[#,integral]&]:>
    With[{renamed=integralRenameDeclared[integral,Take[variables,Length[integral[[1]]]]]},renamed/;True];
  Append[declarations,"Expression"->expression]
];

integralLinearCombine[expression_Times] := Times@@(integralLinearCombine/@(List@@expression));
integralLinearCombine[expression_Plus] := integralLinearCombine[expression,
  Table[executionSymbol["integralCoordinate"],
    Max[Prepend[Cases[expression,ScalarIntegral[v_List,_,_,_]:>Length[v],{0,Infinity}],0]]]];
integralLinearCombine[expression_Plus,variables_List] := Module[
  {terms=List@@expression,records,groups},
  records=Map[Function[term,Module[{factors,positions,integral,renamed},
    factors=If[Head[term]===Times,List@@term,{term}];
    positions=Flatten@Position[factors,_ScalarIntegral,{1}];
    If[Length[positions]=!=1,Return[<|"Term"->term|>,Module]];
    integral=factors[[First[positions]]];
    renamed=integralRenameDeclared[integral,Take[variables,Length[integral[[1]]]]];
    <|"Term"->term,"Key"->{Length[renamed[[1]]],renamed[[2]],renamed[[4]]},
      "Integrand"->renamed[[3]],"Factors"->Delete[factors,First[positions]]|>]],terms];
  groups=GatherBy[MapIndexed[Append[#1,"GroupKey"->If[KeyExistsQ[#1,"Key"],#1["Key"],First[#2]]]&,records],#["GroupKey"]&];
  Total[Map[Function[group,Module[{common,coefficients,key},
    If[Length[group]===1,Return[First[group]["Term"],Module]];
    key=First[group]["Key"];common=Fold[Intersection,Lookup[group,"Factors"]];
    coefficients=Times@@Fold[scalarRemoveFactorOnce,#["Factors"],common]&/@group;
    (Times@@common) ScalarIntegral[Take[variables,key[[1]]],key[[2]],
      Total[MapThread[Times,{coefficients,Lookup[group,"Integrand"]}]],key[[3]]]]],groups]]
];
integralLinearCombine[expression_] := expression;
integralLinearCombine[expression_,_List] := expression;

(* The comparison keys of one input, one for each of its terms: the integral
   with renamed binders and its integrand replaced by 1, the renamed
   assumptions, and the remaining momentum domain. Keys of different inputs
   rename to the same inert coordinates. *)
integralLinearKeys[input_Association] := Module[{expression=input["Expression"],conditions,domain,context,free},
  conditions=input["Assumptions"];
  context=KeySort[input["AnalyticContext"]];
  domain=If[input["Integration"]["Variables"]==={} && input["Constraints"]==={},"Closed",
    KeySort@Join[KeyDrop[input,{"Expression","AnalyticDomain","Functions","FunctionIdentities"}],<|
      "Integration"->KeySort[input["Integration"]],"Assumptions"->analyticDomainCondition[conditions]|>]];
  free=analyticExpressionScalarSymbols[expression];
  DeleteDuplicates@Map[Function[term,Module[{integrals,key,rules,declarations},
    integrals=Cases[If[Head[term]===Times,List@@term,{term}],_ScalarIntegral];
    If[Length[integrals]=!=1,Nothing,
      key=integralRenameDeclared[ReplacePart[First[integrals],3->1],
        Table[Indexed["IntegralCoordinate",{i}],{i,Length[First[integrals][[1]]]}]];
      rules=Thread[First[integrals][[1]]->key[[1]]];
      declarations=integralRenameBound[KeyTake[input["Parameters"],First[integrals][[1]]]/.
          Association->Inactive[Association],rules]/.Inactive[Association]->Association;
      rules=Select[rules,!MemberQ[free,First[#]]&];
      {domain,key,analyticDomainCondition[integralRenameBound[conditions,rules]],
        integralRenameBound[context,rules],KeySort[declarations]}]]],
    If[Head[expression]===Plus,List@@expression,{expression}]]
];

(* Positions of the inputs, grouped and ordered by their first input. *)
integralLinearGroups[inputs_List] := Module[{index},
  index=GroupBy[Flatten[MapIndexed[Function[{keys,position},(#->First[position])&/@keys],
    integralLinearKeys/@inputs],1],First->Last];
  SortBy[Sort/@ConnectedComponents[Graph[Range[Length[inputs]],
    Flatten[UndirectedEdge@@@Partition[#,2,1]&/@Values[index]]]],First]
];

(* Shared declarations of a group keep every member's entries. *)
integralMergeData[{}] := <||>;
integralMergeData[values_List] /; SameQ@@values := First[values];
integralMergeData[values:{__Association}] := Merge[values,integralMergeData];
integralMergeData[values:{__List}] := DeleteDuplicates[Join@@values];

integralLinearJoin[inputs_List] := Module[{variables,renamed},
  variables=Table[executionSymbol["x"],
    Max[Prepend[Length[#[[1]]]&/@Flatten[integralLinearTopIntegrals/@Lookup[inputs,"Expression"],1],0]]];
  renamed=integralLinearRenameInput[#,variables]&/@inputs;
  Join[First[renamed],<|
    "Expression"->integralLinearCombine[Total[Lookup[renamed,"Expression"]],variables],
    "Assumptions"->And@@analyticConditionList[Lookup[renamed,"Assumptions"]],
    "Geometry"->integralMergeData[Lookup[renamed,"Geometry"]],
    "Parameters"->integralMergeData[Lookup[renamed,"Parameters"]],
    "AnalyticDomain"->DeleteDuplicates@Flatten[Lookup[renamed,"AnalyticDomain"],1]|>,
    With[{functions=Join@@Lookup[renamed,"Functions",<||>]},If[functions===<||>,<||>,
      <|"Functions"->functions,"FunctionIdentities"->Join@@Lookup[renamed,"FunctionIdentities",<||>]|>]]]
];

(* Geometry, free parameters and mathematical definitions *)
(* A mathematical delivery closes every vector binder and declares the free
   scalar invariants. All facts come from the already compiled mathematics;
   no model, measurement or physical convention is consulted here. *)
ClearAll[integralRepresentationGeometry,integralRepresentationData,integralRepresentationExpression,
  integralRepresentationFunctions];

integralRepresentationGeometry[geometry_Association,expressions_] := Module[
  {vectors=geometry["Vectors"],metrics=geometry["Metrics"],definitions,directions,needed,previous},
  definitions=Lookup[geometry,"VectorDefinitions",{}];
  directions=If[FreeQ[expressions,_Indexed],{},Lookup[geometry,"FutureDirections",{}]];
  needed=analyticExpressionScalarSymbols[{expressions,directions}];
  While[True,
    previous=needed;
    needed=Union[needed,analyticExpressionScalarSymbols[{
      KeyTake[vectors,needed],KeyTake[metrics,needed],
      Select[definitions,MemberQ[needed,First[#]]&]}]];
    If[needed===previous,Break[]]];
  <|"Vectors"->KeyTake[vectors,needed],"Metrics"->KeyTake[metrics,needed],
    "VectorDefinitions"->Select[definitions,MemberQ[needed,First[#]]&],"FutureDirections"->directions|>
];

integralRepresentationData[inputs_List,declarations_Association] := Module[
  {geometry,parameters,remaining,mathematics,invariants,rules,definitions,conditions,renamed,free,needed,previous},
  geometry=integralMergeData[Prepend[#["Geometry"]&/@inputs,declarations["Geometry"]]];
  parameters=integralMergeData[Prepend[#["Parameters"]&/@inputs,declarations["Parameters"]]];
  remaining=#["Variable"]&/@Flatten[#["Integration"]["Variables"]&/@inputs,1];
  mathematics=KeyTake[#,{"Expression","Assumptions","AnalyticContext","AnalyticDomain"}]&/@inputs;
  invariants=DeleteDuplicates@Flatten[MapThread[Function[{input,fields},
    With[{symbols=analyticExpressionScalarSymbols[input["Expression"]]},
      Cases[fields,dot:Dot[a_Symbol,g_Symbol,b_Symbol]/;
        KeyExistsQ[geometry["Metrics"],g] && KeyExistsQ[geometry["Vectors"],a] &&
          KeyExistsQ[geometry["Vectors"],b] && MemberQ[symbols,a] && MemberQ[symbols,b] &&
          FreeQ[{a,b},Alternatives@@remaining]:>dot,{0,Infinity}]]],{inputs,mathematics}],1];
  rules=(#->executionSymbol["s"])&/@invariants;
  renamed=Map[Function[input,Join[input,Map[integralRenameBound[#,rules]&,
    KeyTake[input,{"Expression","Assumptions","AnalyticContext","AnalyticDomain"}]]]],inputs];
  free=analyticExpressionScalarSymbols[
    KeyTake[#,{"Expression","Assumptions","AnalyticContext","AnalyticDomain"}]&/@renamed];
  rules=Select[rules,MemberQ[free,Last[#]]&];
  invariants=First/@rules;
  definitions=Reverse/@rules;
  conditions=vectorIntegralScope[<|"Geometry"->geometry,"Parameters"->parameters|>,
    (vectorIntegralInvariantConditions/@invariants)/.rules];
  parameters=Join[parameters,Association@MapThread[Function[{rule,condition},
    Last[rule]-><|"Domain"->Complexes,"Assumptions"->analyticConditionList[condition],
      "MassDimension"->vectorIntegralScope[<|"Geometry"->geometry,"Parameters"->parameters|>,
        vectorIntegralDimension[First[rule]]]|>],{rules,conditions}]];
  renamed=Map[Function[input,Append[input,"Parameters"->Join[input["Parameters"],
      KeyTake[parameters,analyticExpressionScalarSymbols[KeyTake[input,
        {"Expression","Assumptions","AnalyticContext","AnalyticDomain"}]]]]]],renamed];
  geometry=integralRepresentationGeometry[geometry,{definitions,
    KeyTake[#,{"Expression","Integration","Constraints","Assumptions","AnalyticContext","AnalyticDomain"}]&/@renamed}];
  free=Union[analyticExpressionScalarSymbols[{integralRepresentationExpression/@renamed,definitions,geometry}],
    Flatten[Map[Function[input,Complement[
      analyticExpressionScalarSymbols[KeyTake[input,{"Assumptions","AnalyticContext","AnalyticDomain"}]],
      Complement[Join[Flatten@Cases[input["Expression"],ScalarIntegral[v_,_,_,_]:>v,{0,Infinity}],
        #["Variable"]&/@input["Integration"]["Variables"]],
        analyticExpressionScalarSymbols[integralRepresentationExpression[input]]]]],renamed]]];
  needed=free;
  While[True,
    previous=needed;
    needed=Union[needed,analyticExpressionScalarSymbols[Values[KeyTake[parameters,needed]]]];
    If[needed===previous,Break[]]];
  parameters=KeyTake[parameters,needed];
  <|"Inputs"->renamed,"Parameters"->parameters,"Definitions"->definitions,
    "Geometry"->geometry,
    "Assumptions"->And@@Flatten[KeyValueMap[Join[{Element[#1,#2["Domain"]]},
      Lookup[#2,"Assumptions",{}]]&,parameters]],
    "BranchConventions"-><|
      "ComplexPowersAndSpecialFunctions"->"Principal branches; boundary directions are the explicit positive-epsilon limits in Expression.",
      "Continuation"->"Each integral and master formula is continued meromorphically from its stated convergence domain. Conditions inside an integral have that integral's variable scope.",
      "BoundaryLimits"->"Take each epsilon limit after all enclosing integrations. Epsilon is positive and is not a regulator parameter.",
      "VectorMeasures"->"FullRegion[d] denotes real d-dimensional Lebesgue measure in an orthonormal coordinate realization of the declared bilinear geometry; symbolic dimensions are defined by meromorphic continuation.",
      "VectorComponents"->"Indexed[v,1] denotes the first component in that coordinate realization. Where FutureDirections are supplied, their sum fixes its positive time direction; normalize that sum with the declared metric when it is timelike."|>|>
];

integralRepresentationExpression[input_Association] := Module[{variables=input["Integration"]["Variables"]},
  If[variables==={},input["Expression"],
    ScalarIntegral[Lookup[variables,"Variable"],
      (With[{dimension=#["Dimension"]},Inactive[FullRegion][dimension]])&/@variables,
      input["Expression"],<|"ConvergenceConditions"->analyticConditionList[input["Assumptions"]]|>]]
];

(* Definitions of the non-System mathematical heads supported by the
   analytic layer. Only functions actually present in the delivered formula
   are included. Their continuation is mathematical, never model dependent. *)
integralRepresentationFunctions[expression_] := Association@DeleteCases[{
  If[FreeQ[expression,_mplG],Nothing,
    mplG-><|"Definition"->"mplG[word,z] is the iterated integral G(word;z). G({},z)=1; G({0,...,0},z)=Log[z]^n/n! for n zeros; otherwise G({a,rest...},z)=Integral[G({rest...},t)/(t-a),{t,0,z}], with the positive-real tangential base point at 0. Nonzero letters on the real integration path are approached as a-I epsilon, epsilon->0+. At z=1 use the tangential endpoint value: the coefficient of r^0 (Log[r])^0 in G(word,1-r) as r->0+. Take the epsilon boundary at fixed positive r before this endpoint finite part. Log uses its principal branch."|>],
  If[FreeQ[expression,Inactive[DiracDelta][_?(RecordQ["VectorDelta"])]],Nothing,
    Inactive[DiracDelta]-><|
      "Definition"->"Inactive[DiracDelta][<|\"Vector\"->v,\"Dimension\"->d|>] is the d-dimensional Dirac distribution in the declared real coordinate space or projected subspace. In orthonormal coordinates it is product(DiracDelta[v_j],j=1..d), with Lebesgue measure and integral 1. Its Gaussian representation uses the positive coordinate norm sum(v_j^2,j=1..d): (4 Pi t)^(-d/2) Exp[-sum(v_j^2)/(4 t)], t->0 from above. Symbolic d is continued dimensionally with the enclosing integral; the coordinate norm does not replace the declared bilinear metric."|>]
},Nothing];
