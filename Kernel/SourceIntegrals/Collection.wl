(* A common source endpoint is resolved before any member is called a value.
   The mathematical collection uses only actual binders, measures, domains,
   conditions and prescriptions. The executor owns source provenance. *)
ClearAll[sourceIntegrationPrepare,sourceIntegrationEvaluate,sourceIntegrationKey,
  sourceIntegrationDomainKey,sourceIntegrationClosedMomentumDomainQ,
  sourceIntegrationBinderKeys,sourceIntegrationCollectionPrepare,
  sourceIntegrationCollectionEvaluate,sourceIntegrationAssemblyData,
  sourceIntegrationAssemble,sourceIntegrationJointInput];

sourceIntegrationKey[input_Association] := {"SourceIntegration",
  KeyDrop[input,{"Sources","SourceBinding","RegulatorExpansion","ContributionKey"}]};
(* Remaining momentum measures and constraints can be common before their
   scalarization. Compare the complete remaining mathematical domain; the
   expression and its inner-value continuation records are merged below. *)
sourceIntegrationDomainKey[input_Association] := KeySort@Join[
  KeyDrop[input,{"Expression","Sources","SourceBinding","RegulatorExpansion",
    "ContributionKey","AnalyticDomain","AnalyticContext"}],
  <|"Integration"->KeySort@KeyDrop[input["Integration"],"DeclaredSubintegrals"],
    "Assumptions"->analyticDomainCondition[Lookup[input,"Assumptions",True]]|>];

(* Once all momentum measures have been consumed, the scalar binders and
   kernels contain the complete remaining measure and weights. Historical
   source routing records cannot prevent finite linearity on that measure. *)
sourceIntegrationClosedMomentumDomainQ[input_Association] :=
  input["Integration"]["Variables"]==={} && input["ResidualConstraints"]==={} &&
    input["CutCount"]===0 && input["Integration"]["SupportFactors"]==={} &&
    input["Integration"]["Measure"]===IRScalar[1];

(* Admission prepares the actual integral; it does not close individual
   endpoint poles before the other members have reached this collection. *)
sourceIntegrationPrepare[input_Association,context_Association] := Module[{expression,integrals,mathematical},
  If[!KeyExistsQ[context,"AnalyticBackend"]||
      integralUnresolvedWorkQ[sourceIntegrationKey[input]],Return[None]];
  expression=sourceIntegrationCombine[input["Expression"],Lookup[input,"Assumptions",True]];
  If[FailureQ[expression],Return[expression]];
  integrals=DeleteDuplicates@Cases[expression,
    integral_IRDeclaredIntegral/;FreeQ[integral[[3]],_IRDeclaredIntegral]&&
      Lookup[integral[[4]],"Measure",None]==="Lebesgue"&&
      MatchQ[integral[[1]],{__Symbol}]:>integral,{0,Infinity}];
  If[integrals==={},Return[None]];
  mathematical=KeyDrop[input,{"Sources","SourceBinding","RegulatorExpansion","ContributionKey"}];
  <|"Input"->Append[mathematical,"Expression"->expression],"Integrals"->integrals,
    "Execution"->KeyTake[context,{"AnalyticBackend"}]|>
];

sourceIntegrationBinderKeys[prepared_Association,coordinates_List] :=
  ({Length[#[[1]]],#[[2]],#[[4]]}&/@
    (sourceIntegrationRename[#,Take[coordinates,Length[#[[1]]]],
      Lookup[prepared["Input"],"Assumptions",True]]&/@prepared["Integrals"]));

sourceIntegrationJointInput[prepared_List] := Module[{inputs,expression,context},
  inputs=Lookup[prepared,"Input"];
  If[Length[inputs]===1,Return[First[inputs]]];
  expression=sourceIntegrationCombine[canonicalizeIRSum[Lookup[inputs,"Expression"]],
    And@@Lookup[inputs,"Assumptions",True]];
  If[FailureQ[expression],Return[expression]];
  context=bareMergeAnalyticContexts[Lookup[inputs,"AnalyticContext",
    bareAnalyticContext[{},{},{},{},{}]]];
  If[FailureQ[context],Return[context]];
  Join[First[inputs],<|"Expression"->expression,"Assumptions"->And@@Lookup[inputs,"Assumptions",True],
    "AnalyticContext"->context,
    "AnalyticDomain"->DeleteDuplicates@Flatten[Lookup[inputs,"AnalyticDomain",{}],1],
    "Integration"->Join[First[inputs]["Integration"],<|"DeclaredSubintegrals"->
      DeleteDuplicates@Cases[expression,_IRDeclaredIntegral,{0,Infinity}]|>]|>]
];

sourceIntegrationCollectionPrepare[prepared_List] := Module[
  {coordinates,keys,domains,edges,groups,inputs},
  coordinates=Table[Unique["sourceCollectionCoordinate$",{Temporary}],
    Max[Flatten[(Length[#[[1]]]&/@#["Integrals"])&/@prepared]]];
  keys=sourceIntegrationBinderKeys[#,coordinates]&/@prepared;
  domains=sourceIntegrationDomainKey[#["Input"]]&/@prepared;
  edges=UndirectedEdge@@#&/@Select[Subsets[Range[Length[prepared]],{2}],
    (SameQ[domains[[First[#]]],domains[[Last[#]]]] ||
      (AllTrue[prepared[[#]],sourceIntegrationClosedMomentumDomainQ[#["Input"]]&]&&
        SameQ[domains[[First[#]]]["Assumptions"],domains[[Last[#]]]["Assumptions"]]))&&
      !DisjointQ[keys[[First[#]]],keys[[Last[#]]]]&];
  groups=SortBy[ConnectedComponents[Graph[Range[Length[prepared]],edges]],Min];
  inputs=Map[Function[members,With[{input=sourceIntegrationJointInput[prepared[[members]]]},
    If[FailureQ[input],Return[input,Module]];
    <|"Input"->input,"Execution"->First[prepared[[members]]]["Execution"]|>]],groups];
  If[AnyTrue[inputs,FailureQ],Return[SelectFirst[inputs,FailureQ]]];
  <|"Inputs"->inputs,"Context"-><|"Members"->groups|>|>
];

sourceIntegrationCollectionEvaluate[prepared_Association] := Module[{result},
  result=sourceIntegrationCompute[prepared["Input"],prepared["Execution"]];
  If[FailureQ[result],Return[result]];
  If[result===None,
    integralRecordUnresolvedWork[sourceIntegrationKey[prepared["Input"]]];
    Return[IntegralReductionRemainder[prepared["Input"]]]];
  sourceIntegrationResultValue[result]
];

sourceIntegrationAssemblyData[context_Association,results_List,_Integer] :=
  MapThread[<|"Members"->#1,"Data"->#2|>&,{context["Members"],results}];
sourceIntegrationAssemble[value_,_List] := value;

sourceIntegrationEvaluate[prepared_Association] := sourceIntegrationCollectionEvaluate[prepared];
