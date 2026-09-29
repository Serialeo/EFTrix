(* Graph/cut topology and optional Born-relative classification are available
   before any integrand is assembled. *)
ClearAll[GenerateMatrixElementGraphs,graphGenerationClassification,
  graphGenerationCompactCut];
graphGenerationCompactCut[CutGraphIR[id_,data_Association]] :=
  CutGraphIR[id,Join[
    KeyDrop[data,{"ForwardGraph","CutSchemeID","MomentumSpace"}],
    <|"WeightFactors"->KeyDrop[data["WeightFactors"],"DiagramCombinatorialFactor"]|>
  ]];
graphGenerationClassification[_,None] := None;
graphGenerationClassification[data_Association,born_GraphGenerationResult] :=
  ClassifyCutContributions[GraphGenerationResult[Append[data, "Classification" -> None]], born];
graphGenerationClassification[___] := Failure["ExplicitBornGraphResultRequired",<||>];
Options[GenerateMatrixElementGraphs]={"BornReference"->None};

GenerateMatrixElementGraphs[declaration_Association,qgraf_QGRAFBackend,OptionsPattern[]] := Catch[Module[
  {required,check,compiled,problem,job,records,graphs,cuts,contributingIDs,classification,data,result},
  required={"Model","SourceContract","Request","Measurement","CutStateKinematics","CutScheme"};
  If[Sort[Keys[declaration]]=!=Sort[required],
    Return[Failure["CompletePhysicalDeclarationRequired",<|"RequiredKeys"->required|>],Module]];
  check[value_,stage_] := If[!FreeQ[value,_Failure|$Failed|$Aborted],
    Throw[Failure["GraphGenerationFailed",<|"Stage"->stage,"Cause"->value|>],graphGenerationTag],value];
  compiled=check[compileMatrixElementProblemWithContext[declaration["Model"],
    declaration["SourceContract"],declaration["Request"]],"Compile"];
  problem=compiled["Problem"];
  job=check[CompileQGRAF4Job[problem[[1]],problem,qgraf],"GraphJob"];
  records=check[RunQGRAF4[job],"GraphExecutionParsingAndCleanup"];
  graphs=check[BuildForwardGraphIRFromQGRAF[
    {problem[[1]],#[[1,2]]},problem,#],"ForwardGraph"]&/@records;
  cuts=check[Flatten[BuildCutGraphRecords[problem,#,declaration["CutScheme"]]&/@graphs,1],"PhysicalCuts"];
  contributingIDs=AssociationMap[True&,DeleteDuplicates[#[[1,1]]&/@cuts]];
  graphs=Select[graphs,KeyExistsQ[contributingIDs,#[[1]]]&];
  cuts=graphGenerationCompactCut/@cuts;
  data=<|"Problem"->problem,
    "Measurement"->declaration["Measurement"],"CutStateKinematics"->declaration["CutStateKinematics"],
    "CutScheme"->declaration["CutScheme"],"ForwardGraphs"->graphs,"CutGraphs"->cuts|>;
  classification=check[graphGenerationClassification[data,OptionValue["BornReference"]],"BornClassification"];
  result=GraphGenerationResult[Append[data,"Classification"->classification]];
  result
],graphGenerationTag];
GenerateMatrixElementGraphs[___] := Failure["PhysicalDeclarationAndExplicitGraphBackendRequired",<||>];
