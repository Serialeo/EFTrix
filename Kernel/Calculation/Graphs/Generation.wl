(* Graph/cut topology and optional Born-relative classification are available
   before any integrand is assembled. *)
ClearAll[GenerateMatrixElementGraphs,graphGenerationClassification];
graphGenerationClassification[_,_,None] := None;
graphGenerationClassification[data_Association,_List,born_GraphGenerationResult] :=
  ClassifyCutContributions[GraphGenerationResult[Append[data, "Classification" -> None]], born];
graphGenerationClassification[___] := Failure["ExplicitBornGraphResultRequired",<||>];
Options[GenerateMatrixElementGraphs]={"BornReference"->None};

GenerateMatrixElementGraphs[declaration_Association,qgraf_QGRAFBackend,OptionsPattern[]] := Catch[Module[
  {required,check,compiled,problem,job,records,graphs,cuts,classification,data,result,signature},
  required={"Model","SourceContract","Request","Measurement","CutStateKinematics","CutScheme"};
  If[Sort[Keys[declaration]]=!=Sort[required],
    Return[Failure["CompletePhysicalDeclarationRequired",<|"RequiredKeys"->required|>],Module]];
  check[value_,stage_] := If[!FreeQ[value,_Failure|$Failed|$Aborted],
    Throw[Failure["GraphGenerationFailed",<|"Stage"->stage,"Cause"->value|>],graphGenerationTag],value];
  signature=check[stageResultSourceSignature[],"SourceIdentity"];
  compiled=check[compileMatrixElementProblemWithContext[declaration["Model"],
    declaration["SourceContract"],declaration["Request"]],"Compile"];
  problem=compiled["Problem"];
  job=check[CompileQGRAF4Job[problem[[1]],problem,qgraf],"GraphJob"];
  records=check[RunQGRAF4[job],"GraphExecutionParsingAndCleanup"];
  graphs=MapIndexed[check[BuildForwardGraphIRFromQGRAF[{problem[[1]],First[#2]},problem,#1],
    "ForwardGraph"]&,records];
  cuts=check[Flatten[BuildCutGraphRecords[problem,#,declaration["CutScheme"]]&/@graphs,1],"PhysicalCuts"];
  data=<|"SourceSignature"->signature,"Problem"->problem,
    "Measurement"->declaration["Measurement"],"CutStateKinematics"->declaration["CutStateKinematics"],
    "CutScheme"->declaration["CutScheme"],"ForwardGraphs"->graphs,"CutGraphs"->cuts|>;
  classification=check[graphGenerationClassification[data,cuts,OptionValue["BornReference"]],"BornClassification"];
  result=GraphGenerationResult[Append[data,"Classification"->classification]];
  ValidateGraphGenerationResult[result]
],graphGenerationTag];
GenerateMatrixElementGraphs[___] := Failure["PhysicalDeclarationAndExplicitGraphBackendRequired",<||>];
