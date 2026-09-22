(* Graph/cut topology and optional Born-relative classification are available
   before any integrand is assembled. *)
ClearAll[GenerateMatrixElementGraphs,graphGenerationClassification];
graphGenerationClassification[_,_,None] := None;
graphGenerationClassification[data_Association,cuts_List,born_GraphGenerationResult] := Module[
  {check,b=data["Problem"][[2]],r=born[[1,"Problem",2]],classes,reference},
  check=ValidateGraphGenerationResult[born];If[FailureQ[check],Return[check]];
  If[KeyTake[data,{"Measurement","CutStateKinematics","CutScheme"}]=!=
      KeyTake[born[[1]],{"Measurement","CutStateKinematics","CutScheme"}] ||
      KeyTake[b,{"Model","SourceContract"}]=!=KeyTake[r,{"Model","SourceContract"}] ||
      KeyDrop[b["CalculationSpecification"][[2]],{"LoopOrder","PerturbativeOrder"}]=!=
      KeyDrop[r["CalculationSpecification"][[2]],{"LoopOrder","PerturbativeOrder"}],
    Return[Failure["BornReferencePhysicalDeclarationMismatch",<||>]]];
  classes=ClassifyCutContributions[cuts,born[[1,"CutGraphs"]]];
  If[FailureQ[classes],Return[classes]];
  (* An empty requested sample still validates the supplied Born channel. *)
  reference=ClassifyCutContributions[born[[1,"CutGraphs"]],born[[1,"CutGraphs"]]];
  If[FailureQ[reference],Return[reference]];
  <|"Born"->Join[KeyTake[First[reference]["BornReference"],
      {"CutParticleMultiplicity","ForwardGraphLoopOrder","ConnectedComponentCount"}],
      <|"DiagramCount"->Length[born[[1,"ForwardGraphs"]]],"CutCount"->Length[reference]|>],
    "Contributions"->Map[Join[<|"CutGraphSignature"->Hash[#["CutGraphID"],"SHA256"]|>,
      KeyTake[#,{"WholeContributionClass","AdditionalFinalStateMultiplicity",
        "VirtualCorrectionLoopOrder","CorrectionOrder","BranchLoopOrders"}]]&,classes]|>
];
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
  job=check[CompileQGRAF36Job[problem[[1]],problem,qgraf],"GraphJob"];
  check[RunQGRAF36[job],"GraphExecution"];
  records=check[ParseQGRAF36Output[job],"GraphParsingAndCommunicationCleanup"];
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
