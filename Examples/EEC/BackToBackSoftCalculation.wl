(* Exact regulated Bare calculation. This Example contains no integral formula,
   coefficient table, graph-number dispatch, saved output, regulator limit,
   regulator expansion, subtraction or renormalization.

   The supplied reference model has one massless quark flavor and TF=1/2.
   A general flavor sum is not implicitly switched on by this Example. *)
Needs["EFTrix`"];
Needs["EFTrix`Physics`SCETII`"];
Get[FileNameJoin[{DirectoryName[$InputFileName],"BackToBackSoftProblem.wl"}]];
ClearAll[EECBackToBackSoftCalculation];

EECBackToBackSoftCalculation[request_CalculationRequest,execution_Association] := Module[
  {required,declaration,sources,evaluation},
  required={"QGRAFBackend","SquaredDistance"};
  If[Sort[Keys[execution]]=!=Sort[required],
    Return[Failure["ExplicitEECExecutionRequirements",<|"RequiredKeys"->required|>],Module]];
  declaration=EECBackToBackSoftProblem[request];
  sources=BuildBareIntegralTasks[declaration,execution["QGRAFBackend"]];
  If[FailureQ[sources],Return[sources,Module]];
  evaluation=EvaluateLaplaceIntegralCollection[sources["IntegralTasks"],
    SCETIIPowerCounting["LightConeBasis"],
    <|"SquaredDistance"->execution["SquaredDistance"]|>];
  If[FailureQ[evaluation],Return[evaluation,Module]];
  <|"Evaluation"->evaluation,"CompiledProblem"->sources["CompiledProblem"],
    "ForwardGraphs"->sources["ForwardGraphs"],"CutGraphs"->sources["CutGraphs"],
    "AssemblyCoverage"->sources["AssemblyCoverage"],
    "Regulator"->"ExponentialPositionDisplacement",
    "FlavorScope"->"One massless reference-quark flavor with TF=1/2."|>
];
EECBackToBackSoftCalculation[___] := Failure["EECRequestAndExplicitExecutionRequired",<||>];

(* Current invocation, with resource locations supplied by the caller:

   scratch=CreateDirectory[];
   WithCleanup[
     result=EECBackToBackSoftCalculation[EECSoftRequest[2],<|
       "QGRAFBackend"->QGRAFBackend["3.6",<|"Executable"->qgrafExecutable,
         "JobDirectory"->scratch|>],
       "SquaredDistance"->IRScalarParameter["EEC.bSquared",<|
         "Expression"->IRScalar[bSquared],"Domain"->Reals,
         "Assumptions"->{bSquared>0},"MassDimension"->-2|>]|>],
     If[DirectoryQ[scratch]&&FileNames["*",scratch]==={},DeleteDirectory[scratch]]
   ];

   result["Evaluation"] is BareMatrixElementIR only when every supplied source
   contribution is fully integrated at generic regulator parameters. A Failure
   remains a Failure; it is not a zero coefficient. *)
