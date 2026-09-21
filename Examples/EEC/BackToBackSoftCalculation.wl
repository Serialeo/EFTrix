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
  {required,allowed,sourceExecution,integralExecution,declaration,threadPolicy,workerCounts},
  required={"QGRAFBackend","SquaredDistance"};
  allowed=Join[required,{"SourceExecution","IntegralExecution","ThreadPolicy"}];
  If[!ContainsAll[Keys[execution],required] || Complement[Keys[execution],allowed]=!={},
    Return[Failure["ExplicitEECExecutionRequirements",<|"RequiredKeys"->required,
      "AllowedKeys"->allowed|>],Module]];
  sourceExecution=Lookup[execution,"SourceExecution",<||>];
  integralExecution=Lookup[execution,"IntegralExecution",<||>];
  If[!AssociationQ[sourceExecution] || !AssociationQ[integralExecution] ||
      Complement[Keys[sourceExecution],{"CliffordBackend","ParallelWorkers"}]=!={} ||
      Complement[Keys[integralExecution],{"ParallelWorkers"}]=!={},
    Return[Failure["InvalidEECStageExecutionOptions",<|
      "SourceExecutionKeys"->{"CliffordBackend","ParallelWorkers"},
      "IntegralExecutionKeys"->{"ParallelWorkers"}|>],Module]];
  threadPolicy=Lookup[execution,"ThreadPolicy",<||>];
  If[!AssociationQ[threadPolicy] || Complement[Keys[threadPolicy],{"ControllerThreads","WorkerThreads"}]=!={},
    Return[Failure["InvalidEECThreadPolicy",<||>],Module]];
  workerCounts=Lookup[#,"ParallelWorkers",1]&/@{sourceExecution,integralExecution};
  If[!AllTrue[workerCounts,IntegerQ[#] && #>0&],
    Return[Failure["PositiveParallelWorkerCountRequired",<||>],Module]];
  declaration=EECBackToBackSoftProblem[request];
  WithExecutionSession[Join[threadPolicy,<|"ParallelWorkers"->Max[workerCounts]|>],Module[{sources},
    sources=BuildBareIntegralSources[declaration,execution["QGRAFBackend"],
      "CliffordBackend"->Lookup[sourceExecution,"CliffordBackend",None],
      "ParallelWorkers"->Lookup[sourceExecution,"ParallelWorkers",1]];
    If[FailureQ[sources],Return[sources,Module]];
    EvaluateBareIntegralCollection[sources["IntegralTasks"],<|
      "LightConeFrame"->SCETIIPowerCounting["LightConeBasis"],
      "SquaredDistance"->execution["SquaredDistance"]|>,
      "ParallelWorkers"->Lookup[integralExecution,"ParallelWorkers",1]]
  ]]
];
EECBackToBackSoftCalculation[___] := Failure["EECRequestAndExplicitExecutionRequired",<||>];

(* Current invocation, with resource locations supplied by the caller:

   scratch=CreateDirectory[];
   WithCleanup[
     result=EECBackToBackSoftCalculation[EECSoftRequest[2],<|
       "QGRAFBackend"->QGRAFBackend["3.6",<|"Executable"->qgrafExecutable,
         "JobDirectory"->scratch|>],
       "SourceExecution"-><|"CliffordBackend"->formBackend,"ParallelWorkers"->workers|>,
       "IntegralExecution"-><|"ParallelWorkers"->workers|>,
       "SquaredDistance"->IRScalarParameter["EEC.bSquared",<|
         "Expression"->IRScalar[bSquared],"Domain"->Reals,
         "Assumptions"->{bSquared>0},"MassDimension"->-2|>]|>],
     If[DirectoryQ[scratch]&&FileNames["*",scratch]==={},DeleteDirectory[scratch]]
   ];

   result is BareMatrixElementIR only when every supplied source contribution
   is fully integrated at generic regulator parameters. The graph/cut/source
   construction objects are transient and are not retained in the final Bare
   result. A Failure remains a Failure; it is not a zero coefficient. *)
