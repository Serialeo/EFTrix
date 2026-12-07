(* Initialize the ordinary Wolfram parallel pool with the full package.
   The staged scheduler has its own request-scoped mathematical workers. *)
ClearAll[LaunchEFTrixKernels];
LaunchEFTrixKernels::usage = "LaunchEFTrixKernels[n] ensures that the local Wolfram parallel pool has at least n kernels, loads the current EFTrix package on every kernel in the pool, and returns their kernel objects.";

LaunchEFTrixKernels[n_Integer?Positive] := Module[
  {existing=Kernels[], missing, kernels, initialized, success=False},
  missing=n-Length[existing];
  WithCleanup[
    If[missing>0,
      LaunchKernels[If[$OperatingSystem==="Windows",missing,
        KernelConfiguration["Local","KernelCount"->missing,"LinkProtocol"->"SharedMemory"]],
        ProgressReporting->False]];
    kernels=Kernels[];
    If[Length[kernels]<n,Return[Failure["ParallelWorkerLaunchIncomplete",<|
      "RequestedWorkers"->n,"KernelCount"->Length[kernels]|>]]];
    initialized=With[{directory=$EFTrixKernelDirectory,configuration=EFTrixRuntime`$Configuration},
      ParallelEvaluate[
        $Path=DeleteDuplicates[Prepend[$Path,directory]];
        If[AssociationQ[configuration],EFTrixRuntime`$Configuration=configuration];
        If[EFTrix`Private`$EFTrixKernelDirectory=!=directory || !MemberQ[$Packages,"EFTrix`"],
          Check[Get[FileNameJoin[{directory,"EFTrix.wl"}]];True,False],True] &&
          TrueQ[EFTrix`Private`$integralReductionCompilationStatus],
        kernels,DistributedContexts->None]];
    If[initialized=!=ConstantArray[True,Length[kernels]],
      Return[Failure["ParallelKernelInitializationFailed",<|"Results"->initialized|>]]];
    success=True;
    kernels,
    If[!success,Scan[CloseKernels,Complement[Kernels[],existing]]]]
];
LaunchEFTrixKernels[_] := Failure["PositiveParallelWorkerCountRequired",<||>];
