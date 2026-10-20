(* Request-scoped resources. No cross-request kernels, source cache or memory
   quotas. Automatic thread settings mean the current runtime's own settings. *)
ClearAll[WithExecutionSession,executionWorkerExchange,executionWorkerStage,
  executionReleaseWorkerStage,$executionSession,$executionActiveWorkers];
$executionSession=None;
$executionActiveWorkers={};
SetAttributes[WithExecutionSession,HoldRest];

executionWorkerExchange[kernels_List,send_Function,label_String,seconds_] := Module[
  {result,response,position,kernel},
  result=TimeConstrained[Catch[
    Do[AppendTo[$executionActiveWorkers,<|"Kernel"->k,"Index"->label|>];
      If[send[k]===$Failed,Throw[Failure["WorkerStageSendFailed",<|"Stage"->label|>]]],{k,kernels}];
    While[$executionActiveWorkers=!={},
      position=None;
      Do[kernel=$executionActiveWorkers[[j,"Kernel"]];
        If[!MemberQ[Kernels[],kernel],Throw[Failure["WorkerUnavailable",<|"Stage"->label|>]]];
        response=Check[Parallel`Developer`ReceiveIfReady[kernel],$Failed];
        If[response=!=Parallel`Developer`$NotReady,position=j;Break[]],{j,Length[$executionActiveWorkers]}];
      If[position===None,Pause[0.01],
        $executionActiveWorkers=Delete[$executionActiveWorkers,position];
        If[!MatchQ[response,{label,_Integer}],
          Throw[Failure["WorkerStageAcknowledgementFailed",<|"Stage"->label,"Cause"->response|>]]]]];True],
    seconds,Failure["WorkerStageTimeout",<|"Stage"->label|>]];
  result
];

executionWorkerStage[kernels_List,work_Function] := Module[{initialized},
  If[!MemberQ[$executionSession["Initializations"],$executionWorkerInitialization],
    initialized=executionWorkerExchange[$executionSession["Kernels"],
      Function[k,executionInitializeWorker[k,$executionSession["WorkerThreads"]]],
      "Initialized",$executionSession["InitializationTimeSeconds"]];
    If[FailureQ[initialized],Return[initialized]];
    $executionSession["Initializations"]=Append[$executionSession["Initializations"],$executionWorkerInitialization]];
  With[{stage=executionWorkerPacket[work]},executionWorkerExchange[kernels,
    Function[k,Parallel`Developer`Send[k,
      EFTrix`Private`$EFTrixWorkerFunction=EFTrix`Private`executionWorkerPacketValue[stage];
      {"StageReady",$KernelID}]],"StageReady",$executionSession["InitializationTimeSeconds"]]]
];

executionReleaseWorkerStage[kernels_List] := executionWorkerExchange[kernels,
  Function[k,Parallel`Developer`Send[k,
    EFTrix`Private`$EFTrixWorkerFunction=.;{"StageReleased",$KernelID}]],
  "StageReleased",$executionSession["CleanupTimeSeconds"]];

WithExecutionSession[settings_Association,body_] := Module[
  {workers,workerThreads,controllerThreads,cleanupSeconds,initSeconds,
   existing={},owned={},launchAttempted=False,launchComplete=False,saved=None,cleanup=True,restored=True,outcome,initialized,launched,fail,tag=Unique["executionSession",{Temporary}]},
  fail[cause_] := Throw[cause,tag];
  If[$KernelID=!=0 || AssociationQ[$executionSession],Return[Failure["ControllerExecutionSessionRequired",<||>]]];
  If[Complement[Keys[settings],{"ParallelWorkers","WorkerThreads","ControllerThreads",
      "CleanupTimeSeconds","InitializationTimeSeconds"}]=!={},
    Return[Failure["UnknownExecutionResourceSettings",<||>]]];
  workers=executionWorkerCount[Lookup[settings,"ParallelWorkers",1]];
  If[FailureQ[workers],Return[workers]];
  workerThreads=Lookup[settings,"WorkerThreads",Automatic];
  controllerThreads=Lookup[settings,"ControllerThreads",Automatic];
  cleanupSeconds=Lookup[settings,"CleanupTimeSeconds",10];
  initSeconds=Lookup[settings,"InitializationTimeSeconds",120];
  If[!AllTrue[{workerThreads,controllerThreads},#===Automatic || (IntegerQ[#] && #>0)&] ||
      !AllTrue[{cleanupSeconds,initSeconds},NumberQ[#] && TrueQ[0<#<Infinity]&],
    Return[Failure["InvalidExecutionResourceSettings",<||>]]];
  Block[{$executionSession=None,$executionActiveWorkers={}},
    outcome=WithCleanup[CheckAbort[Catch[
      saved=SystemOptions["ParallelOptions"];
      If[controllerThreads=!=Automatic,
        SetSystemOptions["ParallelOptions"->{"MKLThreadNumber"->controllerThreads,
          "ParallelThreadNumber"->controllerThreads}];
        If[!AllTrue[{"MKLThreadNumber","ParallelThreadNumber"},
            (# /.("ParallelOptions"/.SystemOptions["ParallelOptions"]))===controllerThreads&],
          fail[Failure["ControllerThreadControlUnavailable",<||>]]]];
      If[workers>1,
        existing=Kernels[];
        SetSystemOptions["ParallelOptions"->{"RelaunchFailedKernels"->False,"RecoveryMode"->"Abandon"}];
        launchAttempted=True;
        launched=TimeConstrained[Check[LaunchKernels[workers,ProgressReporting->False],$Failed],initSeconds,$Failed];
        AbortProtect[owned=Complement[Kernels[],existing];launchComplete=True];
        If[launched===$Failed || Length[owned]=!=workers,
          fail[Failure["ParallelWorkerLaunchIncomplete",<|"RequestedWorkers"->workers,"OwnedWorkerCount"->Length[owned]|>]]];
        initialized=executionWorkerExchange[owned,
          Function[k,executionInitializeWorker[k,workerThreads]],"Initialized",initSeconds];
        If[FailureQ[initialized],fail[initialized]]];
      $executionSession=<|"ParallelWorkers"->workers,"Kernels"->owned,"Failed"->False,
        "WorkerThreads"->workerThreads,"Initializations"->{$executionWorkerInitialization},
        "CleanupTimeSeconds"->cleanupSeconds,"InitializationTimeSeconds"->initSeconds|>;
      body,tag],Failure["ExecutionSessionAborted",<||>]],
      If[launchAttempted && !launchComplete,owned=Union[owned,Complement[Kernels[],existing]]];
      cleanup=executionCleanupWorkers[owned,$executionActiveWorkers,cleanupSeconds];
      If[saved=!=None,restored=Check[SetSystemOptions[saved];SystemOptions["ParallelOptions"]===saved,False]]];
    If[FailureQ[cleanup] || !TrueQ[restored],Failure["ExecutionSessionCleanupFailed",<|
      "Result"->outcome,"Cleanup"->cleanup,"ThreadSettingsRestored"->restored|>],outcome]
  ]
];
WithExecutionSession[_,_] := Failure["ExecutionResourceSettingsRequired",<||>];
