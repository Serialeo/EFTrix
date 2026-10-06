(* An owned analytic process. Packages parameterize ordinary integrals and
   transform special functions. Master integration follows the explicit
   parameter/Euler -> Mellin-Barnes closed-form contract. *)
ClearAll[wolframAnalyticBackendValidation,wolframAnalyticRun,wolframAnalyticBatch,wolframAnalyticLogDirectory];
$wolframAnalyticRunner = FileNameJoin[{DirectoryName[$InputFileName],
  "..", "AnalyticMasters", "common", "Runner.wl"}];

wolframAnalyticBackendValidation[
    backend : WolframAnalyticBackend[version_String, data_Association]] := Module[
  {required = {"WolframKernel", "JobDirectory"}, packages, limit,logDirectory},
  packages = Lookup[data, "Packages", <||>];
  limit = Lookup[data, "TimeConstraint", Infinity];
  logDirectory=Lookup[data,"LogDirectory",None];
  If[StringTrim[version] === "" || ! ContainsAll[Keys[data], required] ||
      Complement[Keys[data], Join[required, {"Packages", "TimeConstraint", "LogDirectory"}]] =!= {} ||
      ! AllTrue[Lookup[data, required], StringQ] ||
      ! FileExistsQ[data["WolframKernel"]] || ! DirectoryQ[data["JobDirectory"]] ||
      ! AssociationQ[packages] || Complement[Keys[packages],
        {"FeynCalc", "HYPERDIRE", "SpecialFunctions", "FeynGKZ", "MBConicHulls"}] =!= {} ||
      ! AllTrue[Values[packages], StringQ] ||
      ! (limit === Infinity || (NumberQ[limit] && TrueQ[limit > 0])) ||
      !(logDirectory===None || (StringQ[logDirectory] && DirectoryQ[logDirectory])),
    Return[Failure["InvalidWolframAnalyticBackend", <||>]]];
  If[! AllTrue[Values[packages], FileExistsQ],
    Return[Failure["AnalyticPackageUnavailable", <|
      "Packages" -> Select[packages, ! FileExistsQ[#] &]|>]]];
  backend
];
wolframAnalyticBackendValidation[_] := Failure["InvalidWolframAnalyticBackend", <||>];
wolframAnalyticLogDirectory[backend_WolframAnalyticBackend] := Lookup[backend[[2]],"LogDirectory",None];
wolframAnalyticLogDirectory[_] := None;

(* A finite batch has one owner, process and deadline. Common mathematical
   fields are transmitted once; item order and independent conditions are
   unchanged. This is local execution input, not a stored stage or a cache. *)
wolframAnalyticBatch[inputs_List,backend_WolframAnalyticBackend] := Module[{keys,common},
  If[!AllTrue[inputs,AssociationQ],Return[Failure["AnalyticBatchInputsRequired",<||>]]];
  If[inputs==={},Return[{}]];
  keys=Select[Intersection@@(Keys/@inputs),Function[key,SameQ@@Lookup[inputs,key]]];
  common=KeyTake[First[inputs],keys];
  wolframAnalyticRun[<|"Operation"->"Batch","CommonInput"->common,
    "Inputs"->(KeyDrop[#,keys]&/@inputs)|>,backend]
];

wolframAnalyticRun[input_Association, backend_WolframAnalyticBackend] := Module[
  {checked, data},
  checked = wolframAnalyticBackendValidation[backend];
  If[FailureQ[checked], Return[checked]];
  data = backend[[2]];
  executionWithOwnedWorkspace[data["JobDirectory"], "analytic",
    Function[{directory, write, run}, Module[{request, process, path, result},
      request = Join[input, <|"Version" -> backend[[1]],
        "Packages" -> Lookup[data, "Packages", <||>],
        "LogDirectory"->Lookup[data,"LogDirectory",None],
        "LogContext"->Join[$executionLogContext,Lookup[input,"LogContext",<||>]],
        "CallerPID"->$ProcessID,"CallerSpan"->$executionLogParent|>];
      If[Quiet@Check[Export[FileNameJoin[{directory, "request.wxf"}], request, "WXF"],
          $Failed] === $Failed,
        Return[Failure["AnalyticRequestWriteFailed", <||>], Module]];
      process = Block[{$executionLogDirectory=Lookup[data,"LogDirectory",None]},
        executionLogSpan["AnalyticProcess",<|"RequestDirectory"->directory,
            "RequestOperation"->input["Operation"]|>,
          executionCaptureProcess[run,
            {data["WolframKernel"], "-noinit", "-script", $wolframAnalyticRunner},
            Lookup[data, "TimeConstraint", Infinity]]]];
      If[FailureQ[process], Return[Failure["AnalyticBackendFailed",
        <|"Operation" -> input["Operation"], "Cause" -> process|>], Module]];
      path = FileNameJoin[{directory, "result.wxf"}];
      result = If[FileExistsQ[path], Quiet@Check[Import[path, "WXF"], $Failed], $Failed];
      If[process["ExitCode"] =!= 0,
        Return[Failure["AnalyticProcessFailed", <|"ExitCode" -> process["ExitCode"],
          "Cause" -> result, "StandardError" -> process["StandardError"],
          "StandardOutput" -> process["StandardOutput"]|>], Module]];
      If[result===$Failed,Failure["AnalyticResultUnavailable",<||>],result]
    ]]]
];
