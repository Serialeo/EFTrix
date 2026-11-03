(* Development-only replay of explicitly frozen, independently accepted
   calculations. This file is never loaded by Kernel/EFTrix.wl.
   TargetSeconds measures the selected suite; it never truncates the suite. *)
BeginPackage["EFTrixRegression`"];

ClearAll[WriteRegressionBaseline, RunRegression];
WriteRegressionBaseline::usage = "WriteRegressionBaseline[path, baseline] freezes an explicitly supplied detector baseline without running its inputs or overwriting a file. Baselines contain Detector, Order, Evidence and Cases.";
RunRegression::usage = "RunRegression[paths] loads explicit baseline files and replays their held inputs using the currently loaded implementation. Identical inputs run once, with every reference compared separately. Correctness and the default 60-second performance target are reported separately. Load current EFTrix sources in a fresh Wolfram kernel before calling.";

Begin["`Private`"];
ClearAll[heldQ, finiteNumberQ, nonnegativeQ, validCaseQ, validBaselineQ,
  exactEqual, measurementKeysQ, measurement, numericalEqual, compare, attempt, outcome];

heldQ[value_] := MatchQ[value, HoldComplete[_]];
finiteNumberQ[value_] := NumberQ[value] && FreeQ[value, _DirectedInfinity | Indeterminate];
nonnegativeQ[value_] := finiteNumberQ[value] && TrueQ[Im[value] == 0 && value >= 0];

(* Validation belongs to explicit registration of developer-supplied fixtures.
   Reading our WXF baselines below does not re-validate their payloads. *)
validCaseQ[test_Association] := Module[{mode = Lookup[test, "Comparison", None], tolerance},
  If[!StringQ[Lookup[test, "ID", None]] ||
      !MatchQ[Lookup[test, "Coverage", None], {__String}] ||
      !heldQ[Lookup[test, "Input", None]] || !heldQ[Lookup[test, "Expected", None]] ||
      !MemberQ[{"Same", "Exact", "Numerical"}, mode], Return[False]];
  If[!FreeQ[test["Expected"], _Failure | $Failed | $Aborted | Indeterminate | _DirectedInfinity], Return[False]];
  If[mode === "Exact" && !FreeQ[test["Expected"], _Real], Return[False]];
  If[mode =!= "Numerical", Return[True]];
  tolerance = Lookup[test, "Tolerance", <||>];
  AssociationQ[tolerance] && AllTrue[
    {"AbsoluteTolerance", "RelativeTolerance", "ErrorMultiplier", "AbsoluteErrorLimit", "RelativeErrorLimit"},
    nonnegativeQ[Lookup[tolerance, #, None]] &]
];
validCaseQ[_] := False;

validBaselineQ[baseline_Association] := Module[{cases = Lookup[baseline, "Cases", {}], evidence},
  evidence = Lookup[baseline, "Evidence", <||>];
  StringQ[Lookup[baseline, "Detector", None]] &&
    IntegerQ[Lookup[baseline, "Order", None]] && baseline["Order"] >= 0 &&
    AssociationQ[evidence] && AllTrue[{"Analytic", "Numerical"}, StringQ[Lookup[evidence, #, None]] &] &&
    MatchQ[cases, {__Association}] && AllTrue[cases, validCaseQ] &&
    DuplicateFreeQ[Lookup[cases, "ID"]]
];

WriteRegressionBaseline[path_String, baseline_Association] := Module[{target = ExpandFileName[path], result},
  If[!validBaselineQ[baseline], Return[Failure["InvalidRegressionBaseline", <|"Path" -> target|>]]];
  If[FileExistsQ[target], Return[Failure["RegressionBaselineAlreadyExists", <|"Path" -> target|>]]];
  If[!DirectoryQ[DirectoryName[target]], Return[Failure["RegressionBaselineDirectoryRequired", <|"Path" -> target|>]]];
  (* Expected values and calls remain held, including during import. The
     writer never evaluates a call to manufacture its own expected value. *)
  result = Check[Export[target, baseline, "WXF"], $Failed];
  If[StringQ[result], result, Failure["RegressionBaselineWriteFailed", <|"Path" -> target|>]]
];

exactEqual[a_, b_, assumptions_] := Which[
  !FreeQ[{a, b}, _Real], False,
  SameQ[a, b], True,
  AssociationQ[a] && AssociationQ[b],
    Sort[Keys[a]] === Sort[Keys[b]] && AllTrue[Keys[b], exactEqual[a[#], b[#], assumptions] &],
  ListQ[a] && ListQ[b],
    Length[a] === Length[b] && And @@ MapThread[exactEqual[#1, #2, assumptions] &, {a, b}],
  AssociationQ[a] || AssociationQ[b] || ListQ[a] || ListQ[b], False,
  True, TrueQ[FullSimplify[a == b, Assumptions -> assumptions]]
];

(* A numerical leaf of a backend expansion also carries the scale of its parts,
   which the frozen tolerance policy here does not use. *)
measurementKeysQ[value_Association] := MemberQ[{{"Error", "Value"}, {"Error", "Scale", "Value"}}, Sort[Keys[value]]];
measurement[value_?finiteNumberQ] := <|"Value" -> value, "Error" -> 0|>;
measurement[value_Association] /; measurementKeysQ[value] :=
  If[finiteNumberQ[value["Value"]] && nonnegativeQ[value["Error"]], KeyTake[value, {"Value", "Error"}], None];
measurement[_] := None;

numericalEqual[a_, b_, tolerance_Association] := Module[{actual = measurement[a], reference = measurement[b], allowed},
  If[AssociationQ[actual] && AssociationQ[reference],
    (* A larger integration error cannot indefinitely loosen agreement. Its
       admissible size is part of the frozen, reviewed tolerance policy. *)
    If[!AllTrue[{actual, reference}, TrueQ[#["Error"] <= Max[
        tolerance["AbsoluteErrorLimit"], tolerance["RelativeErrorLimit"] Abs[#["Value"]]]] &], Return[False]];
    allowed = Max[tolerance["AbsoluteTolerance"], tolerance["RelativeTolerance"] Abs[reference["Value"]],
      tolerance["ErrorMultiplier"] Sqrt[actual["Error"]^2 + reference["Error"]^2]];
    Return[TrueQ[Abs[actual["Value"] - reference["Value"]] <= allowed]]];
  If[AnyTrue[{a, b}, AssociationQ[#] && measurementKeysQ[#] &], Return[False]];
  Which[
    AssociationQ[a] && AssociationQ[b],
      Sort[Keys[a]] === Sort[Keys[b]] && AllTrue[Keys[b], numericalEqual[a[#], b[#], tolerance] &],
    ListQ[a] && ListQ[b],
      Length[a] === Length[b] && And @@ MapThread[numericalEqual[#1, #2, tolerance] &, {a, b}],
    True, False]
];

compare[actual_HoldComplete, test_Association] := Switch[test["Comparison"],
  "Same", actual === test["Expected"],
  "Exact", exactEqual[ReleaseHold[actual], ReleaseHold[test["Expected"]], Lookup[test, "Assumptions", True]],
  "Numerical", numericalEqual[ReleaseHold[actual], ReleaseHold[test["Expected"]], test["Tolerance"]
];

SetAttributes[attempt, HoldFirst];
attempt[expression_] := Block[{$MessageList = {}}, CheckAbort[
  Check[expression, Failure["RegressionEvaluationMessages", <|"Messages" -> $MessageList|>]],
  Failure["RegressionEvaluationAborted", <||>]]];

outcome[actual_, test_Association] := Module[{answer, seconds, held},
  held = With[{value = actual}, HoldComplete[value]];
  If[!FreeQ[held, _Failure | $Failed | $Aborted | Indeterminate | _DirectedInfinity],
    Return[<|"Status" -> "Error", "Actual" -> held, "ComparisonSeconds" -> 0|>]];
  {seconds, answer} = AbsoluteTiming[attempt[compare[held, test]]];
  <|"Status" -> Which[FailureQ[answer], "Error", TrueQ[answer], "Passed", True, "Failed"],
    "Actual" -> held, "Comparison" -> answer, "ComparisonSeconds" -> seconds|>
];

Options[RunRegression] = {"TargetSeconds" -> 60};
RunRegression[paths : {___String}, OptionsPattern[]] := Module[
  {started = AbsoluteTime[], target = OptionValue["TargetSeconds"], baselines, entries, groups,
   results = {}, actual, seconds, rows, detectorResults, elapsed, passed, metadata},
  If[!nonnegativeQ[target] || target == 0, Return[Failure["PositiveRegressionTargetRequired", <||>]]];
  If[paths === {}, Return[Failure["NoRegressionBaselines", <||>]]];
  baselines = Map[Function[path, With[{value = Check[Import[path, "WXF"], $Failed]},
    If[value === $Failed, Failure["RegressionBaselineReadFailed", <|"Path" -> path|>], value]]], paths];
  If[AnyTrue[baselines, FailureQ], Return[SelectFirst[baselines, FailureQ]]];
  metadata = MapThread[Append[KeyTake[#1, {"Detector", "Order", "Evidence"}], "File" -> #2] &, {baselines, paths}];
  If[!DuplicateFreeQ[KeyTake[#, {"Detector", "Order"}] & /@ metadata],
    Return[Failure["DuplicateRegressionDetectorOrder", <|"Baselines" -> metadata|>]]];
  entries = Flatten[MapIndexed[Function[{baseline, index}, Map[Function[test,
    <|"Baseline" -> First[index], "Test" -> test|>], baseline["Cases"]]], baselines], 1];
  If[entries === {}, Return[Failure["NoRegressionCases", <||>]]];
  (* Only identical held calls share work. Different numerical points, inputs
     and declared environments remain different calls. Every oracle is kept. *)
  groups = GatherBy[entries, #["Test"]["Input"] &];
  Do[
    {seconds, actual} = AbsoluteTiming[attempt[ReleaseHold[First[group]["Test"]["Input"]]]];
    rows = Map[Function[entry, Join[
      <|"Baseline" -> entry["Baseline"], "ID" -> entry["Test"]["ID"],
        "Coverage" -> entry["Test"]["Coverage"], "Input" -> entry["Test"]["Input"],
        "Expected" -> entry["Test"]["Expected"], "EvaluationSeconds" -> seconds|>,
      outcome[actual, entry["Test"]]]], group];
    results = Join[results, rows],
    {group, groups}];
  detectorResults = MapIndexed[Function[{data, index}, With[
    {selected = Select[results, #["Baseline"] === First[index] &]}, Join[data, <|
      "Passed" -> (selected =!= {} && AllTrue[selected, #["Status"] === "Passed" &]),
      "Cases" -> Length[selected], "Failures" -> Count[Lookup[selected, "Status"], Except["Passed"]],
      "Coverage" -> DeleteDuplicates[Flatten[Lookup[selected, "Coverage"]]]|>]]], metadata];
  elapsed = AbsoluteTime[] - started;
  passed = AllTrue[detectorResults, TrueQ[#["Passed"]] &];
  <|"Passed" -> passed, "Cases" -> Length[entries], "Computations" -> Length[groups],
    "Seconds" -> elapsed, "TargetSeconds" -> target, "WithinTarget" -> TrueQ[elapsed <= target],
    "Detectors" -> detectorResults, "Results" -> results|>
];

End[];
EndPackage[];
