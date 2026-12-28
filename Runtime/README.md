# Running EFTrix scripts

Invoke `eftrix-kernel` from the working directory of your calculation. Add
EFTrix's `Runtime` directory to `PATH` to call the launcher by name. Relative
paths in the script resolve from the working directory.

```sh
eftrix-kernel -script scripts/calculate.wl
```

## Diagnostic runs

```sh
eftrix-diag run calculation --memory 2G --time 5min [--cpus 8-15] scripts/calculate.wl
eftrix-diag status calculation
eftrix-diag wait calculation 10
eftrix-diag stop calculation
```

The task runs in the directory where you invoke `run`. Its output goes to
`build/eftrix-diag/calculation` in that directory. Pass `--directory DIR`
before the script to place the output in a new directory of your choice.
The script can read its absolute output path from
`Environment["EFTRIX_DIAGNOSTIC_DIRECTORY"]`. The directory contains
`run.log`, item events under `log/`, `status`, and `command`.

Diagnostic runs use the systemd user manager. Task names are unique within the user's registry under
`${XDG_STATE_HOME:-$HOME/.local/state}/eftrix-diag`. Run `status`, `wait`,
or `stop` with the same name from any working directory. A name becomes
available again after its task has finished and its output directory has
been removed.

## Parallel kernels

```wl
kernels = LaunchEFTrixKernels[2];
ParallelEvaluate[EFTrix`MPLFWeight[{EFTrix`MPLFZetaLetter[3]}], kernels]
CloseKernels[kernels];
```

`LaunchEFTrixKernels[n]` ensures at least `n` active kernels and loads
EFTrix on the active pool. It returns kernel objects for use with Wolfram
parallel functions, or a `Failure` if initialization fails.

## Stage runner

```wl
Needs["EFTrix`StageRunner`"];

result = RunCalculationStages[
  makeProblem[makeRequest[order]],
  FileNameJoin[{"build", "stages", "Order" <> ToString[order]}],
  EFTrixRuntime`$Configuration["Executables"],
  2
];
```

`RunCalculationStages` creates the supplied directory and writes the
calculation's stage records and reports up to the declared goal. The
`"OrderedExpansion"` goal writes `06-outer.wxf` and its report.

To expose the same workflow as a command-line script, supply the problem
and request constructors, a function of the loop order returning the stage
directory, and a numerical-point function taking the assembly record.

```wl
RunCalculationScript[makeProblem, makeRequest, $InputFileName,
  Function[order, FileNameJoin[{"build", "stages", "Order" <> ToString[order]}]],
  numericalPoint];
```

The script accepts `[order] [workers] [stageDirectory]`, or one of these commands.

| Command | Arguments |
| --- | --- |
| `--graphs` | `[order] [stageDirectory]` |
| `--assembly` | `graphs.wxf [workers] [stageDirectory]` |
| `--resume` | `stageDirectory [workers]` |
| `--numerical` | `stageDirectory [workers]` |
| `--compare` | `stageDirectory` |

## Analytic tools

`MPLFPrepare` rewrites constants into a form suitable for inspecting their
G-words. A numerical callback for `MPLFDecomposition` receives a list of
words and a precision, and returns their values in that order.

```wl
words = With[{g = MPLG}, Union[Cases[MPLFPrepare[expr], g[word_List, 1] :> word, {0, Infinity}]]];
backend = PySecDecBackend[<|"PythonExecutable" -> Environment["EFTRIX_PYSECDEC_PYTHON"]|>];
decomposition = MPLFDecomposition[words, Function[{ws, digits}, EvaluateMPLGValues[ws, backend, digits]]];
form = MPLFExpression[expr, decomposition];
standard = MPLFStandard[form] /. MPLFLogPi -> Log[Pi];
```

The f-alphabet form is an association from words to exact coefficients.
Use `MPLFPlus`, `MPLFScale`, and `MPLFProduct` for arithmetic and
`MPLFWeight` for word weights. `MPLFBasis` identifies the Lyndon constants
in standard form. Bind these expression heads with `With` before
inserting them into held patterns such as `HoldPattern`.

`ExpandBareOrderedItems[expr, functions, steps, assumptions, workers]`
schedules an outer integral contribution and returns its expansion tree
and any item failures. The individual tree operations are also available.
`OrderedLimitRegularAtoms` builds the atom table, `OrderedLimitExpansion`
applies the steps, and `OrderedLimitAtomIndices` finds which Taylor
coefficients to integrate with `IntegrateOrderedLimitLeaf` and substitute
with `OrderedLimitAtomValues`. Use `OrderedLimitTreeSum` to add matching
trees and `OrderedLimitLeafMap` to operate on their leaves.

`WithScalarFunctions[functions, body]` supplies an association from
scalar heads to their pure functions for the duration of `body`.
`GroupBareOuterIntegrals[outcomes, backend]` combines one compatible group
of reduction outcomes before outer integration. Use
`"OuterIntegralTransform" -> f` with `CalculateBareMatrixElement` to
transform each reduction outcome after master evaluation, just before
joining its compatible group. The function receives and returns a
reduction outcome, including its integral bindings and analytic context.
