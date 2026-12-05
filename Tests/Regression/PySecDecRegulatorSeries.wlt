Begin["EFTrix`Private`"];

(* Integrating epsilon^2 x^(u + epsilon - 1) gives epsilon^2/(u + epsilon).
   Its u^0 coefficient starts at epsilon^1 and its u^1 coefficient at epsilon^0. *)
VerificationTest[
 Module[{backend, run, result, coefficients},
  backend = psdBackend[<|"PythonExecutable" -> Environment["EFTRIX_PYSECDEC_PYTHON"],
    "Workers" -> 1|>];
  If[FailureQ[backend], Return[backend]];
  run = <|"orders" -> {1, 0}, "integrals" -> {<|"variables" -> {"x1"},
    "polynomials" -> {{"x1", "u + r3 - 1"}}, "numerator" -> "1",
    "prefactor" -> "r3**2", "contour" -> Null|>}|>;
  result = psdExecute[psdRunScript[], <|"regulators" -> {"u", "r3"},
    "workers" -> 1, "epsrel" -> 10.^-4, "runs" -> {run}|>,
    "run.json", "result.json", backend];
  If[FailureQ[result], Return[result]];
  coefficients = Association[#[[1]] -> #[[2, 1]] & /@ First[result["runs"]]["values"]];
  Lookup[coefficients, Key[{1, 0}], 0]],
 -1., SameTest -> (Abs[#1 - #2] < 10^-8 &),
 TestID -> "later-regulator-cutoff-preserves-other-Laurent-branches"]

End[];
