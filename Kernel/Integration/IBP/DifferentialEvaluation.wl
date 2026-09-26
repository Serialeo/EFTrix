(* Construct and solve a system on the timelike chart from the integral
   definition for a whole basis. This local mathematical routine does not
   construct a completed master or claim global distributional continuation. *)
ClearAll[ibpSolveAutomaticDifferentialSystem];

ibpSolveAutomaticDifferentialSystem[problem_IBPReductionProblemIR, masters_List,
    requirements_Association, execution_Association] := Module[
  {anchors, anchor, variable, data, interior, inputs, system, basis, values, conditions, functions,
   equations, boundaries, solution, result},
  If[masters === {} || ! ContainsAll[Keys[execution], {"IBPBackend", "AnalyticBackend"}] ||
      ! KeyExistsQ[problem[[2]], "CutEnergyMomenta"], Return[None]];
  anchors = ibpConstantBoundaryRules[problem, masters];
  If[anchors === {}, Return[None]];
  (* Anchors solve an algebraic degeneration of the original integrand, not
     substitution into a singular DE matrix. The first is a coordinate
     choice; it is not a list of alternative hand-written solvers. *)
  anchor = First[anchors]; variable = First[anchor];
  data = ibpPositiveCutCoordinates[problem, #, {anchor}] & /@ masters;
  If[MemberQ[data, None], Return[None]];
  system = ibpFamilyDifferentialSystem[problem, masters, {variable}, execution["IBPBackend"]];
  If[FailureQ[system], Return[system]];
  basis = system["Masters"];
  If[basis =!= masters, data = ibpPositiveCutCoordinates[problem, #, {anchor}] & /@ basis];
  If[MemberQ[data, None], Return[None]];
  interior = ibpPositiveCutCoordinates[problem, #] & /@ basis;
  If[MemberQ[interior, None], Return[None]];
  data = Map[Function[coordinates, Append[coordinates, "Conditions" ->
    (coordinates["Conditions"] && And @@ Select[requirements["KinematicConditions"],
      FreeQ[#, variable] &])]], data];
  inputs = Map[Function[coordinates, With[{cone = ibpPositiveCutRieszData[coordinates]},
    If[cone === None, Append[KeyDrop[coordinates, "Support"], "Operation" -> "CutIntegral"],
      KeyDrop[cone, "Support"]]]], data];
  values = Map[wolframAnalyticRun[#, execution["AnalyticBackend"]] &, inputs];
  result = SelectFirst[values, FailureQ, None];
  If[FailureQ[result], Return[result]];
  If[MemberQ[values, None], Return[None]];
  conditions = And @@ Join[Lookup[problem[[2]], "BranchConditions", {}],
    requirements["KinematicConditions"], Lookup[interior, "Conditions"],
    Lookup[data, "Conditions"]];
  Do[If[Head[values[[i]]] === ConditionalExpression,
    conditions = conditions && values[[i, 2]]; values[[i]] = values[[i, 1]]],
    {i, Length[values]}];
  functions = Table[Unique["EFTrix`Private`masterFunction$"], Length[basis]];
  equations = Thread[(Derivative[1][#][variable] & /@ functions) ==
    system["Matrices"][variable].(#[variable] & /@ functions)];
  boundaries = MapThread[Inactive[Limit][#1[variable], anchor, Direction -> "FromAbove"] == #2 &,
    {functions, values}];
  solution = wolframAnalyticRun[<|"Operation" -> "DifferentialEquations",
    "EFTrixSource" -> FileNameJoin[{$EFTrixKernelDirectory, "EFTrix.wl"}],
    "Equations" -> equations, "Functions" -> functions, "Variables" -> {variable},
    "Boundaries" -> boundaries, "Conditions" -> conditions|>, execution["AnalyticBackend"]];
  If[solution === None || FailureQ[solution], Return[solution]];
  (* This is a local mathematical solution, not a completed family integral.
     The full distribution still needs continuation from the original cut
     definition, including threshold-supported terms. *)
  <|"Values" -> solution, "Conditions" -> conditions,
    "Support" -> Lookup[data, "Support"]|>
];
