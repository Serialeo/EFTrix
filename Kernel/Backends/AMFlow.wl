(* Independent numerical evaluation of one polynomial-family integral.
   Only the family definition and an explicit numerical point cross this
   boundary. No EFTrix reduction, differential equation or boundary value is
   supplied to AMFlow. This backend is not a production reduction module. *)
ClearAll[amflowExactNumberQ, amflowBackend, amflowInput, amflowVirtualInput,
  amflowCutGeometry, amflowCutInput, amflowEllipsoidInput, amflowParabolaInput,
  amflowFullSupportQ, amflowEmptyDomainQ, amflowConstantInput, amflowScript, amflowExecute,
  EvaluateAMFlowIntegral];

amflowExactNumberQ[x_] := MatchQ[x, _Integer | _Rational] ||
  (Head[x] === Complex && MatchQ[Re[x], _Integer | _Rational] &&
    MatchQ[Im[x], _Integer | _Rational]);

amflowBackend[settings_Association] := Module[{data, files},
  data = Join[<|"KernelExecutable" -> First[$CommandLine],
    "KernelArguments" -> If[Lookup[settings, "KernelExecutable", First[$CommandLine]] === First[$CommandLine],
      Flatten[Cases[Partition[$CommandLine, 2, 1], {"-pwfile", _String}], 1], {}],
    "JobDirectory" -> $TemporaryDirectory, "WorkingPrecision" -> 80,
    "ExpansionOrder" -> 100, "ExtraExpansionOrder" -> 30,
    "TimeConstraint" -> 300|>, settings];
  If[!KeyExistsQ[data, "PackageFile"] ||
      Complement[Keys[data], {"PackageFile", "KernelExecutable", "KernelArguments", "JobDirectory",
        "WorkingPrecision", "ExpansionOrder", "ExtraExpansionOrder", "TimeConstraint"}] =!= {} ||
      !AllTrue[Lookup[data, {"PackageFile", "KernelExecutable", "JobDirectory"}],
        StringQ[#] && StringLength[#] > 0 &] ||
      !VectorQ[data["KernelArguments"], StringQ] ||
      !AllTrue[Lookup[data, {"WorkingPrecision", "ExpansionOrder", "ExtraExpansionOrder"}],
        IntegerQ[#] && # > 0 &] ||
      !(data["TimeConstraint"] === Infinity ||
        (NumberQ[data["TimeConstraint"]] && TrueQ[data["TimeConstraint"] > 0])),
    Return[Failure["InvalidAMFlowBackend", <|"Settings" -> settings|>]]];
  data = Join[data, Map[ExpandFileName,
    KeyTake[data, {"PackageFile", "KernelExecutable", "JobDirectory"}]]];
  files = Lookup[data, {"PackageFile", "KernelExecutable"}];
  If[!AllTrue[files, FileExistsQ] || !DirectoryQ[data["JobDirectory"]],
    Return[Failure["AMFlowBackendFilesUnavailable", <|"Files" -> files,
      "JobDirectory" -> data["JobDirectory"]|>]]];
  data
];

(* The point is external input, not the IBP problem's optional seed values. *)
amflowInput[problem_, integral_, point_List] := Module[
  {data = problem["Specification"], parameters, dimension, powers, loops,
   propagators, replacements, conservation, conditions, numeric},
  parameters = data["Parameters"];
  If[!AllTrue[point, MatchQ[#, Rule[_Symbol, _?amflowExactNumberQ]] &] ||
      !DuplicateFreeQ[First /@ point] || !ContainsAll[parameters, First /@ point],
    Return[Failure["InvalidAMFlowPoint", <|"Point" -> point|>]]];
  If[integral[[1, "Family"]] =!= data["Family"],
    Return[Failure["AMFlowIntegralFamilyMismatch", <|"Integral" -> integral|>]]];
  dimension = data["Dimension"] /. point;
  If[!MatchQ[dimension, _Integer | _Rational],
    Return[Failure["AMFlowDimensionValueRequired", <|"Dimension" -> dimension|>]]];
  conditions = Block[{$Assumptions = True}, Simplify[And @@ data["BranchConditions"] /. point]];
  If[!TrueQ[conditions],
    Return[Failure["AMFlowPointOutsideDeclaredDomain", <|"Condition" -> conditions|>]]];
  powers = ibpIntegralEffectivePowers[integral, data] /. point;
  loops = data["LoopMomenta"];
  If[loops === {} || !VectorQ[powers, IntegerQ],
    Return[None]];
  propagators = Expand[data["Propagators"] /. point];
  replacements = data["ScalarProducts"] /. point;
  conservation = data["MomentumConservation"] /. point;
  If[!FreeQ[{propagators, replacements, conservation,
        Lookup[data, "CutEnergyMomenta", {}] /. point,
        Lookup[data, "FutureDirections", {}] /. point},
      Alternatives @@ Complement[parameters, First /@ point]],
    Return[Failure["AMFlowKinematicPointIncomplete", <|"Point" -> point|>]]];
  numeric = Join[data, <|"Dimension" -> dimension, "Propagators" -> propagators,
    "ScalarProducts" -> replacements, "MomentumConservation" -> conservation,
    "CutEnergyMomenta" -> (Lookup[data, "CutEnergyMomenta", {}] /. point),
    "FutureDirections" -> (Lookup[data, "FutureDirections", {}] /. point)|>];
  If[MemberQ[data["Cut"], 1], amflowCutInput[numeric, powers],
    amflowVirtualInput[numeric, powers]]
];

(* Quadratic lines fix the loop contours. Reorienting a linear denominator
   also reorients its i0 and contributes its integer-power sign. *)
amflowVirtualInput[data_Association, powers_List] := Module[
  {loops = data["LoopMomenta"], external = data["ExternalMomenta"],
   propagators = data["Propagators"], replacements = data["ScalarProducts"],
   conservation = data["MomentumConservation"], dimension = data["Dimension"],
   active, signs, involved, prescription, degree, quadratic, linear = {}, factor = 1, sign},
  active = Select[Range[Length[powers]], powers[[#]] > 0 &];
  signs = ConstantArray[0, Length[loops]];
  Do[
    prescription = data["Prescription"][[i]];
    If[!MemberQ[{-1, 1}, prescription], Return[None, Module]];
    degree = ibpKiraLoopDegree[propagators[[i]], loops];
    If[degree === 1, AppendTo[linear, i]; Continue[]];
    quadratic = ibpQuadraticPropagatorData[
      propagators[[i]], Join[loops, external], replacements, data["Parameters"]];
    If[degree =!= 2 || quadratic === None ||
        !amflowExactNumberQ[quadratic["MassSquared"]], Return[None, Module]];
    involved = Select[Range[Length[loops]],
      !FreeQ[Expand[propagators[[i]] /. conservation], loops[[#]]] &];
    If[involved === {} || AnyTrue[signs[[involved]], # =!= 0 && # =!= prescription &],
      Return[None, Module]];
    signs[[involved]] = ConstantArray[prescription, Length[involved]],
    {i, active}];
  Do[
    involved = Select[Range[Length[loops]],
      !FreeQ[Expand[propagators[[i]] /. conservation], loops[[#]]] &];
    sign = DeleteDuplicates@DeleteCases[signs[[involved]], 0];
    If[involved === {} || Length[sign] > 1, Return[None, Module]];
    sign = If[sign === {}, data["Prescription"][[i]], First[sign]];
    signs[[involved]] = ConstantArray[sign, Length[involved]];
    prescription = sign data["Prescription"][[i]];
    propagators[[i]] *= prescription; factor *= prescription^powers[[i]],
    {i, linear}];
  signs = signs /. 0 -> 1;
  <|"LoopMomenta" -> loops, "ExternalMomenta" -> external,
    "Propagators" -> propagators, "ScalarProducts" -> replacements,
    "MomentumConservation" -> conservation, "Prescription" -> signs,
    "Cut" -> ConstantArray[0, Length[powers]],
    "Powers" -> powers, "Dimension" -> dimension, "Transformation" -> "VirtualLoops",
    "Normalization" -> factor * (Times @@ (I # Pi^(dimension/2) & /@ signs))|>
];

(* Independent scalar-product coordinates, constructed directly from the
   family polynomials. No production Baikov chart or boundary is consumed.
   Real transverse vectors have positive signed Gram minors. The ordinary
   delta constraints eliminate affine scalar products with an absolute
   determinant; only CutEnergyMomenta introduce positive-energy support. *)
amflowCutGeometry[data_Association, powers_List] := Module[
  {cut, loops, external, pairs, variables, products, scalar, lines, matrix,
   rows, free = {}, z, solution, gram, gram0, minors, energies,
   reference, thetas, e, l, dimension = data["Dimension"], vectors},
  cut = Flatten@Position[data["Cut"], 1];
  If[AnyTrue[powers[[cut]], # =!= 1 &], Return[None]];
  loops = Select[data["LoopMomenta"], !FreeQ[data["Propagators"][[cut]], #] &];
  external = data["ExternalMomenta"]; vectors = Join[external, loops];
  {e, l} = {Length[external], Length[loops]};
  If[e === 0 || l === 0, Return[None]];
  pairs = Flatten[Table[Sort@{loops[[i]], v}, {i, l},
    {v, Join[loops[[i ;;]], external]}], 1];
  variables = Table[Unique["amflowScalar$"], Length[pairs]];
  products = Thread[(Times @@@ pairs) -> variables];
  scalar[x_] := Expand[Expand[x /. data["MomentumConservation"]] /.
    data["ScalarProducts"]] /. products;
  lines = scalar /@ data["Propagators"][[cut]];
  If[!FreeQ[lines, Alternatives @@ data["LoopMomenta"]] ||
      !AllTrue[lines, PolynomialQ[#, variables] &&
        Max[Total /@ (First /@ CoefficientRules[#, variables])] <= 1 &],
    Return[None]];
  matrix = Coefficient[#, variables] & /@ lines;
  If[MatrixRank[matrix] =!= Length[cut], Return[None]];
  rows = matrix;
  Do[If[MatrixRank[Append[rows, UnitVector[Length[variables], j]]] > Length[rows],
    AppendTo[rows, UnitVector[Length[variables], j]]; AppendTo[free, j]],
    {j, Length[variables]}];
  z = variables[[free]];
  solution = Thread[variables -> LinearSolve[rows,
    Join[-(lines /. Thread[variables -> 0]), z]]];
  gram = Table[scalar[a b], {a, vectors}, {b, vectors}];
  gram0 = gram[[;; e, ;; e]];
  If[!MatrixQ[gram0, MatchQ[#, _Integer | _Rational] &] ||
      Count[Sign[Eigenvalues[gram0]], 1] =!= 1 ||
      Count[Sign[Eigenvalues[gram0]], -1] =!= e - 1, Return[None]];
  minors = Table[Factor[(-1)^(e + i - 1) Det[gram[[;; e + i, ;; e + i]]] /. solution], {i, l}];
  energies = DeleteCases[data["CutEnergyMomenta"], 0];
  reference = Expand[Total[data["FutureDirections"]]];
  If[energies =!= {} && (reference === 0 || !FreeQ[reference, Alternatives @@ loops]),
    Return[None]];
  thetas = Factor[scalar[# reference] /. solution] & /@ energies;
  <|"Variables" -> z, "Gram" -> Last[minors], "Support" -> Join[Most[minors], thetas],
    "Exponent" -> (dimension - e - l - 1)/2,
    "MeasurePrefactor" -> Product[Pi^((dimension - e - i + 1)/2), {i, l}] *
      Abs[Det[gram0]]^((e + 1 - dimension)/2)/Abs[Det[rows]],
    "GammaArguments" -> Table[(dimension - e - i + 1)/2, {i, l}],
    "CutLoops" -> loops, "VirtualLoops" -> Complement[data["LoopMomenta"], loops],
    "ScalarRules" -> Thread[(Times @@@ pairs) -> (variables /. solution)],
    "Lines" -> (scalar /@ Pick[data["Propagators"], data["Cut"], 0] /. solution),
    "Powers" -> Pick[powers, data["Cut"], 0],
    "Prescription" -> Pick[data["Prescription"], data["Cut"], 0]|>
];

amflowFullSupportQ[geometry_Association, condition_] := With[
  {z = geometry["Variables"], support = And @@ (# > 0 & /@ geometry["Support"])},
  TrueQ[Resolve[ForAll[z, Implies[condition, support]], Reals]]];

amflowEmptyDomainQ[variables_List, condition_] := With[{z = variables},
  TrueQ[Resolve[!Exists[z, condition], Reals]]];

amflowConstantInput[value_, dimension_] := <|"ConstantValue" -> value,
  "Dimension" -> dimension, "Transformation" -> "DeltaElimination"|>;

amflowCutInput[data_Association, powers_List] := Module[
  {g, z, dimension = data["Dimension"], fixed, remaining, input, result, conditions},
  g = amflowCutGeometry[data, powers]; If[g === None, Return[None]];
  z = g["Variables"];
  conditions = And @@ (# > 0 & /@ Join[{g["Gram"]}, g["Support"]]);
  If[amflowEmptyDomainQ[z, And @@ (# >= 0 & /@ Join[{g["Gram"]}, g["Support"]])],
    Return[amflowConstantInput[0, dimension]]];
  (* A collapsed domain can carry a threshold singularity. It is not an
     empty phase space and is not assigned zero. *)
  If[amflowEmptyDomainQ[z, conditions], Return[None]];
  If[z === {},
    If[!TrueQ[conditions], Return[None]];
    fixed = g["MeasurePrefactor"]/(Times @@ (Gamma /@ g["GammaArguments"])) *
      g["Gram"]^g["Exponent"];
    remaining = Pick[data["Propagators"], data["Cut"], 0];
    If[g["VirtualLoops"] === {},
      Return[amflowConstantInput[fixed * (Times @@ (g["Lines"]^-g["Powers"])), dimension]]];
    input = Join[data, <|"LoopMomenta" -> g["VirtualLoops"],
      "ExternalMomenta" -> Join[data["ExternalMomenta"], g["CutLoops"]],
      "Propagators" -> remaining, "Prescription" -> g["Prescription"],
      "ScalarProducts" -> Join[data["ScalarProducts"], g["ScalarRules"]]|>];
    result = amflowVirtualInput[input, g["Powers"]];
    If[result === None, Return[None]];
    Return[Join[result, <|"Normalization" -> fixed result["Normalization"],
      "Transformation" -> "FixedCutVirtualLoops"|>]]
  ];
  If[g["VirtualLoops"] =!= {}, Return[None]];
  If[!AllTrue[g["Lines"], PolynomialQ[#, z] &&
      Max[Total /@ (First /@ CoefficientRules[#, z])] <= 1 &], Return[None]];
  result = amflowEllipsoidInput[g];
  If[result =!= None, Return[result]];
  amflowParabolaInput[g]
];

(* A quadratic ellipsoid is the projection of a massless two-particle
   angular measure in d = 2 alpha + n + 3 dimensions. P^2=4 fixes |k|=1.
   z_i=c_i-r_i.k and r_i.r_j=-gamma (K^-1)_ij avoid algebraic momenta.
   Linear denominators may be completed by k^2, which vanishes on the cut. *)
amflowEllipsoidInput[g_Association] := Module[
  {z = g["Variables"], n, kform, center, gamma, covariance, alpha = g["Exponent"],
   dimension, loop = Unique["amflowLoop$"], total = Unique["amflowTotal$"],
   legs, lines, propagators, rules, condition, normalization},
  n = Length[z];
  If[!PolynomialQ[g["Gram"], z] || Max[Total /@ (First /@ CoefficientRules[g["Gram"], z])] > 2,
    Return[None]];
  kform = -Table[D[g["Gram"], z[[i]], z[[j]]]/2, {i, n}, {j, n}];
  If[!TrueQ[PositiveDefiniteMatrixQ[kform]], Return[None]];
  center = LinearSolve[2 kform, D[g["Gram"], #] & /@ z /. Thread[z -> 0]];
  gamma = Factor[g["Gram"] /. Thread[z -> center]];
  If[!TrueQ[gamma > 0], Return[None]];
  condition = g["Gram"] > 0;
  If[!amflowFullSupportQ[g, condition], Return[None]];
  If[AnyTrue[Select[Range[Length[g["Powers"]]], g["Powers"][[#]] > 0 &],
      !amflowEmptyDomainQ[z, condition && g["Lines"][[#]] == 0] &], Return[None]];
  covariance = gamma Inverse[kform];
  legs = Table[Unique["amflowAxis$"], n];
  dimension = 2 alpha + n + 3;
  lines = Expand[g["Lines"] /. Thread[z -> center - loop legs]];
  propagators = Join[{loop^2, loop^2 - 2 loop total + 4}, loop^2 + lines];
  rules = Join[{total^2 -> 4}, Thread[total legs -> 0],
    Flatten[Table[legs[[i]] legs[[j]] -> -covariance[[i, j]], {i, n}, {j, i, n}]]];
  normalization = g["MeasurePrefactor"]/(Times @@ (Gamma /@ Most[g["GammaArguments"]])) *
    4 (2 Pi)^(dimension - 2) gamma^(alpha + n/2)/
      (Sqrt[Det[kform]] Pi^(alpha + 1));
  <|"LoopMomenta" -> {loop}, "ExternalMomenta" -> Prepend[legs, total],
    "Propagators" -> propagators, "ScalarProducts" -> rules, "MomentumConservation" -> {},
    "Prescription" -> {0}, "Cut" -> Join[{1, 1}, ConstantArray[0, Length[lines]]],
    "Powers" -> Join[{1, 1}, g["Powers"]], "Dimension" -> dimension,
    "Normalization" -> normalization, "Transformation" -> "CutEllipsoid"|>
];

(* A rank-one quadratic parabola in two scalar coordinates is a Euclidean
   radial measure: X=q_E^2, Y=q_E.n_E, d=2 alpha+3. Wick rotation produces
   ordinary massive propagators with integer indices; there is no fitted
   delta-width limit or numerical differentiation. *)
amflowParabolaInput[g_Association] := Module[
  {z = g["Variables"], kform, pivot, basis, xy, xyRules, polynomial, kappa,
   a, b, c, map, jacobian, lines, coeff, signs, condition, geometry, alpha = g["Exponent"],
   dimension, loop = Unique["amflowLoop$"], leg = Unique["amflowAxis$"], x, y,
   input, constant, keep, normalization},
  If[Length[z] =!= 2 || !PolynomialQ[g["Gram"], z] ||
      Max[Total /@ (First /@ CoefficientRules[g["Gram"], z])] > 2, Return[None]];
  kform = -Table[D[g["Gram"], z[[i]], z[[j]]]/2, {i, 2}, {j, 2}];
  If[MatrixRank[kform] =!= 1 || !TrueQ[PositiveSemidefiniteMatrixQ[kform]], Return[None]];
  pivot = SelectFirst[Range[2], TrueQ[kform[[#, #]] > 0] &];
  basis = {First[NullSpace[kform]], kform[[pivot]]/kform[[pivot, pivot]]};
  xy = {Unique["amflowRadius$"], Unique["amflowProjection$"]}; {x, y} = xy;
  xyRules = Thread[z -> Inverse[basis] . xy];
  polynomial = Expand[g["Gram"] /. xyRules];
  kappa = kform[[pivot, pivot]];
  {a, b, c} = {Coefficient[polynomial, x], Coefficient[polynomial, y], polynomial /. Thread[xy -> 0]};
  If[!TrueQ[a != 0], Return[None]];
  map = Thread[z -> (Inverse[basis] . {(kappa x - b y - c)/a, y})];
  jacobian = Abs[kappa/(a Det[basis])];
  condition = x > y^2;
  geometry = <|"Variables" -> xy, "Support" -> (g["Support"] /. map)|>;
  If[!amflowFullSupportQ[geometry, condition], Return[None]];
  lines = Expand[g["Lines"] /. map];
  If[AnyTrue[Select[Range[Length[g["Powers"]]], g["Powers"][[#]] > 0 &],
      !amflowEmptyDomainQ[xy, condition && lines[[#]] == 0] &], Return[None]];
  coeff = Coefficient[#, x] & /@ lines;
  signs = Replace[Sign[coeff], 0 -> 1, {1}];
  dimension = 2 alpha + 3;
  normalization = g["MeasurePrefactor"]/(Times @@ (Gamma /@ Most[g["GammaArguments"]])) *
    jacobian kappa^alpha Sqrt[Pi] *
      (Times @@ ((-signs)^g["Powers"]));
  input = <|"LoopMomenta" -> {loop}, "ExternalMomenta" -> {leg},
    "Propagators" -> Expand[-signs (lines /. {x -> -loop^2, y -> -leg loop})],
    "ScalarProducts" -> {leg^2 -> -1}, "MomentumConservation" -> {},
    "Prescription" -> {1}, "Cut" -> ConstantArray[0, Length[lines]],
    "Powers" -> g["Powers"], "Dimension" -> dimension,
    "Normalization" -> normalization, "Transformation" -> "CutParabola"|>;
  constant = Select[Range[Length[input["Propagators"]]],
    input["Cut"][[#]] === 0 &&
      FreeQ[input["Propagators"][[#]], Alternatives @@ input["LoopMomenta"]] &];
  normalization *= Times @@ (Function[index,
    With[{prop = input["Propagators"][[index]], power = input["Powers"][[index]]},
      If[power === 0, 1, prop^-power]]] /@ constant);
  keep = Complement[Range[Length[input["Propagators"]]], constant];
  input = Join[input, <|"Propagators" -> input["Propagators"][[keep]],
    "Powers" -> input["Powers"][[keep]], "Cut" -> input["Cut"][[keep]],
    "Normalization" -> normalization|>];
  input
];

(* A fresh kernel also isolates AMFlow's Global`eps, Global`eta and Global`j.
   Momentum aliases are made there, so no caller symbol definitions travel
   into the external solver. Input and output WXF are owned by this call. *)
amflowScript[] := StringRiffle[{
  "Begin[\"EFTrixAMFlowRunner`\"]",
  "$HistoryLength = 0;",
  "CheckAbort[",
  "input = Import[\"input.wxf\", \"WXF\"];",
  "If[input === $Failed, Exit[1]];",
  "aliases = Join[Thread[input[\"LoopMomenta\"] -> Table[Symbol[\"Global`afmL\" <> ToString[i]], {i, Length[input[\"LoopMomenta\"]]}]], Thread[input[\"ExternalMomenta\"] -> Table[Symbol[\"Global`afmP\" <> ToString[i]], {i, Length[input[\"ExternalMomenta\"]]}]]];",
  "If[Get[input[\"PackageFile\"]] === $Failed, Exit[1]];",
  "AMFlow`Private`$WolframPath = Sequence @@ Join[{input[\"KernelExecutable\"]}, input[\"KernelArguments\"], {\"-noinit\"}];",
  "AMFlow`SetReductionOptions[\"IBPReducer\" -> \"Kira\"];",
  "AMFlow`SetAMFOptions[\"DESolver\" -> \"MMA\", \"UseCache\" -> False, \"WorkingPre\" -> input[\"WorkingPrecision\"], \"XOrder\" -> input[\"ExpansionOrder\"], \"ExtraXOrder\" -> input[\"ExtraExpansionOrder\"]];",
  "AMFlow`AMFlowInfo[\"Family\"] = Global`afmFamily;",
  "AMFlow`AMFlowInfo[\"Loop\"] = input[\"LoopMomenta\"] /. aliases;",
  "AMFlow`AMFlowInfo[\"Leg\"] = input[\"ExternalMomenta\"] /. aliases;",
  "AMFlow`AMFlowInfo[\"Conservation\"] = input[\"MomentumConservation\"] /. aliases;",
  "AMFlow`AMFlowInfo[\"Replacement\"] = input[\"ScalarProducts\"] /. aliases;",
  "AMFlow`AMFlowInfo[\"Propagator\"] = input[\"Propagators\"] /. aliases;",
  "AMFlow`AMFlowInfo[\"Numeric\"] = {};",
  "AMFlow`AMFlowInfo[\"Prescription\"] = input[\"Prescription\"];",
  "AMFlow`AMFlowInfo[\"Cut\"] = input[\"Cut\"];",
  "AMFlow`AMFlowInfo[\"NThread\"] = 1;",
  "target = Apply[Global`j, Prepend[input[\"Powers\"], Global`afmFamily]];",
  "solution = AMFlow`BlackBoxAMFlow[{target}, {(4 - input[\"Dimension\"])/2}, FileNameJoin[{Directory[], \"flow\"}]];",
  "result = <|\"AMFlowValue\" -> First[target /. solution], \"AMFlowVersion\" -> First[AMFlow`Private`$PackageInfo]|>;",
  "If[Export[\"result.wxf\", result, \"WXF\"] === $Failed, Exit[1]],",
  "Exit[2]];",
  "Exit[0];"
}, "\n"];

amflowExecute[input_Association, backend_Association] :=
  executionWithOwnedWorkspace[backend["JobDirectory"], "amflow",
    Function[{directory, write, run}, Module[{file, process, result},
      file = FileNameJoin[{directory, "input.wxf"}];
      If[Quiet@Check[Export[file, Join[input,
          KeyTake[backend, {"PackageFile", "KernelExecutable", "KernelArguments", "WorkingPrecision", "ExpansionOrder",
            "ExtraExpansionOrder"}]], "WXF"], $Failed] === $Failed,
        Return[Failure["AMFlowInputWriteFailed", <||>], Module]];
      write["run.wl", amflowScript[]];
      process = executionCaptureProcess[run,
        Join[{backend["KernelExecutable"]}, backend["KernelArguments"],
          {"-noinit", "-noprompt", "-script", "run.wl"}],
        backend["TimeConstraint"]];
      If[FailureQ[process], Return[process, Module]];
      If[process["ExitCode"] =!= 0,
        Return[Failure["AMFlowProcessFailed", <|"ProcessResult" -> process|>], Module]];
      result = Quiet@Check[Import[FileNameJoin[{directory, "result.wxf"}], "WXF"], $Failed];
      If[result === $Failed, Failure["AMFlowOutputReadFailed", <|"ProcessResult" -> process|>], result]
    ]]];

EvaluateAMFlowIntegral[problem_?(RecordQ["IBPProblem"]),
    integral:Inactive[Integrate][_?(RecordQ["FamilyIntegral"])],
    point_List, settings_Association] := Module[{input, backend, result},
  input = amflowInput[problem, integral, point];
  If[input === None || FailureQ[input], Return[input]];
  If[KeyExistsQ[input, "ConstantValue"], Return[<|"Integral" -> integral, "Point" -> point,
    "Dimension" -> (problem["Specification"]["Dimension"] /. point),
    "Value" -> input["ConstantValue"], "Transformation" -> input["Transformation"]|>]];
  backend = amflowBackend[settings];
  If[FailureQ[backend], Return[backend]];
  result = amflowExecute[input, backend];
  If[FailureQ[result], Return[Failure["AMFlowEvaluationFailed", <|
    "Problem" -> problem, "Integral" -> integral, "Point" -> point, "Cause" -> result|>]]];
  Join[<|"Integral" -> integral, "Point" -> point,
    "Dimension" -> (problem["Specification"]["Dimension"] /. point),
    "AMFlowDimension" -> input["Dimension"], "Transformation" -> input["Transformation"],
    "Value" -> input["Normalization"] result["AMFlowValue"],
    "Normalization" -> input["Normalization"]|>, result]
];

EvaluateAMFlowIntegral[___] := Failure["InvalidAMFlowEvaluationArguments", <||>];
