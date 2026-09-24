(* Exact differential-system operations supplied by Libra.  Kira reduction and
   analytic boundary values are separate mathematical inputs; an epsilon-form
   transformation by itself is not a value for any master integral. *)

ClearAll[libraBackendValidation, libraBackendFailure,
  libraDifferentialSystemInput, libraConcreteTransformation,
  RunLibraDifferentialSystem];

libraBackendFailure[tag_, data_Association : <||>] := Failure[tag, data];

libraBackendValidation[
  backend : LibraBackend[version_String, data_Association]
] := If[
  StringTrim[version] =!= "" &&
    Sort[Keys[data]] === Sort[{"PackageFile", "ExpansionDimension"}] &&
    StringQ[data["PackageFile"]] && FileExistsQ[data["PackageFile"]] &&
    IntegerQ[data["ExpansionDimension"]] && data["ExpansionDimension"] > 0,
  backend,
  libraBackendFailure["InvalidLibraBackend", <|"Backend" -> HoldForm[backend]|>]
];
libraBackendValidation[backend_] :=
  libraBackendFailure["InvalidLibraBackend", <|"Backend" -> HoldForm[backend]|>];

libraDifferentialSystemInput[system_Association] := Module[
  {variables, matrices, count},
  variables = Lookup[system, "Invariants", None];
  matrices = Lookup[system, "Matrices", None];
  If[! MatchQ[variables, {__Symbol}] || ! DuplicateFreeQ[variables] ||
      ! AssociationQ[matrices] || Keys[matrices] =!= variables ||
      ! MatchQ[Lookup[system, "Dimension", None], _Symbol] ||
      ! MatchQ[Lookup[system, "Masters", None], {__IBPIntegralIR}],
    Return[libraBackendFailure["InvalidLibraDifferentialSystem"]]];
  count = Length[system["Masters"]];
  If[! AllTrue[Values[matrices], MatrixQ[#] && Dimensions[#] === {count, count} &] ||
      ! FreeQ[matrices, _Real | _Failure | _Missing | $Failed],
    Return[libraBackendFailure["InvalidLibraDifferentialMatrices"]]];
  system
];
libraDifferentialSystemInput[_] :=
  libraBackendFailure["InvalidLibraDifferentialSystem"];

(* FactorOut leaves arbitrary constant-matrix parameters C[i].  Choose a
   deterministic nonsingular member of that exact family before applying it. *)
libraConcreteTransformation[matrix_List] := Module[
  {constants, count, choices, candidate},
  constants = DeleteDuplicates[Cases[matrix, C[_Integer], Infinity]];
  If[constants === {}, Return[matrix]];
  count = Length[constants];
  choices = Join[{ConstantArray[1, count], Range[count]},
    UnitVector[count, #] & /@ Range[count]];
  candidate = SelectFirst[matrix /. (Thread[constants -> #] & /@ choices),
    TrueQ[Together[Det[#]] =!= 0] &, None];
  If[candidate === None,
    libraBackendFailure["LibraFactorConstantsUnresolved"], candidate]
];

(* The declared dimension D is represented internally as d0-2 epsilon for
   Libra.  The transformation and all matrices are exact rational functions;
   no regulator expansion or numerical transport is performed. *)
RunLibraDifferentialSystem[system_Association, backend_LibraBackend] := Module[
  {checkedBackend, checkedSystem, package, epsilon, dimension, matrices,
   ds, created, transformation, transformationData, epsilonMatrices, factor,
   result, variables, count},
  checkedBackend = libraBackendValidation[backend];
  If[FailureQ[checkedBackend], Return[checkedBackend]];
  checkedSystem = libraDifferentialSystemInput[system];
  If[FailureQ[checkedSystem], Return[checkedSystem]];
  package = backend[[2, "PackageFile"]];
  If[! MemberQ[$Packages, "Libra`"],
    If[Quiet@Check[Get[package], $Failed] === $Failed ||
        ! MemberQ[$Packages, "Libra`"],
      Return[libraBackendFailure["LibraPackageLoadFailed", <|"PackageFile" -> package|>]]]];
  If[! TrueQ[ExpandFileName[Libra`$LibraInputFileName] ===
        ExpandFileName[package]] || Libra`$LibraVersion =!= backend[[1]],
    Return[libraBackendFailure["LibraBackendPackageMismatch", <|
      "PackageFile" -> package, "DeclaredVersion" -> backend[[1]]|>]]];
  epsilon = Unique["EFTrix`Private`epsilon$"];
  dimension = system["Dimension"];
  variables = system["Invariants"];
  count = Length[system["Masters"]];
  matrices = Map[Together[# /. dimension ->
      (backend[[2, "ExpansionDimension"]] - 2 epsilon)] &, system["Matrices"]];
  ds = Unique["EFTrix`Private`libraSystem$"];
  WithCleanup[
  created = Quiet@Check[
    Libra`NewDSystem[ds, Normal[matrices], Print -> False], $Failed];
  If[created === $Failed || ! TrueQ[Libra`DSystemQ[ds]],
    Return[libraBackendFailure["LibraDifferentialSystemCreationFailed"]]];
  If[! TrueQ[Libra`EFormQ[ds, epsilon]],
    Do[
      transformation = Quiet@Check[Libra`Rookie[ds, variable, epsilon], $Failed];
      If[transformation === $Failed ||
          ! MatrixQ[transformation] || Dimensions[transformation] =!= {count, count},
        Return[libraBackendFailure["LibraEpsilonTransformationFailed",
          <|"Invariant" -> variable|>]]];
      result = Quiet@Check[Libra`Transform[ds, transformation, Print -> False], $Failed];
      If[result === $Failed,
        Return[libraBackendFailure["LibraDifferentialTransformationFailed",
          <|"Invariant" -> variable|>]]],
      {variable, variables}]];
  If[! TrueQ[Libra`EFormQ[ds, epsilon]],
    Do[
      factor = Quiet@Check[Libra`FactorOut[ds, variable, epsilon, 1], $Failed];
      If[MatrixQ[factor] && Dimensions[factor] === {count, count},
        factor = libraConcreteTransformation[factor];
        If[FailureQ[factor], Return[factor]];
        result = Quiet@Check[Libra`Transform[ds, factor, Print -> False], $Failed];
        If[result === $Failed,
          Return[libraBackendFailure["LibraFactorTransformationFailed",
            <|"Invariant" -> variable|>]]];
        If[TrueQ[Libra`EFormQ[ds, epsilon]], Break[]]],
      {variable, variables}]];
  If[! TrueQ[Libra`EFormQ[ds, epsilon]],
    Return[libraBackendFailure["LibraEpsilonFormUnavailable",
      <|"Invariants" -> variables,
        "ResidualAtExpansionDimension" -> Map[Together[# /. epsilon -> 0] &, ds[]]|>]]];
  transformationData = Quiet@Check[
    Libra`OverallTransformation[ds, Libra`Monitor -> False], $Failed];
  transformation = If[AssociationQ[transformationData],
    Lookup[transformationData, Libra`Transform, $Failed], $Failed];
  If[transformation === $Failed || ! MatrixQ[transformation] ||
      Dimensions[transformation] =!= {count, count},
    Return[libraBackendFailure["LibraTransformationExtractionFailed"]]];
  epsilonMatrices = ds[];
  If[! AssociationQ[epsilonMatrices] || Keys[epsilonMatrices] =!= variables ||
      ! TrueQ[Together[Det[transformation]] =!= 0] ||
      ! AllTrue[variables, Function[variable,
        AllTrue[Flatten[Together[
          matrices[variable].transformation - D[transformation, variable] -
            transformation.epsilonMatrices[variable]]], TrueQ[# === 0] &]]],
    Return[libraBackendFailure["LibraTransformationIdentityFailed"]]];
  <|"Masters" -> system["Masters"], "Invariants" -> variables,
    "Epsilon" -> epsilon,
    "DimensionRule" -> (dimension ->
      (backend[[2, "ExpansionDimension"]] - 2 epsilon)),
    "Transformation" -> transformation,
    "EpsilonMatrices" -> epsilonMatrices, "Backend" -> <|"Name" -> "Libra",
      "Version" -> backend[[1]]|>|>
  , Remove[Evaluate[ds]]]
];
RunLibraDifferentialSystem[_, backend_] :=
  libraBackendFailure["InvalidLibraDifferentialSystemCall",
    <|"Backend" -> HoldForm[backend]|>];
