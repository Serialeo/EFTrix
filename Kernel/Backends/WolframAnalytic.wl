(* An owned analytic process. Packages parameterize ordinary integrals and
   expand completed scalar values. Master integration follows the explicit
   parameter/Euler -> Mellin-Barnes closed-form contract. *)
ClearAll[wolframAnalyticBackendValidation,wolframAnalyticRun,wolframAnalyticBatch,wolframAnalyticLogDirectory,
  wolframIntegrateParameters, wolframScalarExpression, wolframScalarNative,
  wolframScalarIntegralData,wolframScalarInvariantConditions];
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
        {"FeynCalc", "HYPERDIRE", "SpecialFunctions", "FeynGKZ", "MBConicHulls",
          "HPL", "HypExp", "PolyLogTools"}] =!= {} ||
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

(* Translate scalar IR operations, including distributions and general native
   special functions, without treating an unsupported object as a constant. *)
(* Geometry declarations are identities, not scalar operands. In particular
   unwrapping an IRScalar inside a space's metadata would create a different
   vector and a different scalar product. Traverse only the mathematical tree. *)
wolframScalarNative[value : (_IRScalarProduct | _IRAlgebraSpace | _IRMomentum |
    _IRExternalVector | _IRScalarParameter | _IRTensor)] := value;
wolframScalarNative[IRScalar[x_]] := wolframScalarNative[x];
wolframScalarNative[IRSum[x_List]] := Total[wolframScalarNative /@ x];
wolframScalarNative[IRProduct[x_List]] := Times @@ (wolframScalarNative /@ x);
wolframScalarNative[IRPower[x_, n_]] := wolframScalarNative[x]^wolframScalarNative[n];
wolframScalarNative[IRGamma[x_]] := Gamma[wolframScalarNative[x]];
wolframScalarNative[IRExp[x_]] := Exp[wolframScalarNative[x]];
wolframScalarNative[IRLog[x_]] := Log[wolframScalarNative[x]];
wolframScalarNative[IRAbs[x_]] := Abs[wolframScalarNative[x]];
wolframScalarNative[IRBesselJ[n_, x_]] := BesselJ[wolframScalarNative[n],wolframScalarNative[x]];
wolframScalarNative[IRBesselK[n_, x_]] := BesselK[wolframScalarNative[n],wolframScalarNative[x]];
wolframScalarNative[IRDelta[x_]] := DiracDelta[wolframScalarNative[x]];
wolframScalarNative[IRTheta[x_]] := HeavisideTheta[wolframScalarNative[x]];
wolframScalarNative[value_?AtomQ] := value;
wolframScalarNative[value_] := Map[wolframScalarNative,value];

wolframScalarExpression[value_] := Module[{converted = wolframScalarNative[value]},
  If[completedFamilyIntegralExpressionQ[converted] &&
      FreeQ[converted, h_[___] /; Context[h] =!= "System`" &&
        !MemberQ[{KampeDeFeriet,SrivastavaDaoust,GammaNormalizedMeijerG},h]],
    converted, None]
];

(* A declared Euclidean subspace fixes the reality of its Gram products.
   Its child metric is Euclidean; the parent product is multiplied by the
   declared embedding norm factor. Real linear combinations preserve these
   facts. No sign is inferred for a cross product or an indefinite space. *)
wolframScalarInvariantConditions[
    invariant:IRScalarProduct[space_IRAlgebraSpace,left_,right_],conditions_] := Module[
  {rows,atoms,natives,native,data,factor,coefficients,sign},
  rows=Join[lorentzVectorTerms[left,space],lorentzVectorTerms[right,space]];
  atoms=Last/@rows;
  If[!AllTrue[atoms,MatchQ[#,IRExternalVector[_,_IRAlgebraSpace,_Association]]&&
      Lookup[#[[3]],"Domain",None]===Reals&],Return[True]];
  natives=DeleteDuplicates[lorentzVectorSpace/@atoms];
  If[Length[natives]=!=1,Return[True]];native=First[natives];
  data=algebraSpaceData[native];
  factor=wolframScalarNative[Lookup[data,"EuclideanNormFactor",None]];
  If[Lookup[data,"AlgebraKind",None]=!="Bilinear" ||
      !TrueQ[Lookup[data,"Symmetric",False]] || !MemberQ[{-1,1},factor],Return[True]];
  coefficients=wolframScalarNative/@(First/@rows);
  If[!TrueQ[Refine[Element[coefficients,Reals],conditions]],Return[True]];
  sign=Which[space===native,1,space===Lookup[data,"ParentSpace",None],factor,True,None];
  If[sign===None,Return[True]];
  Element[invariant,Reals]&&If[left===right,sign invariant>=0,True]
];
wolframScalarInvariantConditions[_,_] := True;

(* An integral over declared scalar coordinates may depend on other, still
   bound momenta. Their scalar products and positive-energy supports are
   independent coefficients of this integral, not additional integration
   coordinates. Abbreviate exactly these known scalar objects and restore
   them in the result; an unsupported tensor or coordinate-dependent vector
   expression is never silently treated as a constant. *)
wolframScalarIntegralData[expression_, variables_List, conditions_,domains_List:{}] := Module[
  {converted, constants, symbols, rules, scalar, assumptions,geometry},
  (* Prescription zero explicitly declares an ordinary scalar denominator.
     Nonzero prescriptions cannot be replaced by a scalar product. *)
  converted = {expression, conditions,domains} /. {
    IRPropagatorDenominator[p_, mass_, power_Integer, IRPolePrescription[0]] :>
      IRPower[ReduceLorentzAlgebraIR[loopScalarDenominatorIRPolynomial[
        IRPropagatorDenominator[p, mass, 1, IRPolePrescription[0]]]], -power],
    IRScalarPropagatorDenominator[base_, power_Integer, IRPolePrescription[0]] :>
      IRPower[base, -power],
    IRTensor[_, {},
      {left_, right_, IRPolePrescription[0]}, data_Association] /;
        Lookup[data, "AlgebraRole", None] === "LinearDenominator" &&
        MatchQ[Lookup[data, "TensorSpace", None], _IRAlgebraSpace] :>
      ReduceLorentzAlgebraIR[IRScalarProduct[data["TensorSpace"], left, right]]};
  If[! FreeQ[converted, _Failure], Return[First@Cases[converted, _Failure, Infinity]]];
  constants = DeleteDuplicates@Cases[converted,
    value : (_IRScalarProduct | _IRPositiveEnergyTheta) /;
      FreeQ[value, Alternatives @@ variables] :> value, Infinity];
  If[! AllTrue[constants, Function[value,
      Switch[value,
        IRScalarProduct[_IRAlgebraSpace, _, _],
          AllTrue[Rest[List @@ value], lorentzVectorQ[#] &&
            lorentzVectorCompatibleQ[#, value[[1]]] &],
        IRPositiveEnergyTheta[_], lorentzVectorQ[value[[1]]],
        _, False]]], Return[None]];
  symbols = Table[Unique["EFTrix`Private`analyticCoefficient$",{Temporary}], Length[constants]];
  rules = Thread[constants -> symbols];
  scalar = wolframScalarExpression[converted[[1]] /. rules];
  assumptions = wolframScalarNative[converted[[2]] /. rules];
  If[scalar === None || ! analyticConditionStructureQ[assumptions], Return[None]];
  geometry=And@@(wolframScalarInvariantConditions[#,And@@Flatten[{converted[[2]]}]]&/@constants);
  geometry=wolframScalarNative[geometry/.rules];
  assumptions=If[ListQ[assumptions],(#&&geometry&/@assumptions),assumptions&&geometry];
  <|"Expression" -> scalar, "Conditions" -> assumptions,
    "Domains" -> wolframScalarNative[converted[[3]]/.rules],
    "RestoreRules" -> Thread[symbols -> constants]|>
];

wolframIntegrateParameters[expression_, variables_List, domains_List, assumptions_,
    backend_WolframAnalyticBackend] := Module[{},
  If[variables === {}, Return[expression]];
  If[Length[variables] =!= Length[domains] || ! MatchQ[variables, {__Symbol}] ||
      ! MatchQ[domains, {{_, _} ..}],
    Return[Failure["InvalidAnalyticIntegrationVariables", <||>]]];
  wolframAnalyticRun[<|"Operation" -> "Integrate", "Expression" -> expression,
    "Coordinates" -> variables, "Domains" -> domains, "Conditions" -> assumptions|>, backend]
];
