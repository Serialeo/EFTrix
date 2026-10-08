(* OPMC quark DGLAP detector and current-soft Bare matrix element.
   This file declares the measurement, source and request, then calls the
   production pipeline when executed as a script:

     Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl --resume stageDirectory [workers] [stageDirectory]

   Get loads the declarations without starting a calculation. Stages are
   written to Stages/Order<order>/ unless supplied. Each invocation replaces
   its output directory; assembly and resume inputs are read first. --resume
   continues from the latest stage of a stage directory and the completed
   items of its unfinished round. The calculation ends with 06-outer.wxf:
   the outer integrals of 05-masters integrated exactly and the value
   expanded in the declared ordered limits. *)

Needs["EFTrix`"];
Needs["EFTrix`Physics`SCETII`"];

ClearAll[
  OPMCHardScale,
  OPMCImpactParameter,
  OPMCQuarkDGLAPDetector
];

OPMCHardScale = IRScalarParameter[
  "OPMC.Q",
  <|
    "Expression" -> IRScalar[Q],
    "Domain" -> Reals,
    "Assumptions" -> {Q > 0},
    "MassDimension" -> 1,
    "Presentation" -> <|"TeX" -> "Q", "Name" -> "Hard scale"|>
  |>
];

OPMCImpactParameter = ValidateIRExternalVector@IRExternalVector[
  "OPMC.b",
  SCETIITransverseSpace,
  <|
    "Domain" -> Reals,
    "MassDimension" -> -1,
    "Presentation" -> <|
      "TeX" -> "b_\\perp", "Name" -> "Transverse impact parameter"
    |>
  |>
];

(* The Q-normalized detector sums xi^(2-D-JL) exp[-i b_E.q_E],
   xi=(n.p)/Q and q_E=Q p_E/(n.p). The inherited Lorentz transverse dot
   product is minus the Euclidean one, giving the +i phase below. *)
OPMCQuarkDGLAPDetector[lorentzSpinParameter_] :=
  MeasurementOperator["OPMC.QuarkDGLAP", <|
    "Expression" -> ReduceOver[
      ParticlesWhere[MeasurementMember[
        ParticleQuantumNumber[CandidateParticle, "FermionNumber"], {-1, 1}]],
      CandidateParticle,
      MeasurementSum,
      IRProduct[{
        IRPower[
          IRProduct[{
            IRScalarProduct[SCETIILorentzSpace, SCETIINVector,
              ParticleMomentum[CandidateParticle]],
            IRPower[IRScalarParameterExpression[OPMCHardScale], IRScalar[-1]]}],
          IRSum[{IRScalar[2 - SCETIIDimension],
            IRProduct[{IRScalar[-1], IRScalarParameterExpression[lorentzSpinParameter]}]}]],
        IRExp[IRProduct[{
          IRScalar[I], IRScalarParameterExpression[OPMCHardScale],
          IRScalarProduct[SCETIILorentzSpace, OPMCImpactParameter,
            ParticleMomentum[CandidateParticle]],
          IRPower[IRScalarProduct[SCETIILorentzSpace, SCETIINVector,
            ParticleMomentum[CandidateParticle]], IRScalar[-1]]}]]}]],
    "Parameters" -> <|"HardScale" -> OPMCHardScale,
      "LorentzSpin" -> lorentzSpinParameter, "Position" -> OPMCImpactParameter|>
  |>];

(* DIS geometry in the model's W=P exp[-i g0 Integral v.A] convention.
   W_future transports 0 -> +infinity and transforms U(+infinity) W U^dagger(0).
   W_past transports -infinity -> 0 and transforms U(0) W U^dagger(-infinity).
   The outgoing nbar soft segment therefore precedes the incoming n segment:
     Y_nbar^dagger Y_n = W_nbar,future W_n,past.
   Their finite-endpoint gauge transformations cancel. The collinear factor
   multiplying bar[xi] must end at 0, hence Wbar=(W_n,future)^dagger.
   These path declarations determine coupling signs, i0 sides and noncommuting
   generator order together. Template momenta are incoming to the source;
   AntiT is the mathematical adjoint, not a separately copied rule list. *)
OPMCSourceEmissionRules = {
  SCETIISemiInfiniteWilsonEmissionRule["OPMC.Wbar.rule", "OPMC.Wbar",
    "NBarCollinearGluon", SCETIINVector, "Future", True],
  SCETIISemiInfiniteWilsonEmissionRule["OPMC.YbarDagger.rule", "OPMC.YbarDagger",
    "SoftGluon", SCETIINBarVector, "Future", False],
  SCETIISemiInfiniteWilsonEmissionRule["OPMC.Yn.rule", "OPMC.Yn",
    "SoftGluon", SCETIINVector, "Past", False]
};

OPMCCurrentSoftSource = EFTSourceOperator["OPMC.O", <|
  "Expression" -> OrderedProduct[{
    LocalField["OPMC.barXiNbar", <|
      "Field" -> "NBarCollinearAntiQuark", "Orientation" -> "Incoming"|>],
    WilsonLine["OPMC.Wbar", <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"OPMC.Wbar.rule"}|>],
    WilsonLine["OPMC.YbarDagger", <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"OPMC.YbarDagger.rule"}|>],
    WilsonLine["OPMC.Yn", <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"OPMC.Yn.rule"}|>]
  }],
  "OpenIndices" -> <|
    "Spin" -> OperatorOpenIndex[FieldIndex["OPMC.barXiNbar", "Dirac"], "Down"],
    "Color" -> OperatorOpenIndex[WilsonEndpoint["OPMC.Yn", "Right", "FundamentalColor"], "Down"]
  |>,
  "EFTPower" -> 0
|>];

OPMCQuarkDGLAPSourceContract = SourceContract["OPMC.CurrentSoft", <|
  "Presentation" -> <|"Name" -> "OPMC quark current-soft joint matrix element", "TeX" -> "G_q",
    "Description" -> "Colour-averaged vacuum matrix element of the beam-factorized current-soft operator and its conjugate at transverse separation b, weighted by the quark DGLAP detector.",
    "Definitions" -> {
      "O=\\bar\\xi_{\\bar n} W_{\\bar n} Y_{\\bar n}^{\\dagger} Y_n",
      "G_q=\\frac{1}{N_c}\\operatorname{Tr}_c\\langle 0|\\bar T\\, O^{\\dagger}(b)\\,\\mathcal D_q(b)\\,T\\,O(0)|0\\rangle"
    }|>,
  "TInsertion" -> OperatorInsertion["OPMC.T", <|
    "Branch" -> "T", "Position" -> IRScalar[0], "Operator" -> OPMCCurrentSoftSource|>],
  "AntiTInsertion" -> OperatorInsertion["OPMC.AntiT", <|
    "Branch" -> "AntiT", "Position" -> OPMCImpactParameter,
    "Operator" -> OPMCCurrentSoftSource, "Conjugate" -> True|>],
  "SourceEmissionRules" -> OPMCSourceEmissionRules,
  "SourceMomentumMode" -> SourceMomentumMode["PositionSpace", <|
    "FourierSign" -> -1, "MomentumSpace" -> SCETIILorentzSpace|>],
  "SourceContraction" -> IRProduct[{
    IRScalar[1/SCETIINc],
    IRPower[IRScalar[2 Pi], IRScalar[SCETIIDimension - 1]],
    IRTensor["ColorFundamentalDelta",
      {SourceOpenIndex["AntiT", "Color"], SourceOpenIndex["T", "Color"]}, {},
      <|"AlgebraRole" -> "IdentityTensor", "AlgebraSpace" -> SCETIIColorFundamentalSpace,
        "MatrixSlots" -> {1, 2}|>],
    IRScalar[1/2],
    IRTensor["DiracSlash",
      {SourceOpenIndex["T", "Spin"], SourceOpenIndex["AntiT", "Spin"]}, {SCETIINVector},
      <|"AlgebraRole" -> "Slash", "AlgebraSpace" -> SCETIIDiracSpace,
        "MatrixSlots" -> {1, 2}, "VectorArgument" -> 1|>]
  }],
  "StatisticsConvention" -> StatisticsConvention["CurrentSoftVacuum", <|
    "BranchOrder" -> {"AntiT", "T"}, "ExternalSourceOrder" -> {"T", "AntiT"},
    "PairingCrossingFactor" -> -1|>],
  "RapidityRegulatorBinding" -> SCETIIBecherBellAnalyticBinding
|>];

ClearAll[
  OPMCLorentzSpinParameter,
  OPMCDimensionRegulator,
  OPMCAnalyticRapidityRegulator,
  OPMCDimensionalEpsilon,
  OPMCQuarkDGLAPRequest,
  OPMCQuarkDGLAPProblem
];

OPMCLorentzSpinParameter = IRScalarParameter[
  "OPMC.JL",
  <|
    "Expression" -> IRScalar[JL],
    "Domain" -> Reals,
    "Assumptions" -> {},
    "MassDimension" -> 0,
    "Presentation" -> <|"TeX" -> "J_L", "Name" -> "Lorentz spin"|>
  |>
];

OPMCDimensionRegulator = IRScalarParameter[
  "SCETII.D",
  <|
    "Expression" -> IRScalar[SCETIIDimension],
    "Domain" -> Reals,
    "Assumptions" -> {},
    "MassDimension" -> 0,
    "Presentation" -> <|"TeX" -> "D", "Name" -> "Spacetime dimension"|>
  |>
];

OPMCAnalyticRapidityRegulator = IRScalarParameter[
  "SCETII.eta",
  <|
    "Expression" -> IRScalar[SCETIIAnalyticExponent],
    "Domain" -> Reals,
    "Assumptions" -> {},
    "MassDimension" -> 0,
    "Presentation" -> <|
      "TeX" -> "\\eta", "Name" -> "Analytic rapidity-regulator exponent"
    |>
  |>
];

OPMCDimensionalEpsilon = IRScalarParameter[
  "OPMC.epsilon",
  <|
    "Expression" -> IRScalar[epsilon],
    "Domain" -> Reals,
    "Assumptions" -> {},
    "MassDimension" -> 0,
    "Presentation" -> <|"TeX" -> "\\epsilon", "Name" -> "Dimensional regulator"|>
  |>
];

(* The ordered limits of the OPMC moments: eta -> 0 at fixed D and generic
   J_L; the principal parts of the J_L poles that reach J_L = 2 - D, at
   fixed D; the Laurent series in epsilon with D = 4 - 2 epsilon; and
   J_L -> 2 - D in the remainder of those principal parts. *)
OPMCQuarkDGLAPRequest[order_Integer?NonNegative] := CalculationRequest[
  "OPMC.QuarkDGLAP.Bare",
  <|
    "LoopOrder" -> order,
    "Goal" -> "OrderedExpansion",
    "Parameters" -> {OPMCHardScale, OPMCLorentzSpinParameter},
    "Regulators" -> {OPMCDimensionRegulator, OPMCAnalyticRapidityRegulator},
    "OrderedLimits" -> {
      <|"Operation" -> "Laurent", "Parameter" -> "SCETII.eta", "Point" -> 0, "Order" -> 0|>,
      <|"Operation" -> "PrincipalParts", "Parameter" -> "OPMC.JL",
        "Point" -> IRScalar[2 - SCETIIDimension]|>,
      <|"Operation" -> "Laurent", "Parameter" -> "SCETII.D", "Coordinate" -> OPMCDimensionalEpsilon,
        "Relation" -> IRScalar[4 - 2 epsilon], "Point" -> 0, "Order" -> 0|>,
      <|"Operation" -> "Limit", "Parameter" -> "OPMC.JL", "Point" -> IRScalar[2 - SCETIIDimension]|>
    }
  |>
];

OPMCQuarkDGLAPRequest[order_] := Failure[
  "NonNegativeOPMCLoopOrderRequired",
  <|"LoopOrder" -> HoldForm[order]|>
];

(* The soft sector and the zero-bin subtractions declared by the model's
   power counting are integrated over the full homogeneous region.
   Energy conservation bounds soft plus momenta only at
   k^+ ~ Q, which is n-bar-collinear scaling; it is not a leading-power
   constraint and is not declared. *)
OPMCQuarkDGLAPProblem[
  request : CalculationRequest[_, _Association]
] := Module[{lorentzSpinParameter, measurement},
  lorentzSpinParameter = CalculationParameter[request, "OPMC.JL"];
  If[FailureQ[lorentzSpinParameter], Return[lorentzSpinParameter]];
  measurement = OPMCQuarkDGLAPDetector[lorentzSpinParameter];
  <|
    "Model" -> SCETIIWithCutPolarizationReference[SCETIIReferenceModel, SCETIINVector],
    "SourceContract" -> OPMCQuarkDGLAPSourceContract,
    "Request" -> request,
    "Measurement" -> measurement,
    "CutStateKinematics" -> CutStateKinematics[<|"Constraints" -> {
      CutStateMomentumConstraint["NBarCollinear", <|
        "Projection" -> CutStateLightConeProjection[SCETIINVector],
        "Target" -> IRScalarParameterExpression[OPMCHardScale]|>],
      CutStateMomentumConstraint["NBarCollinear", <|
        "Projection" -> CutStateTransverseProjection[SCETIITransverseSpace], "Target" -> 0|>]
    }|>],
    "CutScheme" -> SCETIICutScheme["SCETII.CurrentSoft",
      {"NBarCollinearQuarkCut", "NBarCollinearAntiQuarkCut",
        "NBarCollinearGluonCut", "SoftQuarkCut", "SoftAntiQuarkCut", "SoftGluonCut"}]
  |>
];

OPMCQuarkDGLAPProblem[request_] := Failure[
  "InvalidOPMCQuarkDGLAPRequest",
  <|"Request" -> HoldForm[request]|>
];

(* Stage commands use the same declared problem and the production writers.
   A saved graph result is consumed directly; reporting never regenerates it. *)
ClearAll[OPMCQuarkDGLAPParseCount,OPMCQuarkDGLAPStageDirectory,
  OPMCQuarkDGLAPGenerateGraphs,OPMCQuarkDGLAPWriteStage,OPMCQuarkDGLAPWriteOverview];
OPMCQuarkDGLAPExampleDirectory = DirectoryName[$InputFileName];

OPMCQuarkDGLAPParseCount[text_String] :=
  If[StringMatchQ[text,DigitCharacter..],FromDigits[text],Failure["NonNegativeIntegerArgumentRequired",<|"Value"->text|>]];

OPMCQuarkDGLAPStageDirectory[order_Integer,path_:Automatic] := Module[{directory,created,cleaned},
  directory=If[path===Automatic,
    FileNameJoin[{OPMCQuarkDGLAPExampleDirectory,"Stages","Order"<>ToString[order]}],
    ExpandFileName[path]];
  If[DirectoryQ[directory],
    cleaned=Quiet@Check[DeleteDirectory[directory,DeleteContents->True];True,False];
    If[!TrueQ[cleaned],
      Return[Failure["StageDirectoryCleanupFailed",<|"Directory"->directory|>]]]];
  created=Quiet@Check[CreateDirectory[directory,CreateIntermediateDirectories->True],$Failed];
  If[StringQ[created],directory,
    Failure["StageDirectoryCreationFailed",<|"Directory"->directory|>]]
];

OPMCQuarkDGLAPGenerateGraphs[order_Integer,executables_Association] := Module[{qgrafDirectory,result},
  qgrafDirectory=CreateDirectory[];
  result=WithCleanup[
    GenerateMatrixElementGraphs[
      OPMCQuarkDGLAPProblem[OPMCQuarkDGLAPRequest[order]],
      QGRAFBackend["4.0",<|"Executable"->executables["QGRAF"],
        "JobDirectory"->qgrafDirectory|>]],
    DeleteDirectory[qgrafDirectory,DeleteContents->True]];
  result
];

OPMCQuarkDGLAPWriteStage[name_String,value_,writer_,reporter_,directory_String,links_Association] := Module[{written},
  written=writer[FileNameJoin[{directory,name<>".wxf"}],value];
  If[FailureQ[written],Return[written]];
  reporter[FileNameJoin[{directory,name<>".html"}],value,Sequence@@Normal[links]]
];

OPMCQuarkDGLAPWriteOverview[value_,directory_String,links_List] :=
  WriteCalculationReport[FileNameJoin[{directory,"index.html"}],value,"StageReports"->links];

(* Execute only when this file is the command-line script. *)
With[{scriptPosition = FirstPosition[$CommandLine, "-script"]},
  If[! MissingQ[scriptPosition] &&
      ExpandFileName[$CommandLine[[First[scriptPosition] + 1]]] === ExpandFileName[$InputFileName],
Module[
  {arguments,order,workers,executables,formDirectory,kiraDirectory,analyticDirectory,
   input,result,summary,execution,stageDirectory,resume,written,
   graphLinks,assemblyLinks,itemSeconds,failure},
  arguments = Drop[$CommandLine, First[scriptPosition] + 1];
  executables = EFTrixRuntime`$Configuration["Executables"];
  graphLinks={<|"Title"->"Generated diagrams","URL"->"01-graphs.html"|>};
  assemblyLinks=Append[graphLinks,<|"Title"->"Integral assembly","URL"->"02-assembly.html"|>];

  If[arguments=!={} && First[arguments]==="--graphs",
    If[Length[arguments]>3,Print["Usage: QuarkDGLAP.wl --graphs [order>=0] [stageDirectory]"];Exit[64]];
    order=If[Length[arguments]>=2,OPMCQuarkDGLAPParseCount[arguments[[2]]],2];
    If[FailureQ[order],Print["A nonnegative integer loop order is required"];Exit[64]];
    stageDirectory=OPMCQuarkDGLAPStageDirectory[order,
      If[Length[arguments]>=3,arguments[[3]],Automatic]];
    If[FailureQ[stageDirectory],Print[stageDirectory];Exit[73]];
    Print["Stage directory: ",stageDirectory];
    input=OPMCQuarkDGLAPGenerateGraphs[order,executables];
    If[FailureQ[input],Print[input];Exit[1]];
    written=OPMCQuarkDGLAPWriteStage["01-graphs",input,WriteGraphGenerationResult,
      WriteGraphGenerationReport,stageDirectory,<|"OverviewReport"->"index.html"|>];
    If[FailureQ[written],Print[written];Exit[1]];
    written=OPMCQuarkDGLAPWriteOverview[input,stageDirectory,graphLinks];
    If[FailureQ[written],Print[written];Exit[1]];
    Print["Forward graphs: ",Length[input[[1,"ForwardGraphs"]]],
      "  cuts: ",Length[input[[1,"CutGraphs"]]]];
    Exit[0]];

  If[arguments=!={} && First[arguments]==="--assembly",
    If[Length[arguments]<2 || Length[arguments]>4,
      Print["Usage: QuarkDGLAP.wl --assembly graphs.wxf [workers>=1] [stageDirectory]"];Exit[64]];
    input=ReadGraphGenerationResult[ExpandFileName[arguments[[2]]]];
    If[FailureQ[input],Print[input];Exit[1]];
    order=input[[1,"Problem",2,"CalculationSpecification",2,"LoopOrder"]];
    workers=If[Length[arguments]>=3,OPMCQuarkDGLAPParseCount[arguments[[3]]],4];
    If[FailureQ[workers] || workers<1,Print["A positive integer worker count is required"];Exit[64]];
    stageDirectory=OPMCQuarkDGLAPStageDirectory[order,
      If[Length[arguments]>=4,arguments[[4]],Automatic]];
    If[FailureQ[stageDirectory],Print[stageDirectory];Exit[73]];
    Print["Stage directory: ",stageDirectory];
    formDirectory=CreateDirectory[];
    result=WithCleanup[
      BuildBareIntegralSources[input,
        <||>,
        "CliffordBackend"->FORMBackend["5.0.2",<|
          "Executable"->executables["FORM"],"Flavor"->"FORM",
          "JobDirectory"->formDirectory|>],"ParallelWorkers"->workers,
        "StageDirectory"->stageDirectory],
      DeleteDirectory[formDirectory,DeleteContents->True]];
    If[FailureQ[result],Print["Assembly failed: ",result[[1]]];Exit[1]];
    Print["Integral tasks: ",Length[result[[1,"IntegralTasks"]]],
      "  contributions: ",Length[result[[1,"Contributions"]]]];
    Exit[0]];

  resume=Length[arguments]>=1 && First[arguments]==="--resume";
  If[resume,
    If[Length[arguments]<2,Print["--resume requires a stage directory"];Exit[64]];
    input=ReadBareCalculationStages[ExpandFileName[arguments[[2]]]];
    If[FailureQ[input],Print[input];Exit[1]];
    If[Head[input]===BareOrderedExpansionResult,Print["The stage directory holds the completed ordered expansion"];Exit[0]];
    order=If[Head[input]===GraphGenerationResult,
      input[[1,"Problem",2,"CalculationSpecification",2,"LoopOrder"]],input[[1,"Request","LoopOrder"]]];
    arguments=Prepend[Drop[arguments,2],ToString[order]],
    order = If[Length[arguments] >= 1, OPMCQuarkDGLAPParseCount[arguments[[1]]], 2]];
  workers = If[Length[arguments] >= 2, OPMCQuarkDGLAPParseCount[arguments[[2]]], 4];
  If[Length[arguments]>3 || FailureQ[order] || FailureQ[workers] || workers<1,
    Print["Usage: QuarkDGLAP.wl [order>=0] [workers>=1] [stageDirectory]"]; Exit[64]];
  stageDirectory=OPMCQuarkDGLAPStageDirectory[order,
    If[Length[arguments]>=3,arguments[[3]],Automatic]];
  If[FailureQ[stageDirectory],Print[stageDirectory];Exit[73]];
  If[!resume,
  input = OPMCQuarkDGLAPGenerateGraphs[order,executables];
  If[FailureQ[input], Print[input]; Exit[1]];
  Print["Forward graphs: ", Length[input[[1, "ForwardGraphs"]]],
    "  cuts: ", Length[input[[1, "CutGraphs"]]]],
  Print["Resume from ",Head[input],Sequence@@If[Head[input]===BareIntegralReductionResult,
    {": ",Count[input[[1,"Outcomes"]],o_/;MemberQ[{"Value","MasterCombination"},o[[2,"Kind"]]]]," completed, ",
      Count[input[[1,"Outcomes"]],o_/;o[[2,"Kind"]]==="Remainder"]," remaining, ",
      Length[Lookup[input[[1]],"Collections",{}]]," pending shared operations"},{}]]];

  formDirectory = CreateDirectory[];
  kiraDirectory = CreateDirectory[];
  analyticDirectory = CreateDirectory[];
  execution = <|
      "CliffordBackend" -> FORMBackend["5.0.2", <|
        "Executable" -> executables["FORM"], "Flavor" -> "FORM",
        "JobDirectory" -> formDirectory|>],
      "IBPBackend" -> KiraBackend["3.1", <|
        "Executable" -> executables["Kira"],
        "FermatExecutable" -> executables["Fermat"],
        "JobDirectory" -> kiraDirectory, "Parallel" -> 1|>],
      "AnalyticBackend" -> WolframAnalyticBackend[ToString[$VersionNumber, InputForm], <|
        "WolframKernel" -> executables["WolframKernel"],
        "JobDirectory" -> analyticDirectory,
        "Packages" -> KeyTake[EFTrixRuntime`$Configuration["WolframPackages"],
          {"FeynCalc", "HYPERDIRE", "SpecialFunctions", "FeynGKZ", "MBConicHulls"}]|>]|>;
  (* An item still running after this time keeps its input and is reported. *)
  itemSeconds = 3600;
  (* The staged runner persists its input before the first queue starts workers. *)
  result = WithCleanup[
    CalculateBareMatrixElement[input,
      KeyTake[execution, {"IBPBackend", "AnalyticBackend"}],
      "CliffordBackend" -> execution["CliffordBackend"],
      "StageDirectory" -> stageDirectory, "ParallelWorkers" -> workers,
      "ItemTimeSeconds" -> itemSeconds],
    DeleteDirectory[formDirectory, DeleteContents -> True];
    DeleteDirectory[kiraDirectory, DeleteContents -> True];
    DeleteDirectory[analyticDirectory, DeleteContents -> True]];

  Print["Stage directory: ", stageDirectory];
  If[FailureQ[result],
    failure = If[result[[1]] === "StageReportsIncomplete", result[[2, "Result"]], result];
    Print["Failure: ", failure[[1]]];
    Which[
      failure[[1]] === "BareItemsFailed",
        Scan[Print["  ", #["Stage"], "  ", #["Sources"], "  ", #["Kind"], "  ", #["Method"], ": ",
          #["Failure"], "  (", #["File"], ")"] &, failure[[2, "Failures"]]],
      Head[input] === GraphGenerationResult,
        summary = BareCalculationFailureSummary[failure] /.
          IRAlgebraSpace[name_] :> name;
        Print["Failure chain: ", summary["Chain"]];
        Scan[Print["Cut ", #["CutIndex"], " (QGRAF diagram ", #["QGRAFDiagramNumber"], "): ",
          InputForm[#["CutParticles"]]] &, summary["Cuts"]];
        Print["Innermost: ", summary["Innermost"]];
        Print["Innermost data: ", Short[InputForm[summary["InnermostData"]], 30]],
      True,
        Print[Short[InputForm[failure], 30]]];
    Exit[1],
    Print[Head[result]];
    If[Head[result]===BareIntegralReductionResult,
      Print["IBP master combinations: ",Length[BareIntegralReductionOutcomes[result]],
        "  Remaining integrals: ",Count[result[[1,"Outcomes"]],o_/;o[[2,"Kind"]]==="Remainder"]];
      summary=BareIntegralMasterCatalog[result];
      Print["Master catalog by loop count: ",
        GroupBy[summary["Families"],Length[#["Problem"][[2,"LoopMomenta"]]]&,
          <|"Families"->Length[#],"NetMasterEntries"->Total[Length/@Lookup[#,"Masters"]]|>&]],
      Print["Integrated outer integral groups: ",Count[result[[1,"Outcomes"]],o_/;o[[2,"Kind"]]==="Value"],
        "  ordered expansion: ",FileNameJoin[{stageDirectory,"06-outer.wxf"}]]]
  ]
]
  ]
];
