(* OPMC quark DGLAP detector and current-soft Bare matrix element.
   This file declares the measurement, source and request, then calls the
   production pipeline when executed as a script:

     Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl --resume stageDirectory [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl --numerical stageDirectory [workers]

   Get loads the declarations without starting a calculation. Stages are
   written to Stages/Order<order>/ unless supplied. Each invocation replaces
   its output directory; assembly and resume inputs are read first. --resume
   continues from the latest stage of a stage directory and the completed
   items of its unfinished round. The calculation ends with 06-outer.wxf:
   the outer integrals of 05-masters integrated exactly and the value
   expanded in the declared ordered limits. --numerical explicitly computes
   07-numerical from 02 and 06 at the numerical point declared below, keeping
   the analytic stages. --resume also continues an unfinished 07. *)

Needs["EFTrix`"];
Needs["EFTrix`Physics`"];

ClearAll[
  OPMCHardScale,
  OPMCImpactParameter,
  OPMCQuarkDGLAPDetector
];

OPMCHardScale = <|"ParameterID" -> "OPMC.Q", "Declaration" -> <|
    "Expression" -> (Q),
    "Domain" -> Reals,
    "Assumptions" -> {Q > 0},
    "MassDimension" -> 1,
    "Presentation" -> <|"TeX" -> "Q", "Name" -> "Hard scale"|>
  |>|>;

OPMCImpactParameter = ValidateExternalVector@<|"ExternalVector" -> "OPMC.b", "VectorSpace" -> TransverseSpace, "Declaration" -> <|
    "Domain" -> Reals,
    "MassDimension" -> -1,
    "Presentation" -> <|
      "TeX" -> "b_\\perp", "Name" -> "Transverse impact parameter"
    |>
  |>|>;

(* The Q-normalized detector sums xi^(2-D-JL) exp[-i b_E.q_E],
   xi=(n.p)/Q and q_E=Q p_E/(n.p). The inherited Lorentz transverse dot
   product is minus the Euclidean one, giving the +i phase below. *)
OPMCQuarkDGLAPDetector[lorentzSpinParameter_] :=
  <|"MeasurementID" -> "OPMC.QuarkDGLAP", "Measurement" -> <|
    "Expression" -> <|"Collection" -> <|"ParticleCondition" -> <|"Observable" -> <|"Particle" -> CandidateParticle, "QuantumNumber" -> "FermionNumber"|>, "AllowedValues" -> {-1, 1}|>|>, "BoundParticle" -> CandidateParticle, "Reduction" -> Total, "Integrand" -> Inactive[Apply][Times, {
        Inactive[Power][Inactive[Apply][Times, {
            <|"Metric" -> LorentzSpace, "LeftVector" -> NVector, "RightVector" -> <|"ParticleMomentum" -> CandidateParticle|>|>,
            Inactive[Power][ScalarParameterExpression[OPMCHardScale], (-1)]}], Inactive[Total][{(2 - SpacetimeDimension),
            Inactive[Apply][Times, {(-1), ScalarParameterExpression[lorentzSpinParameter]}]}]],
        Inactive[Exp][Inactive[Apply][Times, {
          (I), ScalarParameterExpression[OPMCHardScale],
          <|"Metric" -> LorentzSpace, "LeftVector" -> OPMCImpactParameter, "RightVector" -> <|"ParticleMomentum" -> CandidateParticle|>|>,
          Inactive[Power][<|"Metric" -> LorentzSpace, "LeftVector" -> NVector, "RightVector" -> <|"ParticleMomentum" -> CandidateParticle|>|>, (-1)]}]]}]|>,
    "Parameters" -> <|"HardScale" -> OPMCHardScale,
      "LorentzSpin" -> lorentzSpinParameter, "Position" -> OPMCImpactParameter|>
  |>|>;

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
  SemiInfiniteWilsonEmissionRule["OPMC.Wbar.rule", "OPMC.Wbar",
    "NBarCollinearGluon", NVector, "Future", True],
  SemiInfiniteWilsonEmissionRule["OPMC.YbarDagger.rule", "OPMC.YbarDagger",
    "SoftGluon", NBarVector, "Future", False],
  SemiInfiniteWilsonEmissionRule["OPMC.Yn.rule", "OPMC.Yn",
    "SoftGluon", NVector, "Past", False]
};

OPMCCurrentSoftSource = <|"OperatorID" -> "OPMC.O", "Definition" -> <|
  "Expression" -> <|"OrderedOperators" -> {
    <|"SlotID" -> "OPMC.barXiNbar", "LocalField" -> <|
      "Field" -> "NBarCollinearAntiQuark", "Orientation" -> "Incoming"|>|>,
    <|"LineID" -> "OPMC.Wbar", "Path" -> <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"OPMC.Wbar.rule"}|>|>,
    <|"LineID" -> "OPMC.YbarDagger", "Path" -> <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"OPMC.YbarDagger.rule"}|>|>,
    <|"LineID" -> "OPMC.Yn", "Path" -> <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"OPMC.Yn.rule"}|>|>
  }|>,
  "OpenIndices" -> <|
    "Spin" -> <|"FieldIndex" -> <|"FieldSlot" -> "OPMC.barXiNbar", "IndexName" -> "Dirac"|>, "Variance" -> "Down"|>,
    "Color" -> <|"FieldIndex" -> <|"Line" -> "OPMC.Yn", "Endpoint" -> "Right", "Representation" -> "FundamentalColor"|>, "Variance" -> "Down"|>
  |>,
  "EFTPower" -> 0
|>|>;

OPMCQuarkDGLAPSourceContract = <|"ContractID" -> "OPMC.CurrentSoft", "Insertions" -> <|
  "Presentation" -> <|"Name" -> "OPMC quark current-soft joint matrix element", "TeX" -> "G_q",
    "Description" -> "Colour-averaged vacuum matrix element of the beam-factorized current-soft operator and its conjugate at transverse separation b, weighted by the quark DGLAP detector.",
    "Definitions" -> {
      "O=\\bar\\xi_{\\bar n} W_{\\bar n} Y_{\\bar n}^{\\dagger} Y_n",
      "G_q=\\frac{1}{N_c}\\operatorname{Tr}_c\\langle 0|\\bar T\\, O^{\\dagger}(b)\\,\\mathcal D_q(b)\\,T\\,O(0)|0\\rangle"
    }|>,
  "TInsertion" -> <|"InsertionID" -> "OPMC.T", "Insertion" -> <|
    "Branch" -> "T", "Position" -> (0), "Operator" -> OPMCCurrentSoftSource|>|>,
  "AntiTInsertion" -> <|"InsertionID" -> "OPMC.AntiT", "Insertion" -> <|
    "Branch" -> "AntiT", "Position" -> OPMCImpactParameter,
    "Operator" -> OPMCCurrentSoftSource, "Conjugate" -> True|>|>,
  "SourceEmissionRules" -> OPMCSourceEmissionRules,
  "SourceMomentumMode" -> <|"RoutingID" -> "PositionSpace", "Convention" -> <|
    "FourierSign" -> -1, "MomentumSpace" -> LorentzSpace|>|>,
  "SourceContraction" -> Inactive[Apply][Times, {
    (1/ColorCount),
    Inactive[Power][(2 Pi), (SpacetimeDimension - 1)],
    <|"Tensor" -> "ColorFundamentalDelta", "Indices" -> {<|"OpenIndex" -> "AntiT", "Slot" -> "Color"|>, <|"OpenIndex" -> "T", "Slot" -> "Color"|>}, "Arguments" -> {}, "Properties" -> <|"AlgebraRole" -> "IdentityTensor", "AlgebraSpace" -> ColorFundamentalSpace,
        "MatrixSlots" -> {1, 2}|>|>,
    (1/2),
    <|"Tensor" -> "DiracSlash", "Indices" -> {<|"OpenIndex" -> "T", "Slot" -> "Spin"|>, <|"OpenIndex" -> "AntiT", "Slot" -> "Spin"|>}, "Arguments" -> {NVector}, "Properties" -> <|"AlgebraRole" -> "Slash", "AlgebraSpace" -> DiracSpace,
        "MatrixSlots" -> {1, 2}, "VectorArgument" -> 1|>|>
  }],
  "StatisticsConvention" -> <|"ConventionID" -> "CurrentSoftVacuum", "Signs" -> <|
    "BranchOrder" -> {"AntiT", "T"}, "ExternalSourceOrder" -> {"T", "AntiT"},
    "PairingCrossingFactor" -> -1|>|>,
  "RapidityRegulatorBinding" -> BecherBellAnalyticBinding
|>|>;

ClearAll[
  OPMCLorentzSpinParameter,
  OPMCDimensionRegulator,
  OPMCAnalyticRapidityRegulator,
  OPMCDimensionalEpsilon,
  OPMCQuarkDGLAPRequest,
  OPMCQuarkDGLAPProblem
];

OPMCLorentzSpinParameter = <|"ParameterID" -> "OPMC.JL", "Declaration" -> <|
    "Expression" -> (JL),
    "Domain" -> Reals,
    "Assumptions" -> {},
    "MassDimension" -> 0,
    "Presentation" -> <|"TeX" -> "J_L", "Name" -> "Lorentz spin"|>
  |>|>;

OPMCDimensionRegulator = <|"ParameterID" -> "D", "Declaration" -> <|
    "Expression" -> (SpacetimeDimension),
    "Domain" -> Reals,
    "Assumptions" -> {},
    "MassDimension" -> 0,
    "Presentation" -> <|"TeX" -> "D", "Name" -> "Spacetime dimension"|>
  |>|>;

OPMCAnalyticRapidityRegulator = <|"ParameterID" -> "eta", "Declaration" -> <|
    "Expression" -> (AnalyticExponent),
    "Domain" -> Reals,
    "Assumptions" -> {},
    "MassDimension" -> 0,
    "Presentation" -> <|
      "TeX" -> "\\eta", "Name" -> "Analytic rapidity-regulator exponent"
    |>
  |>|>;

OPMCDimensionalEpsilon = <|"ParameterID" -> "OPMC.epsilon", "Declaration" -> <|
    "Expression" -> (epsilon),
    "Domain" -> Reals,
    "Assumptions" -> {},
    "MassDimension" -> 0,
    "Presentation" -> <|"TeX" -> "\\epsilon", "Name" -> "Dimensional regulator"|>
  |>|>;

(* The ordered limits of the OPMC moments: eta -> 0 at fixed D and generic
   J_L; the principal parts of the J_L poles that reach J_L = 2 - D, at
   fixed D; the Laurent series in epsilon with D = 4 - 2 epsilon; and
   J_L -> 2 - D in the remainder of those principal parts. *)
OPMCQuarkDGLAPRequest[order_Integer?NonNegative] := <|"RequestID" -> "OPMC.QuarkDGLAP.Bare", "Specification" -> <|
    "LoopOrder" -> order,
    "Goal" -> "OrderedExpansion",
    "Parameters" -> {OPMCHardScale, OPMCLorentzSpinParameter},
    "Regulators" -> {OPMCDimensionRegulator, OPMCAnalyticRapidityRegulator},
    "OrderedLimits" -> {
      <|"Operation" -> "Laurent", "Parameter" -> "eta", "Point" -> 0, "Order" -> 0|>,
      <|"Operation" -> "PrincipalParts", "Parameter" -> "OPMC.JL",
        "Point" -> (2 - SpacetimeDimension)|>,
      <|"Operation" -> "Laurent", "Parameter" -> "D", "Coordinate" -> OPMCDimensionalEpsilon,
        "Relation" -> (4 - 2 epsilon), "Point" -> 0, "Order" -> 0|>,
      <|"Operation" -> "Limit", "Parameter" -> "OPMC.JL", "Point" -> (2 - SpacetimeDimension)|>
    }
  |>|>;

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
  request : (KeyValuePattern[{"RequestID" -> _, "Specification" -> _Association}]?(RecordQ["CalculationRequest"]))
] := Module[{lorentzSpinParameter, measurement},
  lorentzSpinParameter = CalculationParameter[request, "OPMC.JL"];
  If[FailureQ[lorentzSpinParameter], Return[lorentzSpinParameter]];
  measurement = OPMCQuarkDGLAPDetector[lorentzSpinParameter];
  <|
    "Model" -> WithCutPolarizationReference[ReferenceModel, NVector],
    "SourceContract" -> OPMCQuarkDGLAPSourceContract,
    "Request" -> request,
    "Measurement" -> measurement,
    "CutStateKinematics" -> <|"Kinematics" -> <|"Constraints" -> {
      <|"ConstraintID" -> "NBarCollinear", "MomentumConstraint" -> <|
        "Projection" -> <|"ProjectionDirection" -> NVector|>,
        "Target" -> ScalarParameterExpression[OPMCHardScale]|>|>,
      <|"ConstraintID" -> "NBarCollinear", "MomentumConstraint" -> <|
        "Projection" -> <|"TransverseSpace" -> TransverseSpace|>, "Target" -> 0|>|>
    }|>|>,
    "CutScheme" -> PhysicalCutScheme["CurrentSoft",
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
  OPMCQuarkDGLAPGenerateGraphs,OPMCQuarkDGLAPWriteStage,OPMCQuarkDGLAPWriteOverview,
  OPMCQuarkDGLAPNumericalPoint,OPMCQuarkDGLAPCheckNumerically];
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
      <|"Executable"->executables["QGRAF"],
        "JobDirectory"->qgrafDirectory|>],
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

(* The numerical point is an explicit problem input. Its transverse square
   uses the parent metric declared by the compiled geometry. *)
OPMCQuarkDGLAPNumericalPoint[assembly_Association] := Module[{b,geometry,metric},
  b=assembly["Presentation"]["Positions"]["AntiT"]-assembly["Presentation"]["Positions"]["T"];
  geometry=assembly["Declarations"]["Geometry"];
  metric=geometry["Vectors"][b]["Metric"];
  metric=Lookup[geometry["Metrics"][metric],"ParentSpace",metric];
  {ScalarParameterExpression[OPMCHardScale]->1,StrongCoupling->1,ColorCount->3,
    FundamentalCasimir->4/3,RapidityScale->1,Dot[b,metric,b]->-1}
];

OPMCQuarkDGLAPCheckNumerically[directory_String,workers_Integer:4] := Module[{assembly,analytic},
  assembly=ReadBareIntegralAssemblyResult[FileNameJoin[{directory,"02-assembly.wxf"}]];
  If[FailureQ[assembly],Return[assembly]];
  analytic=ReadBareOrderedExpansionResult[FileNameJoin[{directory,"06-outer.wxf"}]];
  If[FailureQ[analytic],Return[analytic]];
  CheckBareNumericalResult[assembly,analytic,OPMCQuarkDGLAPNumericalPoint[assembly],
    <|"PythonExecutable"->Environment["EFTRIX_PYSECDEC_PYTHON"],"Workers"->workers,
      "RelativeError"->10^-6,"AbsoluteError"->10^-11,"IntegrationTime"->900,"TimeConstraint"->10800|>,
    "StageDirectory"->directory,"ParallelWorkers"->Min[2,workers]]
];

(* Execute only when this file is the command-line script. *)
With[{scriptPosition = FirstPosition[$CommandLine, "-script"]},
  If[! MissingQ[scriptPosition] &&
      ExpandFileName[ObjectPart[$CommandLine, FirstArgument[scriptPosition] + 1]] === ExpandFileName[$InputFileName],
Module[
  {arguments,order,workers,executables,formDirectory,kiraDirectory,
   input,result,summary,execution,stageDirectory,resume,written,
   graphLinks,itemSeconds,failure},
  arguments = Drop[$CommandLine, FirstArgument[scriptPosition] + 1];
  executables = EFTrixRuntime`$Configuration["Executables"];
  graphLinks={<|"Title"->"Generated diagrams","URL"->"01-graphs.html"|>};

  If[arguments=!={} && FirstArgument[arguments]==="--numerical",
    If[Length[arguments]<2 || Length[arguments]>3,
      Print["Usage: QuarkDGLAP.wl --numerical stageDirectory [workers>=1]"];Exit[64]];
    workers=If[Length[arguments]>=3,OPMCQuarkDGLAPParseCount[arguments[[3]]],4];
    If[FailureQ[workers] || workers<1,Print["A positive integer worker count is required"];Exit[64]];
    stageDirectory=ExpandFileName[arguments[[2]]];
    result=OPMCQuarkDGLAPCheckNumerically[stageDirectory,workers];
    If[FailureQ[result],Print[result];Exit[1]];
    Print["Numerical verification: ",result["Summary"]];
    Exit[If[TrueQ[result["Summary"]["Agreement"]],0,1]]];

  If[arguments=!={} && FirstArgument[arguments]==="--graphs",
    If[Length[arguments]>3,Print["Usage: QuarkDGLAP.wl --graphs [order>=0] [stageDirectory]"];Exit[64]];
    order=If[Length[arguments]>=2,OPMCQuarkDGLAPParseCount[ObjectPart[arguments, 2]],2];
    If[FailureQ[order],Print["A nonnegative integer loop order is required"];Exit[64]];
    stageDirectory=OPMCQuarkDGLAPStageDirectory[order,
      If[Length[arguments]>=3,ObjectPart[arguments, 3],Automatic]];
    If[FailureQ[stageDirectory],Print[stageDirectory];Exit[73]];
    Print["Stage directory: ",stageDirectory];
    input=OPMCQuarkDGLAPGenerateGraphs[order,executables];
    If[FailureQ[input],Print[input];Exit[1]];
    written=OPMCQuarkDGLAPWriteStage["01-graphs",input,WriteGraphGenerationResult,
      WriteGraphGenerationReport,stageDirectory,<|"OverviewReport"->"index.html"|>];
    If[FailureQ[written],Print[written];Exit[1]];
    written=OPMCQuarkDGLAPWriteOverview[input,stageDirectory,graphLinks];
    If[FailureQ[written],Print[written];Exit[1]];
    Print["Forward graphs: ",Length[ObjectPart[input, "ForwardGraphs"]],
      "  cuts: ",Length[ObjectPart[input, "CutGraphs"]]];
    Exit[0]];

  If[arguments=!={} && FirstArgument[arguments]==="--assembly",
    If[Length[arguments]<2 || Length[arguments]>4,
      Print["Usage: QuarkDGLAP.wl --assembly graphs.wxf [workers>=1] [stageDirectory]"];Exit[64]];
    input=ReadGraphGenerationResult[ExpandFileName[ObjectPart[arguments, 2]]];
    If[FailureQ[input],Print[input];Exit[1]];
    order=ObjectPart[input, "CalculationSpecification", 2, "LoopOrder"];
    workers=If[Length[arguments]>=3,OPMCQuarkDGLAPParseCount[ObjectPart[arguments, 3]],4];
    If[FailureQ[workers] || workers<1,Print["A positive integer worker count is required"];Exit[64]];
    stageDirectory=OPMCQuarkDGLAPStageDirectory[order,
      If[Length[arguments]>=4,ObjectPart[arguments, 4],Automatic]];
    If[FailureQ[stageDirectory],Print[stageDirectory];Exit[73]];
    Print["Stage directory: ",stageDirectory];
    formDirectory=CreateDirectory[];
    result=WithCleanup[
      BuildBareIntegralSources[input,
        <||>,
        "CliffordBackend"-><|
          "Executable"->executables["FORM"],"Flavor"->"FORM",
          "JobDirectory"->formDirectory|>,"ParallelWorkers"->workers,
        "StageDirectory"->stageDirectory],
      DeleteDirectory[formDirectory,DeleteContents->True]];
    If[FailureQ[result],Print["Assembly failed: ",ObjectPart[result, 1]];Exit[1]];
    Print["Integral tasks: ",Length[result["IntegralTasks"]],
      "  contributions: ",Length[result["Contributions"]]];
    Exit[0]];

  resume=Length[arguments]>=1 && FirstArgument[arguments]==="--resume";
  If[resume,
    If[Length[arguments]<2,Print["--resume requires a stage directory"];Exit[64]];
    input=ReadBareCalculationStages[ExpandFileName[ObjectPart[arguments, 2]]];
    If[FailureQ[input],Print[input];Exit[1]];
    If[ExpressionForm[input]==="NumericalCheckStage",
      If[Length[arguments]>4,Print["Usage: QuarkDGLAP.wl --resume stageDirectory [workers>=1] [stageDirectory]"];Exit[64]];
      workers=If[Length[arguments]>=3,OPMCQuarkDGLAPParseCount[arguments[[3]]],4];
      If[FailureQ[workers] || workers<1,Print["A positive integer worker count is required"];Exit[64]];
      stageDirectory=ExpandFileName[If[Length[arguments]>=4,arguments[[4]],arguments[[2]]]];
      If[!DirectoryQ[stageDirectory] && !StringQ[Quiet@Check[CreateDirectory[stageDirectory,CreateIntermediateDirectories->True],$Failed]],
        Print["Cannot create stage directory: ",stageDirectory];Exit[73]];
      input["NumericalCheck"]=Append[input["NumericalCheck"],
        "Backend"->Append[input["NumericalCheck"]["Backend"],"Workers"->workers]];
      result=CheckBareNumericalResult[input,"StageDirectory"->stageDirectory,"ParallelWorkers"->Min[2,workers]];
      If[FailureQ[result],Print[result];Exit[1]];
      Print["Numerical verification: ",result["Summary"]];
      Exit[If[TrueQ[result["Summary"]["Agreement"]],0,1]]];
    If[ExpressionForm[input]==="ExpansionStage",Print["The stage directory holds the completed ordered expansion"];Exit[0]];
    order=If[ExpressionForm[input]==="GraphStage",
      ObjectPart[input, "CalculationSpecification", 2, "LoopOrder"],input["Request"]["LoopOrder"]];
    arguments=Prepend[Drop[arguments,2],ToString[order]],
    order = If[Length[arguments] >= 1, OPMCQuarkDGLAPParseCount[ObjectPart[arguments, 1]], 2]];
  workers = If[Length[arguments] >= 2, OPMCQuarkDGLAPParseCount[ObjectPart[arguments, 2]], 4];
  If[Length[arguments]>3 || FailureQ[order] || FailureQ[workers] || workers<1,
    Print["Usage: QuarkDGLAP.wl [order>=0] [workers>=1] [stageDirectory]"]; Exit[64]];
  stageDirectory=OPMCQuarkDGLAPStageDirectory[order,
    If[Length[arguments]>=3,ObjectPart[arguments, 3],Automatic]];
  If[FailureQ[stageDirectory],Print[stageDirectory];Exit[73]];
  If[!resume,
  input = OPMCQuarkDGLAPGenerateGraphs[order,executables];
  If[FailureQ[input], Print[input]; Exit[1]];
  Print["Forward graphs: ", Length[ObjectPart[input, "ForwardGraphs"]],
    "  cuts: ", Length[ObjectPart[input, "CutGraphs"]]],
  Print["Resume from ",ExpressionForm[input],Sequence@@If[ExpressionForm[input]==="ReductionStage",
    {": ",Count[input["Outcomes"],o_/;MemberQ[{"Value","MasterCombination"},ObjectPart[o, 2, "Kind"]]]," completed, ",
      Count[input["Outcomes"],o_/;ObjectPart[o, 2, "Kind"]==="Remainder"]," remaining, ",
      Length[Lookup[input,"Collections",{}]]," pending shared operations"},{}]]];

  formDirectory = CreateDirectory[];
  kiraDirectory = CreateDirectory[];
  execution = <|
      "CliffordBackend" -> <|
        "Executable" -> executables["FORM"], "Flavor" -> "FORM",
        "JobDirectory" -> formDirectory|>,
      "IBPBackend" -> <|
        "Executable" -> executables["Kira"],
        "FermatExecutable" -> executables["Fermat"],
        "JobDirectory" -> kiraDirectory, "Parallel" -> 1|>|>;
  (* An item still running after this time keeps its input and is reported. *)
  itemSeconds = 3600;
  (* The staged runner persists its input before the first queue starts workers. *)
  result = WithCleanup[
    CalculateBareMatrixElement[input,
      KeyTake[execution, {"IBPBackend"}],
      "CliffordBackend" -> execution["CliffordBackend"],
      "StageDirectory" -> stageDirectory, "ParallelWorkers" -> workers,
      "ItemTimeSeconds" -> itemSeconds],
    DeleteDirectory[formDirectory, DeleteContents -> True];
    DeleteDirectory[kiraDirectory, DeleteContents -> True]];

  Print["Stage directory: ", stageDirectory];
  If[FailureQ[result],
    failure = If[ObjectPart[result, 1] === "StageReportsIncomplete", ObjectPart[result, 2, "Result"], result];
    Print["Failure: ", ObjectPart[failure, 1]];
    Which[
      ObjectPart[failure, 1] === "BareItemsFailed",
        Scan[Print["  ", #["Stage"], "  ", #["Sources"], "  ", #["Kind"],
          If[KeyExistsQ[#, "Item"], " " <> ToString[#["Collection"]] <> "." <> ToString[#["Item"]], ""], "  ", #["Method"], ": ",
          #["Failure"], "  (", #["File"], ")"] &, ObjectPart[failure, 2, "Failures"]],
      ExpressionForm[input] === "GraphStage",
        summary = BareCalculationFailureSummary[failure] /.
          (KeyValuePattern[{"SpaceName" -> name_}]?(RecordQ["AlgebraSpace"])) :> name;
        Print["Failure chain: ", summary["Chain"]];
        Scan[Print["Cut ", #["CutIndex"], " (QGRAF diagram ", #["QGRAFDiagramNumber"], "): ",
          InputForm[#["CutParticles"]]] &, summary["Cuts"]];
        Print["Innermost: ", summary["Innermost"]];
        Print["Innermost data: ", Short[InputForm[summary["InnermostData"]], 30]],
      True,
        Print[Short[InputForm[failure], 30]]];
    Exit[1],
    Print[ExpressionForm[result]];
    If[ExpressionForm[result]==="ReductionStage",
      Print["IBP master combinations: ",Length[result["Outcomes"]],
        "  Remaining integrals: ",Count[result["Outcomes"],o_/;ObjectPart[o, 2, "Kind"]==="Remainder"]];
      summary=result["MasterCatalog"];
      Print["Master catalog by loop count: ",
        GroupBy[summary["Families"],Length[ObjectPart[#["Problem"], 2, "LoopMomenta"]]&,
          <|"Families"->Length[#],"NetMasterEntries"->Total[Length/@Lookup[#,"Masters"]]|>&]],
      Print["Integrated outer integral groups: ",Count[result["Outcomes"],o_/;ObjectPart[o, 2, "Kind"]==="Value"],
        "  ordered expansion: ",FileNameJoin[{stageDirectory,"06-outer.wxf"}]]]
  ]
]
  ]
];
