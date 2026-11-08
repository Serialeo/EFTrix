(* Shared by the OPMC Examples: current-soft source, request, ordered limits and
   stage calls, with the DGLAP detector of the quark and gluon Examples. *)

Needs["EFTrix`"];
Needs["EFTrix`Physics`"];

ClearAll[
  OPMCHardScale,
  OPMCImpactParameter,
  OPMCImpactParameterDetector,
  OPMCDGLAPDetector,
  OPMCSourceEmissionRules,
  OPMCCurrentSoftSource,
  OPMCCurrentSoftSourceContract
];

(* Gluon-source additions. Existing quark-source declarations above and below
   are unchanged. The transverse building block is declared once for every
   detector. Its Wilson reference is the existing W_nbar direction n. *)
ClearAll[OPMCGluonBuildingBlock, OPMCGluonSourceEmissionRules,
  OPMCGluonCurrentSoftSource, OPMCGluonCurrentSoftSourceContract,
  OPMCGluonMeasuredProblem, OPMCGluonProblem, OPMCGluonSourcePresentation,
  OPMCGluonColorInsertion];

OPMCGluonBuildingBlock = TransverseGaugeSourceFactor["OPMC.G.Bperp",
  "OPMC.G.Bperp.rule", "NBarCollinearGluon", NVector, NBarVector, "Future", True];

(* The adjoint component is 2 Tr[t^a U B U^dagger]. Keeping its free a
   makes the trace normalization explicit even with symbolic C_F and N_c. *)
OPMCGluonColorInsertion = Module[{id="OPMC.G.Color",index,a,l,r},
  index[name_,space_,variance_] := <|"IndexLabel"->{id,name},"IndexSpace"->space,
    "Variance"->variance,"Scope"-><|"LocalScope"->{"SourceFactor",id}|>|>;
  a=index["AdjointColor",ColorAdjointSpace,"Up"];
  l=index["LeftColor",ColorFundamentalSpace,"Up"];
  r=index["RightColor",ColorFundamentalSpace,"Down"];
  <|"Factor"-><|"FactorID"->id,"SourceFactor"-><|"EmissionRuleIDs"->{"OPMC.G.Color.rule"},
    "Indices"-><|"AdjointColor"->a,"LeftColor"->l,"RightColor"->r|>,"IndexBindings"->{},
    "LeftEndpoints"->{<|"EndpointChannel"->"FundamentalColor","EndpointIndex"->l|>},
    "RightEndpoints"->{<|"EndpointChannel"->"FundamentalColor","EndpointIndex"->r|>}|>|>,
    "EmissionRules"->{<|"RuleID"->"OPMC.G.Color.rule","Emission"-><|
      "LineID"->id,"Multiplicity"->0,"PerturbativeOrderName"->"StrongCoupling",
      "PerturbativeOrderPerEmission"->1,"RaySlots"->{},
      "Kernel"-><|"Tensor"->"ColorGenerator","Indices"->{a,l,r},"Arguments"->{},
        "Properties"-><|"AlgebraRole"->"LieGenerator","AlgebraSpace"->ColorFundamentalSpace,
          "AdjointSpace"->ColorAdjointSpace,"GeneratorSlot"->1,"MatrixSlots"->{2,3}|>|>,
      "IndexBindings"->{},"PerturbativeOrder"-><|"StrongCoupling"->0|>,"EFTPowerShift"->0|>|>}|>
];

OPMCGluonSourceEmissionRules = Join[OPMCGluonColorInsertion["EmissionRules"],
  OPMCGluonBuildingBlock["EmissionRules"], {
  SemiInfiniteWilsonEmissionRule["OPMC.G.YbarDagger.rule", "OPMC.G.YbarDagger",
    "SoftGluon", NBarVector, "Future", False],
  SemiInfiniteWilsonEmissionRule["OPMC.G.Yn.rule", "OPMC.G.Yn",
    "SoftGluon", NVector, "Past", False],
  SemiInfiniteWilsonEmissionRule["OPMC.G.YnDagger.rule", "OPMC.G.YnDagger",
    "SoftGluon", NVector, "Past", True],
  SemiInfiniteWilsonEmissionRule["OPMC.G.Ybar.rule", "OPMC.G.Ybar",
    "SoftGluon", NBarVector, "Future", True]
}];

(* Matrix form of adjoint transport: U^{ba} t^a = U t^b U^dagger.
   New soft chains have ordinary matrix variances; quark rules are untouched. *)
OPMCGluonSourceEmissionRules = OPMCGluonSourceEmissionRules /.
  i : KeyValuePattern[{"IndexLabel" -> {line_String,"OperatorEndpoint","FundamentalColor","Right"},
    "IndexSpace" -> _,"Variance" -> _,"Scope" -> _}] :>
      Append[i,"Variance" -> "Down"];

OPMCGluonCurrentSoftSource = <|"OperatorID" -> "OPMC.G.O", "Definition" -> <|
  "Expression" -> <|"OrderedOperators" -> {
    OPMCGluonColorInsertion["Factor"],
    <|"LineID" -> "OPMC.G.YbarDagger", "Path" -> <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"OPMC.G.YbarDagger.rule"}|>|>,
    <|"LineID" -> "OPMC.G.Yn", "Path" -> <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"OPMC.G.Yn.rule"}|>|>,
    OPMCGluonBuildingBlock["Factor"],
    <|"LineID" -> "OPMC.G.YnDagger", "Path" -> <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"OPMC.G.YnDagger.rule"}|>|>,
    <|"LineID" -> "OPMC.G.Ybar", "Path" -> <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"OPMC.G.Ybar.rule"}|>|>
  }|>,
  "OpenIndices" -> <|
    "Lorentz" -> <|"FieldIndex" -> <|"SourceFactor" -> "OPMC.G.Bperp","IndexName" -> "Lorentz"|>,"Variance" -> "Down"|>,
    "Color" -> <|"FieldIndex" -> <|"SourceFactor" -> "OPMC.G.Color","IndexName" -> "AdjointColor"|>,"Variance" -> "Down"|>,
    "LeftColor" -> <|"FieldIndex" -> <|"SourceFactor" -> "OPMC.G.Color","IndexName" -> "LeftColor"|>,"Variance" -> "Down"|>,
    "RightColor" -> <|"FieldIndex" -> <|"Line" -> "OPMC.G.Ybar","Endpoint" -> "Right","Representation" -> "FundamentalColor"|>,"Variance" -> "Up"|>
  |>, "EFTPower" -> 0|>|>;

OPMCGluonCurrentSoftSourceContract[presentation_Association] := Module[
  {ref, metricContraction},
  ref[branch_,slot_] := <|"OpenIndex" -> branch,"Slot" -> slot|>;
  (* Every B_perp vertex obeys n.B_perp = nbar.B_perp = 0, so
     g_perp^(mu nu) B_perp_mu B_perp_nu = g^(mu nu) B_perp_mu B_perp_nu.
     The transverse polarization average -1/(D-2) is unchanged. *)
  metricContraction =
    <|"Tensor" -> "MetricTensor","Indices" -> {ref["T","Lorentz"],ref["AntiT","Lorentz"]},
      "Arguments" -> {},"Properties" -> <|"AlgebraRole" -> "Metric","TensorSpace" -> LorentzSpace|>|>;
  <|"ContractID" -> "OPMC.G.CurrentSoft","Insertions" -> <|
    "Presentation" -> presentation,
    "TInsertion" -> <|"InsertionID" -> "OPMC.G.T","Insertion" -> <|
      "Branch" -> "T","Position" -> 0,"Operator" -> OPMCGluonCurrentSoftSource|>|>,
    "AntiTInsertion" -> <|"InsertionID" -> "OPMC.G.AntiT","Insertion" -> <|
      "Branch" -> "AntiT","Position" -> 0,"Operator" -> OPMCGluonCurrentSoftSource,"Conjugate" -> True|>|>,
    "SourceEmissionRules" -> OPMCGluonSourceEmissionRules,
    "SourceMomentumMode" -> <|"RoutingID" -> "PositionSpace","Convention" -> <|
      "FourierSign" -> -1,"MomentumSpace" -> LorentzSpace|>|>,
    (* Each source contributes 2 Tr[t^a U B U^dagger]. 2Q converts the
       elementary vector cut normalization to the quark-source Born value. *)
    "SourceContraction" -> Inactive[Apply][Times, {
      -8 ScalarParameterExpression[OPMCHardScale]/((ColorCount^2-1)(SpacetimeDimension-2)),
      Inactive[Power][2 Pi,SpacetimeDimension-1],metricContraction,
      <|"Tensor" -> "ColorAdjointDelta","Indices" -> {ref["AntiT","Color"],ref["T","Color"]},
        "Arguments" -> {},"Properties" -> <|"AlgebraRole" -> "IdentityTensor","AlgebraSpace" -> ColorAdjointSpace,"MatrixSlots" -> {1,2}|>|>,
      <|"Tensor" -> "ColorFundamentalDelta","Indices" -> {ref["T","LeftColor"],ref["T","RightColor"]},
        "Arguments" -> {},"Properties" -> <|"AlgebraRole" -> "IdentityTensor","AlgebraSpace" -> ColorFundamentalSpace,"MatrixSlots" -> {1,2}|>|>,
      <|"Tensor" -> "ColorFundamentalDelta","Indices" -> {ref["AntiT","LeftColor"],ref["AntiT","RightColor"]},
        "Arguments" -> {},"Properties" -> <|"AlgebraRole" -> "IdentityTensor","AlgebraSpace" -> ColorFundamentalSpace,"MatrixSlots" -> {1,2}|>|>}],
    "StatisticsConvention" -> <|"ConventionID" -> "GluonCurrentSoftVacuum","Signs" -> <|
      "BranchOrder" -> {"AntiT","T"},"ExternalSourceOrder" -> {"T","AntiT"},"PairingCrossingFactor" -> 1|>|>,
    "RapidityRegulatorBinding" -> BecherBellAnalyticBinding|>|>
];

OPMCGluonMeasuredProblem[request_,measurement_Association,presentation_Association] :=
  Module[{problem,model,definition,parameters,parameter,declaration},
    problem=OPMCMeasuredProblem[request,measurement,presentation];
    model=problem["Model"];definition=model["Definition"];parameters=definition["Parameters"];
    parameter=parameters["FundamentalCasimir"];declaration=parameter["Declaration"];
    (* SU(N_c), already fixed by d_A=N_c^2-1 and T_F=1/2, written explicitly
       because both N_c and C_F occur in the exported mathematical objects. *)
    declaration=Append[declaration,"Assumptions" -> Append[declaration["Assumptions"],
      2 ColorCount FundamentalCasimir == ColorCount^2-1]];
    parameter=Append[parameter,"Declaration"->declaration];
    parameters=Append[parameters,"FundamentalCasimir"->parameter];
    definition=Append[definition,"Parameters"->parameters];
    model=Append[model,"Definition"->definition];
    Join[problem,<|"Model"->model,"SourceContract"->OPMCGluonCurrentSoftSourceContract[presentation]|>]
  ];
OPMCGluonProblem[request_,detector_,presentation_Association] :=
  OPMCGluonMeasuredProblem[request,detector[CalculationParameter[request,"OPMC.JL"]],presentation];
OPMCGluonSourcePresentation[label_String] := <|
  "Name" -> "OPMC gluon source with "<>label<>" detector", "TeX" -> "G_g",
  "Description" -> "Adjoint-color and transverse-polarization averaged gluon current-soft matrix element.",
  "Definitions" -> {"O_g^{\\mu,a}=\\mathcal B_{\\bar n\\perp}^{\\mu,b}\\mathcal Y_{\\bar n}^{\\dagger bc}\\mathcal Y_n^{ca}"}|>;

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

(* The Q-normalized detector sums xi^weight exp[-i b_E.q_E] over the collection,
   xi=(n.p)/Q and q_E=Q p_E/(n.p). The inherited Lorentz transverse dot
   product is minus the Euclidean one, giving the +i phase below. *)
OPMCImpactParameterDetector[measurementID_String, collection_, weight_, parameters_Association] :=
  <|"MeasurementID" -> measurementID, "Measurement" -> <|
    "Expression" -> <|"Collection" -> collection, "BoundParticle" -> CandidateParticle, "Reduction" -> Total, "Integrand" -> Inactive[Apply][Times, {
        Inactive[Power][Inactive[Apply][Times, {
            <|"Metric" -> LorentzSpace, "LeftVector" -> NVector, "RightVector" -> <|"ParticleMomentum" -> CandidateParticle|>|>,
            Inactive[Power][ScalarParameterExpression[OPMCHardScale], (-1)]}], weight],
        Inactive[Exp][Inactive[Apply][Times, {
          (I), ScalarParameterExpression[OPMCHardScale],
          <|"Metric" -> LorentzSpace, "LeftVector" -> OPMCImpactParameter, "RightVector" -> <|"ParticleMomentum" -> CandidateParticle|>|>,
          Inactive[Power][<|"Metric" -> LorentzSpace, "LeftVector" -> NVector, "RightVector" -> <|"ParticleMomentum" -> CandidateParticle|>|>, (-1)]}]]}]|>,
    "Parameters" -> Join[<|"HardScale" -> OPMCHardScale|>, parameters, <|"Position" -> OPMCImpactParameter|>]
  |>|>;

(* The DGLAP detector counts the selected particles with weight 2-D-JL. *)
OPMCDGLAPDetector[measurementID_String, particleCondition_, lorentzSpinParameter_] :=
  OPMCImpactParameterDetector[measurementID, <|"ParticleCondition" -> particleCondition|>,
    Inactive[Total][{(2 - SpacetimeDimension),
      Inactive[Apply][Times, {(-1), ScalarParameterExpression[lorentzSpinParameter]}]}],
    <|"LorentzSpin" -> lorentzSpinParameter|>];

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

OPMCCurrentSoftSourceContract[presentation_Association] := <|"ContractID" -> "OPMC.CurrentSoft", "Insertions" -> <|
  "Presentation" -> presentation,
  "TInsertion" -> <|"InsertionID" -> "OPMC.T", "Insertion" -> <|
    "Branch" -> "T", "Position" -> (0), "Operator" -> OPMCCurrentSoftSource|>|>,
  "AntiTInsertion" -> <|"InsertionID" -> "OPMC.AntiT", "Insertion" -> <|
    "Branch" -> "AntiT", "Position" -> (0),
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

(* Only the detector label changes between the two current-soft matrix elements. *)
ClearAll[OPMCDGLAPPresentation];
OPMCDGLAPPresentation[particleName_String, particleTeX_String] := <|
  "Name" -> "OPMC " <> particleName <> " current-soft joint matrix element",
  "TeX" -> "G_" <> particleTeX,
  "Description" -> "Colour-averaged vacuum matrix element of the beam-factorized current-soft operator and its conjugate, weighted by the impact-parameter " <> particleName <> " DGLAP detector.",
  "Definitions" -> {
    "O=\\bar\\xi_{\\bar n} W_{\\bar n} Y_{\\bar n}^{\\dagger} Y_n",
    "G_" <> particleTeX <> "=\\frac{1}{N_c}\\operatorname{Tr}_c\\langle 0|\\bar T\\, O^{\\dagger}\\,\\widetilde D_" <> particleTeX <> "(b)\\,T\\,O|0\\rangle"
  }
|>;

ClearAll[
  OPMCLorentzSpinParameter,
  OPMCDimensionRegulator,
  OPMCAnalyticRapidityRegulator,
  OPMCDimensionalEpsilon,
  OPMCRequest,
  OPMCProblem,
  OPMCMeasuredProblem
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
   fixed D; the Laurent series in epsilon with D = 4 - 2 epsilon; and the
   Taylor series in J_L about 2 - D of the remainder of those principal
   parts, through its declared order. *)
OPMCRequest[requestID_String, order_Integer?NonNegative] := <|"RequestID" -> requestID, "Specification" -> <|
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
      <|"Operation" -> "Laurent", "Parameter" -> "OPMC.JL", "Point" -> (2 - SpacetimeDimension), "Order" -> 1|>
    }
  |>|>;

OPMCRequest[_String, order_] := Failure[
  "NonNegativeOPMCLoopOrderRequired",
  <|"LoopOrder" -> HoldForm[order]|>
];

(* The soft sector and the zero-bin subtractions declared by the model's
   power counting are integrated over the full homogeneous region.
   Energy conservation bounds soft plus momenta only at
   k^+ ~ Q, which is n-bar-collinear scaling; it is not a leading-power
   constraint and is not declared.
   The transverse momentum of the whole current sector X_c vanishes: the
   detector phases w_r(b) carry every recoil and the source has no phase. *)
OPMCProblem[
  request : (KeyValuePattern[{"RequestID" -> _, "Specification" -> _Association}]?(RecordQ["CalculationRequest"])),
  detector_, presentation_Association
] := Module[{lorentzSpinParameter},
  lorentzSpinParameter = CalculationParameter[request, "OPMC.JL"];
  If[FailureQ[lorentzSpinParameter], Return[lorentzSpinParameter]];
  OPMCMeasuredProblem[request, detector[lorentzSpinParameter], presentation]
];

OPMCProblem[request_, _, _Association] := Failure[
  "InvalidOPMCRequest",
  <|"Request" -> HoldForm[request]|>
];

(* A detector without Lorentz spin enters the problem directly. *)
OPMCMeasuredProblem[request_, measurement_Association, presentation_Association] :=
  <|
    "Model" -> WithCutPolarizationReference[SCET2Model, NVector],
    "SourceContract" -> OPMCCurrentSoftSourceContract[presentation],
    "Request" -> request,
    "Measurement" -> measurement,
    "CutStateKinematics" -> <|"Kinematics" -> <|"Constraints" -> {
      <|"ConstraintID" -> "NBarCollinear", "MomentumConstraint" -> <|
        "Projection" -> <|"ProjectionDirection" -> NVector|>,
        "Target" -> ScalarParameterExpression[OPMCHardScale]|>|>,
      <|"ConstraintID" -> All, "MomentumConstraint" -> <|
        "Projection" -> <|"TransverseSpace" -> TransverseSpace|>, "Target" -> 0|>|>
    }|>|>,
    "CutScheme" -> PhysicalCutScheme["CurrentSoft",
      {"NBarCollinearQuarkCut", "NBarCollinearAntiQuarkCut",
        "NBarCollinearGluonCut", "SoftQuarkCut", "SoftAntiQuarkCut", "SoftGluonCut"}]
  |>;

(* Stage commands use the same declared problem and the production writers.
   A saved graph result is consumed directly; reporting never regenerates it. *)
ClearAll[OPMCParseCount,OPMCStageDirectory,
  OPMCGenerateGraphs,OPMCWriteStage,OPMCWriteOverview,
  OPMCNumericalPoint,OPMCCheckNumerically,OPMCRunExample];

OPMCParseCount[text_String] :=
  If[StringMatchQ[text,DigitCharacter..],FromDigits[text],Failure["NonNegativeIntegerArgumentRequired",<|"Value"->text|>]];

(* The directory is created when missing and never emptied: each stage the
   run writes replaces its old file and removes only the later stages it
   makes stale. *)
OPMCStageDirectory[exampleDirectory_String,order_Integer,path_:Automatic] := Module[{directory},
  directory=If[path===Automatic,
    FileNameJoin[{exampleDirectory,"Stages","Order"<>ToString[order]}],
    ExpandFileName[path]];
  If[DirectoryQ[directory] || StringQ[Quiet@Check[CreateDirectory[directory,CreateIntermediateDirectories->True],$Failed]],
    directory,Failure["StageDirectoryCreationFailed",<|"Directory"->directory|>]]
];

OPMCGenerateGraphs[problem_,request_,order_Integer,executables_Association] := Module[{qgrafDirectory,result},
  qgrafDirectory=CreateDirectory[];
  result=WithCleanup[
    GenerateMatrixElementGraphs[
      problem[request[order]],
      <|"Executable"->executables["QGRAF"],
        "JobDirectory"->qgrafDirectory|>],
    DeleteDirectory[qgrafDirectory,DeleteContents->True]];
  result
];

OPMCWriteStage[name_String,value_,writer_,reporter_,directory_String,links_Association] := Module[{written},
  written=writer[FileNameJoin[{directory,name<>".wxf"}],value];
  If[FailureQ[written],Return[written]];
  reporter[FileNameJoin[{directory,name<>".html"}],value,Sequence@@Normal[links]]
];

OPMCWriteOverview[value_,directory_String,links_List] :=
  WriteCalculationReport[FileNameJoin[{directory,"index.html"}],value,"StageReports"->links];

(* The numerical point is an explicit problem input. The impact parameter
   enters the measurement alone, so the point names the vector declared there;
   its transverse square uses the parent metric of the compiled geometry. *)
OPMCNumericalPoint[assembly_Association] := Module[{b,geometry,metric},
  geometry=assembly["Declarations"]["Geometry"];
  b=SelectFirst[Lookup[assembly["Presentation"]["Parameters"],"Expression"],KeyExistsQ[geometry["Vectors"],#]&];
  metric=geometry["Vectors"][b]["Metric"];
  metric=Lookup[geometry["Metrics"][metric],"ParentSpace",metric];
  {ScalarParameterExpression[OPMCHardScale]->1,StrongCoupling->1,ColorCount->3,
    FundamentalCasimir->4/3,RapidityScale->1,Dot[b,metric,b]->-1}
];

OPMCCheckNumerically[directory_String,workers_Integer:4] := Module[{assembly,analytic},
  assembly=ReadBareIntegralAssemblyResult[FileNameJoin[{directory,"02-assembly.wxf"}]];
  If[FailureQ[assembly],Return[assembly]];
  analytic=ReadBareOrderedExpansionResult[FileNameJoin[{directory,"06-outer.wxf"}]];
  If[FailureQ[analytic],Return[analytic]];
  CheckBareNumericalResult[assembly,analytic,OPMCNumericalPoint[assembly],
    <|"PythonExecutable"->Environment["EFTRIX_PYSECDEC_PYTHON"],"Workers"->workers,
      "RelativeError"->10^-4|>,
    "StageDirectory"->directory,"ParallelWorkers"->Min[2,workers],"RelativeTolerance"->10^-4]
];

(* Execute only when the calling Example is the command-line script. *)
OPMCRunExample[problem_,request_,scriptFile_String,exampleDirectory_String] :=
With[{scriptPosition = FirstPosition[$CommandLine, "-script"]},
  If[! MissingQ[scriptPosition] &&
      ExpandFileName[ObjectPart[$CommandLine, FirstArgument[scriptPosition] + 1]] === ExpandFileName[scriptFile],
Module[
  {arguments,order,workers,executables,formDirectory,kiraDirectory,
   input,result,summary,execution,stageDirectory,resume,written,
   graphLinks,failure},
  arguments = Drop[$CommandLine, FirstArgument[scriptPosition] + 1];
  executables = EFTrixRuntime`$Configuration["Executables"];
  graphLinks={<|"Title"->"Generated diagrams","URL"->"01-graphs.html"|>};

  If[arguments=!={} && FirstArgument[arguments]==="--numerical",
    If[Length[arguments]<2 || Length[arguments]>3,
      Print["Usage: ",FileNameTake[scriptFile]," --numerical stageDirectory [workers>=1]"];Exit[64]];
    workers=If[Length[arguments]>=3,OPMCParseCount[arguments[[3]]],4];
    If[FailureQ[workers] || workers<1,Print["A positive integer worker count is required"];Exit[64]];
    stageDirectory=ExpandFileName[arguments[[2]]];
    result=OPMCCheckNumerically[stageDirectory,workers];
    If[FailureQ[result],Print[result];Exit[1]];
    Print["Numerical verification: ",result["Summary"]];
    Exit[If[TrueQ[result["Summary"]["Agreement"]],0,1]]];

  If[arguments=!={} && FirstArgument[arguments]==="--graphs",
    If[Length[arguments]>3,Print["Usage: ",FileNameTake[scriptFile]," --graphs [order>=0] [stageDirectory]"];Exit[64]];
    order=If[Length[arguments]>=2,OPMCParseCount[ObjectPart[arguments, 2]],2];
    If[FailureQ[order],Print["A nonnegative integer loop order is required"];Exit[64]];
    stageDirectory=OPMCStageDirectory[exampleDirectory,order,
      If[Length[arguments]>=3,ObjectPart[arguments, 3],Automatic]];
    If[FailureQ[stageDirectory],Print[stageDirectory];Exit[73]];
    Print["Stage directory: ",stageDirectory];
    input=OPMCGenerateGraphs[problem,request,order,executables];
    If[FailureQ[input],Print[input];Exit[1]];
    written=OPMCWriteStage["01-graphs",input,WriteGraphGenerationResult,
      WriteGraphGenerationReport,stageDirectory,<|"OverviewReport"->"index.html"|>];
    If[FailureQ[written],Print[written];Exit[1]];
    written=SupersedeBareCalculationStages[stageDirectory,"01-graphs"];
    If[FailureQ[written],Print[written];Exit[1]];
    written=OPMCWriteOverview[input,stageDirectory,graphLinks];
    If[FailureQ[written],Print[written];Exit[1]];
    Print["Forward graphs: ",Length[ObjectPart[input, "ForwardGraphs"]],
      "  cuts: ",Length[ObjectPart[input, "CutGraphs"]]];
    Exit[0]];

  If[arguments=!={} && FirstArgument[arguments]==="--assembly",
    If[Length[arguments]<2 || Length[arguments]>4,
      Print["Usage: ",FileNameTake[scriptFile]," --assembly graphs.wxf [workers>=1] [stageDirectory]"];Exit[64]];
    input=ReadGraphGenerationResult[ExpandFileName[ObjectPart[arguments, 2]]];
    If[FailureQ[input],Print[input];Exit[1]];
    order=ObjectPart[input, "CalculationSpecification", 2, "LoopOrder"];
    workers=If[Length[arguments]>=3,OPMCParseCount[ObjectPart[arguments, 3]],4];
    If[FailureQ[workers] || workers<1,Print["A positive integer worker count is required"];Exit[64]];
    stageDirectory=OPMCStageDirectory[exampleDirectory,order,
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

  (* A calculation continues in its own stage directory. *)
  resume=Length[arguments]>=1 && FirstArgument[arguments]==="--resume";
  If[resume,
    If[Length[arguments]<2 || Length[arguments]>3,
      Print["Usage: ",FileNameTake[scriptFile]," --resume stageDirectory [workers>=1]"];Exit[64]];
    stageDirectory=ExpandFileName[ObjectPart[arguments, 2]];
    input=ReadBareCalculationStages[stageDirectory];
    If[FailureQ[input],Print[input];Exit[1]];
    If[ExpressionForm[input]==="NumericalCheckStage",
      workers=If[Length[arguments]>=3,OPMCParseCount[arguments[[3]]],4];
      If[FailureQ[workers] || workers<1,Print["A positive integer worker count is required"];Exit[64]];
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
    order = If[Length[arguments] >= 1, OPMCParseCount[ObjectPart[arguments, 1]], 2]];
  workers = If[Length[arguments] >= 2, OPMCParseCount[ObjectPart[arguments, 2]], 4];
  If[Length[arguments]>3 || FailureQ[order] || FailureQ[workers] || workers<1,
    Print["Usage: ",FileNameTake[scriptFile]," [order>=0] [workers>=1] [stageDirectory]"]; Exit[64]];
  If[!resume,
    stageDirectory=OPMCStageDirectory[exampleDirectory,order,
      If[Length[arguments]>=3,ObjectPart[arguments, 3],Automatic]];
    If[FailureQ[stageDirectory],Print[stageDirectory];Exit[73]]];
  If[!resume,
  input = OPMCGenerateGraphs[problem,request,order,executables];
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
  (* The staged runner persists its input before the first queue starts workers. *)
  result = WithCleanup[
    CalculateBareMatrixElement[input,
      KeyTake[execution, {"IBPBackend"}],
      "CliffordBackend" -> execution["CliffordBackend"],
      "StageDirectory" -> stageDirectory, "ParallelWorkers" -> workers],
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
