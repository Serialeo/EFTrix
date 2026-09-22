(* Exact radial integration. Proof records live only while their transform is constructed. *)

ClearAll[
  radialBesselEvaluateAdmitted,radialBesselAdmission,radialBesselPrepare
];

DefineIntegralReduction["RadialBessel",<|
  "Input"->TransverseFourierReductionIR,"Target"->RadialBesselReductionIR,
  "Structure"-><|"RadialCount"->1|>,
  "Domain"->"A single nonnegative radial Hankel integral with radial-independent support and regulator factors; exact rational normal forms, Fourier-scale branches and convergence conditions are checked before each Bessel moment is integrated.",
  "Prepare"->radialBesselPrepare,"Prepared"->RadialBesselSourceIR,
  "Evaluate"->radialBesselEvaluateAdmitted|>];

radialBesselAdmission[source:TransverseFourierReductionIR[_,data_Association]] := Module[
  {validated,radialRecords,radialRecord,radial,expanded,monomials,terms},
  validated=ValidateTransverseFourierReductionIR[source];If[FailureQ[validated],Return[validated]];
  radialRecords=Select[data["Variables"],#["Role"]==="Radial"&];
  If[Length[radialRecords]=!=1 || radialRecords[[1,"Domain"]]=!="NonNegative" ||
      radialRecords[[1,"Dimension"]]=!=IRScalar[1],
    Return[radialBesselFailure["SingleNonNegativeRadialIntegrationRequired",<|"Variables"->data["Variables"]|>]]];
  radialRecord=First[radialRecords];radial=radialRecord["Variable"];
  If[!FreeQ[{data["SupportFactors"],data["RegulatorFactors"]},radial],
    Return[radialBesselFailure["RadialDependentSupportOrRegulatorWitnessUnsupported"]]];
  (* Exact additive normalization and theorem admission run once. No Hankel
     value is formed until the selected evaluator consumes these records. *)
  expanded=canonicalizeIR[algebraExpandProducts[data["Integral"][[3]]]];
  monomials=If[Head[expanded]===IRSum,expanded[[1]],{expanded}];
  monomials=Select[monomials,!radialBesselZeroMonomialQ[#]&];
  terms=radialBesselTermAdmission[#,radial,data["Assumptions"]]&/@monomials;
  If[AnyTrue[terms,FailureQ],Return[SelectFirst[terms,FailureQ]]];
  RadialBesselSourceIR[<|"Data"->KeyTake[data,{"Variables","Assumptions",
    "SupportFactors","RegulatorFactors","RegulatorParameters","ParameterAssumptions","BindingAssumptions"}],
    "RadialRecord"->radialRecord,"Terms"->terms|>]
];

radialBesselEvaluateAdmitted[RadialBesselSourceIR[prepared_Association]] := Module[
  {data=prepared["Data"],radialRecord=prepared["RadialRecord"],records,
   assumptions,termData,remainingRecords,targetExpression,
   supportFactors,regulatorFactors,branches,branchDomain},
  records=data["Variables"];assumptions=data["Assumptions"];
  termData=radialBesselEvaluateTerm/@prepared["Terms"];
  If[AnyTrue[termData, FailureQ],
    Return[SelectFirst[termData, FailureQ], Module]
  ];
  remainingRecords = DeleteCases[records, radialRecord];
  targetExpression = If[
    termData === {},
    IRScalar[0],
    radialBesselSum[Lookup[termData, "Expression"]]
  ];
  supportFactors = data["SupportFactors"];
  regulatorFactors = data["RegulatorFactors"];
  branches=If[termData==={}, {}, Join[
    Lookup[termData,"FourierScaleBranch"],
    DeleteDuplicates@Flatten[Lookup[Lookup[termData,"RationalNormalForm"],"BranchConditions"],1],
    DeleteDuplicates@Flatten[Lookup[Flatten[Lookup[termData,"PieceIntegrals"],1],"KinematicConditions"],1]]];
  branches=KeyTake[#,{"Condition","Expression"}]&/@branches;
  (* These are conditions over the remaining integration domain, not free
     assumptions on an unbound chart coordinate in the eventual result. *)
  branchDomain=With[{variables=(#["Variable"]&/@remainingRecords),
      domains=(#["Domain"]&/@remainingRecords),support=supportFactors,conditions=branches},
    Inactive[Function][variables,<|"Scope"->"RadialIntegrationDomain","Domains"->domains,"SupportFactors"->support,
      "BranchConditions"->conditions|>]];
  IntegralReductionValue[
    Join[KeyTake[data,{"RegulatorParameters","ParameterAssumptions","BindingAssumptions"}],
      <|"Expression"->targetExpression,"Variables"->remainingRecords,
        "SupportFactors"->supportFactors,"RegulatorFactors"->regulatorFactors,"Assumptions"->assumptions|>],
    <|"BranchConventions"->{branchDomain,
      "The exact Hankel/Bessel result is continued meromorphically in dimensional parameters after the common initial convergence domain and causal/contact-term identities have been proved; poles are retained."}|>]
];


radialBesselPrepare[source_TransverseFourierReductionIR,_Association] :=
  Replace[radialBesselAdmission[source],Failure[tag:("SingleNonNegativeRadialIntegrationRequired"|
    "RadialDependentSupportOrRegulatorWitnessUnsupported"|
    "SingleRadialBesselJRequired"|"LinearRadialBesselArgumentRequired"|
    "PositiveRadialFourierScaleUnproven"|"FourierAngularPowerRequired"|
    "FourierAngularPowerOrderMismatch"|"RadialPowerExponentUnsupported"|
    "EvenRadialPowerOffsetRequired"|"UnsupportedPrescribedRadialPoleFactor"|
    "HomogeneousRadialPoleRequired"|"EvenRationalRadialDependenceRequired"|
    "SingleAffineRadialPartialFractionDenominatorRequired"|
    "AffineRadialPartialFractionDenominatorRequired"|
    "RealNonzeroHomogeneousRadialPoleCoefficientUnproven"|
    "PrescribedRadialPoleRequiresRegularOrVanishingRationalKernel"|
    "MatchedOppositeHomogeneousPolePairRequired"|
    "OppositeHomogeneousPolePairRequiresRadialQuadraticZero"|
    "TooManyHomogeneousRadialPoleFactors"|"PositiveRadialAffineMassSquaredUnproven"|
    "CommonRadialConvergenceStripRequired"),details_Association] :>
      IntegralReductionNotApplicable[tag,details]];
