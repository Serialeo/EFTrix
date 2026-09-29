(* OPMC quark DGLAP detector.
   This file only declares the detector measurement. It does not define a
   source, matrix element, perturbative contribution, integral, subtraction,
   or renormalization prescription. The Lorentz-spin value is taken from an
   IRScalarParameter so its Domain/Assumptions stay in the request contract. *)

Needs["EFTrix`"];
Needs["EFTrix`Physics`SCETII`"];

ClearAll[
  OPMCHardScale,
  OPMCImpactParameter,
  OPMCSquaredImpactParameter,
  OPMCQuarkDGLAPDetector
];

OPMCHardScale = ValidateIRScalarParameter@IRScalarParameter[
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
    "GeometricRole" -> "Position",
    "Domain" -> Reals,
    "MassDimension" -> -1,
    "Presentation" -> <|
      "TeX" -> "b_\\perp", "Name" -> "Transverse impact parameter"
    |>
  |>
];

OPMCSquaredImpactParameter = ValidateIRScalarParameter@IRScalarParameter[
  "OPMC.bSquared",
  <|
    "Expression" -> IRScalar[bSquared],
    "Domain" -> Reals,
    "Assumptions" -> {bSquared > 0},
    "MassDimension" -> -2,
    "Presentation" -> <|
      "TeX" -> "b_T^2",
      "Name" -> "Squared transverse impact parameter",
      "Definitions" -> {"b_T^2=-b_\\perp^2"}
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
