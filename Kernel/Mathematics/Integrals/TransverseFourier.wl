(* Single-vector angular Fourier mathematics and prescription-preserving local scalarization. Conditions are explicit arguments; no task-stage execution. *)

ClearAll[
  transverseFourierFailure,
  transverseFourierProduct,
  transverseFourierSum,
  transverseFourierNegative,
  transverseFourierOrthogonalityRules,
  transverseFourierReduceWitness,
  transverseFourierCharacterArgument,
  transverseFourierCombineTopLevelPhases,
  transverseFourierPhaseData,
  transverseFourierTermAdmission, transverseFourierTerm
];

transverseFourierFailure[tag_, data_Association : <||>] := Failure[tag, data];

transverseFourierProduct[factors_List] := Module[{flat},
  flat = DeleteCases[
    Flatten[Replace[factors, IRProduct[x_List] :> x, {1}], 1],
    IRScalar[1]
  ];
  Which[
    MemberQ[flat, IRScalar[0]], IRScalar[0],
    flat === {}, IRScalar[1],
    Length[flat] === 1, First[flat],
    True, IRProduct[flat]
  ]
];

transverseFourierSum[terms_List] := Module[{flat},
  flat = DeleteCases[
    Flatten[Replace[terms, IRSum[x_List] :> x, {1}], 1],
    IRScalar[0]
  ];
  Which[
    flat === {}, IRScalar[0],
    Length[flat] === 1, First[flat],
    True, IRSum[flat]
  ]
];

transverseFourierNegative[x_] := transverseFourierProduct[{IRScalar[-1], x}];

transverseFourierOrthogonalityRules[transverse_, directions_List] :=
  Flatten@Map[
    Function[direction,
      With[{fixedTransverse = transverse, fixedDirection = direction,
          fixedSpace = transverse[[2]]}, {
        HoldPattern[IRScalarProduct[fixedSpace, fixedTransverse, fixedDirection]] :>
          IRScalar[0],
        HoldPattern[IRScalarProduct[fixedSpace, fixedDirection, fixedTransverse]] :>
          IRScalar[0]
      }]
    ],
    directions
  ];


transverseFourierReduceWitness[
  expression_, transverse_, directions_List, parentSpace_, rules_List,
  selfRule_
] := Module[{normalized},
  normalized = transverseScalarNormalize[
    expression, {transverse}, directions, parentSpace, rules
  ];
  If[FailureQ[normalized], Return[normalized]];
  canonicalizeIR[normalized /. selfRule]
];

(* Scalar Fourier phases commute.  Combine only top-level multiplicative
   exponentials which depend on the active transverse vector.  Nested phases
   remain visible to the later structural checks and therefore cannot be
   silently absorbed.  Multiplicity is preserved: Exp[A] Exp[A] becomes
   Exp[2 A], not a de-duplicated phase. *)
transverseFourierCharacterArgument[phase_IRExp] := phase[[1]];
transverseFourierCharacterArgument[
  IRPower[IRExp[argument_], exponent_]
] := Module[{power = coefficientDomainToOrdinary[exponent]},
  If[IntegerQ[power], canonicalizeIR[IRProduct[{IRScalar[power], argument}]],
    Missing["NotFourierCharacter"]]
];
transverseFourierCharacterArgument[_] := Missing["NotFourierCharacter"];

transverseFourierCombineTopLevelPhases[term_, transverse_] := Module[
  {factors, positions, arguments, remaining, combinedArgument, combinedPhase},
  factors = If[
    Head[term] === IRProduct,
    flattenIRProductFactors[term[[1]]],
    {term}
  ];
  arguments = transverseFourierCharacterArgument /@ factors;
  positions = Select[Range[Length[factors]],
    ! MissingQ[arguments[[#]]] && ! FreeQ[arguments[[#]], transverse] &];
  If[positions === {}, Return[term]];
  remaining = Delete[factors, List /@ positions];
  combinedArgument = canonicalizeIR[IRSum[arguments[[positions]]]];
  combinedPhase = IRExp[combinedArgument];
  canonicalizeIR[IRProduct[Append[remaining, combinedPhase]]]
];

transverseFourierPhaseData[
  phase_IRExp, transverse_, metricFactor_, assumptions_List
] := Module[
  {argument, scalarProducts, scalarProduct, other, validation, positionSpace,
   positionSpaceData, coefficient, constant, euclideanCoefficient, ordinary,
   realQ},
  argument = phase[[1]];
  (* A radial invariant such as k_perp.k_perp may share an exponential
     with the linear Fourier character.  Identify the character from the
     explicit position vector rather than counting every scalar product that
     contains the active transverse vector.  Any remaining nonradial
     transverse dependence is rejected later, after the self scalar product
     has been mapped to the radial coordinate. *)
  scalarProducts = DeleteDuplicates@Cases[
    argument,
    sp_IRScalarProduct /;
      (SameQ[sp[[2]], transverse] && MatchQ[sp[[3]], _IRExternalVector] ||
       SameQ[sp[[3]], transverse] && MatchQ[sp[[2]], _IRExternalVector]) :> sp,
    Infinity
  ];
  If[Length[scalarProducts] =!= 1,
    Return[transverseFourierFailure[
      "SingleLinearTransverseFourierProductRequired",
      <|"Phase" -> HoldForm[phase], "ScalarProducts" -> scalarProducts|>
    ]]
  ];
  scalarProduct = First[scalarProducts];
  other = Which[
    SameQ[scalarProduct[[2]], transverse], scalarProduct[[3]],
    SameQ[scalarProduct[[3]], transverse], scalarProduct[[2]],
    True, Missing["NotFound"]
  ];
  If[! MatchQ[other, _IRExternalVector],
    Return[transverseFourierFailure[
      "FourierPositionVectorRequired",
      <|"ScalarProduct" -> HoldForm[scalarProduct]|>
    ]]
  ];
  validation = ValidateIRExternalVector[other];
  If[FailureQ[validation], Return[validation]];
  If[other[[3, "GeometricRole"]] =!= "Position" ||
      other[[3, "Domain"]] =!= Reals,
    Return[transverseFourierFailure[
      "RealPositionVectorRequired",
      <|"Position" -> HoldForm[other]|>
    ]]
  ];
  positionSpace = other[[2]];
  positionSpaceData = positionSpace[[2]];
  If[Lookup[positionSpaceData, "EuclideanNormFactor", Missing["NotSpecified"]] =!=
      metricFactor,
    Return[transverseFourierFailure[
      "FourierPositionMetricConventionMismatch",
      <|"PositionSpace" -> positionSpace|>
    ]]
  ];
  coefficient = phaseSpaceLinearCoefficient[argument, scalarProduct];
  If[coefficient === $Failed,
    Return[transverseFourierFailure[
      "NonlinearTransverseFourierPhase",
      <|"Phase" -> HoldForm[phase]|>
    ]]
  ];
  constant = canonicalizeIR@transverseFourierSum[{
    argument,
    transverseFourierNegative[
      transverseFourierProduct[{coefficient, scalarProduct}]
    ]
  }];
  (* The remainder may still contain rotational invariants of the active
     transverse vector.  Their radiality is proved by transverseFourierTerm
     with the same self-product rule used for the rest of the integrand. *)
  euclideanCoefficient = canonicalizeIR@transverseFourierProduct[{
    IRScalar[-I], coefficient, IRPower[metricFactor, IRScalar[-1]]
  }];
  ordinary = coefficientDomainToOrdinary[euclideanCoefficient];
  If[MissingQ[ordinary],
    Return[transverseFourierFailure[
      "FourierScaleCoefficientUnsupported",
      <|"Coefficient" -> HoldForm[euclideanCoefficient]|>
    ]]
  ];
  realQ = Quiet@Check[
    FullSimplify[
      Element[ordinary, Reals],
      Assumptions -> And @@ assumptions
    ],
    False
  ];
  If[! TrueQ[realQ],
    Return[transverseFourierFailure[
      "RealFourierScaleUnproven",
      <|"Coefficient" -> euclideanCoefficient, "Assumptions" -> assumptions|>
    ]]
  ];
  <|
    "Phase" -> phase,
    "Position" -> other,
    "PositionSpace" -> positionSpace,
    "LinearScalarProduct" -> scalarProduct,
    "ParentScalarCoefficient" -> coefficient,
    "EuclideanFourierCoefficient" -> euclideanCoefficient,
    "ConstantPhase" -> constant
  |>
];

transverseFourierTermAdmission[
  term_, transverse_, radial_, dimension_, parentSpace_, metricFactor_,
  assumptions_List
] := Module[
  {normalizedTerm, phases, phaseData, position, positionSpace, coefficient,
   scale, order, halfDimension, argument, angularKernel, selfRule, core,
   transformedCore, radialPhaseRemainder, constantFactor, zeroScaleAngularLimit},
  normalizedTerm = transverseFourierCombineTopLevelPhases[term, transverse];
  selfRule = With[
    {
      fixedTransverse = transverse,
      replacement = transverseFourierProduct[{
        IRPower[metricFactor, IRScalar[-1]],
        IRPower[radial, IRScalar[2]]
      }]
    },
    (sp : IRScalarProduct[_, _, _] /;
      SameQ[sp[[2]], fixedTransverse] &&
      SameQ[sp[[3]], fixedTransverse]) :> replacement
  ];
  (* Absence of an active Fourier variable is not a scaleless certificate.
     In particular, a disconnected dummy-momentum label must never turn an
     unevaluated contribution into zero at this angular-transform boundary. *)
  phases = Cases[
    normalizedTerm,
    phase_IRExp /; ! FreeQ[phase, transverse] :> phase,
    Infinity
  ];
  If[Length[phases] =!= 1,
    Return[transverseFourierFailure[
      "SingleTransverseFourierPhasePerTermRequired",
      <|
        "Term" -> HoldForm[term],
        "NormalizedTerm" -> HoldForm[normalizedTerm],
        "Phases" -> phases
      |>
    ]]
  ];
  phaseData = transverseFourierPhaseData[
    First[phases], transverse, metricFactor, assumptions
  ];
  If[FailureQ[phaseData], Return[phaseData]];
  position = phaseData["Position"];
  positionSpace = phaseData["PositionSpace"];
  If[Lookup[positionSpace[[2]], "ParentSpace", Missing["NotSpecified"]] =!= parentSpace,
    Return[transverseFourierFailure[
      "FourierPositionParentSpaceMismatch",
      <|"PositionSpace" -> positionSpace, "ParentSpace" -> parentSpace|>
    ]]
  ];
  coefficient = phaseData["EuclideanFourierCoefficient"];
  scale = transverseFourierProduct[{
    IRAbs[coefficient], IRTransverseRadius[position, positionSpace]
  }];
  halfDimension = transverseFourierProduct[{IRScalar[1/2], dimension}];
  order = transverseFourierSum[{halfDimension, IRScalar[-1]}];
  argument = transverseFourierProduct[{scale, radial}];
  core = normalizedTerm /. First[phases] -> IRScalar[1];
  transformedCore = core /. selfRule;
  If[! FreeQ[transformedCore, transverse],
    Return[transverseFourierFailure[
      "NonRadialTransverseDependence",
      <|
        "Term" -> HoldForm[term],
        "NormalizedTerm" -> HoldForm[normalizedTerm],
        "ResidualScalarProducts" -> DeleteDuplicates@Cases[
          transformedCore,
          sp_IRScalarProduct /; ! FreeQ[sp, transverse] :> sp,
          Infinity
        ],
        "ResidualTensorNames" -> DeleteDuplicates@Cases[
          transformedCore,
          tensor : IRTensor[name_, ___] /; ! FreeQ[tensor, transverse] :> name,
          Infinity
        ],
        "ResidualBareMomentumCount" -> Count[
          transformedCore,
          transverse,
          Infinity
        ],
        "ResidualDirectParents" -> Take[
          DeleteDuplicates@Cases[
            transformedCore,
            parent_ /; ! AtomQ[Unevaluated[parent]] &&
                MemberQ[List @@ Unevaluated[parent], transverse] :>
              HoldForm[parent],
            Infinity
          ],
          UpTo[5]
        ]
      |>
    ]]
  ];
  radialPhaseRemainder = canonicalizeIR[
    phaseData["ConstantPhase"] /. selfRule
  ];
  If[! FreeQ[radialPhaseRemainder, transverse],
    Return[transverseFourierFailure[
      "NonRadialTransverseFourierPhaseRemainder",
      <|
        "Phase" -> HoldForm[First[phases]],
        "Remainder" -> HoldForm[phaseData["ConstantPhase"]],
        "RadializedRemainder" -> HoldForm[radialPhaseRemainder]
      |>
    ]]
  ];
  constantFactor = If[
    SameQ[radialPhaseRemainder, IRScalar[0]],
    IRScalar[1],
    IRExp[radialPhaseRemainder]
  ];
  <|"PhaseData"->phaseData,"FourierScale"->scale,"BesselOrder"->order,
    "Argument"->argument,"HalfDimension"->halfDimension,
    "ConstantFactor"->constantFactor,"RadialCore"->transformedCore,
    "SelfScalarProductRule"->selfRule|>
];

transverseFourierTerm[admission_Association] := Module[
  {phaseData=admission["PhaseData"],scale=admission["FourierScale"],
   order=admission["BesselOrder"],argument=admission["Argument"],
   halfDimension=admission["HalfDimension"],constantFactor=admission["ConstantFactor"],
   transformedCore=admission["RadialCore"],selfRule=admission["SelfScalarProductRule"],
   angularKernel,zeroScaleAngularLimit},
  angularKernel = transverseFourierProduct[{
    IRPower[IRScalar[2 Pi], halfDimension],
    IRPower[
      argument,
      transverseFourierSum[{IRScalar[1], transverseFourierNegative[halfDimension]}]
    ],
    IRBesselJ[order, argument]
  }];
  zeroScaleAngularLimit = transverseFourierProduct[{
    IRScalar[2],
    IRPower[IRScalar[Pi], halfDimension],
    IRPower[IRGamma[halfDimension], IRScalar[-1]]
  }];
  <|
    "Expression" -> transverseFourierProduct[{
      constantFactor, angularKernel, transformedCore
    }],
    "PhaseData" -> phaseData,
    "FourierScale" -> scale,
    "BesselOrder" -> order,
    "AngularKernel" -> angularKernel,
    "ZeroScaleAngularLimit" -> zeroScaleAngularLimit,
    "SelfScalarProductRule" -> selfRule
  |>
];
