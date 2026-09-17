(* Single-vector angular Fourier mathematics and prescription-preserving local scalarization. Conditions are explicit arguments; no task-stage execution. *)

ClearAll[
  transverseFourierFailure,
  transverseFourierProduct,
  transverseFourierSum,
  transverseFourierNegative,
  transverseFourierOrthogonalityRules,
  transverseFourierReduceWitness,
  transverseFourierPhaseData,
  transverseFourierTerm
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

transverseFourierPhaseData[
  phase_IRExp, transverse_, metricFactor_, assumptions_List
] := Module[
  {argument, scalarProducts, scalarProduct, other, validation, positionSpace,
   positionSpaceData, coefficient, constant, euclideanCoefficient, ordinary,
   realQ},
  argument = phase[[1]];
  scalarProducts = DeleteDuplicates@Cases[
    argument,
    sp_IRScalarProduct /; ! FreeQ[sp, transverse] :> sp,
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
  If[! FreeQ[constant, transverse],
    Return[transverseFourierFailure[
      "TransverseDependentFourierPhaseRemainder",
      <|"Phase" -> HoldForm[phase], "Remainder" -> HoldForm[constant]|>
    ]]
  ];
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

transverseFourierTerm[
  term_, transverse_, radial_, dimension_, parentSpace_, metricFactor_,
  assumptions_List
] := Module[
  {phases, phaseData, position, positionSpace, coefficient, scale, order,
   halfDimension, argument, angularKernel, selfRule, core, transformedCore,
   constantFactor, zeroScaleAngularLimit},
  phases = DeleteDuplicates@Cases[
    term,
    phase_IRExp /; ! FreeQ[phase, transverse] :> phase,
    Infinity
  ];
  If[Length[phases] =!= 1,
    Return[transverseFourierFailure[
      "SingleTransverseFourierPhasePerTermRequired",
      <|"Term" -> HoldForm[term], "Phases" -> phases|>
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
  core = term /. First[phases] -> IRScalar[1];
  transformedCore = core /. selfRule;
  If[! FreeQ[transformedCore, transverse],
    Return[transverseFourierFailure[
      "NonRadialTransverseDependence",
      <|
        "Term" -> HoldForm[term],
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
  constantFactor = If[
    SameQ[phaseData["ConstantPhase"], IRScalar[0]],
    IRScalar[1],
    IRExp[phaseData["ConstantPhase"]]
  ];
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
