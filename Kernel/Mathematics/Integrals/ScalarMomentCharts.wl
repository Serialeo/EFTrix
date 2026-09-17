(* Common positive-ray charts for a finite sum of complete scalar integrals.
   Contributions are never discarded: cancellations occur only in the exact
   sum of coefficients after support bijections and Jacobians are proven. *)
ClearAll[scalarMomentCommonChart, scalarMomentCombinedIntervalData];

scalarMomentCommonChart[e_, x_Symbol, u_Symbol, scale_, assumptions_] := Module[
  {args, equation, solutions, f, inverse, jac, derivative, ends, mapped,
   ks, coefficients, regular, reconstructed, residuals, reconstructedSource,
   argumentEnds, finiteEnd, targetArgument},
  args = DeleteDuplicates[Cases[e, BesselK[_, z_] /; ! FreeQ[z, x] :> z, {0, Infinity}]];
  targetArgument = scale u;
  If[args === {}, f = u/(1+u); inverse = x/(1-x),
    equation = scalarMomentSimplify[First[args]/scale, assumptions && 0 < x < 1];
    If[! PolynomialQ[Numerator[Together[equation]], x] ||
        ! PolynomialQ[Denominator[Together[equation]], x] ||
        Max[Exponent[Numerator[Together[equation]], x],
          Exponent[Denominator[Together[equation]], x]] > 1,
      Return[scalarMomentFailure["ScalarMomentMobiusArgumentRequired"]]];
    (* Keep the range of the Bessel argument.  A bounded source is not a
       positive ray: normalize its exact finite range to a ray before taking
       coefficient sums, rather than extending the physical endpoint. *)
    argumentEnds = scalarMomentSimplify[{
      Limit[equation, x -> 0, Direction -> "FromAbove"],
      Limit[equation, x -> 1, Direction -> "FromBelow"]
    }, assumptions];
    finiteEnd = None;
    Which[
      MemberQ[{{0, Infinity}, {Infinity, 0}}, argumentEnds], Null,
      Length[argumentEnds] === 2 && Count[argumentEnds, 0] === 1 &&
          scalarMomentPositiveQ[Total[argumentEnds], assumptions],
        finiteEnd = Total[argumentEnds];
        targetArgument = scale finiteEnd u/(1+u);
        equation = Cancel[equation/(finiteEnd - equation)],
      True,
        Return[scalarMomentFailure["ScalarMomentBesselArgumentRangeUnsupported",
          <|"ArgumentEndpoints" -> argumentEnds|>]]
    ];
    solutions = Solve[equation == u, x];
    If[Length[solutions] =!= 1,
      Return[scalarMomentFailure["ScalarMomentUniqueChartRequired"]]];
    f = x /. First[solutions]; inverse = equation
  ];
  derivative = Cancel[D[f, u]];
  ends = {Limit[f, u -> 0, Direction -> "FromAbove"], Limit[f, u -> Infinity]};
  If[! MemberQ[{{0,1},{1,0}}, ends] ||
      ! TrueQ[scalarMomentSimplify[0 < f < 1, assumptions && u > 0]] ||
      ! TrueQ[scalarMomentSimplify[(inverse /. x -> f) == u, assumptions && u > 0]] ||
      ! TrueQ[scalarMomentSimplify[(f /. u -> inverse) == x, assumptions && 0 < x < 1]],
    Return[scalarMomentFailure["ScalarMomentOpenSupportBijectionUnproven",
      <|"Forward" -> f, "Inverse" -> inverse, "Endpoints" -> ends|>]]];
  jac = If[ends === {0,1}, derivative, -derivative];
  If[! scalarMomentPositiveQ[jac, assumptions && u > 0],
    Return[scalarMomentFailure["ScalarMomentPositiveJacobianRequired"]]];
  If[! AllTrue[args, TrueQ[scalarMomentSimplify[(# /. x -> f) == targetArgument,
        assumptions && u > 0]] &],
    Return[scalarMomentFailure["ScalarMomentCommonBesselArgumentRequired"]]];
  mapped = e /. x -> f;
  mapped = mapped /. (BesselK[n_, z_] /; ! FreeQ[z, u]) :> BesselK[n, targetArgument];
  ks = DeleteDuplicates[Cases[mapped, k_BesselK /; ! FreeQ[k, u] :> k, {0, Infinity}]];
  coefficients = (scalarMomentSimplify[Cancel[Together[jac Coefficient[Expand[mapped], #]]],
      assumptions && u > 0] &) /@ ks;
  regular = scalarMomentSimplify[Cancel[Together[jac (mapped /.
      Thread[ks -> ConstantArray[0, Length[ks]]])]], assumptions && u > 0];
  If[! FreeQ[coefficients, k_BesselK /; ! FreeQ[k, u]],
    Return[scalarMomentFailure["ScalarMomentBesselLinearityRequired"]]];
  reconstructed = regular + Total[MapThread[Times, {coefficients, ks}]];
  residuals = Join[
    (scalarMomentSimplify[Coefficient[Expand[jac mapped - reconstructed], #],
      assumptions && u > 0] &) /@ ks,
    {scalarMomentSimplify[(jac mapped - reconstructed) /.
      Thread[ks -> ConstantArray[0, Length[ks]]], assumptions && u > 0]}];
  If[! AllTrue[residuals, TrueQ[# === 0] &],
    Return[scalarMomentFailure["ScalarMomentChartKernelReconstructionFailed"]]];
  reconstructedSource = (reconstructed/jac) /. u -> inverse;
  <|"Forward" -> f, "Inverse" -> inverse, "Jacobian" -> jac,
    "MappedEndpoints" -> ends, "BesselArgument" -> targetArgument,
    "BesselKernels" -> ks,
    "Coefficients" -> coefficients, "RegularKernel" -> regular,
    "SourceReconstructionResiduals" -> residuals,
    "ReconstructedSourceKernel" -> reconstructedSource|>
];

scalarMomentCombinedIntervalData[expressions_List, variables_List, assumptions_] := Module[
  {u, scale, args, charts, kernels, coefficientSums, regular, combined, moments,
   besselSum, besselMoments, regularMoments, failure},
  If[expressions === {} || Length[expressions] =!= Length[variables],
    Return[scalarMomentFailure["ScalarMomentNonemptyMatchedInputsRequired"]]];
  args = Flatten[MapThread[Function[{e, x},
    Cases[e, BesselK[_, z_] /; ! FreeQ[z, x] :> (z /. x -> 1/2), {0, Infinity}]],
    {expressions, variables}], 1];
  scale = If[args === {}, 1, scalarMomentSimplify[First[args], assumptions]];
  If[! scalarMomentPositiveQ[scale, assumptions],
    Return[scalarMomentFailure["ScalarMomentPositiveCommonScaleRequired"]]];
  charts = MapThread[scalarMomentCommonChart[#1, #2, u, scale, assumptions] &,
    {expressions, variables}];
  If[AnyTrue[charts, FailureQ], Return[SelectFirst[charts, FailureQ]]];
  kernels = DeleteDuplicates[Flatten[Lookup[charts, "BesselKernels"], 1]];
  coefficientSums = Map[Function[k,
    scalarMomentSimplify[Total[Map[Function[c,
      Total[Pick[c["Coefficients"], SameQ[#, k] & /@ c["BesselKernels"]]]], charts]],
      assumptions && u > 0]], kernels];
  regular = Total[Lookup[charts, "RegularKernel"]];
  besselSum = Total[MapThread[Times, {coefficientSums, kernels}]];
  combined = regular + besselSum;
  (* Different exact source charts need not use the same regular-kernel
     coordinate convention.  Do not put their Bessel-free terms over a common
     denominator: this manufactures unrelated affine poles and unnecessarily
     promotes elementary Euler moments to Gauss functions.  Linearity and the
     individually recorded endpoint-local continuations permit their moments
     to be evaluated separately.  Bessel coefficients, in contrast, are summed
     in the common argument first, retaining all gauge-related cancellations. *)
  besselMoments = scalarMomentRayTerms[besselSum, u, assumptions];
  If[FailureQ[besselMoments], Return[besselMoments]];
  regularMoments = scalarMomentRayTerms[#, u, assumptions] & /@
    Lookup[charts, "RegularKernel"];
  failure = SelectFirst[regularMoments, FailureQ, None];
  If[FailureQ[failure], Return[failure]];
  moments = Join[Flatten[regularMoments, 1], besselMoments];
  If[! ListQ[moments] || ! AllTrue[moments,
      AssociationQ[#] && ContainsAll[Keys[#], {"Expression", "Method"}] &],
    Return[scalarMomentFailure["ScalarMomentEvaluationDidNotReturnExplicitRecords"]]];
  <|"Expression" -> scalarMomentSimplify[Total[Lookup[moments, "Expression", {}]], assumptions],
    "Moments" -> moments, "CommonScale" -> scale,
    "Charts" -> charts, "CombinedKernel" -> combined,
    "BesselKernels" -> kernels, "CombinedBesselCoefficients" -> coefficientSums,
    "Coordinate" -> u,
    "InitialConvergenceConditions" -> Lookup[moments, "InitialConvergenceCondition", {}],
    "EndpointLocalContinuation" -> "Each endpoint is continued from its own local convergence domain before addition; no common global strip is presumed."|>
      /. u -> scalarMomentIntegrationCoordinate
];
