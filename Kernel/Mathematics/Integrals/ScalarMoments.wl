(* Exact positive-ray scalar moments. No process, graph, sector or loop-order
   dispatch is used. The normal form is certified by its logarithmic derivative
   and its value at a positive base point, not by PowerExpand.

   Mellin-Bessel formula: DLMF 10.43.19. For one affine factor insert the
   Mellin-Barnes representation of K, perform the Euler beta integral, and use
   gamma duplication. In the G convention of DLMF 16.17 the six gamma factors
   are Gamma[+/-nu/2+s], Gamma[(b-a)/2+s],
   Gamma[(b-a+1)/2+s], Gamma[a/2-s], Gamma[(a+1)/2-s].
   The prefactor is 2^(b-3)/(Pi Gamma[b]). Parameter continuation is explicit;
   ordinary convergence is not asserted at regulator poles. *)

ClearAll[scalarMomentFailure, scalarMomentSimplify, scalarMomentPositiveQ,
  scalarMomentCoefficientTerms, scalarMomentPowerData, scalarMomentValueData,
  scalarMomentBesselValue, scalarMomentLinearBesselData,
  scalarMomentRayTerms, scalarMomentIntervalData];

scalarMomentFailure[tag_, data_Association : <||>] := Failure[tag, data];
scalarMomentSimplify[e_, assumptions_] := Quiet[
  FullSimplify[e, Assumptions -> assumptions, TimeConstraint -> 8],
  FullSimplify::time
];
scalarMomentPositiveQ[e_, assumptions_] :=
  TrueQ[scalarMomentSimplify[e > 0, assumptions]];

(* Separate the rational numerator into monomials before extracting logarithmic
   residues. This avoids treating zeros of a polynomial numerator as branch
   points of a noninteger power. *)
scalarMomentCoefficientTerms[e_, u_Symbol] := Module[
  {factors, rationalFactors, remaining, rational, numerator, denominator, terms},
  factors = If[Head[e] === Times, List @@ e, {e}];
  rationalFactors = Select[factors,
    Function[f, With[{r = Together[f]},
      PolynomialQ[Numerator[r], u] && PolynomialQ[Denominator[r], u]]]];
  remaining = Times @@ Complement[factors, rationalFactors];
  rational = Cancel[Together[Times @@ rationalFactors]];
  numerator = Expand[Numerator[rational]];
  denominator = Denominator[rational];
  terms = If[Head[numerator] === Plus, List @@ numerator, {numerator}];
  (# remaining/denominator &) /@ terms
];

scalarMomentPowerData[f_, u_Symbol, assumptions_] := Module[
  {logDerivative, denominator, factors, roots, residues, reconstructedDerivative,
   power = 0, affine = {}, basis, coefficient, bases, residual},
  If[TrueQ[f === 0], Return[<|"Coefficient" -> 0, "Power" -> 0,
    "AffineFactors" -> {}, "ReconstructionResidual" -> 0|>]];
  bases = Cases[f, Power[base_, exponent_] /;
      ! FreeQ[base, u] && ! IntegerQ[exponent] :> base, {0, Infinity}];
  If[! AllTrue[bases, scalarMomentPositiveQ[#, assumptions && u > 0] &],
    Return[scalarMomentFailure["ScalarMomentPositivePowerBasesRequired",
      <|"Bases" -> bases|>]]];
  logDerivative = Cancel[Together[D[f, u]/f]];
  If[! PolynomialQ[Numerator[logDerivative], u] ||
      ! PolynomialQ[Denominator[logDerivative], u],
    Return[scalarMomentFailure["ScalarMomentRationalLogDerivativeRequired"]]];
  denominator = Denominator[logDerivative];
  factors = Select[Rest[FactorList[denominator]], ! FreeQ[First[#], u] &];
  If[! AllTrue[factors, Last[#] === 1 && Exponent[First[#], u] === 1 &],
    Return[scalarMomentFailure["ScalarMomentSimpleAffineLogPolesRequired",
      <|"Factors" -> factors|>]]];
  roots = (Cancel[-Coefficient[First[#], u, 0]/Coefficient[First[#], u, 1]] &) /@ factors;
  If[! AllTrue[roots, TrueQ[# === 0] || scalarMomentPositiveQ[-#, assumptions] &],
    Return[scalarMomentFailure["ScalarMomentPositiveRaySingularityUnsupported",
      <|"Roots" -> roots|>]]];
  residues = (Cancel[Cancel[(u - #) logDerivative] /. u -> #] &) /@ roots;
  reconstructedDerivative = Total[MapThread[#1/(u - #2) &, {residues, roots}]];
  If[Cancel[Together[logDerivative - reconstructedDerivative]] =!= 0 ||
      ! FreeQ[residues, u],
    Return[scalarMomentFailure["ScalarMomentLogDerivativeReconstructionFailed"]]];
  MapThread[Function[{r, p}, If[r === 0, power += p,
      AppendTo[affine, <|"Slope" -> Cancel[-1/r], "Power" -> p|>]]],
    {roots, residues}];
  affine = SortBy[affine, ToString[#Slope, InputForm] &];
  basis = u^power (Times @@ ((1 + #Slope u)^#Power & /@ affine));
  coefficient = scalarMomentSimplify[(f /. u -> 1)/(basis /. u -> 1), assumptions];
  If[! FreeQ[coefficient, Indeterminate | ComplexInfinity | _DirectedInfinity | u],
    Return[scalarMomentFailure["ScalarMomentFiniteBasePointRequired"]]];
  residual = scalarMomentSimplify[f - coefficient basis, assumptions && u > 0];
  If[! TrueQ[residual === 0],
    Return[scalarMomentFailure["ScalarMomentPowerReconstructionUnproven",
      <|"Residual" -> residual|>]]];
  <|"Coefficient" -> coefficient, "Power" -> Expand[power],
    "AffineFactors" -> affine, "ReconstructionResidual" -> 0,
    "LogDerivativeResidual" -> 0, "BasePoint" -> 1|>
];

scalarMomentBesselValue[a_, b_, nu_, z_] := If[
  IntegerQ[b] && b <= 0,
  Total[Table[Binomial[-b, k] 2^(a + k - 2) z^(-a - k)
    Gamma[(a + k + nu)/2] Gamma[(a + k - nu)/2], {k, 0, -b}]],
  2^(b - 3)/(Pi Gamma[b]) MeijerG[
    {{1 - a/2, (1 - a)/2}, {}},
    {{nu/2, -nu/2, (b - a)/2, (b - a + 1)/2}, {}}, z^2/4]
];

(* Extract an expression that is genuinely affine-linear in every active
   BesselK kernel.  Coefficient[...] alone is not a proof of linearity:
   e.g. the coefficient and constant projections of K[u]^2 are both zero.
   The exact reconstruction check is therefore the admission boundary used by
   every scalar-moment caller before any Bessel term can be discarded. *)
scalarMomentLinearBesselData[expression_, u_Symbol, assumptions_] := Module[
  {expanded, kernels, coefficients, regular, reconstructed, residual},
  expanded = Expand[expression];
  kernels = DeleteDuplicates[
    Cases[expanded, k_BesselK /; ! FreeQ[k, u] :> k, {0, Infinity}]
  ];
  coefficients = (
    scalarMomentSimplify[
      Cancel[Together[Coefficient[expanded, #]]],
      assumptions
    ] &
  ) /@ kernels;
  regular = scalarMomentSimplify[
    Cancel[Together[
      expanded /. Thread[kernels -> ConstantArray[0, Length[kernels]]]
    ]],
    assumptions
  ];
  reconstructed = regular + Total[MapThread[Times, {coefficients, kernels}]];
  residual = scalarMomentSimplify[
    Cancel[Together[expanded - reconstructed]],
    assumptions
  ];
  If[
    ! FreeQ[coefficients, k_BesselK /; ! FreeQ[k, u]] ||
      ! TrueQ[residual === 0],
    Return[scalarMomentFailure[
      "ScalarMomentBesselLinearityRequired",
      <|"Residual" -> residual|>
    ]]
  ];
  <|
    "Kernels" -> kernels,
    "Coefficients" -> coefficients,
    "RegularKernel" -> regular,
    "ReconstructedExpression" -> reconstructed
  |>
];

scalarMomentValueData[normal_Association, bessel_, assumptions_] := Module[
  {a = 1 + normal["Power"], affine = normal["AffineFactors"], c,
   slopes, powers, b, value, condition, method, nu, z, scale},
  c = normal["Coefficient"];
  If[TrueQ[c === 0], Return[<|"Expression" -> 0,
    "InitialConvergenceCondition" -> True, "Method" -> "ExactZero"|>]];
  slopes = Lookup[affine, "Slope", {}]; powers = Lookup[affine, "Power", {}];
  If[bessel =!= None,
    {nu, z} = bessel;
    If[! scalarMomentPositiveQ[z, assumptions] || Length[affine] > 1,
      Return[scalarMomentFailure["ScalarMomentSingleAffineBesselScopeRequired"]]];
    scale = If[affine === {}, 1, First[slopes]];
    b = If[affine === {}, 0, -First[powers]];
    value = c scale^(-a) scalarMomentBesselValue[a, b, nu, z/scale];
    condition = Re[a] > Abs[Re[nu]];
    method = If[affine === {}, "MellinBesselGamma", "EulerMellinBesselMeijerG"],
    Switch[Length[affine],
      0,
        If[TrueQ[a === 0],
          Return[scalarMomentFailure["ScalarMomentUnregulatedLogarithmicEndpoints"]]];
        (* Split at the positive base point before continuation. The two local
           integrals are 1/a for Re[a]>0 and -1/a for Re[a]<0. Their meromorphic
           continuations sum to zero; no common ordinary strip is asserted. *)
        Return[<|"Expression" -> 0, "InitialConvergenceCondition" -> None,
          "EndpointLocalConvergenceConditions" -> {Re[a] > 0, Re[a] < 0},
          "EndpointLocalValues" -> {c/a, -c/a}, "SplitPoint" -> 1,
          "Method" -> "EndpointLocalMellinCancellation", "PowerData" -> normal,
          "BesselData" -> None,
          "Continuation" -> "Continue both split integrals before adding; their exact meromorphic sum is zero. The regulator is not set to its singular center before this addition."|>],
      1,
        b = -First[powers];
        value = c First[slopes]^(-a) Gamma[a] Gamma[b-a]/Gamma[b];
        condition = Re[a] > 0 && Re[b-a] > 0; method = "EulerBeta",
      2,
        b = -Total[powers];
        value = c First[slopes]^(-a) Gamma[a] Gamma[b-a]
          Hypergeometric2F1Regularized[-Last[powers], a, b, 1-Last[slopes]/First[slopes]];
        condition = Re[a] > 0 && Re[b-a] > 0; method = "EulerGauss",
      _, Return[scalarMomentFailure["ScalarMomentAffineFactorCountOutsideScope"]]
    ]
  ];
  <|"Expression" -> value, "InitialConvergenceCondition" -> condition,
    "Method" -> method, "PowerData" -> normal, "BesselData" -> bessel,
    "Continuation" -> "Meromorphic continuation of the evaluated moment from its stated initial domain."|>
];

scalarMomentRayTerms[expression_, u_Symbol, assumptions_] := Module[
  {terms, result = {}, bessels, bessel, coefficient, pieces, normal, data,
   kernels, coefficients, regular, linear},
  linear = scalarMomentLinearBesselData[expression, u, assumptions && u > 0];
  If[FailureQ[linear], Return[linear]];
  kernels = linear["Kernels"];
  coefficients = linear["Coefficients"];
  regular = linear["RegularKernel"];
  regular = Expand[regular];
  terms = Join[If[regular === 0, {}, If[Head[regular] === Plus, List @@ regular, {regular}]],
    MapThread[Times, {coefficients, kernels}]];
  Catch[Do[
    bessels = DeleteDuplicates[Cases[term, k_BesselK /; ! FreeQ[k, u] :> k, {0, Infinity}]];
    If[Length[bessels] > 1, Throw[scalarMomentFailure["ScalarMomentSingleBesselTermRequired"]]];
    bessel = If[bessels === {}, None, First[bessels]];
    coefficient = If[bessel === None, term, Cancel[term/bessel]];
    If[! FreeQ[coefficient, k_BesselK /; ! FreeQ[k, u]],
      Throw[scalarMomentFailure["ScalarMomentBesselLinearityRequired"]]];
    If[bessel =!= None,
      bessel = {First[bessel], scalarMomentSimplify[Last[bessel]/u, assumptions && u > 0]};
      If[! FreeQ[bessel, u], Throw[scalarMomentFailure["ScalarMomentLinearBesselArgumentRequired"]]]];
    pieces = scalarMomentCoefficientTerms[coefficient, u];
    Do[normal = scalarMomentPowerData[piece, u, assumptions];
      If[FailureQ[normal], Throw[normal]];
      data = scalarMomentValueData[normal, bessel, assumptions];
      If[FailureQ[data], Throw[data]]; AppendTo[result, data], {piece, pieces}], {term, terms}]; result]
];

scalarMomentIntervalData[expression_, x_Symbol, assumptions_] := Module[
  {u, arguments, forward, inverse, mappedArguments, candidates, chosen,
   transformed, moments, reconstructed},
  arguments = DeleteDuplicates[Cases[expression, BesselK[_, z_] /; ! FreeQ[z, x] :> z, {0, Infinity}]];
  candidates = If[arguments === {}, {0}, {0, 1}];
  chosen = SelectFirst[candidates, Function[orientation,
    forward = If[orientation === 0, u/(1+u), 1/(1+u)];
    mappedArguments = scalarMomentSimplify[(# /. x -> forward)/u,
      assumptions && u > 0] & /@ arguments;
    AllTrue[mappedArguments, FreeQ[#, u] && scalarMomentPositiveQ[#, assumptions] &]], Missing["NotFound"]];
  If[MissingQ[chosen], Return[scalarMomentFailure["ScalarMomentProjectiveBesselChartRequired"]]];
  forward = If[chosen === 0, u/(1+u), 1/(1+u)];
  inverse = If[chosen === 0, x/(1-x), (1-x)/x];
  transformed = expression /. x -> forward;
  transformed = transformed /. k_BesselK :> With[
    {z = scalarMomentSimplify[Last[k]/u, assumptions && u > 0]}, BesselK[First[k], z u]];
  (* Simplify coefficients without asking the simplifier to transform Bessel functions. *)
  With[{ks = DeleteDuplicates[Cases[transformed, _BesselK, Infinity]]},
    transformed = Collect[transformed, ks, scalarMomentSimplify[#, assumptions && u > 0] &]];
  transformed = transformed/(1+u)^2;
  moments = scalarMomentRayTerms[transformed, u, assumptions];
  If[FailureQ[moments], Return[moments]];
  reconstructed = Total[Map[Function[m,
    With[{n = m["PowerData"], k = m["BesselData"]},
      n["Coefficient"] u^n["Power"] (Times @@ ((1+#Slope u)^#Power & /@ n["AffineFactors"]))
        If[k === None, 1, BesselK[First[k], Last[k] u]]]], Select[moments, #Method =!= "ExactZero" &]]];
  <|"Expression" -> Total[Lookup[moments, "Expression", {}]],
    "Moments" -> moments, "ProjectiveOrientation" -> chosen,
    "ReconstructedSourceKernel" -> (reconstructed (1+u)^2 /. u -> inverse),
    "InitialConvergenceConditions" -> Lookup[moments, "InitialConvergenceCondition", {}],
    "Domain" -> <|"Source" -> {0,1}, "Target" -> {0,Infinity},
      "Jacobian" -> "1/(1+u)^2", "OrientationAccountedFor" -> True|>|>
];
