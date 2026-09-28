(* Scalar coordinates for a two-particle positive-energy cut. This is a
   change of integration variables, not a table of evaluated integrals.
   Virtualities and angular variables remain local native expressions. *)
ClearAll[ibpWithPositiveCutGeometry,ibpPositiveCutGeometry,ibpPositiveCutCoordinateData,
  ibpPositiveCutExpression,ibpPositiveCutAngularInput,ibpPositiveCutAngularDomain,
  ibpPositiveCutRieszParameters,ibpPositiveCutIntegralDomain,
  ibpPositiveCutCoordinates, ibpPositiveCutRieszData,
  ibpPositiveCutEuclideanData,
  ibpPositiveCutIntegralData, ibpConstantBoundaryRules];

(* Geometry depends on the active propagators and the actual anchor, not on
   their powers. The callback is local to one family operation and never
   escapes in prepared data, an IR, or a worker record. *)
ibpWithPositiveCutGeometry[problem_IBPReductionProblemIR, body_Function] := Module[
  {cache=<||>, coordinates, cut=Flatten@Position[problem[[2,"Cut"]],1]},
  coordinates[integral_IBPIntegralIR, replacements_List:{}] := Module[
    {powers=ibpIntegralEffectivePowers[integral,problem[[2]]], active, key, geometry},
    If[!AllTrue[powers[[cut]],IntegerQ[#] && #>0&],Return[None]];
    active=Select[Complement[Range[Length[powers]],cut],powers[[#]]=!=0&];
    key=With[{a=active,r=replacements},HoldComplete[a,r]];
    If[!KeyExistsQ[cache,key],AssociateTo[cache,key->ibpPositiveCutGeometry[problem,active,replacements]]];
    geometry=cache[key];
    If[geometry===None || FailureQ[geometry],geometry,ibpPositiveCutCoordinateData[geometry,powers]]
  ];
  WithCleanup[body[coordinates],Clear[cache,coordinates]]
];

ibpPositiveCutCoordinates[problem_IBPReductionProblemIR, integral_IBPIntegralIR,
    replacements_List:{}] := ibpWithPositiveCutGeometry[problem,
  Function[coordinates,coordinates[integral,replacements]]];

ibpPositiveCutCoordinateData[geometry_Association,powers_List] := Join[
  KeyDrop[geometry,{"CutIndices","NoncutIndices","CutScales","UncutPolynomials"}],
  <|"CutOrders"->(powers[[geometry["CutIndices"]]]-1),
    "CutNormalization"->Times@@MapThread[Power,{geometry["CutScales"],-powers[[geometry["CutIndices"]]]}],
    "UncutFactors"->Transpose[{geometry["UncutPolynomials"],powers[[geometry["NoncutIndices"]]]}]|>
];

ibpPositiveCutGeometry[problem_IBPReductionProblemIR, noncut_List,
    replacements_List] := Module[
  {data = problem[[2]], cut, loops, external, loop, q, total, scale,
   shift, s, scalar, gram, polynomials, coefficient, masses, cutScale, virtual,
   energy, radial, dimension, directions, uncutDirections, basis = {}, norms = {}, vector,
   norm, roots, angles, components, momentumRules, conditions,
   fixedVariables, sourceConditions, result},
  WithCleanup[
  loops = data["LoopMomenta"]; external = data["ExternalMomenta"];
  cut = Flatten@Position[data["Cut"], 1];
  If[Length[loops] =!= 1 || Length[cut] =!= 2 ||
      ! KeyExistsQ[data, "CutEnergyMomenta"], Return[None]];
  loop = First[loops];
  q = Expand[data["CutEnergyMomenta"][[cut]] /. replacements];
  total = Expand[Total[q]];
  scale = Coefficient[q[[1]], loop];
  shift = Expand[q[[1]] - scale loop];
  If[! FreeQ[{total, scale, shift}, loop] || scale === 0, Return[None]];
  scalar[a_, b_] := Together[Expand[a b] /. data["ScalarProducts"] /. replacements];
  s = scalar[total, total];
  If[s === 0 || ! FreeQ[s, Alternatives @@ Join[loops, external]], Return[None]];
  cutScale = (Together[Coefficient[data["Propagators"][[#]] /. replacements, loop, 2]/scale^2] &) /@ cut;
  If[MemberQ[cutScale, 0], Return[None]];
  masses = MapThread[Together[scalar[#1, #1] - #2/#3] &,
    {q, data["Propagators"][[cut]] /. replacements, cutScale}];
  If[! FreeQ[masses, Alternatives @@ Join[loops, external]], Return[None]];
  (* Shift the loop variable to the first positive-energy momentum. *)
  polynomials = Expand[Expand[data["Propagators"] /. replacements /.
    loop -> (loop - shift)/scale] /. data["ScalarProducts"] /. replacements];
  If[AnyTrue[data["Prescription"][[noncut]], # =!= 0 &], Return[None]];
  uncutDirections = Expand[Coefficient[polynomials[[noncut]], loop]];
  directions = DeleteCases[uncutDirections, 0];
  coefficient = DeleteDuplicates@Join[
    Flatten[Table[Last /@ CoefficientRules[Expand[v], external],
      {v, Join[{total, shift}, directions]}]],
    Flatten[Table[scalar[a, b], {a, external}, {b, external}]]];
  gram[a_, b_] := Together[scalar[total, a] scalar[total, b]/s - scalar[a, b]];
  (* Orthogonalize only directions actually present in the kernel. Degenerate
     directions disappear algebraically, including at a boundary anchor. *)
  Do[
    vector = direction;
    Do[vector = Together[vector - gram[vector, basis[[j]]]/norms[[j]] basis[[j]]],
      {j, Length[basis]}];
    norm = Together[gram[vector, vector]];
    If[norm =!= 0, AppendTo[basis, vector]; AppendTo[norms, norm]],
    {direction, directions}];
  dimension = data["Dimension"];
  (* Either algebraic square root defines a valid orientation of an axis on
     the full sphere. Check its square exactly; this use does not split any
     power in the integration kernel or change a propagator branch. *)
  roots = Function[n, With[{root = PowerExpand[Sqrt[n]]},
    If[Together[root^2 - n] === 0, root, Sqrt[n]]]] /@ norms;
  virtual = {Unique["EFTrix`Private`cutVirtuality$",{Temporary}], Unique["EFTrix`Private`cutVirtuality$",{Temporary}]};
  angles = Table[Unique["EFTrix`Private`cutAngle$",{Temporary}], Length[basis]];
  energy = (s + virtual[[1]] - virtual[[2]])/(2 Sqrt[s]);
  radial = Together[energy^2 - virtual[[1]]];
  components = Table[angles[[j]] Times @@ (Sqrt[1 - #^2] & /@ Take[angles, j - 1]),
    {j, Length[angles]}];
  momentumRules = Join[{loop^2 -> virtual[[1]]}, Table[
    loop e -> scalar[total, e] energy/Sqrt[s] - Sqrt[radial] Sum[
      gram[e, basis[[j]]]/roots[[j]] components[[j]], {j, Length[basis]}],
    {e, external}]];
  polynomials = Together /@ (Expand[polynomials] /. momentumRules);
  If[! FreeQ[polynomials, Alternatives @@ Join[loops, external]], Return[None]];
  fixedVariables = First /@ replacements;
  (* An algebraic anchor may lie outside the original parameter interval.
     Its new chart is derived from the original kernel above. Retain the
     unaffected assumptions, not conditions invalidated by fixing that
     coordinate (including the very coefficient that degenerates there). *)
  sourceConditions = Select[Lookup[data, "BranchConditions", {}],
    Function[condition, AllTrue[fixedVariables, FreeQ[condition, #] &]]];
  conditions = And @@ sourceConditions && s > 0 && And @@ (# > 0 & /@ norms) &&
    Element[Join[{scale}, coefficient], Reals] && scale != 0 && And @@ (# > 0 & /@ cutScale) &&
    And @@ (# >= 0 & /@ masses);
  result = <|"Coordinates" -> angles,
    "Domains" -> ConstantArray[{-1, 1}, Length[angles]],
    "Virtualities" -> virtual, "MassesSquared" -> masses,
    "CutIndices" -> cut, "NoncutIndices" -> noncut, "CutScales" -> cutScale,
    "Invariant" -> s, "Dimension" -> dimension, "Jacobian" -> Abs[scale]^-dimension,
    "ScaleFactors" -> Prepend[cutScale, scale],
    "MomentumCoefficients" -> Flatten[Last /@ CoefficientRules[Expand[#], external] & /@
      Prepend[directions, total]],
    "NonzeroDirections" -> And @@ (Function[direction,
      Or @@ (# != 0 & /@ (Last /@ CoefficientRules[Expand[direction], external]))] /@ directions),
    "KinematicSymbols" -> analyticExpressionScalarSymbols[Last /@ data["ScalarProducts"]],
    "RealityConditions" -> Element[Join[{scale}, coefficient], Reals],
    "UncutPolynomials" -> polynomials[[noncut]],
    "UncutProjections" -> (scalar[total, #] & /@ uncutDirections),
    "UncutDirectionSquares" -> (scalar[#, #] & /@ uncutDirections),
    "AngularConstants" -> (Together /@ (polynomials[[noncut]] /.
      Thread[virtual -> 0] /. Thread[angles -> 0])),
    "AngularGram" -> Table[Together[(scalar[total, a] scalar[total, b] -
      s scalar[a, b])/4], {a, uncutDirections}, {b, uncutDirections}],
    "Conditions" -> conditions,
    "Support" -> IRProduct[{IRPositiveEnergyTheta[total], IRTheta[IRScalar[s]]}]|>;
  If[Length[directions] === 1 && scalar[First[directions], First[directions]] === 0,
    AssociateTo[result, "NullProjection" -> scalar[total, First[directions]]]];
  result, Clear[scalar, gram]]
];

(* Construct the angular integrand only when that representation is consumed.
   Domain tests and Riesz conversion do not need this full expression. *)
ibpPositiveCutExpression[data_Association] := Module[
  {s=data["Invariant"],dimension=data["Dimension"],virtual=data["Virtualities"],
   angles=data["Coordinates"],energy,radial,angularMeasure},
  energy=(s+virtual[[1]]-virtual[[2]])/(2 Sqrt[s]);
  radial=Together[energy^2-virtual[[1]]];
  angularMeasure=2 Pi^((dimension-1-Length[angles])/2)/Gamma[(dimension-1-Length[angles])/2] *
    Times@@Table[(1-angles[[j]]^2)^((dimension-3-j)/2),{j,Length[angles]}];
  data["Jacobian"] radial^((dimension-3)/2)/(4 Sqrt[s]) angularMeasure *
    Times@@(First[#]^-Last[#]&/@data["UncutFactors"]) *
    HeavisideTheta[energy,Sqrt[s]-energy,radial]
];

ibpPositiveCutAngularInput[data_Association] := Join[
  KeyTake[data,{"Coordinates","Domains","Virtualities","MassesSquared","CutOrders",
    "CutNormalization","Support","Conditions"}],
  <|"Operation"->"CutIntegral","Expression"->ibpPositiveCutExpression[data]|>
];

(* The original simple-shell measure already has scalar angular coordinates.
   Establish its joint initial domain before passing that very integral to
   the symbolic engine. For real null directions with same-sign affine
   endpoints, Holder bounds the angular product by the total positive power.
   The large-D margin also controls the cone boundary and vertex. This is a
   property of the original pushforward; it requires neither a stereographic
   pole nor an auxiliary Euclidean loop integral. A ratio that varies with
   the external invariants enters strictly: its factor then has no zero on
   the closed sphere anywhere in the open domain, so no invariant-dependent
   zero surface lies inside it.

   Higher cut orders are distributions rather than Radon measures and must
   use the normalized cone family below, not this simple-shell bound. *)
ibpPositiveCutAngularDomain[data_Association] := Module[
  {dimension, powers, constants, gram, projections, ratios, indices,
   principalMinors, domain},
  If[data["MassesSquared"] =!= {0, 0} || data["CutOrders"] =!= {0, 0}, Return[None]];
  powers = Last /@ data["UncutFactors"];
  If[powers === {} || ! AllTrue[data["UncutDirectionSquares"], # === 0 &], Return[None]];
  dimension = data["Dimension"]; constants = data["AngularConstants"];
  gram = data["AngularGram"]; projections = data["UncutProjections"];
  If[MemberQ[projections, 0], Return[None]];
  ratios = Together /@ (constants/projections);
  If[! FreeQ[{data["ScaleFactors"], data["MomentumCoefficients"], dimension, powers},
      Alternatives @@ data["KinematicSymbols"]], Return[None]];
  indices = Range[Length[powers]];
  principalMinors = Together[Det[gram[[#, #]]]] & /@ Rest[Subsets[indices]];
  domain = data["RealityConditions"] && data["NonzeroDirections"] &&
    First[data["ScaleFactors"]] != 0 && And @@ (# > 0 & /@ Rest[data["ScaleFactors"]]) &&
    Element[ratios, Reals] && And @@ (If[FreeQ[#, Alternatives @@ data["KinematicSymbols"]],
      #^2 >= 1/4, #^2 > 1/4] & /@ ratios) &&
    (* Nonpositive integer powers are polynomial numerator factors. They
       are bounded on the compact sphere and create no angular poles; keep
       them in the actual kernel handed to the parameterization backend.
       The absolute-power margin also bounds their external scale degree. *)
    And @@ (If[IntegerQ[#] && # <= 0, True, Re[#] > 0] & /@ powers) &&
    Re[dimension] > 6 + Length[powers] + 2 Total[Abs[Re[#]] & /@ powers];
  <|"Conditions"->(data["Conditions"] && domain && And@@(#>=0&/@principalMinors)),
    "ConvergenceDomain"->domain|>
];

(* Choose a complete mathematical representation, not a formula for its
   value. No backend outcome participates in this selection. *)
ibpPositiveCutIntegralDomain[data_Association] := Module[{parameters},
  parameters=ibpPositiveCutRieszParameters[data];
  If[FailureQ[parameters],Return[parameters]];
  If[AssociationQ[parameters] && KeyExistsQ[parameters,"ConvergenceDomain"] &&
      !TrueQ[FullSimplify[Not[parameters["ConvergenceDomain"]],Assumptions->data["Conditions"]]],
    Return[KeyTake[parameters,{"ConvergenceDomain"}]]];
  ibpPositiveCutAngularDomain[data]
];

ibpPositiveCutIntegralData[data_Association, packages_Association] := Module[{parameters,input,euclidean},
  parameters=ibpPositiveCutRieszParameters[data];
  If[FailureQ[parameters],Return[parameters]];
  If[AssociationQ[parameters] && KeyExistsQ[parameters,"ConvergenceDomain"] &&
      !TrueQ[FullSimplify[Not[parameters["ConvergenceDomain"]],Assumptions->data["Conditions"]]],
    Return[ibpPositiveCutRieszData[data,parameters]]];
  input=ibpPositiveCutAngularDomain[data];
  If[input===None || FailureQ[input],Return[input]];
  If[KeyExistsQ[packages,"FeynCalc"],
    euclidean=ibpPositiveCutEuclideanData[data,input];
    If[FailureQ[euclidean],Return[euclidean]];
    If[AssociationQ[euclidean],Return[euclidean]]];
  Join[ibpPositiveCutAngularInput[data],input]
];

(* Stereographic coordinates convert the FULL simple-shell sphere measure
   into an ordinary Euclidean loop measure. A vanishing affine sphere factor
   selects the pole algebraically: A_j^2=G_jj. With n_parallel=(1-k^2)/(1+k^2),
   its numerator is 2 A_j, and every other factor has numerator
   A_i+B_i+(A_i-B_i) k^2+2 b_perp_i.k, B_i=G_ij/A_j.
   No angular integral is evaluated here. FeynCalc receives the resulting
   quadratic denominators, their exact powers and their Euclidean Gram.
   The initial joint domain is inherited from the original shell integral. *)
ibpPositiveCutEuclideanData[data_Association, angular_Association] := Module[
  {constants, gram, powers, poles, pole, longitudinal, leading, indices,
   constantIndices, loop, external, scalarProducts, masses, dimension, prefactor,
   propagators, conditions},
  constants = data["AngularConstants"]; gram = data["AngularGram"];
  powers = Last /@ data["UncutFactors"];
  poles = Select[Range[Length[powers]], constants[[#]] =!= 0 &&
    Together[constants[[#]]^2 - gram[[#, #]]] === 0 &];
  If[poles === {}, Return[None]];
  pole = First[poles];
  longitudinal = Together /@ (gram[[All, pole]]/constants[[pole]]);
  leading = Together /@ (constants - longitudinal);
  constantIndices = Flatten@Position[leading, 0];
  If[! AllTrue[constantIndices, Function[i,
      AllTrue[Range[Length[powers]],
        Together[gram[[i, #]] - longitudinal[[i]] longitudinal[[#]]] === 0 &]]],
    Return[None]];
  indices = Complement[Range[Length[powers]], constantIndices];
  loop = Unique["EFTrix`Private`stereographicLoop$",{Temporary}];
  external = Table[Unique["EFTrix`Private`stereographicDirection$",{Temporary}], Length[indices]];
  scalarProducts = Flatten[Table[external[[i]] external[[j]] ->
    Together[(gram[[indices[[i]], indices[[j]]]] -
      longitudinal[[indices[[i]]]] longitudinal[[indices[[j]]]])/
        (leading[[indices[[i]]]] leading[[indices[[j]]]])],
    {i, Length[indices]}, {j, i, Length[indices]}]];
  propagators = Prepend[MapThread[loop^2 + 2 loop #2 +
    Together[(constants[[#1]] + longitudinal[[#1]])/leading[[#1]]] &,
      {indices, external}], 1 + loop^2];
  masses = Together[(constants[[#]]^2 - gram[[#, #]])/leading[[#]]^2] & /@ indices;
  dimension = data["Dimension"] - 2;
  conditions = angular["Conditions"] && And @@ (# != 0 & /@ leading[[indices]]) &&
    And @@ (# >= 0 & /@ masses) && Re[dimension - Total[powers]] > 0;
  (* Normalized quadratic factors are nonnegative on the real Euclidean
     domain. Extract their signed leading constants without splitting any
     principal power of a signed quantity. The sphere conformal Jacobian
     combines with the exact two-body radial measure to give the factor 1/2. *)
  prefactor = data["CutNormalization"] data["Jacobian"] *
    data["Invariant"]^((data["Dimension"] - 4)/2)/2 *
    Times @@ ((2 constants[[#]])^-powers[[#]] & /@ constantIndices) *
    Times @@ (leading[[#]]^-powers[[#]] & /@ indices);
  <|"Operation" -> "FeynmanIntegral", "Euclidean" -> True,
    "Propagators" -> propagators,
    "Powers" -> Prepend[powers[[indices]], dimension - Total[powers]],
    "LoopMomenta" -> {loop}, "ExternalMomenta" -> external,
    "ScalarProducts" -> scalarProducts, "Dimension" -> dimension,
    "Prescription" -> ConstantArray[1, Length[propagators]],
    "Conditions" -> conditions, "Prefactor" -> prefactor,
    "Support" -> data["Support"], "ConvergenceDomain" -> angular["ConvergenceDomain"]|>
];

(* A massless cut is a special value of the normalized future-cone power
   theta(q^0) (q^2)_+^(lambda-1)/Gamma[lambda]. Construct that original
   distribution before specializing lambda; no threshold term is inferred
   from a value on s>0. For kernels with at most one angular direction a
   light-front coordinate replaces the angle by t. With u=q1^2, v=q2^2,
   kT^2=t(1-t)s-(1-t)u-tv. The substitutions below map its full positive
   cone domain to a unit cube. Integrate and Limit, not a table of Gamma
   values, evaluate this representation in the external symbolic process.

   The return value is local mathematical input. Its support and joint
   distributional continuation must accompany any subsequently built master. *)
ibpPositiveCutRieszParameters[data_Association] := Module[
  {s, dimension, virtual, t, energy, radial, factors, conditions,
   replacements, powers, endpoints, constants,
   continuation, orders, result, ratios, cutDegree, globalConditions, polynomial, monomials, variables},
  If[data["MassesSquared"] =!= {0, 0} || Length[data["Coordinates"]] > 1,
    Return[None]];
  s = data["Invariant"]; dimension = data["Dimension"];
  virtual = data["Virtualities"]; orders = data["CutOrders"];
  t = Unique["EFTrix`Private`coneFraction$",{Temporary}];
  energy = (s + virtual[[1]] - virtual[[2]])/(2 Sqrt[s]);
  radial = Together[energy^2 - virtual[[1]]];
  replacements = If[data["Coordinates"] === {}, {},
    {First[data["Coordinates"]] -> (energy - t Sqrt[s])/Sqrt[radial]}];
  (* On this affine chart the radial square roots cancel algebraically.
     Collect in the actual virtualities/fraction first, and simplify only
     their scalar coefficients in the original kinematic domain. Passing
     fresh coordinate symbols to FullSimplify would retain them in its
     process-wide transformation cache even after the local input is gone. *)
  variables=Prepend[virtual,t];
  factors=Table[
    polynomial=Cancel[Together[factor[[1]]/.replacements]];
    If[!PolynomialQ[polynomial,variables],Return[None,Module]];
    monomials=CoefficientRules[polynomial,variables];
    {Total[Function[term,
       FullSimplify[Last[term],Assumptions->data["Conditions"]] *
         Times@@MapThread[Power,{variables,First[term]}]]/@monomials],factor[[2]]},
    {factor,data["UncutFactors"]}];
  (* This light-front chart integrates the remaining transverse sphere only
     when the actual kernel is independent of it and of the virtualities.
     Affine factors have no interior zero exactly when their real endpoint
     values have the same sign. Endpoint zeros remain in the integral. *)
  If[! FreeQ[factors, Alternatives @@ virtual] ||
      ! AllTrue[factors, PolynomialQ[First[#], t] && Exponent[First[#], t] <= 1 &],
    Return[None]];
  endpoints = ({First[#] /. t -> 0, First[#] /. t -> 1} &) /@ factors;
  conditions = data["Conditions"] && And @@ Map[
    Element[#, Reals] && Times @@ # >= 0 && Or @@ (# != 0 & /@ #) &, endpoints];
  (* On this chart an affine factor divided by a nonzero endpoint is strictly
     positive in the open interval. Extract only that positive shape from its
     signed constant: (c h)^p=c^p h^p for h>0, including c<0 on the principal
     branch. This leaves every possible phase in the original constant c. *)
  constants = If[First[#] === 0, Last[#], First[#]] & /@ endpoints;
  conditions = conditions && And @@ (# != 0 & /@ constants);
  factors = MapThread[{Collect[Together[First[#1]/#2], t, Cancel], Last[#1]} &,
    {factors, constants}];
  powers = Last /@ factors;
  (* A common large-D domain makes the analytic continuation regular at the
     requested cut indices. The cube integral itself is evaluated only for
     Re[lambda]>0, before specialization. The strict margin also controls the
     s threshold on this chart; global P-dependent zeros need their own joint
     distributional continuation when constructing a completed master. *)
  continuation = conditions && Re[dimension] >
    2 (Total[orders + 1] + Total[Abs[Re[#]] & /@ powers]);
  result=<|"Fraction"->t,"Factors"->factors,"Constants"->constants,
    "Powers"->powers,"ContinuationConditions"->continuation|>;
  (* For one null projection, strictly nonzero same-sign endpoints make the
     angular factor bounded above and below on compact parameter subsets.
     Ratios independent of external invariants exclude arbitrary P-only
     zero surfaces. In the domain below the original cone pushforward and
     its lambda continuation are locally uniformly integrable also at
     P.n=0, s=0 and P=0. This is a domain of the joint distribution, not an
     inference from the final pointwise answer. The angular/Gamma measure
     above supplies its dimensionally continued definition for complex D.
     Keep a conservative negative-power margin for multiplication by the
     finite-order cut distributions before continuing physical exponents. *)
  cutDegree = Total[orders + 1];
  (* The cut scales and the momentum map must be independent of P. For
     example a cut scaled by s, or a null axis scaled by s^-2, changes the
     threshold degree and is not covered by the bound below. Retain all
     real/positive scale assumptions used in the original coordinate map;
     these do not become analytic continuation in a cut's sign. *)
  If[! FreeQ[{data["ScaleFactors"], data["MomentumCoefficients"], dimension, powers},
      Alternatives @@ data["KinematicSymbols"]], Return[result]];
  globalConditions = data["RealityConditions"] &&
    First[data["ScaleFactors"]] != 0 && And @@ (# > 0 & /@ Rest[data["ScaleFactors"]]);
  If[endpoints === {},
    AssociateTo[result, "ConvergenceDomain" ->
      (globalConditions && Re[dimension] > 2 cutDegree)],
    If[Length[endpoints] === 1 && KeyExistsQ[data, "NullProjection"],
      ratios = Together /@ (First[endpoints]/data["NullProjection"]);
      If[FreeQ[{ratios, data["Jacobian"], data["CutNormalization"]},
          Alternatives @@ data["KinematicSymbols"]],
        AssociateTo[result, "ConvergenceDomain" ->
          (globalConditions && Element[ratios, Reals] && Times @@ ratios > 0 &&
           Re[First[powers]] < -cutDegree &&
           Re[dimension] > 2 (cutDegree + Abs[Re[First[powers]]]))]]]];
  result
];

ibpPositiveCutRieszData[data_Association] := Module[{parameters=ibpPositiveCutRieszParameters[data]},
  If[parameters===None || FailureQ[parameters],parameters,ibpPositiveCutRieszData[data,parameters]]
];

ibpPositiveCutRieszData[data_Association,parameters_Association] := Module[
  {s=data["Invariant"],dimension=data["Dimension"],orders=data["CutOrders"],
   t=parameters["Fraction"],factors=parameters["Factors"],constants=parameters["Constants"],
   powers=parameters["Powers"],z,lambda,kernel},
  z=Table[Unique["EFTrix`Private`coneCoordinate$",{Temporary}],2];
  lambda=Table[Unique["EFTrix`Private`conePower$",{Temporary}],2];
  kernel=data["Jacobian"] Pi^(dimension/2-1)/(2 Gamma[dimension/2-1]) *
    s^(dimension/2+Total[lambda]-2) *
    t^(dimension/2+lambda[[1]]-2) (1-t)^(dimension/2+lambda[[2]]-2) *
    z[[1]]^(lambda[[1]]-1) (1-z[[1]])^(dimension/2+lambda[[2]]-2) *
    z[[2]]^(lambda[[2]]-1) (1-z[[2]])^(dimension/2-2) / Times@@(Gamma/@lambda) *
    Times@@MapThread[#1^-#2&,{constants,powers}] * Times@@(First[#]^-Last[#]&/@factors);
  Join[<|"Operation"->"RieszCutIntegral","Expression"->kernel,
    "Coordinates"->Prepend[z,t],"Domains"->ConstantArray[{0,1},3],
    "Specializations"->Thread[lambda->-orders],
    "Prefactor"->data["CutNormalization"] (-1)^Total[orders]/Times@@(Factorial/@orders),
    "Conditions"->(parameters["ContinuationConditions"] && And@@(Re[#]>0&/@lambda)),
    "ContinuationConditions"->parameters["ContinuationConditions"],"Support"->data["Support"]|>,
    KeyTake[parameters,{"ConvergenceDomain"}]]
];

(* Find anchors by asking Solve where a loop-dependent coefficient vanishes.
   Only explicit parameters independent of the Gram matrix and all powers are
   varied. No detector variable, family label, or known anchor is named. *)
ibpConstantBoundaryRules[problem_IBPReductionProblemIR, masters_List] := Module[
  {data = problem[[2]], momenta, powers, variables, candidates = {}, coefficients, solved},
  momenta = Join[data["LoopMomenta"], data["ExternalMomenta"]];
  powers = ibpIntegralEffectivePowers[#, data] & /@ masters;
  variables = Select[data["Parameters"], ! FreeQ[data["Propagators"], #] &&
    FreeQ[{Last /@ data["ScalarProducts"], powers, data["CutEnergyMomenta"]}, #] &];
  Do[
    If[data["Cut"][[i]] =!= 0 || AllTrue[powers, #[[i]] === 0 &], Continue[]];
    coefficients = Last /@ Select[CoefficientRules[Expand[data["Propagators"][[i]]], momenta],
      Total[Take[First[#], Length[data["LoopMomenta"]]]] > 0 &];
    If[coefficients === {}, Continue[]];
    Do[
      solved = Quiet@Solve[Thread[coefficients == 0], variable];
      If[MatchQ[solved, {{_Rule} ..}], candidates = Join[candidates, Flatten[solved, 1]]],
      {variable, variables}],
    {i, Length[data["Propagators"]]}];
  DeleteDuplicates[candidates]
];
