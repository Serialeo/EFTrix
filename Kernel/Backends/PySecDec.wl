(* Independent numerical evaluation of a sum of stage-02 mathematical
   integrals in the ordered limits of a request. Only the integrals, the
   declared ordered limits and an explicit numerical point cross this
   boundary; no EFTrix family projection, reduction, master integral or outer
   integration is consumed. Each integral becomes a sum of parameter
   integrals over unit cubes whose integrands are products of polynomial
   powers:
     cut massless particles: light-cone fractions along the declared future
       directions and angle vectors v = p_perp/(n.p); the on-shell condition
       fixes the other light-cone component. The angle vectors and the
       origin, as far as they are free, are the vertices of a segment or a
       triangle, integrated over its scale and its side lengths (the Ravi
       sides a_i+a_j of a triangle), so that every pair invariant
       alpha_i alpha_j |v_i-v_j|^2 vanishes on coordinate faces;
     one virtual loop: Feynman parameters, tensor numerators by pairings;
     the transverse plane wave: averaged over the direction of its external
       vector into 0F1, then integrated over the overall transverse scale by
       the Mellin transform of 0F1, the rest being homogeneous in it. Its
       argument, the square of the weighted sum of the edge vectors of a
       triangle, vanishes inside a face of the Ravi simplex; primary sectors
       of two triangles meeting at that weighted zero put it at a vertex,
       hence at coordinate corners of their primary sectors;
     a cut state of fixed total momentum: the invariants of two, three or
       four massless particles, a two-body decay by Feynman parameters of its
       angular average, and up to two virtual loops (psdDecayRecords);
     a celestial Fourier kernel: its invariants are those of the angle
       vectors, and the overall scale gives its moment, whose parameters
       are further half lines (CelestialKernels.wl).
   Cubes of the same region, reached by the same parametrization, are summed
   into one integrand before the decomposition, so that singularities which
   cancel between the integrals of the sum never reach the subtraction.
   pySecDec decomposes, subtracts, expands in the regulators in the declared
   order and integrates numerically. The principal parts of a declared
   parameter are those of its pole locations read from the exponents of the
   decomposed sectors; each location is expanded separately, and the
   remainder's limit or Laurent series at the point of the principal parts
   comes from the expansions at all of them. Integrals of other forms return
   None. *)
ClearAll[psdBackend, psdPoint, psdLinear, psdFrame, psdTermGroups, psdKinematics, psdNumericalKinematics, psdRest, psdSphere, psdSphereIbpStep, psdSphereOneLineFormula, psdSphereOneLine, psdTotalMomentum, psdInvariants,
  psdInvariantParts, psdLoopIntegral, psdFixedSign, psdScalelessQ, psdTwoLoops, psdReduceLines, psdBetaSimplex, psdDecayRecords,
  psdMonomials, psdFeynman, psdPositive, psdProduct, psdHomogeneous, psdScale, psdCelestialScale, psdMomentRecord, psdSimplex, psdPrimarySimplex, psdTriangleSimplex,
  psdRegularEnd, psdHalfLine, psdSign, psdLinearParameter, psdCubes, psdFanScript, psdIntegralCubes, psdIntegralGroups, psdPrimitive, psdCanonical, psdMeasure, psdHornerSum, psdMerge, psdSplit, psdSample, psdParts, psdLoopParts, psdIntegrals, psdSteps, psdSympy, psdAnalyzeScript, psdRunScript,
  psdExecute, psdGScript, psdGValues, psdLocations, psdTree, psdEvaluateCubes, psdRegularGamma, $psdLimitPoint, $psdRemainderRecords, psdRecords, psdRemainderRecords, EvaluatePySecDecIntegral];

psdBackend[settings_Association] := Module[{data},
  data = Join[<|"JobDirectory" -> $TemporaryDirectory, "TimeConstraint" -> Infinity,
    "RelativeError" -> 10^-5, "Workers" -> $ProcessorCount|>, settings];
  If[!KeyExistsQ[data, "PythonExecutable"] ||
      Complement[Keys[data], {"PythonExecutable", "JobDirectory", "TimeConstraint",
        "RelativeError", "Workers"}] =!= {} ||
      !AllTrue[Lookup[data, {"PythonExecutable", "JobDirectory"}], StringQ[#] && StringLength[#] > 0 &] ||
      !(IntegerQ[data["Workers"]] && data["Workers"] > 0) ||
      !(NumericQ[data["RelativeError"]] && TrueQ[data["RelativeError"] > 0]) ||
      !(data["TimeConstraint"] === Infinity ||
        (NumberQ[data["TimeConstraint"]] && TrueQ[data["TimeConstraint"] > 0])),
    Return[Failure["InvalidPySecDecBackend", <|"Settings" -> settings|>]]];
  data = Join[data, Map[ExpandFileName, KeyTake[data, {"PythonExecutable", "JobDirectory"}]]];
  If[!FileExistsQ[data["PythonExecutable"]] || !DirectoryQ[data["JobDirectory"]],
    Return[Failure["PySecDecBackendFilesUnavailable", KeyTake[data, {"PythonExecutable", "JobDirectory"}]]]];
  data
];

(* Every parameter outside the ordered limits has an exact real value; a
   transverse external vector is given by its square v.g.v. *)
psdPoint[point_List] := AllTrue[point, MatchQ[#, Rule[_Symbol | Dot[v_, _, v_], _Integer | _Rational]] &] &&
  DuplicateFreeQ[First /@ point];

(* The coefficients of a linear combination of vector symbols, or None. *)
psdLinear[x_, vectors_List] := Module[{e = Expand[x], c},
  c = Coefficient[e, #] & /@ vectors;
  If[!FreeQ[c, Alternatives @@ vectors] || Expand[e - c . vectors] =!= 0, None, c]];

(* The light-cone frame of the declared future directions n, nbar with
   n^2 = nbar^2 = 0, and the transverse external vectors. *)
psdFrame[integral_Association] := Module[{metric, geometry = integral["Geometry"], gram,
    directions, n, nb, g, dot},
  metric = DeleteDuplicates[Lookup[integral["Integration"]["Variables"], "Metric"]];
  directions = Lookup[geometry, "FutureDirections", {}];
  If[Length[metric] =!= 1 || Length[directions] =!= 2, Return[None]];
  metric = First[metric]; {n, nb} = directions;
  gram = Lookup[geometry["Metrics"][metric], "GramRules", {}];
  gram = Join[gram, gram /. (Dot[a_, m_, b_] -> v_) :> (Dot[b, m, a] -> v)];
  dot[x_, y_] := Replace[Dot[x, metric, y], gram];
  g = dot[n, nb];
  If[dot[n, n] =!= 0 || dot[nb, nb] =!= 0 || !MatchQ[g, _Integer | _Rational] || g == 0, Return[None]];
  <|"Metric" -> metric, "N" -> n, "NBar" -> nb, "G" -> g,
    "Transverse" -> Select[Keys[geometry["Vectors"]], With[{m = geometry["Vectors"][#]["Metric"]},
      m =!= metric && Lookup[Lookup[geometry["Metrics"], m, <||>], "ParentSpace", None] === metric &&
        SubsetQ[Lookup[geometry["Metrics"][m], "OrthogonalTo", {}], {n, nb}]] &]|>
];

(* Collect the linear algebra of distributions and kernels under sums and
   products. Ordinary coefficients keep their factored expressions. *)
psdTermGroups[e_] := Module[{special, collect, multiply, groups, tag = Unique["termCollection"]}, Catch[
  special[f_] := MatchQ[f, _DiracDelta | _HeavisideTheta | Inactive[DiracDelta][_] |
    Power[E, _] | _CelestialFourierKernel | _CelestialFourierRemainder];
  multiply[a_Association, b_Association] := Merge[Flatten[KeyValueMap[
    Function[{ka, va}, KeyValueMap[Function[{kb, vb}, (ka kb) -> (va vb)], b]], a], 1], Total];
  collect[f_] := Which[
    special[f], With[{k = f /. kernel : (_CelestialFourierKernel | _CelestialFourierRemainder) :> celestialCanonical[kernel]}, <|k -> 1|>],
    FreeQ[f, _DiracDelta | _HeavisideTheta | Inactive[DiracDelta] | Power[E, _] | _CelestialFourierKernel | _CelestialFourierRemainder], <|1 -> f|>,
    Head[f] === Plus, Merge[collect /@ List @@ f, Total],
    Head[f] === Times, Fold[multiply, <|1 -> 1|>, collect /@ List @@ f],
    True, Throw[None, tag]];
  groups = collect[e];
  KeyValueMap[Function[{key, value}, With[{factors = If[key === 1, {}, If[Head[key] === Times, List @@ key, {key}]]},
    If[!AllTrue[factors, special], Throw[None, tag]]; {factors, value}]], groups]
, tag]];

(* Particles are the arguments of the on-shell distributions; energy
   positivity is n.p > 0 for the future direction n. Linear distributions in
   n.p of disjoint particle sets fix simplices of light-cone fractions; the
   others range over (0, Infinity). A transverse distribution fixes one angle
   vector at the origin or the weighted centroid of a set. The free angle
   vectors, with the origin unless a centroid is fixed, are the vertices of
   a segment or triangle with edge vectors w_k from the first vertex. *)
psdKinematics[dists_List, frame_Association, integral_Association, point_List] := Catch[Module[
  {metric = frame["Metric"], n = frame["N"], nb = frame["NBar"], g = frame["G"],
   ivars = Lookup[integral["Integration"]["Variables"], "Variable"],
   dim = integral["Integration"]["Dimension"], d, onshell, thetas, waves, transverse, linear,
   rows, real, virtual, matrix, inverse, m, toParticles, alpha, beta, tau, measure,
   simplices = {}, halfLines = {}, supports = {}, origin = {}, centroid = None, free, points,
   r, gw, ravi = {}, sides, positions, angularDot, lam = psdLam, b, wave, phase, qvec, bw, kernel = None, balance = None, basis,
   decompose, table, lsyms, components, arg, coefficients, target, support, constraint, c, celestial},
  d = dim - 2;
  onshell = Cases[dists, DiracDelta[Dot[a_, metric, a_]] :> a];
  thetas = Cases[dists, HeavisideTheta[x_] :> (x /. Indexed[v_, {1}] :> v)];
  waves = Cases[dists, Power[E, x_] :> x];
  celestial = Cases[dists, _CelestialFourierKernel | _CelestialFourierRemainder];
  transverse = Cases[dists, t : Inactive[DiracDelta][_Association] :> t];
  linear = Cases[dists, DiracDelta[x_] /; !MatchQ[x, Dot[a_, metric, a_]] :> x];
  If[Length[onshell] + Length[thetas] + Length[waves] + Length[celestial] + Length[transverse] + Length[linear] =!=
    Length[dists] || onshell === {}, Throw[None, psdTag]];
  rows = psdLinear[#, ivars] & /@ onshell;
  If[MemberQ[rows, None], Throw[None, psdTag]];
  real = Select[Range[Length[ivars]], AnyTrue[rows[[All, #]], # =!= 0 &] &];
  virtual = ivars[[Complement[Range[Length[ivars]], real]]];
  matrix = rows[[All, real]]; m = Length[onshell];
  If[Length[real] =!= m || Det[matrix] === 0 || Length[virtual] > 1, Throw[None, psdTag]];
  inverse = Inverse[matrix];
  measure = Abs[Det[matrix]]^(-dim) * Product[alpha[j]^(d - 1)/2, {j, m}];
  toParticles[x_] := With[{cs = psdLinear[x, ivars]},
    If[cs === None || AnyTrue[Delete[cs, List /@ real], # =!= 0 &], Throw[None, psdTag], cs[[real]] . inverse]];
  With[{energies = toParticles /@ thetas},
    If[!AllTrue[energies, Count[#, 0] === m - 1 && TrueQ[Total[#] > 0] &] ||
      Sort[First@Flatten@Position[#, _?(# =!= 0 &), {1}, Heads -> False] & /@ energies] =!= Range[m],
      Throw[None, psdTag]]];
  (* light-cone fractions *)
  Do[
    arg = x /. {Dot[n, metric, y_] :> toParticles[y] . Array[alpha, m], Dot[y_, metric, n] :> toParticles[y] . Array[alpha, m]};
    coefficients = Coefficient[arg, alpha[#]] & /@ Range[m]; target = arg /. alpha[_] -> 0;
    If[!FreeQ[{coefficients, target}, alpha | Dot] || Expand[arg - target - coefficients . Array[alpha, m]] =!= 0,
      Throw[None, psdTag]];
    If[TrueQ[(target /. point) < 0], target = -target, coefficients = -coefficients];
    support = Flatten@Position[coefficients, _?(# =!= 0 &), {1}, Heads -> False];
    If[!TrueQ[(target /. point) > 0] || !AllTrue[coefficients[[support]], TrueQ[# > 0] &] ||
      IntersectingQ[support, Flatten[supports]], Throw[None, psdTag]];
    AppendTo[supports, support];
    If[Length[support] === 1,
      measure /= coefficients[[support[[1]]]]; alpha[support[[1]]] = target/coefficients[[support[[1]]]],
      With[{xs = Table[psdX[Length[simplices] + 1, i], {i, Length[support]}]},
        AppendTo[simplices, xs];
        measure *= target^(Length[support] - 1)/(Times @@ coefficients[[support]]);
        Do[alpha[support[[i]]] = target xs[[i]]/coefficients[[support[[i]]]], {i, Length[support]}]]],
    {x, linear}];
  Do[If[FreeQ[supports, j], alpha[j] = psdH[j]; AppendTo[halfLines, psdH[j]]], {j, m}];
  (* transverse constraints *)
  Do[
    constraint = SelectFirst[integral["Constraints"], #["Distribution"] === t &, None];
    If[constraint === None || constraint["Projection"]["Kind"] =!= "OrthogonalProjection" ||
        Sort[constraint["Projection"]["KernelBasis"]] =!= Sort[{n, nb}] || Lookup[constraint, "Target", 0] =!= 0 ||
        Head[t[[1]]["Vector"]] =!= Dot, Throw[None, psdTag]];
    c = toParticles[Last[t[[1]]["Vector"]]];
    support = Flatten@Position[c, _?(# =!= 0 &), {1}, Heads -> False];
    If[IntersectingQ[support, Join[origin, If[centroid === None, {}, centroid[[1]]]]], Throw[None, psdTag]];
    If[Length[support] === 1,
      AppendTo[origin, support[[1]]]; measure *= (Abs[c[[support[[1]]]]] alpha[support[[1]]])^(-d),
      If[centroid =!= None, Throw[None, psdTag]];
      centroid = {support, c[[support]]}; measure *= (c[[support]] . (alpha /@ support))^(-d)],
    {t, transverse}];
  free = Complement[Range[m], origin, If[centroid === None, {}, centroid[[1]]]];
  points = Which[centroid =!= None && free === {}, centroid[[1]], centroid === None, Prepend[free, 0],
    True, Throw[None, psdTag]];
  r = Length[points] - 1;
  If[r > 2, Throw[None, psdTag]];
  (* the Euclidean Gram of the edge vectors in the scale and side lengths *)
  gw = Switch[r,
    0, {},
    1, measure *= 2 Pi^(d/2)/Gamma[d/2] lam^(d - 1); {{lam^2}},
    2, ravi = Array[psdA, 3]; sides = lam {ravi[[1]] + ravi[[2]], ravi[[1]] + ravi[[3]], ravi[[2]] + ravi[[3]]};
      measure *= Pi^(d/2) Pi^((d - 1)/2)/(Gamma[d/2] Gamma[(d - 1)/2]) * 8 (Times @@ sides) *
        (4 lam^4 (Times @@ ravi) Total[ravi])^((d - 3)/2) lam^2;
      {{sides[[1]]^2, (sides[[1]]^2 + sides[[2]]^2 - sides[[3]]^2)/2},
        {(sides[[1]]^2 + sides[[2]]^2 - sides[[3]]^2)/2, sides[[2]]^2}}];
  positions = ConstantArray[0, {m, r}];
  If[centroid =!= None,
    With[{s = centroid[[1]], cs = centroid[[2]] (alpha /@ centroid[[1]])},
      positions[[s[[1]]]] = -Sum[cs[[k + 1]] UnitVector[r, k], {k, r}]/Total[cs];
      Do[positions[[s[[k + 1]]]] = positions[[s[[1]]]] + UnitVector[r, k], {k, r}]],
    Do[positions[[points[[k + 1]]]] = UnitVector[r, k], {k, r}]];
  angularDot[x_, y_] := If[r === 0, 0, x . gw . y];
  beta[j_] := g alpha[j] angularDot[positions[[j]], positions[[j]]]/2;
  tau[j_] := alpha[j] positions[[j]];
  (* scalar products of the particles, n, nbar and the virtual loop *)
  basis = Join[Array[psdP, m], {n, nb}, virtual];
  decompose[x_] := With[{cs = psdLinear[x, Join[ivars, {n, nb}]]},
    If[cs === None, Throw[None, psdTag]];
    Join[cs[[real]] . inverse, cs[[{-2, -1}]], Delete[cs[[;; Length[ivars]]], List /@ real]]];
  lsyms = Join[{psdL["N"], psdL["NBar"]}, Array[psdL, r]];
  components[j_] := Which[j <= m, Join[{beta[j]/g, alpha[j]/g}, tau[j]],
    j === m + 1, Join[{1, 0}, ConstantArray[0, r]], True, Join[{0, 1}, ConstantArray[0, r]]];
  table = Table[Which[
      i <= m + 2 && j <= m + 2, Which[
        i <= m && j <= m, (alpha[i] beta[j] + beta[i] alpha[j])/g - angularDot[tau[i], tau[j]],
        i <= m, If[j === m + 1, alpha[i], beta[i]], j <= m, If[i === m + 1, alpha[j], beta[j]],
        i === j, 0, True, g],
      i > m + 2 && j > m + 2, psdLL,
      True, components[Min[i, j]] . lsyms],
    {i, Length[basis]}, {j, Length[basis]}];
  (* the plane wave averaged over the direction of its transverse vector *)
  If[waves =!= {},
    wave = Total[waves];
    b = Select[frame["Transverse"], !FreeQ[wave, #] &];
    If[Length[b] =!= 1, Throw[None, psdTag]]; b = First[b];
    (* When all transverse momenta are fixed at the origin, their phase is unity. *)
    phase[y_] := With[{coefficients = toParticles[y]}, If[r === 0, 0, (coefficients . (tau /@ Range[m])) . Array[bw, r]]];
    wave = wave /. {Dot[b, metric, y_] :> phase[y], Dot[y_, metric, b] :> phase[y]} /.
      Dot[x_, metric, y_] :> decompose[x] . table . decompose[y];
    qvec = Coefficient[wave, bw[#]]/I & /@ Range[r];
    If[!FreeQ[{qvec, wave /. bw[_] -> 0}, bw | Dot] || Expand[wave - I qvec . Array[bw, r]] =!= 0,
      Throw[None, psdTag]];
    If[r > 0,
      If[!MemberQ[First /@ point, Dot[b, metric, b]], Throw[None, psdTag]];
      kernel = <|"Square" -> (Dot[b, metric, b] /. point), "Argument" -> Together[qvec . gw . qvec]|>];
    (* With a triangle, q = W1 w1 + W2 w2 in the edge vectors from its first
       vertex is sum_k omega_k v_k with the vertex weights
       omega = (-W1 - W2, W1, W2), whose sum is 0. When one of them, at the
       vertex k, has the sign opposite to the two others i and j, in the edge
       vectors from k and with the Ravi sides S_ki = A_k + A_i,
         |q|^2/lambda^2 = (omega_i S_ki - omega_j S_kj)^2 + 4 A_k omega_i omega_j (A_1 + A_2 + A_3),
       which vanishes inside the face A_k = 0, at |omega_i| A_i = |omega_j| A_j,
       where sector decomposition does not reach it. The point on that face
       has barycentric weights |omega_j| : |omega_i| in A_i, A_j, with A_k = 0.
       Coprime polynomial weights describe it. Joining it to vertex k splits
       the simplex into two triangles, each with the zero at a vertex. *)
    If[r === 2, Module[{sign, ws, k, pair, wi, wj, g},
      sign[p_] := With[{cs = Last /@ CoefficientRules[p, DeleteDuplicates@Cases[p, $psdVariable, {0, Infinity}]]},
        Which[p === 0, 0, AllTrue[cs, TrueQ[# > 0] &], 1, AllTrue[cs, TrueQ[# < 0] &], -1, True, 0]];
      (* {|numerator|, |denominator|, sign} of each vertex weight *)
      ws = With[{w = Together[#]}, {sign[Numerator[w]] Numerator[w], sign[Denominator[w]] Denominator[w],
        sign[Numerator[w]] sign[Denominator[w]]}] & /@
          (With[{v = qvec /. Select[point, Head[First[#]] === Symbol &]}, {-Total[v], v[[1]], v[[2]]}]);
      k = SelectFirst[Range[3], Count[ws[[All, 3]], ws[[#, 3]]] === 1 &, None];
      If[!MemberQ[ws[[All, 3]], 0] && k =!= None,
        pair = Delete[{1, 2, 3}, k];
        wi = ws[[pair[[2]], 1]] ws[[pair[[1]], 2]]; wj = ws[[pair[[1]], 1]] ws[[pair[[2]], 2]]; g = With[{h = PolynomialGCD[wi, wj]}, sign[h] h];
        balance = <|"Simplex" -> ravi, "Pair" -> pair,
          "Weights" -> Expand[ReplacePart[{0, 0, 0}, {pair[[1]] -> Cancel[wi/g], pair[[2]] -> Cancel[wj/g]}]]|>]]]];
  (* A kernel depends on the invariants of the angle vectors alone. Of the
     point only the values of scalar products enter it: its parameters stay
     as they are for the rules scalar of psdRecords. *)
  If[celestial =!= {},
    If[Length[celestial] =!= 1 || waves =!= {} || r === 0, Throw[None, psdTag]];
    kernel = <|"Celestial" -> MapAt[Together[# /. Dot[x_, metric, y_] :> decompose[x] . table . decompose[y]] &,
      First[celestial] /. Select[point, Head[First[#]] === Dot &], {{5, All}, {6, All}}]|>];
  <|"Measure" -> measure, "Simplices" -> Join[simplices, If[ravi === {}, {}, {ravi}]],
    "HalfLines" -> halfLines, "Balance" -> balance, "Scale" -> If[r === 0, None, lam], "Kernel" -> kernel, "Dimension" -> dim,
    "Virtual" -> virtual, "LoopComponents" -> lsyms,
    "LoopGram" -> If[r === 0, {{0, g}, {g, 0}}, ArrayFlatten[{{{{0, g}, {g, 0}}, 0}, {0, -gw}}]],
    "Dot" -> Function[{x, y}, decompose[x] . table . decompose[y]]|>
], psdTag];

$psdVariable = _psdX | _psdA | psdLam | _psdH | _psdY | _psdT | _psdS;

(* Scalar products by components. A boundary value (X + i s w 0)^p is X^p
   when X has no virtual loop component and the loop propagator power
   psdProp[X, sign(s w)]^p otherwise. *)
psdRest[rest_, kin_Association, metric_] := Catch[Module[{e, loop = Join[kin["LoopComponents"], {psdLL}]},
  (* each distinct scalar product once, in lowest terms: an integrand holds
     few of them many times, and their components written out at every
     occurrence multiply its size by hundreds *)
  e = rest /. Dispatch[Function[d, d -> Together[kin["Dot"][d[[1]], d[[3]]]]] /@
    Union[Cases[rest, Dot[_, metric, _], {0, Infinity}]]];
  e = e /. BoundaryValuePower[x_, p_, s_, w_] :> Which[
    FreeQ[x, Alternatives @@ loop], x^p,
    IntegerQ[p] && p < 0 && NumericQ[s w] && s w != 0, psdProp[x, Sign[s w]]^p,
    True, Throw[None, psdTag]];
  e
], psdTag];

(* The monomials in vars of e as an association monomial -> coefficient,
   distributing only the sums and products that contain vars. *)
psdMonomials[e_, vars_List] := Module[{go, multiply, pattern = Alternatives @@ vars},
  multiply[a_, b_] := Merge[Flatten[Outer[Function[{p, q}, First[p] First[q] -> Last[p] Last[q]],
    Normal[a], Normal[b], 1]], Total];
  go[q_] := Which[
    FreeQ[q, pattern], <|1 -> q|>,
    MatchQ[q, pattern | Power[pattern, _Integer]], <|q -> 1|>,
    Head[q] === Times, Fold[multiply, <|1 -> 1|>, go /@ List @@ q],
    Head[q] === Plus, Merge[go /@ List @@ q, Total],
    Head[q] === Power && IntegerQ[q[[2]]] && q[[2]] > 0, Nest[multiply[#, go[q[[1]]]] &, <|1 -> 1|>, q[[2]]],
    True, Throw[None, psdTag]];
  go[e]
];

(* One virtual loop with propagators X_j + i sigma 0 raised to nu_j, by
   Feynman parameters y_j (Cheng-Wu: delta(1 - sum of the quadratic ones)):
     Integrate[Prod (X_j + i sigma 0)^-nu_j, d^D l] = (-1)^N i sigma Pi^(D/2)
       Gamma[N-D/2]/Prod Gamma[nu_j] Integrate[Prod y^(nu-1) U^(N-D) (F - i sigma 0)^(D/2-N)],
   sum y_j X_j = A l^2 + 2 B.l + C, U = A, F = B.B - A C. After the shift
   l -> l - B/A, a numerator monomial of 2r loop components and (l^2)^p
   contributes its pairings times (-1)^k (D/2)_k/(2^r (D/2)_r) F^k U^(-2k)
   Gamma[N-D/2-k]/Gamma[N-D/2], k = p + r. A linear line with the opposite
   i0 is reversed with the sign of its power. *)
psdFeynman[props_List, powers_List, numerators_Association, kin_Association] := Catch[Module[
  {lc = kin["LoopComponents"], ge = kin["LoopGram"], dim = kin["Dimension"], parsed, quad, sigma,
   sign = 1, ys, a, bvec, cc, f, bb, nn = Total[powers], lp, llp = psdLLp, shift, shifted, total, pairs},
  parsed = Function[p, With[{x = Expand[p[[1]]]}, Module[{cs = {Coefficient[x, psdLL],
      Coefficient[x, #]/2 & /@ lc, x /. Thread[Join[lc, {psdLL}] -> 0], p[[2]]}},
    If[Expand[x - cs[[1]] psdLL - 2 cs[[2]] . lc - cs[[3]]] =!= 0 ||
      !FreeQ[cs[[;; 3]], Alternatives @@ Join[lc, {psdLL}]], Throw[None, psdTag]];
    (* Rational coefficients may be written as sums over one common denominator.
       Normalize the extracted coefficients before deciding the quadratic sign. *)
    {Together[cs[[1]]], Together /@ cs[[2]], Together[cs[[3]]], cs[[4]]}]]] /@ props;
  quad = Select[Range[Length[props]], parsed[[#, 1]] =!= 0 &];
  If[quad === {}, Throw[0, psdTag]];
  sigma = DeleteDuplicates[parsed[[quad, 4]]];
  If[Length[sigma] =!= 1 || !AllTrue[parsed[[quad, 1]], TrueQ[# > 0] &], Throw[None, psdTag]];
  sigma = First[sigma];
  Do[If[parsed[[i, 4]] =!= sigma, parsed[[i, ;; 3]] = -parsed[[i, ;; 3]]; sign *= (-1)^powers[[i]]],
    {i, Complement[Range[Length[props]], quad]}];
  ys = Array[psdY, Length[props]];
  a = ys . parsed[[All, 1]]; bvec = ys . parsed[[All, 2]]; cc = ys . parsed[[All, 3]];
  (* Cancel rational coefficients before extracting polynomial degrees in
     the scale and simplex maps. Terms in bb and a cc can cancel a common
     denominator even when their expanded sum still contains it. *)
  bb = Expand[bvec . ge . bvec]; f = Together[bb - a cc];
  lp = Array[psdLp, Length[lc]];
  shift = Join[Thread[lc -> lp - (ge . bvec)/a], {psdLL -> llp - 2 bvec . lp/a + bb/a^2}];
  shifted = Merge[Flatten[KeyValueMap[Function[{monomial, coefficient},
    Normal[psdMonomials[monomial /. shift, Join[lp, {llp}]]] /. (k_ -> v_) :> (k -> coefficient v)],
    numerators]], Total];
  pairs[counts_List] := If[Total[counts] === 0, 1, With[{r = Total[counts]/2, j = Array[psdJ, Length[counts]]},
    (Times @@ (counts!)) Coefficient[Expand[(j . ge . j/2)^r/r!], Times @@ (j^counts)]]];
  total = Total@KeyValueMap[Function[{monomial, coefficient}, Module[{counts, p, r, k},
      counts = Exponent[monomial, lp]; p = Exponent[monomial, llp];
      If[OddQ[Total[counts]], 0,
        r = Total[counts]/2; k = p + r;
        coefficient pairs[counts] (-1)^k Product[dim/2 + i, {i, r, k - 1}]/2^r *
          Product[1/(nn - dim/2 - i), {i, k}] f^k a^(-2 k)]]], shifted];
  <|"Prefactor" -> sign (-1)^nn I sigma Pi^(dim/2) Gamma[nn - dim/2]/(Times @@ Gamma /@ powers),
    "Variables" -> ys, "Measure" -> (Times @@ (ys^(powers - 1))) a^(nn - dim), "Rational" -> total,
    "F" -> f, "FExponent" -> dim/2 - nn, "Sigma" -> sigma,
    "Linear" -> ys[[Complement[Range[Length[props]], quad]]]|>
], psdTag];

(* Irreducible factors of base^exponent, each positive at the sample point
   when the exponent is not an integer; constants go to the prefactor. *)
psdPositive[base_, exponent_, sample_] := Catch[Module[{t = Together[base], list, constant = 1, factors = {}},
  list = Join[FactorList[Numerator[t]], {#[[1]], -#[[2]]} & /@ FactorList[Denominator[t]]];
  Do[Module[{f = item[[1]], m = item[[2]], value},
    If[FreeQ[f, $psdVariable], constant *= f^m; Continue[]];
    value = f /. sample;
    If[!NumericQ[value] || value == 0, Throw[None, psdTag]];
    If[value < 0, f = -f; constant *= (-1)^m];
    AppendTo[factors, {f, m exponent}]], {item, list}];
  (* The signs of the factors combine before the power: (-1)^k (-1)^k is not 1. *)
  {constant^exponent, factors}], psdTag];

(* A product as prefactor, powers {base, exponent} and one polynomial
   numerator; factors free of the variables go to the prefactor. *)
psdProduct[expr_, sample_] := Catch[Module[{fs = If[Head[expr] === Times, List @@ expr, {expr}],
    prefactor = 1, factors = {}, rational = 1, add, t, numerator},
  add[base_, exponent_] := With[{p = psdPositive[base, exponent, sample]},
    If[p === None, Throw[None, psdTag]]; prefactor *= p[[1]]; factors = Join[factors, p[[2]]]];
  Do[Which[
      FreeQ[f, $psdVariable], prefactor *= f,
      Head[f] === Power && !IntegerQ[f[[2]]], add[f[[1]], f[[2]]],
      True, rational *= f], {f, fs}];
  t = Together[rational];
  add[1/Denominator[t], 1];
  If[!FreeQ[{Numerator[t], factors}, _psdProp | _psdL | psdLL], Throw[None, psdTag]];
  (* a Gamma function common to a sum of terms belongs in the prefactor *)
  numerator = Expand[Numerator[t]];
  With[{gammas = Times @@ DeleteDuplicates@Cases[numerator, _Gamma, {0, Infinity}]},
    With[{rest = Expand[numerator/gammas]}, If[FreeQ[rest, _Gamma], prefactor *= gammas; numerator = rest]]];
  <|"Prefactor" -> prefactor, "Factors" -> factors, "Numerator" -> numerator|>
], psdTag];

(* Weights of the linear Feynman parameters under the transverse scale
   lambda that make F homogeneous. *)
psdHomogeneous[f_, linear_List] := Module[{w = Array[psdW, Length[linear]], degrees, solution},
  If[linear === {}, Return[{}]];
  degrees = DeleteDuplicates[(First /@ CoefficientRules[f, Join[{psdLam}, linear]]) . Join[{1}, w]];
  solution = Solve[Thread[Rest[degrees] == First[degrees]], w];
  If[solution === {}, None, w /. First[solution] /. psdW[_] -> 0]
];

(* Integration of the transverse scale: every base is a power of lambda
   times a lambda-free polynomial. The plane wave 0F1(;d/2;s q^2/4), s < 0,
   q^2 = lambda^2 Z, gives
     Integrate[lambda^(a-1) 0F1(;d/2;-z lambda^2), {lambda,0,Infinity}]
       = Gamma[a/2] Gamma[d/2]/(2 Gamma[d/2-a/2]) z^(-a/2),  z = -s Z/4;
   a finite radial boundary maps the scale to a unit interval. With neither
   boundary nor kernel the scale integral is scaleless. *)
psdScale[record_Association, kin_Association] := Catch[Module[{lam = psdLam, d = kin["Dimension"] - 2,
    weights, map, power = 0, split, factors, numerator, contour = record["Contour"], kernel = kin["Kernel"],
    a, zq, z, scaled},
  If[Expand[record["Numerator"]] === 0, Throw[0, psdTag]];
  If[kin["Scale"] === None, Return[Join[record, <|"Nonnegative" -> {}|>]]];
  weights = If[contour === None, {}, psdHomogeneous[Expand[contour["F"]], record["Linear"]]];
  If[weights === None, Throw[None, psdTag]];
  map = Thread[record["Linear"] -> lam^weights record["Linear"]];
  power += Total[weights];
  split[p_] := Module[{e = Expand[p /. map], k},
    k = DeleteDuplicates[Exponent[#, lam] & /@ If[Head[e] === Plus, List @@ e, {e}]];
    If[Length[k] =!= 1, Throw[None, psdTag]]; {First[k], Expand[e/lam^First[k]]}];
  factors = Function[item, With[{s = split[item[[1]]]}, power += s[[1]] item[[2]]; {s[[2]], item[[2]]}]] /@
    record["Factors"];
  numerator = With[{s = split[record["Numerator"]]}, power += s[[1]]; s[[2]]];
  If[contour =!= None, contour = With[{s = split[contour["F"]]}, power += s[[1]] contour["Exponent"];
    Join[contour, <|"F" -> s[[2]]|>]]];
  factors = DeleteCases[factors, {1, _}];
  If[!FreeQ[{factors, numerator, contour}, lam], Throw[None, psdTag]];
  If[kernel === None, Throw[0, psdTag]];
  (* u in (0,1): lambda^2 = B u for an upper bound, B/u for a
     lower bound. Keep u for numerical sector decomposition. *)
  If[KeyExistsQ[kernel, "SquaredBound"], With[{a = Simplify[(power + 1)/2], u = psdT[2]},
    scaled = psdPositive[kernel["SquaredBound"], a, psdSample[kernel["SquaredBound"], {}]];
    If[scaled === None, Throw[None, psdTag]];
    Throw[Join[record, <|"Prefactor" -> record["Prefactor"] scaled[[1]]/2,
      "Factors" -> Join[factors, scaled[[2]], {{u, kernel["Direction"] a - 1}}],
      "Numerator" -> numerator, "Contour" -> contour, "Nonnegative" -> {},
      "Units" -> Append[kernel["Units"], u]|>], psdTag]]];
  If[KeyExistsQ[kernel, "Celestial"], Throw[psdCelestialScale[record, kernel["Celestial"], factors, numerator, contour, power], psdTag]];
  zq = Together[kernel["Argument"]/lam^2]; z = -kernel["Square"]/4;
  If[!FreeQ[zq, lam] || !TrueQ[z > 0], Throw[None, psdTag]];
  a = Simplify[power + 1];
  scaled = psdPositive[zq, -a/2, record["Sample"]];
  If[scaled === None, Throw[None, psdTag]];
  Join[record, <|"Prefactor" -> record["Prefactor"] scaled[[1]] Gamma[a/2] Gamma[d/2]/(2 Gamma[d/2 - a/2]) z^(-a/2),
    "Factors" -> Join[factors, scaled[[2]]], "Numerator" -> numerator, "Contour" -> contour,
    "Nonnegative" -> scaled[[2, All, 1]]|>]
], psdTag];

(* Gamma functions of a prefactor at a pole of the limit point, written as
   Gamma[x+n+1] over a polynomial in the parameters. Returns the rational
   factors in lowest terms and the rest: a zero of the kernel normalization
   and a pole of its moment cancel exactly, and what stays is a polynomial
   that belongs in the numerator, where it cannot raise the leading order of
   the prefactor above a requested one. *)
psdRegularGamma[e_, point_List] := Module[{shifted, factors, rationalQ},
  shifted = e /. Gamma[x_] /; With[{x0 = x /. point}, IntegerQ[x0] && x0 <= 0] :>
    With[{n = -(x /. point)}, Gamma[x + n + 1]/Product[x + k, {k, 0, n}]];
  factors = If[Head[shifted] === Times, List @@ shifted, {shifted}];
  rationalQ[f_] := !FreeQ[f, Alternatives @@ (First /@ point)] && FreeQ[f, _Gamma | _PolyGamma] &&
    Internal`RationalFunctionQ[f, First /@ point];
  {Cancel[Times @@ Select[factors, rationalQ]], Times @@ Select[factors, !rationalQ[#] &]}
];

(* The scale integral with a celestial kernel: its invariants are lambda^2
   times functions of the other variables, so with rho = lambda^2 it is half
   the moment with exponent a/2. Its Euler parameters are half lines. The pole
   of the moment is exact, Gamma[e] = Gamma[e+1] Integrate[t^(e-1), {t,0,1}]: a
   monomial on the unit interval brings it into the exponents of the sectors,
   adding no polynomial and no chart. A
   kernel minus its local limits is the sum of the moments of its graph and
   of each limit, every one continued in the parameters. *)
psdCelestialScale[record_Association, kernel_, factors_List, numerator_, contour_, power_] := Module[
  {lam = psdLam, scaled, a = Simplify[power + 1], graph, c, wave},
  scaled = MapAt[Together[#/lam^2] &, kernel, {{5, All}, {6, All}}];
  If[!FreeQ[scaled, lam], Throw[None, psdTag]];
  If[Head[scaled] === CelestialFourierRemainder && TrueQ[$psdRemainderRecords],
    Return[Join[record, <|"Kernel" -> scaled, "Factors" -> factors, "Numerator" -> numerator, "Power" -> power|>]]];
  graph = CelestialFourierKernel @@ scaled;
  graph = Module[{variables = Table[psdH[Unique[]], celestialMomentVariableCount[graph]], moment, t = psdT[Unique[]], out},
    moment = celestialKernelMoment[graph, a/2, variables];
    moment = With[{e = moment["PoleExponent"]}, (moment["Value"]/2) /. Gamma[e] -> Gamma[e + 1] t^(e - 1)];
    out = psdMomentRecord[record, moment, Append[variables, t], factors, numerator, contour];
    Join[out, <|"HalfLines" -> DeleteCases[out["HalfLines"], t], "Units" -> {t}|>]];
  If[Head[scaled] === CelestialFourierKernel, Return[graph]];
  (* Integrate[rho^(A-1) 0F1(;c;-rho w s/4), {rho,0,Infinity}] for the plane
     wave of a local limit at a point of square s *)
  c = scaled[[1]]/2;
  wave[{coefficient_, s_}] := psdMomentRecord[record, -coefficient Gamma[a/2] Gamma[c]/(2 Gamma[c - a/2]) (scaled[[2]] s/4)^(-a/2), {},
    factors, numerator, contour];
  Prepend[wave /@ celestialLocalLimits[CelestialFourierKernel @@ scaled], graph]
];

(* The record of an integrated scale: the moment, in Euler half lines, joins
   the factors. *)
psdMomentRecord[record_Association, moment_, variables_List, factors_List, numerator_, contour_] := Module[{sample, product, regular},
  sample = Join[record["Sample"], Thread[variables -> Table[1/(3 + Prime[i + 20]/11), {i, Length[variables]}]]];
  product = psdProduct[moment, sample];
  If[product === None, Throw[None, psdTag]];
  regular = psdRegularGamma[record["Prefactor"] product["Prefactor"], $psdLimitPoint];
  Join[record, <|"Prefactor" -> Last[regular]/Denominator[First[regular]], "Factors" -> Join[factors, product["Factors"]],
    "Numerator" -> Expand[numerator product["Numerator"] Numerator[First[regular]]], "Contour" -> contour,
    "HalfLines" -> Join[record["HalfLines"], variables], "Sample" -> sample,
    "Nonnegative" -> product["Factors"][[All, 1]]|>]
];

(* Primary sectors of a simplex sum x = 1 with weights w: in sector l, where
   x_j/w_j <= x_l/w_l, x_j = s_j t_j/D with t_l = 1, D = s.t, and Jacobian
   Prod s D^-n. A polynomial of degree k in x becomes its homogenization in
   s t times D^-k. Constant weights enter as s = w/w_l, D = 1 + sum: with a
   contour the unequal weights keep the sector boundaries off the
   coincidences of equal coefficients, at which a threshold would meet them;
   without one there is no threshold, and unit weights keep the coefficients
   small. A balance first splits its triangular simplex at its weighted
   face point; the primary sectors of each resulting triangle put that
   point at a coordinate corner. *)
psdSimplex[record_Association, xs_List] := With[{balance = Lookup[record, "Balance", None]},
  If[balance === None || balance["Simplex"] =!= xs, psdPrimarySimplex[record, xs],
    Join @@ (psdTriangleSimplex[record, xs, #] & /@ balance["Pair"])]];

psdPrimarySimplex[record_Association, xs_List] := Table[Module[{ts, s, d, sector, rec, num, power = -Length[xs], w},
    w = If[record["Contour"] === None, ConstantArray[1, Length[xs]],
      Table[1 + (i - 1)/(i + 5), {i, Length[xs]}]];
    ts = Insert[Table[psdT[Unique[]], Length[xs] - 1], 1, l];
    s = w/w[[l]]; d = s . ts;
    sector[p_] := Module[{rules = CoefficientRules[p, xs], deg},
      If[rules === {}, Return[{0, 0}, Module]];
      deg = Max[Total /@ (First /@ rules)];
      {Expand[Total[(#[[2]] (Times @@ ((s ts)^#[[1]])) d^(deg - Total[#[[1]]])) & /@ rules]], deg}];
    rec = record;
    rec["Region"] = Append[record["Region"], l];
    rec["Factors"] = Function[item, With[{p = sector[item[[1]]]}, power -= p[[2]] item[[2]]; {p[[1]], item[[2]]}]] /@
      record["Factors"];
    num = sector[record["Numerator"]]; power -= num[[2]]; rec["Numerator"] = num[[1]];
    If[record["Contour"] =!= None, With[{p = sector[record["Contour"]["F"]]},
      power -= p[[2]] record["Contour"]["Exponent"]; rec["Contour"] = Join[record["Contour"], <|"F" -> p[[1]]|>]]];
    rec["Nonnegative"] = First[sector[#]] & /@ record["Nonnegative"];
    rec["Prefactor"] = record["Prefactor"] Times @@ s;
    rec["Factors"] = Append[rec["Factors"], {d, power}];
    rec["Variables"] = Join[record["Variables"], Delete[ts, l]];
    rec],
  {l, Length[xs]}];

(* For the triangle with vertices e_k, e_l and C = w/(w_i+w_j), j being the
   other member of the pair, A_k = B_k, A_l = B_l+C_l B_j, A_j = C_j B_j.
   Its Jacobian is C_j. Clear the positive denominator W = w_i+w_j in each
   polynomial by homogenization. Unlike a diagonal rescaling by w_i,w_j,
   this map leaves the opposite coordinate unchanged when a weight vanishes.
   The two triangles cover the original simplex and share only their edge
   from e_k to C; their Jacobians sum to one. *)
psdTriangleSimplex[record_Association, xs_List, l_Integer] := Module[
    {balance = record["Balance"], w, pair, j, total, images, map, power = -1, rec = record, num},
  w = balance["Weights"]; pair = balance["Pair"]; j = First[DeleteCases[pair, l]]; total = Total[w[[pair]]];
  images = total xs;
  images[[l]] = total xs[[l]] + w[[l]] xs[[j]];
  images[[j]] = w[[j]] xs[[j]];
  map[p_] := Module[{rules = CoefficientRules[p, xs], degree},
    If[rules === {}, Return[{0, 0}, Module]];
    degree = Max[Total /@ (First /@ rules)];
    {Expand[Total[(#[[2]] Times @@ (images^#[[1]]) total^(degree - Total[#[[1]]])) & /@ rules]], degree}];
  rec["Factors"] = Function[item, With[{p = map[item[[1]]]}, power -= p[[2]] item[[2]]; {p[[1]], item[[2]]}]] /@
    record["Factors"];
  num = map[record["Numerator"]]; power -= num[[2]]; rec["Numerator"] = num[[1]];
  If[record["Contour"] =!= None, With[{p = map[record["Contour"]["F"]]},
    power -= p[[2]] record["Contour"]["Exponent"]; rec["Contour"] = Join[record["Contour"], <|"F" -> p[[1]]|>]]];
  rec["Nonnegative"] = First[map[#]] & /@ record["Nonnegative"];
  rec["Factors"] = Join[rec["Factors"], {{w[[j]], 1}, {total, power}}];
  rec["Balance"] = None; rec["Region"] = Append[record["Region"], {"Triangle", l}];
  psdPrimarySimplex[rec, xs]
];

(* Whether an end of a half line h, 0 or Infinity, is integrable at the limit
   point of the parameters with nothing to subtract: the total power of h
   there is above -1, and no factor that may vanish there together with other
   variables has a negative exponent. *)
psdRegularEnd[record_Association, h_, end_] := Module[{degree, leading, power, at = # /. $psdLimitPoint &},
  degree[p_] := If[end === 0, Exponent[p, h, Min], Exponent[p, h]];
  leading[p_] := Coefficient[Expand[p], h, degree[p]];
  power = Total[(degree[#[[1]]] at[#[[2]]]) & /@ record["Factors"]] + degree[Expand[record["Numerator"]]];
  If[end =!= 0, power = -power - 2];
  NumericQ[power] && TrueQ[power > -1] && AllTrue[record["Factors"], FreeQ[#[[1]], h] || NumericQ[leading[#[[1]]]] || TrueQ[at[#[[2]]] >= 0] &]
];

(* A half line split at a generic point h0: h = h0 s, and h = h0/s with
   Jacobian h0 s^-2. With one end regular and a contour free of h, one cube
   reaches the other end at s = 0: h = s/(1-s) or h = (1-s)/s. *)
psdHalfLine[record_Association, h_] := Module[{s = psdS[Unique[]], h0 = 7/6, low, high, invert, power = -2, num, chart},
  chart[image_, base_] := Module[{map, jacobian = -2, one = record},
    map[p_] := With[{deg = Exponent[p, h]}, {Expand[Together[base^deg (p /. h -> image)]], deg}];
    one["Factors"] = Function[item, With[{p = map[item[[1]]]}, jacobian -= p[[2]] item[[2]]; {p[[1]], item[[2]]}]] /@
      record["Factors"];
    num = map[record["Numerator"]]; jacobian -= num[[2]]; one["Numerator"] = num[[1]];
    one["Nonnegative"] = First[map[#]] & /@ record["Nonnegative"];
    one["Factors"] = Append[one["Factors"], {base, jacobian}];
    one["Variables"] = Append[record["Variables"], s];
    one["Region"] = Append[record["Region"], "Chart"];
    {one}];
  If[FreeQ[record["Contour"], h] && psdRegularEnd[record, h, Infinity], Return[chart[s/(1 - s), 1 - s]]];
  If[FreeQ[record["Contour"], h] && psdRegularEnd[record, h, 0], Return[chart[(1 - s)/s, s]]];
  invert[p_] := With[{deg = Exponent[p, h]}, {Expand[s^deg (p /. h -> h0/s)], deg}];
  low = record /. h -> h0 s; low["Variables"] = Append[record["Variables"], s];
  low["Prefactor"] = record["Prefactor"] h0; low["Region"] = Append[record["Region"], "Low"];
  high = record; high["Prefactor"] = record["Prefactor"] h0; high["Region"] = Append[record["Region"], "High"];
  high["Factors"] = Function[item, With[{p = invert[item[[1]]]}, power -= p[[2]] item[[2]]; {p[[1]], item[[2]]}]] /@
    record["Factors"];
  num = invert[record["Numerator"]]; power -= num[[2]]; high["Numerator"] = num[[1]];
  If[record["Contour"] =!= None, With[{p = invert[record["Contour"]["F"]]},
    power -= p[[2]] record["Contour"]["Exponent"]; high["Contour"] = Join[record["Contour"], <|"F" -> p[[1]]|>]]];
  high["Nonnegative"] = First[invert[#]] & /@ record["Nonnegative"];
  high["Factors"] = Append[high["Factors"], {s, power}];
  high["Variables"] = Append[record["Variables"], s];
  {low, high}
];

(* The sign of p on the unit cube in cube and the positive half lines in
   half: 1 or -1 when every Bernstein coefficient in the cube variables of
   every power of the half-line variables has that sign, 0 otherwise. The
   Bernstein coefficients are the coefficients of
   Prod (1+x_i)^d_i p(x/(1+x)) up to positive binomials. *)
psdSign[p_, cube_List, half_List] := Module[{rules = CoefficientRules[Expand[p], cube], degrees, q, cs},
  If[rules === {}, Return[0]];
  degrees = Max /@ Transpose[First /@ rules];
  q = Expand[Total[(#[[2]] Times @@ (cube^#[[1]] (1 + cube)^(degrees - #[[1]]))) & /@ rules]];
  cs = Last /@ CoefficientRules[q, Join[cube, half]];
  Which[!AllTrue[cs, RealValuedNumberQ], 0, AllTrue[cs, # >= 0 &], 1, AllTrue[cs, # <= 0 &], -1, True, 0]];

(* A linear Feynman parameter y in (0, Infinity) on which F = A y + C
   depends linearly is integrated exactly: A and C carry the same
   -i sigma 0, so for every value of the other variables
     Integrate[y^b (A y + C - i sigma 0)^e, {y, 0, Infinity}] =
       (A - i sigma 0)^(-b-1) (C - i sigma 0)^(b+1+e) Gamma[b+1] Gamma[-b-1-e]/Gamma[-e].
   With A of fixed sign F becomes C; with C of fixed sign, for the last
   linear parameter, F becomes A. A parameter F does not depend on is
   scaleless. Otherwise y is a half line. *)
psdLinearParameter[record_Association, y_, linear_List] := Module[{contour = record["Contour"], f, a, c,
    sa, sc, power, others, numerator, e, sigma, phase},
  If[contour === None, Return[psdHalfLine[record, y]]];
  f = Expand[contour["F"]]; e = contour["Exponent"]; sigma = contour["Sigma"];
  If[Exponent[f, y] > 1, Return[psdHalfLine[record, y]]];
  a = Coefficient[f, y]; c = f /. y -> 0;
  If[a === 0, Return[{}]];
  sa = psdSign[a, record["Variables"], linear];
  sc = If[sa === 0 && linear === {}, psdSign[c, record["Variables"], {}], 0];
  others = Select[record["Factors"], FreeQ[#[[1]], y] &];
  If[sa === 0 && sc === 0 || Length[others] + Count[record["Factors"], {y, _}] =!= Length[record["Factors"]] ||
      !FreeQ[record["Nonnegative"], y], Return[psdHalfLine[record, y]]];
  power = Total[Cases[record["Factors"], {y, k_} :> k]];
  numerator = CoefficientList[record["Numerator"], y];
  phase[s_, k_] := If[s > 0, 1, Exp[-I Pi sigma k]];
  DeleteCases[MapIndexed[Function[{nb, index}, With[{b = First[index] - 1 + power},
    If[nb === 0, Nothing, Join[record, <|"Numerator" -> nb, "Region" -> Append[record["Region"], "Integrated"],
      "Prefactor" -> record["Prefactor"] Gamma[b + 1] Gamma[-b - 1 - e]/Gamma[-e] *
        If[sa =!= 0, phase[sa, -b - 1], phase[sc, b + 1 + e]],
      "Factors" -> Append[others, If[sa =!= 0, {sa a, -b - 1}, {sc c, b + 1 + e}]],
      "Contour" -> Join[contour, If[sa =!= 0, <|"F" -> c, "Exponent" -> b + 1 + e|>, <|"F" -> a, "Exponent" -> -b - 1|>]]|>]]]],
    numerator], Nothing]
];

(* Cube integrals with irreducible bases of merged exponents. A base of
   fixed sign is positive; a nonnegative kernel argument may vanish inside;
   any other base of indefinite sign is not of this form. With F = c P,
   (F - i sigma 0)^e = |c|^e (G - i0)^e for sigma = 1 and
   |c|^e Exp[I Pi e] (G - i0)^e for sigma = -1, G = sigma Sign[c] P:
   a G of fixed sign is a base with its phase, otherwise the contour
   polynomial of pySecDec's -i0 deformation. *)
psdCubes[record_Association] := Catch[Module[{list = {Join[record, <|"Variables" -> Lookup[record, "Units", {}]|>]}, normalize, linear},
  (* the simplex of a balance first, while its weights are in the variables of the others *)
  Do[list = Flatten[psdSimplex[#, xs] & /@ list], {xs, With[{b = Lookup[record, "Balance", None]},
    If[b === None, record["Simplices"], Prepend[DeleteCases[record["Simplices"], b["Simplex"]], b["Simplex"]]]]}];
  Do[list = Flatten[psdHalfLine[#, h] & /@ list], {h, record["HalfLines"]}];
  (* linear parameters whose coefficient in F has terms of one sign first *)
  linear = SortBy[record["Linear"], With[{cs = Last /@ CoefficientRules[Coefficient[Expand[record["Contour"]["F"]], #],
      DeleteDuplicates@Cases[record["Contour"]["F"], $psdVariable, {0, Infinity}]]},
    If[AllTrue[cs, TrueQ[# > 0] &] || AllTrue[cs, TrueQ[# < 0] &], 0, 1]] &];
  Do[With[{rest = Drop[linear, k]},
      list = Flatten[psdLinearParameter[#, linear[[k]], rest] & /@ list]],
    {k, Length[linear]}];
  normalize[rec_] := Module[{vars = rec["Variables"], sample, prefactor = rec["Prefactor"], factors = {},
      nonnegative, contour = rec["Contour"], positive},
    sample = Thread[vars -> Table[1/(2 + Prime[i]/7), {i, Length[vars]}]];
    nonnegative = Union @@ (With[{p = psdPositive[#, 1, sample]},
      If[p === None, Throw[None, psdTag]]; Expand[p[[2, All, 1]]]] & /@ rec["Nonnegative"]);
    Do[With[{p = psdPositive[item[[1]], item[[2]], sample]},
      If[p === None, Throw[None, psdTag]]; prefactor *= p[[1]]; factors = Join[factors, p[[2]]]],
      {item, Select[rec["Factors"], #[[2]] =!= 0 &]}];
    positive[p_] := psdSign[p, vars, {}] === 1;
    If[!AllTrue[factors, positive[#[[1]]] || MemberQ[nonnegative, Expand[#[[1]]]] &], Throw[None, psdTag]];
    If[contour =!= None, Module[{p = psdPositive[contour["F"], 1, sample], e = contour["Exponent"],
        sigma = contour["Sigma"], fixed, poly},
      If[p === None, Throw[None, psdTag]];
      (* Positive factors carry no cut; only the remaining sign-changing
         polynomial belongs in the deformation. *)
      fixed = Select[p[[2]], positive[#[[1]]] &];
      poly = Sign[p[[1]]] sigma Expand[Times @@ (Power @@@ Complement[p[[2]], fixed])];
      factors = Join[factors, {#[[1]], #[[2]] e} & /@ fixed];
      prefactor *= Abs[p[[1]]]^e If[sigma === -1, Exp[I Pi e], 1];
      contour = Which[
        positive[poly], AppendTo[factors, {poly, e}]; None,
        positive[-poly], prefactor *= Exp[-I Pi e]; AppendTo[factors, {-poly, e}]; None,
        True, <|"F" -> poly, "Exponent" -> e|>]]];
    factors = Select[{Expand[#[[1]]], Simplify[#[[2]]]} & /@ (List @@@ Normal[Merge[Rule @@@ factors, Total]]),
      #[[1]] =!= 1 && #[[2]] =!= 0 &];
    <|"Prefactor" -> prefactor, "Variables" -> vars, "Factors" -> factors,
      "Numerator" -> rec["Numerator"], "Contour" -> contour, "Region" -> rec["Region"]|>];
  Select[normalize /@ list, #["Numerator"] =!= 0 &]
], psdTag];

(* The rational contents of the bases, moved to the prefactor. *)
psdPrimitive[record_Association] := Module[{z = record["Variables"], prefactor = record["Prefactor"], content, factors,
    contour = record["Contour"]},
  content[p_] := With[{cs = Last /@ CoefficientRules[p, z]}, (GCD @@ (Numerator /@ cs))/(LCM @@ (Denominator /@ cs))];
  factors = Function[item, With[{g = content[item[[1]]]}, prefactor *= g^item[[2]]; {Expand[item[[1]]/g], item[[2]]}]] /@
    record["Factors"];
  If[contour =!= None, With[{g = content[contour["F"]]}, prefactor *= g^contour["Exponent"];
    contour = Join[contour, <|"F" -> Expand[contour["F"]/g]|>]]];
  Join[record, <|"Prefactor" -> prefactor, "Factors" -> factors, "Contour" -> contour|>]];

(* The variables of a cube integral without contour in a canonical order, so
   that integrals equal up to a permutation of the variables have one
   measure: classes of variables by the bases and powers in which they
   occur, refined by the classes of the variables they meet, then the first
   of the orders within the classes. *)
psdCanonical[record_Association] := Module[{z = record["Variables"], fraction, bases, colors, refine, classes, orders, form},
  If[record["Contour"] =!= None || Length[z] < 2, Return[record]];
  fraction[e_] := With[{x = Expand[e]}, x - Floor[Total[Select[If[Head[x] === Plus, List @@ x, {x}], NumericQ]]]];
  bases = DeleteCases[{CoefficientRules[#[[1]], z], fraction[#[[2]]]} & /@ record["Factors"], {_, 0}];
  colors = ConstantArray[0, Length[z]];
  refine[old_] := Module[{signature = Table[{old[[i]], Sort[Function[b, {b[[2]], Sort[Function[r, {r[[1, i]], r[[2]],
      Sort[DeleteCases[Transpose[{old, r[[1]]}], {_, 0}]]}] /@ b[[1]]]}] /@ bases]}, {i, Length[z]}]},
    signature /. Thread[Union[signature] -> Range[Length[Union[signature]]]]];
  colors = FixedPoint[refine, colors, Length[z]];
  classes = Values[KeySort[PositionIndex[colors]]];
  If[Times @@ (Length[#]! & /@ classes) > 120, Return[Join[record, <|"Variables" -> z[[Flatten[classes]]]|>]]];
  orders = Flatten /@ Tuples[Permutations /@ classes];
  form[o_] := Sort[Function[b, {b[[2]], Sort[{#[[1, o]], #[[2]]} & /@ b[[1]]]}] /@ bases];
  Join[record, <|"Variables" -> z[[First[MinimalBy[orders, form, 1]]]]|>]];

(* The measure of a cube integral: its dimension and its bases of non-integer
   powers, with the exponents up to integers and the variables in their
   order. Integrals of one measure can be summed, whatever parametrization
   they came from. Each cube of a decay is regulated by itself, no singularity
   cancels between them, and a common lowest power of many bases makes the
   numerator of the sum far larger than theirs: its measure has the full
   exponents. *)
psdMeasure[record_Association] := Module[{names = Thread[record["Variables"] -> Array[psdT, Length[record["Variables"]]]], fraction},
  fraction[e_] := With[{x = Expand[e]}, x - Floor[Total[Select[If[Head[x] === Plus, List @@ x, {x}], NumericQ]]]];
  {Length[names], Sort[DeleteCases[{#[[1]] /. names, If[MatchQ[record["Region"], {"Decay", ___}], Expand, fraction][#[[2]]]} & /@
      record["Factors"], {_, 0}]],
    If[record["Contour"] === None, None, {record["Contour"]["F"] /. names, fraction[record["Contour"]["Exponent"]]}]}];

(* The expanded sum of items {exponents, polynomial}, each polynomial times
   the bases to its exponents, in Horner form in one base after another:
   every level multiplies one partial sum by a power of one base. *)
psdHornerSum[items_List, bases_List] := If[bases === {}, Total[Expand /@ items[[All, 2]]],
  Module[{groups = KeySort[GroupBy[items, #[[1, 1]] &, psdHornerSum[{Rest[#[[1]]], #[[2]]} & /@ #, Rest[bases]] &]], ks, acc},
    ks = Keys[groups];
    acc = groups[Last[ks]];
    Do[acc = groups[ks[[j]]] + Expand[First[bases]^(ks[[j + 1]] - ks[[j]]) acc], {j, Length[ks] - 1, 1, -1}];
    If[First[ks] === 0, acc, Expand[First[bases]^First[ks] acc]]]];

(* Cube integrals of one measure summed: the variables are identified in
   their order; for every base, including the prime, Pi and phase bases of
   the constant powers of the prefactors, the exponents differ by integers
   and the rest of the prefactors by rational functions, whose denominators
   hold at most one parameter, so that the leading orders of the regulators
   do not mix. The common exponent of a base is the least, the numerators
   carry the integer remainders and the prefactor ratios, and the common
   denominator goes to the prefactor. Integrals that differ otherwise stay
   apart. *)
psdMerge[records_List] := Module[{z = records[[1]]["Variables"], recs, classes = {}, factors, constant, exponents,
    rest, ratio, compatible, power, zero, combine, constantPower = Power[_?NumericQ, _?(!NumericQ[#] &)]},
  recs = Function[r, Join[r /. Thread[r["Variables"] -> z], <|"Variables" -> z|>]] /@ records;
  factors[r_] := If[Head[r["Prefactor"]] === Times, List @@ r["Prefactor"], {r["Prefactor"]}];
  constant[r_] := Cases[factors[r], constantPower];
  rest[r_] := Times @@ DeleteCases[factors[r], constantPower];
  exponents[r_] := Join[Association[Rule @@@ r["Factors"]],
    If[r["Contour"] === None, <||>, <|{"Contour", r["Contour"]["F"]} -> r["Contour"]["Exponent"]|>],
    Merge[Flatten[Function[{c, e}, Which[
        c === E, {{"Constant", E} -> Expand[e/(I Pi)]},
        MatchQ[c, _Integer | _Rational], Rule @@@ ({{"Constant", #[[1]]}, #[[2]] e} & /@
          DeleteCases[Join[FactorInteger[Numerator[c]], {#[[1]], -#[[2]]} & /@ FactorInteger[Denominator[c]]], {1, _}]),
        True, {{"Constant", c} -> e}]] @@@ constant[r]], Expand[Total[#]] &]];
  ratio[r_, c_] := Simplify[FunctionExpand[rest[r]/rest[c]]];
  compatible[r_, c_] := With[{er = exponents[r], ec = exponents[c]},
    (r["Contour"] === None) === (c["Contour"] === None) &&
      (r["Contour"] === None || Expand[r["Contour"]["F"] - c["Contour"]["F"]] === 0) &&
      AllTrue[Union[Keys[er], Keys[ec]], IntegerQ[Expand[Lookup[er, Key[#], 0] - Lookup[ec, Key[#], 0]]] &] &&
      With[{q = Together[ratio[r, c]]}, FreeQ[q, _Gamma | _PolyGamma | Power[_, e_ /; !IntegerQ[e]]] &&
        Length[Variables[Denominator[q]]] <= 1]];
  Do[With[{k = SelectFirst[Range[Length[classes]], compatible[r, classes[[#, 1]]] &, None]},
      If[k === None, AppendTo[classes, {r}], AppendTo[classes[[k]], r]]], {r, recs}];
  power[key_, e_] := Which[!ListQ[key], key^e, key === {"Constant", E}, E^(I Pi e), True, key[[2]]^e];
  (* A point of the zero set of p, linear in one of the variables vs, the
     others at small integers; None if there is none of this kind. A
     polynomial that is nonzero there is not divisible by p. *)
  zero[p_, vs_List] := With[{v = SelectFirst[vs, Exponent[p, #] === 1 &, None]},
    If[v === None, None, With[{rules = Thread[DeleteCases[vs, v] -> Range[2, Length[vs]]]},
      With[{a = Coefficient[p, v, 1] /. rules}, If[a === 0, None, Append[rules, v -> -(Coefficient[p, v, 0] /. rules)/a]]]]]];
  combine[class_] := Module[{c = First[class], keys, shift, least, ratios, d, polynomial, numerator, fs, contour, cancel},
    keys = Union @@ (Keys[exponents[#]] & /@ class);
    shift[r_, key_] := Expand[Lookup[exponents[r], Key[key], 0] - Lookup[exponents[c], Key[key], 0]];
    least = Association[Function[key, key -> Min[shift[#, key] & /@ class]] /@ keys];
    (* The sum over the common denominator of the prefactor ratios, in Horner
       form in the polynomial bases, those with the fewest distinct powers
       outermost: one Together or Expand of the whole sum, or a sum of
       products each expanded to the full degree, costs several times more.
       A factor of the denominator, of one parameter, that divides the sum
       cancels. *)
    ratios = Together[ratio[#, c]] & /@ class;
    d = PolynomialLCM @@ (Denominator /@ ratios);
    polynomial = Select[keys, !MatchQ[#, {"Constant", _}] &];
    polynomial = polynomial[[Ordering[Length[Union[Function[r, shift[r, #]] /@ class]] & /@ polynomial]]];
    numerator = psdHornerSum[MapThread[Function[{q, r}, {shift[r, #] - least[#] & /@ polynomial,
      Cancel[d/Denominator[q]] Numerator[q] r["Numerator"] *
        Times @@ (Function[key, power[key, shift[r, key] - least[key]]] /@ Complement[keys, polynomial])}], {ratios, class}],
      If[ListQ[#], #[[2]], #] & /@ polynomial];
    If[numerator === 0, Return[Append[c, "Numerator" -> 0]]];
    Do[With[{v = First[Variables[item[[1]]]], point = zero[item[[1]], Variables[item[[1]]]]},
        Do[If[point =!= None && Expand[numerator /. point] =!= 0 || PolynomialRemainder[numerator, item[[1]], v] =!= 0, Break[]];
          numerator = Expand[PolynomialQuotient[numerator, item[[1]], v]]; d = Cancel[d/item[[1]]], {item[[2]]}]],
      {item, Select[FactorList[d], !NumericQ[#[[1]]] &]}];
    (* Cancel in exact arithmetic before numerical code emission:
         F^k (F - i0)^e = (F - i0)^(e+k).
       Otherwise removable zeros become spurious higher poles numerically.
       A point of the zero set of the base decides most cases without
       division. *)
    cancel[base_, exponent_] := Module[{quotient, remainder, k = 0, point = zero[base, z]},
      While[point === None || Expand[numerator /. point] === 0,
        {quotient, remainder} = PolynomialReduce[numerator, {base}, z];
        If[remainder =!= 0, Break[]];
        numerator = First[quotient]; k++];
      {base, Simplify[exponent + k]}];
    fs = Select[cancel @@@ ({#, Expand[Lookup[exponents[c], Key[#], 0] + least[#]]} & /@
      Select[keys, !ListQ[#] &]), #[[2]] =!= 0 &];
    contour = If[c["Contour"] === None, None, With[{item = cancel[c["Contour"]["F"],
        Expand[c["Contour"]["Exponent"] + least[{"Contour", c["Contour"]["F"]}]]]},
      If[IntegerQ[item[[2]]] && item[[2]] >= 0,
        numerator = Expand[numerator item[[1]]^item[[2]]]; None,
        <|"F" -> item[[1]], "Exponent" -> item[[2]]|>]]];
    <|"Prefactor" -> rest[c] (Times @@ (power[#, Expand[Lookup[exponents[c], Key[#], 0] + least[#]]] & /@
        Select[keys, MatchQ[#, {"Constant", _}] &]))/d, "Variables" -> z,
      "Factors" -> fs, "Numerator" -> numerator, "Contour" -> contour|>];
  Select[combine /@ classes, #["Numerator"] =!= 0 &]
];

(* Each deformation component vanishes at its own coordinate endpoints;
   face zeros can still deform tangentially. Distinct split points,
   x = p z and x = 1 - (1-p) z, avoid coincident endpoints of equal
   coefficients when subsequent sectors meet coordinate corners. Only the
   variables of the contour polynomial deform. *)
psdSplit[record_Association] := If[record["Contour"] === None, {record},
  Fold[Function[{list, k}, Flatten[Function[rec, With[{x = rec["Variables"][[k]], p = (k + 2)/(2 k + 5)},
      Function[{map, jacobian}, Join[rec, <|"Prefactor" -> rec["Prefactor"] jacobian,
        "Factors" -> ({Expand[#[[1]] /. x -> map], #[[2]]} & /@ rec["Factors"]),
        "Numerator" -> Expand[rec["Numerator"] /. x -> map],
        "Contour" -> Join[rec["Contour"], <|"F" -> Expand[rec["Contour"]["F"] /. x -> map]|>]|>]] @@@
        {{p x, p}, {1 - (1 - p) x, 1 - p}}]] /@ list]], {record},
    Select[Range[Length[record["Variables"]]], !FreeQ[record["Contour"]["F"], record["Variables"][[#]]] &]]];

(* A sample point inside the domain: simplices at normalized positive
   weights, other variables at positive values. *)
psdSample[expr_, simplices_List] := Module[{vars = DeleteDuplicates@Cases[expr, $psdVariable, {0, Infinity}], fixed},
  fixed = Flatten[Function[xs, With[{w = Table[1/(2 + Prime[i]/7), {i, Length[xs]}]}, Thread[xs -> w/Total[w]]]] /@ simplices];
  Join[fixed, Thread[# -> Table[1/(3 + Prime[i]/11), {i, Length[#]}]] &[Complement[vars, First /@ fixed]]]];

(* The integrand of one term group as parts of fixed non-integer powers:
   the sums holding such powers are distributed, each product of them is one
   part with its rational coefficient. For a virtual loop a part splits
   further by its product of loop propagators. A loop without propagators is
   scaleless. *)
psdParts[rest_, kin_Association] := Catch[Flatten[Module[{powers, symbols, monomials},
  powers = DeleteDuplicates@Cases[rest, Power[_, e_] /; !IntegerQ[e], {0, Infinity}];
  symbols = Array[psdPW, Length[powers]];
  monomials = psdMonomials[rest /. Thread[powers -> symbols], symbols];
  If[monomials === None, Throw[None, psdTag]];
  KeyValueMap[Function[{monomial, coefficient}, With[{parts = psdLoopParts[coefficient, kin]},
    If[parts === None, Throw[None, psdTag]];
    Map[Join[#, <|"Expression" -> (monomial /. Thread[symbols -> powers]) #["Expression"]|>] &, parts]]], monomials]]], psdTag];

psdLoopParts[body_, kin_Association] := Catch[Module[{props, pv, groups, loop = Join[kin["LoopComponents"], {psdLL}]},
  If[kin["Virtual"] === {}, Throw[{<|"Expression" -> body, "Prefactor" -> 1, "Contour" -> None,
    "Linear" -> {}, "Simplex" -> {}|>}, psdTag]];
  props = DeleteDuplicates@Cases[body, _psdProp, {0, Infinity}];
  pv = Array[psdPV, Length[props]];
  groups = psdMonomials[body /. Thread[props -> pv], pv];
  If[groups === None, Throw[None, psdTag]];
  DeleteCases[KeyValueMap[Function[{monomial, coefficient}, Module[{powers = -Exponent[monomial, pv],
      chosen, numerators, feynman},
    If[!AllTrue[powers, IntegerQ[#] && # >= 0 &], Throw[None, psdTag]];
    chosen = Flatten@Position[powers, _?Positive];
    If[chosen === {}, Return[None, Module]];
    numerators = psdMonomials[coefficient, loop];
    If[numerators === None || !AllTrue[Keys[numerators], PolynomialQ[#, loop] &], Throw[None, psdTag]];
    feynman = psdFeynman[props[[chosen]], powers[[chosen]], numerators, kin];
    Which[feynman === None, Throw[None, psdTag], feynman === 0, None,
      True, <|"Expression" -> feynman["Measure"] feynman["Rational"], "Prefactor" -> feynman["Prefactor"],
        "Contour" -> <|"F" -> feynman["F"], "Exponent" -> feynman["FExponent"], "Sigma" -> feynman["Sigma"]|>,
        "Linear" -> feynman["Linear"], "Simplex" -> {Complement[feynman["Variables"], feynman["Linear"]]}|>]]], groups], None]
], psdTag];

(* At a numerical point a measured scalar delta may fix the remaining
   coordinate of a two-part simplex. A scalar theta affine in the squared
   radial variable sets its integration interval. Shells and total-momentum
   deltas still determine the frame, the measure and all dot products. *)
psdNumericalKinematics[dists_List, frame_Association, integral_Association, point_List] := Module[
  {angular, base, fraction, kin, xs, u = psdT[1], chart, units, scalar, argument, slope, root,
   jacobian = 1, constant, quadratic, sign, squared, external, deltas},
  angular = Cases[dists, h_HeavisideTheta /; !MatchQ[First[h], _Indexed] && !FreeQ[h, _Dot]];
  If[angular === {}, Return[psdKinematics[dists, frame, integral, point]]];
  If[Length[angular] =!= 1, Return[None]];
  deltas = Cases[dists, h_DiracDelta /; !MatchQ[h, DiracDelta[Dot[a_, _, a_]]]];
  fraction = Complement[deltas, Lookup[Lookup[integral, "Constraints", {}], "Distribution", {}]];
  external = Select[fraction, FreeQ[#, _Dot] &&
    FreeQ[#, Alternatives @@ Lookup[integral["Integration"]["Variables"], "Variable"]] &];
  If[AnyTrue[external, Function[h, With[{v = First[h] /. point}, NumberQ[v] && v != 0]]], Return[0]];
  If[external =!= {} || Length[fraction] > 1, Return[None]];
  base = Complement[dists, Join[angular, fraction]];
  kin = psdKinematics[base, frame, integral, point];
  If[!AssociationQ[kin] || kin["Virtual"] =!= {} || kin["HalfLines"] =!= {} ||
     kin["Scale"] === None || kin["Kernel"] =!= None || !MatchQ[kin["Simplices"], {{_, _}}] ||
     kin["Balance"] =!= None, Return[None]];
  xs = First[kin["Simplices"]]; chart = Thread[xs -> {u, 1 - u}]; units = {u};
  scalar[e_] := Together[psdRest[e, kin, frame["Metric"]] /. chart /. point];
  If[fraction =!= {},
    argument = scalar[First[First[fraction]]]; slope = Coefficient[argument, u];
    If[!PolynomialQ[argument, u] || Exponent[argument, u] =!= 1 || !RealValuedNumberQ[slope], Return[None]];
    root = -(argument /. u -> 0)/slope;
    If[!RealValuedNumberQ[root] || root == 0 || root == 1, Return[None]];
    If[root < 0 || root > 1, Return[0]];
    chart = chart /. u -> root; units = {}; jacobian = 1/Abs[slope]];
  argument = scalar[First[First[angular]]];
  constant = Together[argument /. psdLam -> 0]; quadratic = Together[Coefficient[argument, psdLam, 2]];
  If[!FreeQ[{constant, quadratic}, psdLam] || Together[argument - constant - quadratic psdLam^2] =!= 0, Return[None]];
  sign[e_] := If[units === {}, If[RealValuedNumberQ[e], Sign[e], 0],
    psdSign[Numerator[e], units, {}] psdSign[Denominator[e], units, {}]];
  If[sign[constant] sign[quadratic] =!= -1, Return[None]];
  squared = Together[-constant/quadratic];
  Join[kin, <|"Measure" -> jacobian (kin["Measure"] /. chart), "Simplices" -> {},
    "Dot" -> With[{dot = kin["Dot"], rules = chart}, Function[{a,b}, dot[a,b] /. rules]],
    "Kernel" -> <|"SquaredBound" -> squared, "Direction" -> sign[constant], "Units" -> units|>|>]
];

(* A cut state of fixed total momentum P: the deltas fix n.P, nbar.P and the
   transverse part. Every other factor depends on the invariants of the
   momenta, and n on its own on the products n.p_i of at most two detected
   particles r, s, so the integrand is averaged over the direction of n in the
   rest frame of P. The support is parametrized by the pair r, s:
     two particles: a point;
     three: s_ij = P^2 y_k, a simplex y, with weight (y_1 y_2 y_3)^(D/2-2);
     four: x_r, x_s = 2 P.p/P^2, z = (1-cos)/2 between them, and the two-body
       decay of R = P - p_r - p_s, R^2 = s = P^2 (1 - x_r - x_s + x_r x_s z) > 0,
       x_s = w (1-x_r)/(1-x_r z).
   Averages over the directions k = (1, omega) of a rest frame of d = D - 1
   space dimensions are those of psdSphere. *)

(* The average over S^(d-1), c = (d-1)/2, of Prod l_i^-nu_i Sum c_ab u_1^a u_2^b
   for lines l_i = V_i.k with energies a_i and products m_ij = V_i.V_j, and
   massless numerators u_1, u_2 (energies ua, products um with the lines and
   ub with each other): with the reference line of energy 1 and power
   nu_0 = 2 c - Sum nu + a + b the integrand is projective,
     Gamma[2c]/(Prod Gamma[nu] Gamma[nu_0]) Integrate[t_0^(nu_0-1) Prod t^(nu-1) W^-c],
     W = t_0^2 + 2 t_0 t.a + t.m.t,
   on a simplex; a numerator u^a is the a-th derivative (-d/dt_u)^a at t_u = 0.
   A massless line is integrated exactly. {integrand, simplex}. *)
(* Exact 1-line massive spherical average over S^(d-1), d = 2c + 1, of
   Sum_n c_n (q.k)^n / (V.k)^nu1 for massless q (q^2 = 0) and timelike V
   (a = V_0, m = V^2 > 0, v^2 = a^2 - m, p = a q_0 - V.q). Multiplying by
   (a + v cos(theta))^nu1 / (a^2 - v^2 cos^2(theta))^nu1 drops odd powers of
   cos(theta) = 1 - t in [0, 1]. Each negative power v^(-2k) multiplies a
   polynomial in u = cos^2(theta) orthogonal to 1..u^(k-1) under
   u^(-1/2) (1-u)^(c-1), so k exact integrations by parts cancel v^(-2k)
   and leave a unit-interval integral over t with denominator
   D = a^2 t(2-t) + m(1-t)^2 to power -(nu1 + k), with k <= Floor[n/2]. *)
psdSphereIbpStep[poly_, u_, c_, s_] := Module[{ps = CoefficientList[Expand[poly], u], d, r},
  d = Length[ps] - 1;
  If[d < 1, Return[0]];
  r = ConstantArray[0, d];
  r[[d]] = -ps[[d + 1]]/(c + 2 s + d - 5/2);
  Do[r[[j]] = ((s - 1/2 + j) r[[j + 1]] - ps[[j + 1]])/(c + 2 s + j - 5/2), {j, d - 1, 1, -1}];
  Together[r . u^Range[0, d - 1]]];

psdSphereOneLineFormula[nu1_Integer, n_Integer, c_] := psdSphereOneLineFormula[nu1, n, c] = Module[
  {z, u, v, avg, expr, even, maxK, posPart, uSub = (1 - psdST)^2, omSub = psdST (2 - psdST), out},
  avg = Sum[Binomial[n, 2 r] (Pochhammer[1/2, r]/Pochhammer[c, r]) *
    (psdSQ - (psdSP/v) z)^(n - 2 r) ((psdSQ^2 - psdSP^2/v^2) (1 - z^2))^r, {r, 0, Floor[n/2]}];
  expr = Expand[avg (psdSA + v z)^nu1];
  even = Expand[(expr + (expr /. z -> -z))/2 /. z^(k_?EvenQ) :> u^(k/2)];
  maxK = Max[0, -Exponent[even, v, Min]/2];
  posPart = Expand[(even - Sum[Coefficient[even, v, -2 k] v^(-2 k), {k, 1, maxK}]) /.
    v^(k_?EvenQ) :> (psdSA^2 - psdSM)^(k/2)];
  out = <|0 -> Expand[posPart /. u -> uSub]|>;
  Do[With[{ck = Expand[Coefficient[even, v, -2 k]]},
    If[ck =!= 0, With[{qk = Nest[{#[[1]] + 1, psdSphereIbpStep[#[[2]], u, c, #[[1]]]} &, {1, ck}, k][[2]]},
      out[k] = Expand[(-1)^k Pochhammer[nu1, k] uSub^k (qk /. u -> uSub)]]]], {k, 1, maxK}];
  out];

psdSphereOneLine[nu1_Integer, a1_, m11_, c_, numerator_Association, q0_, mq1_] := Module[
  {t = psdT["sphere"], p = Expand[a1 q0 - mq1], subs, byK = <||>, norm, dBase, om},
  subs = {psdSA -> a1, psdSM -> m11, psdSQ -> q0, psdSP -> p, psdST -> t};
  KeyValueMap[Function[{e, coef},
    KeyValueMap[Function[{k, poly},
      byK[k] = Lookup[byK, k, 0] + coef (poly /. subs)],
      psdSphereOneLineFormula[nu1, Total[e], c]]], numerator];
  norm = 2 Gamma[c + 1/2]/(Sqrt[Pi] Gamma[c]);
  om = t (2 - t);
  dBase = Expand[a1^2 om + m11 (1 - t)^2];
  DeleteCases[KeyValueMap[Function[{k, num},
    With[{expanded = Expand[num]},
      If[expanded === 0, Nothing, {norm om^(c - 1 + k) dBase^(-nu1 - k) expanded, {}, {t}}]]], byK], Nothing]];

psdSphere[nu_List, a_List, m_List, c_, numerator_Association, ua_List, um_List, ub_] := Module[
  {t0 = psdX["sphere", Unique[]], t, w, j, n0 = 2 c - Total[nu], as, bs, big, terms, zero, slope, linear},
  t = Table[psdX["sphere", Unique[]], {Length[nu]}];
  w = t0^2 + 2 t0 Total[t a] + Total[m Outer[Times, t, t], 2];
  j = SelectFirst[Range[Length[nu]], Together[m[[#, #]]] === 0 &, None];
  linear = Table[2 (t0 ua[[i]] + Total[t um[[i]]]), {i, Length[ua]}];
  If[j =!= None, zero = w /. t[[j]] -> 0; slope = 2 (t0 a[[j]] + Total[Delete[t m[[j]], j]])];
  terms = KeyValueMap[Function[{e, coefficient}, With[{n = Total[e]},
      coefficient (-1)^n (Times @@ (e!)) t0^n/Pochhammer[n0, n] *
        Sum[With[{k = n - l, p = Times @@ MapThread[If[#2 === 0, 1, #1^#2] &, {Append[linear, 2 ub], Append[e - l, l]}]},
            (-1)^k/((e[[1]] - l)! (e[[2]] - l)! l!) *
              If[j === None, Pochhammer[c, k] w^-k p,
                Total[MapIndexed[With[{q = First[#2] - 1}, If[#1 === 0, 0,
                    #1 Pochhammer[nu[[j]], q] Pochhammer[c - nu[[j]], k - q] zero^(q - k) slope^-q]] &, CoefficientList[p, t[[j]]]]]]],
          {l, 0, Min[e]}]]], numerator];
  {Gamma[2 c]/Gamma[n0] t0^(n0 - 1) Total[terms] *
      If[j === None, w^-c Times @@ (t^(nu - 1)/(Gamma /@ nu)),
        zero^(nu[[j]] - c) slope^-nu[[j]] Gamma[c - nu[[j]]]/Gamma[c] Times @@ Delete[t^(nu - 1)/(Gamma /@ nu), j]],
    If[j === None, Prepend[t, t0], Prepend[Delete[t, j], t0]]}];
psdSphere[nu_List, a_List, m_List, c_] := psdSphere[nu, a, m, c, <|{0, 0} -> 1|>, {0, 0}, ConstantArray[0, {2, Length[nu]}], 0];

(* A numerator polynomial in the products u = {p_3.p_1, p_3.p_2} over the
   lines {energy, coefficients of u, power, line} of the decay: written in two
   independent lines, or one line and one of the u, whose coefficients are
   numbers, it cancels them; {numerator, lines} terms with a constant left
   over two independent lines and a polynomial in one u over one direction. *)
psdReduceLines[numerator_, ls0_List, u_List] := Module[{ls = Select[ls0, #[[3]] > 0 &], pair, x = {psdPV["line", 1], psdPV["line", 2]}, basis,
    lines, n, lower, rest},
  If[Expand[numerator] === 0, Return[{}]];
  If[ls === {}, Return[{{Expand[numerator], {}}}]];
  (* 1 = Sum w_i l_i/C for lines whose combination C is free of u *)
  pair = SelectFirst[Subsets[Range[Length[ls]], {2, 3}], Function[set, With[{w = NullSpace[Transpose[ls[[set, 2]]]]},
    Length[w] === 1 && FreeQ[First[w], 0] && Expand[First[w] . ls[[set, 4]]] =!= 0]], None];
  If[pair =!= None, With[{w = First[NullSpace[Transpose[ls[[pair, 2]]]]]}, With[{sum = Expand[w . ls[[pair, 4]]]},
    Return[Join @@ MapThread[psdReduceLines[#1 numerator/sum, MapAt[# - 1 &, ls, {#2, 3}], u] &, {w, pair}]]]]];
  pair = SelectFirst[Subsets[Range[Length[ls]], {2}], Det[ls[[#, 2]]] =!= 0 &, None];
  {lines, basis} = If[pair === None,
    {{1}, {ls[[1, 4]], If[ls[[1, 2, 1]] === 0, u[[1]], u[[2]]]}}, {pair, ls[[pair, 4]]}];
  n = Expand[numerator /. First@Solve[Thread[basis == x], u]];
  lower[k_] := MapAt[# - 1 &, ls, {lines[[k]], 3}];
  rest = n /. x[[1]] -> 0;
  Join[psdReduceLines[Expand[Expand[(n - rest)/x[[1]]] /. Thread[x -> basis]], lower[1], u],
    If[Length[lines] === 1, {{Expand[rest /. x[[2]] -> basis[[2]]], ls}} /. {{0, _}} -> {},
      Join[psdReduceLines[Expand[Expand[(rest - (rest /. x[[2]] -> 0))/x[[2]]] /. Thread[x -> basis]], lower[2], u],
        {{rest /. x[[2]] -> 0, ls}} /. {{0, _}} -> {}]]]];

(* {particles in the integration variables, loops, targets of n.P and nbar.P},
   or None when the distributions do not fix the total momentum. *)
psdTotalMomentum[dists_List, frame_Association, integral_Association, point_List] := Catch[Module[
  {metric = frame["Metric"], ivars = Lookup[integral["Integration"]["Variables"], "Variable"], onshell, thetas, transverse, linear,
   rows, real, matrix, m, total, target, value, constraint},
  onshell = Cases[dists, DiracDelta[Dot[a_, metric, a_]] :> a];
  thetas = Cases[dists, HeavisideTheta[x_] :> (x /. Indexed[v_, {1}] :> v)];
  transverse = Cases[dists, t : Inactive[DiracDelta][_Association] :> t];
  linear = Cases[dists, DiracDelta[x_] /; !MatchQ[x, Dot[a_, metric, a_]] :> x];
  m = Length[onshell];
  If[Length[linear] =!= 2 || Length[transverse] =!= 1 || Length[thetas] =!= m || Length[dists] =!= 2 m + 3 || !MemberQ[{2, 3, 4}, m],
    Throw[None, psdTag]];
  rows = psdLinear[#, ivars] & /@ onshell;
  If[MemberQ[rows, None], Throw[None, psdTag]];
  real = Select[Range[Length[ivars]], AnyTrue[rows[[All, #]], # =!= 0 &] &];
  matrix = rows[[All, real]];
  If[Length[real] =!= m || Abs[Det[matrix]] =!= 1, Throw[None, psdTag]];
  If[Sort[Expand[thetas]] =!= Sort[Expand[onshell]], Throw[None, psdTag]];
  total = Total[onshell];
  target[v_] := Module[{x = SelectFirst[linear, !FreeQ[#, v] &, None], momentum},
    If[x === None, Throw[None, psdTag]];
    momentum = First[Cases[{x}, Dot[v, metric, y_] | Dot[y_, metric, v] :> y, {0, Infinity}]];
    If[Expand[momentum - total] =!= 0, Throw[None, psdTag]];
    value = Replace[x, Dot[v, metric, _] | Dot[_, metric, v] -> psdTotal, {0, Infinity}];
    If[Coefficient[value, psdTotal]^2 =!= 1, Throw[None, psdTag]];
    -(value /. psdTotal -> 0)/Coefficient[value, psdTotal]];
  constraint = SelectFirst[integral["Constraints"], #["Distribution"] === First[transverse] &, None];
  If[constraint === None || constraint["Projection"]["Kind"] =!= "OrthogonalProjection" || Lookup[constraint, "Target", 0] =!= 0 ||
      Head[transverse[[1, 1]]["Vector"]] =!= Dot || Expand[Last[transverse[[1, 1]]["Vector"]] - total] =!= 0, Throw[None, psdTag]];
  <|"Rows" -> rows, "Real" -> real, "Inverse" -> Inverse[matrix], "Loops" -> Complement[Range[Length[ivars]], real],
    "Particles" -> m, "Targets" -> ({target[frame["N"]], target[frame["NBar"]]} /. point)|>], psdTag];

(* The scalar products of an integrand in the invariants psdV[i, j] = p_i.p_j,
   psdN[i] = n.p_i, psdLp[a, i] = l_a.p_i, psdLq[a, b] = l_a.l_b, a <= b; the
   loop propagators as psdProp[X, sign]. *)
psdInvariants[rest_, state_Association, frame_Association, ivars_List] := Catch[Module[
  {metric = frame["Metric"], n = frame["N"], nb = frame["NBar"], m = state["Particles"], loops = Length[state["Loops"]], decompose, table,
   q = state["Targets"], g = frame["G"], e, pair},
  decompose[x_] := With[{cs = psdLinear[x, Join[ivars, {n, nb}]]}, If[cs === None, Throw[None, psdTag]];
    Join[cs[[state["Real"]]] . state["Inverse"], cs[[state["Loops"]]], cs[[{-2, -1}]]]];
  pair[i_, j_] := If[i === j, 0, psdV[Min[i, j], Max[i, j]]];
  (* nbar from P = (q1 nbar + q2 n)/g *)
  table = Table[Which[
      i <= m && j <= m, pair[i, j],
      i <= m && j <= m + loops, psdLp[j - m, i], j <= m && i <= m + loops, psdLp[i - m, j],
      i <= m + loops && j <= m + loops, psdLq[Min[i, j] - m, Max[i, j] - m],
      Max[i, j] > m + loops && Min[i, j] > m, If[Min[i, j] > m + loops, If[i === j, 0, g], psdLn],
      True, With[{k = Min[i, j]}, If[Max[i, j] === m + loops + 1, psdN[k], (g Sum[pair[k, l], {l, m}] - q[[2]] psdN[k])/q[[1]]]]],
    {i, m + loops + 2}, {j, m + loops + 2}];
  e = rest /. Dispatch[Function[d, d -> Expand[decompose[d[[1]]] . table . decompose[d[[3]]]]] /@
    Union[Cases[rest, Dot[_, metric, _], {0, Infinity}]]];
  e = e /. BoundaryValuePower[x_, p_, s_, w_] :> Which[
    FreeQ[x, _psdLp | _psdLq], x^p,
    IntegerQ[p] && p < 0 && NumericQ[s w] && s w != 0, psdProp[Expand[x], Sign[s w]]^p,
    True, Throw[None, psdTag]];
  If[!FreeQ[e, psdLn | Dot], Throw[None, psdTag]];
  e], psdTag];

(* The integrand as parts of fixed powers: {non-integer powers and Gamma
   functions, {{base, power}..} of the denominators, numerator polynomial}. *)
psdInvariantParts[e_] := Module[{powers, symbols, denominators, ds, outer},
  powers = DeleteDuplicates@Cases[e, _Gamma | (Power[_, k_] /; !IntegerQ[k]), {0, Infinity}];
  symbols = Array[psdPW, Length[powers]];
  outer = psdMonomials[e /. Thread[powers -> symbols], symbols];
  Join @@ KeyValueMap[Function[{monomial, coefficient},
    denominators = DeleteDuplicates@Cases[coefficient, Power[b_, k_Integer?Negative] /; !FreeQ[b, _psdV | _psdProp] :> b, {0, Infinity}];
    ds = Array[psdPV, Length[denominators]];
    KeyValueMap[Function[{key, numerator}, {monomial /. Thread[symbols -> powers],
        Select[Transpose[{denominators, -Exponent[key, ds]}], #[[2]] =!= 0 &], numerator}],
      psdMonomials[coefficient /. Power[b_, k_Integer?Negative] /; MemberQ[denominators, b] :>
        ds[[First@FirstPosition[denominators, b, None, {1}, Heads -> False]]]^k, ds]]], outer]];

(* The loop integrals of a part over the external momenta p_1..p_m: a list of
   {expression in the invariants, simplices of Feynman parameters}. F of one
   sign gives (F - i s 0)^e = |F|^e, times Exp[-I Pi s e] for F < 0. *)
psdLoopIntegral[{}, numerator_, _, 0, _] := {{numerator, {}}};
psdLoopIntegral[props_List, numerator_, m_Integer, loops_Integer, dim_] := Catch[Module[
  {ge = Table[If[i === j, 0, psdV[Min[i, j], Max[i, j]]], {i, m}, {j, m}], directions, invariants, one, momentum},
  directions = Function[p, With[{square = Table[Coefficient[p[[1, 1]], psdLq[Min[a, b], Max[a, b]]]/If[a === b, 1, 2], {a, loops}, {b, loops}]},
      With[{k = SelectFirst[Range[loops], square[[#, #]] =!= 0 &]}, square[[k]]/square[[k, k]]]]] /@ props;
  (* one loop momentum, its products with the other a numerator:
     {powers, rational factor, parameters}, None for a scaleless integral *)
  one[list_, numerators_, l_, extra_] := Module[{kin, result, scaleless, f},
    kin = <|"LoopComponents" -> Join[Table[psdLp[l, i], {i, m}], If[extra === None, {}, {psdLq[1, 2]}]],
      "LoopGram" -> If[extra === None, ge, ArrayFlatten[{{ge, Transpose[{Table[psdLp[extra, i], {i, m}]}]},
          {{Table[psdLp[extra, i], {i, m}]}, {{psdLq[extra, extra]}}}}]], "Dimension" -> dim|>;
    result = psdFeynman[MapAt[# /. psdLq[l, l] -> psdLL &, #, 1] & /@ list[[All, 1]], list[[All, 2]],
      psdMonomials[numerators /. psdLq[l, l] -> psdLL, Append[kin["LoopComponents"], psdLL]], kin];
    If[result === None, Throw[None, psdTag]];
    If[result === 0, Return[None, Module]];
    result = result /. psdY[i_] :> psdY[l, i];
    f = Expand[result["F"]];
    If[f === 0 || psdScalelessQ[f Total[result["Variables"]], result["Variables"]], Return[None, Module]];
    {result["Prefactor"] result["Measure"] psdFixedSign[f, result["FExponent"], result["Sigma"]], result["Rational"], result["Variables"]}];
  If[loops === 1, With[{r = one[props, numerator, 1, None]}, Throw[If[r === None, {}, {{r[[1]] r[[2]], {r[[3]]}}}], psdTag]]];
  invariants = DeleteDuplicates[directions];
  If[Length[invariants] === 1, Throw[{}, psdTag]];
  If[Length[invariants] === 2,
    (* l'_a = v_a.l: the loops separate *)
    momentum = Inverse[invariants];
    If[Abs[Det[momentum]] =!= 1, Throw[None, psdTag]];
    Module[{map, new, first, second, r1, r2},
      map = Join[Flatten@Table[psdLp[a, i] -> Sum[momentum[[a, b]] psdLp[b, i], {b, 2}], {a, 2}, {i, m}],
        Flatten@Table[psdLq[a, b] -> Expand[Sum[momentum[[a, c]] momentum[[b, d]] psdLq[Min[c, d], Max[c, d]], {c, 2}, {d, 2}]], {a, 2}, {b, a, 2}]];
      new = {MapAt[Expand[# /. map] &, #[[1]], 1], #[[2]]} & /@ props;
      {first, second} = Table[new[[Flatten@Position[directions, v, {1}]]], {v, invariants}];
      r1 = one[first, numerator /. map, 1, 2];
      If[r1 === None, Throw[{}, psdTag]];
      r2 = one[second, r1[[2]], 2, None];
      Throw[If[r2 === None, {}, {{r1[[1]] r2[[1]] r2[[2]], {r1[[3]], r2[[3]]}}}], psdTag]]];
  psdTwoLoops[props, numerator, m, ge, dim]], psdTag];

(* A polynomial of one sign to a power, F - i s 0 its boundary value. *)
psdFixedSign[f_, e_, s_] := With[{signs = DeleteDuplicates[Sign[Last[#]] & /@ CoefficientRules[f, DeleteDuplicates@Cases[f, _psdY | _psdV, {0, Infinity}]]]},
  Switch[signs, {1}, f^e, {-1}, (-f)^e Exp[-I Pi s e], _, Throw[None, psdTag]]];

(* Whether the Newton polytope of U F has no full dimension on the simplex. *)
psdScalelessQ[p_, ys_List] := With[{exponents = First /@ CoefficientRules[Expand[p], ys]},
  MatrixRank[Append[(# - First[exponents]) & /@ exponents, ConstantArray[1, Length[ys]]]] < Length[ys]];

(* Two coupled loops with quadratic lines X_j of one i s 0 on external momenta
   of Gram matrix ge. The numerator is written in the lines and the invariants
   completing them; a line or an invariant of power -j <= 0 is the derivative
   (-d/dy)^j at y = 0:
     Integral[Prod (X_j + i s 0)^-nu_j] = (-1)^N (i s)^2 Pi^D Gamma[N-D]/Prod Gamma[nu_j]
       Integral[Prod y^(nu-1) U^(N-3D/2) (F - i s 0)^(D-N)],
   sum y X = l.A.l + 2 b.l + C, U = det A, F = b.adj(A).b - U C. *)
psdTwoLoops[props_List, numerator_, m_Integer, ge_List, dim_] := Module[
  {symbols, forms, basis, x, solution, sigma, terms, matrix},
  sigma = DeleteDuplicates[props[[All, 1, 2]]];
  If[Length[sigma] =!= 1, Throw[None, psdTag]]; sigma = First[sigma];
  symbols = Join[Flatten@Table[psdLp[a, i], {a, 2}, {i, m}], {psdLq[1, 1], psdLq[1, 2], psdLq[2, 2]}];
  forms = Expand /@ props[[All, 1, 1]];
  matrix = Table[Coefficient[f, s], {f, forms}, {s, symbols}];
  If[MatrixRank[matrix] =!= Length[forms], Throw[None, psdTag]];
  basis = forms;
  Do[If[MatrixRank[Append[matrix, Coefficient[s, symbols]]] > Length[matrix], AppendTo[matrix, Coefficient[s, symbols]]; AppendTo[basis, s]],
    {s, symbols}];
  x = Array[psdPV, Length[basis]];
  solution = First@Solve[Thread[basis == x], symbols];
  terms = psdMonomials[numerator /. solution, x];
  If[!AllTrue[Keys[terms], PolynomialQ[#, x] &], Throw[None, psdTag]];
  terms = GroupBy[KeyValueMap[{Join[props[[All, 2]], ConstantArray[0, Length[basis] - Length[props]]] - Exponent[#1, x], #2} &, terms],
    (UnitStep[#[[1]] - 1] &)];
  DeleteCases[KeyValueMap[Function[{support, list}, Module[
      {on = Flatten@Position[support, 1], off = Flatten@Position[support, 0], y, form, a, b, c, u, f, u0, f0, ys, total, top, n0},
    If[on === {}, Return[None, Module]];
    y = Array[psdY["loops", #] &, Length[basis]]; ys = y[[on]];
    form = Expand[y . basis];
    a = {{Coefficient[form, psdLq[1, 1]], Coefficient[form, psdLq[1, 2]]/2}, {Coefficient[form, psdLq[1, 2]]/2, Coefficient[form, psdLq[2, 2]]}};
    b = Table[Coefficient[form, psdLp[l, i]]/2, {l, 2}, {i, m}];
    c = form /. Thread[symbols -> 0];
    u = Expand[Det[a]];
    f = Expand[a[[2, 2]] b[[1]] . ge . b[[1]] + a[[1, 1]] b[[2]] . ge . b[[2]] - 2 a[[1, 2]] b[[1]] . ge . b[[2]] - u c];
    u0 = u /. Thread[y[[off]] -> 0]; f0 = f /. Thread[y[[off]] -> 0];
    If[u0 === 0 || f0 === 0 || psdScalelessQ[u0 f0, ys], Return[None, Module]];
    (* relative to N_0, the largest N of the support *)
    n0 = Max[Total[First[#]] & /@ list];
    total = Total[Map[Function[item, Module[{nu = item[[1]], n, j, alpha, beta, deg, expansion},
        n = Total[nu]; j = -nu[[off]]; deg = Total[j];
        alpha = n - 3 dim/2; beta = dim - n;
        expansion = If[deg === 0, 1, Module[{series},
          series = Fold[Function[{s, k}, Coefficient[s, y[[off[[k]]]], j[[k]]]],
            Total[Flatten@Table[Product[alpha - i, {i, 0, r - 1}]/r! Product[beta - i, {i, 0, s - 1}]/s! u0^-r f0^-s *
              Expand[If[r === 0, 1, (u - u0)^r] If[s === 0, 1, (f - f0)^s]], {r, 0, deg}, {s, 0, deg - r}]], Range[Length[off]]];
          series (Times @@ (j!))]];
        item[[2]] expansion (-1)^(Total[nu[[on]]]) (Times @@ (ys^(nu[[on]] - 1)/((nu[[on]] - 1)!))) *
          u0^(n - n0) f0^(n0 - n)/Product[n0 - dim - i, {i, n0 - n}]]], list]]; (* Gamma[n-D]/Gamma[n0-D] *)
    {(-1) Pi^dim Gamma[n0 - dim] u0^(n0 - 3 dim/2) total psdFixedSign[f0, dim - n0, sigma], {ys}}]], terms], None]];

(* A projective integrand on a simplex {t0, t1} that is a monomial times one
   power of a linear form, integrated exactly at t0 = 1:
     Integral[t^(a-1) (A + B t)^-c, {t, 0, oo}] = A^(a-c) B^-a Gamma[a] Gamma[c-a]/Gamma[c]. *)
psdBetaSimplex[{expression_, simplex_List}] := Module[{t, product, own, form, a, c},
  If[Length[simplex] =!= 2, Return[{expression, simplex}]];
  t = Last[simplex]; product = psdProduct[expression /. First[simplex] -> 1, psdSample[expression, {}]];
  If[product === None || !FreeQ[product["Numerator"], t], Return[{expression, simplex}]];
  own = Normal[Select[GroupBy[Select[product["Factors"], !FreeQ[#[[1]], t] &], First -> Last, Total], Together[#] =!= 0 &]];
  form = Select[own, First[#] =!= t &];
  If[Length[form] =!= 1 || Exponent[form[[1, 1]], t] =!= 1, Return[{expression, simplex}]];
  a = 1 + Total[Cases[own, (t -> k_) :> k]]; c = -form[[1, 2]];
  {product["Prefactor"] product["Numerator"] (Times @@ (#[[1]]^#[[2]] & /@ Select[product["Factors"], FreeQ[#[[1]], t] &])) *
      (form[[1, 1]] /. t -> 0)^(a - c) Coefficient[form[[1, 1]], t]^-a Gamma[a] Gamma[c - a]/Gamma[c], {}}];

(* The records (psdRecords) of a term group whose cut state has a fixed total
   momentum, None for another form. The four particles are labelled so that
   the non-integer powers hold p_1 and p_2 only, with the fewest lines on the
   decay p_3 + p_4. *)
psdDecayRecords[state_Association, rest_, frame_Association, integral_Association, scalar_List] := Catch[Module[
  {ivars = Lookup[integral["Integration"]["Variables"], "Variable"], dim = integral["Integration"]["Dimension"], m = state["Particles"],
   g = frame["G"], q1, q2, q, area, e, pair, relabel, parts, out = {}},
  {q1, q2} = state["Targets"]; q = 2 q1 q2/g;
  area[k_] := 2 Pi^(k/2)/Gamma[k/2];
  (* a direction distribution, normalized over n, on an integrand free of n *)
  e = psdInvariants[rest /. DirectionDelta[__] -> 1/area[dim - 1], state, frame, ivars];
  If[e === None || !FreeQ[rest, _DirectionDelta] && !FreeQ[e, _psdN], Throw[None, psdTag]];
  e = e /. scalar;
  pair[i_, j_] := psdV[Min[i, j], Max[i, j]];
  relabel[x_, p_] := x /. {psdV[i_, j_] :> pair[p[[i]], p[[j]]], psdN[i_] :> psdN[p[[i]]], psdLp[a_, i_] :> psdLp[a, p[[i]]]};
  parts = psdInvariantParts[e];
  Do[Module[{powers, lines, numerator, kinematics, measure, units = {}, simplices = {}, nu, average, loops},
    {powers, lines, numerator} = part;
    If[!FreeQ[{lines, numerator}, _psdN], Throw[None, psdTag]];
    (* {base, exponent} of the irreducible factors of the non-integer powers *)
    powers = Flatten[Function[f, If[Head[f] === Power, {#[[1]], #[[2]] f[[2]]} & /@ FactorList[Together[f[[1]]]], {{f, 1}}]] /@
      If[Head[powers] === Times, List @@ powers, {powers}], 1];
    measure = Times @@ Power @@@ Select[powers, FreeQ[#, _psdV | _psdN] &];
    powers = Select[powers, !FreeQ[#, _psdV | _psdN] &];
    If[m === 4, Module[{score, choices, r1, r2},
      score[p_] := Module[{ps = relabel[powers, p], ls = relabel[lines, p], dependent},
        dependent[x_] := With[{y = x /. {psdV[1, 4] -> r1 - psdV[1, 3], psdV[2, 4] -> r2 - psdV[2, 3]}}, !FreeQ[Expand[y], psdV[1, 3] | psdV[2, 3]]];
        If[AnyTrue[ps[[All, 1]], dependent[#] || !FreeQ[#, psdN[3] | psdN[4]] &], Nothing,
          {Count[ls, l_ /; dependent[l[[1]]]], Sort[ls], p}]];
      choices = score /@ Permutations[Range[4]];
      If[choices === {}, Throw[None, psdTag]];
      With[{p = Last[First[Sort[choices]]]}, {powers, lines, numerator} = relabel[{powers, lines, numerator}, p]]]];
    nu = Association[Cases[powers, {psdN[i_], k_} :> (i -> -k)]];
    If[Length[nu] > 2, Throw[None, psdTag]];
    loops = psdLoopIntegral[Cases[lines, {_psdProp, _}], numerator, m, Length[state["Loops"]], dim];
    If[loops === None, Throw[None, psdTag]];
    lines = Select[lines, Head[#[[1]]] =!= psdProp &];
    Switch[m,
      2, kinematics = {psdV[1, 2] -> q/2};
        measure *= (Sqrt[q]/2)^(dim - 3) area[dim - 1]/(4 Sqrt[q]),
      3, With[{y = Array[psdX["cut", #] &, 3]}, simplices = {y};
        kinematics = {psdV[1, 2] -> q y[[3]]/2, psdV[1, 3] -> q y[[2]]/2, psdV[2, 3] -> q y[[1]]/2};
        measure *= area[dim - 1] area[dim - 2]/4 (Sqrt[q]/2)^(2 dim - 4) 2^(dim - 3)/q (Times @@ y)^((dim - 4)/2)],
      4, With[{x = psdT["x"], w = psdT["w"], z = psdT["z"], u = {psdV[1, 3], psdV[2, 3]}, r = {psdRr[1], psdRr[2]}, s = psdRr["s"], v = psdRr["v"]},
        Module[{y, values, form, ls, product, sphere},
        units = {x, w, z}; y = w (1 - x)/(1 - x z);
        (* R.p_1, R.p_2, R^2 and p_1.p_2 *)
        values = {r[[1]] -> Together[q x (1 - y z)/2], r[[2]] -> Together[q y (1 - x z)/2], s -> q (1 - x) (1 - w), v -> Together[q x y z/2]};
        kinematics = {psdV[1, 2] -> v, psdV[1, 4] -> r[[1]] - u[[1]], psdV[2, 4] -> r[[2]] - u[[2]], psdV[3, 4] -> s/2};
        measure *= area[dim - 1]^2 area[dim - 2]/16 (Sqrt[q]/2)^(2 dim - 4) (x y)^(dim - 3) (z (1 - z))^((dim - 4)/2) s^((dim - 4)/2) (1 - x)/(1 - x z);
        (* a line c0 + c1 u1 + c2 u2 of p_3 = (R + Sqrt[s] k)/2: {energy, {c1, c2}, power, line} *)
        form[{l_, k_}] := With[{f = Expand[l /. kinematics]}, With[{cs = Coefficient[f, #] & /@ u}, {Expand[(f /. Thread[u -> 0]) + cs . r/2], cs, k, f}]];
        product[{a1_, c1_, ___}, {a2_, c2_, ___}] := Expand[a1 a2 - ((c1 . r) (c2 . r) - s v (c1[[1]] c2[[2]] + c1[[2]] c2[[1]]))/4];
        ls = Select[form /@ lines, #[[2]] =!= {0, 0} &];
        lines = Select[lines, form[#][[2]] === {0, 0} &];
        ls = Map[If[TrueQ[(#[[1]] /. values /. psdSample[units, {}]) < 0], measure *= (-1)^#[[3]]; {-#[[1]], -#[[2]], #[[3]], -#[[4]]}, #] &, ls];
        (* p_3 <-> p_4, u_i -> R.p_i - u_i, to the first form of the lines *)
        loops = Map[Function[term, With[{image = {Expand[term[[1]] /. Thread[u -> r - u]],
            {#[[1]], -#[[2]], #[[3]], Expand[#[[4]] /. Thread[u -> r - u]]} & /@ term[[2]]}},
          If[OrderedQ[{Sort[term[[2, All, 4]]], Sort[image[[2, All, 4]]]}], term, image]]], psdReduceLines[loops[[1, 1]] /. kinematics, ls, u]];
        loops = Join @@ Map[Function[term,
          With[{nu = term[[2, All, 3]], a = term[[2, All, 1]], mMat = Outer[product, term[[2]], term[[2]], 1],
              num = Association[CoefficientRules[term[[1]], u]],
              um = Table[product[{r[[i]]/2, UnitVector[2, i]}, l], {i, 2}, {l, term[[2]]}]},
            If[Length[nu] === 1 && IntegerQ[nu[[1]]] && nu[[1]] >= 1 && Together[mMat[[1, 1]]] =!= 0 &&
                (AllTrue[Keys[num], #[[2]] === 0 &] || AllTrue[Keys[num], #[[1]] === 0 &]),
              With[{idx = If[AllTrue[Keys[num], #[[2]] === 0 &], 1, 2]},
                psdSphereOneLine[nu[[1]], a[[1]], mMat[[1, 1]], (dim - 2)/2, num, r[[idx]]/2, um[[idx, 1]]]],
              sphere = psdSphere[nu, a, mMat, (dim - 2)/2, num, r/2, um, s v/4];
              {{sphere[[1]], {sphere[[2]]}, {}}}]]], loops];
        kinematics = Join[kinematics, values]]]];
    (* the average over the directions of n *)
    average = If[nu === <||>, {1, {}}, With[{i = Keys[nu]}, psdSphere[Values[nu],
      Together[Table[Sum[If[k === j, 0, pair[k, j]], {j, m}]/q, {k, i}] //. kinematics],
      Table[If[k === j, 0, Together[pair[k, j]/q //. kinematics]], {k, i}, {j, i}], (dim - 2)/2]]];
    average = MapAt[q1^-Total[nu] # &, psdBetaSimplex[average], 1];
    Do[Module[{expr, all, sample, product, loopUnits = If[Length[loop] >= 3, loop[[3]], {}]},
        expr = (measure/g average[[1]] (Times @@ (#[[1]]^#[[2]] & /@ DeleteCases[powers, {_psdN, _}])) loop[[1]]/
          (Times @@ (#[[1]]^#[[2]] & /@ lines))) //. kinematics /. scalar;
        all = Join[simplices, DeleteCases[Append[loop[[2]], average[[2]]], {}]];
        sample = psdSample[expr, all];
        product = psdProduct[expr, sample];
        If[product === None, Throw[None, psdTag]];
        If[product["Prefactor"] === 0 || product["Numerator"] === 0, Continue[]];
        AppendTo[out, Join[product, <|"Contour" -> None, "Linear" -> {}, "Simplices" -> all, "HalfLines" -> {}, "Balance" -> None,
          "Units" -> Join[units, loopUnits], "Nonnegative" -> {}, "Sample" -> sample, "Region" -> {"Decay", m}|>]]],
      {loop, loops}]],
    {part, parts}];
  out], psdTag];

(* The records of a stage-02 integral with its scale integrated, or None. The
   point decides signs; only the rules scalar act on the integrand. The region
   of a record is its parametrization. *)
psdRecords[integral_Association, point_List, scalar_List, kinematics_:psdKinematics] := Catch[Module[{frame = psdFrame[integral], groups, out = {}},
  If[frame === None, Throw[None, psdTag]];
  groups = psdTermGroups[integral["Expression"]];
  If[groups === None, Throw[None, psdTag]];
  Do[Module[{state = psdTotalMomentum[group[[1]], frame, integral, point], kin, rest, parts},
      If[state =!= None,
        parts = psdDecayRecords[state, group[[2]], frame, integral, scalar];
        If[parts === None, Throw[None, psdTag]];
        out = Join[out, parts]; Continue[]];
      kin = kinematics[group[[1]], frame, integral, point];
      If[kin === 0, Continue[]];
      If[kin === None, Throw[None, psdTag]];
      rest = psdRest[group[[2]] /. Select[point, Head[First[#]] === Dot &], kin, frame["Metric"]];
      If[rest === None, Throw[None, psdTag]];
      parts = psdParts[rest /. scalar, kin];
      If[parts === None, Throw[None, psdTag]];
      Do[Module[{expr = (kin["Measure"] part["Expression"]) /. scalar, simplices, sample, product, record, scaled},
          simplices = Join[kin["Simplices"], part["Simplex"]];
          sample = psdSample[{expr, part["Contour"]}, simplices];
          product = psdProduct[expr, sample];
          If[product === None, Throw[None, psdTag]];
          If[product["Prefactor"] === 0, Continue[]];
          record = <|"Prefactor" -> part["Prefactor"] product["Prefactor"], "Factors" -> product["Factors"],
            "Numerator" -> product["Numerator"], "Contour" -> (part["Contour"] /. scalar), "Linear" -> part["Linear"],
            "Simplices" -> simplices, "HalfLines" -> kin["HalfLines"], "Balance" -> kin["Balance"], "Sample" -> sample,
            "Region" -> {ToString[{kin["Measure"], simplices, kin["HalfLines"], part["Linear"]}, InputForm]}|>;
          scaled = psdScale[record, Join[kin, <|"Kernel" -> (kin["Kernel"] /. scalar)|>]];
          If[scaled === None, Throw[None, psdTag]];
          If[scaled === 0, Continue[]];
          out = Join[out, Flatten[{scaled}]]], {part, parts}]],
    {group, groups}];
  out
], psdTag];

(* The cube integrals of a stage-02 integral at a point, or None. *)
psdIntegrals[integral_Association, point_List] := With[{records = psdRecords[integral, point, Select[point, Head[First[#]] === Symbol &], psdNumericalKinematics]},
  If[records === None, None, Catch[Join @@ Map[Function[record, With[{cubes = psdCubes[record]},
    If[cubes === None, Throw[None, psdTag], cubes]]], records], psdTag]]];

(* The records of an integral with a kernel minus its local limits, in its
   parameters, for its analytic integration. Positive parameters of the
   assumptions decide the signs; the zero of the integrand has no record. *)
psdRemainderRecords[integral_Association] := Block[{$psdRemainderRecords = True},
  psdRecords[integral, Cases[integral["Assumptions"], Greater[s_Symbol, 0] :> (s -> 1), {0, Infinity}], {}]];

(* The declared ordered limits as pySecDec regulators in their order:
   Laurent steps p -> point (or p -> relation(point + r) of a coordinate),
   one principal-parts step of a parameter p at P with p -> location + u,
   and as the last step the remainder at P: its limit p -> P, or its Laurent
   series in p about P through order K, the coefficients of u^0..u^K. The
   point of that series is P with the relations of the coordinates, as the
   ordered limits write it. *)
psdSteps[limits_List] := Module[{principal, final = <||>, steps = limits, regulators = {}, rules = {}, orders = {}, coordinates = {}},
  If[!AllTrue[limits, AssociationQ[#] && KeyExistsQ[#, "Operation"] &], Return[None]];
  principal = Select[limits, #["Operation"] === "PrincipalParts" &];
  If[principal =!= {},
    final = Last[limits]; steps = Most[limits];
    If[Length[principal] > 1 || !MemberQ[{"Limit", "Laurent"}, final["Operation"]] || KeyExistsQ[final, "Coordinate"] ||
        final["Parameter"] =!= principal[[1, "Parameter"]] || final["Point"] =!= principal[[1, "Point"]], Return[None]]];
  If[!AllTrue[steps, MemberQ[{"Laurent", "PrincipalParts"}, #["Operation"]] &], Return[None]];
  Do[Which[
      step["Operation"] === "Laurent",
        With[{reg = psdR[Length[regulators] + 1], c = Lookup[step, "Coordinate", step["Parameter"]]},
          AppendTo[regulators, reg]; AppendTo[orders, step["Order"]];
          AppendTo[coordinates, <|"Regulator" -> reg, "Variable" -> c, "Point" -> step["Point"], "Order" -> step["Order"],
            "Parameter" -> step["Parameter"], "Relation" -> Lookup[step, "Relation", c]|>];
          AppendTo[rules, step["Parameter"] -> (Lookup[step, "Relation", c] /. c -> step["Point"] + reg)]],
      step["Operation"] === "PrincipalParts", AppendTo[regulators, psdU]; AppendTo[orders, None]],
    {step, steps}];
  If[principal === {}, Return[<|"Regulators" -> regulators, "Orders" -> orders, "Rules" -> rules,
    "Coordinates" -> coordinates, "Principal" -> None|>]];
  <|"Regulators" -> regulators, "Orders" -> orders, "Rules" -> rules, "Coordinates" -> coordinates,
    "Principal" -> <|"Parameter" -> principal[[1, "Parameter"]], "Point" -> (principal[[1, "Point"]] /. rules),
      "OriginalPoint" -> principal[[1, "Point"]],
      "Index" -> First@FirstPosition[regulators, psdU],
      "Final" -> final["Operation"], "Order" -> Lookup[final, "Order", 0],
      "SeriesPoint" -> Fold[#1 /. #2["Parameter"] -> #2["Relation"] &, final["Point"], coordinates]|>|>
];

(* Expressions for sympy: integration variables x1.., regulators by name. *)
psdSympy[e_, names_List] := Module[{symbols = Table[Symbol["psdOut`" <> n[[2]]], {n, names}], text},
  text = Block[{$ContextPath = {"System`"}, $Context = "psdOut`"},
    ToString[e /. Thread[names[[All, 1]] -> symbols], InputForm, PageWidth -> Infinity]];
  If[!StringFreeQ[text, "`"], Return[$Failed]];
  StringReplace[text, {"Gamma[" -> "gamma(", "Log[" -> "log(", "Sqrt[" -> "sqrt(", "^" -> "**",
    "[" -> "(", "]" -> ")", "Pi" -> "pi"}]];

(* generate_fan builds a cone for every product of the terms of all polynomials.
   Only a vertex of their Minkowski sum gives a cone of full dimension, the others
   give no sector, and it has one decomposition whose partial sums are vertices.
   The sum is built one polynomial at a time and kept to its vertices. *)
psdFanScript[] := {
  "import itertools, os",
  "import numpy as np",
  "import pySecDec.decomposition.geometric as geometric",
  "from pySecDec.algebra import Polynomial",
  "from pySecDec.polytope import Polytope",
  "hulls = itertools.count()",
  "def extreme(points):",
  "    if len(points) <= 2:",
  "        return np.arange(len(points))",
  "    polytope = Polytope(vertices=points)",
  "    polytope.complete_representation(workdir='hull_%d_%d' % (os.getpid(), next(hulls)))",
  "    index = {tuple(row): k for k, row in enumerate(points.tolist())}",
  "    return np.array(sorted(index[tuple(row)] for row in polytope.vertices.tolist()))",
  "def vertex_factors(expolists):",
  "    totals, chosen = np.zeros((1, expolists[0].shape[1]), dtype=np.int64), [()]",
  "    for exponents in expolists:",
  "        exponents = np.unique(exponents, axis=0)",
  "        exponents = exponents[extreme(exponents)]",
  "        sums = (totals[:, None, :] + exponents[None, :, :]).reshape(-1, totals.shape[1])",
  "        unique, inverse, counts = np.unique(sums, axis=0, return_inverse=True, return_counts=True)",
  "        last = np.zeros(len(unique), dtype=np.int64)",
  "        last[inverse.ravel()] = np.arange(len(sums))",
  "        kept = last[np.flatnonzero(counts == 1)]",
  "        kept = kept[extreme(sums[kept])]",
  "        totals = sums[kept]",
  "        chosen = [chosen[k // len(exponents)] + (exponents[k % len(exponents)],) for k in kept]",
  "    return chosen",
  "def generate_fan(*polynomials):",
  "    n = polynomials[0].number_of_variables",
  "    # In the nonnegative orthant the constant monomial minimizes every weight.",
  "    # A base with this monomial imposes no additional cone inequalities.",
  "    expolists = [poly.expolist for poly in polynomials if not poly.has_constant_term()]",
  "    if not expolists:",
  "        return [np.identity(n, dtype=int)]",
  "    identity = Polynomial(np.identity(n, dtype=int), np.ones(n, dtype=int), copy=False)",
  "    fan = []",
  "    for factor in vertex_factors(expolists):",
  "        cone = np.vstack(tuple(e - f.reshape(1, n) for e, f in zip(expolists, factor)))",
  "        cone_poly = Polynomial(cone, np.ones(len(cone), dtype=int), copy=False)",
  "        cone_poly += identity",
  "        for i, hyperplane in enumerate(cone_poly.expolist):",
  "            if (len(hyperplane) > 1 and (hyperplane > 0).all()) or (hyperplane == 0).all():",
  "                cone_poly.coeffs[i] = 0",
  "        cone = cone_poly.simplify().expolist",
  "        if (len(cone) >= n and not (cone < 0).all(axis=1).any() and",
  "                not any((hyperplane == cone).all(axis=-1).any() for hyperplane in -cone)):",
  "            fan.append(cone)",
  "    return fan",
  "geometric.generate_fan = generate_fan"};

psdAnalyzeScript[] := StringRiffle[{
  Sequence @@ psdFanScript[],
  "import json, sys",
  "sys.path.insert(0, " <> ToString[FileNameJoin[{$EFTrixKernelDirectory, "Backends", "PySecDec"}], InputForm] <> ")",
  "from functools import partial",
  "from multiprocessing import Pool",
  "import sympy as sp",
  "from pySecDec.algebra import Polynomial, ExponentiatedPolynomial",
  "from pySecDec.decomposition.common import Sector",
  "from pySecDec.decomposition.geometric import geometric_decomposition_ku",
  "from EndpointSectors import decompose_corners",
  "from SectorGeometry import fan_key, matrix_key, share_geometry",
  "data = json.load(open('analyze.json'))",
  "regulators = [sp.Symbol(r) for r in data['regulators']]",
  "def forms(k):",
  "    item = data['integrals'][k]",
  "    xs = [sp.Symbol(v) for v in item['variables']]",
  "    symbols = xs + regulators",
  "    cast = []",
  "    for base, exponent in item['polynomials']:",
  "        p = Polynomial.from_expression(base, symbols)",
  "        cast.append(ExponentiatedPolynomial(p.expolist, p.coeffs, Polynomial.from_expression(exponent, symbols), symbols))",
  "    found = set()",
  "    local_fans, local_tris = {}, {}",
  "    prev_fan, prev_tri = geometric.generate_fan, geometric.triangulate",
  "    def memo_fan(*polynomials):",
  "        key = fan_key(polynomials)",
  "        if key not in local_fans:",
  "            local_fans[key] = prev_fan(*polynomials)",
  "        return local_fans[key]",
  "    def memo_tri(cone, normaliz, workdir, *, switch_representation=False):",
  "        if switch_representation:",
  "            key = matrix_key(cone), normaliz",
  "            if key not in local_tris:",
  "                local_tris[key] = prev_tri(cone, normaliz, workdir, switch_representation=True)",
  "            return local_tris[key]",
  "        return prev_tri(cone, normaliz, workdir, switch_representation=False)",
  "    geometric.generate_fan = memo_fan",
  "    geometric.triangulate = memo_tri",
  "    try:",
  "        decompose = partial(geometric_decomposition_ku, workdir='normaliz-%d' % k)",
  "        for sector in decompose_corners(decompose, Sector(cast), range(len(xs)), principal=regulators[-1]):",
  "            exponents = []",
  "            for i in range(len(xs)):",
  "                total = sp.Integer(int(sector.Jacobian.expolist[0, i]))",
  "                for product in sector.cast:",
  "                    monomial = product.factors[0]",
  "                    total += int(monomial.expolist[0, i]) * sp.sympify(str(monomial.exponent))",
  "                exponents.append(str(sp.expand(total)))",
  "            found.add(tuple(exponents))",
  "    finally:",
  "        geometric.generate_fan = prev_fan",
  "        geometric.triangulate = prev_tri",
  "    return [list(f) for f in sorted(found)]",
  "indices = {}",
  "first = [indices.setdefault((tuple(item['variables']), tuple(map(tuple, item['polynomials']))), k)",
  "         for k, item in enumerate(data['integrals'])]",
  "if indices:",
  "    workers = min(data['workers'], len(indices))",
  "    rep_items = [data['integrals'][k] for k in indices.values()]",
  "    with share_geometry(rep_items, workers, regulators=data['regulators'], principal=data['regulators'][-1]):",
  "        with Pool(workers) as pool:",
  "            unique = dict(zip(indices.values(), pool.map(forms, indices.values(), chunksize=1)))",
  "    result = [unique[k] for k in first]",
  "else:",
  "    result = []",
  "json.dump(result, open('analyze-result.json', 'w'))"
}, "\n"];

(* The runs of one job, each a sum of cube integrals with its orders, are
   generated, built and integrated one after another, each step with all
   the workers of the job: the workers bound the concurrency of a job, and
   with it its memory. *)
psdRunScript[] := StringRiffle[{
  "import json, os, subprocess, sys, time",
  "sys.path.insert(0, " <> ToString[FileNameJoin[{$EFTrixKernelDirectory, "Backends", "PySecDec"}], InputForm] <> ")",
  "from concurrent.futures import ProcessPoolExecutor",
  "from pathlib import Path",
  "from pySecDecContrib import dirname as contrib_dirname",
  "from EndpointSectors import install_endpoint_decomposition",
  "from FormInputs import form_sectors, shared_form_rules",
  "from FormTemplate import patch_write_integrand",
  "from PolynomialTable import emit_numerator_template",
  "from RegulatorSeries import expand_singular",
  "from SectorCompiler import (build_compiler, fast_form_template, patch_export_sector_unity,",
  "    shared_fast_rules, write_unity_numerators)",
  "from SectorGeometry import make_geometry_cache, share_geometry",
  "import DirectRuntime",
  "from SharedBodies import group_bodies, install_evaluation, write_prefactors",
  "# Keep exact algebra through FORM; emit large scalar constants as doubles.",
  "# Upstream complex operators narrow integer operands to 32-bit int.",
  "exporter = Path('export_sector').resolve()",
  "export_source = (Path(contrib_dirname) / 'bin' / 'export_sector').read_text()",
  "numeric_return = '''    lines = code.splitlines(keepends=True)",
  "    for t in reversed(list(tokenize.generate_tokens(io.StringIO(code).readline))):",
  "        if t.type == tokenize.NUMBER and t.string.isdecimal() and int(t.string) > 2147483647:",
  "            row, column = t.end",
  "            lines[row - 1] = lines[row - 1][:column] + '.0' + lines[row - 1][column:]",
  "    return ''.join(lines)",
  "'''",
  "# The transform rounds to 1 where its weight is 0: a factor 1 - x gives 0 log(0).",
  "# The first three templates are the vector CPU ones, the last the scalar CUDA one.",
  "# Every order of a sector sees the identity SecDecInternalLogSum and the compiled",
  "# numerators of its sector.",
  "exporter.write_text(\"import io, tokenize\\n\" + patch_export_sector_unity(export_source.replace(\"    return code\\n\", numeric_return, 1).replace(",
  "    '#include \"common_cpu.h\"\\n', '#include \"common_cpu.h\"\\n#define SecDecInternalLogSum(x) (x)\\n#include \"../codegen/sector${i.sector}_numerator.h\"\\n', 1).replace(",
  "    '#include \"common_cuda.h\"\\n', '#include \"common_cuda.h\"\\n#define SecDecInternalLogSum(x) (x)\\n#include \"../codegen/sector${i.sector}_numerator.h\"\\n', 1).replace(",
  "    '= ${i.qmcTransform}_f(${v});', '= vec_min(${i.qmcTransform}_f(${v}), 0x1.fffffffffffffp-1);', 3).replace(",
  "    '= ${i.qmcTransform}_f(${v});', '= fmin(${i.qmcTransform}_f(${v}), 0x1.fffffffffffffp-1);')))",
  "import hashlib, importlib, pickle",
  "import sympy as sp",
  "from pySecDec.misc import sympify_expression",
  "maker = importlib.import_module('pySecDec.code_writer.make_package')",
  "install_endpoint_decomposition(maker)",
  "maker.expand_singular = expand_singular",
  "# A series of the expanded prefactor costs sympy hours; its order is in its structure.",
  "series_order = maker.lowest_order",
  "def laurent_order(e, x):",
  "    if not e.has(x):",
  "        return 0",
  "    if e == x:",
  "        return 1",
  "    if e.is_Add:",
  "        return min(laurent_order(t, x) for t in e.args)",
  "    if e.is_Mul:",
  "        return sum(laurent_order(t, x) for t in e.args)",
  "    if e.func == sp.gamma:",
  "        constant = e.args[0].subs(x, 0)",
  "        if constant.is_Integer and constant <= 0:",
  "            return -laurent_order(e.args[0] - constant, x)",
  "        if not constant.has(sp.zoo, sp.oo, -sp.oo, sp.nan):",
  "            return 0",
  "    if e.func == sp.exp or (e.is_Pow and not e.base.has(x) and e.base.is_zero is False):",
  "        exponent = e.args[0] if e.func == sp.exp else e.exp",
  "        if laurent_order(exponent, x) >= 0:",
  "            return 0",
  "    if e.is_Pow and e.exp.is_Integer:",
  "        return laurent_order(e.base, x) * int(e.exp)",
  "    raise ValueError",
  "def lowest_order(expression, variable):",
  "    try:",
  "        return laurent_order(sympify_expression(expression), sp.Symbol(str(variable)))",
  "    except ValueError:",
  "        return series_order(expression, variable)",
  "maker.lowest_order = lowest_order",
  "# Cubes share few prefactors; packages run in separate processes, so the expansions go to files.",
  "# The coefficients of a prefactor series are constants of Gamma and zeta values. The",
  "# integrals are numerical, so ginsh evaluates the exact series to 30 digits before",
  "# Python reads it: written exactly, the series of a product of Gamma functions to",
  "# high regulator orders runs to megabytes and takes sympy minutes to read.",
  "import re, tempfile",
  "import pySecDec.expansion as expansion",
  "from pySecDec.misc import sympify_symbols",
  "def regular_gamma_poles(expression, variables):",
  "    zero = dict.fromkeys(variables, 0)",
  "    def shift(argument):",
  "        constant = argument.subs(zero)",
  "        if constant.is_Integer and constant <= 0:",
  "            count = 1 - int(constant)",
  "            return sp.gamma(argument + count) / sp.prod(argument + k for k in range(count))",
  "        return sp.gamma(argument)",
  "    return sympify_expression(expression).replace(sp.gamma, shift)",
  "def expand_numeric(prefactor, regulators, orders):",
  "    variables = sympify_symbols(regulators, 'All `variables` must be symbols.')",
  "    # Expose Gamma poles before GiNaC truncates products: r*Gamma(a*r)",
  "    # has a nonzero constant, which its unnormalized series can lose.",
  "    prefactor = regular_gamma_poles(prefactor, variables)",
  "    with tempfile.NamedTemporaryFile(prefix='psd_ginsh', mode='w') as f:",
  "        f.write('Digits=30:\\n__EXPR = (' + expansion._sympy_to_ginsh(sympify_expression(prefactor)) + '):\\n')",
  "        for variable, order in zip(variables, orders):",
  "            f.write('__EXPR = series_to_poly(series(__EXPR, %s, %d)):\\n' % (variable, int(order) + 1))",
  "        f.write('__EXPR = evalf(__EXPR):\\n__START;\\n__EXPR;\\nquit:\\n')",
  "        f.flush()",
  "        result = subprocess.check_output([str(Path(contrib_dirname) / 'bin' / 'ginsh'), f.name], encoding='utf8')",
  "    result = re.sub(r'.*__START\\n', '', result, flags=re.DOTALL).strip()",
  "    if result == '' or '__EXPR' in result:",
  "        raise ValueError('ginsh fail')",
  "    if result == '0':",
  "        # The prefactor starts above the requested orders: the cube contributes zeros.",
  "        def zeros(i):",
  "            powers = range(min(0, int(orders[i])), int(orders[i]) + 1)",
  "            return expansion.Polynomial(np.array([[p if j == i else 0 for j in range(len(variables))] for p in powers]),",
  "                np.array([zeros(i + 1) if i + 1 < len(variables) else sp.Integer(0) for p in powers]), variables)",
  "        return zeros(0)",
  "    return expansion.sympy_to_nested_Polynomial(expansion._ginsh_to_sympy(result), variables, orders)",
  "def expand_ginac(prefactor, regulators, orders):",
  "    key = hashlib.sha1(repr((str(prefactor), [str(r) for r in regulators], [int(o) for o in orders])).encode()).hexdigest()",
  "    path = Path('prefactor-' + key)",
  "    if path.exists():",
  "        return pickle.loads(path.read_bytes())",
  "    value = expand_numeric(prefactor, regulators, orders)",
  "    temporary = Path('%s.%d' % (path, os.getpid()))",
  "    temporary.write_bytes(pickle.dumps(value))",
  "    temporary.replace(path)",
  "    return value",
  "maker.expand_ginac = expand_ginac",
  "# Numerators hold no polynomial names; substituting each name into each coefficient costs most of a sector.",
  "# A number stays a number: sympy parsing every coefficient of a polynomial into an",
  "# Expression is otherwise most of the generation of a sector.",
  "def coefficient(coeff, symbols):",
  "    return coeff if isinstance(coeff, (int, np.integer, sp.Number)) else maker.Expression(coeff, symbols).simplify()",
  "maker._coefficient = coefficient",
  "sector_source = Path(maker.__file__).read_text()",
  "sector_source = sector_source[sector_source.index('def _process_secondary_sector'):sector_source.index('def _reduce_sectors_by_symmetries')]",
  "sector_source = sector_source.replace('''        for poly in sector.other:",
  "            poly.coeffs = np.array([Expression(coeff, symbols_polynomials_to_decompose) for coeff in poly.coeffs])",
  "''', '').replace('''    for replacement in replacements:",
  "        for i, poly in enumerate(sector.other):",
  "            poly = poly.replace(-1, replacement, remove=True)",
  "            for j, coeff in enumerate(poly.coeffs):",
  "                poly.coeffs[j] = coeff.simplify()",
  "            sector.other[i] = poly",
  "''', '''    for i, poly in enumerate(sector.other):",
  "        coeffs = np.empty(len(poly.coeffs), dtype=object)",
  "        for j, coeff in enumerate(poly.coeffs):",
  "            coeffs[j] = _coefficient(coeff, symbols_other_polynomials)",
  "        sector.other[i] = ExponentiatedPolynomial(poly.expolist[:, :-len(polynomial_names)], coeffs, poly.exponent,",
  "            list(poly.polysymbols)[:-len(polynomial_names)], copy=False)",
  "''').replace('Expression(coeff, symbols_polynomials_to_decompose) for coeff in', '_coefficient(coeff, symbols_polynomials_to_decompose) for coeff in')",
  "\"\"\"Exact regulator derivatives of affine power products.",
  "",
  "Keep the original powers and separate logarithms, including their branches.",
  "The terms share the derivatives of the remaining factors and the logarithms:",
  "a deep copy of each term copies every nested product-rule derivative again,",
  "exponentially in the derivative order.",
  "Only pure regulator derivatives use this route; other forms use pySecDec.",
  "\"\"\"",
  "from itertools import product",
  "from math import comb",
  "import numpy as np",
  "from pySecDec.algebra import (",
  "    Polynomial, ExponentiatedPolynomial, Product, Sum, Pow, Log, Function,",
  ")",
  "",
  "",
  "def is_zero(expr):",
  "    expr = expr.simplify()",
  "    return type(expr) is Polynomial and (expr.coeffs == 0).all()",
  "",
  "",
  "def compact_derivatives(tracker, expression, regulators):",
  "    regulators = tuple(int(i) for i in regulators)",
  "    keys = list(tracker.derivative_tracks)",
  "    if not keys or not isinstance(expression, Product):",
  "        return tracker.compute_derivatives(expression)",
  "    n, symbols = expression.number_of_variables, expression.symbols",
  "    others = [i for i in range(n) if i not in regulators]",
  "    powers, bases, exponents, rest = [], [], [], []",
  "    for factor in expression.factors:",
  "        if type(factor) is Pow:",
  "            base, exponent = factor.base, factor.exponent",
  "        elif type(factor) is ExponentiatedPolynomial:",
  "            base = Polynomial(factor.expolist, factor.coeffs, factor.polysymbols)",
  "            exponent = factor.exponent",
  "        else:",
  "            rest.append(factor)",
  "            continue",
  "        if (type(exponent) is not Polynomial or exponent.expolist[:, others].any() or",
  "                np.any(exponent.expolist[:, regulators].sum(axis=1) > 1) or",
  "                np.any(exponent.expolist[:, regulators] < 0) or",
  "                not all(is_zero(base.derive(i)) for i in regulators)):",
  "            rest.append(factor)",
  "            continue",
  "        powers.append(factor)",
  "        bases.append(base)",
  "        exponents.append(exponent)",
  "    if len(powers) < 2:",
  "        return tracker.compute_derivatives(expression)",
  "",
  "    def constant(c):",
  "        return Polynomial(np.zeros((1, n), dtype=int), np.array([c]), symbols)",
  "    def lower(key, i):",
  "        return key[:i] + (key[i] - 1,) + key[i + 1:]",
  "    def raised(key, i):",
  "        return key[:i] + (key[i] + 1,) + key[i + 1:]",
  "    def below(key):",
  "        for k in product(*(range(a + 1) for a in key)):",
  "            c = 1",
  "            for a, b in zip(key, k):",
  "                c *= comb(a, b)",
  "            yield k, tuple(a - b for a, b in zip(key, k)), c",
  "    def first(key):",
  "        return next(i for i, v in enumerate(key) if v)",
  "    def memo(f):",
  "        values = {}",
  "        def call(*key):",
  "            if key not in values:",
  "                values[key] = f(*key)",
  "            return values[key]",
  "        return call",
  "    zero = (0,) * n",
  "    @memo",
  "    def base_derivative(j, key):",
  "        return bases[j] if key == zero else base_derivative(j, lower(key, first(key))).derive(first(key)).simplify()",
  "    # d^key log P = (d^key P - sum_k C(key - e_i, k) d^(k + e_i) log P d^(key - e_i - k) P)/P, k < key - e_i",
  "    @memo",
  "    def log_derivative(j, key):",
  "        i = first(key)",
  "        summands = [base_derivative(j, key)]",
  "        for k, left, c in below(lower(key, i)):",
  "            if any(left):",
  "                summands.append(Product(constant(-c), log_derivative(j, raised(k, i)), base_derivative(j, left), copy=False))",
  "        summands = [s for s in summands if not is_zero(s)]",
  "        if not summands:",
  "            return constant(0)",
  "        return Product(Sum(*summands, copy=False), Pow(bases[j], constant(-1)), copy=False).simplify()",
  "    # A derivative of the logarithm of the product of the powers.",
  "    @memo",
  "    def cumulant(key):",
  "        slopes = [i for i in regulators if key[i]]",
  "        if sum(key[i] for i in slopes) > 1:",
  "            return None",
  "        variables = tuple(0 if i in regulators else v for i, v in enumerate(key))",
  "        summands = []",
  "        for j, (b, e) in enumerate(zip(bases, exponents)):",
  "            weight = e.derive(slopes[0]) if slopes else e",
  "            value = log_derivative(j, variables) if any(variables) else Log(b)",
  "            if not is_zero(weight) and not is_zero(value):",
  "                summands.append(Product(weight, value))",
  "        return Sum(*summands).simplify() if summands else None",
  "    # A derivative of the product of the powers over the product: the sum of",
  "    # products of cumulants {((cumulant, power), ...): coefficient}.",
  "    @memo",
  "    def moment(key):",
  "        if key == zero:",
  "            return {(): 1}",
  "        i, out = first(key), {}",
  "        for k, left, c in below(lower(key, i)):",
  "            if cumulant(raised(k, i)) is None:",
  "                continue",
  "            for term, d in moment(left).items():",
  "                degrees = dict(term)",
  "                degrees[raised(k, i)] = degrees.get(raised(k, i), 0) + 1",
  "                term = tuple(sorted(degrees.items()))",
  "                out[term] = out.get(term, 0) + c * d",
  "        return out",
  "    prefactor = Product(*powers).simplify()",
  "    remainder = Product(*rest).simplify() if rest else constant(1)",
  "    @memo",
  "    def remainder_derivative(key):",
  "        return remainder if key == zero else remainder_derivative(lower(key, first(key))).derive(first(key)).simplify()",
  "",
  "    out = {}",
  "    for key in keys:",
  "        summands = []",
  "        for beta, alpha, c in below(key):",
  "            if not moment(alpha) or is_zero(remainder_derivative(beta)):",
  "                continue",
  "            products = []",
  "            for term, d in moment(alpha).items():",
  "                # A sum of logarithms stays one call, at the first power in the",
  "                # identity SecDecInternalLogSum: FORM distributes a bare sum over",
  "                # every term it multiplies.",
  "                factors = [Function('SecDecInternalLogSum', cumulant(k)) if degree == 1 else",
  "                           Function('SecDecInternalPow', cumulant(k), constant(degree)) for k, degree in term]",
  "                products.append(Product(constant(c * d), *factors, copy=False))",
  "            summands.append(Product(remainder_derivative(beta), Sum(*products, copy=False), copy=False).simplify())",
  "        out[key] = (Product(prefactor, Sum(*summands, copy=False), copy=False).simplify()",
  "                    if summands else constant(0))",
  "    return out",
  "maker._compact_derivatives = compact_derivatives",
  "# FORM declares SecDecInternalLogSum among the functions of a sector; nothing defines",
  "# it, so every call stays one.",
  "sector_source = sector_source.replace(\"    template_replacements['functions'] = _make_FORM_list(other_functions)\\n\", \"    template_replacements['functions'] = _make_FORM_list(other_functions + ['SecDecInternalLogSum'])\\n\")",
  "",
  "# The numerator of a sector is a polynomial of thousands of terms; in FORM it is",
  "# optimized and written again for each of its restrictions to the boundaries, in",
  "# every order. It is compiled once per sector instead, in Horner form, and called.",
  "import re as _re",
  "from pySecDec import algebra as _algebra",
  "def _rational(c):",
  "    if isinstance(c, (int, np.integer)):",
  "        return sp.Integer(int(c))",
  "    if isinstance(c, sp.Rational):",
  "        return c",
  "    if type(c) is _algebra.Polynomial and not c.expolist.any():",
  "        values = [_rational(v) for v in c.coeffs]",
  "        return None if None in values else sum(values, sp.Integer(0))",
  "    return None",
  "def _write_numerators(package, sector, derivatives, names, bases, symbols, variables, singular, deformed):",
  "    # The subtraction evaluates a numerator with the singular variables of the sector",
  "    # set to zero in every combination, the regulators always zero; each restriction",
  "    # is a polynomial of its own, most of them much shorter than the whole.",
  "    emit_cuda = getattr(maker, '_emit_cuda', True)",
  "    compiled, declarations, cpu, cuda = set(), [], [], []",
  "    for base in bases:",
  "        poly = derivatives.get(base)",
  "        if type(poly) is not _algebra.ExponentiatedPolynomial or str(poly.exponent) != '1':",
  "            continue",
  "        poly = _algebra.Polynomial(poly.expolist, poly.coeffs, poly.polysymbols, copy=False)",
  "        width = poly.expolist.shape[1]",
  "        args = [str(s) for s in symbols[:width]]",
  "        regulators = sum(1 << k for k in range(variables, width))",
  "        for name in names:",
  "            m = _re.fullmatch(r'(d*)' + base + r'((?:d\\d+)*)', name)",
  "            if m is None or len(m.group(1)) != len(_re.findall(r'd\\d+', m.group(2))):",
  "                continue",
  "            expression = poly",
  "            for index in _re.findall(r'd(\\d+)', m.group(2)):",
  "                expression = expression.derive(int(index))",
  "            items = [(tuple(int(v) for v in e), _rational(c)) for e, c in zip(expression.expolist, expression.coeffs)]",
  "            if any(c is None for _, c in items):",
  "                continue",
  "            items = [(e, c) for e, c in items if c != 0]",
  "            symbol = '%s_sector%d_%s' % (package, sector, name)",
  "            variants, masks = {}, []",
  "            for subset in itertools.chain.from_iterable(itertools.combinations(singular, n) for n in range(len(singular) + 1)):",
  "                mask = regulators | sum(1 << k for k in subset)",
  "                kept = tuple((e, c) for e, c in items if not any(e[k] for k in range(width) if mask >> k & 1))",
  "                if kept not in variants:",
  "                    variants[kept] = '%s_%d' % (symbol, len(variants))",
  "                masks.append((mask, variants[kept]))",
  "            dispatch = ''.join('    %sif (mask == %du) return %s((zero + a)...);\\n' % ('' if i == 0 else 'else ', mask, v)",
  "                for i, (mask, v) in enumerate(masks))",
  "            declarations.append('#ifndef %s_declared\\n#define %s_declared\\n' % (symbol, symbol))",
  "            for kept, v in variants.items():",
  "                def signature(t):",
  "                    return '%s(%s)' % (v, ', '.join('%s %s' % (t, a) for a in args))",
  "                cpu.append(emit_numerator_template(v, list(kept), args, cuda=False))",
  "                if emit_cuda:",
  "                    cuda.append(emit_numerator_template(v, list(kept), args, cuda=True))",
  "                # Deformation evaluates this same polynomial at complex coordinates.",
  "                types = [('real_t', 'realvec_t')] + ([('complex_t', 'complexvec_t')] if deformed else [])",
  "                for scalar, vector in types:",
  "                    declarations.append('#ifdef __CUDACC__\\nextern __device__ %s %s;\\n#else\\n%s %s;\\n%s %s;\\n#endif\\n' % (",
  "                        scalar, signature(scalar), vector, signature(vector), scalar, signature(scalar)))",
  "                    cpu.append('%s %s { return %s_(%s); }\\n%s %s { return %s_(%s); }\\n' % (",
  "                        vector, signature(vector), v, ', '.join(args), scalar, signature(scalar), v, ', '.join(args)))",
  "                    if emit_cuda:",
  "                        cuda.append('__device__ %s %s { return %s_(%s); }\\n' % (scalar, signature(scalar), v, ', '.join(args)))",
  "            # Subtraction passes integer zero, while integration by parts also",
  "            # passes integer one. Only an actual zero selects a restricted",
  "            # polynomial. A real/vector/complex argument remains unrestricted.",
  "            declarations.append('template<typename A>\\nmathfn bool %s_is_zero(const A &a)\\n{\\n'",
  "                '    if constexpr (std::is_integral<A>::value) return a == 0;\\n    else return false;\\n}\\n' % symbol)",
  "            declarations.append('template<typename... A>\\nmathfn auto %s_call(const A &... a)\\n{\\n'",
  "                '    const bool zero_argument[] = {%s_is_zero(a)...};\\n'",
  "                '    const unsigned mask = %s;\\n    decltype((a + ...) + (real_t)0) zero{};\\n%s'",
  "                '    else return %s((zero + a)...);\\n}\\n#endif\\n#undef %s\\n#define %s %s_call\\n' % (",
  "                symbol, symbol, ' | '.join('(zero_argument[%d] ? %du : 0u)' % (k, 1 << k) for k in range(width)), dispatch,",
  "                variants[tuple(items)], name, name, symbol))",
  "            compiled.add(name)",
  "    with open(os.path.join(package, 'codegen', 'sector%d_numerator.h' % sector), 'w') as f:",
  "        f.write('#include <type_traits>\\n' + '\\n'.join(declarations))",
  "    header = '#define SECDEC_RESULT_IS_COMPLEX 1\\n#include \"%s\"\\n'",
  "    targets = [('cpp', 'common_cpu.h', cpu)] + ([('cu', 'common_cuda.h', cuda)] if emit_cuda else [])",
  "    for suffix, common, definitions in targets:",
  "        with open(os.path.join(package, 'codegen', 'sector_%d_numerator.%s' % (sector, suffix)), 'w') as f:",
  "            f.write(header % common + '\\n'.join(definitions))",
  "    return compiled",
  "maker._write_numerators = _write_numerators",
  "# The subtraction can simplify the monomial product in place. Reuse its original exact powers.",
  "sector_source = sector_source.replace('    this_pole_structures = [sp.printing.ccode(ps) for ps in compute_pole_structure(monomials, *integration_variable_indices)]', '    pole_powers = compute_pole_structure(monomials, *integration_variable_indices)\\n    this_pole_structures = [sp.printing.ccode(ps) for ps in pole_powers]')",
  "sector_source = sector_source.replace('    FORM_other_definitions = list(\\n        _make_FORM_function_definition(name, other_derivatives[name], symbols_remainder_expression, limit=10**6)\\n        for name in ordered_other_derivative_names\\n    )\\n', '    _compiled = _write_numerators(name, sector_index, other_derivatives, ordered_other_derivative_names,\\n        names_other_polynomials, symbols_remainder_expression, len(integration_variables),\\n        [k for k, p in enumerate(pole_powers) if sp.sympify(p).is_integer and p <= -1],\\n        contour_deformation_polynomial is not None)\\n    FORM_other_definitions = list(\\n        _make_FORM_function_definition(name, other_derivatives[name], symbols_remainder_expression, limit=10**6)\\n        for name in ordered_other_derivative_names if name not in _compiled\\n    )\\n')",
  "sector_source = sector_source.replace('derivative_tracker.compute_derivatives(full_expression).items()', '_compact_derivatives(derivative_tracker, full_expression, regulator_indices).items()')",
  "exec(compile(sector_source, maker.__file__, 'exec'), maker.__dict__)",
  "# A derivative is tested for zero only to drop its term. The tested constant is",
  "# the sum of its coefficients; expanding that avoids a string round trip through sympy.",
  "import textwrap",
  "import pySecDec.algebra as algebra",
  "def constant_is_zero(constant):",
  "    total = sp.Integer(0)",
  "    for c in constant.coeffs:",
  "        total += sympify_expression(c) if isinstance(c, algebra._Expression) else c",
  "    return sp.expand(total) == 0",
  "algebra.constant_is_zero = constant_is_zero",
  "derive_source = Path(algebra.__file__).read_text()",
  "derive_source = derive_source[derive_source.index('class ProductRule'):]",
  "derive_source = derive_source[derive_source.index('    def derive(self, index):'):]",
  "derive_source = textwrap.dedent(derive_source[:derive_source.index('\\n    def ', 10)]).replace(",
  "    'sympify_expression(expression[derivative_multiindex]).simplify() == 0',",
  "    'constant_is_zero(expression[derivative_multiindex])')",
  "derive_namespace = {}",
  "exec(compile(derive_source, algebra.__file__, 'exec'), algebra.__dict__, derive_namespace)",
  "algebra.ProductRule.derive = derive_namespace['derive']",
  "# Regulator expansion copies and replaces expression trees. Replaced factors are new",
  "# objects, so a constant coefficient wraps them without the deep copy of Product.__mul__,",
  "# and a leaf free of the replaced variable is shared instead of copied into every order.",
  "def product_rule_replace(self, index, value, remove=False):",
  "    summands = []",
  "    for coeff, term in zip(self.coeffs, self.factorlist):",
  "        factors = [self.expressions[j][tuple(m)].replace(index, value, remove) for j, m in enumerate(term)]",
  "        constant = algebra.Polynomial(np.zeros([1, self.number_of_variables], dtype=int), np.array([sp.Integer(int(coeff))]), self.symbols, copy=False)",
  "        summands.append(algebra.Product(constant, *factors, copy=False))",
  "    return algebra.Sum(*summands, copy=False)",
  "algebra.ProductRule.replace = product_rule_replace",
  "polynomial_replace = algebra.Polynomial.replace",
  "def shared_replace(expression, index, value, remove=False):",
  "    if (not remove and type(expression) is algebra.Polynomial and not expression.expolist[:, index].any() and",
  "            not any(isinstance(c, algebra._Expression) for c in expression.coeffs)):",
  "        return expression",
  "    return polynomial_replace(expression, index, value, remove)",
  "algebra.Polynomial.replace = shared_replace",
  "import pySecDec.expansion as expansion",
  "def expand_Taylor_step(expression, index, order):",
  "    order = int(order)",
  "    n = expression.number_of_variables",
  "    expolist = np.zeros((1 + order, n), dtype=int)",
  "    expolist[:, index] = np.arange(1 + order)",
  "    coeffs = [expression.replace(index, 0)]",
  "    inverse_factorial = sp.Integer(1)",
  "    for i in range(order):",
  "        inverse_factorial /= i + 1",
  "        expression = expression.simplify().derive(index)",
  "        constant = algebra.Polynomial(np.zeros([1, n], dtype=int), np.array([inverse_factorial]), expression.symbols, copy=False)",
  "        coeffs.append(algebra.Product(constant, expression.replace(index, 0), copy=False))",
  "    return algebra.Polynomial(expolist, np.array(coeffs), expression.symbols, copy=False)",
  "expansion._expand_Taylor_step = expand_Taylor_step",
  "# The regular part of a subtracted sector is monomials x^e, with exponents affine in the",
  "# regulators, times the rest. Its coefficient of r^a is the monomials at zero times",
  "#   sum_(b <= a) prod_j L_j^b_j/b_j! [r^(a-b)] rest,   L_j = sum_k (d e_k/d r_j) log x_k:",
  "# the product rule over every monomial writes each order as a sum over all distributions",
  "# of its derivatives among them. A monomial of the number 1 is 1.",
  "import itertools",
  "taylor = expansion.expand_Taylor",
  "def expand_Taylor_monomials(expression, indices, orders):",
  "    indices, orders = [int(i) for i in indices], [int(o) for o in orders]",
  "    if type(expression) is not algebra.Product:",
  "        return taylor(expression, indices, orders)",
  "    n, symbols = expression.number_of_variables, expression.symbols",
  "    def constant(c):",
  "        return algebra.Polynomial(np.zeros([1, n], dtype=int), np.array([c]), symbols, copy=False)",
  "    def number(c):",
  "        if not isinstance(c, algebra._Expression):",
  "            return c",
  "        if type(c) is algebra.Polynomial and not c.expolist.any():",
  "            values = [number(x) for x in c.coeffs]",
  "            return None if any(v is None for v in values) else sum(values, sp.Integer(0))",
  "        return None",
  "    monomials, rest, logs, stack = [], [], [[] for _ in indices], list(expression.factors)",
  "    while stack:",
  "        f = stack.pop()",
  "        if type(f) is algebra.Product:",
  "            stack.extend(f.factors)",
  "            continue",
  "        if type(f) is algebra.ExponentiatedPolynomial and len(f.coeffs) == 1 and type(f.exponent) is algebra.Polynomial:",
  "            value, slopes = number(f.coeffs[0]), [number(c) for c in f.exponent.coeffs]",
  "            if value is not None and None not in slopes and (f.exponent.expolist[:, indices].sum(axis=1) <= 1).all():",
  "                if not f.expolist.any() and value == 1:",
  "                    continue",
  "                base = algebra.Polynomial(f.expolist, np.array([value]), f.polysymbols, copy=False)",
  "                for j, index in enumerate(indices):",
  "                    slope = sum((c for row, c in zip(f.exponent.expolist, slopes) if row[index] == 1), sp.Integer(0))",
  "                    if slope != 0:",
  "                        logs[j].append(algebra.Product(constant(slope), algebra.Log(base, copy=False), copy=False))",
  "                exponent = sum((c for row, c in zip(f.exponent.expolist, slopes) if not row[indices].any()), sp.Integer(0))",
  "                monomials.append(algebra.ExponentiatedPolynomial(f.expolist, np.array([value]), constant(exponent), f.polysymbols, copy=False))",
  "                continue",
  "        rest.append(f)",
  "    if not monomials:",
  "        return taylor(expression, indices, orders)",
  "    series = taylor(algebra.Product(*rest, copy=False) if rest else constant(sp.Integer(1)), indices, orders)",
  "    terms = {}",
  "    for row, coeff in zip(series.expolist, series.coeffs):",
  "        terms.setdefault(tuple(int(row[i]) for i in indices), []).append(coeff)",
  "    sums = [algebra.Sum(*l, copy=False) if l else None for l in logs]",
  "    monomial = algebra.Product(*monomials, copy=False)",
  "    box = list(itertools.product(*(range(o + 1) for o in orders)))",
  "    expolist = np.zeros((len(box), n), dtype=int)",
  "    coeffs = np.empty(len(box), dtype=object)",
  "    for row, alpha in enumerate(box):",
  "        expolist[row, indices] = alpha",
  "        summands = []",
  "        for beta in itertools.product(*(range(a + 1) if sums[j] is not None else range(1) for j, a in enumerate(alpha))):",
  "            gamma = tuple(a - b for a, b in zip(alpha, beta))",
  "            if gamma not in terms:",
  "                continue",
  "            weight, factors = sp.Integer(1), []",
  "            for j, b in enumerate(beta):",
  "                if b:",
  "                    weight /= sp.factorial(b)",
  "                    factors.append(algebra.Function('SecDecInternalLogSum', sums[j]) if b == 1 else algebra.Function('SecDecInternalPow', sums[j], constant(sp.Integer(b))))",
  "            summands.append(algebra.Product(constant(weight), *factors, algebra.Sum(*terms[gamma], copy=False), copy=False))",
  "        coeffs[row] = algebra.Product(monomial, algebra.Sum(*summands, copy=False), copy=False) if summands else constant(sp.Integer(0))",
  "    return algebra.Polynomial(expolist, coeffs, symbols, copy=False)",
  "maker.expand_Taylor = expand_Taylor_monomials",
  Sequence @@ psdFanScript[],
  "# A process that generates package after package keeps the memory of each: every",
  "# package of a sum is generated in a fresh process, at most workers at a time.",
  "import multiprocessing",
  "summer = importlib.import_module('pySecDec.code_writer.sum_package')",
  "class FreshPool:",
  "    def __init__(self, processes):",
  "        self.pool = multiprocessing.Pool(processes, maxtasksperchild=1)",
  "    def __enter__(self):",
  "        return self",
  "    def __exit__(self, *exception):",
  "        return self.pool.__exit__(*exception)",
  "    def starmap(self, function, arguments):",
  "        return self.pool.starmap(function, arguments, chunksize=1)",
  "summer_source = Path(summer.__file__).read_text().replace(",
  "    '        if processes > 1:\\n            with Pool(processes)', '        if len(package_generators) > 1:\\n            with Pool(processes)', 1)",
  "exec(compile(summer_source, summer.__file__, 'exec'), summer.__dict__)",
  "summer.Pool = FreshPool",
  "generate_term = summer._generate_one_term",
  "def generate_shared_term(*arguments):",
  "    result = generate_term(*arguments)",
  "    description = result[2]['description']",
  "    write_prefactors(maker, description, additional_prefactors[description['name']])",
  "    return result",
  "summer._generate_one_term = generate_shared_term",
  "# Patch FORM's write_integrand template for batch call handling (FormTemplate.py).",
  "template = patch_write_integrand((Path(contrib_dirname) / 'lib' / 'write_integrand.frm').read_text())",
  "integrand_template = Path('write_integrand.frm').resolve()",
  "# The CPU build compiles the numerators of a sector into objects of their own; the",
  "# CUDA build compiles every source file as a unit of its own (DistributedKernels).",
  "numerator_rule = '\\ndistsrc/%_numerator.o: codegen/%_numerator.cpp\\n\\t@mkdir -p distsrc\\n\\t$(CXX) -c -o $@ -fPIC $(XCXXFLAGS) $^\\n'",
  "integrand_template.write_text(template)",
  "# With nvcc and a CUDA device present the runs integrate on the devices, one worker each.",
  "import re, shutil",
  "nvcc = shutil.which('nvcc')",
  "devices = re.findall(r'compute_capability: (\\d+)', subprocess.run([str(Path(contrib_dirname) / 'bin' / 'pysecdec_listcuda')],",
  "    stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, text=True).stdout) if nvcc else []",
  "cuda = ['NVCC=' + nvcc, 'SECDEC_WITH_CUDA_FLAGS=' + ' '.join('-gencode=arch=compute_%s,code=sm_%s' % (c, c)",
  "    for c in sorted(set(devices)))] if devices else []",
  "maker._emit_cuda = bool(devices)",
  "cpu_cxx = shutil.which('clang++') or 'g++'",
  "cpu_ld_flags = '-fuse-ld=lld' if shutil.which('ld.lld') else ''",
  "import RuntimeCoefficients",
  "RuntimeCoefficients.install()",
  "if devices:",
  "    from DistributedKernels import build_sum",
  "else:",
  "    fast_template = Path('write_integrand_fast.frm').resolve()",
  "    fast_template.write_text(fast_form_template())",
  "    def get_sector_compiler():",
  "        p = Path('sector_compiler').resolve()",
  "        return p if p.exists() else build_compiler(p, cpu_cxx)",
  "data = json.load(open('run.json'))",
  "regulators, workers = data['regulators'], data['workers']",
  "geometry_cache = make_geometry_cache() if len(data['runs']) > 1 else None",
  "lead_order_cache = {}",
  "builtin_so = Path('builtin.so').resolve()",
  "def generate(r, items=None):",
  "    import pySecDec as psd",
  "    global additional_prefactors",
  "    start, run, packages = time.time(), data['runs'][r], []",
  "    if items is None:",
  "        items = run['integrals']",
  "    groups = group_bodies(items, regulators, maker.lowest_order)",
  "    additional_prefactors = {}",
  "    for group in groups:",
  "        k, item = group[0]",
  "        name = 'i%d' % k",
  "        additional_prefactors[name] = [other['prefactor'] for _, other in group[1:]]",
  "        names = ['P%d' % i for i in range(len(item['polynomials']))]",
  "        options = dict(name=name, integration_variables=item['variables'], regulators=regulators,",
  "            requested_orders=run['orders'], polynomials_to_decompose=['(%s)**(%s)' % tuple(p) for p in item['polynomials']],",
  "            polynomial_names=names, other_polynomials=[item['numerator']],",
  "            prefactor=item['prefactor'], decomposition_method='geometric_no_primary', enforce_complex=True,",
  "            use_iterative_sort=False, use_light_Pak=False, use_dreadnaut=False, use_Pak=False, processes=workers,",
  "            # The sectors share one form.set; FORM restarts a sector each time it triples its",
  "            # WorkSpace from 50M, and a small WorkSpace also makes it sort through files.",
  "            form_work_space='1350M')",
  "        if item['contour'] is not None:",
  "            options['contour_deformation_polynomial'] = names[item['contour']]",
  "            options['positive_polynomials'] = [n for i, n in enumerate(names) if i != item['contour']]",
  "        packages.append(psd.MakePackage(**options))",
  "    processes = min(len(packages), workers)",
  "    with share_geometry([group[0][1] for group in groups], processes, regulators=regulators, cache=geometry_cache):",
  "        summer.sum_package('psd%d' % r, packages, regulators=regulators, requested_orders=run['orders'],",
  "            coefficients=[['1'] * len(packages)], processes=processes)",
  "    for makefile in Path('psd%d' % r).glob('i*/Makefile'):",
  "        if devices:",
  "            source = makefile.read_text().replace('$(SECDEC_CONTRIB)/bin/export_sector', str(exporter)).replace(",
  "                'DIST_SO_OBJECTS = $(patsubst %,distsrc/sector_%.o,$(SECTOR_ORDERS))',",
  "                'DIST_SO_OBJECTS = $(patsubst %,distsrc/sector_%.o,$(SECTOR_ORDERS)) $(patsubst codegen/%.cpp,distsrc/%.o,$(wildcard codegen/sector_*_numerator.cpp))').replace(",
  "                \"'$(SECDEC_CONTRIB)/lib/write_integrand.frm'\", \"'%s'\" % integrand_template)",
  "            makefile.write_text(source + numerator_rule)",
  "        else:",
  "            pkg_dir = makefile.parent",
  "            (pkg_dir / 'distsrc').mkdir(exist_ok=True)",
  "            rt_objs = RuntimeCoefficients.write_cpu_runtime_units(pkg_dir)",
  "            sectors, aliases = form_sectors(pkg_dir)",
  "            has_contour = any((pkg_dir / 'codegen' / ('contour_deformation_sector%d.h' % s)).exists() for s in sectors)",
  "            has_num = write_unity_numerators(pkg_dir)",
  "            dist_objs = ' '.join(rt_objs + ['distsrc/sector_%d.o' % s for s in sectors] + (['distsrc/numerators.o'] if has_num else []))",
  "            source = makefile.read_text().replace(",
  "                'DIST_SO_OBJECTS = $(patsubst %,distsrc/sector_%.o,$(SECTOR_ORDERS))',",
  "                'DIST_SO_OBJECTS = ' + dist_objs).replace(",
  "                '\\t@echo distsrc/sector_*.o >$@.sourcelist\\n\\t$(CXX) -shared -o $@ @$@.sourcelist',",
  "                '\\t@printf \\'%s\\\\n\\' $(DIST_SO_OBJECTS) >$@.sourcelist\\n\\t$(CXX) -shared $(DIST_LDFLAGS) -o $@ @$@.sourcelist\\n\\t@rm -f $(DIST_SO_OBJECTS)').replace(",
  "                'disteval/builtin.so: distsrc/builtin.o\\n\\t$(CXX) -shared -o $@ $^',",
  "                'disteval/builtin.so: distsrc/builtin.o\\n\\t$(CXX) -shared $(DIST_LDFLAGS) -o $@ $^')",
  "            if pkg_dir.name != packages[0].name:",
  "                source = source.replace('disteval.done: disteval/$(NAME).so disteval/builtin.so',",
  "                                        'disteval.done: disteval/$(NAME).so')",
  "            if rt_objs:",
  "                source += '\\ndistsrc/runtime_b%.o: distsrc/runtime_b%.cpp\\n\\t$(CXX) -c -o $@ -fPIC $(XCXXFLAGS) $^\\n'",
  "            if sectors:",
  "                if has_contour:",
  "                    source += (",
  "                        '\\ndistsrc/sector_%.cpp: codegen/sector%.h\\n'",
  "                        '\\t@mkdir -p distsrc\\n' +",
  "                        \"\\tcd codegen && $(PYTHON) '$(SECDEC_CONTRIB)/bin/formwrapper' $(FORMCALL) -D sectorID=$* '%s'\\n\" % integrand_template +",
  "                        \"\\t$(PYTHON) '%s' --subset=disteval_cpu_unity codegen/sector$*.info ./\\n\" % exporter",
  "                    )",
  "                else:",
  "                    sc_exe = get_sector_compiler()",
  "                    rm_raw = '' if aliases else '\\n\\t@rm -f codegen/sector$*.raw'",
  "                    source += (",
  "                        '\\ndistsrc/sector_%.cpp: codegen/sector%.h\\n'",
  "                        '\\t@mkdir -p distsrc\\n' +",
  "                        \"\\tcd codegen && $(PYTHON) '$(SECDEC_CONTRIB)/bin/formwrapper' $(FORMCALL) -D sectorID=$* '%s'\\n\" % fast_template +",
  "                        \"\\t'%s' codegen/sector$*.raw $@%s\\n\" % (sc_exe, rm_raw)",
  "                    )",
  "                    if aliases:",
  "                        source += shared_fast_rules(aliases, sc_exe)",
  "            makefile.write_text(source)",
  "    return time.time() - start",
  "from pySecDec.integral_interface import DistevalLibrary",
  "from pySecDec.disteval import default_worker_commands",
  "import pySecDec.disteval as disteval",
  "install_evaluation(disteval)",
  "from DistevalWorkers import managed_workers",
  "def integrate(r):",
  "    start = time.time()",
  "    with managed_workers():",
  "        library = DistevalLibrary('psd%d/disteval/psd%d.json' % (r, r),",
  "            workers=[['nice', sys.executable, '-m', 'pySecDecContrib', 'pysecdec_cudaworker', '-d', str(i)] for i in range(len(devices))]",
  "                or default_worker_commands('psd%d/disteval' % r)[:workers])",
  "        values = library(parameters={}, epsrel=data['epsrel'], format='raw')",
  "    return values, time.time() - start",
  "runs = range(len(data['runs']))",
  "# Process one batch at a time (generate -> build -> integrate -> cleanup) so peak",
  "# disk stays bounded to a single batch. Generation and integration each run in a",
  "# process of their own, whose memory is freed per batch.",
  "# -O1 costs 40% of the -O3 compile and integrates as fast; -O0 is 20 times slower.",
  "# The integrands use 4-wide double vectors, which the default target splits in two.",
  "# FORM's optimization level 1 costs a fifth less FORM time than 2 for 8% more code.",
  "out = []",
  "for r in runs:",
  "    if devices:",
  "        with ProcessPoolExecutor(1) as pool:",
  "            gen_s = pool.submit(generate, r).result()",
  "        n_rt = sum(1 for _ in Path('psd%d' % r).glob('i*/runtime/sector*.hpp'))",
  "        n_frm = sum(1 for p in Path('psd%d' % r).glob('i*/codegen/sector*.h') if not p.name.endswith('_numerator.h'))",
  "        start, path = time.time(), Path('build-%d.log' % r)",
  "        with path.open('w') as stream:",
  "            try:",
  "                build_sum(Path('psd%d' % r), nvcc, sorted(set(devices)), workers,",
  "                    ['CXXFLAGS=-O1 -march=native', 'FORMOPT=1', *cuda], stream, exporter=exporter)",
  "                code = 0",
  "            except Exception as error:",
  "                print(error, file=sys.stderr)",
  "                code = 1",
  "        bld_s = time.time() - start",
  "        if code != 0:",
  "            with path.open('rb') as log:",
  "                log.seek(max(0, path.stat().st_size - 16000))",
  "                sys.stderr.write(log.read().decode('utf-8', errors='replace')[-4000:])",
  "            sys.exit(1)",
  "        with ProcessPoolExecutor(1) as pool:",
  "            values, int_s = pool.submit(integrate, r).result()",
  "        val_list = values['sums']['sum0']",
  "    else:",
  "        rt_info, fb_items, rt_gen_s, rt_bld_s, n_rt_direct = DirectRuntime.generate_direct_batch(",
  "            r, data['runs'][r], regulators, workers,",
  "            geometry_cache=geometry_cache, lowest_order_fn=maker.lowest_order,",
  "            expand_ginac_fn=expand_ginac, lead_order_cache=lead_order_cache,",
  "            cpu_cxx=cpu_cxx, cpu_ld_flags=cpu_ld_flags, builtin_so_path=builtin_so)",
  "        has_rt = bool(rt_info and rt_info['families'])",
  "        if fb_items:",
  "            with ProcessPoolExecutor(1) as pool:",
  "                fb_gen_s = pool.submit(generate, r, fb_items).result()",
  "            n_rt_fb = sum(1 for _ in Path('psd%d' % r).glob('i*/runtime/sector*.hpp'))",
  "            n_frm = sum(1 for p in Path('psd%d' % r).glob('i*/codegen/sector*.h') if not p.name.endswith('_numerator.h'))",
  "            start, path = time.time(), Path('build-%d.log' % r)",
  "            with path.open('w') as stream:",
  "                code = subprocess.run(['make', '-C', 'psd%d' % r, '-j%d' % workers, 'CXX=' + cpu_cxx,",
  "                    'CXXFLAGS=-O1 -march=native', 'DIST_LDFLAGS=' + cpu_ld_flags, 'FORMOPT=1', 'disteval'],",
  "                    stdout=stream, stderr=subprocess.STDOUT).returncode",
  "            fb_bld_s = time.time() - start",
  "            if code != 0:",
  "                with path.open('rb') as log:",
  "                    log.seek(max(0, path.stat().st_size - 16000))",
  "                    sys.stderr.write(log.read().decode('utf-8', errors='replace')[-4000:])",
  "                sys.exit(1)",
  "            if has_rt:",
  "                DirectRuntime.install_direct_into_disteval(r, rt_info, builtin_so, has_fallback=True)",
  "            gen_s, bld_s, n_rt = rt_gen_s + fb_gen_s, rt_bld_s + fb_bld_s, n_rt_direct + n_rt_fb",
  "            with ProcessPoolExecutor(1) as pool:",
  "                values, int_s = pool.submit(integrate, r).result()",
  "            val_list = values['sums']['sum0']",
  "        elif has_rt:",
  "            DirectRuntime.install_direct_into_disteval(r, rt_info, builtin_so, has_fallback=False)",
  "            gen_s, bld_s, n_rt, n_frm = rt_gen_s, rt_bld_s, n_rt_direct, 0",
  "            with ProcessPoolExecutor(1) as pool:",
  "                values, int_s = pool.submit(integrate, r).result()",
  "            val_list = values['sums']['sum0']",
  "        else:",
  "            gen_s, bld_s, int_s, n_rt, n_frm = rt_gen_s, rt_bld_s, 0.0, 0, 0",
  "            val_list = []",
  "    print('batch psd%d: Gen=%.1fs Build=%.1fs Int=%.1fs rt=%d form=%d' % (r, gen_s, bld_s, int_s, n_rt, n_frm), flush=True)",
  "    shutil.rmtree('psd%d' % r, ignore_errors=True)",
  "    out.append({'values': [[[int(x) for x in k], [float(x) for x in v], [float(x) for x in e], float(s)]",
  "        for k, v, e, s in val_list],",
  "        'seconds': {'Generation': gen_s, 'Build': bld_s, 'Integration': int_s}})",
  "json.dump({'runs': out}, open('result.json', 'w'))"
}, "\n"];

(* One external pySecDec job in an owned workspace: write the input, run the
   script with the configured Python, read its JSON result. *)
psdExecute[script_String, input_Association, inputName_String, outputName_String, backend_Association] :=
  executionWithOwnedWorkspace[backend["JobDirectory"], "pysecdec",
    Function[{directory, write, run}, Module[{process, result},
      write[inputName, ExportString[input, "RawJSON", "Compact" -> True]];
      write["job.py", script];
      process = executionCaptureProcess[run, {backend["PythonExecutable"], "job.py"}, backend["TimeConstraint"]];
      If[FailureQ[process], Return[process, Module]];
      If[process["ExitCode"] =!= 0,
        Return[Failure["PySecDecProcessFailed", <|"ProcessResult" -> process|>], Module]];
      result = Quiet@Check[Import[FileNameJoin[{directory, outputName}], "RawJSON"], $Failed];
      If[result === $Failed, Failure["PySecDecOutputReadFailed", <|"ProcessResult" -> process|>], result]]]];

(* Numerical values of G(a_1..a_n; 1) with rational letters, by the ginsh of
   GiNaC installed with pySecDec, computed with the given decimal digits.
   Sign -1 is the letter at a - I 0 of mplG. *)
psdGScript[digits_Integer] := StringRiffle[{
  "import json, os, subprocess, pySecDecContrib",
  "words = json.load(open('input.json'))['words']",
  "text = 'Digits=" <> ToString[digits] <> ":\\n' + ''.join('evalf(G({' + ','.join(w) + '},{' + ','.join(['-1'] * len(w)) + '},1));\\n' for w in words)",
  "ginsh = os.path.join(pySecDecContrib.dirname, 'bin', 'ginsh')",
  "out = subprocess.run([ginsh], input=text, capture_output=True, text=True, check=True).stdout",
  "json.dump(out.split(), open('result.json', 'w'))"
}, "\n"];

(* ginsh prints more digits than it computes with, the real and imaginary
   parts each in full. A value holds the digits it was computed with relative
   to its modulus, as one accuracy for both parts: noise in a small part is
   not significant, and values that cancel give a zero of that accuracy. *)
psdGValues[words_List, backend_Association, digits_Integer : 50] := Module[{result},
  result = psdExecute[psdGScript[digits], <|"words" -> Map[ToString[#, InputForm] &, words, {2}]|>,
    "input.json", "result.json", backend];
  If[FailureQ[result], result,
    Map[If[# == 0, #, SetAccuracy[#, digits - Log10[Abs[#]]]] &, ToExpression[StringReplace[#, "E" -> "*^"]] & /@ result]]];

ClearAll[PySecDecBackend,EvaluateMPLGValues];
PySecDecBackend::usage = "PySecDecBackend[settings] constructs a backend from an association with \"PythonExecutable\" and optional \"JobDirectory\", \"TimeConstraint\", \"RelativeError\" and \"Workers\".";
EvaluateMPLGValues::usage = "EvaluateMPLGValues[words, backend, digits:50] evaluates G(word; 1) numerically in the order supplied, using a PySecDecBackend and GiNaC. Letters on the integration path are approached from below.";
PySecDecBackend[settings_Association] := psdBackend[settings];
EvaluateMPLGValues[words_List,backend_Association,digits_Integer:50] := psdGValues[words,backend,digits];

(* Pole locations of the principal-parts parameter p. A decomposed sector
   variable of exponent c0 + c.r + c_p p + c'.r' (r expanded before, r'
   after p) subtracts a pole 1/(exponent + 1 + k); at the earlier regulators
   expanded first it lies at p = -(c0 + 1 + k + c'.r')/c_p, which reaches the
   point P when every later regulator is zero for one integer k >= 0. The
   later-regulator order a location needs is bounded by the number of its
   subtractions and of the earlier-regulator poles in one sector. Each
   location lists the cube integrals with a sector reaching it; P takes all. *)
psdLocations[forms_List, steps_Association, p_] := Module[{index = steps["Principal"]["Index"],
    regulators = steps["Regulators"], earlier, later, point0, found = <||>},
  earlier = regulators[[;; index - 1]]; later = regulators[[index + 1 ;;]];
  point0 = steps["Principal"]["Point"] /. Thread[later -> 0];
  Do[Do[Module[{counts = <||>, poles = 0},
      Do[Module[{cp = Coefficient[e, p], c0 = e /. Thread[Join[regulators, {p}] -> 0], k, location},
        If[!FreeQ[e, Alternatives @@ earlier] && FreeQ[cp, Alternatives @@ regulators], poles++];
        If[cp === 0, Continue[]];
        k = -cp point0 - c0 - 1;
        If[IntegerQ[k] && k >= 0,
          location = Expand[-(c0 + 1 + k + Total[(Coefficient[e, #] #) & /@ later])/cp];
          counts[location] = Lookup[counts, location, 0] + 1]], {e, sector}];
      KeyValueMap[Function[{location, n}, With[{old = Lookup[found, location, <|"Order" -> 0, "Integrals" -> {}|>]},
        found[location] = <|"Order" -> Max[old["Order"], n + poles], "Integrals" -> Union[old["Integrals"], {i}]|>]], counts]],
      {sector, forms[[i]]}], {i, Length[forms]}];
  found[Expand[steps["Principal"]["Point"]]] = <|"Order" -> 0, "Integrals" -> Range[Length[forms]]|>;
  found
];

(* The tree of the ordered limits from the expansions at each location:
   nested Laurent nodes of the earlier regulators, a principal-parts node
   with each location's residues and the remainder at P, whose coefficients
   of u^j, j <= K, are
     (expansion at P)_{u^j} - sum_{L != P} sum_m r_{L,m} Binomial[-m, j] (P - L)^(-m-j),
   under Laurent nodes of the later coordinate: one leaf after a limit
   (K = 0), a Laurent node in the parameter about its series point after a
   Laurent step. With P - L = delta r, a residue at L != P enters through the
   later order plus m + K, and holds through it as the ordered limits expand
   it; a residue at P holds through the later order. A location is written
   in the parameter of that coordinate's relation. Coefficients are values
   with absolute error estimates and the scale of their parts: the sum of
   the absolute values of the sector integrals, carried linearly. *)
psdTree[results_Association, steps_Association] := Module[{coordinates = steps["Coordinates"],
    principal = steps["Principal"], laurent, entry, below, build},
  laurent[c_, data_Association] := <|"Operation" -> "Laurent", "Variable" -> c["Variable"], "Point" -> c["Point"],
    "Order" -> c["Order"], "Coefficients" -> KeySort[data]|>;
  entry[{v_, e_, s_}] := <|"Value" -> v, "Error" -> e, "Scale" -> s|>;
  below[keys_, prefix_, level_, order_] := Select[Union[Select[keys, Take[#, level - 1] === prefix &][[All, level]]],
    # <= order &];
  If[principal === None, Return[Module[{data = results[None]},
    build[prefix_, level_] := If[level > Length[coordinates], entry[data[prefix]],
      laurent[coordinates[[level]], Association[# -> build[Append[prefix, #], level + 1] & /@
        below[Keys[data], prefix, level, coordinates[[level, "Order"]]]]]];
    build[{}, 1]]]];
  Module[{index = principal["Index"], k = principal["Order"], earlier, later, r, point, original, combine, keys},
    earlier = coordinates[[;; index - 1]]; later = coordinates[[index ;;]];
    If[Length[later] =!= 1, Return[Failure["UnsupportedOrderedLimits", <|"Steps" -> steps|>], Module]];
    later = First[later]; r = steps["Regulators"][[index + 1]]; point = Expand[principal["Point"]];
    original[x_] := Simplify[x /. r -> (later["Variable"] - later["Point"]) /.
      First@Solve[later["Parameter"] == later["Relation"], later["Variable"]]];
    (* the remainder by {later power, u power} *)
    combine[prefix_] := Module[{poles = {}, remainder = <||>, add, series},
      add[key_, v_, e_, s_] := (remainder[key] = With[{old = Lookup[remainder, Key[key], {0, 0, 0}]},
        {old[[1]] + v, Sqrt[old[[2]]^2 + e^2], old[[3]] + s}]);
      KeyValueMap[Function[{location, data}, Module[{rows = Select[Normal[data], Take[#[[1]], index - 1] === prefix &],
          delta = Coefficient[Expand[point - location], r]},
        If[location === point,
          Do[If[0 <= row[[1, index]] <= k, add[{row[[1, index + 1]], row[[1, index]]}, Sequence @@ row[[2]]]], {row, rows}]];
        Do[With[{residue = Select[rows, #[[1, index]] === -m &], order = later["Order"] + If[location === point, 0, m + k]},
            AppendTo[poles, <|"Location" -> original[location], "Order" -> m,
              "Residue" -> laurent[later, Association[#[[1, index + 1]] -> entry[#[[2]]] & /@
                Select[residue, #[[1, index + 1]] <= order &]]]|>];
            If[location =!= point,
              Do[With[{c = Binomial[-m, j] delta^(-m - j)},
                  Do[add[{row[[1, index + 1]] - m - j, j}, -c row[[2, 1]], Abs[c] row[[2, 2]], Abs[c] row[[2, 3]]],
                    {row, residue}]],
                {j, 0, k}]]],
          {m, Union[-Select[rows[[All, 1, index]], Negative]]}]]], results];
      remainder = KeySelect[remainder, First[#] <= later["Order"] &];
      series[b_] := If[principal["Final"] === "Limit", entry[Lookup[remainder, Key[{b, 0}]]],
        <|"Operation" -> "Laurent", "Variable" -> principal["Parameter"], "Point" -> principal["SeriesPoint"], "Order" -> k,
          "Coefficients" -> KeySort[Association[Last[#1] -> entry[#2] & @@@ Normal[KeySelect[remainder, First[#] === b &]]]]|>];
      <|"Operation" -> "PrincipalParts", "Parameter" -> principal["Parameter"], "Point" -> principal["OriginalPoint"],
        "Poles" -> poles, "Remainder" -> laurent[later, Association[# -> series[#] & /@ Union[First /@ Keys[remainder]]]]|>];
    keys = Flatten[Keys /@ Values[results], 1];
    build[prefix_, level_] := If[level > Length[earlier], combine[prefix],
      laurent[earlier[[level]], Association[# -> build[Append[prefix, #], level + 1] & /@
        below[keys, prefix, level, earlier[[level, "Order"]]]]]];
    build[{}, 1]]
];

(* The cube integrals of each stage-02 integral at a numerical point, the
   parameters of the ordered limits at their points; None for an integral of
   another form. *)
psdIntegralCubes[integrals_List, steps_Association, point_List] :=
  Block[{$psdLimitPoint = With[{zero = Thread[steps["Regulators"] -> 0]}, Join[steps["Rules"] /. zero,
      If[steps["Principal"] === None, {}, {steps["Principal"]["Parameter"] -> (steps["Principal"]["Point"] /. zero)}]]]},
    psdIntegrals[#["Integral"], point] & /@ integrals];

(* Numerical groups of integrals, from their parametrization alone: integrals
   on the same regions merge there, keeping exact cancellation in one cube. *)
psdIntegralGroups[integrals_List, limits_List, point_List] := With[{cubes = psdIntegralCubes[integrals, psdSteps[limits], point]},
  GatherBy[Range[Length[integrals]], If[cubes[[#]] === None, None, Union[#["Region"] & /@ Flatten[cubes[[#]]]]] &]];

(* The ordered expansion of the sum of stage-02 integrals at a numerical
   point. With a principal-parts step the decomposed sectors are first
   analyzed for the pole locations of its parameter; each location is one
   pySecDec sum of all cube integrals expanded about it. *)
EvaluatePySecDecIntegral[integrals : {__?(RecordQ["MathematicalIntegral"])}, limits_List, point_List, settings_Association] :=
  Catch[Module[{steps, cubes, merged},
  If[!psdPoint[point], Throw[Failure["InvalidPySecDecPoint", <|"Point" -> point|>], psdTag]];
  steps = psdSteps[limits];
  If[steps === None, Throw[Failure["UnsupportedOrderedLimits", <|"OrderedLimits" -> limits|>], psdTag]];
  cubes = psdIntegralCubes[integrals, steps, point];
  If[MemberQ[cubes, None], Throw[None, psdTag]];
  merged = Flatten[psdSplit /@ Flatten[psdMerge /@ GatherBy[psdCanonical[psdPrimitive[#]] & /@ Flatten[cubes], psdMeasure]]];
  psdEvaluateCubes[merged, #["IntegralID"] & /@ integrals, steps, point, settings]
], psdTag];

(* The merged cube integrals evaluated by pySecDec, the parameters of the
   ordered limits as its regulators; the result tree is that of psdTree. *)
psdEvaluateCubes[integrals_List, ids_List, steps_Association, point_List, settings_Association] :=
  Catch[Module[{backend, names, regulatorNames, p = psdP["Principal"], input, analysis, locations,
      results = <||>, timings = <||>, rules, run},
  If[integrals === {}, Throw[<|"Integrals" -> ids, "Point" -> point, "Cubes" -> 0,
    "OrderedExpansion" -> 0|>, psdTag]];
  backend = psdBackend[settings];
  If[FailureQ[backend], Throw[backend, psdTag]];
  regulatorNames = Thread[steps["Regulators"] -> (steps["Regulators"] /. {psdR[k_] :> "r" <> ToString[k], psdU -> "u"})];
  names[rec_] := Join[Thread[rec["Variables"] -> Table["x" <> ToString[i], {i, Length[rec["Variables"]]}]],
    Normal[regulatorNames], {p -> "p"}];
  (* the cube integrals with the parameters of the ordered limits as regulators *)
  (* Powers of rational numbers with regulator exponents are constant bases
     of the integrand: pySecDec's prefactor expansion keeps the Gamma
     functions, phases, powers of Pi and rational functions of the
     regulators, whose leading orders do not mix the regulators. *)
  input[rec_, substitution_, numerator_] := Module[{vars = rec["Variables"], polys, contour = Null, text, prefactor, constants,
      pieces, halves, sympy, term},
    prefactor = rec["Prefactor"] /. substitution;
    constants = Cases[If[Head[prefactor] === Times, List @@ prefactor, {prefactor}],
      Power[c : (_Integer | _Rational), e_] /; !NumericQ[e]];
    prefactor = prefactor/(Times @@ constants);
    constants = constants /. Power[c_, e_] :> If[TrueQ[c < 0], (prefactor *= Exp[I Pi e]; {-c, e}), {c, e}];
    (* Bases of one exponent are one base, their product: every base is a
       function of its own in each sector's generated code, called, raised
       to its power and, with a regulator in its exponent, differentiated to
       a logarithm at every subtraction point. The Newton polytope of the
       product is the sum of theirs, so the sectors are the same. *)
    polys = KeyValueMap[{Expand[Times @@ #2], #1} &, GroupBy[Join[{#[[1]], Expand[#[[2]] /. substitution]} & /@ rec["Factors"],
      {#[[1]], Expand[#[[2]]]} & /@ constants], Last -> First]];
    If[rec["Contour"] =!= None, contour = Length[polys];
      AppendTo[polys, {rec["Contour"]["F"], rec["Contour"]["Exponent"] /. substitution}]];
    (* Preserve polynomial zeros exactly until C++ numerical code emission.
       Distinct monomials of the variables cannot cancel, so each coefficient,
       a function of the parameters, is substituted and expanded on its own;
       expanding the whole numerator after the substitution distributes every
       parameter power over all of its terms. The numerator, a polynomial in
       the regulators, is one integral per regulator monomial, the monomial in
       its prefactor: pySecDec expands a regulator-dependent numerator by
       derivatives of the whole sector integrand, whose generated code grows
       with every regulator order, while a monomial of the prefactor only
       shifts the orders. *)
    If[numerator, pieces = GroupBy[Flatten[Function[rule, {#[[1]], {rule[[1]], #[[2]]}} & /@
        CoefficientRules[Expand[rule[[2]] /. substitution], steps["Regulators"]]] /@ CoefficientRules[rec["Numerator"], vars], 1],
      First -> Last]];
    If[vars === {}, vars = {psdT["unit"]}];
    If[polys === {}, polys = {{First[vars], 0}}];
    sympy[e_] := psdSympy[e, names[<|"Variables" -> vars|>]];
    text = <|"variables" -> Table["x" <> ToString[i], {i, Length[vars]}],
      "polynomials" -> ({sympy[#[[1]]], sympy[#[[2]]]} & /@ polys), "contour" -> contour|>;
    (* a sum nested in halves, so that Python parses it without deep recursion *)
    halves[list_] := If[Length[list] === 1, First[list], With[{h = Quotient[Length[list], 2]},
      "(" <> halves[Take[list, h]] <> ")+(" <> halves[Drop[list, h]] <> ")"]];
    (* the text of a term {exponents, coefficient} of the numerator: a rational
       coefficient and the variables x1, x2, ... are written directly, there
       being thousands of terms in a numerator *)
    term[{e_, c_}] := StringJoin["(", If[MatchQ[c, _Integer | _Rational], ToString[c, InputForm], sympy[c]], ")",
      MapIndexed[Switch[#1, 0, "", 1, "*x" <> ToString[First[#2]], _, "*x" <> ToString[First[#2]] <> "**" <> ToString[#1]] &, e]];
    text = If[numerator,
      KeyValueMap[Join[text, <|"prefactor" -> sympy[prefactor Times @@ (steps["Regulators"]^#1)],
        "numerator" -> halves[term /@ #2]|>] &, pieces],
      Append[text, "prefactor" -> sympy[prefactor]]];
    If[!FreeQ[text, $Failed], Throw[Failure["PySecDecExpressionUnavailable", <|"Integral" -> rec|>], psdTag]];
    text];
  rules = steps["Rules"];
  (* runs of {location, orders, cube indices} in one job *)
  run[specs_] := Module[{result},
    result = psdExecute[psdRunScript[], <|"regulators" -> Values[regulatorNames], "workers" -> backend["Workers"],
        "epsrel" -> N[backend["RelativeError"]],
        "runs" -> Function[spec, With[{substitution = If[spec[[1]] === None, rules,
            Append[rules, steps["Principal"]["Parameter"] -> spec[[1]] + psdU]]},
          <|"orders" -> spec[[2]], "integrals" -> Flatten[input[#, substitution, True] & /@ integrals[[spec[[3]]]]]|>]] /@ specs|>,
      "run.json", "result.json", backend];
    If[FailureQ[result], Throw[Failure["PySecDecEvaluationFailed", <|"Integrals" -> ids,
      "Point" -> point, "Locations" -> specs[[All, 1]], "Cause" -> result|>], psdTag]];
    MapThread[Function[{spec, out}, timings[spec[[1]]] = out["seconds"];
      Association[#[[1]] -> {#[[2, 1]] + I #[[2, 2]], Abs[#[[3, 1]] + I #[[3, 2]]], #[[4]]} & /@ out["values"]]],
      {specs, result["runs"]}]];
  If[steps["Principal"] === None,
    results[None] = First[run[{{None, steps["Orders"], All}}]],
    analysis = psdExecute[psdAnalyzeScript[], <|"regulators" -> Append[Values[regulatorNames], "p"], "workers" -> backend["Workers"],
        "integrals" -> (KeyTake[input[#, Append[rules, steps["Principal"]["Parameter"] -> p], False], {"variables", "polynomials"}] & /@
          integrals)|>, "analyze.json", "analyze-result.json", backend];
    If[FailureQ[analysis], Throw[Failure["PySecDecAnalysisFailed", <|"Integrals" -> ids, "Cause" -> analysis|>], psdTag]];
    locations = psdLocations[Map[Block[{$Context = "psdIn`", $ContextPath = {"System`"}},
        ToExpression[StringReplace[#, "**" -> "^"], InputForm]] /. s_Symbol /; Context[s] === "psdIn`" :>
          Switch[SymbolName[s], "p", p, "u", psdU, _, psdR[ToExpression[StringDrop[SymbolName[s], 1]]]] &, analysis, {3}], steps, p];
    (* At P the remainder needs the declared orders, u through the order K
       of the last step. Elsewhere only the residues r_m are needed, through
       the requested later order n plus m + K for their Taylor coefficients at
       P: the expansion starts at n + K + 1 and is repeated when a pole of
       higher order appears. All locations run in one job. *)
    Module[{index = steps["Principal"]["Index"], point0 = Expand[steps["Principal"]["Point"]], k = steps["Principal"]["Order"],
        n, pending, values, poles},
      n = steps["Orders"][[index + 1]];
      pending = KeyValueMap[{#1, If[#1 === point0, ReplacePart[steps["Orders"], index -> k],
        ReplacePart[steps["Orders"], {index -> -1, index + 1 -> n + k + 1}]], #2["Integrals"]} &,
        locations];
      While[pending =!= {},
        values = run[pending];
        pending = Join @@ MapThread[Function[{spec, value},
          (* A pole coefficient counts when it stands out of its error, which is
             relative to the scale of its parts; a false pole only costs a pass. *)
          poles = Max[0, -Select[Normal[value], Abs[#[[2, 1]]] > 5 #[[2, 2]] + 10^-30 &][[All, 1, index]]];
          If[spec[[1]] === point0 || poles <= spec[[2, index + 1]] - n - k ||
              spec[[2, index + 1]] >= n + k + locations[spec[[1]]]["Order"],
            results[spec[[1]]] = value; {},
            {ReplacePart[spec, {2, index + 1} -> n + k + Min[poles, locations[spec[[1]]]["Order"]]]}]], {pending, values}]]]];
  <|"Integrals" -> ids, "Point" -> point, "Cubes" -> Length[integrals],
    "Locations" -> If[steps["Principal"] === None, {}, Keys[results]], "Seconds" -> timings,
    "OrderedExpansion" -> psdTree[results, steps]|>
], psdTag];

EvaluatePySecDecIntegral[___] := Failure["InvalidPySecDecEvaluationArguments", <||>];
