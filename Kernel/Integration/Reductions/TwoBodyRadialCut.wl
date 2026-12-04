(* Two future massless shells with fixed total light-cone momentum and zero
   total transverse momentum. The remaining cut is affine in transverse
   momentum squared and the density is homogeneous in that coordinate.
   A linear delta measures either the simplex fraction or an external
   parameter. Every branch is continued from its radial convergence domain. *)
ClearAll[twoBodyCutChart, twoBodyUnitPowers, twoBodyCutBranch,
  twoBodyCutPrepare, twoBodyCutValue, twoBodyBetaMoment, twoBodyCutEvaluate];

DefineIntegralReduction["TwoBodyRadialCut", <|
  "Structure" -> <|"CoordinateRoles" -> {"VectorIntegration"}|>, "Priority" -> -15,
  "Prepare" -> twoBodyCutPrepare, "Evaluate" -> twoBodyCutEvaluate|>];

twoBodyCutChart[input_, y_, t_] := Module[
  {frame,constraints=input["Constraints"],facts=input["Assumptions"],vars,dim,n,nb,g,metric,q,basis,table,
   scalar,dots,products,shells,classes,rest,angles,fractions,parameters,delta,angle,intercept,slope,sign,bound,density,power,weight},
  frame=radialCutFrame[input,2];If[frame===None,Return[None]];
  {vars,dim,q,n,nb,metric,g}=frame;basis=Join[vars,{n,nb}];
  (* k1^+ = q y, k2^+ = q (1-y), k1_perp = -k2_perp, t = |k_perp|^2. *)
  table = {{0, t/(2 y (1-y)), q y, g t/(2 q y)},
    {t/(2 y (1-y)), 0, q (1-y), g t/(2 q (1-y))},
    {q y, q (1-y), 0, g}, {g t/(2 q y), g t/(2 q (1-y)), g, 0}};
  shells = Join[Lookup[constraints,"Distribution"], DiracDelta[Dot[#,metric,#]] & /@ vars,
    HeavisideTheta[Indexed[#,{1}]] & /@ vars];
  classes = radialCutClasses[input["Expression"]];
  If[classes === None, Return[None]];
  Catch[
    dots = Union@Cases[input["Expression"], Dot[_,metric,_], {0,Infinity}];
    products = Dispatch[(# -> Together[radialCutVectorComponents[#[[1]],basis,twoBodyCutChart].table.radialCutVectorComponents[#[[3]],basis,twoBodyCutChart]]) & /@ dots];
    scalar[e_] := Module[{v = e /. products, propagators},
      propagators = Union@Cases[v, _BoundaryValuePower, {0,Infinity}];
      (* Integer propagators with no open-domain pole agree for either i0.
         A fractional power additionally needs a positive base. *)
      v = v /. Dispatch[Map[Function[prop, With[{base = Factor[prop[[1]]]},
        If[!TrueQ[Simplify[If[IntegerQ[prop[[2]]], base != 0, base > 0],
              facts && 0 < y < 1 && t > 0]], Throw[None,twoBodyCutChart]];
        prop -> base^prop[[2]]]], propagators]];
      If[!FreeQ[v, _Dot | _Indexed] || !FreeQ[v, Alternatives @@ basis], Throw[None,twoBodyCutChart]];
      Factor[v]];
    Table[
      If[!ContainsAll[class[[1]],shells], Throw[None,twoBodyCutChart]];
      rest = Complement[class[[1]],shells]; angles = Cases[rest,_HeavisideTheta]; fractions = Cases[rest,_DiracDelta];
      If[Length[rest] =!= 2 || Length[angles] =!= 1 || Length[fractions] =!= 1, Throw[None,twoBodyCutChart]];
      delta = scalar[fractions[[1,1]]];
      If[!FreeQ[delta,t], Throw[None,twoBodyCutChart]];
      parameters = Select[Keys[input["Parameters"]], !FreeQ[delta,#] && TrueQ[Simplify[0 < # <= 1,facts]] &];
      If[Length[parameters] =!= 1, Throw[None,twoBodyCutChart]];
      angle = scalar[angles[[1,1]]]; intercept = angle /. t -> 0; slope = Coefficient[angle,t];
      If[slope === 0 || !FreeQ[{intercept,slope},t] || Together[angle-intercept-slope t] =!= 0,
        Throw[None,twoBodyCutChart]];
      sign = Simplify[Sign[intercept], facts && 0 < y < 1]; bound = Factor[-intercept/slope];
      If[!MemberQ[{-1,1},sign] || !TrueQ[Simplify[bound > 0,facts && 0 < y < 1]], Throw[None,twoBodyCutChart]];
      density = scalar[class[[2]]];
      If[density === 0, Nothing,
        power = Exponent[Numerator[density],t] - Exponent[Denominator[density],t];
        weight = Factor[density /. t -> 1];
        If[!IntegerQ[power] || Together[density - weight t^power] =!= 0, Throw[None,twoBodyCutChart]];
        {First[parameters], delta, bound, FullSimplify[sign weight/(4 q y (1-y))], Expand[(dim-2)/2+power]}],
      {class,classes}], twoBodyCutChart]
];

(* e = y^a (1-y)^b P(y), with P a polynomial nonzero at both ends. *)
twoBodyUnitPowers[e_, y_] := Module[{r = Together[e], n, d, a, b, polynomial},
  n = Numerator[r]; d = Denominator[r];
  If[!PolynomialQ[n,y] || !PolynomialQ[d,y], Throw[None,twoBodyCutPrepare]];
  a = Exponent[n,y,Min] - Exponent[d,y,Min];
  b = Exponent[n /. y -> 1-y,y,Min] - Exponent[d /. y -> 1-y,y,Min];
  polynomial = Factor[r/(y^a (1-y)^b)];
  If[!PolynomialQ[polynomial,y], Throw[None,twoBodyCutPrepare]];
  {a,b,polynomial}
];

twoBodyCutBranch[{z_, delta_, bound_, weight_, p_}, y_, dim_, facts_, points_] := Module[
  {v, slope, root, jacobian, reducedWeight, u, i, j, scale, m, n, polynomial, prefactor, a, b, endpointOrder},
  v = If[FreeQ[delta,y],z,y]; slope = Coefficient[delta,v];
  If[slope === 0 || p === 0, Throw[None,twoBodyCutPrepare]];
  root = Factor[-(delta /. v -> 0)/slope];
  If[!FreeQ[{slope,root},v] || Together[delta-slope (v-root)] =!= 0, Throw[None,twoBodyCutPrepare]];
  If[!TrueQ[Simplify[If[v === z,0 < root <= 1,0 < root < 1],facts && 0 < z < 1]], Throw[None,twoBodyCutPrepare]];
  jacobian = Simplify[Abs[slope],facts && 0 < y < 1];
  u = If[v === z,y,z];
  {i,j,scale} = twoBodyUnitPowers[Factor[bound /. v -> root],u];
  If[!FreeQ[scale,u], Throw[None,twoBodyCutPrepare]];
  reducedWeight = Factor[(weight/jacobian) /. v -> root];
  If[reducedWeight === 0, Return[Nothing]];
  {m,n,polynomial} = twoBodyUnitPowers[reducedWeight,u];
  (* The angular volume and the t primitive, with t ranging either from
     zero to its bound or from the bound to infinity (sign in weight). *)
  prefactor = Pi^((dim-2)/2) scale^p/(p Gamma[(dim-2)/2]);
  a = Expand[i p+m]; b = Expand[j p+n];
  If[v === z,
    If[AnyTrue[{a,b},IntegerQ[#] && # <= -1 &], Throw[None,twoBodyCutPrepare]];
    Return[<|"Measure" -> "Beta", "Factor" -> prefactor DiracDelta[z-root],
      "Variable" -> y, "Polynomial" -> polynomial, "Exponents" -> {a,b}|>]];
  endpointOrder = Simplify[b /. points];
  If[!(TrueQ[endpointOrder > -1] || (endpointOrder === -1 && Expand[b+1] =!= 0)), Throw[None,twoBodyCutPrepare]];
  <|"Measure" -> If[endpointOrder === -1,"Endpoint","Density"], "Factor" -> prefactor,
    "Variable" -> z, "Polynomial" -> polynomial, "Exponents" -> {a,b}|>
];

twoBodyCutPrepare[input_Association, context_Association] := Module[{y,t,chart,points},
  chart = twoBodyCutChart[input,y,t];
  If[chart === None, Return[None]];
  points = orderedLimitSubstitutions[Lookup[context,"OrderedLimits",{}]];
  Catch[<|"Branches" -> (twoBodyCutBranch[#,y,input["Integration"]["Dimension"],input["Assumptions"],points] & /@ chart)|>,
    twoBodyCutPrepare]
];

(* B(a+j,b) / B(a,b) = (a)_j/(a+b)_j; only the polynomial is expanded. *)
twoBodyBetaMoment[poly_, y_, a_, b_] := Module[{factors, common, weights, ratio = 1, total},
  factors = If[Head[poly] === Times,List @@ poly,{poly}];
  common = Times @@ Select[factors,FreeQ[#,y]&];
  weights = CoefficientList[Cancel[poly/common],y];
  (* If a+b is a fixed Gamma pole, the shifted terms can still be finite.
     Use each reciprocal Gamma before forming the polynomial moment. *)
  If[IntegerQ[Expand[a+b]] && Expand[a+b] <= 0,
    Return[common Gamma[b] Sum[weights[[k+1]] Gamma[Expand[a+k]]/Gamma[Expand[a+b+k]],
      {k,0,Length[weights]-1}]]];
  total = First[weights];
  Do[ratio = Factor[ratio (a+k-1)/(a+b+k-1)]; total += weights[[k+1]] ratio,{k,Length[weights]-1}];
  common Factor[total] Gamma[a] Gamma[b]/Gamma[Expand[a+b]]
];

twoBodyCutValue[branch_] := Module[{u = branch["Variable"], poly = branch["Polynomial"], a, b, h, residue},
  {a,b} = branch["Exponents"]; h = u^a poly;
  branch["Factor"] Switch[branch["Measure"],
    "Beta", twoBodyBetaMoment[poly,u,Expand[a+1],Expand[b+1]],
    "Density", (1-u)^b h,
    "Endpoint", residue = Factor[h /. u -> 1];
      Factor[(h-residue)/(1-u)] (1-u)^(b+1) +
        residue (DiracDelta[1-u]/(b+1) + EndpointPlusPower[1-u,Expand[b+1],0])]
];
twoBodyCutEvaluate[data_Association] := IntegralReductionValue[Total[twoBodyCutValue /@ data["Branches"]]];
