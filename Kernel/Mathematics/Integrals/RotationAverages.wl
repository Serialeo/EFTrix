(* Average of an integrand over the rotations that fix the total momentum.

   The constraints n.P = c, nbar.P = c and P_perp = 0 on one momentum P, with
   n.n = nbar.nbar = 0, n.nbar = 2 in the metric g and c > 0, fix P = c t,
   t = (n + nbar)/2. A rotation about t moves n = t + e over the unit sphere
   S^(d-2) of e and keeps nbar = 2 t - n. Rotating n, nbar and every
   integration vector together leaves these constraints and the integral of
   a Lorentz-invariant integrand unchanged, so the integrand may be replaced
   by its average over e. With nbar = 2 t - n, n.t = t.t = 1 and n.n = 0 its
   dependence on the direction is through n.v and DirectionDelta. For future
   null v (an on-shell delta and a positive-energy theta in the integrand),
   E_v = t.v and h = (d-2)/2:
     <(n.v)^a> = E_v^a 2^a Gamma[d-2] Gamma[h+a]/(Gamma[a+d-2] Gamma[h]),
     <(n.v1)^a (n.v2)^b> = E_v1^a E_v2^b 2^(a+b) Gamma[d-2] Gamma[h+a] Gamma[h+b]/
       (Gamma[a+b+d-2] Gamma[h]^2) Hypergeometric2F1[-a,-b,h,1-z],
       z = v1.v2/(2 E_v1 E_v2),
     <DirectionDelta[n,nbar,w,g] f(n)> = f(w/E_w)/Omega,
       Omega = 2 Pi^((d-1)/2)/Gamma[(d-1)/2].
   A power of a product of nonnegative factors (positive numbers and products
   of future vectors) is the product of their powers. Any other dependence on
   the direction leaves the integral outside this form (None). The average
   is linear, so it acts inside sums and inside a boundary limit, which is
   taken after all integrations. In the result t.v is the product with the
   time vector T of the frame, declared in the geometry by T.T = T.n =
   T.nbar = 1, which fix T = (n + nbar)/2 (its definition), orthogonal to
   the transverse space and future directed: one scalar product per
   momentum, as the measurement depends on it. The averaged integrand
   depends on n and nbar only through T, and the constraints are
   delta(n.P - c) delta(nbar.P - c) delta^(d-2)(P_perp) = delta^d(P - c T)/2
   (d^d P = d(n.P) d(nbar.P) d^(d-2)P_perp/2), so the result is written with
   this one constraint and no longer refers to n or nbar. *)

ClearAll[integralRotationAverage,rotationAverageFrame,rotationAverageSide,rotationAverageDot,
  rotationAverageValue,rotationAverageFactor,rotationAverageMonomial,rotationAverageFutureNullQ,
  rotationAverageFutureQ,rotationAverageNonnegativeQ,rotationAverageTime,rotationAverageDelta];

DirectionDelta::usage = "DirectionDelta[n,nbar,v,g] is the Dirac distribution on the unit sphere S^(d-2) of the frame t = (n+nbar)/2, with n.n = nbar.nbar = 0 and n.nbar = 2 in the metric g, at the direction of the future null vector v: it is supported where v/(t.v) = n and integrates to 1 over the direction of n.";

(* The constraints, or None when they do not fix one momentum to c t. *)
rotationAverageFrame[input_Association] := Module[{constraints=input["Constraints"],linear,orthogonal,basis,g,c},
  If[Length[constraints]=!=3 || !SameQ@@Lookup[constraints,"MomentumArgument"],Return[None]];
  linear=Select[constraints,#["Projection"]["Kind"]==="LinearFunctional"&];
  orthogonal=Select[constraints,#["Projection"]["Kind"]==="OrthogonalProjection"&];
  If[Length[linear]=!=2 || Length[orthogonal]=!=1,Return[None]];
  basis=orthogonal[[1]]["Projection"]["KernelBasis"];g=orthogonal[[1]]["Projection"]["Metric"];
  c=linear[[1]]["Target"];
  If[orthogonal[[1]]["Target"]=!=0 || orthogonal[[1]]["Projection"]["KernelGram"]=!={{0,2},{2,0}} ||
      Sort[#["Projection"]["Vector"]&/@linear]=!=Sort[basis] || linear[[2]]["Target"]=!=c ||
      !AllTrue[linear,#["Projection"]["Metric"]===g&] || !TrueQ[Simplify[c>0,input["Assumptions"]]],
    Return[None]];
  <|"Directions"->basis,"Metric"->g,"Distributions"->Lookup[constraints,"Distribution"],
    "Momentum"->constraints[[1]]["MomentumArgument"],"Target"->c,"Variables"->constraints[[1]]["Variables"]|>
];

(* A vector x = a n + b t + r, with nbar = 2 t - n. *)
rotationAverageSide[x_,n_,nbar_] := With[{e=Expand[x]},
  With[{an=Coefficient[e,n],ab=Coefficient[e,nbar]},{an-ab,2 ab,Expand[e-an n-ab nbar]}]];

(* x.y by bilinearity: n.n = 0, n.t = t.t = 1. *)
rotationAverageDot[Dot[x_,g_,y_],n_,nbar_] := Module[{a,b,ndot,tdot},
  a=rotationAverageSide[x,n,nbar];b=rotationAverageSide[y,n,nbar];
  ndot[0]=0;ndot[v_] := Dot[n,g,v];
  tdot[0]=0;tdot[v_] := rotationAverageTime[v];
  a[[1]] b[[2]]+a[[2]] b[[1]]+a[[2]] b[[2]]+a[[1]] ndot[b[[3]]]+b[[1]] ndot[a[[3]]]+
    a[[2]] tdot[b[[3]]]+b[[2]] tdot[a[[3]]]+If[a[[3]]===0 || b[[3]]===0,0,vectorIntegralDot[g,a[[3]],b[[3]]]]
];

(* A vector is future null when the integrand puts it on shell at positive
   energy. *)
rotationAverageFutureNullQ[v_,expression_,g_] := Module[{terms=vectorIntegralTerms[v],square},
  If[terms===None || terms==={},Return[False]];
  square=vectorIntegralDot[g,v,v];
  !FreeQ[expression,DiracDelta[x_]/;Expand[vectorIntegralNormalize[x]-square]===0] &&
    !FreeQ[expression,HeavisideTheta[y_]/;Expand[y-Total[#[[1]] Indexed[#[[2]],{1}]&/@terms]]===0]
];

rotationAverageFutureQ[v_,n_,expression_,g_] := v===n || rotationAverageFutureNullQ[v,expression,g];

rotationAverageNonnegativeQ[x_,n_,expression_,g_] := Which[
  NumericQ[x],TrueQ[x>0],
  MatchQ[x,_rotationAverageTime],rotationAverageFutureNullQ[First[x],expression,g],
  MatchQ[x,Dot[_,g,_]],rotationAverageFutureQ[x[[1]],n,expression,g] && rotationAverageFutureQ[x[[3]],n,expression,g],
  MatchQ[x,_Power],rotationAverageNonnegativeQ[First[x],n,expression,g],
  MatchQ[x,_Times],AllTrue[List@@x,rotationAverageNonnegativeQ[#,n,expression,g]&],
  True,False];

(* A factor as {direction-free part, atoms}: {v, a} for (n.v)^a and
   {"Delta", w} for a direction delta; None for any other dependence. *)
rotationAverageFactor[f_,n_,expression_,g_] := Which[
  FreeQ[f,n|rotationAverageDelta],{f,{}},
  MatchQ[f,Dot[n,g,_]],{1,{{f[[3]],1}}},
  MatchQ[f,rotationAverageDelta[_]],{1,{{"Delta",First[f]}}},
  MatchQ[f,Power[Dot[n,g,_],_]],{1,{{f[[1,3]],f[[2]]}}},
  MatchQ[f,Power[_Times|_Power,_]] && rotationAverageNonnegativeQ[First[f],n,expression,g],
    With[{parts=If[Head[First[f]]===Times,
        rotationAverageFactor[Power[#,Last[f]],n,expression,g]&/@List@@First[f],
        {rotationAverageFactor[Power[f[[1,1]],f[[1,2]] Last[f]],n,expression,g]}]},
      If[MemberQ[parts,None],None,{Times@@parts[[All,1]],Join@@parts[[All,2]]}]],
  True,None];

rotationAverageMonomial[atoms_List,n_,nbar_,g_,d_,expression_] := Module[
  {deltas,powers,h=(d-2)/2,time,v,a,b},
  deltas=Cases[atoms,{"Delta",w_}:>Expand[w]];
  powers=DeleteCases[GroupBy[Cases[atoms,{w:Except["Delta"],e_}:>{Expand[w],e}],First->Last,Total],0];
  If[!AllTrue[Join[deltas,Keys[powers]],rotationAverageFutureNullQ[#,expression,g]&],Return[None]];
  time=rotationAverageTime;
  Which[
    Length[deltas]===1,Gamma[(d-1)/2]/(2 Pi^((d-1)/2))*
      Times@@KeyValueMap[(vectorIntegralDot[g,First[deltas],#1]/time[First[deltas]])^#2&,powers],
    Length[deltas]>1,None,
    Length[powers]===0,1,
    Length[powers]===1,{v,a}={First[Keys[powers]],First[Values[powers]]};
      time[v]^a 2^a Gamma[d-2] Gamma[h+a]/(Gamma[a+d-2] Gamma[h]),
    Length[powers]===2,{a,b}=Values[powers];v=Keys[powers];
      time[v[[1]]]^a time[v[[2]]]^b 2^(a+b) Gamma[d-2] Gamma[h+a] Gamma[h+b]/(Gamma[a+b+d-2] Gamma[h]^2)*
        Hypergeometric2F1[-a,-b,h,1-vectorIntegralDot[g,v[[1]],v[[2]]]/(2 time[v[[1]]] time[v[[2]]])],
    True,None]
];

(* Linear in the sums that carry the direction; each product of the
   remaining factors is one monomial. *)
rotationAverageValue[x_,n_,nbar_,g_,d_,expression_] := Module[{factors,free,dependent,sum,parts,monomial},
  If[FreeQ[x,n|rotationAverageDelta],Return[x]];
  If[Head[x]===Plus,Return[rotationAverageValue[#,n,nbar,g,d,expression]&/@x]];
  (* a boundary limit is taken after all integrations *)
  If[MatchQ[x,Inactive[Limit][_,__]],Return[ReplacePart[x,1->rotationAverageValue[First[x],n,nbar,g,d,expression]]]];
  factors=If[Head[x]===Times,List@@x,{x}];
  free=Select[factors,FreeQ[#,n|rotationAverageDelta]&];
  dependent=Select[factors,!FreeQ[#,n|rotationAverageDelta]&];
  sum=FirstPosition[dependent,Inactive[Limit][_,__],None,{1}];
  If[sum=!=None,Return[With[{limit=Extract[dependent,sum]},rotationAverageValue[
    ReplacePart[limit,1->Times@@Delete[factors,Position[factors,limit,{1},1]]*First[limit]],n,nbar,g,d,expression]]]];
  sum=FirstPosition[dependent,_Plus,None,{1}];
  If[sum=!=None,Return[(Times@@free) Total[
    rotationAverageValue[# Times@@Delete[dependent,sum],n,nbar,g,d,expression]&/@List@@Extract[dependent,sum]]]];
  parts=rotationAverageFactor[#,n,expression,g]&/@dependent;
  If[MemberQ[parts,None],Throw[None,rotationAverageFactor]];
  monomial=rotationAverageMonomial[Join@@parts[[All,2]],n,nbar,g,d,expression];
  If[monomial===None,Throw[None,rotationAverageFactor]];
  (Times@@free) (Times@@parts[[All,1]]) monomial
];

(* The integral with its integrand averaged over the rotations about the
   fixed total momentum, or None. *)
integralRotationAverage[input_Association] := Module[{frame,g,d,marks,body,deltas,n,nbar,averaged,time,geometry,identity},
  frame=rotationAverageFrame[input];If[frame===None,Return[None]];
  g=frame["Metric"];d=input["Geometry"]["Metrics"][g]["Dimension"];
  marks=Table[Unique["constraint"],{Length[frame["Distributions"]]}];
  body=input["Expression"]/.Thread[frame["Distributions"]->marks];
  If[FreeQ[body,Alternatives@@frame["Directions"]],Return[None]];
  deltas=Cases[body,_DirectionDelta,{0,Infinity}];
  {n,nbar}=If[deltas==={},frame["Directions"],Take[List@@First[deltas],2]];
  If[!AllTrue[deltas,#[[1]]===n && #[[2]]===nbar && #[[4]]===g&],Return[None]];
  averaged=vectorIntegralScope[input,Catch[
    body=body/.{DirectionDelta[n,nbar,w_,g]:>rotationAverageDelta[w],
      dot:Dot[_,g,_]/;!FreeQ[dot,n|nbar]:>rotationAverageDot[dot,n,nbar]};
    Which[!FreeQ[body,nbar],None,
      FreeQ[body,n|rotationAverageDelta],None,
      True,rotationAverageValue[body,n,nbar,g,d,body]],
    rotationAverageFactor]];
  If[averaged===None,Return[None]];
  time=Symbol["EFTrix`Mathematics`Vectors`v"<>IntegerString[Hash[{"RotationFrame",Sort[{n,nbar}],g},"SHA256"],36]];
  geometry=input["Geometry"];
  geometry["Vectors"]=Append[geometry["Vectors"],time-><|"Metric"->g,"Domain"->Reals,"MassDimension"->0|>];
  geometry["Metrics"]=Association@KeyValueMap[Function[{metric,data},metric->Which[
      metric===g,Append[data,"GramRules"->Join[data["GramRules"],
        {Dot[time,g,time]->1,Dot[time,g,n]->1,Dot[time,g,nbar]->1}]],
      Lookup[data,"ParentSpace",None]===g && SubsetQ[Lookup[data,"OrthogonalTo",{}],{n,nbar}],
        Append[data,"OrthogonalTo"->Append[data["OrthogonalTo"],time]],
      True,data]],geometry["Metrics"]];
  geometry["FutureDirections"]=Append[Lookup[geometry,"FutureDirections",{}],time];
  geometry["VectorDefinitions"]=Append[Lookup[geometry,"VectorDefinitions",{}],time->(n+nbar)/2];
  (* the three constraints are (1/2) delta^d(P - c T) *)
  identity=Inactive[DiracDelta][<|"Vector"->frame["Momentum"]-frame["Target"] time,"Dimension"->d|>];
  averaged=averaged/.Times[Sequence@@marks,rest___]:>identity/2 Times[rest];
  If[!FreeQ[averaged,Alternatives@@marks],Return[None]];
  Join[input,<|"Geometry"->geometry,"Expression"->(averaged/.rotationAverageTime[v_]:>Dot[time,g,v]),
    "Constraints"->{<|"Distribution"->identity,"MomentumArgument"->frame["Momentum"]-frame["Target"] time,"Target"->0,
      "Variables"->frame["Variables"],
      "Projection"-><|"Kind"->"Identity","Matrix"->Inactive[IdentityMatrix][d],"Metric"->g,"Dimension"->d|>|>}|>]
];
