(* Fourier kernels of a celestial graph. Points are internal (integrated over
   dT dimensional flat celestial coordinates) or external (the directions of
   cut particles). A graph is a product of [(y_A - y_B)^2]^(-e) over its edges,
   and one internal point carries the plane wave:
     Integrate[Exp[I W.y_f] Product[((y_A-y_B)^2)^(-e_AB)], y_1 ... y_L],
   averaged over the rotations of W:
     CelestialFourierKernel[dT, w, {L, f}, edges, singles, pairs].
   Points 1..L are internal and L+1..L+m external; w = W.W; edges are
   {A, B, e}; singles are y_i.y_i, in the order of the external points; pairs
   are (y_i-y_j)^2 for i < j, in the order of Subsets. The kernel is a function
   of these invariants. An external point far from the internal points leaves
   the graph (celestialFarPoints). A graph with one internal point and one
   edge at it is a plane wave (celestialPlaneWave).

   The radial Mellin moment with y_i -> Sqrt[rho] y_i is
     Integrate[rho^(A-1) kernel[rho singles, rho pairs], {rho,0,Infinity}]:
   Schwinger parameters on the edges at internal points give a Gaussian
   integral of the graph polynomials
     U, U_f, C_i, V_ij: det M, its (f,f) minor, the weights of the mean
     y_f = Sum[C_i y_i]/U, and V = Sum[V_ij (y_i-y_j)^2]/U,
   with M the Laplacian of the internal points. The rotational average of
   the plane wave of the mean is Hypergeometric0F1[dT/2, -rho w T/4]. The
   integrals over rho and the overall Schwinger scale give
   Hypergeometric2F1[mu, e0; c; -T U/(V U_f)], whose Euler form leaves the
   projective integral in celestialKernelMoment; its parameters are positive,
   with one Schwinger parameter set to 1 (Cheng-Wu). *)
ClearAll[CelestialFourierKernel,celestialRemainderParts,celestialFarPoints,celestialPlaneWave,celestialCombineEdges,celestialChainReduce,
  celestialGraphPolynomials,celestialKernelMoment,celestialKernelArguments,celestialMomentVariableCount,celestialLocalLimits,celestialRelabeled,celestialCanonical];

(* The graph with the external points far removed, far from every other
   point: an edge to a far point becomes a constant, the square of that far
   point or of the difference of two far points. Their powers are returned
   as {point or pair, exponent}. Only edges between two far points stay
   constants as they stand. *)
celestialFarPoints[edges_List,far_List] := Module[{kept,removed,exponents},
  kept=Select[edges,!IntersectingQ[Most[#],far]&];
  removed=Select[edges,IntersectingQ[Most[#],far]&];
  exponents=Normal@GroupBy[Join@@Map[Function[edge,With[{points=Intersection[Most[edge],far]},
    If[Length[points]===2,{{points,Last[edge]}},{{First[points],Last[edge]}}]]],removed],First->Last,Total];
  <|"Edges"->kept,"Constants"->(DeleteCases[List@@@exponents,{_,0}])|>
];

(* Integrate[Exp[I W.y] ((y-Y)^2)^(-e), y] = Exp[I W.Y] times this. *)
celestialPlaneWave[e_,dT_,w_] := Pi^(dT/2) 2^(dT-2 e) Gamma[dT/2-e]/Gamma[e] w^(e-dT/2);

celestialCombineEdges[edges_List] := DeleteCases[
  KeyValueMap[Append[#1, Expand[#2]] &, GroupBy[edges, Sort[Most[#]] & -> Last, Total]], {_, _, 0}];

(* Integrate every degree-two non-Fourier vertex using the convolution
     integral dx / ((x-a)^2)^p ((x-b)^2)^q
       = C(p,q;d) / ((a-b)^2)^(p+q-d/2).
   C is initially defined for Re[p],Re[q]<d/2 and Re[p+q]>d/2,
   then continued meromorphically (Isaev, arXiv:0709.0419, eq. 3.3).
   Parallel edges add their exponents before counting degree. A non-Fourier
   vertex with zero or one neighbor is a scaleless integral. The unreduced
   graph remains explicit; no special graph or detector is recognized. *)
celestialChainReduce[internal_List, fourier_, edges_List, d_] := Module[
  {points = internal, rows = celestialCombineEdges[edges], coefficient = 1,
   vertex, incident, neighbors, p, q},
  While[True,
    If[FreeQ[rows, fourier], coefficient = 0; Break[]];
    vertex = SelectFirst[DeleteCases[points, fourier],
      Count[rows, row_ /; MemberQ[Most[row], #]] <= 2 &, None];
    If[vertex === None, Break[]];
    incident = Select[rows, MemberQ[Most[#], vertex] &];
    If[Length[incident] < 2, coefficient = 0; Break[]];
    neighbors = First[DeleteCases[Most[#], vertex]] & /@ incident;
    {p, q} = incident[[All, 3]];
    coefficient *= Pi^(d/2) Gamma[d/2-p] Gamma[d/2-q] Gamma[p+q-d/2]/
      (Gamma[p] Gamma[q] Gamma[d-p-q]);
    rows = celestialCombineEdges[Append[Select[rows, !MemberQ[Most[#], vertex] &],
      Append[neighbors, p+q-d/2]]];
    points = DeleteCases[points, vertex]];
  <|"Coefficient" -> coefficient, "Internal" -> points, "Edges" -> rows|>
];

(* The polynomials of a graph in the parameters of its edges at internal
   points. rows are {A, B, parameter} with A internal. *)
celestialGraphPolynomials[{internal_Integer,fourier_Integer},external_Integer,rows_List] := Module[
  {laplacian,couplings,adjugate},
  laplacian=ConstantArray[0,{internal,internal}];
  couplings=ConstantArray[0,{internal,external}];
  Do[With[{a=row[[1]],b=row[[2]],x=row[[3]]},
    laplacian[[a,a]]+=x;
    If[b<=internal,laplacian[[b,b]]+=x;laplacian[[a,b]]-=x;laplacian[[b,a]]-=x,
      couplings[[a,b-internal]]+=x]],{row,rows}];
  adjugate=If[internal===1,{{1}},
    Table[(-1)^(i+j) Det[Drop[laplacian,{j},{i}]],{i,internal},{j,internal}]];
  <|"U"->Det[laplacian],"Minor"->adjugate[[fourier,fourier]],"Weights"->adjugate[[fourier]].couplings,
    "Pairs"->Map[Function[pair,couplings[[All,pair[[1]]]].adjugate.couplings[[All,pair[[2]]]]],
      Subsets[Range[external],{2}]]|>
];

(* A positive internal edge carries one parameter; an edge between external
   points is a power of its invariant. Moment variables: all parameters but
   one and the Euler coordinate of the hypergeometric function. *)
celestialMomentVariableCount[CelestialFourierKernel[_,_,{internal_,_},edges_,_,_]] :=
  Count[edges,{a_,_,_}/;a<=internal];

celestialKernelArguments[_[_,_,_,_,singles_,pairs_]] := DeleteCases[Join[singles,pairs],0];

(* A relabeling of the external points leaves a kernel unchanged. The kernel with
   the new label order[[i]] on point i, and the least of all its relabelings. *)
celestialRelabeled[head_[dT_,w_,{internal_,fourier_},edges_,singles_,pairs_],order_List] := Module[
  {map=Join[Range[internal],internal+order],inverse=Ordering[order],subsets=Subsets[Range[Length[singles]],{2}]},
  head[dT,w,{internal,fourier},Sort[Join[Sort[map[[Most[#]]]],{Last[#]}]&/@edges],singles[[inverse]],
    pairs[[First@FirstPosition[subsets,Sort[inverse[[#]]]]&/@subsets]]]];
celestialCanonical[kernel_] := First@Sort[celestialRelabeled[kernel,#]&/@Permutations[Range[Length[kernel[[5]]]]]];

(* The limits of a graph with one internal point in which every external point
   but one leaves it, with no constant left: {K, s}, the plane wave K Exp[I W.y]
   at the point of square s. *)
celestialLocalLimits[CelestialFourierKernel[dT_,w_,{1,1},edges_,singles_,_]] := MapIndexed[
  Function[{s,index},With[{graph=celestialFarPoints[edges,Delete[Range[2,Length[singles]+1],First[index]]]},
    {celestialPlaneWave[graph["Edges"][[1,3]],dT,w],s}]],singles];

(* A kernel minus its local limits as its graph minus each limit: the plane
   wave of the edge left at a single point times the rotational average of
   the wave at that point, 0F1(dT/2; -w s/4), each continued on its own. *)
celestialRemainderParts[CelestialFourierRemainder[arguments___]] := With[{kernel=CelestialFourierKernel[arguments]},
  kernel-Total[#[[1]] Hypergeometric0F1[kernel[[1]]/2,-kernel[[2]] #[[2]]/4]&/@celestialLocalLimits[kernel]]];

(* The value and conditions of the moment with exponent A, at the invariants of the
   kernel, as a function of the supplied variables, Length[variables] =
   celestialMomentVariableCount, on (0, Infinity). *)
celestialKernelMoment[CelestialFourierKernel[dT_,w_,{internal_,fourier_},edges_,singles_,pairs_],A_,variables_List] := Module[
  {external=Length[singles],inner,outer,exponents,parameters,c=dT/2,mu,e0,polynomials,U,minor,V,T,weights,u,
   invariantPairs=Subsets[Range[Length[singles]],{2}],invariant},
  inner=Select[edges,#[[1]]<=internal&];
  outer=Complement[edges,inner];
  exponents=inner[[All,3]];
  parameters=Append[Most[variables],1];
  u=Last[variables];
  (* Each external pair has one invariant, its position in Subsets. *)
  invariant[{a_,b_}] := pairs[[First@FirstPosition[invariantPairs,Sort[{a-internal,b-internal}]]]];
  mu=A-Total[outer[[All,3]]];
  e0=mu+internal c-Total[exponents];
  polynomials=celestialGraphPolynomials[{internal,fourier},external,
    MapThread[{#1[[1]],#1[[2]],#2}&,{inner,parameters}]];
  {U,minor,weights}=Lookup[polynomials,{"U","Minor","Weights"}];
  V=polynomials["Pairs"].pairs;
  T=U weights.singles-Total[MapThread[weights[[#1[[1]]]] weights[[#1[[2]]]] #2&,{invariantPairs,pairs}]];
  <|"Value"->Times@@(invariant[Most[#]]^(-Last[#])&/@outer) Pi^(internal c) Gamma[c] Gamma[e0]/
      (Times@@(Gamma/@exponents) Gamma[c-mu]) (w/4)^(-e0) Times@@(parameters^(exponents-1)) U^(e0+mu-c) V^(e0-mu) *
      (V minor (1+u)+u T)^(-e0) u^(mu-1) (1+u)^(e0-c),
    "PoleExponent"->e0,"Conditions"->{Re[mu]>0,Re[c-mu]>0,Re[e0]>0}|>
];
