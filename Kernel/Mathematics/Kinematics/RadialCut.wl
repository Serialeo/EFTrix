(* Coordinates shared by radial integration on future massless shells. *)
ClearAll[radialCutClasses, radialCutFrame, radialCutVectorComponents, radialRealQ];
radialCutClasses[expression_] := Module[{atoms, labels, marker, polynomial, terms},
  atoms = Union@Cases[expression, _DiracDelta | _HeavisideTheta | Inactive[DiracDelta][_], {0, Infinity}];
  labels = Array[marker,Length[atoms]];
  polynomial = expression /. Dispatch[Thread[atoms -> labels]];
  If[!PolynomialQ[polynomial, labels], Return[None]];
  terms = CoefficientRules[polynomial, labels];
  If[AnyTrue[terms, Max[First[#]] > 1 &], Return[None]];
  {Pick[atoms, First[#], 1], Last[#]} & /@ terms
];

radialCutFrame[input_, count_Integer] := Module[
  {integration=input["Integration"],constraints=input["Constraints"],facts=input["Assumptions"],
   vars,dim,linear,transverse,n,metric,q,projection,basis,gram,g},
  vars = Lookup[integration["Variables"], "Variable"]; dim = integration["Dimension"];
  If[Length[vars] =!= count || Length[constraints] =!= 2 ||
     FreeQ[input["Expression"], HeavisideTheta[h_] /; !FreeQ[h, _Dot]], Return[None]];
  linear = Select[constraints, #["Projection"]["Kind"] === "LinearFunctional" &];
  transverse = Select[constraints, #["Projection"]["Kind"] === "OrthogonalProjection" &];
  If[Length[linear] =!= 1 || Length[transverse] =!= 1, Return[None]];
  {linear, transverse} = First /@ {linear, transverse};
  q = linear["Target"]; n = linear["Projection"]["Vector"]; metric = linear["Projection"]["Metric"];
  projection = transverse["Projection"]; basis = projection["KernelBasis"];
  If[Length[basis] =!= 2 || !MemberQ[basis, n] || Sort[basis] =!= Sort[input["Geometry"]["FutureDirections"]] ||
     transverse["Target"] =!= 0 || projection["Metric"] =!= metric || projection["Dimension"] =!= dim-2 ||
     input["Geometry"]["Metrics"][metric]["Signature"] =!= {1,dim-1} ||
     !AllTrue[constraints, Expand[#["MomentumArgument"] - Total[vars]] === 0 &] ||
     !AllTrue[integration["Variables"], #["Metric"] === metric && #["Dimension"] === dim &&
         #["Domain"] === Reals && #["Measure"] === "Lebesgue" &] ||
     !TrueQ[Simplify[q > 0, facts]], Return[None]];
  gram = projection["KernelGram"];
  If[!MatchQ[gram, {{0, _}, {_, 0}}], Return[None]];
  g = gram[[1,2]];
  If[g =!= gram[[2,1]] || !TrueQ[Simplify[g > 0, facts]], Return[None]];
  {vars,dim,q,n,First@DeleteCases[basis,n],metric,g}
];

radialCutVectorComponents[v_,basis_,tag_] := Module[{row=Coefficient[v,#]&/@basis},
  If[!FreeQ[row,Alternatives@@basis] || Expand[v-row.basis]=!=0,Throw[None,tag]];
  row];

(* For A_i+B_i t>0 on t>0, integrate t^(p-1) at the two finite,
   positive ends. The exclusions of zero and infinity are continuations of
   the lower/upper primitive from their respective convergence half planes. *)
RadialBoundaryMoment::usage="RadialBoundaryMoment[p,k,{{a,b},...}] sums the signed finite endpoint values t^p Log[t]^k of the interval defined by t>0 and all a+b t>0. Dividing the zeroth moment by p gives the meromorphic radial integral.";
radialRealQ[value_] := NumericQ[value] && TrueQ[Im[value]==0];
RadialBoundaryMoment[p_,k_Integer?NonNegative,conditions:{{_?radialRealQ,_?radialRealQ}...}] :=
 Module[{lo=0,hi=Infinity,primitive},
  Do[Which[b[[2]]>0,lo=Max[lo,-b[[1]]/b[[2]]],b[[2]]<0,hi=Min[hi,-b[[1]]/b[[2]]],
    b[[1]]<=0,Return[0,Module]],{b,conditions}];
  If[lo>=hi,Return[0]];
  primitive[t_]:=If[k===0,t^p,t^p Log[t]^k];
  If[hi===Infinity,0,primitive[hi]]-If[lo==0,0,primitive[lo]]];
(* The Wolfram derivative may represent a list argument by a tensor of zeros. *)
RadialBoundaryMoment /: Derivative[j_Integer?Positive,0,0|{{0,0}...}][RadialBoundaryMoment] :=
 Function[{p,k,b},RadialBoundaryMoment[p,k+j,b]];

analyticExpressionStructureQ[RadialBoundaryMoment[p_,_Integer?NonNegative,b:{{_,_}...}]] :=
  AllTrue[Prepend[Flatten[b],p],analyticExpressionStructureQ];

ClearAll[threeBodyRadialChart,threeBodyRadialSlice,threeBodyRadialIntegral];

(* Work in the three independent pair invariants before substituting the
   Gram of the two relative velocities. This keeps angular radicals out of
   rational cancellation and of the open-domain propagator sign proof. *)
threeBodyRadialChart[input_Association] := Module[
 {frame=radialCutFrame[input,3],vars,dim,q,n,nb,metric,g,basis,gram,x,h,sides,t,x1,x2,
  domain,standard,classes,dots,rules,props,base,measureDelta,subsets=Subsets[Range[3],{1,3}],
  row,bounds,groups,shellNorm},
 If[frame===None,Return[None]];
 {vars,dim,q,n,nb,metric,g}=frame;
 (* The radial primitive uses dimensional continuation. At fixed dimension
    the two ends of an unrestricted power cannot be discarded this way. *)
 If[NumericQ[dim],Return[None]];
 basis=Join[vars,{n,nb}];x={x1,x2,1-x1-x2};
 sides=Table[Unique["sij"],3];h={{0,sides[[1]],sides[[2]]},{sides[[1]],0,sides[[3]]},{sides[[2]],sides[[3]],0}};
 domain=input["Assumptions"] && x1>0 && x2>0 && x1+x2<1 && t>0 && And@@Thread[sides>0];
 standard=Join[Lookup[input["Constraints"],"Distribution"],DiracDelta[Dot[#,metric,#]]&/@vars,
    HeavisideTheta[Indexed[#,{1}]]&/@vars];
 classes=radialCutClasses[input["Expression"]];If[classes===None,Return[None]];
 gram=Table[Which[i==j,0,i<=3 && j<=3,t h[[i,j]]/2,
     Min[i,j]==4 && Max[i,j]==5,g,Max[i,j]==4,q x[[Min[i,j]]],
     True,With[{k=Min[i,j]},g t (Total[h[[k]]]-x[[k]] Total[sides])/(2q)]],{i,5},{j,5}];
 Catch[
   (* The constraint distributions themselves include a projector and are
      consumed before scalar products of the actual integrand are lowered. *)
   If[AnyTrue[classes,!ContainsAll[First[#],standard]&],Throw[None,threeBodyRadialChart]];
   classes={Complement[First[#],standard],Last[#]}&/@classes;
   dots=Union@Cases[classes,Dot[_,metric,_],Infinity];
   rules=Dispatch[(#->Factor[radialCutVectorComponents[#[[1]],basis,threeBodyRadialChart].gram.
       radialCutVectorComponents[#[[3]],basis,threeBodyRadialChart]])&/@dots];
   classes=classes/.rules;
   If[!FreeQ[classes,_Dot|_Indexed] || !FreeQ[classes,Alternatives@@basis],Throw[None,threeBodyRadialChart]];
   props=Union@Cases[classes,_BoundaryValuePower,Infinity];
   classes=classes/.Dispatch[Map[Function[p,base=Factor[p[[1]]];
     If[!TrueQ[Simplify[If[IntegerQ[p[[2]]],base!=0,base>0],domain]],Throw[None,threeBodyRadialChart]];
     p->base^p[[2]]],props]];
   bounds[arg_,rule_]:=bounds[arg,rule]=Module[{pol=Factor[arg/.rule],c},
     If[pol===0 || !PolynomialQ[pol,t] || Exponent[pol,t]>1,Throw[None,threeBodyRadialChart]];
     c={pol/.t->0,Coefficient[pol,t]};Factor/@c];
   measureDelta[d_]:=measureDelta[d]=Module[{arg=Factor[d],slope,value,tag,parameters,z},
     parameters=Select[Keys[input["Parameters"]],!FreeQ[arg,#]&&TrueQ[Simplify[0<#<=1,input["Assumptions"]]]&];
     If[Length[parameters]!=1,Throw[None,threeBodyRadialChart]];
     z=First[parameters];slope=Coefficient[arg,z];
     If[!FreeQ[slope,Alternatives@@Join[{z,t},sides]] ||
         !TrueQ[Simplify[slope!=0,domain]],Throw[None,threeBodyRadialChart]];
     value=Factor[-(arg/.z->0)/slope];
     If[!FreeQ[value,z]||Together[arg-slope(z-value)]=!=0,Throw[None,threeBodyRadialChart]];
     tag=SelectFirst[subsets,Expand[Total[x[[#]]]-value]===0&,None];
     If[tag===None,Throw[None,threeBodyRadialChart]];
     {z,tag,z->value,Refine[Abs[slope],domain]}];
   row[{factors_,coefficient_}]:=Module[
     {ds=Cases[factors,DiracDelta[_]],th=Cases[factors,HeavisideTheta[_]],measured,p,kernel,power},
     If[Length[ds]!=1 || Length[factors]!=1+Length[th],Throw[None,threeBodyRadialChart]];
     measured=measureDelta[ds[[1,1]]];
     kernel=Factor[(coefficient/.measured[[3]])/measured[[4]]];
     If[kernel===0,Return[Nothing]];
     power=Exponent[Numerator[kernel],t]-Exponent[Denominator[kernel],t];p=Expand[dim-2+power];
     If[!IntegerQ[power]||p===0||!FreeQ[Factor[kernel/t^power],t],Throw[None,threeBodyRadialChart]];
     {measured[[1]],measured[[2]],p,kernel/.t->1,bounds[First[#],measured[[3]]]&/@th}];
   groups=WithCleanup[row/@classes,Clear[row,bounds,measureDelta]];
   shellNorm=Pi^(dim-5/2)/(8q Gamma[(dim-2)/2]Gamma[(dim-3)/2]);
   <|"Fractions"->x,"Sides"->sides,"Rows"->groups,"Dimension"->dim,"Normalization"->shellNorm|>,
   threeBodyRadialChart]
];

(* t=|A|^2+|B|^2, u=|A|^2/t, c=cos(angle(A,B)). The integration
   over t and the external delta are analytic. Keep the longitudinal
   endpoint in D dimensions for subsequent distributional continuation. *)
(* Keep the simplex pushforward as a change of coordinates. Its body is
   a polynomial/rational function of two independent fractions and three
   pair invariants. This also gives outer integration the unsliced measure
   when different fraction supports must act on the same test function. *)
radialSliceCoordinates[tag_List,z_,v_,w_] := Module[{shares={0,0,0},rest=Complement[Range[3],tag]},
 Which[Length[tag]===3,{{v,(1-v)w,(1-v)(1-w)},1-v},
   Length[tag]===2,shares[[tag]]={z v,z(1-v)};shares[[First[rest]]]=1-z;{shares,z},
   True,shares[[First[tag]]]=z;shares[[rest]]={(1-z)v,(1-z)(1-v)};{shares,1-z}]];

RadialSliceDensity::usage="RadialSliceDensity[tag,z,coordinates,D,cells] is the density of a simplex fraction slice. Normal gives its radial primitive in the declared coordinates. The pure function cells takes two fractions and three pair invariants and returns {power,weight,half-lines} rows.";
radialSliceAt[tag_,z_,vs_,dim_,cells_] := Module[
 {shares,jac,u=vs[[-2]],c=Last[vs],h,rows},
 {shares,jac}=radialSliceCoordinates[tag,z,First[vs],vs[[2]]];
 h={shares[[1]]shares[[2]]u,shares[[1]]shares[[3]](1-u),shares[[2]]shares[[3]](1-2Sqrt[u(1-u)]c)};
 rows=cells@@Join[Take[shares,2],h];
 jac (Times@@shares)^(dim-3)(u(1-u))^((dim-4)/2)(1-c^2)^((dim-5)/2)
     Total[(#[[2]]RadialBoundaryMoment[#[[1]],0,#[[3]]]/#[[1]])&/@rows]];
RadialSliceDensity /: Normal[e_RadialSliceDensity] := Apply[radialSliceAt,e];
(* Evaluate at a point without re-entering the numeric downvalue. *)
RadialSliceDensity[tag_List,z_,vs:{__?NumericQ},dim_,cells_Function] :=
  radialSliceAt[tag,z,vs,dim,cells];
analyticExpressionStructureQ[RadialSliceDensity[_List,_,_List,_,_Function]] := True;

threeBodyRadialSlice[rows_,chart_] := Module[{z,tag,dim=chart["Dimension"],v,w,u,c,vs,domains,slots,cells},
 {z,tag}=Take[First[rows],2];vs=If[Length[tag]===3,{v,w,u,c},{v,u,c}];
 domains=Append[ConstantArray[{0,1},Length[vs]-1],{-1,1}];
 slots=Thread[Join[Take[chart["Fractions"],2],chart["Sides"]]->(Slot/@Range[5])];
 cells=Function@@{rows[[All,3;;5]]/.slots};
 chart["Normalization"] If[Length[tag]===3,DiracDelta[1-z],1] ScalarIntegral[vs,domains,
   RadialSliceDensity[tag,z,vs,dim,cells],<||>]];

threeBodyRadialIntegral[chart_Association] := Total[threeBodyRadialSlice[#,chart]&/@GatherBy[chart["Rows"],Take[#,2]&]];
