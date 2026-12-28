(* Scalar-product coordinates of a fully defined vector integral. The input
   is mathematical data from assembly; no physical notation is accepted here. *)
ClearAll[ibpNativeCoordinates,ibpNativeToCoordinates,ibpNativeKernelPositions,ibpNativeProjectWeights,
  ibpNativeConeSign,ibpNativeFixedSignBoundaries,ibpNativeCausalBoundaries,ibpNativeShells,ibpNativeBoundaryDirection,ibpNativeDenominators,ibpNativeFactors,ibpNativeFactorExponents,ibpNativeComponents,ibpNativeOuterSum,
  ibpNativeProjection,ibpNativeProjectionWith,ibpNativeParameterDimensions];

(* On a massless shell the sign of any declared future causal projection
   selects the same energy sheet as the time component. Region expansions
   may express that sheet as theta(v.p); consume every common factor with
   the selected orientation, leaving opposite-sheet factors explicit. *)
ibpNativeShells[expression_,loops_List] := Module[
  {shells,records={},p,g,positive,negative,support,components,directions,energy,normalize,supports,arguments},
  shells=DeleteDuplicates@Cases[expression,
    delta:DiracDelta[b_]/;vectorIntegralContainsQ[b,loops]:>delta,{0,Infinity}];
  (* Component extraction is linear: an expanded p0-q0 and (p-q)0
     specify the same energy sheet. Retain the actual common theta factor
     so that consuming it also works in the original density. *)
  energy[v_] := With[{pieces=vectorIntegralTerms[v]},
    If[pieces===None,Indexed[v,1],Total[(#[[1]] Indexed[#[[2]],1]&)/@pieces]]];
  normalize[x_] := Expand[vectorIntegralNormalize[x/.Indexed[v_,1|{1}]:>energy[v]]];
  supports=Select[DeleteDuplicates@Cases[expression,HeavisideTheta[_],{0,Infinity}],
    ibpNativeFactorExponents[expression,#]==={1,1}&];
  arguments=normalize[First[#]]&/@supports;
  directions=Lookup[$vectorGeometry,"FutureDirections",{}];
  If[directions=!={},directions=DeleteDuplicates[Append[directions,Total[directions]]]];
  Do[
    If[ibpNativeFactorExponents[expression,delta]=!={1,1},Return[None,Module]];
    If[!MatchQ[delta,DiracDelta[Dot[p_,g_,p_]]],
      AppendTo[records,<|"Distribution"->delta,"Base"->delta[[1]],
        "Momentum"->0,"Support"->{}|>];Continue[]];
    {p,g}=(List@@delta[[1]])[[{1,2}]];
    components=normalize/@Join[{Indexed[p,1]},
      (vectorIntegralDot[g,#,p]&/@directions)];
    positive=Pick[supports,MemberQ[components,#]&/@arguments];
    negative=Pick[supports,MemberQ[-components,#]&/@arguments];
    support=If[positive=!={},positive,negative];
    AppendTo[records,<|"Distribution"->delta,"Base"->Dot[p,g,p],
      "Momentum"->Which[positive=!={},p,negative=!={},-p,True,0],"Support"->support|>],{delta,shells}];
  records
];

(* Sign of a scalar product a.b on the support: when a and b are each a
   nonnegative or nonpositive combination of future causal vectors (cut
   momenta with positive energy, declared future directions), a.b has the
   product of their signs; 0 when this is not shown. *)
ibpNativeConeSign[HoldPattern[Dot[a_,_,b_]],future_List,vectors_List,conditions_] := Module[
  {futureMatrix,nullBasis,side,sa},
  If[future==={},Return[0]];
  futureMatrix=Transpose[Coefficient[Expand[#],vectors]&/@future];
  nullBasis=Quiet@Check[NullSpace[futureMatrix],$Failed];
  side[x_] := Module[{rhs,sol,lambda,member},
    If[MemberQ[future,x],Return[1,Module]];
    If[MemberQ[future,-x],Return[-1,Module]];
    rhs=Coefficient[Expand[x],vectors];
    sol=Quiet@Check[LinearSolve[futureMatrix,rhs],$Failed];
    If[sol===$Failed,Return[0,Module]];
    Which[
      TrueQ[Refine[And@@Thread[sol>=0],conditions]],1,
      TrueQ[Refine[And@@Thread[sol<=0],conditions]],-1,
      nullBasis==={},0,
      ListQ[nullBasis],
        lambda=Table[executionSymbol["cone"],Length[nullBasis]];
        With[{expr=sol+lambda.nullBasis},
          member[ineq_] := TrueQ[Refine[Resolve[Exists[lambda,ineq],Reals],conditions]];
          Which[member[And@@Thread[expr>=0]],1,member[And@@Thread[expr<=0]],-1,True,0]],
      True,0]];
  sa=side[a];
  If[sa===0,0,If[a===b,sa^2,sa side[b]]]
];
(* An expanded bilinear form with one common vector can be regrouped
   exactly before testing membership of its two vectors in the causal cone. *)
ibpNativeConeSign[expression_Plus,future_List,vectors_List,conditions_] := Module[
  {dots,markers,polynomial,coefficients,common,metric,pair},
  dots=DeleteDuplicates@Cases[expression,_Dot,{0,Infinity}];
  If[dots==={} || !AllTrue[dots,Length[#]===3&],Return[0]];
  If[Length[DeleteDuplicates[dots[[All,2]]]]=!=1,Return[0]];
  markers=Table[executionSymbol["bilinear"],Length[dots]];
  polynomial=Expand[expression/.Thread[dots->markers]];
  If[!PolynomialQ[polynomial,markers] ||
      AnyTrue[First/@CoefficientRules[polynomial,markers],Total[#]=!=1&],Return[0]];
  common=Intersection@@(((List@@#)[[{1,3}]]&)/@dots);If[common==={},Return[0]];
  coefficients=Coefficient[polynomial,markers];metric=dots[[1,2]];
  pair=First[common];
  ibpNativeConeSign[Dot[pair,metric,Total[MapThread[
    #1 If[#2[[1]]===pair,#2[[3]],#2[[1]]]&, {coefficients,dots}]]],future,vectors,conditions]
];
ibpNativeConeSign[Times[c_?NumericQ,base_],future_List,vectors_List,conditions_] /; c=!=0 :=
  Sign[c] ibpNativeConeSign[base,future,vectors,conditions];
ibpNativeConeSign[_,_,_,_] := 0;

(* A boundary value of fixed sign on the support does not depend on its i0:
   an integer power of a base of either fixed sign, or any power of a
   positive base, is the ordinary power. *)
ibpNativeFixedSignBoundaries[expression_,future_List,vectors_List,conditions_] := Module[{cache=<||>,sign},
  sign[b_] := Lookup[cache,Key[b],cache[b]=ibpNativeConeSign[b,future,vectors,conditions]];
  expression/.BoundaryValuePower[b_,p_,_,_]/;With[{s=sign[b]},s===1 || (s===-1 && IntegerQ[p])]:>b^p
];

(* The same rule on an integral before its vector constraints are charted;
   its cone is that of all its integration momenta. *)
ibpNativeCausalBoundaries[source_Association] := Module[{shells},
  shells=ibpNativeShells[source["Expression"],Lookup[source["Integration"]["Variables"],"Variable",{}]];
  If[shells===None,Return[source]];
  Append[source,"Expression"->ibpNativeFixedSignBoundaries[source["Expression"],
    Join[DeleteCases[Lookup[shells,"Momentum",{}],0],Lookup[source["Geometry"],"FutureDirections",{}]],
    Keys[source["Geometry"]["Vectors"]],source["Assumptions"]]]
];

ibpNativeCoordinates[input_Association,loops_List] := Module[
  {g=First[input["Integration"]["Variables"]]["Metric"],vectors,available,external={},scale,scales,
   loopSymbols,externalSymbols,u,externalRules={},invariants={},scalarRules={},value,
   invariant,forward={},problemBasis,l=Length[loops],e,conditions={},definitions,rows,
   coefficients,quad,linearRules,gram,solve,signedQ,first=None,basis=None},
  vectors=Keys[input["Geometry"]["Vectors"]];
  definitions=Lookup[input["Geometry"],"VectorDefinitions",{}];
  available=Select[Complement[vectors,loops],!FreeQ[input["Expression"],#]&];
  quad=Cases[input["Expression"],Dot[p_,_,p_]/;vectorIntegralContainsQ[p,loops]:>p,{0,Infinity}];
  available=SortBy[available,-Count[quad,#,Infinity]&];
  rows=Coefficient[Expand[#/.definitions],vectors]&/@available;
  e=If[rows==={},0,MatrixRank[rows]];
  (* The side of a boundary value is read from the sign of the denominators
     of these coefficients. The basis is the first independent set, in the
     order above, in which every denominator has a sign under the
     assumptions; an outer coordinate of either sign is then a coefficient,
     never a denominator. Candidate sets are tried in order until one
     qualifies; all rows are solved on a set at once. *)
  solve[set_] := Transpose[LinearSolve[Transpose[rows[[set]]],Transpose[rows]]];
  signedQ[c_] := AllTrue[Flatten[c],
    MemberQ[{-1,1},Refine[Sign[Denominator[Together[#]]],input["Assumptions"]]]&];
  If[e===0,basis={};coefficients=ConstantArray[{},Length[available]],
  Do[If[MatrixRank[rows[[set]]]=!=e,Continue[]];
    coefficients=solve[set];
    If[first===None,first={set,coefficients}];
    If[signedQ[coefficients],basis=set;Break[]],
    {set,Subsets[Range[Length[available]],{e}]}];
  If[basis===None,{basis,coefficients}=first]];
  external=available[[basis]];
  coefficients=AssociationThread[available,coefficients];
  scale=SelectFirst[Keys[input["Parameters"]],input["Parameters"][#]["MassDimension"]===1&&
    TrueQ[Refine[#>0,input["Assumptions"]]]&,1];
  scales=scale^(1-vectorIntegralDimension[#])&/@external;
  loopSymbols=Table[executionSymbol["loop"],l];externalSymbols=Table[executionSymbol["external"],e];
  u=Table[executionSymbol["scalarProduct"],l(l+1)/2+l e];gram=ConstantArray[0,{e,e}];
  Do[
    value=vectorIntegralDot[g,external[[i]]/.definitions,external[[j]]/.definitions];
    conditions=Join[conditions,Cases[vectorIntegralInvariantConditions/@Cases[value,_Dot,{0,Infinity}],Except[True],{1}]];
    value=Together[scales[[i]]scales[[j]]value];
    If[FreeQ[value,_Dot],invariant=value,
      invariant=executionSymbol["invariant"];
      AppendTo[invariants,<|"Value"->invariant,"Expression"->value,
        "MassDimension"->vectorIntegralDimension[value]|>]];
    AppendTo[scalarRules,externalSymbols[[i]]externalSymbols[[j]]->invariant];
    gram[[i,j]]=gram[[j,i]]=invariant/(scales[[i]]scales[[j]]),{i,e},{j,i,e}];
  Do[AppendTo[externalRules,Dot[a,g,b]->Together[coefficients[a].gram.coefficients[b]]],
    {a,available},{b,available}];
  Do[AppendTo[forward,Dot[loops[[i]],g,loops[[j]]]->u[[ibpLoopCoordinateIndex[i,j,l]]]];
     AppendTo[forward,Dot[loops[[j]],g,loops[[i]]]->u[[ibpLoopCoordinateIndex[i,j,l]]]],{i,l},{j,i,l}];
  Do[value=Together[coefficients[v].Table[u[[ibpExternalCoordinateIndex[i,j,l,e]]]/scales[[j]],{j,e}]];
    AppendTo[forward,Dot[loops[[i]],g,v]->value];AppendTo[forward,Dot[v,g,loops[[i]]]->value],{i,l},{v,available}];
  problemBasis=Join[(Times@@loopSymbols[[#]]&/@ibpLoopPairs[l]),Flatten[Outer[Times,loopSymbols,externalSymbols]]];
  linearRules=Map[#->Together[coefficients[#].(externalSymbols/scales)]&,available];
  <|"Metric"->g,"LoopSymbols"->loopSymbols,"ExternalMomenta"->externalSymbols,"UVariables"->u,
    "CoordinateRules"->Join[forward,externalRules],"ProblemBasis"->problemBasis,"ScalarRules"->scalarRules,
    "VectorRules"->Join[Thread[loops->loopSymbols],linearRules],"Assumptions"->input["Assumptions"],
    "ExternalRecords"->MapThread[<|"Primitive"->#1,"Scale"->#2,"BackendMomentum"->#3|>&,
      {external,scales,externalSymbols}],"Invariants"->invariants,
    "BranchConditions"->DeleteDuplicates[conditions/.externalRules]|>
];
ibpNativeToCoordinates[expression_,coordinates_Association] :=
  Expand[vectorIntegralNormalize[expression]/.coordinates["CoordinateRules"]];

(* Proportional boundary polynomials share a pole hypersurface. Its side
   changes with the real sign of the normalization; width magnitudes remain
   attached to the scalar boundary values when opposite sides coincide. *)
ibpNativeBoundaryDirection[pole:(_BoundaryValuePower|Power[_,_Integer?Negative]),coordinates_Association] := Module[{polynomial,pivot,side},
  polynomial=ibpNativeToCoordinates[pole[[1]],coordinates];
  pivot=Last@First@CoefficientRules[polynomial,coordinates["UVariables"]];
  side=If[Head[pole]===Power,0,pole[[3]]];
  <|"Pole"->pole,"Polynomial"->Cancel[polynomial/pivot],
    "Orientation"->Refine[side Sign[pivot],coordinates["Assumptions"]]|>
];

(* Introduce only independent real polynomial projections. A dependent
   projection is expressed in existing coordinates using its exact affine
   relation on the quadratic delta constraints. The scalar products of
   non-integer powers are projected first. The argument of a kernel (Abs,
   HeavisideTheta, Hypergeometric0F1, Hypergeometric2F1, CelestialFourierKernel) is projected as a whole: its scalar products are
   projected only as far as needed to make the numerator of the argument
   affine in the scalar-product coordinates, the scalar product occurring in
   the most nonlinear monomials first.

   Regulated powers. With a first declared ordered limit that is a Laurent
   expansion of a parameter p at p0, a power whose exponent vanishes at p0 is
   regulated: its scalar products are not projected, except that the
   symbolic bases of one integral are kept independent on its support, so a
   base affine in the projections and the symbolic bases before it is
   projected: for d' = c0 - d with one earlier base d, both positive on the
   support, as the fraction t = d'/c0 of (0, 1) with delta(c0 t - d') and
   the Jacobian c0; otherwise as the scalar product itself. One expressed by
   the projections is replaced by them; otherwise each positive scalar
   product d of its base enters as d^s through a marker, resolved per family
   by ibpFamilySymbolicLines. *)
ibpNativeKernelPositions[kernel_Hypergeometric0F1] := {{2}};
ibpNativeKernelPositions[kernel_Hypergeometric2F1] := {{4}};
ibpNativeKernelPositions[kernel:(CelestialFourierKernel|CelestialFourierRemainder)[_,_,_,_,singles_,pairs_]] :=
  Join[{5,#}&/@Range[Length[singles]],{6,#}&/@Range[Length[pairs]]];
ibpNativeKernelPositions[_] := {{1}};

ibpNativeProjectWeights[input_Association,loops_List,coordinates_Association,shells_List,regulator_] := Module[
  {body=input["Expression"],weights,regulated,kernels,candidates,regulatedCandidates,poles,groups,
   rows={},constants={},targets={},rank=0,row,constant,polynomial,coefficients,rules={},kernelRules={},
   cuts={},variables={},dimensions={},u=coordinates["UVariables"],polesToLift,symbolic={},markers=<||>,
   symbolicRows={},symbolicCandidates={},symbolicConstants={},jacobian=1,spanRank,projectDependent,
   future,rewrite,project,affinize,seed,shellCuts={},shellBase,shellMomentum,bases,
   poleRecords,liftPoles,
   argument,numerator,denominator,dots,ts,kernelArgument},
  spanRank[m_List] := If[m==={},0,MatrixRank[m]];
  future=Join[DeleteCases[Lookup[shells,"Momentum",{}],0],Lookup[input["Geometry"],"FutureDirections",{}]];
  (* The value of a projected candidate: an expression in earlier
     projections, or a new parameter; None when it is not affine. *)
  project[candidate_] := Module[{parameter,polynomial,row,constant,coefficients},
    If[KeyExistsQ[Association[rules],candidate],Return[Association[rules][candidate],Module]];
    polynomial=ibpNativeToCoordinates[candidate,coordinates];
    If[vectorIntegralContainsQ[polynomial,loops]||!PolynomialQ[polynomial,u]||
      AnyTrue[First/@CoefficientRules[polynomial,u],Total[#]>1&],Return[None,Module]];
    row=Coefficient[polynomial,u];constant=polynomial/.Thread[u->0];
    If[MatrixRank[Append[rows,row]]===rank,
      coefficients=LinearSolve[Transpose[rows],row];
      AppendTo[rules,candidate->Together[constant+coefficients.(targets-constants)]],
      parameter=executionSymbol["projection"];AppendTo[rules,candidate->parameter];
      AppendTo[dimensions,Block[{$vectorParameters=Join[$vectorParameters,
        AssociationThread[variables,<|"MassDimension"->#|>&/@dimensions]]},vectorIntegralDimension[candidate]]];
      AppendTo[variables,parameter];
      AppendTo[cuts,<|"Base"->parameter-candidate,"CutMomentum"->0|>];
      AppendTo[rows,row];AppendTo[constants,constant];AppendTo[targets,parameter];rank++];
    Last[Last[rules]]];
  (* Polynomial denominators produced by projections need not be affine in
     scalar products. Insert delta(t-d) for scalar products in nonlinear
     monomials until the remaining polynomial is affine. This is an exact
     outer integration, with unit Jacobian in t. *)
  affinize[candidate_] := Module[{value,polynomial,
      numerator,denominator,dots,ts,nonlinear,choice},
    polynomial=ibpNativeToCoordinates[candidate,coordinates];
    (* An already affine base keeps its vector-product representation:
       the same base may occur inside a prescribed or regulated factor. *)
    If[PolynomialQ[polynomial,u] && AllTrue[First/@CoefficientRules[polynomial,u],Total[#]<=1&],
      Return[candidate,Module]];
    value=vectorIntegralNormalize[candidate];
    While[True,
      value=Together[value//.rules];
      {numerator,denominator}=Through[{Numerator,Denominator}[value]];
      If[vectorIntegralContainsQ[denominator,loops],
        dots=DeleteDuplicates@Cases[denominator,d_Dot/;vectorIntegralContainsQ[d,loops]:>d,{0,Infinity}];
        If[dots==={},Return[None,Module]];
        Do[If[project[d]===None,Return[None,Module]],{d,dots}];Continue[]];
      dots=DeleteDuplicates@Cases[numerator,d_Dot/;vectorIntegralContainsQ[d,loops]:>d,{0,Infinity}];
      If[dots==={},Return[value,Module]];
      ts=Table[executionSymbol["dot"],Length[dots]];
      If[!PolynomialQ[numerator/.Thread[dots->ts],ts],Return[None,Module]];
      nonlinear=Select[CoefficientRules[Expand[numerator/.Thread[dots->ts]],ts],Total[First[#]]>1&];
      If[nonlinear==={},Return[value,Module]];
      choice=First@MaximalBy[Range[Length[dots]],Count[First/@nonlinear,e_/;e[[#]]>0]&];
      If[project[dots[[choice]]]===None,Return[None,Module]]]];
  seed[base_] := Module[{polynomial=ibpNativeToCoordinates[base,coordinates],row},
    If[!PolynomialQ[polynomial,u]||AnyTrue[First/@CoefficientRules[polynomial,u],Total[#]>1&],Return[Null,Module]];
    row=Coefficient[polynomial,u];If[MatrixRank[Append[rows,row]]>rank,
      AppendTo[rows,row];AppendTo[constants,polynomial/.Thread[u->0]];AppendTo[targets,0];rank++]];
  Scan[seed,Lookup[shells,"Base",{}]];
  body=body/.Join[(#["Distribution"]->1&/@shells),
    Thread[Flatten[Lookup[shells,"Support",{}]]->1]];
  Do[
    shellMomentum=shell["Momentum"];
    (* A cut energy momentum must remain a linear vector combination. Its
       scalar coefficients can contain projected scalar products. *)
    dots=DeleteDuplicates@Cases[shellMomentum,d_Dot/;vectorIntegralContainsQ[d,loops]:>d,{0,Infinity}];
    Do[If[project[d]===None,Return[None,Module]],{d,dots}];
    polynomial=ibpNativeToCoordinates[shell["Base"],coordinates];
    If[PolynomialQ[polynomial,u]&&
      AllTrue[First/@CoefficientRules[polynomial,u],Total[#]<=1&],shellBase=shell["Base"],
      (* New coefficients of this cut are integration coordinates. Do not
         use the resulting affine row to eliminate weights: dividing by
         one of those coefficients can discard its zero-support branch. *)
      shellBase=affinize[shell["Base"]];If[shellBase===None,Return[None,Module]]];
    AppendTo[shellCuts,<|"Base"->shellBase,"CutMomentum"->(shellMomentum//.rules)|>],{shell,shells}];
  poleRecords[] := Module[{rational=body/.{
      Power[_,p_]/;!IntegerQ[p]:>1,(_Abs|_HeavisideTheta|_Hypergeometric0F1|_Hypergeometric2F1|_CelestialFourierKernel|_CelestialFourierRemainder):>1}},
    DeleteDuplicates@Join[
      Cases[rational,p_BoundaryValuePower/;vectorIntegralContainsQ[p,loops]:>p,{0,Infinity}],
      Cases[rational,p:Power[b_,n_Integer?Negative]/;vectorIntegralContainsQ[b,loops]:>p,{0,Infinity}]]];
  bases=DeleteDuplicates[First/@poleRecords[]];
  Do[With[{value=affinize[base]},If[value===None,Return[None,Module]];
    body=body/.base->value],{base,bases}];
  (* A homogeneous dependence among pole polynomials has no affine
     partial-fraction identity. Keep one of its poles as an outer boundary
     value and replace it in the loop integral by delta(t-base). *)
  liftPoles[] := Module[{poles,bases,groups,polesToLift,polynomials,choice,value,homogeneousSubset,required},While[True,
    poles=poleRecords[];bases=DeleteDuplicates[First/@poles];If[bases==={},Break[]];
    (* Clearing a denominator of unknown sign would change the i0 side.
       Project that complete base instead, keeping its prescription as an
       outer boundary value and the absolute Jacobian on the scalar cut. *)
    polesToLift=SelectFirst[poles,Head[#]===BoundaryValuePower &&
      !MemberQ[{-1,1},Refine[Sign[Denominator[Together[
        ibpNativeToCoordinates[#[[1]],coordinates]]]],coordinates["Assumptions"]]]&,None];
    If[polesToLift=!=None,
      With[{base=polesToLift[[1]]},value=project[base];If[value===None,Return[None,Module]];
        body=(body/.base->value)//.rules];Continue[]];
    (* Substituting projections can make formerly different poles coincide,
       including an ordinary inverse and a prescribed boundary value. Keep
       those scalar factors together outside the loop family. *)
    groups=GatherBy[ibpNativeBoundaryDirection[#,coordinates]&/@poles,#["Polynomial"]&];
    polesToLift=SelectFirst[groups,Length[DeleteDuplicates[Lookup[#,"Orientation"]]]>1&,None];
    If[polesToLift=!=None,
      With[{base=First[polesToLift]["Pole"][[1]]},value=project[base];
        If[value===None,Return[None,Module]];body=(body/.base->value)//.rules];Continue[]];
    (* Proportional poles with the same side are one polynomial direction.
       Their powers and normalization factors are combined by the family
       producer. Counting their different written bases as distinct rows
       would turn an identity between two copies into a new scalar cut. *)
    bases=First/@Lookup[First/@groups,"Pole"];
    polynomials=ibpNativeToCoordinates[#,coordinates]&/@Join[bases,Lookup[Join[shellCuts,cuts],"Base",{}]];
    (* Follow affine partial fractions first. A homogeneous relation among
       a larger set can coexist with usable inhomogeneous relations. Only
       a terminal dependent subset needs an extra scalar projection. A cut
       removed by partial fractions vanishes, so only ordinary-pole
       branches can leave such an obstruction. *)
    Clear[homogeneousSubset];
    homogeneousSubset[active_List] := homogeneousSubset[active] = Module[
      {dependency,partial,positions,relation,found,ordinary=Select[active,#<=Length[bases]&]},
      If[ordinary==={},Return[None,Module]];
      dependency=polynomialAffineDependencyData[polynomials[[active]],u];
      If[dependency["Rank"]===Length[active],Return[None,Module]];
      partial=ibpFamilyPartialFractionRelation[dependency];
      If[partial===None,
        positions=Select[Range[Length[active]],active[[#]]<=Length[bases]&];
        relation=SelectFirst[dependency["NullSpaceBasis"],
          AnyTrue[#[[positions]],!ibpFamilyExactZeroQ[#]&]&,None];
        Return[If[relation===None,None,active[[Select[positions,
          !ibpFamilyExactZeroQ[relation[[#]]]&]]]],Module]];
      positions=Select[Range[Length[active]],active[[#]]<=Length[bases] &&
        !ibpFamilyExactZeroQ[partial["Coefficients"][[#]]]&];
      Do[found=homogeneousSubset[Delete[active,k]];
        If[found=!=None,Return[found,Module]],{k,positions}];None];
    required=homogeneousSubset[Range[Length[polynomials]]];
    If[required===None,Break[]];choice=First[required];
    value=project[bases[[choice]]];If[value===None,Return[None,Module]];
    body=body/.bases[[choice]]->value]];
  (* A regulated base d' affine in the projections and the earlier
     symbolic bases: with exactly one earlier base d, d' = c0 - d, and both
     positive on the support, the fraction t = d'/c0 is the new variable
     (delta(c0 t - d') and the Jacobian c0); otherwise d' is projected. *)
  projectDependent[candidate_,row_,constant_] := Module[{solution,a,b,k,c0,parameter},
    solution=LinearSolve[Transpose[Join[rows,symbolicRows]],row];
    a=solution[[;;Length[rows]]];b=solution[[Length[rows]+1;;]];
    k=Flatten@Position[b,x_/;x=!=0,{1},Heads->False];
    If[Length[k]===1 && b[[First[k]]]===-1 &&
        ibpNativeConeSign[candidate,future,Keys[input["Geometry"]["Vectors"]],input["Assumptions"]]===1 &&
        ibpNativeConeSign[symbolicCandidates[[First[k]]],future,Keys[input["Geometry"]["Vectors"]],input["Assumptions"]]===1,
      c0=Together[constant+symbolicConstants[[First[k]]]+a.(targets-constants)];
      parameter=executionSymbol["fraction"];
      AppendTo[rules,candidate->c0 parameter];AppendTo[dimensions,0];AppendTo[variables,parameter];
      AppendTo[cuts,<|"Base"->c0 parameter-candidate,"CutMomentum"->0|>];
      AppendTo[rows,row];AppendTo[constants,constant];AppendTo[targets,c0 parameter];rank++;
      jacobian*=c0;c0 parameter,
      project[candidate]]];
  weights=Cases[body,
    w:Power[_,p_]/;!IntegerQ[p]&&vectorIntegralContainsQ[w,loops]:>w,{0,Infinity}];
  regulated=If[regulator===None,{},Select[weights,
    !FreeQ[#[[2]],regulator["Parameter"]] && Together[#[[2]]/.regulator["Parameter"]->regulator["Point"]]===0&]];
  weights=Select[weights,!MemberQ[regulated,#]&];
  kernels=DeleteDuplicates@Cases[body,w:(Abs|HeavisideTheta|Hypergeometric0F1|Hypergeometric2F1|CelestialFourierKernel|CelestialFourierRemainder)[__]/;vectorIntegralContainsQ[w,loops]:>w,{0,Infinity}];
  candidates=DeleteDuplicates@Cases[weights,d_Dot/;vectorIntegralContainsQ[d,loops]:>d,{0,Infinity}];
  poles=DeleteDuplicates@Cases[body,p_BoundaryValuePower/;vectorIntegralContainsQ[p,loops]:>p,{0,Infinity}];
  groups=GatherBy[ibpNativeBoundaryDirection[#,coordinates]&/@poles,#["Polynomial"]&];
  polesToLift=Select[groups,Length[DeleteDuplicates[Lookup[#,"Orientation"]]]>1&];
  candidates=DeleteDuplicates@Join[candidates,First/@Lookup[Flatten[polesToLift,1],"Pole",{}]];
  (* A cut state of fixed total momentum P: the products of P and of two cut
     momenta p_a, p_b are outer coordinates, so no loop is left on a cut of
     three particles. The pair needs the fewest coordinates beyond the
     weights, then leaves the fewest poles that depend on the rest. The
     product p_a.p_b is the first coordinate: it reaches 0 on the support,
     where the corner of the master functions lies. *)
  candidates=Module[{cutMomenta=DeleteCases[Lookup[shells,"Momentum",{}],0],total,metrics,rowOf,products,weightRows,
      poleRows,score,pairs},
    total=vectorIntegralNormalize[Total[cutMomenta]];
    metrics=DeleteDuplicates@Cases[Lookup[shells,"Base",{}],Dot[_,g_,_]:>g,{0,Infinity}];
    rowOf[e_] := With[{polynomial=ibpNativeToCoordinates[e,coordinates]},
      If[PolynomialQ[polynomial,u] && AllTrue[First/@CoefficientRules[polynomial,u],Total[#]<=1&],Coefficient[polynomial,u],None]];
    weightRows=rowOf/@candidates;
    If[candidates==={} || Length[cutMomenta]<3 || Length[metrics]=!=1 || total===0 || vectorIntegralContainsQ[total,loops] ||
        MemberQ[weightRows,None],candidates,
      weightRows=Join[rows,weightRows];
      products[{a_,b_}] := vectorIntegralNormalize[Dot[#[[1]],First[metrics],#[[2]]]]&/@{{a,b},{total,a},{total,b}};
      poleRows=DeleteCases[rowOf[First[#]]&/@poleRecords[],None];
      score[pair_] := With[{held=Join[weightRows,rowOf/@products[pair]]},
        {MatrixRank[held],Count[poleRows,r_/;MatrixRank[Append[held,r]]>MatrixRank[held]]}];
      pairs=Select[Subsets[cutMomenta,{2}],FreeQ[rowOf/@products[#],None]&];
      If[pairs==={},candidates,With[{chosen=products[First[MinimalBy[pairs,score,1]]]},
        DeleteDuplicates[Join[Take[chosen,1],candidates,Rest[chosen]]]]]]];
  Do[If[project[candidate]===None,Return[None,Module]],{candidate,candidates}];
  kernelArgument[expression_] := Module[{value},
    argument=affinize[expression];
    If[argument===None,Return[None,Module]];
    {numerator,denominator}=Through[{Numerator,Denominator}[Together[argument]]];
    If[vectorIntegralContainsQ[numerator,loops],
      dots=DeleteDuplicates@Cases[numerator,d_Dot/;vectorIntegralContainsQ[d,loops]:>d,{0,Infinity}];
      If[dots==={},Return[None,Module]];
      ts=Table[executionSymbol["dot"],Length[dots]];
      (* The common factor free of the integration momenta stays outside. *)
      With[{content=PolynomialGCD@@Last/@CoefficientRules[Expand[numerator/.Thread[dots->ts]],ts]},
        value=project[Expand[numerator/content]];If[value===None,Return[None,Module]];
        argument=content value/denominator]];
    argument];
  Do[With[{positions=ibpNativeKernelPositions[kernel]},
    With[{values=kernelArgument/@Extract[kernel,positions]},
      If[MemberQ[values,None],Return[None,Module]];
      AppendTo[kernelRules,kernel->ReplacePart[kernel,Thread[positions->values]]]]],{kernel,kernels}];
  (* Regulator bases are whole rational factors, including expanded scalar
     products such as n.p-n.q. Factorization can reverse a factor's sign;
     orient it positively only when the causal cone proves that sign. *)
  regulatedCandidates=Complement[DeleteDuplicates@Flatten[Map[
    Function[weight,With[{base=Together[weight[[1]]]},Select[
      Join[First/@FactorList[Numerator[base]],First/@FactorList[Denominator[base]]],
      vectorIntegralContainsQ[#,loops]&]]],regulated]],Keys[Association[rules]]];
  regulatedCandidates=If[ibpNativeConeSign[#,future,Keys[input["Geometry"]["Vectors"]],input["Assumptions"]]===-1,-#,#]&/@regulatedCandidates;
  (* Of two complementary bases d + d' = c0 the first stays symbolic and the
     second becomes the fraction. Order them in the vectors as declared, so
     that the choice does not depend on what the chart has eliminated. *)
  regulatedCandidates=With[{declared=Last[#]->First[#]&/@Lookup[input["Geometry"],"VectorDefinitions",{}]},
    SortBy[regulatedCandidates,#/.declared&]];
  Do[
    polynomial=ibpNativeToCoordinates[candidate,coordinates];
    If[!PolynomialQ[polynomial,u]||AnyTrue[First/@CoefficientRules[polynomial,u],Total[#]>1&],Return[None,Module]];
    row=Coefficient[polynomial,u];constant=polynomial/.Thread[u->0];
    Which[
      MatrixRank[Append[rows,row]]===rank,Null,
      spanRank[Join[rows,symbolicRows,{row}]]===spanRank[Join[rows,symbolicRows]],
        If[projectDependent[candidate,row,constant]===None,Return[None,Module]],
      True,AppendTo[symbolicRows,row];AppendTo[symbolicCandidates,candidate];AppendTo[symbolicConstants,constant]],
    {candidate,regulatedCandidates}];
  Do[
    If[KeyExistsQ[Association[rules],candidate],Continue[]];
    polynomial=ibpNativeToCoordinates[candidate,coordinates];
    row=Coefficient[polynomial,u];constant=polynomial/.Thread[u->0];
    If[MatrixRank[Append[rows,row]]===rank,
      coefficients=LinearSolve[Transpose[rows],row];
      AppendTo[rules,candidate->Together[constant+coefficients.(targets-constants)]],
      AppendTo[symbolic,candidate]],{candidate,regulatedCandidates}];
  (* Flat Plus/Times rules can replace a sub-sum without descending into
     the rest of that node. Continue until every projected product has
     been substituted, including within analytic regulator powers. *)
  body=jacobian*((body/.kernelRules)//.rules);
  If[liftPoles[]===None,Return[None,Module]];
  body=body//.rules;
  (* b^s = rest^s prod d_i^(m_i s) for the positive symbolic products d_i of
     b and a positive rest. *)
  rewrite[w:Power[b_,s_]] := Module[{ds=Select[symbolic,!FreeQ[b,#]&],ts,b1,m,rest},
    If[ds==={},Return[w,Module]];
    If[!AllTrue[ds,ibpNativeConeSign[#,future,Keys[input["Geometry"]["Vectors"]],input["Assumptions"]]===1&],Throw[None,ibpNativeProjectWeights]];
    ts=Table[executionSymbol["base"],Length[ds]];
    b1=Together[b/.Thread[ds->ts]];
    m=(Exponent[Numerator[b1],#]-Exponent[Denominator[b1],#])&/@ts;
    rest=Together[b1/Times@@(ts^m)];
    If[!FreeQ[rest,Alternatives@@ts] || vectorIntegralContainsQ[rest,loops] ||
      !TrueQ[Simplify[rest>0,input["Assumptions"]]],Throw[None,ibpNativeProjectWeights]];
    rest^s Times@@MapThread[Function[{d,k},If[k===0,1,Module[{key={d,Expand[k s]}},
      If[!KeyExistsQ[markers,key],markers[key]=executionSymbol["regulator"]];markers[key]]]],{ds,m}]];
  body=Catch[body/.w:Power[b_,s_]/;!IntegerQ[s] && !FreeQ[b,Alternatives@@symbolic]:>rewrite[w],ibpNativeProjectWeights];
  If[body===None,Return[None]];
  <|"Expression"->body,"Symbolic"->KeyValueMap[<|"Base"->#1[[1]],"Exponent"->#1[[2]],"Marker"->#2|>&,markers],"Cuts"->Join[shellCuts,cuts],
    "Binding"->If[variables==={},None,<|"Variables"->variables,"Domains"->ConstantArray[{-Infinity,Infinity},Length[variables]],
      "Properties"-><|"ConvergenceConditions"->{}|>|>],
    "ParameterDimensions"->AssociationThread[variables,dimensions],"Assumptions"->(Element[#,Reals]&/@variables)|>
];
(* The least and greatest exponent of the factor f over the terms of e
   under finite linearity at Plus/Times nodes, without distributing them: a
   sum takes the extremes of its summands, a product adds those of its
   factors, any other expression is one factor (analytic powers and
   functions remain intact). f is a factor of every term, also in a product
   containing a parenthesized sum, exactly when both are 1. *)
ibpNativeFactorExponents[e_,f_] := Which[
  e===f,{1,1},
  Head[e]===Power && e[[1]]===f,If[NumericQ[e[[2]]],{e[[2]],e[[2]]},{-Infinity,Infinity}],
  Head[e]===Plus,With[{r=ibpNativeFactorExponents[#,f]&/@List@@e},{Min[r[[All,1]]],Max[r[[All,2]]]}],
  Head[e]===Times,Total[ibpNativeFactorExponents[#,f]&/@List@@e],
  True,{0,0}];
ibpNativeFactors[e_Times] := List@@e;
ibpNativeFactors[e_] := {e};
(* A marker stands for a symbolic power of a loop-dependent base; its value
   depends on the subfamily, so it stays with the loop integrand. *)
ibpNativeComponents[expression_,loops_List,markers_List] := Module[{pattern,split,pairs},
  pattern=Alternatives@@Join[loops,markers];
  (* Outer scalar sums stay factored. Split each node directly into
     {ExternalFactor, LoopIntegrand} pairs without multiplying external
     factors into loop terms and splitting them back apart. *)
  split[e_] := If[FreeQ[e,pattern],{{e,1}},Switch[Head[e],
    Plus,Join@@(split/@(List@@e)),
    Times,Module[{factors=List@@e,ext=1,dep={},sub},
      Scan[If[FreeQ[#,pattern],ext*=#,AppendTo[dep,#]]&,factors];
      If[Length[dep]===1,
        {#[[1]] ext,#[[2]]}&/@split[First[dep]],
        sub=split/@dep;
        {ext Times@@#[[All,1]],Times@@#[[All,2]]}&/@Tuples[sub]]],
    _,{{1,e}}]];
  pairs=split[expression];
  Map[<|"ExternalFactor"->ibpNativeOuterSum[#[[All,1]]],
    "LoopIntegrand"->#[[1,2]]|>&,GatherBy[pairs,Last]]
];
(* The outer factors of one loop integrand share most of their factors,
   differing mainly in rational coefficients. The common factors multiply
   one sum of the remaining ones; nothing is expanded. *)
ibpNativeOuterSum[factors_List] := Module[{lists=ibpNativeFactors/@factors,common},
  common=Intersection@@lists;
  (Times@@common) Total[Times@@Complement[#,common]&/@lists]];

ibpNativeDenominators[components_List,cuts_List,symbolic_List,loops_List,coordinates_Association] := Module[
  {expressions=Lookup[components,"LoopIntegrand"],poles,powers,records={},rules={},u,z,
   add,cutCoordinates,formalScalars,entry,cutFactor,symbolicRecords},
  u=coordinates["UVariables"];
  add[b_,sign_,cut_,momentum_] := Module[{poly=Together[ibpNativeToCoordinates[b,coordinates]],
      clearing,normalization,position,record,orientation},
    clearing=Denominator[poly];normalization=1/clearing;poly=Expand[Numerator[poly]];
    If[vectorIntegralContainsQ[clearing,loops]||!FreeQ[clearing,Alternatives@@u]||!PolynomialQ[poly,u],Return[None]];
    orientation=If[sign===0,0,Refine[Sign[clearing],coordinates["Assumptions"]] sign];
    If[!MemberQ[{-1,0,1},orientation],Return[None]];
    position=SelectFirst[Range[Length[records]],records[[#,"UPolynomial"]]===poly&&
      records[[#,"Prescription"]]===orientation&&records[[#,"CutQ"]]===cut&,None];
    If[position=!=None,Return[{position,normalization}]];
    record=<|"UPolynomial"->poly,"ProblemPolynomial"->Expand[poly/.Thread[u->coordinates["ProblemBasis"]]],
      "Prescription"->orientation,"CutQ"->cut,
      "CutMomentum"->Expand[momentum/.coordinates["VectorRules"]]|>;
    AppendTo[records,record];{Length[records],normalization}];
  poles=DeleteDuplicates@Cases[expressions,p_BoundaryValuePower/;vectorIntegralContainsQ[p,loops]:>p,{0,Infinity}];
  powers=DeleteDuplicates@Cases[expressions,p:Power[b_,n_Integer?Negative]/;
    vectorIntegralContainsQ[b,loops]:>p,{0,Infinity}];
  Do[If[!IntegerQ[pole[[2]]]||!TrueQ[Refine[pole[[4]]>0,coordinates["Assumptions"]]],Return[None,Module]];
    entry=add[pole[[1]],pole[[3]],False,0];If[entry===None,Return[None,Module]];
    AppendTo[rules,pole->{entry[[1]],pole[[2]],entry[[2]]^pole[[2]]}],{pole,poles}];
  Do[entry=add[power[[1]],0,False,0];If[entry===None,Return[None,Module]];
    AppendTo[rules,power->{entry[[1]],power[[2]],entry[[2]]^power[[2]]}],{power,powers}];
  cutCoordinates=(add[#["Base"],0,True,#["CutMomentum"]]&/@cuts);
  If[MemberQ[cutCoordinates,None],Return[None]];
  (* A symbolic base d = normalization P of its record polynomial P. *)
  symbolicRecords=Map[Function[r,With[{e=add[r["Base"],0,False,0]},If[e===None,None,
    <|"Marker"->r["Marker"],"Record"->e[[1]],"Exponent"->r["Exponent"],"Normalization"->e[[2]]|>]]],symbolic];
  If[MemberQ[symbolicRecords,None],Return[None]];
  z=Table[executionSymbol["denominator"],Length[records]];
  rules=(First[#]->Last[#][[3]] z[[Last[#][[1]]]]^Last[#][[2]]&/@rules);
  cutFactor=Times@@(1/(Abs[#[[2]]] z[[#[[1]]]])&/@cutCoordinates);
  (* Components share few distinct loop integrands; each becomes a formal
     scalar once. *)
  formalScalars=With[{factor=Refine[cutFactor,coordinates["Assumptions"]]},
    AssociationMap[factor ibpNativeToCoordinates[#/.rules,coordinates]&,DeleteDuplicates[expressions]]];
  If[vectorIntegralContainsQ[Values[formalScalars],loops]||
    AnyTrue[Values[formalScalars],With[{rational=Together[#]},
      !PolynomialQ[Numerator[rational],Join[u,z]]||!PolynomialQ[Denominator[rational],Join[u,z]]]&],Return[None]];
  formalScalars=formalScalars[#]&/@expressions;
  <|"Records"->records,"FormalScalars"->formalScalars,"DenominatorVariables"->z,"SymbolicRecords"->symbolicRecords|>
];
ibpNativeParameterDimensions[parameters_List,input_Association] := Association@Map[
  #->input["Parameters"][#]["MassDimension"]&,parameters];

(* The regulated projection is tried first when the first declared ordered
   limit is a Laurent expansion; a family it cannot form is projected with
   every weight. *)
ibpNativeProjection[source_Association,limits_List:{}] := Module[{step,regulator=None,result=None},
  If[limits=!={} && limits[[1,"Operation"]]==="Laurent",
    step=limits[[1]];
    regulator=<|"Parameter"->step["Parameter"],
      "Point"->(Lookup[step,"Relation",step["Parameter"]]/.Lookup[step,"Coordinate",step["Parameter"]]->step["Point"])|>];
  If[regulator=!=None,result=ibpNativeProjectionWith[source,regulator]];
  If[result===None,ibpNativeProjectionWith[source,None],result]
];

ibpNativeProjectionWith[source_Association,regulator_] := vectorIntegralScope[source,Module[
  {sourceID=Lookup[Lookup[source,"IntegralBinding",<||>],"ID","MathematicalIntegral"],input,chart,
   momenta,held,heldConstraints,loops,coordinates,shells,lifted,factorComponents,denominators,
   loopSymbols,externalRecords,uVariables,scalarRules,externalData,invariants,
   componentExternalFactors,componentMarkers,parameterBindings,extraParameterDimensions,
   extraAssumptions,projectionInput,denominatorRecords,decompositionData,
   rawSubfamilies,subfamilies,componentIntegralRows,componentIntegralGroups,componentIntegralIndex,
   componentCombinations,components,dimension,externalMomenta,
   excludedSymbols,familyPolynomials,parameters,parameterDimensions,dimensionSymbols,kinematicParameters,
   kinematicDimensions,branchConditions,problems,cutMomenta,futureDirections,blockFactorization,projection,plane,planeRules={},sourceInput},
  (* The chart can replace a vector of a prescribed pole by scalar
     coordinates. Decide the causal sign while the base is a vector product:
     a fixed sign on the whole support persists under its constraints. *)
  chart=vectorIntegralConstraintChart[ibpNativeCausalBoundaries[source]];input=chart["Input"];
  If[input["Expression"]===0,Return[None]];
  $vectorParameters=input["Parameters"];
  momenta=Lookup[input["Integration"]["Variables"],"Variable",{}];If[momenta==={},Return[None]];
  (* Linear deltas involving loop momenta become cut denominators. Those
     involving only chart coordinates remain in the scalar density and
     its binding; neither leaves an unresolved vector constraint. *)
  heldConstraints=Select[input["Constraints"],#["Projection"]["Kind"]=!="LinearFunctional"&];
  held=Select[momenta,!FreeQ[Lookup[heldConstraints,"Distribution",{}],#]&];
  loops=Complement[momenta,held];If[loops==={},Return[None]];
  (* A transverse plane wave is replaced by its rotational average, so its
     vector is not a family momentum. Its invariant is a parameter of the
     projection only; outer factors carry its definition. *)
  sourceInput=input;
  plane=transversePlaneWave[input,loops];
  If[AssociationQ[plane],input=plane["Input"];$vectorParameters=input["Parameters"];
    planeRules=(#["Value"]->#["Expression"]&)/@plane["Invariants"]];
  projectionInput=input;
  coordinates=ibpNativeCoordinates[input,loops];
  {loopSymbols,externalRecords,uVariables,scalarRules,invariants}=Lookup[coordinates,
    {"LoopSymbols","ExternalRecords","UVariables","ScalarRules","Invariants"}];
  externalData=KeyTake[coordinates,"BranchConditions"];
  shells=ibpNativeShells[input["Expression"],loops];If[shells===None,Return[None]];
  cutMomenta=DeleteCases[Lookup[shells,"Momentum",{}],0];
  input=Append[input,"Expression"->ibpNativeFixedSignBoundaries[input["Expression"],
    Join[cutMomenta,Lookup[input["Geometry"],"FutureDirections",{}]],Keys[input["Geometry"]["Vectors"]],input["Assumptions"]]];
  lifted=ibpNativeProjectWeights[input,loops,coordinates,shells,regulator];If[!AssociationQ[lifted],Return[lifted]];
  factorComponents=ibpNativeComponents[lifted["Expression"],loops,Lookup[lifted["Symbolic"],"Marker",{}]];
  componentExternalFactors=With[{factors=Lookup[factorComponents,"ExternalFactor"]},
    With[{normal=AssociationMap[vectorIntegralNormalize[#/.Lookup[input["Geometry"],"VectorDefinitions",{}]/.planeRules]&,
        DeleteDuplicates[factors]]},normal[#]&/@factors]];
  componentMarkers=Table[executionSymbol["component"],Length[factorComponents]];
  parameterBindings=ConstantArray[scalarMergeBindings[chart["Binding"],lifted["Binding"]],Length[factorComponents]];
  extraParameterDimensions=lifted["ParameterDimensions"];extraAssumptions=lifted["Assumptions"];
  denominators=ibpNativeDenominators[factorComponents,lifted["Cuts"],lifted["Symbolic"],loops,coordinates];
  If[!AssociationQ[denominators],Return[denominators]];denominatorRecords=denominators["Records"];
  decompositionData=ibpFamilyDecomposeDenominators[denominators["FormalScalars"],uVariables,denominatorRecords,
    Join[coordinates,<|"DenominatorVariables"->denominators["DenominatorVariables"],
      "ComponentMarkers"->componentMarkers,"SymbolicRecords"->denominators["SymbolicRecords"]|>]];
  If[decompositionData===None||FailureQ[decompositionData],Return[decompositionData]];
  rawSubfamilies = decompositionData["Subfamilies"];
  (* Integral labels distinguish subfamilies within this projection. Reduction
     results are bound to the complete problem definition and target set. *)
  subfamilies = MapIndexed[
    Function[{subfamily, index},
      Module[{family, componentIntegralData, integralData},
        family = "F" <> ToString[First[index]];
        componentIntegralData = ibpFamilyIntegralCombinations[
          subfamily["ComponentCoefficients"],
          subfamily["ScalarUBasis"],
          uVariables,
          subfamily["FamilyData"],
          family,
          subfamily
        ];
        If[FailureQ[componentIntegralData],
          Return[componentIntegralData, Module]
        ];
        integralData = <|
          "Targets" -> DeleteDuplicates@Flatten[
            Lookup[componentIntegralData["Components"], "Targets", {}],
            1
          ],
          "BranchConditions" -> componentIntegralData["BranchConditions"]
        |>;
        Join[
          KeyDrop[subfamily, {"ComponentCoefficients", "ScalarUBasis", "BasisPowers", "LineRecords"}],
          <|
            "Family" -> family,
            "IntegralData" -> integralData,
            "ComponentIntegralCombinations" ->
              KeyTake[
                componentIntegralData["Components"],
                {"Marker", "Combination"}
              ]
          |>
        ]
      ]
    ],
    rawSubfamilies
  ];
  If[AnyTrue[subfamilies, FailureQ],
    Return[SelectFirst[subfamilies, FailureQ], Module]
  ];
  (* A subfamily whose integrals all vanish on the cut contributes zero. *)
  subfamilies = Select[subfamilies, #["IntegralData"]["Targets"] =!= {} &];
  componentIntegralRows = Flatten[
    Lookup[subfamilies, "ComponentIntegralCombinations", {}],
    1
  ];
  componentIntegralGroups = GatherBy[
    componentIntegralRows,
    #["Marker"] &
  ];
  componentIntegralIndex = Association@Map[
    First[#]["Marker"] -> Total[Lookup[#, "Combination"]] &,
    componentIntegralGroups
  ];
  componentCombinations = Lookup[
    componentIntegralIndex,
    componentMarkers,
    0
  ];
  components = MapThread[<|"ExternalFactor"->#1,"IntegralCombination"->#2,
      "ParameterIntegral"->#3|>&,
    {componentExternalFactors,componentCombinations,parameterBindings}];
  components = DeleteCases[
    components, KeyValuePattern["IntegralCombination" -> 0]
  ];
  dimension = input["Integration"]["Dimension"];
  externalMomenta = Lookup[externalRecords,"BackendMomentum",{}];
  excludedSymbols = Join[
    loopSymbols, externalMomenta
  ];
  familyPolynomials = Flatten[
    (#["FamilyData"]["ProblemPolynomials"] &) /@ subfamilies,
    1
  ];
  parameters = With[{used = {
      dimension,
      familyPolynomials,
      extraAssumptions,
      Lookup[components, "IntegralCombination", {}],
      Last /@ scalarRules
    }},
    Sort@DeleteDuplicates@Join[
      Complement[analyticExpressionScalarSymbols[used],excludedSymbols],
      Select[Keys[input["Parameters"]], ! FreeQ[used, #] &]]];
  parameterDimensions = ibpNativeParameterDimensions[
    Complement[parameters, Join[
      Lookup[invariants, "Value", {}], Keys[extraParameterDimensions]
    ]], projectionInput];
  parameterDimensions = Join[parameterDimensions,
    AssociationThread[Lookup[invariants, "Value", {}],
      Lookup[invariants, "MassDimension", {}]],
    extraParameterDimensions];
  dimensionSymbols = Select[parameters, ! FreeQ[dimension, #] &];
  kinematicParameters = Select[parameters, ! MemberQ[dimensionSymbols, #] &];
  kinematicDimensions = KeyTake[parameterDimensions, kinematicParameters];
  branchConditions = DeleteDuplicates@Join[
    externalData["BranchConditions"],
    extraAssumptions,
    decompositionData["BranchConditions"],
    Flatten[
      (#["IntegralData"]["BranchConditions"] &) /@ subfamilies,
      1
    ]
  ];
  (* The declared future directions that the family's external momenta
     express; the support of a cut whose energies do not sum to an external
     momentum is oriented by them. *)
  futureDirections = Select[
    Expand[vectorIntegralNormalize[#] /. coordinates["VectorRules"]] & /@
      Lookup[input["Geometry"], "FutureDirections", {}],
    FreeQ[#, Alternatives @@ Join[Keys[input["Geometry"]["Vectors"]], loopSymbols]] &];
  problems = MapIndexed[
    Function[{subfamily, index},
      Module[{familyData, integralData, topSector, cut, active,
        cutEnergyMomenta},
        familyData = subfamily["FamilyData"];
        integralData = subfamily["IntegralData"];
        topSector = familyData["TopSector"];
        cut = familyData["Cut"];
        active = subfamily["ActiveDenominatorIndices"];
        cutEnergyMomenta = ConstantArray[0, Length[cut]];
        Do[
          If[cut[[i]] === 1,
            cutEnergyMomenta[[i]]=denominatorRecords[[active[[i]],"CutMomentum"]]
          ],
          {i, Length[cut]}
        ];
        <|"ProblemID"->{sourceID, "IBPFamilyProjection", First[index]},"Specification"->Join[<|
            "Family" -> subfamily["Family"],
            "Dimension" -> dimension,
            "Propagators" -> familyData["ProblemPolynomials"],
            "LoopMomenta" -> loopSymbols,
            "ExternalMomenta" -> externalMomenta,
            "MomentumConservation" -> {},
            "ScalarProducts" -> scalarRules,
            "TopSector" -> topSector,
            "NumericRules" -> {},
            "Cut" -> cut,
            "Prescription" -> familyData["Prescription"],
            "SymbolicIBP" -> subfamily["SymbolicIBP"],
            "Targets" -> integralData["Targets"],
            "PreferredIntegrals" -> {},
            "Parameters" -> parameters,
            "BranchConditions" -> branchConditions,
            "KinematicInvariantDimensions" -> kinematicDimensions,
            "FutureDirections" -> futureDirections
          |>, If[cutMomenta === {}, <||>,
            <|"CutEnergyMomenta" -> cutEnergyMomenta|>]]|>
      ]
    ],
    subfamilies
  ];
  blockFactorization = ibpProjectionFactorIndependentLoopBlocks[
    problems, components
  ];
  problems = blockFactorization["Problems"];
  components = blockFactorization["Components"];
  projection = <|"ProjectionID"->{sourceID, "IBPFamilyProjection"},"Projection"-><|
      "Problems" -> problems,
      "Components" -> components,
      "ExternalRecords"->externalRecords,
      "ExternalKinematics" -> Join[
        Thread[Lookup[invariants, "Value", {}] -> Lookup[invariants, "Expression", {}]],
        (#1["BackendMomentum"] -> (#1["Scale"]#1["Primitive"]/.Lookup[input["Geometry"],"VectorDefinitions",{}]) & /@ externalRecords),
        (Indexed[#["BackendMomentum"],1]->vectorIntegralEnergy[#["Scale"](#["Primitive"]/.Lookup[input["Geometry"],"VectorDefinitions",{}])]&/@externalRecords)]
    |>|>;
  <|"Projection"->ibpProjectionCollectComponents[projection],
    "OuterIntegralData"->Join[KeyTake[sourceInput,{"Constraints","Assumptions","Geometry","Parameters"}],
      <|"Constraints"->heldConstraints,"Integration"->Append[input["Integration"],"Variables"->
        Select[input["Integration"]["Variables"],MemberQ[held,#["Variable"]]&]]|>]|>
]];
