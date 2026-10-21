(* Scalar-product coordinates of a fully defined vector integral. The input
   is mathematical data from assembly; no physical notation is accepted here. *)
ClearAll[ibpNativeCoordinates,ibpNativeToCoordinates,ibpNativeProjectWeights,
  ibpNativeConeSign,ibpNativeFixedSignBoundaries,ibpNativeShells,ibpNativeBoundaryDirection,ibpNativeDenominators,ibpNativeFactors,ibpNativeSummands,ibpNativeComponents,
  ibpNativeProjection,ibpNativeProjectionWith,ibpNativeParameterDimensions,ibpNativeParameterRules];

ibpNativeShells[expression_,loops_List] := Module[{shells,terms,records={},p,g,positive,negative,support},
  shells=DeleteDuplicates@Cases[expression,
    delta:DiracDelta[Dot[p_,g_,p_]]/;vectorIntegralContainsQ[p,loops]:>delta,{0,Infinity}];
  terms=ibpNativeFactors/@ibpNativeSummands[expression];
  Do[
    If[!AllTrue[terms,MemberQ[#,delta]&],Return[None,Module]];
    {p,g}=(List@@delta[[1]])[[{1,2}]];
    positive=HeavisideTheta[Indexed[p,1]];negative=HeavisideTheta[-Indexed[p,1]];
    support=Which[AllTrue[terms,MemberQ[#,positive]&],positive,
      AllTrue[terms,MemberQ[#,negative]&],negative,True,None];
    AppendTo[records,<|"Distribution"->delta,"Base"->Dot[p,g,p],
      "Momentum"->Which[support===positive,p,support===negative,-p,True,0],"Support"->support|>],{delta,shells}];
  records
];

(* Sign of a scalar product a.b on the support: when a and b are each a
   nonnegative or nonpositive combination of future causal vectors (cut
   momenta with positive energy, declared future directions), a.b has the
   product of their signs; 0 when this is not shown. *)
ibpNativeConeSign[HoldPattern[Dot[a_,_,b_]],future_List,vectors_List] := Module[{side},
  side[x_] := Module[{lambda=Table[executionSymbol["cone"],Length[future]],equations},
    equations=And@@Thread[Coefficient[Expand[x-lambda.future],vectors]==0];
    Which[MatchQ[FindInstance[equations && And@@Thread[lambda>=0],lambda,Reals],{__}],1,
      MatchQ[FindInstance[equations && And@@Thread[lambda<=0],lambda,Reals],{__}],-1,True,0]];
  side[a] side[b]];
ibpNativeConeSign[c_?NumericQ base_,future_List,vectors_List] /; c=!=0 :=
  Sign[c] ibpNativeConeSign[base,future,vectors];
ibpNativeConeSign[_,_,_] := 0;

(* A boundary value of fixed sign on the support does not depend on its i0:
   an integer power of a base of either fixed sign, or any power of a
   positive base, is the ordinary power. *)
ibpNativeFixedSignBoundaries[expression_,future_List,vectors_List] := expression/.
  BoundaryValuePower[b_,p_,_,_]/;With[{sign=ibpNativeConeSign[b,future,vectors]},
    sign===1 || (sign===-1 && IntegerQ[p])]:>b^p;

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
  solve[set_] := If[set==={},ConstantArray[{},Length[available]],
    Transpose[LinearSolve[Transpose[rows[[set]]],Transpose[rows]]]];
  signedQ[c_] := AllTrue[Flatten[c],
    MemberQ[{-1,1},Refine[Sign[Denominator[Together[#]]],input["Assumptions"]]]&];
  Do[If[e>0 && MatrixRank[rows[[set]]]=!=e,Continue[]];
    coefficients=solve[set];
    If[first===None,first={set,coefficients}];
    If[signedQ[coefficients],basis=set;Break[]],
    {set,Subsets[Range[Length[available]],{e}]}];
  If[basis===None,{basis,coefficients}=first];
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
ibpNativeBoundaryDirection[pole_BoundaryValuePower,coordinates_Association] := Module[{polynomial,pivot},
  polynomial=ibpNativeToCoordinates[pole[[1]],coordinates];
  pivot=Last@First@CoefficientRules[polynomial,coordinates["UVariables"]];
  <|"Pole"->pole,"Polynomial"->Cancel[polynomial/pivot],
    "Orientation"->Refine[pole[[3]] Sign[pivot],coordinates["Assumptions"]]|>
];

(* Introduce only independent real polynomial projections. A dependent
   projection is expressed in existing coordinates using its exact affine
   relation on the quadratic delta constraints. The scalar products of
   non-integer powers are projected first. The argument of a kernel (Abs,
   Hypergeometric0F1) is projected as a whole: its scalar products are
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
ibpNativeProjectWeights[input_Association,loops_List,coordinates_Association,shells_List,regulator_] := Module[
  {body=input["Expression"],weights,regulated,kernels,candidates,regulatedCandidates,poles,groups,polynomials,
   rows={},constants={},targets={},rank=0,row,constant,polynomial,coefficients,rules={},kernelRules={},
   cuts={},variables={},dimensions={},u=coordinates["UVariables"],polesToLift,symbolic={},markers=<||>,
   symbolicRows={},symbolicCandidates={},symbolicConstants={},jacobian=1,spanRank,projectDependent,
   future,rewrite,project,argument,numerator,denominator,dots,ts,nonlinear,choice},
  spanRank[m_List] := If[m==={},0,MatrixRank[m]];
  future=Join[DeleteCases[Lookup[shells,"Momentum",{}],0],Lookup[input["Geometry"],"FutureDirections",{}]];
  (* The value of a projected candidate: an expression in earlier
     projections, or a new parameter; None when it is not affine. *)
  project[candidate_] := Module[{parameter},
    If[KeyExistsQ[Association[rules],candidate],Return[Association[rules][candidate],Module]];
    polynomial=ibpNativeToCoordinates[candidate,coordinates];
    If[!PolynomialQ[polynomial,u]||AnyTrue[First/@CoefficientRules[polynomial,u],Total[#]>1&],Return[None,Module]];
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
  (* A regulated base d' affine in the projections and the earlier
     symbolic bases: with exactly one earlier base d, d' = c0 - d, and both
     positive on the support, the fraction t = d'/c0 is the new variable
     (delta(c0 t - d') and the Jacobian c0); otherwise d' is projected. *)
  projectDependent[candidate_,row_,constant_] := Module[{solution,a,b,k,c0,parameter},
    solution=LinearSolve[Transpose[Join[rows,symbolicRows]],row];
    a=solution[[;;Length[rows]]];b=solution[[Length[rows]+1;;]];
    k=Flatten@Position[b,x_/;x=!=0,{1},Heads->False];
    If[Length[k]===1 && b[[First[k]]]===-1 &&
        ibpNativeConeSign[candidate,future,Keys[input["Geometry"]["Vectors"]]]===1 &&
        ibpNativeConeSign[symbolicCandidates[[First[k]]],future,Keys[input["Geometry"]["Vectors"]]]===1,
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
  kernels=DeleteDuplicates@Cases[body,w:(Abs|Hypergeometric0F1)[__]/;vectorIntegralContainsQ[w,loops]:>w,{0,Infinity}];
  candidates=DeleteDuplicates@Cases[weights,d_Dot/;vectorIntegralContainsQ[d,loops]:>d,{0,Infinity}];
  poles=DeleteDuplicates@Cases[body,p_BoundaryValuePower/;vectorIntegralContainsQ[p,loops]:>p,{0,Infinity}];
  groups=GatherBy[ibpNativeBoundaryDirection[#,coordinates]&/@poles,#["Polynomial"]&];
  polesToLift=Select[groups,Length[DeleteDuplicates[Lookup[#,"Orientation"]]]>1&];
  candidates=DeleteDuplicates@Join[candidates,First/@Lookup[Flatten[polesToLift,1],"Pole",{}]];
  polynomials=ibpNativeToCoordinates[#["Base"],coordinates]&/@shells;
  Do[row=Coefficient[polynomial,u];If[MatrixRank[Append[rows,row]]>rank,
    AppendTo[rows,row];AppendTo[constants,polynomial/.Thread[u->0]];AppendTo[targets,0];rank++],
    {polynomial,polynomials}];
  Do[If[project[candidate]===None,Return[None,Module]],{candidate,candidates}];
  Do[
    argument=If[Head[kernel]===Abs,kernel[[1]],kernel[[2]]];
    While[True,
      {numerator,denominator}=Through[{Numerator,Denominator}[Together[argument/.rules]]];
      If[!vectorIntegralContainsQ[numerator,loops],Break[]];
      (* the integration momenta enter only through scalar products, each
         projection removing one; another dependence is not of this form *)
      If[vectorIntegralContainsQ[denominator,loops],
        dots=DeleteDuplicates@Cases[denominator,d_Dot/;vectorIntegralContainsQ[d,loops]:>d,{0,Infinity}];
        If[dots==={},Return[None,Module]];
        Do[If[project[d]===None,Return[None,Module]],{d,dots}];
        Continue[]];
      dots=DeleteDuplicates@Cases[numerator,d_Dot/;vectorIntegralContainsQ[d,loops]:>d,{0,Infinity}];
      If[dots==={},Return[None,Module]];
      ts=Table[executionSymbol["dot"],Length[dots]];
      nonlinear=Select[CoefficientRules[Expand[numerator/.Thread[dots->ts]],ts],Total[First[#]]>1&];
      If[nonlinear==={},
        (* The common factor free of the integration momenta stays outside. *)
        With[{content=PolynomialGCD@@Last/@CoefficientRules[Expand[numerator/.Thread[dots->ts]],ts]},
          With[{value=project[Expand[numerator/content]]},If[value===None,Return[None,Module]];
            AppendTo[kernelRules,kernel->(kernel/.argument->content value/denominator)]]];Break[]];
      choice=First@MaximalBy[Range[Length[dots]],Count[First/@nonlinear,e_/;e[[#]]>0]&];
      If[project[dots[[choice]]]===None,Return[None,Module]]],{kernel,kernels}];
  regulatedCandidates=Complement[DeleteDuplicates@Cases[regulated,d_Dot/;vectorIntegralContainsQ[d,loops]:>d,
    {0,Infinity}],Keys[Association[rules]]];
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
  body=body/.Join[(#["Distribution"]->1&/@shells),(#["Support"]->1&/@Select[shells,#["Support"]=!=None&])];
  body=jacobian ((body/.kernelRules)/.rules);
  (* b^s = rest^s prod d_i^(m_i s) for the positive symbolic products d_i of
     b and a positive rest. *)
  rewrite[w:Power[b_,s_]] := Module[{ds=Select[symbolic,!FreeQ[b,#]&],ts,b1,m,rest},
    If[ds==={},Return[w,Module]];
    If[!AllTrue[ds,ibpNativeConeSign[#,future,Keys[input["Geometry"]["Vectors"]]]===1&],Throw[None,ibpNativeProjectWeights]];
    ts=Table[executionSymbol["base"],Length[ds]];
    b1=Together[b/.Thread[ds->ts]];
    m=(Exponent[Numerator[b1],#]-Exponent[Denominator[b1],#])&/@ts;
    rest=Together[b1/Times@@(ts^m)];
    If[!FreeQ[rest,Alternatives@@ts] || vectorIntegralContainsQ[rest,loops] ||
      !TrueQ[Simplify[rest>0,input["Assumptions"]]],Throw[None,ibpNativeProjectWeights]];
    rest^s Times@@MapThread[Function[{d,k},Module[{key={d,Expand[k s]}},
      If[!KeyExistsQ[markers,key],markers[key]=executionSymbol["regulator"]];markers[key]]],{ds,m}]];
  body=Catch[body/.w:Power[b_,s_]/;!IntegerQ[s] && !FreeQ[b,Alternatives@@symbolic]:>rewrite[w],ibpNativeProjectWeights];
  If[body===None,Return[None]];
  <|"Expression"->body,"Symbolic"->KeyValueMap[<|"Base"->#1[[1]],"Exponent"->#1[[2]],"Marker"->#2|>&,markers],"Cuts"->Join[(<|"Base"->#["Base"],"CutMomentum"->#["Momentum"]|>&/@shells),cuts],
    "Binding"->If[variables==={},None,<|"Variables"->variables,"Domains"->ConstantArray[{-Infinity,Infinity},Length[variables]],
      "Properties"-><|"ConvergenceConditions"->{}|>|>],
    "ParameterDimensions"->AssociationThread[variables,dimensions],"Assumptions"->(Element[#,Reals]&/@variables)|>
];
(* Finite linearity only at Plus/Times nodes. Analytic powers and functions
   remain intact; common support is checked term by term even in a product
   containing a parenthesized sum. *)
ibpNativeSummands[e_Plus] := Flatten[ibpNativeSummands/@(List@@e),1];
ibpNativeSummands[e_Times] := Times@@@Tuples[ibpNativeSummands/@(List@@e)];
ibpNativeSummands[e_] := {e};
ibpNativeFactors[e_Times] := List@@e;
ibpNativeFactors[e_] := {e};
(* A marker stands for a symbolic power of a loop-dependent base; its value
   depends on the subfamily, so it stays with the loop integrand. *)
ibpNativeComponents[expression_,loops_List,markers_List] := Module[{terms,loopQ},
  terms=ibpNativeSummands[expression];
  loopQ=vectorIntegralContainsQ[#,loops] || !FreeQ[#,Alternatives@@markers]&;
  Map[Function[term,With[{factors=ibpNativeFactors[term]},
    <|"ExternalFactor"->Times@@Select[factors,!loopQ[#]&],
      "LoopIntegrand"->Times@@Select[factors,loopQ]|>]],terms]
];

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

(* Affine equalities with exact constant coefficients select a parameter
   subspace before denominator coordinates are formed. RREF chooses free
   parameters without choosing a root of a nonlinear relation. *)
ibpNativeParameterRules[input_Association,regulator_] := Module[
  {parameters=Keys[input["Parameters"]],facts,equations,rows,pivot},
  If[AssociationQ[regulator],parameters=DeleteCases[parameters,regulator["Parameter"]]];
  If[parameters==={},Return[{}]];
  facts=Flatten[{input["Assumptions"],Lookup[input["AnalyticContext"],"Conditions",{}]}/.And->List];
  equations=Flatten[(Most[List@@#]-Rest[List@@#])&/@Select[facts,Head[#]===Equal&]];
  equations=Select[Expand[equations],PolynomialQ[#,parameters] &&
    AllTrue[CoefficientRules[#,parameters],Total[First[#]]<=1 && MatchQ[Last[#],_Integer|_Rational]&]&];
  If[equations==={},Return[{}]];
  rows=RowReduce[Append[Coefficient[#,parameters],-(#/.Thread[parameters->0])]&/@equations];
  Map[Function[row,pivot=SelectFirst[Range[Length[parameters]],row[[#]]=!=0&,None];
    If[pivot===None,Nothing,parameters[[pivot]]->
      (Last[row]-Total[MapThread[Times,{ReplacePart[Most[row],pivot->0],parameters}]])]],rows]
];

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
  {sourceID=Lookup[Lookup[source,"SourceBinding",<||>],"ID","MathematicalIntegral"],input,chart,
   momenta,held,loops,coordinates,shells,lifted,factorComponents,denominators,
   loopSymbols,externalRecords,uVariables,scalarRules,externalData,invariants,
   componentExternalFactors,componentMarkers,parameterBindings,extraParameterDimensions,
   extraAssumptions,projectionInput,denominatorRecords,decompositionData,
   rawSubfamilies,subfamilies,componentIntegralRows,componentIntegralGroups,componentIntegralIndex,
   componentCombinations,components,dimension,externalMomenta,
   excludedSymbols,familyPolynomials,parameters,parameterDimensions,dimensionSymbols,kinematicParameters,
   kinematicDimensions,branchConditions,problems,cutMomenta,futureDirections,blockFactorization,projection,plane,planeRules={},sourceInput,parameterRules},
  chart=vectorIntegralConstraintChart[source];input=chart["Input"];
  $vectorParameters=input["Parameters"];
  momenta=Lookup[input["Integration"]["Variables"],"Variable",{}];If[momenta==={},Return[None]];
  held=Select[momenta,!FreeQ[input["Constraints"],#]&];loops=Complement[momenta,held];If[loops==={},Return[None]];
  (* A transverse plane wave is replaced by its rotational average, so its
     vector is not a family momentum. Its invariant is a parameter of the
     projection only; outer factors carry its definition. *)
  sourceInput=input;
  parameterRules=ibpNativeParameterRules[input,regulator];
  input=Map[#/.parameterRules&,input];
  $vectorParameters=input["Parameters"];$vectorGeometry=input["Geometry"];$vectorGeometryCache=<||>;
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
    Join[cutMomenta,Lookup[input["Geometry"],"FutureDirections",{}]],Keys[input["Geometry"]["Vectors"]]]];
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
          family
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
          KeyDrop[subfamily, {"ComponentCoefficients", "ScalarUBasis"}],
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
  If[AnyTrue[problems, FailureQ],
    Return[SelectFirst[problems, FailureQ], Module]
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
  (* The conditions of the projected integral: those of the source on its
     parameter subspace, with the domains of the chart coordinates and the
     plane-wave invariant that the projection introduced. *)
  <|"Projection"->ibpProjectionCollectComponents[projection],
    "Conditions"->DeleteCases[DeleteDuplicates@Join[analyticConditionList[projectionInput["Assumptions"]],
      Lookup[Lookup[projectionInput,"AnalyticContext",<||>],"Conditions",{}]],True],
    "SourceIntegrationData"->Join[KeyTake[sourceInput,{"Constraints","Assumptions","Geometry","Parameters"}],
      <|"Integration"->Append[input["Integration"],"Variables"->
        Select[input["Integration"]["Variables"],MemberQ[held,#["Variable"]]&]]|>]|>
]];
