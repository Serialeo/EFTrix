(* Integration along the orbits of a scaling. A master function f with Euler
   scalings among its identities (FunctionIdentities: f[lambda^w a] ==
   lambda^d f[a] for lambda > 0)
   is homogeneous under a scaling x -> lambda^omega x of the integration
   variables when each of its arguments is weighted homogeneous with weights
   in the span of its scalings. Each term carries one measurement kernel
   Hypergeometric0F1[c, z] with z of degree one. For a variable v of weight
   one, the coordinates x_v = sigma rho and x_i = rho^omega_i y_i (rho > 0,
   sigma the side of x_v) write a homogeneous factor of degree m as rho^m
   times its value at x_v = sigma, and the rho integral is the generating
   integral (GeneratingIntegral.wl). omega solves the linear conditions on the
   kernel arguments and the master function arguments. The section of the
   orbits is taken at a scaled variable outside the kernel arguments when
   there is one: the kernel's variables stay coordinates of the section,
   where the support bounds them. A term has no part on a side where every
   piece of one of its master functions is empty at x_v = sigma (an exact
   decision; undecided means not empty). Every
   other factor must be a finite sum of homogeneous parts, the domains and
   validity conditions must be invariant, and the generating integral must
   apply on the support of each term; otherwise None. *)
ClearAll[outerScalingWeights,outerHomogeneousDegree,outerScaleSolution,outerGrade,outerGradeProduct,outerGradeSum,outerGradeDegrees,
  outerScaleCondition,outerHomogeneousQ,outerScalePieces,outerScaleEmptyQ,outerScaleSide,outerScaleIntegral];

(* {weights, degree} of each scaling among the identities of a function, at
   the arguments of a reference. *)
outerScalingWeights[identities_List,arguments_List] := Cases[identities,
  HoldPattern[ForAll[{lambda_,bound___},_,Equal[_Symbol[lhs___],rhs_]]]/;Length[{bound}]===Length[arguments]:>
    {Exponent[#,lambda]&/@{lhs},Exponent[rhs,lambda]/.Thread[{bound}->arguments]}];

(* Conditions under which a rational expression is weighted homogeneous for
   the weights omega, and its degree; None for another expression. *)
outerHomogeneousDegree[e_,variables_List,omega_List] := Module[{p=Together[e],degrees},
  If[p===0 || !PolynomialQ[Numerator[p],variables] || !PolynomialQ[Denominator[p],variables],Return[None]];
  degrees=Map[Function[q,(#.omega&)/@Keys[CoefficientRules[q,variables]]],{Numerator[p],Denominator[p]}];
  {Flatten[(Rest[#]-First[#])&/@degrees],First[degrees[[1]]]-First[degrees[[2]]]}
];

(* Weights of the variables and degrees of the references, or None. *)
outerScaleSolution[kernels_List,references_List,variables_List,identities_Association] := Module[
  {weight,coefficient,omega,equations={},degrees=<||>,unknowns,solution},
  omega=Array[weight,Length[variables]];
  Do[With[{h=outerHomogeneousDegree[z,variables,omega]},
    If[h===None,Return[None,Module]];
    equations=Join[equations,Thread[h[[1]]==0],{h[[2]]==1}]],{z,kernels}];
  Do[Module[{rules=outerScalingWeights[Lookup[identities,Head[r],{}],List@@r],h,c},
    h=outerHomogeneousDegree[#,variables,omega]&/@List@@r;
    If[MemberQ[h,None],Return[None,Module]];
    c=Array[coefficient[r],Length[rules]];
    equations=Join[equations,Thread[Flatten[h[[All,1]]]==0],
      Thread[h[[All,2]]==If[rules==={},ConstantArray[0,Length[r]],c.rules[[All,1]]]]];
    degrees[r]=If[rules==={},0,c.rules[[All,2]]]],{r,references}];
  unknowns=DeleteDuplicates@Join[omega,Cases[{equations,Values[degrees]},coefficient[_][_],{0,Infinity}]];
  solution=Quiet@Solve[DeleteCases[equations,True],unknowns];
  If[!MatchQ[solution,{{___Rule},___}],Return[None]];
  solution=First[solution];
  <|"Weights"->AssociationThread[variables,omega/.solution/.weight[_]->0],
    "Degrees"->Map[Expand,degrees/.solution/.coefficient[_][_]->0]|>
];

(* The homogeneous parts of an expression, degree -> part, under the scaling
   data <|"Weights","Degrees","Scaled"|>; Throw[None] for another form. *)
outerGradeProduct[g1_Association,g2_Association] := GroupBy[Flatten[KeyValueMap[Function[{k1,v1},
  KeyValueMap[Function[{k2,v2},Expand[k1+k2]->v1 v2],g2]],g1]],First->Last,Total];
outerGrade[e_,data_Association] := Module[{g},Which[
  FreeQ[e,Alternatives@@data["Scaled"]],<|0->e|>,
  KeyExistsQ[data["Degrees"],e],<|data["Degrees"][e]->e|>,
  MemberQ[data["Scaled"],e],<|data["Weights"][e]->e|>,
  Head[e]===Plus,GroupBy[Flatten[Normal[outerGrade[#,data]]&/@List@@e],First->Last,Total],
  Head[e]===Times,Fold[outerGradeProduct,<|0->1|>,outerGrade[#,data]&/@List@@e],
  MatchQ[e,Power[_,_Integer]],g=outerGrade[e[[1]],data];
    Which[Length[g]===1,<|Expand[e[[2]] First[Keys[g]]]->e|>,
      e[[2]]>0,Fold[outerGradeProduct,<|0->1|>,ConstantArray[g,e[[2]]]],
      True,Throw[None,outerGrade]],
  MatchQ[e,Power[_,_]] && FreeQ[e[[2]],Alternatives@@data["Scaled"]],g=outerGrade[e[[1]],data];
    If[Length[g]===1,<|Expand[e[[2]] First[Keys[g]]]->e|>,Throw[None,outerGrade]],
  MatchQ[e,HeavisideTheta[_]],If[Length[outerGrade[e[[1]],data]]===1,<|0->e|>,Throw[None,outerGrade]],
  MatchQ[e,Boole[_]],With[{c=outerScaleCondition[e[[1]],data]},If[c===None,Throw[None,outerGrade],<|0->Boole[c]|>]],
  True,Throw[None,outerGrade]]];

(* The invariant form of a condition: each compared expression must be
   homogeneous. An inequation or a reality condition on the variables that is
   not invariant excludes a set of measure zero and is dropped; None for any
   other condition that is not invariant. *)
outerScaleCondition[c_,data_Association] := Which[
  MemberQ[{True,False},c],c,
  MatchQ[c,(And|Or)[___]],If[MemberQ[#,None],None,#]&[outerScaleCondition[#,data]&/@c],
  MatchQ[c,Not[_]],If[outerScaleCondition[c[[1]],data]===c[[1]],c,None],
  MatchQ[c,(Greater|Less|GreaterEqual|LessEqual|Equal)[_,_]],
    If[outerHomogeneousQ[c[[1]]-c[[2]],data],c,None],
  MatchQ[c,HoldPattern[Unequal[_,_]]],If[outerHomogeneousQ[c[[1]]-c[[2]],data],c,True],
  MatchQ[c,HoldPattern[Element[_,Reals]]],If[outerHomogeneousQ[c[[1]],data],c,True],
  True,None];
(* The degrees outerGrade would give an expression, without its parts. *)
outerGradeSum[d1_List,d2_List] := DeleteDuplicates@Flatten[Outer[Expand[#1+#2]&,d1,d2]];
outerGradeDegrees[e_,data_Association] := Module[{g},Which[
  FreeQ[e,Alternatives@@data["Scaled"]],{0},
  KeyExistsQ[data["Degrees"],e],{data["Degrees"][e]},
  MemberQ[data["Scaled"],e],{data["Weights"][e]},
  Head[e]===Plus,DeleteDuplicates[Join@@(outerGradeDegrees[#,data]&/@List@@e)],
  Head[e]===Times,Fold[outerGradeSum,{0},outerGradeDegrees[#,data]&/@List@@e],
  MatchQ[e,Power[_,_Integer]],g=outerGradeDegrees[e[[1]],data];
    Which[Length[g]===1,{Expand[e[[2]] First[g]]},
      e[[2]]>0,Fold[outerGradeSum,{0},ConstantArray[g,e[[2]]]],
      True,Throw[None,outerGrade]],
  MatchQ[e,Power[_,_]] && FreeQ[e[[2]],Alternatives@@data["Scaled"]],g=outerGradeDegrees[e[[1]],data];
    If[Length[g]===1,{Expand[e[[2]] First[g]]},Throw[None,outerGrade]],
  MatchQ[e,HeavisideTheta[_]],If[Length[outerGradeDegrees[e[[1]],data]]===1,{0},Throw[None,outerGrade]],
  MatchQ[e,Boole[_]],If[outerScaleCondition[e[[1]],data]===None,Throw[None,outerGrade],{0}],
  True,Throw[None,outerGrade]]];
(* Homogeneity needs only the degrees, not the graded parts. *)
outerHomogeneousQ[e_,data_Association] := With[{g=Catch[outerGradeDegrees[e,data],outerGrade]},g=!=None && Length[g]<=1];

(* Piece conditions of a reference to a declared function. *)
outerScalePieces[r_,functions_Association] := With[{value=functions[Head[r]]@@r},
  If[Head[value]===Piecewise,value[[1,All,2]],{True}]];

outerScaleEmptyQ[condition_,facts_] := With[{relevant=And@@Select[Flatten[{facts}/.And->List],
    IntersectingQ[analyticExpressionScalarSymbols[#],analyticExpressionScalarSymbols[condition]]&]},
  TimeConstrained[Quiet@FindInstance[condition && relevant,analyticExpressionScalarSymbols[condition && relevant],Reals],
    $outerSupportLimits["Seconds"],$Aborted]==={}];

(* The rho integral of the terms with one kernel on side sigma, {value,
   conditions}, or None: the conditions common to the pieces of each
   reference of a term (its support) hold where the term is not zero, and
   the convergence conditions are stated on the union of these supports.
   A homogeneous sum is one generating integral; otherwise each homogeneous
   part is. *)
outerScaleSide[terms_List,kernel_,v_,sigma_,data_Association,assumptions_,support_Association] := Module[
  {rho=executionSymbol["rho"],local,marker,rest,degrees,parts,z,results},
  local=assumptions && rho>0 && (Or@@DeleteDuplicates[Map[Function[term,
    And@@Lookup[support,Select[Keys[support],!FreeQ[term,#]&]]],terms]]/.v->sigma);
  rest=Total[terms]/.kernel->marker;
  (* linear in the kernel: no part free of it, a coefficient free of it *)
  If[(rest/.marker->0)=!=0,Return[None]];
  rest=D[rest,marker];
  If[!FreeQ[rest,marker],Return[None]];
  (* an identically vanishing coefficient of the kernel *)
  If[rest===0,Return[{0,{}}]];
  degrees=Catch[outerGradeDegrees[rest,data],outerGrade];
  parts=Which[degrees===None,None,Length[degrees]===1,<|First[degrees]->rest|>,
    True,Catch[outerGrade[rest,data],outerGrade]];
  If[parts===None,Return[None]];
  z=Together[kernel[[2]]/.v->sigma];
  results=KeyValueMap[Function[{m,part},With[{a=Expand[m+Total[Values[KeyDrop[data["Weights"],v]]]+1]},
    With[{r=outerGeneratingIntegral[rho^(a-1) Hypergeometric0F1[kernel[[1]],rho z],rho,{0,Infinity},local]},
      If[r===None,Throw[None,outerScaleSide],
        {(part/.v->sigma) r["Value"],DeleteCases[Simplify[#,local]&/@r["Conditions"],True]}]]]],parts];
  {Total[results[[All,1]]],Join@@results[[All,2]]}
];

outerScaleIntegral[f_,variables_List,domains_Association,validity_,facts_,functions_Association,identities_Association] := Module[
  {terms,kernels,references,solution,data,scaled,candidates,support,invariantValidity,found=None,
   invariant={{-Infinity,Infinity},{0,Infinity},{-Infinity,0}}},
  terms=If[Head[f]===Plus,List@@f,{f}];
  kernels=DeleteDuplicates@Cases[#,Hypergeometric0F1[_,z_]/;!FreeQ[z,Alternatives@@variables],{0,Infinity}]&/@terms;
  If[!AllTrue[kernels,Length[#]===1&],Return[None]];
  kernels=First/@kernels;
  references=DeleteDuplicates@Cases[f,r:(g_Symbol[___]/;KeyExistsQ[functions,g]),{0,Infinity}];
  If[!AllTrue[references,KeyExistsQ[identities,Head[#]] || FreeQ[#,Alternatives@@variables]&],Return[None]];
  solution=outerScaleSolution[DeleteDuplicates[kernels[[All,2]]],references,variables,identities];
  If[solution===None,Return[None]];
  scaled=Select[variables,solution["Weights"][#]=!=0&];
  If[!AllTrue[scaled,MemberQ[invariant,domains[#]]&],Return[None]];
  If[!FreeQ[Lookup[domains,Complement[variables,scaled]],Alternatives@@scaled],Return[None]];
  data=Append[solution,"Scaled"->scaled];
  invariantValidity=outerScaleCondition[validity,data];
  If[invariantValidity===None,Return[None]];
  support=AssociationMap[Function[r,And@@Fold[Intersection,
    If[Head[#]===And,List@@#,{#}]&/@outerScalePieces[r,functions]]],references];
  candidates=SortBy[Select[scaled,solution["Weights"][#]===1&],!FreeQ[kernels[[All,2]],#]&];
  Do[Module[{sides,results},
    sides=Select[{1,-1},If[#===1,domains[v][[2]]===Infinity,domains[v][[1]]===-Infinity]&];
    results=Catch[Map[Function[sigma,Module[{vanishing,live},
      vanishing=Select[references,Function[r,AllTrue[outerScalePieces[r,functions],outerScaleEmptyQ[#/.v->sigma,facts]&]]];
      live=Select[Range[Length[terms]],FreeQ[terms[[#]],Alternatives@@vanishing]&];
      If[live==={},Nothing,
        {invariantValidity/.v->sigma,KeyValueMap[outerScaleSide[#2,#1,v,sigma,data,facts && (invariantValidity/.v->sigma),support]&,
          GroupBy[live,kernels[[#]]&,terms[[#]]&]]}]]],sides],outerScaleSide];
    If[results===None || MemberQ[results[[All,2]],None,{2}],Continue[]];
    found=<|"Variables"->DeleteCases[variables,v],"Integrand"->Total[Flatten[results[[All,2]],1][[All,1]]],
      "Validity"->And@@results[[All,1]],"Conditions"->DeleteDuplicates[Join@@Flatten[results[[All,2]],1][[All,2]]]|>;
    Break[]],
    {v,candidates}];
  found
];
