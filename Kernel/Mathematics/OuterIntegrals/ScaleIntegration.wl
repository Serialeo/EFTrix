(* Integration along the orbits of a scaling. A master function f with Euler
   scalings among its identities (FunctionIdentities: f[lambda^w a] ==
   lambda^d f[a] for lambda > 0)
   is homogeneous under a scaling x -> lambda^omega x of the integration
   variables when each of its arguments is weighted homogeneous with weights
   in the span of its scalings. Each term carries one measurement kernel
   Hypergeometric0F1[c, z] with z of degree one, or a CelestialFourierKernel
   whose invariants have degree one, whose moment brings the variables of its
   Euler form (CelestialKernels.wl). For a variable v of weight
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
ClearAll[outerKernelArguments,outerTermKernels,outerKernelMoment,outerScalingWeights,outerDifferentialScalingWeights,outerHomogeneousDegree,outerScaleHomogeneousBases,outerScaleSolution,outerGrade,outerGradeProduct,outerGradeSum,outerGradeDegrees,
  outerScaleCondition,outerHomogeneousQ,outerScalePieces,outerScaleEmptyQ,outerScaleSide,outerScaleIntegral];

outerKernelArguments[Hypergeometric0F1[_,z_]] := {z};
outerKernelArguments[kernel:(_CelestialFourierKernel|_CelestialFourierRemainder)] := celestialKernelArguments[kernel];

outerTermKernels[term_,variables_List] := DeleteDuplicates@Cases[term,
  (kernel:Hypergeometric0F1[_,z_]/;!FreeQ[z,Alternatives@@variables])|
    (kernel:(_CelestialFourierKernel|_CelestialFourierRemainder)/;!FreeQ[kernel,Alternatives@@variables]):>kernel,{0,Infinity}];

(* The moment of a kernel with exponent a, on the section v -> sigma. A kernel
   minus its local limits has its pole factor apart (CelestialRemainders.wl). *)
outerKernelMoment[Hypergeometric0F1[c_,z_],section_Rule,a_,rho_,local_,_,_] :=
  outerGeneratingIntegral[rho^(a-1) Hypergeometric0F1[c,rho Together[z/.section]],rho,{0,Infinity},local];
outerKernelMoment[kernel_CelestialFourierKernel,section_Rule,a_,_,_,variables_List,_] :=
  celestialKernelMoment[MapAt[Together[#/.section]&,kernel,{{5,All},{6,All}}],a,variables];
outerKernelMoment[kernel_CelestialFourierRemainder,section_Rule,a_,_,_,_,limits_List] :=
  celestialRemainderMoment[MapAt[Together[#/.section]&,kernel,{{5,All},{6,All}}],a,limits];

(* {weights, degree} of each scaling among the identities of a function, at
   the arguments of a reference. *)
outerScalingWeights[identities_List,arguments_List] := Cases[identities,
  HoldPattern[ForAll[{lambda_,bound___},_,Equal[_Symbol[lhs___],rhs_]]]/;Length[{bound}]===Length[arguments]:>
    {Exponent[#,lambda]&/@{lhs},Exponent[rhs,lambda]/.Thread[{bound}->arguments]}];

(* Differential identities also determine Euler scalings. Their components
   are independent symbols in the linear weight problem; the function's
   chambers restrict the weights so that the scaling orbit stays inside.
   This consumes the supplied differential equations without evaluating the
   master function or reconstructing its IBP problem. *)
outerDifferentialScalingWeights[g_Symbol,functions_Association,identities_Association] := Module[
  {bound=functions[g][[1]],body=functions[g][[2]],equations,directions,references,components,derivatives,chambers,scalings},
  equations=With[{h=g},Cases[Lookup[identities,g,{}],
    HoldPattern[ForAll[b_List,condition_,Equal[Derivative[n__][h][___],rhs_]]]/;
        Total[{n}]===1 && Count[{n},0]===Length[{n}]-1:>
      {First@FirstPosition[{n},1],rhs/.Thread[b->bound],condition/.Thread[b->bound]}]];
  If[equations==={},Return[{}]];
  directions=equations[[All,1]];
  references=DeleteDuplicates@Prepend[Cases[equations[[All,2]],
    r:(h_Symbol[___]/;KeyExistsQ[functions,h]),{0,Infinity}],g@@bound];
  components=Table[Unique["component$"],Length[references]];
  derivatives=equations[[All,2]]/.Thread[references->components];
  If[!AllTrue[derivatives,PolynomialQ[#,components] &&
      AllTrue[Keys[CoefficientRules[#,components]],Total[#]<=1&]&],Return[{}]];
  chambers=Join[equations[[All,3]],Which[Head[body]===Piecewise,Last/@body[[1]],
    Head[body]===ConditionalExpression,{body[[2]]},True,{True}]];
  scalings=differentialEulerScalings[bound[[directions]],derivatives,First[components],chambers];
  If[scalings===None,{},Map[Function[scaling,
    {ReplacePart[ConstantArray[0,Length[bound]],Thread[directions->First[scaling]]],Last[scaling]}],scalings]]
];

(* Conditions under which a rational expression is weighted homogeneous for
   the weights omega, and its degree; None for another expression. *)
outerHomogeneousDegree[e_,variables_List,omega_List] := Module[{p=Together[e],degrees},
  If[p===0 || !PolynomialQ[Numerator[p],variables] || !PolynomialQ[Denominator[p],variables],Return[None]];
  degrees=Map[Function[q,(#.omega&)/@Keys[CoefficientRules[q,variables]]],{Numerator[p],Denominator[p]}];
  {Flatten[(Rest[#]-First[#])&/@degrees],First[degrees[[1]]]-First[degrees[[2]]]}
];

(* Denominators and noninteger powers need homogeneous bases; a polynomial
   numerator may instead split into finitely many degrees. Support chambers
   and validity must be invariant as well. These conditions constrain the
   weight space before its free weights are chosen. *)
outerScaleHomogeneousBases[f_,validity_,variables_List] := DeleteCases[DeleteDuplicates@Join[
  Cases[f,Power[b_,p_]/;!(IntegerQ[p] && p>0) && !FreeQ[b,Alternatives@@variables]:>b,{0,Infinity}],
  Flatten@Cases[f,BoundaryValuePower[b_,_,_,w_]:>{b,w},{0,Infinity}],
  Cases[f,HeavisideTheta[b_]:>b,{0,Infinity}],
  scalingConditionPolynomials[{validity,Cases[f,_Boole,{0,Infinity}]}/._Unequal->True]],0];

(* Weights of the variables and degrees of the references, or None. *)
outerScaleSolution[kernels_List,references_List,variables_List,identities_Association,functions_Association,homogeneous_List] := Module[
  {weight,coefficient,omega,equations={},degrees=<||>,unknowns,solution,derived=<||>},
  omega=Array[weight,Length[variables]];
  Do[With[{h=outerHomogeneousDegree[z,variables,omega]},
    If[h===None,Return[None,Module]];
    equations=Join[equations,Thread[h[[1]]==0],{h[[2]]==1}]],{z,kernels}];
  Do[With[{h=outerHomogeneousDegree[b,variables,omega]},
    If[h===None,Return[None,Module]];
    equations=Join[equations,Thread[h[[1]]==0]]],{b,homogeneous}];
  Do[Module[{rules=outerScalingWeights[Lookup[identities,Head[r],{}],List@@r],h,c},
    If[rules==={},
      If[!KeyExistsQ[derived,Head[r]],derived[Head[r]]=outerDifferentialScalingWeights[Head[r],functions,identities]];
      rules=({#[[1]],#[[2]]/.Thread[functions[Head[r]][[1]]->List@@r]}&/@derived[Head[r]])];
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
  <|"Weights"->AssociationThread[variables,omega/.solution/.Thread[unknowns->0]],
    "Degrees"->Map[Expand,degrees/.solution/.Thread[unknowns->0]]|>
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
  MatchQ[e,_BoundaryValuePower] && FreeQ[{e[[2]],e[[3]]},Alternatives@@data["Scaled"]],
    g=outerGrade[e[[1]],data];
    If[Length[g]===1 && outerHomogeneousQ[e[[4]],data],
      <|Expand[e[[2]] First[Keys[g]]]->e|>,Throw[None,outerGrade]],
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
  (* A positive scaling rescales the positive infinitesimal in a boundary
     power. Its homogeneous base supplies the degree; the sign and width
     remain in the value on the section, preserving the boundary side. *)
  MatchQ[e,_BoundaryValuePower] && FreeQ[{e[[2]],e[[3]]},Alternatives@@data["Scaled"]],
    g=outerGradeDegrees[e[[1]],data];
    If[Length[g]===1 && outerHomogeneousQ[e[[4]],data],
      {Expand[e[[2]] First[g]]},Throw[None,outerGrade]],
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
  Quiet[FindInstance[condition && relevant,analyticExpressionScalarSymbols[condition && relevant],Reals]]==={}];

(* The rho integral of the terms with one kernel on side sigma, {value,
   conditions}, or None: the union of the piece conditions of each
   reference of a term is its support, and
   the convergence conditions are stated on the union of these supports.
   A homogeneous sum is one generating integral; otherwise each homogeneous
   part is. *)
outerScaleSide[terms_List,kernel_,v_,sigma_,data_Association,assumptions_,support_Association] := Module[
  {rho=executionSymbol["rho"],local,marker,rest,degrees,parts,results},
  local=assumptions && rho>0 && (Or@@DeleteDuplicates[Map[Function[term,
    And@@Lookup[support,Select[Keys[support],!FreeQ[term,#]&]]],terms]]/.v->sigma);
  rest=Total[terms]/.kernel->marker;
  (* linear in the kernel: no part free of it, a coefficient free of it *)
  If[(rest/.marker->0)=!=0,Return[None]];
  rest=D[rest,marker];
  If[!FreeQ[rest,marker],Return[None]];
  (* an identically vanishing coefficient of the kernel *)
  If[rest===0,Return[{0,{},1}]];
  degrees=Catch[outerGradeDegrees[rest,data],outerGrade];
  parts=Which[degrees===None,None,Length[degrees]===1,<|First[degrees]->rest|>,
    True,Catch[outerGrade[rest,data],outerGrade]];
  If[parts===None,Return[None]];
  results=KeyValueMap[Function[{m,part},With[{a=Expand[m+Total[Values[KeyDrop[data["Weights"],v]]]+1]},
    With[{r=outerKernelMoment[kernel,v->sigma,a,rho,local,data["KernelVariables"],data["Limits"]]},
      If[r===None,Throw[None,outerScaleSide],
        {(part/.v->sigma) r["Value"],DeleteCases[Simplify[#,local]&/@r["Conditions"],True],Lookup[r,"Factor",1]}]]]],parts];
  If[Length[DeleteDuplicates[results[[All,3]]]]=!=1,Return[None]];
  {Total[results[[All,1]]],Join@@results[[All,2]],results[[1,3]]}
];

outerScaleIntegral[f_,variables_List,domains_Association,validity_,facts_,functions_Association,identities_Association,limits_List] := Module[
  {factors,terms,kernels,momentVariables,references,solution,data,scaled,candidates,support,invariantValidity,found=None,
   invariant={{-Infinity,Infinity},{0,Infinity},{-Infinity,0}}},
  terms=If[Head[f]===Plus,List@@f,{f}];
  kernels=outerTermKernels[#,variables]&/@terms;
  If[!AllTrue[kernels,Length[#]===1&],Return[None]];
  kernels=First/@kernels;
  momentVariables=If[Head[First[kernels]]===CelestialFourierKernel,
    Table[executionSymbol["celestial"],celestialMomentVariableCount[First[kernels]]],{}];
  references=DeleteDuplicates@Cases[f,r:(g_Symbol[___]/;KeyExistsQ[functions,g]),{0,Infinity}];
  If[!AllTrue[references,KeyExistsQ[identities,Head[#]] || FreeQ[#,Alternatives@@variables]&],Return[None]];
  solution=outerScaleSolution[DeleteDuplicates[Join@@(outerKernelArguments/@kernels)],references,variables,identities,functions,
    outerScaleHomogeneousBases[f,validity,variables]];
  If[solution===None,Return[None]];
  scaled=Select[variables,solution["Weights"][#]=!=0&];
  If[!AllTrue[scaled,MemberQ[invariant,domains[#]]&],Return[None]];
  data=Join[solution,<|"Scaled"->scaled,"KernelVariables"->momentVariables,"Limits"->limits|>];
  invariantValidity=outerScaleCondition[validity,data];
  If[invariantValidity===None,Return[None]];
  support=AssociationMap[Or@@outerScalePieces[#,functions]&,references];
  candidates=SortBy[Select[scaled,solution["Weights"][#]===1&],!FreeQ[outerKernelArguments/@kernels,#]&];
  Do[Module[{sides,results},
    sides=Select[{1,-1},If[#===1,domains[v][[2]]===Infinity,domains[v][[1]]===-Infinity]&];
    results=Catch[Map[Function[sigma,Module[{vanishing,live,
        section=(facts && invariantValidity && And@@(domains[#][[1]]<#<domains[#][[2]]&/@variables))/.v->sigma},
      vanishing=Select[references,Function[r,AllTrue[outerScalePieces[r,functions],outerScaleEmptyQ[#/.v->sigma,section]&]]];
      live=Select[Range[Length[terms]],FreeQ[terms[[#]],Alternatives@@vanishing]&];
      If[live==={},Nothing,
        {invariantValidity/.v->sigma,KeyValueMap[outerScaleSide[#2,#1,v,sigma,data,section,support]&,
          GroupBy[live,kernels[[#]]&,terms[[#]]&]]}]]],sides],outerScaleSide];
    If[results===None || MemberQ[results[[All,2]],None,{2}],Continue[]];
    factors=DeleteDuplicates[Cases[Flatten[results[[All,2]],1],{Except[0],_,part_}:>part]];
    If[Length[factors]>1,Continue[]];
    found=<|"Variables"->Join[DeleteCases[variables,v],momentVariables],"Integrand"->Total[Flatten[results[[All,2]],1][[All,1]]],
      "Validity"->And@@results[[All,1]],"Conditions"->DeleteDuplicates[Join@@Flatten[results[[All,2]],1][[All,2]]],
      "Factor"->If[factors==={},1,First[factors]],
      "Domains"->AssociationThread[momentVariables,ConstantArray[{0,Infinity},Length[momentVariables]]]|>;
    Break[]],
    {v,candidates}];
  found
];
