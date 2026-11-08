(* Support of an outer scalar integral over real intervals. Indicator factors
   (HeavisideTheta, Boole, Piecewise with one piece and zero default) and the
   interval domains define the support; Reduce gives its cylindrical cells in
   a requested variable order. On an open cell the validity conditions of the
   integrand hold, every boundary value has a base of fixed sign and so equals
   that power with its boundary phase, and every power with a symbolic
   exponent is split into powers of factors of fixed sign. An integrand
   outside this form is not of this module's form (None). *)
ClearAll[outerSupportSplit,outerSupportInterval,outerSupportCellBounds,outerSupportCells,
  outerSupportBoundary,outerSignOn,outerPowerSplit,outerPositivePowers,
  outerScaleEmptyQ,outerCoefficientsSign,outerPolynomialSign,outerZeroMeasureQ,outerValidityOn,outerPowerAlgebraicQ];

(* Sums and products of powers of rational expressions, including nested
   powers whose branches may simplify on a real interval. Functions of the
   integration variable are a different one-dimensional form. *)
outerPowerAlgebraicQ[e_,v_] := Which[
  FreeQ[e,v] || e===v,True,
  MemberQ[{Plus,Times},Head[e]],AllTrue[List@@e,outerPowerAlgebraicQ[#,v]&],
  Head[e]===Power && FreeQ[e[[2]],v],outerPowerAlgebraicQ[e[[1]],v],
  True,False];

(* A polynomial coefficient proof is shared by sign and zero decisions.
   A rational function has the product of its numerator and denominator
   signs away from their zeros; otherwise keep the full sign decision. *)
outerSignOn[x_,assumptions_] := Module[{r,signs,sign},
  sign[p_] := With[{s=If[NumberQ[p],Sign[p],outerPolynomialSign[p,assumptions,True]]},
    If[MemberQ[{-1,1},s],s,
      Which[TrueQ[Simplify[p>0,assumptions]],1,TrueQ[Simplify[p<0,assumptions]],-1,True,0]]];
  If[!AtomQ[x],
    r=Together[x];
    signs=sign/@{Numerator[r],Denominator[r]};
    If[AllTrue[signs,MemberQ[{-1,1},#]&],Return[Times@@signs]]];
  Which[TrueQ[Simplify[x>0,assumptions]],1,TrueQ[Simplify[x<0,assumptions]],-1,True,0]
];

outerScaleEmptyQ[condition_,facts_] := With[{relevant=And@@Select[Flatten[{facts}/.And->List],
    IntersectingQ[analyticExpressionScalarSymbols[#],analyticExpressionScalarSymbols[condition]]&]},
  With[{problem=condition && relevant},Which[
    problem===False,True,problem===True,False,
    True,Quiet[FindInstance[problem,analyticExpressionScalarSymbols[problem],Reals]]==={}]]];

(* The strict sign of coefficients on a support, or 0 when undecided. Establish the simpler
   coefficients first. A nonzero polynomial that is a nonnegative linear
   combination of already established polynomials has their strict sign;
   that linear feasibility problem needs no support variables. Only the
   remaining coefficients require a real sign decision on the support. *)
outerCoefficientsSign[coefficients_List,support_,facts_] := Module[
  {cs=SortBy[DeleteCases[coefficients,0],LeafCount],variables,polynomials,monomials,vectors=None,known={},sign},
  If[cs==={},Return[0]];
  variables=analyticExpressionScalarSymbols[cs];
  (* An empty real counterexample set proves a sign only for real
     coefficients. Do not implicitly specialize free complex parameters. *)
  If[!TrueQ[Refine[And@@(Element[#,Reals]&/@variables),support && facts]],Return[0]];
  If[!If[variables==={},AllTrue[cs,TrueQ[Element[#,Reals]]&],
      AllTrue[cs,PolynomialQ[#,variables] &&
        AllTrue[Last/@CoefficientRules[#,variables],TrueQ[Element[#,Reals]]&]&]] &&
      !TrueQ[Refine[And@@(Element[#,Reals]&/@cs),support && facts]],Return[0]];
  sign=Which[outerScaleEmptyQ[First[cs]<=0 && support,facts],1,
    outerScaleEmptyQ[First[cs]>=0 && support,facts],-1,True,0];
  If[sign===0,Return[0]];
  If[variables=!={} && AllTrue[cs,PolynomialQ[#,variables]&],
    polynomials=Association[CoefficientRules[#,variables]]&/@cs;
    monomials=Union@@(Keys/@polynomials);
    vectors=Table[Lookup[p,Key[m],0],{p,polynomials},{m,monomials}]];
  known={1};
  Do[If[vectors=!=None && With[{weights=Table[Unique["weight"],Length[known]]},
      MatchQ[FindInstance[And@@Join[Thread[weights.vectors[[known]]==vectors[[i]]],Thread[weights>=0]],
        weights,Reals],{{__Rule}..}]],Continue[]];
    If[!outerScaleEmptyQ[sign cs[[i]]<=0 && support,facts],Return[0,Module]];
    AppendTo[known,i],{i,2,Length[cs]}];
  sign
];

(* A polynomial in independent positive coordinates has one strict sign when
   every nonzero coefficient is strictly of one sign on the remaining
   support. This exact sufficient criterion removes those coordinates
   from the real decision problem. Otherwise return 0. The bounds are read from the mathematical condition,
   without specializing any parameter. *)
outerPolynomialSign[p_,condition_,facts_] := Module[{clauses,symbols,positive,support,coefficients},
  clauses=If[Head[condition]===And,List@@condition,{condition}];
  symbols=FixedPoint[Function[ss,Union[ss,analyticExpressionScalarSymbols[
    Select[clauses,IntersectingQ[analyticExpressionScalarSymbols[#],ss]&]]]],analyticExpressionScalarSymbols[p]];
  clauses=Select[clauses,IntersectingQ[analyticExpressionScalarSymbols[#],symbols]&];
  positive=Select[analyticExpressionScalarSymbols[p],Function[v,
    With[{own=Select[clauses,!FreeQ[#,v] && !MatchQ[#,Element[_,Reals]]&]},own=!={} &&
      AllTrue[own,outerSupportInterval[#,v]==={0,Infinity}&]]]];
  If[positive==={} || !PolynomialQ[p,positive],Return[0]];
  support=And@@Select[clauses,FreeQ[#,Alternatives@@positive]&];
  coefficients=DeleteDuplicates[Last/@CoefficientRules[p,positive]];
  outerCoefficientsSign[coefficients,support,facts]
];

(* The zero set of a nonzero polynomial has measure zero. A rational
   inequation only removes such sets when neither numerator nor denominator
   can vanish identically at an allowed parameter point. Parameter-only
   restrictions remain validity conditions. *)
outerZeroMeasureQ[e_,variables_List,facts_] := With[{r=Together[e]},
  AllTrue[{Numerator[r],Denominator[r]},Function[p,PolynomialQ[p,variables] &&
    TrueQ[Simplify[Or@@(#!=0&/@Last/@CoefficientRules[p,variables]),facts]]]]];
outerValidityOn[condition_,variables_List,facts_] := Simplify[condition/.
  (HoldPattern[Unequal[a_,b_]]/;!FreeQ[a-b,Alternatives@@variables] &&
    outerZeroMeasureQ[a-b,variables,facts]):>True,facts];

(* Integrand, support condition and validity condition of an integrand; a
   one-piece Piecewise inside a factor is unfolded too. *)
outerSupportSplit[body_,variables_List] := Module[{inner=body,validity=True,support={},kept={},factors,unfold},
  If[Head[inner]===ConditionalExpression,validity=inner[[2]];inner=inner[[1]]];
  unfold[f_] := Which[
    FreeQ[f,Alternatives@@variables],AppendTo[kept,f],
    MatchQ[f,HeavisideTheta[_]],AppendTo[support,f[[1]]>0],
    MatchQ[f,Boole[_]],AppendTo[support,f[[1]]],
    MatchQ[f,HoldPattern[Piecewise][{{_,_}},0]],AppendTo[support,f[[1,1,2]]];
      Scan[unfold,If[Head[f[[1,1,1]]]===Times,List@@f[[1,1,1]],{f[[1,1,1]]}]],
    MatchQ[f,ConditionalExpression[_,_]],validity=validity&&f[[2]];unfold[f[[1]]],
    True,AppendTo[kept,f]];
  factors=If[Head[inner]===Times,List@@inner,{inner}];
  Scan[unfold,factors];
  kept=Times@@kept;
  If[!FreeQ[kept,(HeavisideTheta|Boole|Piecewise|ConditionalExpression|UnitStep|DiracDelta)[x___]/;
      !FreeQ[{x},Alternatives@@variables]],Return[None]];
  <|"Integrand"->kept,"Support"->And@@support,"Validity"->validity|>
];

outerSupportInterval[condition_,v_] := Replace[condition,{
  HoldPattern[Inequality[l_,Less|LessEqual,v,Less|LessEqual,u_]]:>{l,u},
  HoldPattern[Inequality[u_,Greater|GreaterEqual,v,Greater|GreaterEqual,l_]]:>{l,u},
  HoldPattern[(Less|LessEqual)[l_,v,u_]]:>{l,u},HoldPattern[(Greater|GreaterEqual)[u_,v,l_]]:>{l,u},
  HoldPattern[(Less|LessEqual)[l_,v]]:>{l,Infinity},HoldPattern[(Less|LessEqual)[v,u_]]:>{-Infinity,u},
  HoldPattern[(Greater|GreaterEqual)[v,l_]]:>{l,Infinity},HoldPattern[(Greater|GreaterEqual)[u_,v]]:>{-Infinity,u},
  _->None}];

(* One cylindrical cell: an interval for every variable, whose endpoints
   depend only on the variables before it. Parameter conditions of the cell
   must follow from the facts; a cell of lower dimension has measure zero. *)
outerSupportCellBounds[cell_,order_List,facts_] := Module[{conjuncts,bounds=<||>,interval,own},
  conjuncts=If[Head[cell]===And,List@@cell,{cell}];
  If[!AllTrue[Select[conjuncts,FreeQ[#,Alternatives@@order]&],TrueQ[Simplify[#,facts]]&],Return[None]];
  Do[own=Select[conjuncts,!FreeQ[#,v] && FreeQ[#,Alternatives@@Drop[order,First@FirstPosition[order,v]]]&];
    If[MemberQ[own,Equal[___]],Return[Nothing,Module]];
    (* one-sided conditions combine into one interval *)
    interval=outerSupportInterval[#,v]&/@own;
    If[MemberQ[interval,None],Return[None,Module]];
    interval={DeleteCases[interval[[All,1]],-Infinity],DeleteCases[interval[[All,2]],Infinity]};
    If[Length[interval[[1]]]>1 || Length[interval[[2]]]>1,Return[None,Module]];
    interval={If[interval[[1]]==={},-Infinity,First[interval[[1]]]],If[interval[[2]]==={},Infinity,First[interval[[2]]]]};
    AssociateTo[bounds,v->interval],{v,order}];
  <|"Bounds"->bounds,"Condition"->And@@Select[conjuncts,!FreeQ[#,Alternatives@@order]&]|>
];

(* Cells of a support in a variable order, outermost first; {} for an empty
   support, None when a cell is not of interval form. *)
outerSupportCells[condition0_,order_List,facts_] := Module[{condition,relevant,reduced,cells},
  (* inequations and real domains exclude sets of measure zero *)
  condition=condition0/.{Element[_,Reals]->True,_Unequal->True};
  relevant=And@@Select[Flatten[{facts/.{Element[_,Reals]->True,_Unequal->True}}/.And->List],
    IntersectingQ[analyticExpressionScalarSymbols[#],analyticExpressionScalarSymbols[condition]]&];
  reduced=Quiet@Reduce[condition&&relevant,order,Reals];
  If[!FreeQ[reduced,Reduce],Return[None]];
  If[reduced===False,Return[{}]];
  reduced=LogicalExpand[reduced];
  (* a disjunct with an equation is of measure zero *)
  cells=outerSupportCellBounds[#,order,facts]&/@Select[If[Head[reduced]===Or,List@@reduced,{reduced}],FreeQ[#,Equal]&];
  If[MemberQ[cells,None],None,cells]
];

(* (b+I s w epsilon)^p with b of fixed sign on the cell: b^p for b>0,
   (-b)^p Exp[I Pi s p] for b<0. *)
outerSupportBoundary[expression_,assumptions_] := Catch[expression/.
  BoundaryValuePower[b_,p_,s_,_]:>Switch[outerSignOn[b,assumptions],
    1,b^p,-1,(-b)^p Exp[I Pi s p],_,Throw[None,outerSupportBoundary]],outerSupportBoundary];

(* b^e for symbolic e with b = c prod f_i^k_i of factors of fixed sign:
   |c|^e prod (sign_i f_i)^(k_i e) when b > 0, with Exp[I Pi e] when b < 0
   (principal branch). A power of a positive real power is one power. *)
outerPowerSplit[b_,e_,assumptions_] := Module[{sign,list,content,factors,signs},
  sign=outerSignOn[b,assumptions];
  If[sign===0,Return[Power[b,e]]];
  list=FactorList[Together[sign b]];
  content=Times@@Power@@@Select[list,FreeQ[#[[1]],_Symbol]&];
  factors=Select[list,!FreeQ[#[[1]],_Symbol]&];
  signs=outerSignOn[#[[1]],assumptions]&/@factors;
  If[MemberQ[signs,0],Return[Power[b,e]]];
  content=content Times@@MapThread[#1^#2[[2]]&,{signs,factors}];
  If[!TrueQ[content>0],Return[Power[b,e]]];
  content^e Times@@MapThread[(#1 #2[[1]])^(#2[[2]] e)&,{signs,factors}] If[sign===-1,Exp[I Pi e],1]
];
outerPositivePowers[expression_,assumptions_] := expression//.{
  Power[Power[b_,e1_],e2_]/;!IntegerQ[e2] && TrueQ[Simplify[Element[e1,Reals],assumptions]] &&
    outerSignOn[b,assumptions]===1:>Power[b,e1 e2],
  Power[b_,e_]/;!IntegerQ[e] && !FreeQ[b,_Symbol] && !MatchQ[b,_Symbol]:>
    With[{split=outerPowerSplit[b,e,assumptions]},split/;!SameQ[split,Power[b,e]]]};
