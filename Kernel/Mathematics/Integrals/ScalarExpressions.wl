(* Scalar integral expressions, free parameters and scope-safe binder operations. *)

(* Integral and boundary-value objects *)
(* Scalar mathematics has ordinary Wolfram arithmetic. An integral records
   its bound coordinates, domains and mathematical measure/continuation data;
   a boundary power denotes lim_(epsilon -> 0+) (base+i sign width epsilon)^power.
   Neither object contains a model declaration or a physical expression tree. *)
ClearAll[ScalarIntegral,BoundaryValuePower,
  scalarRemoveFactorOnce,scalarMergeBindings,scalarSubstituteCoordinates];

BoundaryValuePower[base_,power_,0,_] := base^power;
BoundaryValuePower[base_,power_,_,0] := base^power;
BoundaryValuePower /: Power[BoundaryValuePower[base_,power_,sign_,width_],n_Integer] :=
  BoundaryValuePower[base,n power,sign,width];

scalarRemoveFactorOnce[factors_List,factor_] := Module[{position=FirstPosition[factors,value_/;SameQ[value,factor],None,{1}]},
  If[position===None,factors,Delete[factors,position]]];
(* The product of two ordered Lebesgue integrations: binders and domains are
   concatenated and convergence conditions are joined; the merged integral is
   continued meromorphically from that joint domain. *)
scalarMergeBindings[None,binding_] := binding;
scalarMergeBindings[binding_,None] := binding;
scalarMergeBindings[left_Association,right_Association] := <|
  "Variables"->Join[left["Variables"],right["Variables"]],
  "Domains"->Join[left["Domains"],right["Domains"]],
  "Properties"-><|"ConvergenceConditions"->DeleteDuplicates@Join[
    Lookup[left["Properties"],"ConvergenceConditions",{}],
    Lookup[right["Properties"],"ConvergenceConditions",{}]]|>|>;

(* Indexed is an ordinary vector component. A supplied linear functional
   acts on formal vector polynomials before scalar invariant substitutions. *)
scalarSubstituteCoordinates[expression_,rules_List] := Module[{variables,components,linearRules,body},
  variables=Cases[rules,HoldPattern[Rule[Indexed[v_Symbol,1|{1}],_]]:>v];
  components=If[variables==={},{},DeleteDuplicates@Cases[expression,
    component:Indexed[v_,1|{1}]/;PolynomialQ[v,variables] &&
      AllTrue[First/@CoefficientRules[v,variables],Total[#]<=1&]:>HoldComplete[component],{0,Infinity}]];
  (* Component linearity is an identity in every scope. Build each RHS before
     entering held Function/Integrate bodies, then substitute the declared
     component values only where their vector symbols are free. *)
  linearRules=Map[Function[component,Replace[component,
    HoldComplete[Indexed[v_,index_]]:>With[{
      linear=With[{constant=Expand[v/.Thread[variables->0]]},
        If[constant===0,0,Indexed[constant,index]]+
          Total[(Coefficient[Expand[v],#] Indexed[#,index])&/@variables]]},
      HoldPattern[Indexed[v,index]]->linear]]],components];
  body=expression/.linearRules;
  integralRenameBound[body,rules]
];

ScalarIntegral::usage = "ScalarIntegral[variables,domains,expression,<|\"ConvergenceConditions\"->conditions|>] specifies ordered scalar Lebesgue integrations. Its value is the meromorphic continuation from the domain where the conditions hold. Its integrand is an ordinary Wolfram expression. Stage files store it as Inactive[Integrate][expression,{variable,lower,upper},...,Assumptions->conditions].";
BoundaryValuePower::usage = "BoundaryValuePower[base,power,sign,width] denotes (base + I sign width epsilon)^power at epsilon -> 0 from above. Width and sign remain explicit until the enclosing distributional integral admits the boundary limit. Stage files store (base + I sign width epsilon)^power inside Inactive[Limit][expression,epsilon->0,Direction->\"FromAbove\"] around the enclosing integrals.";

(* Scalar expression structure and completion *)
(* Structural grammar of analytic expressions. The completed-expression
   predicate classifies a returned value as a completed result or an actual
   remainder; it does not repeat or check the calculation. *)

ClearAll[analyticScalarArgumentQ, analyticScalarStructureQ,
  analyticExpressionStructureQ, analyticExpressionArgumentQ, completedFamilyIntegralExpressionQ,
  analyticConditionStructureQ, scalarIntegralPendingQ];

(* Unknown functions have no analytic semantics in this grammar. *)
analyticScalarStructureQ[_Integer | _Rational] := True;
analyticScalarStructureQ[value_Complex] := FreeQ[value, _Real];
analyticScalarStructureQ[value_Symbol] :=
  Context[value] =!= "System`" || NumericQ[value];
analyticScalarStructureQ[Indexed[value_, _Integer|{_Integer}]] := analyticScalarStructureQ[value];
analyticScalarStructureQ[value : (_Plus | _Times | _Power)] :=
  AllTrue[List @@ value, analyticScalarStructureQ];
analyticScalarStructureQ[value : (Root[_Function, _Integer] | AlgebraicNumber[_, _List])] :=
  FreeQ[value, _Real | _Failure | _Missing] && NumericQ[value];
analyticScalarStructureQ[HypergeometricPFQ[a_List, b_List, z_]] :=
  AllTrue[Join[a,b,{z}], analyticScalarStructureQ];
analyticScalarStructureQ[HoldPattern[Piecewise[pieces_List,default_]]] :=
  AllTrue[pieces,MatchQ[#,{_,_}] && analyticScalarStructureQ[#[[1]]] &&
    analyticConditionStructureQ[#[[2]]] &] && analyticScalarStructureQ[default];
analyticScalarStructureQ[Dot[a_,g_,b_]] := AllTrue[{a,g,b},analyticScalarStructureQ];
analyticScalarStructureQ[value_] := With[{head=Head[value]},
  Head[head] === Symbol && Context[head] === "System`" &&
    MemberQ[Attributes[head], NumericFunction] && Length[value] > 0 &&
    AllTrue[List @@ value, analyticScalarArgumentQ]
];
analyticScalarArgumentQ[values_List] := AllTrue[values,analyticScalarArgumentQ];
analyticScalarArgumentQ[value_] := analyticScalarStructureQ[value];

analyticExpressionStructureQ[
  integral : ScalarIntegral[
    variables_List, domains_List, integrand_, properties_Association
  ]
] := Module[{conditions},
  conditions = Lookup[properties, "ConvergenceConditions", {}];
  variables =!= {} && AllTrue[variables, MatchQ[#, _Symbol] &] &&
    AllTrue[Flatten[domains,1], #===Infinity || #===-Infinity || analyticExpressionStructureQ[#]&] &&
    analyticExpressionStructureQ[integrand] &&
    ListQ[conditions] && AllTrue[conditions, analyticConditionStructureQ]
];
analyticExpressionStructureQ[ConditionalExpression[value_, condition_]] :=
  analyticExpressionStructureQ[value] && analyticConditionStructureQ[condition];
analyticExpressionStructureQ[HoldPattern[Inactive[Limit][value_,_Symbol->target_]]] :=
  analyticExpressionStructureQ[value] && analyticExpressionStructureQ[target];
analyticExpressionStructureQ[HoldPattern[Piecewise[pieces_List, default_]]] :=
  AllTrue[pieces, MatchQ[#, {_,_}] && analyticExpressionStructureQ[#[[1]]] &&
    analyticConditionStructureQ[#[[2]]] &] && analyticExpressionStructureQ[default];
analyticExpressionStructureQ[value : (DiracDelta[__] | HeavisideTheta[__])] :=
  AllTrue[List @@ value, analyticExpressionStructureQ];
analyticExpressionStructureQ[value_List] := value =!= {} && AllTrue[value, analyticExpressionStructureQ];
analyticExpressionArgumentQ[values_List] := AllTrue[values, analyticExpressionArgumentQ];
analyticExpressionArgumentQ[value_] := analyticExpressionStructureQ[value];
analyticExpressionStructureQ[value_] := analyticScalarStructureQ[value] || With[{head = Head[value]},
  Head[head] === Symbol && Context[head] === "System`" &&
    MemberQ[Attributes[head], NumericFunction] && Length[value] > 0 &&
    AllTrue[List @@ value, analyticExpressionArgumentQ]];

analyticConditionStructureQ[True] := True;
analyticConditionStructureQ[conditions_List] := AllTrue[conditions, analyticConditionStructureQ];
analyticConditionStructureQ[condition : (And | Or | Not)[__]] :=
  AllTrue[List @@ condition, analyticConditionStructureQ];
analyticConditionStructureQ[condition : (Equal | Unequal | Less | LessEqual | Greater | GreaterEqual)[__]] := AllTrue[List @@ condition, analyticExpressionStructureQ];
analyticConditionStructureQ[HoldPattern[Inequality[arguments__]]] := With[{parts = {arguments}},
  OddQ[Length[parts]] && Length[parts] >= 3 &&
    AllTrue[parts[[1 ;; ;; 2]], analyticExpressionStructureQ] &&
    AllTrue[parts[[2 ;; ;; 2]], MemberQ[{Equal, Unequal, Less, LessEqual, Greater, GreaterEqual}, #] &]];
analyticConditionStructureQ[Element[value_, domain : (Reals | Complexes | Integers | Rationals)]] :=
  AllTrue[If[Head[value] === Alternatives, List @@ value, {value}], analyticExpressionStructureQ];
analyticConditionStructureQ[_] := False;

(* A declared integral is a valid analytic representation for an actual
   remainder, but it is not a completed family-integral value. Keep this
   semantic boundary stricter than the shared expression grammar. *)
completedFamilyIntegralExpressionQ[expression_] :=
  analyticExpressionStructureQ[expression] &&
    FreeQ[HoldComplete[expression], _ScalarIntegral |
      _Integrate | _Sum | _Inactive | _DSolve | _DSolveValue |
      _DifferentialRoot | _InterpolatingFunction | _SeriesData | _C |
      _Missing | _Failure | $Failed | $Aborted | Undefined | Indeterminate |
      _DirectedInfinity];

(* An integral is still to be done unless it is a regular integral of an
   exact decomposition, RegularFactor[ScalarIntegral[...]], whose Taylor
   coefficients the ordered limits integrate. *)
scalarIntegralPendingQ[expression_] := !FreeQ[expression/.RegularFactor[_ScalarIntegral]->1,_ScalarIntegral];

(* Free parameters and analytic context *)
(* Free parameters of native mathematical values and ordered integral binders. *)
ClearAll[analyticExpressionScalarSymbols,scalarAnalyticContext,mergeAnalyticContexts];
scalarAnalyticContext[] := <|"Parameters"->{},"Definitions"->{},"Conditions"->{},"BranchConventions"->{}|>;
analyticExpressionScalarSymbols[ScalarIntegral[variables_List,domains_List,body_,properties_Association]] := Module[
  {bound={},free={}},
  Do[free=Union[free,Complement[analyticExpressionScalarSymbols[domains[[i]]],bound]];
    AppendTo[bound,variables[[i]]],{i,Length[variables]}];
  Union[free,Complement[analyticExpressionScalarSymbols[{body,Lookup[properties,"ConvergenceConditions",{}]}],variables]]
];

analyticExpressionScalarSymbols[HoldPattern[Function[variables_,body_]]] :=
  Complement[analyticExpressionScalarSymbols[body],
    Cases[HoldComplete[variables], symbol_Symbol /;
      Context[Unevaluated[symbol]] =!= "System`" :> Unevaluated[symbol],
      {0,Infinity}]];
analyticExpressionScalarSymbols[HoldPattern[Function[body_]]] := analyticExpressionScalarSymbols[body];
analyticExpressionScalarSymbols[HoldPattern[Inactive[Limit][body_,variable_Symbol->target_]]] :=
  Union[Complement[analyticExpressionScalarSymbols[body],{variable}],
    analyticExpressionScalarSymbols[target]];
analyticExpressionScalarSymbols[expression_] /;
    MemberQ[{Integrate,Sum,Product,Inactive[Integrate],Inactive[Sum],Inactive[Product]},Head[expression]] &&
      MatchQ[Rest[List@@expression],{{_Symbol,__}..}] := Module[{bound={},free={},iterators=Rest[List@@expression]},
  Do[free=Union[free,Complement[analyticExpressionScalarSymbols[Rest[iterator]],bound]];
    AppendTo[bound,First[iterator]],{iterator,iterators}];
  Union[free,Complement[analyticExpressionScalarSymbols[First[expression]],bound]]
];
analyticExpressionScalarSymbols[(ForAll|Exists)[variables_,statements__]] :=
  Complement[analyticExpressionScalarSymbols[{statements}],Flatten[{variables}]];
analyticExpressionScalarSymbols[value_Symbol] := If[Context[value] === "System`", {}, {value}];
analyticExpressionScalarSymbols[value_Association] := Union@@(analyticExpressionScalarSymbols/@Values[value]);
analyticExpressionScalarSymbols[_?AtomQ] := {};
analyticExpressionScalarSymbols[value_] := Union@@(analyticExpressionScalarSymbols /@ (List@@value));

(* The merged conditions record the joint domain of the supplied values. *)
mergeAnalyticContexts[contexts_List] := Module[{merged,condition},
  merged=AssociationMap[DeleteDuplicates[Flatten[Lookup[contexts,#],1]]&,
    {"Parameters","Definitions","Conditions","BranchConventions"}];
  condition=analyticDomainCondition[merged["Conditions"]];
  Append[merged,"Conditions"->analyticConditionList[condition]]
];

(* Scope-safe substitution and binder renaming *)
(* Exact relabelling of free scalar occurrences. Earlier iterators bind later
   bounds but not their own endpoints. Both the in-process integral collector
   and isolated master runner load this same implementation. Local binders
   are renamed when they would capture a free symbol in a replacement. *)
ClearAll[integralRenameBound,integralRenameDeclared,integralFreeRules,integralBinderRules,integralCanonicalBound];
integralFreeRules[rules_List,bound_List] :=
  Select[rules,FreeQ[First[#],Alternatives@@bound]&];
integralBinderRules[rules_List,bound_List] := Module[{local,conflicts,renames},
  local=integralFreeRules[rules,bound];
  conflicts=Select[bound,Function[v,AnyTrue[local,!FreeQ[Last[#],v]&]]];
  renames=Thread[conflicts->Table[executionSymbol["coordinate"],Length[conflicts]]];
  {Join[local,renames],bound/.renames}
];
integralRenameBound[expression_,rules_List] := Module[
  {head=Head[expression],parts,local=rules,iterators={},bound,replacement,limits,variables,domains={},specifications,options,scope},
  (* Keep unaffected subtrees intact. This also avoids rebuilding large
     analytic coefficients when only a few integration coordinates change. *)
  If[rules==={} || FreeQ[expression,Alternatives@@(Verbatim/@(First/@rules))],Return[expression]];
  (* A subtree without binding constructs is an ordinary simultaneous
     substitution of the literal left sides, symbols or compound coordinates
     alike. Keep the scope-aware walk for subtrees with binders. *)
  If[DisjointQ[First/@rules,{Association,Rule,RuleDelayed}] &&
      FreeQ[expression,_ScalarIntegral|_Function|_Integrate|_Sum|_Product|
        _Limit|_ImplicitRegion|_ForAll|_Exists|_Inactive],
    Return[expression/.(MapAt[Verbatim,#,1]&/@rules)]];
  replacement=SelectFirst[rules,First[#]===expression&,None];
  If[replacement=!=None,Return[Last[replacement]]];
  If[AssociationQ[expression],
    Return[Map[integralRenameBound[#,rules]&,expression]]];
  If[AtomQ[expression],Return[expression]];
  parts=List@@expression;
  If[head===ScalarIntegral,
    variables=parts[[1]];
    Do[AppendTo[domains,integralRenameBound[parts[[2,i]],local]];
      {local,scope}=integralBinderRules[local,{variables[[i]]}];
      variables[[i]]=First[scope],{i,Length[variables]}];
    Return[ScalarIntegral[variables,domains,integralRenameBound[parts[[3]],local],
      Map[integralRenameBound[#,local]&,parts[[4]]]]]];
  specifications=If[parts==={},{},TakeWhile[Rest[parts],!MatchQ[#,_Rule|_RuleDelayed]&]];
  options=If[parts==={},{},Drop[parts,1+Length[specifications]]];
  If[MemberQ[{Integrate,Sum,Product,Inactive[Integrate],Inactive[Sum],Inactive[Product]},head] &&
      specifications=!={} && AllTrue[specifications,ListQ[#] && Length[#]>0&],
    Do[bound=First[iterator];
      scope=integralRenameBound[Rest[iterator],local];
      {local,variables}=integralBinderRules[local,{bound}];
      AppendTo[iterators,Prepend[scope,First[variables]]],{iterator,specifications}];
    Return[head@@Join[{integralRenameBound[First[parts],local]},iterators,
      integralRenameBound[options,local]]]];
  If[MemberQ[{Integrate,Inactive[Integrate]},head] && Length[parts]>=2 &&
      MatchQ[parts[[2]],Element[_Symbol|{__Symbol},_]],
    variables=Flatten[{parts[[2,1]]}];{local,bound}=integralBinderRules[local,variables];
    Return[head@@Join[{integralRenameBound[parts[[1]],local],
      Element[If[ListQ[parts[[2,1]]],bound,First[bound]],integralRenameBound[parts[[2,2]],rules]]},
      integralRenameBound[#,local]&/@Drop[parts,2]]]];
  If[MemberQ[{Limit,Inactive[Limit]},head] && Length[parts]>=2 &&
      (MatchQ[parts[[2]],_Rule] || MatchQ[parts[[2]],{__Rule}]),
    limits=If[Head[parts[[2]]]===Rule,{parts[[2]]},parts[[2]]];
    bound=Flatten[First/@limits];{local,variables}=integralBinderRules[local,bound];
    limits=(With[{v=First[#]/.Thread[bound->variables],
        target=integralRenameBound[Last[#],rules]},v->target])&/@limits;
    Return[head@@Join[{integralRenameBound[parts[[1]],local],
      If[Head[parts[[2]]]===Rule,First[limits],limits]},integralRenameBound[Drop[parts,2],rules]]]];
  If[MemberQ[{Function,Inactive[Function]},head] && Length[parts]>=2 &&
      (MatchQ[First[parts],_Symbol] || MatchQ[First[parts],{___Symbol}]),
    bound=Flatten[{First[parts]}];{local,variables}=integralBinderRules[local,bound];
    Return[With[{v=If[ListQ[First[parts]],variables,First[variables]],
        body=integralRenameBound[parts[[2]],local]},
      ReplacePart[expression,{1->v,2->body}]]]];
  If[MemberQ[{Integrate,Sum,Product,Inactive[Integrate],Inactive[Sum],Inactive[Product]},head] &&
      Length[parts]>=2 && MatchQ[parts[[2]],_Symbol],
    bound=parts[[2]];{local,variables}=integralBinderRules[local,{bound}];
    Return[With[{v=First[variables],body=integralRenameBound[First[parts],local]},
      ReplacePart[expression,{1->body,2->v}]]]];
  If[head===ImplicitRegion && Length[parts]===2 && MatchQ[parts[[2]],{___Symbol}],
    {local,variables}=integralBinderRules[local,parts[[2]]];
    Return[With[{v=variables,e=integralRenameBound[parts[[1]],local]},ImplicitRegion[e,v]]]];
  If[MemberQ[{ForAll,Exists},head] && MemberQ[{2,3},Length[parts]],
    bound=Flatten[{First[parts]}];{local,variables}=integralBinderRules[local,bound];
    Return[head@@Prepend[integralRenameBound[#,local]&/@Rest[parts],
      If[ListQ[First[parts]],variables,First[variables]]]]];
  integralRenameBound[head,rules]@@(integralRenameBound[#,rules]&/@parts)
];
integralRenameDeclared[integral_ScalarIntegral,variables_List] := Module[
  {rules={},domains={}},
  Do[AppendTo[domains,integralRenameBound[integral[[2,i]],rules]];
    AppendTo[rules,integral[[1,i]]->variables[[i]]],{i,Length[variables]}];
  ScalarIntegral[variables,domains,integralRenameBound[integral[[3]],rules],
    Map[integralRenameBound[#,rules]&,integral[[4]]]]
];

(* Alpha identity of ordered integrals. Rename one binder at a time using
   the same capture-avoiding substitution as mathematical input handling;
   a nested binder may shadow an outer one and retains its own scope. *)
integralCanonicalBound[e_] := Module[{go,free=analyticExpressionScalarSymbols[e],coordinate},
 WithCleanup[
  coordinate[n_] := Select[Table[Symbol["EFTrix`IntegralCoordinates`x"<>ToString[k]],
    {k,n+Length[free]}],!MemberQ[free,#]&][[n]];
  go[q_ScalarIntegral,n_] := With[{renamed=integralRenameDeclared[q,coordinate/@Range[n+1,n+Length[q[[1]]]]]},
    ReplacePart[renamed,3->go[renamed[[3]],n+Length[q[[1]]]]]];
  go[q_,n_] := If[AtomQ[q],q,Map[go[#,n]&,q]];
  go[e,0],Clear[go,coordinate]]
];
