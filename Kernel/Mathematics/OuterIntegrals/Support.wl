(* Support of an outer scalar integral over real intervals. Indicator factors
   (HeavisideTheta, Boole, Piecewise with one piece and zero default) and the
   interval domains define the support; Reduce gives its cylindrical cells in
   a requested variable order. On an open cell the validity conditions of the
   integrand hold, every boundary value has a base of fixed sign and so equals
   that power with its boundary phase, and every power with a symbolic
   exponent is split into powers of factors of fixed sign. An integrand
   outside this form is not of this module's form (None). *)
ClearAll[outerSupportSplit,outerSupportInterval,outerSupportCellBounds,outerSupportCells,
  outerSupportBoundary,outerSignOn,outerPowerSplit,outerPositivePowers,$outerSupportLimits];
$outerSupportLimits=<|"Seconds"->120,"Bytes"->2*1024^3|>;

outerSignOn[x_,assumptions_] := Which[TrueQ[Simplify[x>0,assumptions]],1,TrueQ[Simplify[x<0,assumptions]],-1,True,0];

(* Integrand, support condition and validity condition of an integrand; a
   one-piece Piecewise inside a factor is unfolded too. *)
outerSupportSplit[body_,variables_List] := Module[{inner=body,validity=True,support={},kept={},factors,unfold},
  If[Head[inner]===ConditionalExpression,validity=inner[[2]];inner=inner[[1]]];
  unfold[f_] := Which[
    FreeQ[f,Alternatives@@variables],AppendTo[kept,f],
    MatchQ[f,HeavisideTheta[__]],AppendTo[support,And@@Thread[(List@@f)>0]],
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
   are retained as support; a cell of lower coordinate dimension has measure zero. *)
outerSupportCellBounds[cell_,order_List,facts_] := Module[{conjuncts,bounds=<||>,interval,own},
  conjuncts=If[Head[cell]===And,List@@cell,{cell}];
  Do[own=Select[conjuncts,!FreeQ[#,v] && FreeQ[#,Alternatives@@Drop[order,First@FirstPosition[order,v]]]&];
    If[AnyTrue[own,Head[#]===Equal&],Return[Nothing,Module]];
    (* one-sided conditions combine into one interval *)
    interval=outerSupportInterval[#,v]&/@own;
    If[MemberQ[interval,None],Return[None,Module]];
    interval={DeleteCases[interval[[All,1]],-Infinity],DeleteCases[interval[[All,2]],Infinity]};
    If[Length[interval[[1]]]>1 || Length[interval[[2]]]>1,Return[None,Module]];
    interval={If[interval[[1]]==={},-Infinity,First[interval[[1]]]],If[interval[[2]]==={},Infinity,First[interval[[2]]]]};
    AssociateTo[bounds,v->interval],{v,order}];
  <|"Bounds"->bounds,"Condition"->And@@conjuncts|>
];

(* Cells of a support in a variable order, outermost first; {} for an empty
   support, None when a cell is not of interval form. *)
outerSupportCells[condition0_,order_List,facts_] := Module[{condition,relevant,reduced,cells},
  (* The integration coordinates are real; inequations retain their support. *)
  condition=condition0;
  relevant=And@@Select[Flatten[{facts}/.And->List],
    IntersectingQ[analyticExpressionScalarSymbols[#],analyticExpressionScalarSymbols[condition]]&];
  reduced=TimeConstrained[MemoryConstrained[Quiet@Reduce[condition&&relevant&&Element[order,Reals],order],
    $outerSupportLimits["Bytes"],$Aborted],$outerSupportLimits["Seconds"],$Aborted];
  If[reduced===$Aborted || !FreeQ[reduced,Reduce],Return[None]];
  If[reduced===False,Return[{}]];
  reduced=LogicalExpand[reduced];
  cells=outerSupportCellBounds[#,order,facts]&/@If[Head[reduced]===Or,List@@reduced,{reduced}];
  If[MemberQ[cells,None],None,cells]
];

(* The side of the negative real axis is set by Im[I s w]=Re[s w].
   A tangential approach stays on the principal branch. *)
outerSupportBoundary[expression_,assumptions_] := Catch[expression/.
  BoundaryValuePower[b_,p_,s_,w_]:>Switch[outerSignOn[b,assumptions],
    1,b^p,-1,If[IntegerQ[p],b^p,With[{side=outerSignOn[Re[s w],assumptions]},
      Which[side=!=0,(-b)^p Exp[I Pi side p],
        TrueQ[Simplify[Re[s w]==0,assumptions]],b^p,
        True,Throw[None,outerSupportBoundary]]]],
    _,Throw[None,outerSupportBoundary]],outerSupportBoundary];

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
