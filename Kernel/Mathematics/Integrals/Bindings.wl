(* Exact relabelling of free scalar occurrences. Earlier iterators bind later
   bounds but not their own endpoints. Both the in-process integral collector
   and isolated quadrature runner load this same implementation; there is no
   evaluator state here. The replacement coordinates must be fresh. *)
ClearAll[integralRenameBound,integralRenameDeclared];
integralRenameBound[expression_,rules_List] := Module[
  {head=Head[expression],parts,local=rules,iterators={},bound,replacement,limits,variables,domains={}},
  replacement=SelectFirst[rules,First[#]===expression&,None];
  If[replacement=!=None,Return[Last[replacement]]];
  If[AtomQ[expression],Return[expression]];
  parts=List@@expression;
  If[head===EFTrix`IRDeclaredIntegral,
    variables=parts[[1]];
    Do[AppendTo[domains,integralRenameBound[parts[[2,i]],local]];
      local=Select[local,First[#]=!=variables[[i]]&],{i,Length[variables]}];
    Return[EFTrix`IRDeclaredIntegral[variables,domains,integralRenameBound[parts[[3]],local],
      Map[integralRenameBound[#,local]&,parts[[4]]]]]];
  If[MemberQ[{Integrate,Sum,Product,Inactive[Integrate],Inactive[Sum],Inactive[Product]},head] &&
      Length[parts]>1 && AllTrue[Rest[parts],ListQ[#] && Length[#]>0&],
    Do[bound=First[iterator];
      AppendTo[iterators,Prepend[integralRenameBound[Rest[iterator],local],bound]];
      local=Select[local,First[#]=!=bound&],{iterator,Rest[parts]}];
    Return[head@@Prepend[iterators,integralRenameBound[First[parts],local]]]];
  If[MemberQ[{Integrate,Inactive[Integrate]},head] && Length[parts]>=2 &&
      MatchQ[parts[[2]],Element[{__Symbol},_]],
    variables=parts[[2,1]];local=Select[local,!MemberQ[variables,First[#]]&];
    Return[head@@Join[{integralRenameBound[parts[[1]],local],
      Element[variables,integralRenameBound[parts[[2,2]],rules]]},
      integralRenameBound[#,rules]&/@Drop[parts,2]]]];
  If[MemberQ[{Limit,Inactive[Limit]},head] && Length[parts]>=2 &&
      (MatchQ[parts[[2]],_Rule] || MatchQ[parts[[2]],{__Rule}]),
    limits=If[Head[parts[[2]]]===Rule,{parts[[2]]},parts[[2]]];
    bound=Flatten[First/@limits];local=Select[local,!MemberQ[bound,First[#]]&];
    limits=(First[#]->integralRenameBound[Last[#],rules])&/@limits;
    Return[head@@Join[{integralRenameBound[parts[[1]],local],
      If[Head[parts[[2]]]===Rule,First[limits],limits]},integralRenameBound[Drop[parts,2],rules]]]];
  If[head===Function && Length[parts]>=2 &&
      (MatchQ[First[parts],_Symbol] || MatchQ[First[parts],{___Symbol}]),
    bound=Flatten[{First[parts]}];local=Select[local,!MemberQ[bound,First[#]]&];
    Return[ReplacePart[expression,2->integralRenameBound[parts[[2]],local]]]];
  If[MemberQ[{Integrate,Sum,Product,Inactive[Integrate],Inactive[Sum],Inactive[Product]},head] &&
      Length[parts]>=2 && MatchQ[parts[[2]],_Symbol],
    bound=parts[[2]];local=Select[local,First[#]=!=bound&];
    Return[ReplacePart[expression,1->integralRenameBound[First[parts],local]]]];
  If[head===ImplicitRegion && Length[parts]===2 && MatchQ[parts[[2]],{___Symbol}],
    local=Select[local,!MemberQ[parts[[2]],First[#]]&];
    Return[With[{v=parts[[2]],e=integralRenameBound[parts[[1]],local]},ImplicitRegion[e,v]]]];
  If[MemberQ[{ForAll,Exists},head] && MemberQ[{2,3},Length[parts]],
    bound=Flatten[{First[parts]}];local=Select[local,!MemberQ[bound,First[#]]&];
    Return[head@@Prepend[integralRenameBound[#,local]&/@Rest[parts],First[parts]]]];
  integralRenameBound[head,rules]@@(integralRenameBound[#,rules]&/@parts)
];
integralRenameDeclared[integral_EFTrix`IRDeclaredIntegral,variables_List] := Module[
  {rules={},domains={}},
  Do[AppendTo[domains,integralRenameBound[integral[[2,i]],rules]];
    AppendTo[rules,integral[[1,i]]->variables[[i]]],{i,Length[variables]}];
  EFTrix`IRDeclaredIntegral[variables,domains,integralRenameBound[integral[[3]],rules],
    Map[integralRenameBound[#,rules]&,integral[[4]]]]
];
