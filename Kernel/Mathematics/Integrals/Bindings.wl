(* Exact relabelling of free scalar occurrences. Earlier iterators bind later
   bounds but not their own endpoints. Both the in-process integral collector
   and isolated quadrature runner load this same implementation; there is no
   evaluator state here. The replacement coordinates must be fresh. *)
ClearAll[integralRenameBound,integralRenameDeclared,integralSameBoundQ];
integralRenameBound[expression_,rules_List] := Module[
  {head=Head[expression],parts,local=rules,iterators={},bound,replacement,limits,variables,domains={},specifications,options},
  (* Keep unaffected subtrees intact. This also avoids rebuilding large
     analytic coefficients when only a few integration coordinates change. *)
  If[rules==={} || FreeQ[expression,Alternatives@@(Verbatim/@(First/@rules))],Return[expression]];
  (* A subtree without binding constructs is an ordinary simultaneous
     substitution. Keep the scope-aware walk for subtrees with binders. *)
  If[AllTrue[rules,MatchQ[First[#],_Symbol]&] &&
      DisjointQ[First/@rules,{Association,Rule,RuleDelayed}] &&
      FreeQ[expression,_EFTrix`IRDeclaredIntegral|_Function|_Integrate|_Sum|_Product|
        _Limit|_ImplicitRegion|_ForAll|_Exists|_Inactive],Return[expression/.rules]];
  replacement=SelectFirst[rules,First[#]===expression&,None];
  If[replacement=!=None,Return[Last[replacement]]];
  If[AssociationQ[expression],
    Return[Map[integralRenameBound[#,rules]&,expression]]];
  If[AtomQ[expression],Return[expression]];
  parts=List@@expression;
  If[head===EFTrix`IRDeclaredIntegral,
    variables=parts[[1]];
    Do[AppendTo[domains,integralRenameBound[parts[[2,i]],local]];
      local=Select[local,First[#]=!=variables[[i]]&],{i,Length[variables]}];
    Return[EFTrix`IRDeclaredIntegral[variables,domains,integralRenameBound[parts[[3]],local],
      Map[integralRenameBound[#,local]&,parts[[4]]]]]];
  specifications=If[parts==={},{},TakeWhile[Rest[parts],!MatchQ[#,_Rule|_RuleDelayed]&]];
  options=If[parts==={},{},Drop[parts,1+Length[specifications]]];
  If[MemberQ[{Integrate,Sum,Product,Inactive[Integrate],Inactive[Sum],Inactive[Product]},head] &&
      specifications=!={} && AllTrue[specifications,ListQ[#] && Length[#]>0&],
    Do[bound=First[iterator];
      AppendTo[iterators,Prepend[integralRenameBound[Rest[iterator],local],bound]];
      local=Select[local,First[#]=!=bound&],{iterator,specifications}];
    Return[head@@Join[{integralRenameBound[First[parts],local]},iterators,
      integralRenameBound[options,local]]]];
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

(* A route has made no change when only its dummy coordinates were renamed.
   The coordinate pool belongs to this comparison, never to a saved result. *)
integralSameBoundQ[left_,right_] := Module[{pool=<||>,normalize},
  normalize[expression_,depth_] := Module[{key,variables,renamed},
    If[AtomQ[expression],Return[expression]];
    If[Head[expression]===EFTrix`IRDeclaredIntegral,
      key={depth,Length[expression[[1]]]};
      If[!KeyExistsQ[pool,key],AssociateTo[pool,key->
        Table[Unique["integralCoordinate$",{Temporary}],Length[expression[[1]]]]]];
      variables=pool[key];renamed=integralRenameDeclared[expression,variables];
      Return[Map[normalize[#,depth+1]&,renamed]]];
    Map[normalize[#,depth]&,expression]
  ];
  SameQ[normalize[left,0],normalize[right,0]]
];
