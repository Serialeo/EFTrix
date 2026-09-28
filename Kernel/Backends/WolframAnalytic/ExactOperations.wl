(* Native residual integrals and sums share one explicit evaluator per owned
   analytic request. A native operation may return a smaller expression still
   containing integrals or sums; consume that actual expression, not the
   original family again. Exact active keys prevent recursive resubmission.
   All generated conditions and the original iterator order are retained. *)
ClearAll[analyticOperationData,analyticIteratorScope,analyticWithExactOperations,
  analyticIntegrate];

analyticOperationData[operation_,variables_List] := Module[
  {parts=List@@operation,iterators,options,rules={},mapped={},bound,iterator},
  iterators=TakeWhile[Rest[parts],!MatchQ[#,_Rule|_RuleDelayed]&];
  options=Drop[parts,1+Length[iterators]];
  If[Length[iterators]=!=Length[variables] ||
      !AllTrue[options,MatchQ[#,_Rule|_RuleDelayed]&],Return[None]];
  Do[
    iterator=iterators[[i]];
    If[ListQ[iterator],
      If[Length[iterator]<2 ||
          (Head[operation]===Inactive[Sum] && Length[iterator]>4),Return[None,Module]];
      bound=First[iterator];
      AppendTo[mapped,Prepend[integralRenameBound[Rest[iterator],rules],variables[[i]]]],
      bound=iterator;AppendTo[mapped,variables[[i]]]];
    rules=Append[Select[rules,First[#]=!=bound&],bound->variables[[i]]],
    {i,Length[iterators]}];
  {integralRenameBound[First[parts],rules],mapped,integralRenameBound[options,rules]}
];

(* These assumptions are used only while evaluating nested operations. They
   describe the actual outer iterator, not an extra restriction on its domain.
   Ambient assumptions about a same-named free parameter are never renamed. *)
analyticIteratorScope[kind_,iterators_List,assumptions_,expression_] := Module[
  {scope=True,closed,variable,lower,upper,step,real},
  closed=!FreeQ[expression,_DiracDelta|_Derivative];
  Do[
    If[!ListQ[iterator] || Length[iterator]<3 ||
        (kind===Integrate && Length[iterator]=!=3),Continue[]];
    {variable,lower,upper}=Take[iterator,3];
    real=And@@(If[MemberQ[{Infinity,-Infinity},#],True,Element[#,Reals]]&/@{lower,upper});
    If[!TrueQ[Refine[real,assumptions&&scope]],Continue[]];
    If[kind===Integrate,
      scope=scope&&If[closed,
        (lower<=variable<=upper || upper<=variable<=lower),
        (lower<variable<upper || upper<variable<lower)],
      step=If[Length[iterator]===4,iterator[[4]],1];
      If[TrueQ[Refine[step>0 && lower<=upper,assumptions&&scope]],
        scope=scope&&lower<=variable<=upper;
        If[FreeQ[lower,_DirectedInfinity],scope=scope&&Element[(variable-lower)/step,Integers],
          If[step===1,scope=scope&&Element[variable,Integers]]],
        If[TrueQ[Refine[step<0 && upper<=lower,assumptions&&scope]],
          scope=scope&&upper<=variable<=lower;
          If[FreeQ[lower,_DirectedInfinity],scope=scope&&Element[(variable-lower)/step,Integers]]]]],
    {iterator,iterators}];
  scope
];

analyticWithExactOperations[body_Function] := Module[
  {cache=<||>,coordinates=<||>,active=<||>,nativeCache=<||>,nativeActive=<||>,
   resolve,walk,evaluate,integrate,fail,tag},
  tag=Unique["exactOperationFailure$",{Temporary}];
  fail[value_] := Module[{failure},
    If[FailureQ[value],Throw[value,tag]];
    failure=FirstCase[value,item_Failure:>item,None,{0,Infinity}];
    If[FailureQ[failure],Throw[failure,tag]];
    If[!FreeQ[value,$Failed|$Aborted],Throw[Failure["AnalyticOperationFailed",<||>],tag]]
  ];
  (* Memoize the actual native kernel after inner operations and linear
     factors have been resolved. Distinct outer expressions may submit the
     same mathematical integral. All caches are local to this request. *)
  integrate[expression_,variables_,domains_,conditions_,options_,callback_] := Module[
    {factors,coefficient,kernel,key,pending,value},
    factors=If[Head[expression]===Times,List@@expression,{expression}];
    coefficient=Times@@Select[factors,FreeQ[#,Alternatives@@variables]&];
    kernel=Times@@Select[factors,!FreeQ[#,Alternatives@@variables]&];
    key=With[{e=kernel,v=variables,d=domains,a=conditions,o=options},HoldComplete[e,v,d,a,o]];
    pending=With[{e=kernel,its=MapThread[Prepend[#2,#1]&,{variables,domains}],a=conditions,o=options},
      Inactive[Integrate][e,Sequence@@its,Assumptions->a,GenerateConditions->True,Sequence@@o]];
    If[KeyExistsQ[nativeCache,key],Return[coefficient nativeCache[key]]];
    If[KeyExistsQ[nativeActive,key],Return[coefficient pending]];
    AssociateTo[nativeActive,key->True];
    value=WithCleanup[nativeIntegral[kernel,variables,domains,conditions,options,callback],
      KeyDropFrom[nativeActive,key]];
    fail[value];AssociateTo[nativeCache,key->value];coefficient value
  ];
  resolve[operation_,assumptions_,depth_Integer] := Module[
    {kind=First[Head[operation]],parts,iterators,n,pool,variables,data,key,kernel,
     options,domain,scope,result,indefinite,originalIterators,restore,conditional,validity,parameters,
     convolution,innerPool},
    parts=List@@operation;
    iterators=TakeWhile[Rest[parts],!MatchQ[#,_Rule|_RuleDelayed]&];n=Length[iterators];
    If[n===0 || AnyTrue[iterators,MatchQ[#,_Element]&],Return[operation]];
    pool={depth,n};
    If[!KeyExistsQ[coordinates,pool],AssociateTo[coordinates,
      pool->Table[Unique["exactCoordinate$",{Temporary}],n]]];
    variables=coordinates[pool];originalIterators=iterators;data=analyticOperationData[operation,variables];
    If[data===None,Return[operation]];
    {kernel,iterators,options}=data;
    indefinite=Pick[variables,(!ListQ[#]&/@iterators)];
    domain=assumptions&&Lookup[Association[options],Assumptions,True];
    options=Select[options,!MemberQ[{Assumptions,GenerateConditions},First[#]]&];
    key=With[{k=kind,d={kernel,iterators,options},a=domain},HoldComplete[k,d,a]];
    restore=Thread[indefinite->Pick[originalIterators,(!ListQ[#]&/@iterators)]];
    If[KeyExistsQ[cache,key],Return[integralRenameBound[cache[key],restore]]];
    If[KeyExistsQ[active,key],Return[operation]];
    AssociateTo[active,key->True];
    result=WithCleanup[
      scope=analyticIteratorScope[kind,iterators,domain,kernel];
      If[kind===Integrate && options==={} && Length[variables]===1 &&
          MatchQ[iterators,{{_,0,Infinity}}] && Head[kernel]===Inactive[Integrate],
        innerPool={depth+1,1};
        If[!KeyExistsQ[coordinates,innerPool],AssociateTo[coordinates,
          innerPool->{Unique["exactCoordinate$",{Temporary}]}]];
        convolution=mellinIteratedIntegral[kernel,First[variables],{0,Infinity},domain,
          First[coordinates[innerPool]],Function[{e,a},fail[e];walk[e,a,depth+2]]];
        fail[convolution];
        If[convolution=!=None,AssociateTo[cache,key->convolution];Return[convolution,Module]]];
      kernel=walk[kernel,domain&&scope,depth+1];
      (* A still unevaluated inner operation is the actual remainder. Native
         integration cannot interpret an inactive operator as its value.
         The coupled Mellin route above acts before this ordinary nesting. *)
      If[!FreeQ[kernel,Inactive[Integrate]|Inactive[Sum]],
        With[{k=kind,e=kernel,its=iterators,a=domain,opts=options},
          result=Inactive[k][e,Sequence@@its,Assumptions->a,GenerateConditions->True,Sequence@@opts]];
        AssociateTo[cache,key->result];Return[integralRenameBound[result,restore],Module]];
      conditional=analyticConditionalData[kernel];validity=conditional[[2]];
      If[validity=!=True && indefinite==={},
        parameters=DeleteDuplicates@Cases[{scope,validity},
          symbol_Symbol /; Context[symbol]=!="System`" && !MemberQ[variables,symbol],Infinity];
        validity=integralDomainValidity[validity,variables,scope,domain,parameters];
        If[validity===None,AssociateTo[cache,key->operation];Return[operation,Module]];
        kernel=conditional[[1]];domain=domain&&validity];
      (* Contiguous identities are constructed only for the current kernel.
         They never substitute a stored integral or choose a physical route. *)
      If[kind===Integrate,kernel=executionLogSpan["HypergeometricReduction",<||>,
        hypergeometricReduce[kernel,domain&&scope]];fail[kernel]];
      result=If[kind===Integrate && AllTrue[iterators,ListQ[#]&&Length[#]===3&],
        integrate[kernel,variables,Rest/@iterators,domain,options,
          Function[{e,a},fail[e];walk[e,a,depth]]],
        If[kind===Integrate && !elementaryIntegralQ[kernel,variables],
          With[{e=kernel,its=iterators,opts=options,a=domain},
            Inactive[Integrate][e,Sequence@@its,Assumptions->a,GenerateConditions->True,Sequence@@opts]],
        With[{k=kind,e=kernel,its=iterators,opts=options,a=domain},
          executionLogSpan[ToString[k,InputForm],<|"IteratorCount"->Length[its]|>,
            Block[{$Assumptions=True},k[e,Evaluate[Sequence@@its],
              Assumptions->a,GenerateConditions->True,Evaluate[Sequence@@opts]]]]]]];
      fail[result];
      If[completeQ[result] && !FreeQ[result,Alternatives@@Complement[variables,indefinite]],
        result=operation,
        (* Inactivate only operations left by this real native call. The
           unchanged current key is already active and is not executed again. *)
        If[!(kind===Integrate && AllTrue[iterators,ListQ[#]&&Length[#]===3&]) &&
            !FreeQ[result,_Integrate|_Sum|Inactive[Integrate]|Inactive[Sum]],
          result=With[{value=result},walk[Inactivate[value,Integrate|Sum],domain,depth]]]];
      If[validity===True || validity===None || indefinite=!={},result,
        ConditionalExpression[result,validity]],
      KeyDropFrom[active,key]];
    AssociateTo[cache,key->result];integralRenameBound[result,restore]
  ];
  walk[expression_,assumptions_,depth_Integer] := Module[{head=Head[expression],condition,value},
    If[AtomQ[expression] || FreeQ[expression,Inactive[Integrate]|Inactive[Sum]],Return[expression]];
    If[MemberQ[{Inactive[Integrate],Inactive[Sum]},head],
      Return[resolve[expression,assumptions,depth]]];
    If[head===ConditionalExpression,
      condition=walk[expression[[2]],assumptions,depth];
      value=walk[expression[[1]],assumptions&&condition,depth];
      Return[ConditionalExpression[value,condition]]];
    (* A function or limit supplies its own scope. Do not pre-evaluate its
       body using assumptions about unrelated free variables of the same name. *)
    If[MemberQ[{Function,Inactive[Limit],ImplicitRegion},head],Return[expression]];
    Map[walk[#,assumptions,depth]&,expression]
  ];
  evaluate[expression_,assumptions_] := (fail[expression];walk[expression,assumptions,0]);
  WithCleanup[Catch[body[evaluate],tag],
    Clear[cache,coordinates,active,nativeCache,nativeActive,resolve,walk,evaluate,integrate,fail]]
];

analyticIntegrate[expression_,variables_List,domains_List,assumptions_,evaluate_] :=
  If[variables==={},evaluate[expression,assumptions],
    With[{integral=Inactive[Integrate][expression,
        Sequence@@MapThread[Prepend[#2,#1]&,{variables,domains}]]},
      evaluate[integral,assumptions]]];
