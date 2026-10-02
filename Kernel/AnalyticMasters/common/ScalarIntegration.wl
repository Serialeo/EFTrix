(* Scalar support changes and bound-operation handling shared by source
   parameter integrals and explicit differential-equation boundaries.
   Ordinary scalar kernels use the exact Mellin-Barnes grammar. *)
scalarMellinBarnesIntegral[expression_, variables_List, domains_List, conditions_, options_List, evaluate_] := Module[
  {value, iterators, factors, independent, coefficient, kernel, pending},
  If[variables === {}, Return[expression]];
  iterators = MapThread[Prepend[#2, #1] &, {variables, domains}];
  (* Linearity over a factor independent of EVERY bound coordinate. Keep its
     principal powers intact, outside the Mellin-Barnes construction; otherwise
     the engine can merge a signed external power into a positive shape and
     lose the tractable input form. No power is split, no variable order is
     changed and no convergence condition is discarded. *)
  factors = If[Head[expression] === Times, List @@ expression, {expression}];
  independent = FreeQ[#, Alternatives @@ variables] & /@ factors;
  coefficient = Times @@ Pick[factors, independent];
  kernel = Times @@ Pick[factors, independent, False];
  If[options==={},
    value=executionLogSpan["MellinBarnesIntegration",<|"VariableCount"->Length[variables]|>,
      mellinBarnesIntegrate[kernel,variables,domains,conditions]];
    If[FailureQ[value],Return[value]];
    If[value=!=None,Return[coefficient value]]];
  pending=With[{e=kernel,its=iterators,a=conditions,opts=options},
    Inactive[Integrate][e,Sequence@@its,Assumptions->a,GenerateConditions->True,Sequence@@opts]];
  coefficient pending
];

(* After every cut derivative has acted, an ordinary scalar density may be
   integrated on its exact real support. Do not replace theta factors by a
   region while Dirac distributions remain: their endpoint terms matter.
   This is a representation choice before integration, never a failed-call
   fallback. Bounds and principal powers stay in the original kernel. *)
scalarSupportIntegral[input_,variables_List,domains_List,conditions_,evaluate_] := Module[
  {expression=input,factors,support,arguments,region,body,value,rectangular,cell,key,transformed,coefficient,intervals,quadratic,
   cone,scope,interval,intervalKey,inner,outer,outerDomains,outerSupport,affine,values,parametersData},
  quadratic=executionLogSpan["QuadraticCoordinates",<|"VariableCount"->Length[variables]|>,
    integralQuadraticCoordinates[expression,variables,domains,conditions]];
  If[AssociationQ[quadratic],
    value=analyticIntegrate[quadratic["Expression"],quadratic["InnerCoordinates"],
      quadratic["InnerDomains"],quadratic["Conditions"],evaluate];
    If[FailureQ[value],Return[value]];
    Return[scalarSupportIntegral[quadratic["OuterFactor"] value,quadratic["Coordinates"],
      quadratic["Domains"],conditions,evaluate]]];
  expression=Factor[expression];
  cone=executionLogSpan["ConeCoordinates",<|"VariableCount"->Length[variables]|>,
    integralConeCoordinates[expression,variables,domains,conditions]];
  If[AssociationQ[cone],Return[scalarSupportIntegral[cone["Expression"],cone["Coordinates"],
    cone["Domains"],conditions,evaluate]]];
  If[variables==={} || !FreeQ[expression,_DiracDelta|_Derivative] ||
      !AllTrue[domains,TrueQ[Simplify[#[[1]]<#[[2]],Assumptions->conditions]]&],
    Return[analyticIntegrate[expression,variables,domains,conditions,evaluate]]];
  factors=If[Head[expression]===Times,List@@expression,{expression}];
  support=Select[factors,Head[#]===HeavisideTheta && !FreeQ[#,Alternatives@@variables]&];
  If[support==={},Return[analyticIntegrate[expression,variables,domains,conditions,evaluate]]];
  arguments=Flatten[List@@#&/@support];
  rectangular=And@@MapThread[integralIntervalScope,{variables,domains}];
  scope=integralRealConditions[conditions]&&Element[variables,Reals]&&rectangular;
  If[!TrueQ[Refine[Element[arguments,Reals],scope]],
    Return[analyticIntegrate[expression,variables,domains,conditions,evaluate]]];
  arguments=executionLogSpan["SupportFactors",<||>,integralSupportArguments[arguments,scope]];
  If[Length[variables]>1,Do[
    inner=variables[[position]];outer=Delete[variables,position];outerDomains=Delete[domains,position];
    scope=integralRealConditions[conditions]&&Element[outer,Reals]&&
      And@@MapThread[integralIntervalScope,{outer,outerDomains}]&&
      And@@Thread[Select[arguments,FreeQ[#,inner]&]>0];
    intervalKey=With[{a=arguments,v=inner,d=domains[[position]],c=scope},
      HoldComplete["SupportInterval",a,v,d,c]];
    If[!KeyExistsQ[realCells,intervalKey],AssociateTo[realCells,intervalKey->
      executionLogSpan["SupportInterval",<|"Variable"->ToString[inner,InputForm]|>,
        integralSupportInterval[arguments,inner,domains[[position]],scope]]]];
    interval=realCells[intervalKey];
    If[AssociationQ[interval],
      If[position=!=Length[variables] && !integralConstantPhaseQ[expression,variables,
          interval["Conditions"]&&interval["Domain"][[1]]<inner<interval["Domain"][[2]]],Continue[]];
      outerSupport=Times@@(HeavisideTheta/@Select[arguments,FreeQ[#,inner]&]);
      body=Times@@Select[factors,!MemberQ[support,#]&];
      body=Refine[body/.Power[base_,power_]/;!FreeQ[base,Alternatives@@variables]:>Factor[base]^power,
        interval["Conditions"]&&interval["Domain"][[1]]<inner<interval["Domain"][[2]]];
      value=analyticIntegrate[body,{inner},{interval["Domain"]},interval["Conditions"],evaluate];
      If[FailureQ[value],Return[value,Module]];
      If[value=!=None && (completeQ[value] || position===Length[variables]),
        (* An explicit innermost interval is useful even when its integral
           stays pending. Preserve that actual nested operation so the
           existing outer Mellin route can consume the coupled integral. *)
        Return[scalarSupportIntegral[outerSupport interval["Support"] value,
          outer,outerDomains,conditions,evaluate],Module]]],
    {position,Reverse@Range[Length[variables]]}]];
  If[Length[variables]===1,
    body=Times@@Select[factors,!MemberQ[support,#]&];
    body=Refine[body/.Power[base_,power_]/;!FreeQ[base,Alternatives@@variables]:>Factor[base]^power,
      scope&&And@@Thread[arguments>0]];
    parametersData=integralAffineParameters[body,arguments,First[variables],First[domains],
      integralRealConditions[conditions]];
    If[AssociationQ[parametersData],
      affine=executionLogSpan["AffineSupportIntervals",<||>,integralAffineIntervals[
        parametersData["Arguments"],First[variables],parametersData["Domain"],parametersData["Conditions"]]];
      If[ListQ[affine],
        values=Table[analyticIntegrate[parametersData["Expression"],variables,{part["Domain"]},
          parametersData["Conditions"]&&part["Condition"],evaluate],{part,affine}];
        If[AnyTrue[values,FailureQ],Return[SelectFirst[values,FailureQ]]];
        If[AllTrue[values,#=!=None&],Return[
          (* Keep the exact iterated interval even when its operation is
             pending. Replacing it by an implicit region would discard
             completed inner integrations at the source adapter boundary. *)
          Piecewise[MapThread[{#1,#2["Condition"]}&,{values,affine}],0]/.parametersData["Restore"]]]]]];
  region=rectangular&&And@@Thread[arguments>0];
  key=With[{r=region,v=variables,c=conditions},HoldComplete[r,v,c]];
  If[!KeyExistsQ[realCells,key],
    (* The preceding routes construct their intervals from the supported
       polynomial structure. An arbitrary all-parameter CAD is not an
       integration algorithm: retain an unresolved domain when its bounds
       have not been obtained, instead of blocking every other master. *)
    cell=integralCellCoordinates[region,variables,conditions];
    AssociateTo[realCells,key->{region,cell}]];
  {region,cell}=realCells[key];
  body=Select[factors,!MemberQ[support,#]&];
  coefficient=Times@@Select[body,FreeQ[#,Alternatives@@variables]&];
  body=Times@@Select[body,!FreeQ[#,Alternatives@@variables]&];
  If[AssociationQ[cell],
    transformed=Refine[Factor[body/.cell["Rules"]] cell["Jacobian"],conditions&&cell["Interior"]];
    value=analyticIntegrate[transformed,cell["Coordinates"],ConstantArray[{0,1},Length[variables]],conditions,evaluate],
    intervals=integralCellIntervals[region,variables,conditions];
    value=If[ListQ[intervals],
      With[{nested=Fold[Inactive[Integrate][#1,#2]&,body,
          Reverse@MapThread[Prepend[#2,#1]&,{variables,intervals}]]},evaluate[nested,conditions]],
      With[{v=variables,r=region,e=body,a=conditions},
        Inactive[Integrate][e,Element[v,ImplicitRegion[r,v]],
          Assumptions->a,GenerateConditions->True]]]];
  If[value===$Failed || value===$Aborted,Return[Failure["SymbolicIntegrationFailed",<||>]]];
  If[value===None || FailureQ[value],Return[value]];
  coefficient value
];

scalarIntegrate[expression_, variables_List, domains_List, conditions_, evaluate_] := Module[{scaled},
  scaled = integralScalarDilation[Factor[expression], variables, domains, conditions];
  scalarSupportIntegral[scaled[[1]], variables, scaled[[2]], conditions, evaluate]
];

(* Bound integrals and sums share one explicit evaluator per owned
   analytic request. A mathematical operation may return a smaller expression still
   containing integrals or sums; consume that actual expression, not the
   original family again. Active keys prevent recursive resubmission.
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
      scope=scope&&integralIntervalScope[variable,{lower,upper},closed],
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
  {cache=<||>,coordinates=<||>,active=<||>,integralCache=<||>,integralActive=<||>,
   resolve,walk,evaluate,integrate,fail,tag},
  tag=Unique["exactOperationFailure$",{Temporary}];
  fail[value_] := Module[{failure},
    If[FailureQ[value],Throw[value,tag]];
    failure=FirstCase[value,item_Failure:>item,None,{0,Infinity}];
    If[FailureQ[failure],Throw[failure,tag]];
    If[!FreeQ[value,$Failed|$Aborted],Throw[Failure["AnalyticOperationFailed",<||>],tag]]
  ];
  (* Memoize the actual scalar kernel after inner operations and linear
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
    If[KeyExistsQ[integralCache,key],Return[coefficient integralCache[key]]];
    If[KeyExistsQ[integralActive,key],Return[coefficient pending]];
    AssociateTo[integralActive,key->True];
    value=WithCleanup[scalarMellinBarnesIntegral[kernel,variables,domains,conditions,options,callback],
      KeyDropFrom[integralActive,key]];
    fail[value];AssociateTo[integralCache,key->value];coefficient value
  ];
  resolve[operation_,assumptions_,depth_Integer] := Module[
    {kind=First[Head[operation]],parts,iterators,n,pool,variables,data,key,kernel,
     options,domain,scope,result,indefinite,originalIterators,restore,conditional,validity,parameters},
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
      kernel=walk[kernel,domain&&scope,depth+1];
      (* A still unevaluated inner operation is the actual remainder. Mellin-Barnes
         construction cannot interpret an inactive operator as its value.
         Preserve it as the actual mathematical remainder. *)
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
      result=If[kind===Integrate && AllTrue[iterators,ListQ[#]&&Length[#]===3&],
        integrate[kernel,variables,Rest/@iterators,domain,options,
          Function[{e,a},fail[e];walk[e,a,depth]]],
        With[{k=kind,e=kernel,its=iterators,opts=options,a=domain},
          Inactive[k][e,Sequence@@its,Assumptions->a,GenerateConditions->True,Sequence@@opts]]];
      fail[result];
      If[completeQ[result] && !FreeQ[result,Alternatives@@Complement[variables,indefinite]],
        result=operation,
        (* Inactivate only operations left by this exact scalar evaluation. The
           unchanged current key is already active and is not executed again. *)
        If[kind===Integrate && !(AllTrue[iterators,ListQ[#]&&Length[#]===3&]) &&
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
    Clear[cache,coordinates,active,integralCache,integralActive,resolve,walk,evaluate,integrate,fail]]
];

analyticIntegrate[expression_,variables_List,domains_List,assumptions_,evaluate_] :=
  If[variables==={},evaluate[expression,assumptions],
    With[{integral=Inactive[Integrate][expression,
        Sequence@@MapThread[Prepend[#2,#1]&,{variables,domains}]]},
      evaluate[integral,assumptions]]];
