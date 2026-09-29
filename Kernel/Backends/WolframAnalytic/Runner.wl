(* This process owns one finite mathematical batch and all third-party state. *)
Begin["EFTrixAnalyticRunner`Private`"];
$ContextPath = {"System`"};
$HistoryLength=0;
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","..","Execution","Progress.wl"}]];
request = Import["request.wxf", "WXF"];
finish[value_, code_] := Module[{event},
  event=executionLogEvent["ProcessFinished",<|"ExitCode"->code|>];
  Export["result.wxf",If[FailureQ[event],event,value],"WXF"];
  Exit[If[FailureQ[event],1,code]]];
If[! AssociationQ[request], finish[Failure["InvalidAnalyticRequest", <||>], 1]];
$executionLogDirectory=Lookup[request,"LogDirectory",None];
$executionLogContext=Join[Lookup[request,"LogContext",<||>],<|
  "RequestDirectory"->Directory[],"CallerPID"->Lookup[request,"CallerPID",Null],
  "CallerSpan"->Replace[Lookup[request,"CallerSpan",None],None->Null]|>];
logStarted=executionLogEvent["ProcessStarted",<||>];
If[FailureQ[logStarted],finish[logStarted,1]];
If[request["Version"] =!= ToString[$VersionNumber, InputForm],
  finish[Failure["WolframVersionMismatch", <|"Actual" -> $VersionNumber|>], 1]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","..","Mathematics","Integrals","Bindings.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","..","Mathematics","Integrals","RealDomains.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","..","Mathematics","Integrals","QuadraticDomains.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","..","Mathematics","Integrals","ScalarDilation.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","..","Mathematics","Integrals","KampeDeFeriet.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","..","Mathematics","Algebra","ZeroTest.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","..","Mathematics","Asymptotics","RegulatorExpansion.wl"}]];
realCells=<||>;
Get[FileNameJoin[{DirectoryName[$InputFileName], "HypergeometricReduction.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName], "FractionalIntegration.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName], "KampeDeFerietIntegration.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName], "ExactOperations.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName], "MellinIntegration.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName], "MellinBarnesIntegration.wl"}]];

completeQ[value_] := FreeQ[value, _Integrate | _Sum | _SeriesData | _Real |
  _MellinConvolve | _MellinTransform | _InverseMellinTransform |
  _Inactive | _DifferentialRoot | _InterpolatingFunction | _Failure | _Missing |
  $Failed | $Aborted | Undefined | Indeterminate | _DirectedInfinity];
(* Native quadrature is only an elementary one-coordinate operation. This
   form test is independent of expression size, elapsed time and the model. *)
elementaryIntegralQ[expression_,{variable_Symbol}] := Module[{rational=Together[expression],n,d},
  n=Numerator[rational];d=Denominator[rational];
  PolynomialQ[n,variable] && PolynomialQ[d,variable] &&
    Exponent[n,variable]<=2 && Exponent[d,variable]<=2
];
elementaryIntegralQ[_,_] := False;
nativeIntegral[expression_, variables_List, domains_List, conditions_, options_List, evaluate_] := Module[
  {value, iterators, factors, independent, coefficient, kernel, dependencies, values,
   transformed,pending},
  If[variables === {}, Return[expression]];
  iterators = MapThread[Prepend[#2, #1] &, {variables, domains}];
  (* Linearity over a factor independent of EVERY bound coordinate. Keep its
     principal powers intact, outside the native integration call; otherwise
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
  If[options === {} && Length[variables] === 1,
    value=mellinMeijerIntegral[kernel,First[variables],First[domains],conditions];
    If[FailureQ[value],Return[value]];
    If[value=!=None,Return[coefficient value]];
    value = executionLogSpan["FractionalIntegration",<||>,
      fractionalIntegrate[kernel, First[variables], First[domains], conditions,evaluate]];
    If[FailureQ[value], Return[value]];
    If[value =!= None, Return[coefficient value]];
    value = executionLogSpan["KampeDeFerietIntegration",<||>,
      kampeDeFerietIntegrate[kernel, First[variables], First[domains], conditions]];
    If[FailureQ[value], Return[value]];
    If[value =!= None, Return[coefficient value]]];
  (* A product of independent finite-interval factors can be passed to the
     same fractional-integral package one coordinate at a time. Each call
     establishes absolute integrability on its interval before returning;
     only if ALL calls do so does Fubini justify the product. Coupled factors
     or an unresolved factor leave the full original native call intact. *)
  If[options === {} && Length[variables] > 1 && FreeQ[{domains, conditions}, Alternatives @@ variables],
    factors = If[Head[kernel] === Times, List @@ kernel, {kernel}];
    dependencies = Function[factor, Select[variables, ! FreeQ[factor, #] &]] /@ factors;
    If[AllTrue[dependencies, Length[#] === 1 &],
      values = MapThread[Function[{variable, domain},
        fractionalIntegrate[Times @@ Pick[factors, MemberQ[#, variable] & /@ dependencies],
          variable, domain, conditions,evaluate]], {variables, domains}];
      If[AnyTrue[values, FailureQ], Return[SelectFirst[values, FailureQ]]];
      If[FreeQ[values, None], Return[coefficient Times @@ values]]]];
  If[Length[variables]===1,
    transformed=integralProjectiveCoordinate[kernel,First[variables],First[domains],conditions];
    If[ListQ[transformed],kernel=transformed[[1]];
      iterators={Prepend[transformed[[3]],transformed[[2]]]}]];
  pending=With[{e=kernel,its=iterators,a=conditions,opts=options},
    Inactive[Integrate][e,Sequence@@its,Assumptions->a,GenerateConditions->True,Sequence@@opts]];
  If[!elementaryIntegralQ[kernel,First/@iterators],Return[coefficient pending]];
  (* Freeze operations that the real call leaves unevaluated before returning
     them through ordinary Wolfram evaluation. Resubmit only a genuinely
     changed residual operation, never this same native request. *)
  value = With[{returned=executionLogSpan["Integrate",<|
        "Variables"->ToString[variables,InputForm],"ExpressionLeaves"->LeafCount[kernel]|>,
      Integrate[kernel, Evaluate[Sequence @@ iterators],
        Assumptions -> conditions, GenerateConditions -> True, Evaluate[Sequence@@options]]]},
    Inactivate[returned,Integrate|Sum]];
  If[value === $Failed || value === $Aborted,
    Return[Failure["SymbolicIntegrationFailed", <||>]]];
  If[value=!=pending && !FreeQ[value,Inactive[Integrate]|Inactive[Sum]],
    value=evaluate[value,conditions]];
  coefficient value
];

(* The family convention represents p.q by an ordinary degree-two monomial.
   This conversion changes notation only; FeynCalc performs parameterization. *)
feynmanScalar[polynomial_, momenta_List] := Total[Map[Function[term,
  term[[2]] Switch[Total[term[[1]]],
    0, 1,
    2, Apply[FeynCalc`SPD, Flatten[MapThread[ConstantArray, {momenta, term[[1]]}]]],
    _, Throw[Failure["NonScalarFeynmanPolynomial", <||>], parameterTag]]],
  CoefficientRules[Expand[polynomial], momenta]]];

feynmanIntegrate[evaluate_] := Catch[Module[
  {momenta, denominators, rules, active, kernel, parameters, fp, coordinates,
   simplex, jacobian, value},
  If[!MemberQ[$Packages,"FeynCalc`"],
    Block[{$Context="Global`",$ContextPath={"Global`","System`"},
        Global`$FeynCalcStartupMessages=False,FeynCalc`$FeynCalcStartupMessages=False},
      Get[request["Packages"]["FeynCalc"]]]];
  If[!StringQ[FeynCalc`$FeynCalcVersion],Return[Failure["FeynCalcPackageLoadFailed",<||>]]];
  momenta = Join[request["LoopMomenta"], request["ExternalMomenta"]];
  denominators = feynmanScalar[#, momenta] & /@ request["Propagators"];
  rules = (feynmanScalar[First[#], momenta] -> Last[#]) & /@ request["ScalarProducts"];
  active = Select[Range[Length[denominators]], request["Powers"][[#]] =!= 0 &];
  kernel = Times @@ Map[Function[i, FeynCalc`GFAD[
    {{denominators[[i]], request["Prescription"][[i]]}, request["Powers"][[i]]}]], active];
  parameters = Unique["feynmanParameter$",{Temporary}];
  (* FeynCalc 10.2.1 re-derives F by contracting Q.M^-1.Q; when a quadratic
     propagator's linear term and an eikonal direction both enter Q, Contract
     reaches its one-argument prepareProductContractions call and aborts.
     U and F themselves are unaffected, so only that internal check is off. *)
  fp = FeynCalc`FCFeynmanParametrize[kernel, request["LoopMomenta"],
    FeynCalc`Names -> parameters, FeynCalc`FinalSubstitutions -> rules,
    "Euclidean" -> Lookup[request, "Euclidean", False],
    FeynCalc`FCReplaceD -> {D -> request["Dimension"]},
    FeynCalc`FeynmanIntegralPrefactor -> "Unity", Check -> False];
  If[! MatchQ[fp, {_, _, _List}], Return[None]];
  (* Integrate the native projective measure in the standard simplex gauge.
     Successive fractions map that simplex to a cube, with its full
     Jacobian. In particular, sum x_i=1 eliminates a unit-mass U polynomial
     before asking the engine to evaluate the parameter integral. *)
  coordinates = Table[Unique["feynmanCoordinate$",{Temporary}], Max[0, Length[fp[[3]]] - 1]];
  simplex = Table[coordinates[[i]] Times @@ (1 - Take[coordinates, i - 1]),
    {i, Length[coordinates]}];
  AppendTo[simplex, Times @@ (1 - coordinates)];
  jacobian = Times @@ Table[(1 - coordinates[[i]])^(Length[coordinates] - i),
    {i, Length[coordinates]}];
  value = jacobian (fp[[1]] /. Thread[fp[[3]] -> Take[simplex, Length[fp[[3]]]]]);
  value = analyticIntegrate[value, coordinates, ConstantArray[{0, 1}, Length[coordinates]],
    request["Conditions"],evaluate];
  If[FailureQ[value],value,If[value===None || !completeQ[value],None,fp[[2]] value]]
], parameterTag];

(* After every cut derivative has acted, an ordinary scalar density may be
   integrated on its exact real support. Do not replace theta factors by a
   region while Dirac distributions remain: their endpoint terms matter.
   This is a representation choice before integration, never a failed-call
   fallback. Bounds and principal powers stay in the original kernel. *)
nativeCutIntegrate[input_,variables_List,domains_List,conditions_,evaluate_] := Module[
  {expression=input,factors,support,arguments,region,body,value,rectangular,cell,key,transformed,coefficient,intervals,quadratic,
   cone,scope,interval,intervalKey,inner,outer,outerDomains,outerSupport,affine,values,parametersData},
  quadratic=executionLogSpan["QuadraticCoordinates",<|"VariableCount"->Length[variables]|>,
    integralQuadraticCoordinates[expression,variables,domains,conditions]];
  If[AssociationQ[quadratic],
    value=analyticIntegrate[quadratic["Expression"],quadratic["InnerCoordinates"],
      quadratic["InnerDomains"],quadratic["Conditions"],evaluate];
    If[FailureQ[value],Return[value]];
    If[value=!=None && completeQ[value],
      Return[nativeCutIntegrate[quadratic["OuterFactor"] value,quadratic["Coordinates"],
        quadratic["Domains"],conditions,evaluate]]]];
  expression=Factor[expression];
  cone=executionLogSpan["ConeCoordinates",<|"VariableCount"->Length[variables]|>,
    integralConeCoordinates[expression,variables,domains,conditions]];
  If[AssociationQ[cone],Return[nativeCutIntegrate[cone["Expression"],cone["Coordinates"],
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
        Return[nativeCutIntegrate[outerSupport interval["Support"] value,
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
  nativeCutIntegrate[scaled[[1]], variables, scaled[[2]], conditions, evaluate]
];

(* A cut of order r is (-1)^(r-1) delta^(r-1)/(r-1)!.
   Its pairing is therefore a positive mass-squared derivative of the
   ordinary cut measure. Differentiate the FULL measure, including the
   theta factors, before specializing the virtualities. Mathematica performs
   the derivatives, simplification, and remaining integrations. *)
cutIntegrate[evaluate_] := Module[{kernel,conditions,derivativeVariables,value,auxiliary,limitConditions},
  conditions = request["Conditions"];
  derivativeVariables = MapThread[List, {request["Virtualities"], request["CutOrders"]}];
  kernel = executionLogSpan["CutDerivatives",<||>,
    D[request["Expression"], Evaluate[Sequence @@ derivativeVariables]] /
      Times @@ (Factorial /@ request["CutOrders"])];
  (* Canonical polynomial factors and branch refinement are sufficient for
     the structural routes. A global search over equivalent expressions
     needlessly repeats the same angular algebra for every master. *)
  kernel = executionLogSpan["CutKernelSimplification",<||>,Refine[Factor[kernel /.
    Thread[request["Virtualities"] -> request["MassesSquared"]]], conditions]];
  If[! completeQ[kernel], Return[None]];
  value = nativeCutIntegrate[kernel, request["Coordinates"], request["Domains"],
    integralRealConditions[conditions],evaluate];
  If[value===None || FailureQ[value],Return[value]];
  (* The causal boundary is a distributional limit of the completed integral.
     It does not commute with a pending integration, so a remainder leaves
     this master value incomplete before any limit is taken. *)
  If[!completeQ[value],Return[None]];
  auxiliary=Lookup[request,"AuxiliaryLimits",{}];
  Do[limitConditions=And@@Select[If[Head[conditions]===And,List@@conditions,{conditions}],FreeQ[#,First[rule]]&];
    value=Limit[value,rule,Direction->"FromAbove",Assumptions->limitConditions];
    If[value===$Failed || value===$Aborted,Return[Failure["CausalBoundaryLimitFailed",<||>],Module]];
    If[!completeQ[value] || !FreeQ[value,_Limit|First[rule]],Return[None,Module]],{rule,auxiliary}];
  request["CutNormalization"] value
];

(* The input is the original future-cone integral in an open convergence
   domain. Specializing its normalized powers produces cut distributions,
   including their threshold continuation, rather than powers of delta.
   Only auxiliary cone exponents are specialized; physical regulators and D
   stay general. Do not specialize a conditional result unless its initial
   domain was actually established by the supplied integration conditions. *)
rieszCutIntegrate[evaluate_] := Module[{value, conditions, auxiliaries},
  conditions = request["Conditions"];
  value = analyticIntegrate[request["Expression"], request["Coordinates"],
    request["Domains"], conditions,evaluate];
  If[value === None || FailureQ[value], Return[value]];
  value = analyticReducePiecewise[value,conditions];
  If[!completeQ[value],Return[None]];
  If[Head[value] === ConditionalExpression,
    If[! TrueQ[FullSimplify[value[[2]], Assumptions -> conditions]], Return[None]];
    value = value[[1]]];
  value = FullSimplify[FunctionExpand[value, conditions], Assumptions -> conditions];
  auxiliaries = First /@ request["Specializations"];
  Do[
    value = Limit[value, specialization,
      Assumptions -> request["ContinuationConditions"]];
    If[!FreeQ[value,_Integrate|_Sum|Inactive[Integrate]|Inactive[Sum]],
      value=With[{pending=value},evaluate[Inactivate[pending,Integrate|Sum],request["ContinuationConditions"]]]];
    If[FailureQ[value],Return[value,Module]];
    If[! completeQ[value] || ! FreeQ[value, _Limit], Return[None, Module]],
    {specialization, request["Specializations"]}];
  If[! FreeQ[value, Alternatives @@ auxiliaries], Return[None]];
  ConditionalExpression[FullSimplify[FunctionExpand[request["Prefactor"] value,
      request["ContinuationConditions"]],
    Assumptions -> request["ContinuationConditions"]], request["ContinuationConditions"]]
];

loadEFTrix[] := Module[{source=Lookup[request,"EFTrixSource",None]},
  If[!StringQ[source],Throw[Failure["EFTrixAnalyticSourceRequired",<||>],operationTag]];
  If[TrueQ[eftLoaded],Return[Null]];
  Block[{$Context="Global`",$ContextPath={"Global`","System`"}},Get[ExpandFileName[source]]];
  eftLoaded=TrueQ[EFTrix`Private`$integralReductionCompilationStatus];
  If[!TrueQ[eftLoaded],Throw[Failure["EFTrixAnalyticLoadFailed",<||>],operationTag]]
];

(* Boundary values and the coupled system stay in this same process. Every
   original limit direction and conditional boundary is retained. An unsolved
   required boundary stops this operation; no other algorithm is tried. *)
boundaryDifferential[evaluate_] := Module[
  {inputs=request["BoundaryInputs"],limits=request["BoundaryLimits"],
   conditions=request["Conditions"],extra=True,boundaries={},value,system,result,
   pending={},symbol,dependencies,values={}},
  If[!ListQ[inputs] || !ListQ[limits] || Length[inputs]=!=Length[limits],
    Return[Failure["AnalyticBoundaryCoverageMismatch",<||>]]];
  Do[
    value=executionLogSpan["BoundaryItem",<|"Index"->i,"Count"->Length[inputs]|>,
      analyticOperation[Join[inputs[[i]],KeyTake[request,{"Version","Packages"}]],evaluate]];
    If[FailureQ[value],Return[Failure["AnalyticBoundaryFailed",<|
      "Index"->i,"Cause"->value,"Values"->values|>],Module]];
    AppendTo[values,value];
    If[value===None,
      (* An unresolved boundary is an unknown value/function, never zero.
         Formal boundary symbols remain local and any result depending on
         them is discarded below; independent completed components survive. *)
      symbol=Unique["unresolvedBoundary$",{Temporary}];AppendTo[pending,symbol];
      dependencies=Select[request["Variables"],!FreeQ[Values[inputs[[i]]],#]&];
      value=If[dependencies==={},symbol,Apply[symbol,dependencies]]];
    If[Head[value]===ConditionalExpression,
      extra=extra&&value[[2]];conditions=conditions&&value[[2]];value=value[[1]]];
    AppendTo[boundaries,limits[[i]]==value],{i,Length[inputs]}];
  If[inputs=!={} && Length[pending]===Length[inputs],Return[None]];
  system=Join[KeyDrop[request,{"BoundaryInputs","BoundaryLimits"}],
    <|"Operation"->"DifferentialEquations","Boundaries"->boundaries,"Conditions"->conditions|>];
  inputs=.;value=.;values=.;
  (* Formal unresolved boundary parameters cannot cross the mathematical
     result boundary; values that depend on them are discarded below. *)
  result=Block[{request=system},solveDifferential[evaluate]];
  If[result===None || FailureQ[result],Return[result]];
  result=Map[If[#===None || !FreeQ[#,Alternatives@@pending],None,#]&,result];
  extra=Block[{$Assumptions=True},Simplify[extra,Assumptions->request["Conditions"]]];
  If[extra===False,Return[Failure["InconsistentDifferentialBoundaryDomain",<||>]]];
  If[AllTrue[result,#===None&],None,
    Map[If[#===None,None,ConditionalExpression[#,extra]]&,result]]
];

analyticBatch[evaluate_] := Module[{inputs=request["Inputs"],common=request["CommonInput"],values={},value,item},
  If[!ListQ[inputs] || !AssociationQ[common] || !AllTrue[inputs,AssociationQ],
    Return[Failure["InvalidAnalyticBatch",<||>]]];
  Do[
    item=Join[common,inputs[[i]],KeyTake[request,{"Version","Packages"}]];
    value=executionLogSpan["BatchItem",<|"Index"->i,"Count"->Length[inputs]|>,
      analyticOperation[item,evaluate]];
    If[FailureQ[value],Return[Failure["AnalyticBatchFailed",<|
      "Index"->i,"Cause"->value,"Values"->values|>],Module]];
    AppendTo[values,value];item=.;value=.,{i,Length[inputs]}];
  values
];

solveDifferential[evaluate_] := Module[{},
  loadEFTrix[];
  executionLogSpan["DifferentialEquations",<|"FunctionCount"->Length[request["Functions"]]|>,
    EFTrix`Private`ibpSolveExactDifferentialEquations[request["Equations"],
    request["Functions"],request["Variables"],request["Boundaries"],request["Conditions"],
    evaluate]]
];

(* A full dimensionally/analytically regularized momentum integral is a
   meromorphic functional invariant under a proper Lorentz change of variables.
   The caller supplies the actual scalar kernel, its unchanged parameter
   binders, and the scalar action of that change. No integration order is
   exchanged. In particular this is not an ordinary convergent Mellin integral
   and does not discard either end of an orbit.

   Differentiate the complete transformed kernel using the native engine,
   then check its FINITE covariance. An Euler identity alone can miss moving
   Piecewise boundaries or jumps of principal powers.
   If it has a constant weight w, the integral satisfies t F'=w F.
   Full-domain change-of-variables invariance supplies w F(1)=0. DSolve
   fixes the integration constant; the general meromorphic value, rather than
   a finite part at an exceptional regulator value, is returned. *)
invariantMomentumIntegral[evaluate_] := Module[
  {scale, function, kernel, scaleRules, abbreviate, transformed, rate,
   values, conditions},
  loadEFTrix[];
  scale = Unique["lorentzScale$",{Temporary}]; function = Unique["momentumIntegral$",{Temporary}];
  kernel = request["Expression"];
  scaleRules = First[#] -> First[#] scale^Last[#] & /@ request["ScalarWeights"];
  If[! TrueQ[FullSimplify[Equivalent[request["Conditions"],
        request["Conditions"] /. scaleRules], Assumptions -> scale > 0]], Return[None]];
  (* Exact common-subexpression abbreviations keep native simplification from
     repeatedly exploring unchanged special functions. Only structurally
     invariant subexpressions are abbreviated. Preserve power exponents so
     their regulator relations remain available to the engine. Treating each
     abbreviation as an arbitrary independent constant strengthens the check;
     it does not assume a value or a branch for the original expression. *)
  WithCleanup[
  abbreviate[value_?AtomQ] := value;
  abbreviate[value_] := abbreviate[value] = Which[
    SameQ[value, value /. scaleRules], Unique["invariantCoefficient$",{Temporary}],
    Head[value] === Power, abbreviate[value[[1]]]^value[[2]],
    True, Map[abbreviate, value]];
  kernel = abbreviate[kernel];
  transformed = kernel /. scaleRules;
  If[transformed === 0, Return[0]];
  rate = Cancel[Together[scale D[transformed, scale]/transformed]];
  If[rate === 0 || ! completeQ[rate] ||
      ! FreeQ[rate, Alternatives @@ Join[{scale}, request["Coordinates"],
        First /@ request["ScalarWeights"]]] ||
      ! ContainsAll[request["Regulators"],
        EFTrix`Private`analyticExpressionScalarSymbols[rate]], Return[None]];
  If[! TrueQ[FullSimplify[transformed == scale^rate kernel,
      Assumptions -> scale > 0 && request["Conditions"]]], Return[None]];
  conditions = request["Conditions"] && scale > 0 && rate != 0;
  values = EFTrix`Private`ibpSolveExactDifferentialEquations[
      {scale function'[scale] == rate function[scale]}, {function}, {scale},
      {rate function[1] == 0}, conditions, evaluate];
  If[values === None || FailureQ[values], Return[values]];
  ConditionalExpression[First[values]/.scale->1,Lookup[request,"ResultConditions",True]],Clear[abbreviate]]
];

(* Expansion of hypergeometric functions in their parameters is done by
   HypExp; any HPL it leaves is written as a PolyLogTools G function, the
   convention of the expression grammar. A function whose argument depends on
   the expansion variable, or one HypExp does not expand, is not expandable
   here. The packages are those the request declares. *)
expansionPackagesLoaded[names_List] := Module[{packages=request["Packages"]},
  If[!SubsetQ[Keys[packages],names],Return[False]];
  Block[{$Context="Global`",$ContextPath={"Global`","System`"}},
    If[MemberQ[names,"HypExp"] && !MemberQ[$Packages,"HypExp`"],
      Global`$HPLPath=DirectoryName[packages["HPL"]];
      Global`$HypExpPath=DirectoryName[packages["HypExp"]];
      PrependTo[$Path,DirectoryName[packages["HPL"]]];
      Block[{Print},Quiet[Get[packages["HPL"]];Get[packages["HypExp"]]]]];
    If[MemberQ[names,"PolyLogTools"] && !MemberQ[$Packages,"PolyLogTools`"],
      Global`$PolyLogPath=DirectoryName[packages["PolyLogTools"]];
      Block[{Print},Quiet[Get[packages["PolyLogTools"]]]]]];
  AllTrue[names,MemberQ[$Packages,#<>"`"]&]
];

(* The same function recurs across branches and values of one request; it is
   expanded once per request. Nothing outlives the process. *)
hypergeometricExpansions=<||>;
hypergeometricExpansion[function_,variable_Symbol,order_Integer] := Lookup[hypergeometricExpansions,
  Key[{function,variable,order}],
  hypergeometricExpansions[{function,variable,order}]=hypergeometricExpansionOnce[function,variable,order]];
hypergeometricExpansionOnce[function_,variable_Symbol,order_Integer] := Module[{value,argument},
  If[!FreeQ[Last[function],variable] || !expansionPackagesLoaded[{"HPL","HypExp"}],Return[None]];
  (* HypExp expands in the parameters; the argument is an opaque symbol. *)
  argument=Unique["hypergeometricArgument$",{Temporary}];
  value=Quiet@Check[HypExp`HypExp[ReplacePart[function,-1->argument],variable,order],$Failed];
  value=value/.argument->Last[function];
  If[value===$Failed || !FreeQ[value,HypExp`$HypExpFailed|HypExp`HypExp] ||
      !FreeQ[value,f_/;regulatorExpansionSpecialQ[f,variable]],Return[None]];
  value=Normal[value];
  If[!FreeQ[value,HPL`HPL],
    If[!expansionPackagesLoaded[{"HPL","PolyLogTools"}],Return[None]];
    value=PolyLogTools`HPLToG[value]];
  value
];

(* Reset ambient assumptions for every member; mathematical conditions come
   only from its explicit input. No scientific result survives process exit. *)
analyticOperation[input_Association,evaluate_] := Block[{request=input,$Assumptions=True,
    $executionLogContext=Join[$executionLogContext,Lookup[input,"LogContext",<||>]]},
  executionLogSpan["AnalyticOperation",<|"RequestOperation"->input["Operation"]|>,Catch[Module[{value,failure},
    value=Switch[request["Operation"],
      "Integrate",scalarIntegrate[request["Expression"],request["Coordinates"],
        request["Domains"],request["Conditions"],evaluate],
      "FeynmanIntegral",feynmanIntegrate[evaluate],
      "CutIntegral",cutIntegrate[evaluate],
      "RieszCutIntegral",rieszCutIntegrate[evaluate],
      "DifferentialEquations",solveDifferential[evaluate],
      "BoundaryDifferentialEquations",boundaryDifferential[evaluate],
      "InvariantMomentumIntegral",invariantMomentumIntegral[evaluate],
      "MellinBarnes",mellinBarnesSectorIntegrate[],
      "Batch",analyticBatch[evaluate],
      "RegulatorExpansion",regulatorExpansion[request["Expression"],request["Entries"],
        request["Orders"],hypergeometricExpansion],
      _,Failure["UnknownAnalyticOperation",<||>]];
    If[FailureQ[value],Return[value,Module]];
    failure=FirstCase[value,item_Failure:>item,None,{0,Infinity}];
    If[FailureQ[failure],Return[failure,Module]];
    If[value===$Failed || value===$Aborted,
      Return[Failure["AnalyticOperationFailed",<|"Cause"->value|>],Module]];
    (* Scalar integration returns its actual expression, including inactive
       residual integrals. The adapter carries them as declared remainders;
       master-value operations still require a completed analytic value. *)
    If[value=!=None && !MemberQ[{"Batch","Integrate","RegulatorExpansion"},request["Operation"]] && !completeQ[value],
      Return[None,Module]];
    value
  ],operationTag]]
];
result=analyticWithExactOperations[Function[evaluate,
  CheckAbort[analyticOperation[request,evaluate],Failure["AnalyticBackendAborted",<||>]]]];
request=.;
finish[result,If[FailureQ[result],1,0]];
