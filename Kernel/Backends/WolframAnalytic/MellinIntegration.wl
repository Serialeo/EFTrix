(* Positive-axis convolution is a representation of the current two iterated
   integrals. The native engine evaluates its Mellin transform. Before using
   that representation, weighted square moments construct a sufficient
   absolute-convergence domain; conditional Mellin moments alone do not
   justify interchanging integrals. All data here are local to this request. *)
ClearAll[mellinPositivePowers,mellinAbsoluteDomain,mellinConvolutionIntegral,
  mellinIteratedIntegral];

mellinPositivePowers[expression_,variable_,conditions_] := Module[{value,split},
  split[base_,power_] := Module[{factors=Factor[Together[base]],constant,dependent},
    If[Head[factors]=!=Times,Return[base^power]];
    factors=List@@factors;
    constant=Times@@Select[factors,FreeQ[#,variable]&];
    dependent=Select[factors,!FreeQ[#,variable]&];
    If[TrueQ[Refine[constant>0,conditions]] &&
        AllTrue[dependent,TrueQ[Refine[#>0,conditions]]&],
      constant^power Times@@(#^power&/@dependent),base^power]];
  value=expression/.HoldPattern[Power[base_,power_]] /;
    !FreeQ[base,variable] :> split[base,power];
  value/.HoldPattern[Power[Power[base_,inner_],outer_]] /;
    TrueQ[Refine[base>0&&Element[inner,Reals],conditions]] :> base^(inner outer)
];

(* If the square moments at 2 Re[s]+/-delta exist for some real delta>0,
   Cauchy--Schwarz on (0,1) and (1,Infinity) gives the weighted L1 moment at
   Re[s]. A single common margin suffices for any finite list of factors.
   These are convergence calculations, not checks of an integration result. *)
mellinAbsoluteDomain[functions_List,variable_,moment_,conditions_] := Module[
  {margin=Unique["mellinMargin$",{Temporary}],square,value,data,required=True,
   parameters,field,quantified,domain},
  Do[
    square=Refine[function Conjugate[function],conditions&&variable>0];
    value=MellinTransform[square,variable,2 Re[moment]+margin,
      Assumptions->conditions&&Element[margin,Reals],GenerateConditions->True];
    If[FailureQ[value],Return[value,Module]];
    If[!completeQ[value] || !FreeQ[value,variable],Return[None,Module]];
    data=analyticConditionalData[value];
    required=required&&data[[2]]&&(data[[2]]/.margin->-margin),
    {function,functions}];
  parameters=DeleteDuplicates@Cases[required,
    symbol_Symbol /; Context[symbol]=!="System`" && symbol=!=margin,Infinity];
  field=If[TrueQ[Refine[Element[parameters,Reals],conditions]],Reals,Complexes];
  quantified=Apply[Exists,{margin,Element[margin,Reals]&&margin>0&&required}];
  domain=Resolve[quantified,field];
  domain=Reduce[domain,parameters,field];
  domain=Simplify[domain,Assumptions->conditions];
  If[domain===False || !FreeQ[domain,margin|_Exists|_ForAll|_Resolve|_Reduce],None,domain]
];

mellinConvolutionIntegral[expression_,outer_,inner_,conditions_] := Module[
  {factors,coefficient,weight,algebra,mixed,power,coordinate,first,second,domain,
   firstHead,secondHead,firstFunction,secondFunction,operation,value,product=True},
  If[!FreeQ[expression,_DiracDelta|_Derivative|_Integrate|_Sum|_Inactive] ||
      !FreeQ[conditions,Alternatives[outer,inner]],Return[None]];
  factors=mellinPositivePowers[mellinPositivePowers[expression,outer,
    conditions&&outer>0&&inner>0],inner,conditions&&outer>0&&inner>0];
  factors=If[Head[factors]===Times,List@@factors,{factors}];
  (* Exp[a(y)+b(x y)] is one Times factor after native evaluation. Classify
     its additive exponent terms before multiplying dependency groups, so
     automatic exponential collection cannot hide a convolution. *)
  factors=Flatten[Map[If[MatchQ[#,HoldPattern[Power[E,_Plus]]],
      Exp/@(List@@#[[2]]),{#}]&,factors],1];
  coefficient=Times@@Select[factors,FreeQ[#,Alternatives[outer,inner]]&];
  weight=Times@@Select[factors,FreeQ[#,inner]&&!FreeQ[#,outer]&];
  algebra=Times@@Select[factors,FreeQ[#,outer]&&!FreeQ[#,inner]&];
  mixed=Times@@Select[factors,!FreeQ[#,outer]&&!FreeQ[#,inner]&];
  power=Which[weight===1,0,weight===outer,1,
    Head[weight]===Power && weight[[1]]===outer && FreeQ[weight[[2]],outer],weight[[2]],
    True,Return[None]];
  If[mixed===1,Return[None]];
  coordinate=Unique["mellinCoordinate$",{Temporary}];
  second=FullSimplify[mixed/.inner->coordinate/outer,
    Assumptions->conditions&&coordinate>0&&outer>0];
  If[!FreeQ[second,outer],
    product=False;
    second=FullSimplify[mixed/.inner->outer/coordinate,
      Assumptions->conditions&&coordinate>0&&outer>0]];
  If[!FreeQ[second,outer],Return[None]];
  first=If[product,(algebra/.inner->1/coordinate)/coordinate,
    coordinate (algebra/.inner->coordinate)];
  first=mellinPositivePowers[FullSimplify[first,
    Assumptions->conditions&&coordinate>0],coordinate,conditions&&coordinate>0];
  domain=mellinAbsoluteDomain[{first,second},coordinate,power+1,conditions];
  If[domain===None || FailureQ[domain],Return[domain]];
  (* Calculate the square moments in the original function representation.
     In Wolfram 15, expanding a 0F1 square to BesselJ before MellinTransform
     loses its convergence strip even with GenerateConditions->True.
     FunctionExpand is useful for the value only, after retaining that strip.
     Do not subsequently simplify the whole function back to its old form. *)
  second=mellinPositivePowers[FunctionExpand[second,
    Assumptions->conditions&&coordinate>0],coordinate,conditions&&coordinate>0];
  firstHead=Unique["mellinFirst$",{Temporary}];
  secondHead=Unique["mellinSecond$",{Temporary}];
  operation=MellinTransform[MellinConvolve[firstHead[coordinate],secondHead[coordinate],
      coordinate,outer],outer,power+1,
    Assumptions->conditions&&domain,GenerateConditions->True];
  firstFunction=Apply[Function,{{coordinate},first}];
  secondFunction=Apply[Function,{{coordinate},second}];
  value=operation/.{firstHead->firstFunction,secondHead->secondFunction};
  If[FailureQ[value],Return[value]];
  If[!completeQ[value] || !FreeQ[value,Alternatives[outer,inner,coordinate,firstHead,secondHead]],
    Return[None]];
  ConditionalExpression[coefficient value,domain]
];

mellinIteratedIntegral[kernel_,outer_,{0,Infinity},conditions_,inner_,evaluate_] := Module[
  {data,body,iterators,options,domain,scope,conditional,validity,parameters,transformed,
   factors,operations,coefficient,localDomain},
  factors=If[Head[kernel]===Times,List@@kernel,{kernel}];
  operations=Select[factors,Head[#]===Inactive[Integrate]&];
  If[Length[operations]=!=1,Return[None]];
  coefficient=Times@@DeleteCases[factors,First[operations]];
  (* Rename the inner binder before distributing its external coefficient.
     A same-named free symbol in that coefficient must remain free. *)
  data=analyticOperationData[First[operations],{inner}];
  If[data===None,Return[None]];
  {body,iterators,options}=data;body=coefficient body;
  If[!MatchQ[iterators,{{_,_,_}}] ||
      !AllTrue[options,MemberQ[{Assumptions,GenerateConditions},First[#]]&],Return[None]];
  If[!FreeQ[conditions,Alternatives[outer,inner]],Return[None]];
  localDomain=Lookup[Association[options],Assumptions,True];
  domain=conditions&&And@@Select[If[Head[localDomain]===And,List@@localDomain,{localDomain}],
    FreeQ[#,Alternatives[outer,inner]]&];
  scope=outer>0&&analyticIteratorScope[Integrate,iterators,domain&&outer>0,body];
  (* Inner operations carry the actual outer-iterator assumptions. Discharge
     them on the iterated domain, never treat them as arbitrary restrictions
     on an originally larger integral. *)
  parameters=DeleteDuplicates@Cases[{scope,localDomain},
    symbol_Symbol /; Context[symbol]=!="System`" && !MemberQ[{outer,inner},symbol],Infinity];
  validity=integralDomainValidity[localDomain,{outer,inner},scope,domain,parameters];
  If[validity===None || validity===False,Return[None]];
  domain=domain&&validity;
  body=evaluate[body,domain&&scope];
  If[FailureQ[body],Return[body]];
  If[!completeQ[body],Return[None]];
  conditional=analyticConditionalData[body];
  parameters=DeleteDuplicates@Cases[{scope,conditional[[2]]},
    symbol_Symbol /; Context[symbol]=!="System`" && !MemberQ[{outer,inner},symbol],Infinity];
  validity=integralDomainValidity[conditional[[2]],{outer,inner},scope,domain,parameters];
  If[validity===None,Return[None]];
  domain=domain&&validity;body=conditional[[1]];
  If[Rest[First[iterators]]=!={0,Infinity},
    transformed=integralProjectiveCoordinate[body,inner,Rest[First[iterators]],domain&&outer>0];
    If[transformed===None,Return[None]];
    body=transformed[[1]]/.transformed[[2]]->inner];
  With[{value=mellinConvolutionIntegral[body,outer,inner,domain]},
    If[value===None || FailureQ[value],value,ConditionalExpression[value,validity]]]
];
mellinIteratedIntegral[___] := None;

(* A single Meijer G times a Mellin monomial is a native special-function
   transform, not a general quadrature fallback. Retaining the G at the MB
   boundary therefore does not strand its positive-axis outer moments.
   No integration order is changed; the native strip is always retained. *)
ClearAll[mellinMeijerIntegral];
mellinMeijerIntegral[expression_,variable_Symbol,{0,Infinity},conditions_] := Module[
  {factors,functions,function,weight,power,argument,argFactors,coefficient,monomial,
   argumentPower,value},
  factors=If[Head[expression]===Times,List@@expression,{expression}];
  functions=Select[factors,MatchQ[#,_MeijerG] && !FreeQ[#,variable]&];
  If[Length[functions]=!=1,Return[None]];function=First[functions];
  If[Length[function]=!=3 || !FreeQ[Take[function,2],variable],Return[None]];
  weight=Times@@DeleteCases[factors,function];
  power=Which[weight===1,0,weight===variable,1,
    MatchQ[weight,Power[variable,_]]&&FreeQ[weight[[2]],variable],weight[[2]],True,Return[None]];
  argument=function[[3]];
  argFactors=If[Head[argument]===Times,List@@argument,{argument}];
  coefficient=Times@@Select[argFactors,FreeQ[#,variable]&];
  monomial=Times@@Select[argFactors,!FreeQ[#,variable]&];
  argumentPower=Which[monomial===variable,1,
    MatchQ[monomial,Power[variable,_]]&&FreeQ[monomial[[2]],variable],monomial[[2]],True,Return[None]];
  If[!TrueQ[Refine[coefficient>0&&Element[argumentPower,Reals]&&argumentPower!=0,conditions]],
    Return[None]];
  value=executionLogSpan["MeijerGMellinMoment",<|"Moment"->ToString[power+1,InputForm]|>,
    MellinTransform[function,variable,power+1,Assumptions->conditions,
      GenerateConditions->True,Method->"MeijerG"]];
  If[FailureQ[value],Return[value]];
  If[MemberQ[{$Failed,$Aborted},value],Return[Failure["MeijerGMellinTransformFailed",<||>]]];
  If[!completeQ[value] || !FreeQ[value,variable],None,value]
];
mellinMeijerIntegral[___] := None;
