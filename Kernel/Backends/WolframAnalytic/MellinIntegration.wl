(* Positive-axis convolution is a representation of the current two iterated
   integrals. The native engine evaluates its Mellin transform. Before using
   that representation, weighted square moments construct a sufficient
   absolute-convergence domain; conditional Mellin moments alone do not
   justify interchanging integrals. All data here are local to this request. *)
ClearAll[mellinPositivePowers,mellinAbsoluteDomain,mellinConvolutionIntegral,
  mellinIteratedIntegral];

mellinPositivePowers[expression_,variable_,conditions_] := Module[{value},
  value=expression/.HoldPattern[Power[base_,exponent_]] /;
    !FreeQ[base,variable] && Head[Factor[Together[base]]]===Times &&
    AllTrue[List@@Factor[Together[base]],TrueQ[Refine[#>0,conditions]]&] :>
      Times@@(#^exponent&/@(List@@Factor[Together[base]]));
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
  factors=If[Head[expression]===Times,List@@expression,{expression}];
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
  {data,body,iterators,options,domain,scope,conditional,validity,parameters,transformed},
  If[Head[kernel]=!=Inactive[Integrate],Return[None]];
  data=analyticOperationData[kernel,{inner}];
  If[data===None,Return[None]];
  {body,iterators,options}=data;
  If[!MatchQ[iterators,{{_,_,_}}] ||
      !AllTrue[options,MemberQ[{Assumptions,GenerateConditions},First[#]]&],Return[None]];
  domain=conditions&&Lookup[Association[options],Assumptions,True];
  If[!FreeQ[domain,Alternatives[outer,inner]],Return[None]];
  scope=outer>0&&analyticIteratorScope[Integrate,iterators,domain&&outer>0,body];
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
