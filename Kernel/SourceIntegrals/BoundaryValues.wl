(* Finite affine Euler endpoints of one original causal factor. Evaluate
   the summed density in that factor's declared boundary family. *)
ClearAll[sourceEndpointBoundaryFactor,sourceEndpointBoundaryIntegral];

sourceEndpointBoundaryFactor[BoundaryValuePower[base_,power_Integer,sign:1|-1,width_]] :=
  <|"Base"->base,"Order"->-power,"Prescription"->sign,"BoundaryWeight"->width|>;
sourceEndpointBoundaryFactor[_] := None;

sourceEndpointBoundaryIntegral[integral_ScalarIntegral,conditions_] := Module[
  {variable,domain,poles,data,markers,tags,encoded,native,bases,body,scope,lower,upper,
   coordinate,rule,jacobian,constants,signs,widths,endpoint,kernel,terms,factors,
   records={},regular={},alpha,coefficient,index,order,base,power,causal,value,ordinary,
   convergence,dependent,valid,pair},
  If[!MatchQ[integral[[1]],{_Symbol}]||!FreeQ[integral[[2]],_DirectedInfinity],Return[None]];
  variable=First[integral[[1]]];
  poles=DeleteDuplicates@Cases[integral[[3]],
    pole_BoundaryValuePower/;pole[[3]]=!=0:>pole,{0,Infinity}];
  If[Length[poles]=!=1,Return[None]];
  data=sourceEndpointBoundaryFactor/@poles;
  If[!AllTrue[data,AssociationQ],Return[None]];
  If[!AllTrue[Lookup[data,"BoundaryWeight"],FreeQ[#,variable]&],Return[None]];
  markers=Table[executionSymbol["sourceBoundaryFactor"],Length[poles]];
  tags=Table[executionSymbol["sourceBoundaryBase"],Length[poles]];
  encoded=Total[Prepend[
    MapThread[Apply[Times,{#1,#2}]&,{tags,Lookup[data,"Base"]}],
    integral[[3]]/.Thread[poles->MapThread[Power[#1,-#2]&,
      {markers,Lookup[data,"Order"]}]]]];
  native=scalarIntegralData[encoded,{variable},conditions,integral[[2]]];
  If[native===None||FailureQ[native],Return[native]];
  pair=analyticConditionalData[native["Expression"]];
  body=First[pair]/.Thread[tags->0];
  bases=Coefficient[First[pair],#]&/@tags;
  scope=native["Conditions"]&&Last[pair];domain=First[native["Domains"]];
  {lower,upper}=domain;
  If[!TrueQ[Refine[Element[domain,Reals]&&upper>lower,scope]]||
      !AllTrue[bases,PolynomialQ[#,variable]&&Exponent[#,variable]===1&],Return[None]];
  coordinate=executionSymbol["sourceBoundaryCoordinate"];jacobian=upper-lower;
  Which[
    AllTrue[bases,TrueQ[FullSimplify[(#/.variable->upper)==0,scope]]&],
      rule=variable->lower+jacobian coordinate,
    AllTrue[bases,TrueQ[FullSimplify[(#/.variable->lower)==0,scope]]&],
      rule=variable->upper-jacobian coordinate,
    True,Return[None]];
  constants=Together[(#/.rule)/.coordinate->0]&/@bases;
  valid=Refine[scope,Element[variable,Reals]&&lower<variable<upper];
  If[!FreeQ[valid,variable],Return[None]];
  signs=sourceEulerRealSign[#,scope]&/@constants;
  If[MemberQ[signs,0],Return[None]];
  widths=MapThread[#1/Abs[#2]&,{Lookup[data,"BoundaryWeight"],constants}];
  body=jacobian*(body/.rule)/.Thread[markers->MapThread[Times,{constants,markers}]];
  endpoint=executionSymbol["sourceBoundaryEndpoint"];
  dependent=Alternatives@@Join[{coordinate,endpoint},markers];
  kernel=sourceEulerPositivePowers[body,{coordinate},scope&&0<coordinate<1];
  kernel=kernel/.(1-coordinate)->endpoint;
  kernel=kernel/.Power[base_,power_Integer?Positive]/;
    !FreeQ[base,coordinate]&&PolynomialQ[base,coordinate]:>Expand[base^power];
  kernel=Expand[kernel/.endpoint->1-coordinate];
  terms=If[Head[kernel]===Plus,List@@kernel,{kernel}];
  Do[
    If[FreeQ[term,Alternatives@@markers],AppendTo[regular,term/.endpoint->1-coordinate];Continue[]];
    factors=If[Head[term]===Times,List@@term,{term}];
    alpha=1;coefficient=1;index=None;order=None;
    Do[
      {base,power}=If[Head[factor]===Power,List@@factor,{factor,1}];
      Which[
        FreeQ[factor,dependent],coefficient*=factor,
        base===coordinate&&FreeQ[power,dependent],alpha+=power,
        MemberQ[markers,base]&&index===None&&IntegerQ[power]&&power<0,
          index=First@FirstPosition[markers,base];order=-power,
        True,Return[None,Module]],{factor,factors}];
    If[index===None,Return[None,Module]];
    AppendTo[records,<|"Alpha"->Together[alpha],"Coefficient"->coefficient,"Order"->order,
      "Prescription"->data[[index,"Prescription"]]signs[[index]],"BoundaryWeight"->widths[[index]]|>],
    {term,terms}];
  causal=sourceEndpointCausalEulerSum[records,scope];
  If[!AssociationQ[causal],Return[causal]];
  ordinary=sourceEulerBetaCube[Total[regular],coordinate,scope];
  If[!AssociationQ[ordinary],Return[ordinary]];
  convergence=causal["ConvergenceDomain"]&&ordinary["ConvergenceDomain"];
  If[!sourceFourierInitialDomainQ[convergence,scope],Return[None]];
  value=causal["Expression"]+ordinary["Expression"];
  <|"Expression"->value,"Conditions"->valid,"RestoreRules"->native["RestoreRules"],
    "AnalyticContinuation"->{"CausalLimitOfTheFiniteEulerEndpointWithTheDeclaredBoundaryWeight"}|>
];
