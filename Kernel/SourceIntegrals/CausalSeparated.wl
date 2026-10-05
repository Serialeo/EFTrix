(* Cartesian factors of a scalar causal integral share their actual
   parameter domain. Dependency components include each ORIGINAL pole base,
   so an encoded pole is never mistaken for a coordinate-independent scalar.
   Every component is evaluated and a common convergence germ is established
   before their values are multiplied, including when one value is zero. *)
ClearAll[sourceCausalSeparatedIntegral];

sourceCausalSeparatedIntegral[original_IRDeclaredIntegral,conditions_] :=
 Block[{$Assumptions=True},Module[
  {integral=original,variables,properties,poles,native,pair,body,factors,dependencies,
   markers,bases,edges,groups,constant,parts={},positions,selected,used,part,chart,convergence,limitDomain,parameters},
  properties=integral[[4]];
  If[Lookup[properties,"Measure",None]=!="Lebesgue"||Length[integral[[1]]]<4||
      integral[[2]]=!=ConstantArray[{-Infinity,Infinity},Length[integral[[1]]]]||
      !FreeQ[integral[[3]],_IRDeclaredIntegral|_IROnShellDelta|_IRDelta|_DiracDelta|
        _Derivative|_IRPlusDistribution|_Hypergeometric2F1|_AppellF1|_KampeDeFeriet|_SrivastavaDaoust],Return[None]];
  variables=Table[Unique["EFTrix`Private`separatedCoordinate$",{Temporary}],Length[integral[[1]]]];
  integral=integralRenameDeclared[integral,variables];
  poles=DeleteDuplicates@Cases[integral[[3]],
    pole:(_IRPropagatorDenominator|_IRScalarPropagatorDenominator|_IRTensor)/;
      !FreeQ[pole,IRPolePrescription[sign_]/;sign=!=0]:>pole,{0,Infinity}];
  If[poles==={},Return[None]];
  native=sourceCausalConeNative[integral[[3]],variables,poles,conditions,integral[[2]]];
  If[!AssociationQ[native],Return[native]];
  pair=analyticIntegralKernel[native["Expression"],variables,native["Domains"],native["Conditions"]];
  If[!ListQ[pair],Return[pair]];
  body=sourceConeFactorDensity[pair[[1]]];
  factors=If[Head[body]===Times,List@@body,{body}];
  (* Split the entire exponential's additive phase as a LIST of factors;
     multiplying it immediately would recombine the independent phases. *)
  factors=Flatten[Map[If[MatchQ[#,Power[E,_Plus]],Exp/@(List@@#[[2]]),{#}]&,factors],1];
  markers=native["Markers"];bases=native["Bases"];
  dependencies=Map[Function[factor,Select[Range[Length[variables]],Function[i,
    !FreeQ[factor,variables[[i]]] || AnyTrue[Range[Length[markers]],
      !FreeQ[factor,markers[[#]]]&&!FreeQ[bases[[#]],variables[[i]]]&]]]],factors];
  edges=DeleteDuplicates@Flatten[(UndirectedEdge@@#&/@Subsets[#,{2}])&/@dependencies,1];
  groups=ConnectedComponents[Graph[Range[Length[variables]],edges]];
  If[Length[groups]<2,Return[None]];
  constant=Times@@factors[[Select[Range[Length[factors]],dependencies[[#]]==={}&]]];
  If[!FreeQ[constant,Alternatives@@markers],Return[None]];
  Do[
    positions=Select[Range[Length[factors]],!DisjointQ[dependencies[[#]],group]&];
    selected=factors[[positions]];
    used=Select[Range[Length[markers]],!FreeQ[selected,markers[[#]]]&];
    part=Join[native,<|"Expression"->ConditionalExpression[Times@@selected,pair[[2]]],
      "Domains"->native["Domains"][[group]],"Bases"->bases[[used]],"Markers"->markers[[used]],
      "BoundaryWeights"->native["BoundaryWeights"][[used]]|>];
    chart=sourceCausalHomogeneousConeForm[part,variables[[group]]];
    If[chart===None,chart=sourceCausalQuadraticConeForm[part,variables[[group]]]];
    If[!AssociationQ[chart],Return[chart,Module]];
    AppendTo[parts,chart],{group,groups}];
  convergence=And@@Lookup[parts,"ConvergenceDomain"];
  If[!sourceFourierInitialDomainQ[convergence,native["Conditions"]&&pair[[2]]],Return[None]];
  limitDomain=And@@(Lookup[#,"ContinuedDomain",#["ConvergenceDomain"]]&/@parts);
  If[!sourceFourierInitialDomainQ[limitDomain,native["Conditions"]&&pair[[2]]],Return[None]];
  parameters=sourceConeContinuationParameters[analyticExpressionScalarSymbols[{convergence,limitDomain}],
    native,native["Conditions"]&&pair[[2]]];
  If[!sourceConeNativeAliasesIndependentQ[constant,parameters,native["RestoreRules"]]||
      !sourceConeMeromorphicParametersQ[constant,parameters,native["Conditions"]&&pair[[2]]],Return[None]];
  <|"Expression"->If[MemberQ[Lookup[parts,"Expression"],0],0,
      constant Times@@Lookup[parts,"Expression"]],
    "Conditions"->(pair[[2]]&&And@@Lookup[parts,"Conditions"]),
    "RestoreRules"->native["RestoreRules"],"ConvergenceDomain"->convergence,
    "ContinuedDomain"->limitDomain,
    "AnalyticContinuation"->Prepend[Flatten[Lookup[parts,"AnalyticContinuation"],1],
      "CartesianCausalFactorsOnACommonMeromorphicGerm"]|>
 ]];
