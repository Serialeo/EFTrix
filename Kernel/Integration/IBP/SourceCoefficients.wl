(* A source is a linear functional with its own cut, measure, outer factor
   and bound parameter domains. Contract its exact IBP rows BEFORE requesting
   analytic masters. A product of independent loop blocks remains a polynomial,
   never a linear sum. No source or cut label selects a mathematical algorithm. *)
ClearAll[ibpRequiredMasters,ibpReducedSourceComponents,ibpSourceNetProjection,
  ibpFamilyForwardMap,ibpMergeFamilyReductions];

ibpRequiredMasters[problem_?(RecordQ["IBPProblem"]),reduction_?(RecordQ["IBPReductionResult"])] := Module[{index,used},
  index=Association@Join[Thread[reduction[[2,"Masters"]]->reduction[[2,"Masters"]]],reduction[[2,"Results"]]];
  used=DeleteDuplicates@Cases[Lookup[index,problem[[2,"Targets"]]],Inactive[Integrate][_?(RecordQ["FamilyIntegral"])],{0,Infinity}];
  Select[reduction[[2,"Masters"]],MemberQ[used,#]&]
];

ibpReducedSourceComponents[components_List,rules_List] := Module[
  {groups,normalized,parameter,factors,scalar,outer,combination,movable,variables},
  normalized=Table[
    parameter=component["ParameterIntegral"];combination=component["IntegralCombination"];
    variables=If[AssociationQ[parameter],parameter["Variables"],{}];
    factors=If[Head[component["ExternalFactor"]]===Times,
      List@@component["ExternalFactor"],{component["ExternalFactor"]}];
    (* Only manifest commuting rational coefficients independent of all bound
       parameters enter the polynomial. A family label has latent parameter
       dependence in its problem, so its binders cannot be renamed separately.
       Tensor chains and measures remain outside in their original order. *)
    movable=Function[factor,FreeQ[factor,Alternatives@@variables]&&
      ibpManifestRationalFunctionQ[factor,analyticExpressionScalarSymbols[factor]]]/@factors;
    scalar=Times@@Pick[factors,movable];
    outer=Apply[Times,Pick[factors,movable,False]];
    <|"ExternalFactor"->outer,"IntegralCombination"->scalar combination,"ParameterIntegral"->parameter|>,
    {component,components}];
  normalized=Select[normalized,#["IntegralCombination"]=!=0&];
  groups=GatherBy[normalized,{#["ExternalFactor"],#["ParameterIntegral"]}&];
  (* Single components keep their form when no rule changes an integral
     they contain; this is read off the integrals, without substituting. *)
  If[AllTrue[groups,Length[#]===1&] &&
      With[{changed=Association[Thread[First/@Select[DeleteDuplicatesBy[rules,First],First[#]=!=Last[#]&]->True]]},
        NoneTrue[DeleteDuplicates@Cases[Lookup[normalized,"IntegralCombination",{}],
          Inactive[Integrate][_?(RecordQ["FamilyIntegral"])],{0,Infinity}],KeyExistsQ[changed,#]&]],
    Return[normalized]];
  (* The combination is polynomial in the family integrals. Components of a
     group are first combined per target integral, then the reduction rules are
     substituted, so each master coefficient sums one term per target instead of
     one per component and target. A master whose coefficient is exactly zero is
     removed; the remaining coefficients are kept as these exact sums. Bringing
     them to one fraction would multiply unrelated denominators and expand. *)
  Table[With[{value=ibpNonzeroIntegralMonomials[Collect[
      Collect[Total[Lookup[group,"IntegralCombination"]],Inactive[Integrate][_?(RecordQ["FamilyIntegral"])],Together]/.rules,
      Inactive[Integrate][_?(RecordQ["FamilyIntegral"])]]]},
    If[value===0,Nothing,Append[First[group],"IntegralCombination"->value]]],{group,groups}]
];


ibpSourceNetProjection[projection_?(RecordQ["IntegralFamilyProjection"]),reductions_List] := Module[
  {rules=Flatten[#[[2,"Results"]]&/@reductions,1],components,used,problems={},results={},problem,red,targets},
  components=ibpReducedSourceComponents[projection[[2,"Components"]],rules];
  used=DeleteDuplicates@Cases[Lookup[components,"IntegralCombination",{}],Inactive[Integrate][_?(RecordQ["FamilyIntegral"])],{0,Infinity}];
  Do[
    problem=projection[[2,"Problems",i]];red=reductions[[i]];
    targets=Select[used,#[[1,"Family"]]===problem[[2,"Family"]]&];
    If[targets==={},Continue[]];
    (* Keep all already computed exact relations. Only the
       requested targets changed; the family, measure and prescriptions did not. *)
    AppendTo[problems,<|"ProblemID"->problem[[1]],"Specification"->Append[problem[[2]],"Targets"->targets]|>];
    AppendTo[results,red],
    {i,Length[reductions]}];
  {<|"ProjectionID"->projection[[1]],"Projection"->Join[projection[[2]],<|
    "Components"->components,"Problems"->problems|>]|>,results}
];

ibpFamilyForwardMap[expression_,member_Association,class_Association] := Module[{integrals,mapped,m=member["MappingToRepresentative"]},
  integrals=DeleteDuplicates@Cases[expression,Inactive[Integrate][_?(RecordQ["FamilyIntegral"])],{0,Infinity}];
  mapped=ibpFamilyMapIntegrals[integrals,member["Core"]["Family"],
    class["RepresentativeCore"]["Family"],m["PropagatorIndexMap"]];
  expression/.Join[Thread[integrals->mapped],m["LoopMomentumRules"],m["ExternalMomentumRules"]]
];

(* Reuse compatible tables directly. When completed reductions chose different
   bases, row-reduce their ACTUAL exact linear relations once. Free columns are
   a common basis; this introduces no analytic values or backend guesses. *)
ibpMergeFamilyReductions[problem_?(RecordQ["IBPProblem"]),records_List] := Module[
  {rules,masters,groups,index,expressions,integrals,rows,reduced,pivots,free,output},
  rules=DeleteDuplicates@Flatten[Lookup[records,"Results"],1];
  masters=DeleteDuplicates@Flatten[Lookup[records,"Masters"],1];
  groups=GatherBy[rules,First];
  If[AllTrue[groups,Length[#]===1&] &&
      AllTrue[Select[rules,MemberQ[masters,First[#]]&],First[#]===Last[#]&],
    output=rules,
    expressions=DeleteCases[Together[First[#]-Last[#]]&/@rules,0];
    integrals=Join[Complement[DeleteDuplicates@Cases[expressions,Inactive[Integrate][_?(RecordQ["FamilyIntegral"])],Infinity],masters],masters];
    rows=ibpDifferentialRows[expressions,integrals];If[FailureQ[rows],Return[rows]];
    reduced=DeleteCases[RowReduce[rows],row_List /; AllTrue[row,#===0&]];
    pivots=(First@FirstPosition[#,_?(#=!=0&),None,{1},Heads->False]&)/@reduced;
    free=Complement[Range[Length[integrals]],pivots];masters=integrals[[free]];
    output=MapThread[#1->Together[-#2[[free]].masters]&,{integrals[[pivots]],reduced}]];
  index=Association@Join[Thread[masters->masters],output];
  <|"ReductionID"->{problem[[1]],"SharedRelations"},"Reduction"-><|
    "Results"->Normal[index],"Masters"->masters|>|>
];

ClearAll[ibpCommonFamilyInvariants];
ibpCommonFamilyInvariants[projections_List] := Module[
  {symbols = <||>, substitutions, mapped},
  substitutions = Map[Function[projection,
    Map[Function[invariant, Module[{symbol = First[invariant], expression = Last[invariant]},
      (* Different workers can generate the same local symbol for different
         invariants. Allocate request-local symbols by definition, never name. *)
      If[!KeyExistsQ[symbols, expression],
        AssociateTo[symbols, expression -> executionSymbol["ibpi"]]];
      symbol -> symbols[expression]
    ]], projection[[2, "ExternalKinematics"]]]
  ], projections];
  mapped = MapThread[Function[{projection, rules}, Module[{result = projection /. rules},
    (* ReplaceAll acts on association values; invariant dimensions use the
       invariant symbols as keys and therefore require an explicit key map. *)
    result[[2, "Problems"]] = Map[Function[problem,
      <|"ProblemID"->problem[[1]],"Specification"->Append[problem[[2]],
        "KinematicInvariantDimensions" -> Association[
          Normal[problem[[2, "KinematicInvariantDimensions"]]] /. rules]]|>
    ], result[[2, "Problems"]]];
    result
  ]], {projections, substitutions}];
  <|"Projections" -> mapped,
    "ForwardRules" -> substitutions,
    "InverseRules" -> (Reverse /@ # & /@ substitutions)|>
];
