(* A source is a linear functional with its own cut, measure, outer factor
   and bound parameter domains. Contract its exact IBP rows BEFORE requesting
   analytic masters. A product of independent loop blocks remains a polynomial,
   never a linear sum. No source or cut label selects a mathematical algorithm. *)
ClearAll[ibpRequiredMasters,ibpReducedSourceComponents,ibpSourceNetProjection,
  ibpFamilyForwardMap,ibpMergeFamilyReductions,ibpMapKnownEvaluations];

ibpRequiredMasters[problem_IBPReductionProblemIR,reduction_IBPReductionResultIR] := Module[{index,used},
  index=Association@Join[Thread[reduction[[2,"Masters"]]->reduction[[2,"Masters"]]],reduction[[2,"Results"]]];
  used=DeleteDuplicates@Cases[Lookup[index,problem[[2,"Targets"]]],_IBPIntegralIR,{0,Infinity}];
  Select[reduction[[2,"Masters"]],MemberQ[used,#]&]
];

ibpReducedSourceComponents[components_List,rules_List] := Module[
  {groups,normalized,parameter,factors,scalar,outer,combination,movable,variables},
  normalized=Table[
    parameter=component["ParameterIntegral"];combination=component["IntegralCombination"];
    variables=If[AssociationQ[parameter],parameter["Variables"],{}];
    factors=If[Head[component["ExternalFactor"]]===IRProduct,
      component["ExternalFactor"][[1]],{component["ExternalFactor"]}];
    (* Only manifest commuting rational coefficients independent of all bound
       parameters enter the polynomial. A family label has latent parameter
       dependence in its problem, so its binders cannot be renamed separately.
       Tensor chains and measures remain outside in their original order. *)
    movable=Function[factor,MatchQ[factor,IRScalar[value_] /;
      FreeQ[value,Alternatives@@variables] &&
      ibpManifestRationalFunctionQ[value,analyticExpressionScalarSymbols[value]]]]/@factors;
    scalar=Times@@(First/@Pick[factors,movable]);
    outer=canonicalizeIRProduct[Pick[factors,movable,False]];
    <|"ExternalFactor"->outer,"IntegralCombination"->scalar combination,"ParameterIntegral"->parameter|>,
    {component,components}];
  groups=GatherBy[normalized,{#["ExternalFactor"],#["ParameterIntegral"]}&];
  If[AllTrue[groups,Length[#]===1&] &&
      SameQ[Lookup[normalized,"IntegralCombination",{}],Lookup[normalized,"IntegralCombination",{}]/.rules],
    Return[normalized]];
  Table[With[{value=Cancel@Together[Total[Lookup[group,"IntegralCombination"]]/.rules]},
    If[value===0,Nothing,Append[First[group],"IntegralCombination"->value]]],{group,groups}]
];

ibpSourceNetProjection[projection_IBPFamilyProjectionIR,reductions_List] := Module[
  {rules=Flatten[#[[2,"Results"]]&/@reductions,1],components,used,problems={},results={},problem,next,red,targets},
  components=ibpReducedSourceComponents[projection[[2,"Components"]],rules];
  used=DeleteDuplicates@Cases[Lookup[components,"IntegralCombination",{}],_IBPIntegralIR,{0,Infinity}];
  Do[
    problem=projection[[2,"Problems",i]];red=reductions[[i]];
    targets=Select[used,#[[1]]===problem[[2,"Family"]]&];
    If[targets==={},Continue[]];
    If[!ContainsAll[red[[2,"Masters"]],targets],Return[Failure["SourceCoefficientNotReduced",<||>],Module]];
    next=IBPReductionProblemIR[problem[[1]],Append[problem[[2]],"Targets"->targets]];
    (* Keep all already computed relations for later DE closure. Only the
       requested targets changed; the family, measure and prescriptions did not. *)
    AppendTo[problems,next];AppendTo[results,IBPReductionResultIR[red[[1]],
      Join[red[[2]],<|"ProblemSignature"->Hash[next,"SHA256"],"ProblemID"->next[[1]]|>]]],
    {i,Length[reductions]}];
  {IBPFamilyProjectionIR[projection[[1]],Join[projection[[2]],<|
    "Components"->components,"Problems"->problems|>]],results}
];

ibpFamilyForwardMap[expression_,member_Association,class_Association] := Module[{integrals,mapped,m=member["MappingToRepresentative"]},
  integrals=DeleteDuplicates@Cases[expression,_IBPIntegralIR,{0,Infinity}];
  mapped=ibpFamilyMapIntegrals[integrals,member["Core"]["Family"],
    class["RepresentativeCore"]["Family"],m["PropagatorIndexMap"]];
  If[mapped===$Failed,Return[Failure["SourceMasterMapFailed",<||>]]];
  expression/.Join[Thread[integrals->mapped],m["LoopMomentumRules"],m["ExternalMomentumRules"]]
];

(* Reuse compatible tables directly. When completed reductions chose different
   bases, row-reduce their ACTUAL exact linear relations once. Free columns are
   a common basis; this introduces no analytic values or backend guesses. *)
ibpMergeFamilyReductions[problem_IBPReductionProblemIR,records_List] := Module[
  {rules,masters,groups,index,expressions,integrals,rows,reduced,pivots,free,output},
  rules=DeleteDuplicates@Flatten[Lookup[records,"Results"],1];
  masters=DeleteDuplicates@Flatten[Lookup[records,"Masters"],1];
  groups=GatherBy[rules,First];
  If[AllTrue[groups,Length[#]===1&] &&
      AllTrue[Select[rules,MemberQ[masters,First[#]]&],First[#]===Last[#]&],
    output=rules,
    expressions=DeleteCases[Together[First[#]-Last[#]]&/@rules,0];
    integrals=Join[Complement[DeleteDuplicates@Cases[expressions,_IBPIntegralIR,Infinity],masters],masters];
    rows=ibpDifferentialRows[expressions,integrals];If[FailureQ[rows],Return[rows]];
    reduced=DeleteCases[RowReduce[rows],row_List /; AllTrue[row,#===0&]];
    pivots=(First@FirstPosition[#,_?(#=!=0&),None,{1},Heads->False]&)/@reduced;
    free=Complement[Range[Length[integrals]],pivots];masters=integrals[[free]];
    output=MapThread[#1->Together[-#2[[free]].masters]&,{integrals[[pivots]],reduced}]];
  index=Association@Join[Thread[masters->masters],output];
  If[!ContainsAll[Keys[index],problem[[2,"Targets"]]],Return[Failure["SharedMasterTargetsMissing",<||>]]];
  IBPReductionResultIR[{problem[[1]],"SharedRelations"},<|
    "ProblemID"->problem[[1]],"ProblemSignature"->Hash[problem,"SHA256"],
    "Results"->Normal[index],"Masters"->masters,"Backend"->First[records]["Backend"]|>]
];

(* Existing completed functions are values, not new integration jobs. Only
   basis members already determined by these equations become new values. *)
ibpMapKnownEvaluations[problem_IBPReductionProblemIR,reduction_IBPReductionResultIR,
    evaluations_List,requirements_Association] := Module[
  {masters=ibpRequiredMasters[problem,reduction],known,groups,index,eqs,vars,solution,values={},expr,conditions,domain},
  If[evaluations==={},Return[{}]];
  groups=GatherBy[evaluations,#[[2,"Integral"]]&];
  Do[If[Length[group]>1 && !SameQ@@(KeyTake[#[[2]],{"Expression","KinematicConditions","ConvergenceDomain","Normalization"}]&/@group),
    Return[Failure["ConflictingKnownMasterValues",<||>],Module]],{group,groups}];
  known=First/@groups;
  If[ContainsAll[reduction[[2,"Masters"]],ibpMasterEvaluationIntegral/@known],
    Return[Map[Function[value,FamilyIntegralEvaluationIR[{problem[[1]],value[[2,"Integral"]]},
      Join[value[[2]],<|"ProblemID"->problem[[1]],"ProblemSignature"->Hash[problem,"SHA256"]|>]]],
      Select[known,MemberQ[masters,#[[2,"Integral"]]]&]]]];
  index=Association@Join[Thread[reduction[[2,"Masters"]]->reduction[[2,"Masters"]]],reduction[[2,"Results"]]];
  vars=Table[Unique["EFTrix`Private`knownMaster$",{Temporary}],Length[reduction[[2,"Masters"]]]];
  eqs=Table[(Lookup[index,value[[2,"Integral"]],value[[2,"Integral"]]]/.
    Thread[reduction[[2,"Masters"]]->vars])==value[[2,"Expression"]],{value,known}];
  solution=Quiet@Solve[eqs,vars];If[!MatchQ[solution,{{___Rule}}],Return[{}]];
  conditions=DeleteDuplicates@Flatten[#[[2,"KinematicConditions"]]&/@known,1];
  domain=And@@(#[[2,"ConvergenceDomain"]]&/@known);
  Do[expr=(master/.Thread[reduction[[2,"Masters"]]->vars])/.First[solution];
    If[!FreeQ[expr,Alternatives@@vars] || !completedFamilyIntegralExpressionQ[expr],Continue[]];
    AppendTo[values,FamilyIntegralEvaluationIR[{problem[[1]],master},<|
      "ProblemID"->problem[[1]],"ProblemSignature"->Hash[problem,"SHA256"],"Integral"->master,
      "Expression"->expr,"Normalization"->requirements["Normalization"],
      "KinematicConditions"->DeleteDuplicates@Join[requirements["KinematicConditions"],conditions],
      "ConvergenceDomain"->domain,"AnalyticContinuation"->
        "ExactLinearCombinationOfTheDeclaredAnalyticFamilies"|>]],{master,masters}];values
];

ClearAll[ibpCommonFamilyInvariants];
ibpCommonFamilyInvariants[projections_List] := Module[
  {symbols = <||>, substitutions, mapped},
  substitutions = Map[Function[projection,
    Map[Function[invariant, Module[{symbol = First[invariant], expression = Last[invariant]},
      If[MatchQ[expression,_IRScalarProduct] && TrueQ[Lookup[expression[[1, 2]], "Symmetric", False]],
        expression = IRScalarProduct[expression[[1]], Sequence @@ Sort[{expression[[2]], expression[[3]]}]]];
      (* Different workers can generate the same local symbol for different
         invariants. Allocate request-local symbols by definition, never name. *)
      If[!KeyExistsQ[symbols, expression],
        AssociateTo[symbols, expression -> Unique["EFTrix`Private`ibpi$", {Temporary}]]];
      symbol -> symbols[expression]
    ]], projection[[2, "ExternalKinematics"]]]
  ], projections];
  mapped = MapThread[Function[{projection, rules}, Module[{result = projection /. rules},
    (* ReplaceAll acts on association values; invariant dimensions use the
       invariant symbols as keys and therefore require an explicit key map. *)
    result[[2, "Problems"]] = Map[Function[problem,
      If[KeyExistsQ[problem[[2]], "KinematicInvariantDimensions"],
        IBPReductionProblemIR[problem[[1]], Append[problem[[2]],
          "KinematicInvariantDimensions" -> Association[
            Normal[problem[[2, "KinematicInvariantDimensions"]]] /. rules]]], problem]
    ], result[[2, "Problems"]]];
    result
  ]], {projections, substitutions}];
  <|"Projections" -> mapped,
    "ForwardRules" -> substitutions,
    "InverseRules" -> (Reverse /@ # & /@ substitutions)|>
];
