(* Exact outer source integration after analytic master reconstruction.
   Completed master functions are coefficients of the remaining integral;
   this stage consumes their values without starting master evaluation. *)
(* Consume full supported momentum kernels and explicit scalar parameter
   integrals after source reconstruction.
   Their measure, convergence domain and continuation are supplied by the
   representation that introduced them. The Mellin-Barnes line receives
   the complete parameter kernel in its native scalar representation. *)
ClearAll[sourceIntegrationPrepare, sourceIntegrationEvaluate,sourceIntegrationCompute,sourceIntegrationResultValue,
  sourceIntegrationCombine,sourceIntegrationScalarForm,sourceIntegrationRename,
  sourceIntegrationRenameOrdered,sourceIntegrationRenameChart,
  sourceIntegrationRenameIndependentChart,sourceIntegrationSkeletonBody,sourceIntegrationCanonicalCandidate,
  sourceIntegrationCoordinateNormalize,sourceIntegrationCoordinatePrimitives,
  sourceIntegrationScalarRoots];

sourceIntegrationScalarRoots[integral_IRDeclaredIntegral] := {integral};
sourceIntegrationScalarRoots[expression:(_IRProduct|_IRSum)] :=
  Flatten[sourceIntegrationScalarRoots/@expression[[1]],1];
sourceIntegrationScalarRoots[ConditionalExpression[expression_,_]] := sourceIntegrationScalarRoots[expression];
sourceIntegrationScalarRoots[HoldPattern[Piecewise[pieces_List,default_]]] :=
  Flatten[sourceIntegrationScalarRoots/@Append[First/@pieces,default],1];
sourceIntegrationScalarRoots[_] := {};

sourceIntegrationCoordinatePrimitives[value_IRScalarProduct] := {value};
sourceIntegrationCoordinatePrimitives[_?AtomQ] := {};
sourceIntegrationCoordinatePrimitives[value_] :=
  DeleteDuplicates@Flatten[sourceIntegrationCoordinatePrimitives/@(List@@value),1];

(* Rational projection coordinates with a complete real-axis measure can
   describe the same integral in scaled or ratio variables. Express them in
   their independent primitive scalar products by solving their actual
   definitions. The original causal objects follow the substitution, and
   the full absolute Jacobian stays in the density. *)
sourceIntegrationCoordinateNormalize[integral_IRDeclaredIntegral,conditions_:True] := Module[
  {bound=integral[[1]],properties=integral[[4]],definitions,atoms,coordinates,
   native,equations,matrix,constants,solution,jacobian,rules,dimensions,body,
   inverseEquations,inverseMatrix,polynomials,coefficients,guards,scope},
  definitions=Lookup[properties,"CoordinateDefinitions",{}];
  If[Lookup[properties,"Measure",None]=!="Lebesgue" ||
      integral[[2]]=!=ConstantArray[{-Infinity,Infinity},Length[bound]] ||
      !MatchQ[definitions,{__Rule}] || Sort[First/@definitions]=!=Sort[bound],
    Return[integral]];
  definitions=ReduceLorentzAlgebraIR/@Lookup[Association[definitions],bound];
  If[AnyTrue[definitions,FailureQ],Return[integral]];
  atoms=Sort@DeleteDuplicates@Flatten[sourceIntegrationCoordinatePrimitives/@definitions,1];
  If[Length[atoms]=!=Length[bound] || !FreeQ[atoms,Alternatives@@bound],Return[integral]];
  dimensions=algebraMassDimension[#,{}]&/@atoms;
  If[AnyTrue[dimensions,FailureQ],Return[integral]];
  coordinates=Table[Unique["EFTrix`Private`sourcePrimitive$",{Temporary}],Length[bound]];
  native=wolframScalarExpression[definitions/.Thread[atoms->coordinates]];
  If[native===None,Return[integral]];
  equations=Together/@(bound-native);
  If[!AllTrue[equations,PolynomialQ[#,bound]&&
      Max[Total/@(First/@CoefficientRules[#,bound])]<=1&],Return[integral]];
  matrix=Coefficient[#,bound]&/@equations;
  If[TrueQ[Together[Det[matrix]]===0],Return[integral]];
  (* A local Jacobian alone does not prove a change of the full real axes.
     Affine equations in both coordinate sets supply rational inverses on
     their open charts. All omitted sets are zeros of nonzero polynomials. *)
  inverseEquations=Numerator[Together[#]]&/@equations;
  If[!AllTrue[inverseEquations,PolynomialQ[#,coordinates]&&
      Max[Total/@(First/@CoefficientRules[#,coordinates])]<=1&],Return[integral]];
  inverseMatrix=Coefficient[#,coordinates]&/@inverseEquations;
  If[TrueQ[Together[Det[inverseMatrix]]===0],Return[integral]];
  polynomials=Join[inverseEquations,Denominator[Together[#]]&/@native];
  If[!AllTrue[polynomials,PolynomialQ[#,Join[bound,coordinates]]&],Return[integral]];
  coefficients=Flatten[(Last/@CoefficientRules[#,Join[bound,coordinates]])&/@polynomials];
  guards=And@@MapThread[Function[{det,variables},
    Or@@(#!=0&/@(Last/@CoefficientRules[Numerator[Together[det]],variables]))],
    {{Det[matrix],Det[inverseMatrix]}, {coordinates,bound}}];
  guards=guards&&And@@(Or@@(#!=0&/@(Last/@CoefficientRules[#,Join[bound,coordinates]]))&/@
    (Denominator[Together[#]]&/@native));
  scope=wolframScalarNative[conditions&&And@@Lookup[properties,"ConvergenceConditions",{}]];
  If[!TrueQ[Refine[Element[coefficients,Reals]&&guards,scope]],Return[integral]];
  constants=equations/.Thread[bound->0];
  solution=Together/@LinearSolve[matrix,-constants];
  jacobian=Together@Det[Table[D[solution[[i]],coordinates[[j]]],
    {i,Length[bound]},{j,Length[bound]}]];
  If[TrueQ[jacobian===0],Return[integral]];
  rules=Select[Thread[bound->(solution/.Thread[coordinates->bound])],First[#]=!=Last[#]&];
  body=integralRenameBound[integral[[3]],rules];
  jacobian=Abs[jacobian/.Thread[coordinates->bound]];
  If[jacobian=!=1,body=canonicalizeIRProduct[{IRScalar[jacobian],body}]];
  properties=Join[integralRenameBound[properties,rules],<|
    "CoordinateDefinitions"->Thread[bound->atoms],"VariableDimensions"->dimensions|>];
  IRDeclaredIntegral[bound,integral[[2]],body,properties]
];

(* Scalar coordinates retain the projection they measure. Completed momentum
   integrations leave dummy momentum names only in those coordinate
   definitions; alpha-normalize these local names for the binder key without
   relabelling any free momentum in its actual density. *)
sourceIntegrationRenameOrdered[integral_IRDeclaredIntegral,variables_List] := Module[
  {renamed=integralRenameDeclared[integral,variables],properties,momenta,rules,freeData},
  properties=renamed[[4]];
  momenta=DeleteDuplicates@Cases[Lookup[properties,"CoordinateDefinitions",{}],
    momentum:IRMomentum[_IRDummyMomentum,_IRAlgebraSpace]:>momentum,Infinity];
  freeData={renamed[[2]],renamed[[3]],KeyDrop[properties,"CoordinateDefinitions"]};
  momenta=Select[momenta,FreeQ[freeData,#]&];
  rules=MapIndexed[#1->IRMomentum[IRDummyMomentum[{"SourceIntegralCoordinate",First[#2]}],#1[[2]]]&,momenta];
  IRDeclaredIntegral[renamed[[1]],renamed[[2]],renamed[[3]],KeySort[properties/.rules]]
];

(* Independent coordinates with explicit projection definitions can be
   presented in a different binder order. Match their actual rectangular
   measure by permuting the variables, bounds, dimensions and definitions
   together. The density follows the same renaming. Ordered fibres and
   binders without complete definitions keep their original order. *)
(* Determine the complete coordinate map and its Jacobian on a linear
   density placeholder. Its free momentum arguments retain the original
   scope. Apply the composed substitution to the full density only once. *)
sourceIntegrationRename[original_IRDeclaredIntegral,variables_List,conditions_:True] := Module[
  {integral=original,marker=Unique["EFTrix`Private`sourceDensity$",{Temporary}],template,renamed,data,body},
  template=ReplacePart[integral,3->IRScalar[marker[integral[[1]],sourceIntegrationSkeletonBody[integral]]]];
  renamed=sourceIntegrationRenameChart[sourceIntegrationCoordinateNormalize[
    sourceIntegrationRenameOrdered[template,variables],conditions],variables];
  data=With[{tag=marker},{
    First@Cases[renamed[[3]],HoldPattern[tag[coordinates_List,_List]]:>coordinates,Infinity],
    renamed[[3]]/.HoldPattern[tag[__]]->1}];
  body=canonicalizeIRProduct[{data[[2]],
    integralRenameBound[integral[[3]],Thread[integral[[1]]->data[[1]]]]}];
  IRDeclaredIntegral[renamed[[1]],renamed[[2]],body,renamed[[4]]]
];

(* The canonical binder order is decided by the domains and properties alone;
   the density only decides which local momentum labels are free. Order the
   candidates on that light skeleton and rename the complete density once. *)
sourceIntegrationSkeletonBody[integral_IRDeclaredIntegral] := Select[
  DeleteDuplicates@Cases[Lookup[integral[[4]],"CoordinateDefinitions",{}],
    momentum:IRMomentum[_IRDummyMomentum,_IRAlgebraSpace]:>momentum,Infinity],
  !FreeQ[integral[[3]],#]&];
sourceIntegrationCanonicalCandidate[integral_IRDeclaredIntegral,candidate_,choices_List] := With[
  {skeleton=sourceIntegrationSkeletonBody[integral]},
  candidate[First@SortBy[choices,With[{c=candidate[#,skeleton]},{c[[2]],Normal[c[[4]]]}]&],
    integral[[3]]]];

(* Independent coordinate definitions on identical axes only need canonical
   local momentum labels and a sorted coordinate list. Enumerate those labels,
   rather than every permutation of all coordinates and the entire density. *)
sourceIntegrationRenameIndependentChart[integral_IRDeclaredIntegral,variables_List] := Module[
  {properties=integral[[4]],bound=integral[[1]],momenta,freeData,dimensions,candidate},
  dimensions=Lookup[properties,"VariableDimensions",None];
  momenta=DeleteDuplicates@Cases[properties["CoordinateDefinitions"],
    momentum:IRMomentum[_IRDummyMomentum,_IRAlgebraSpace]:>momentum,Infinity];
  freeData={integral[[2]],integral[[3]],KeyDrop[properties,"CoordinateDefinitions"]};
  momenta=Select[momenta,FreeQ[freeData,#]&];
  candidate[permutation_,body_] := Module[{rules,definitions,order,permuted},
    rules=MapIndexed[#1->IRMomentum[IRDummyMomentum[{"SourceIntegralCoordinate",First[#2]}],#1[[2]]]&,permutation];
    definitions=Thread[bound->Lookup[Association[properties["CoordinateDefinitions"]],bound]]/.rules;
    order=Ordering[Last/@definitions];
    permuted=Join[properties,<|"CoordinateDefinitions"->definitions[[order]]|>,
      If[dimensions===None,<||>,<|"VariableDimensions"->dimensions[[order]]|>]];
    sourceIntegrationRenameOrdered[IRDeclaredIntegral[bound[[order]],
      integral[[2,order]],body,permuted],variables]];
  sourceIntegrationCanonicalCandidate[integral,candidate,Permutations[momenta]]
];

sourceIntegrationRenameChart[integral_IRDeclaredIntegral,variables_List] := Module[
  {bound=integral[[1]],properties=integral[[4]],definitions,dimensions,candidate},
  definitions=Lookup[properties,"CoordinateDefinitions",{}];
  dimensions=Lookup[properties,"VariableDimensions",None];
  If[Length[bound]<2||Lookup[properties,"Measure",None]=!="Lebesgue"||
      !MatchQ[definitions,{__Rule}]||
      Sort[First/@definitions]=!=Sort[bound]||
      !FreeQ[{integral[[2]],Last/@definitions},Alternatives@@bound]||
      Complement[Keys[properties],{"Measure","VariableDimensions","CoordinateDefinitions",
        "ConvergenceConditions","AnalyticContinuation"}]=!={}||
      (dimensions=!=None&&(!ListQ[dimensions]||Length[dimensions]=!=Length[bound])),
    Return[sourceIntegrationRenameOrdered[integral,variables]]];
  If[MatchQ[Last/@definitions,{__IRScalarProduct}] ||
      (SameQ@@integral[[2]] && FreeQ[KeyDrop[properties,
        {"CoordinateDefinitions","VariableDimensions"}],Alternatives@@bound]),
    Return[sourceIntegrationRenameIndependentChart[integral,variables]]];
  definitions=Association[definitions];
  candidate[permutation_,body_] := sourceIntegrationRenameOrdered[IRDeclaredIntegral[
    bound[[permutation]],integral[[2,permutation]],body,
    Join[properties,<|"CoordinateDefinitions"->(#->definitions[#]&/@bound[[permutation]])|>,
      If[dimensions===None,<||>,<|"VariableDimensions"->dimensions[[permutation]]|>]]],variables];
  sourceIntegrationCanonicalCandidate[integral,candidate,Permutations[Range[Length[bound]]]]
];

(* One source chain: supported algebraic fibres, the admitted Fourier
   scale if present, and supported Euler closure. All representation work
   belongs to this chain; no smaller result is admitted on a failed closure. *)
sourceIntegrationScalarForm[expression_,variables_List,domains_List,conditions_] := Module[
  {peeled,chart,euler,coordinates,kernel,bounds,convergence,continuation={},scope},
  peeled=sourceEulerPeel[expression,variables,domains,conditions,variables];
  If[!AssociationQ[peeled],Return[peeled]];
  {kernel,coordinates,bounds}=Lookup[peeled,{"Expression","Coordinates","Domains"}];
  convergence=peeled["ConvergenceDomain"];
  If[coordinates=!={},
    scope=conditions&&convergence;
    If[sourceSeparableFourierShapeQ[kernel,coordinates,bounds],
      chart=sourceSeparableFourierForm[kernel,coordinates,bounds,scope];
      If[!AssociationQ[chart],Return[None]];
      kernel=chart["Expression"];coordinates={};bounds={},
      If[!FreeQ[kernel,Power[E,arg_]/;!FreeQ[arg,Alternatives@@coordinates]],
        chart=sourceFourierChart[kernel,coordinates,bounds,scope];
        If[!AssociationQ[chart],Return[None]];
        {kernel,coordinates,bounds}=Lookup[chart,{"Expression","Coordinates","Domains"}],
        chart=None]];
    If[AssociationQ[chart],
      convergence=convergence&&chart["ConvergenceDomain"];
      AppendTo[continuation,chart["AnalyticContinuation"]]]];
  If[coordinates=!={},
    euler=sourceEulerForm[kernel,coordinates,bounds,conditions&&convergence];
    If[!AssociationQ[euler],Return[euler]];
    kernel=euler["Expression"];convergence=convergence&&euler["ConvergenceDomain"]];
  If[!sourceFourierInitialDomainQ[convergence,conditions],Return[None]];
  AppendTo[continuation,"MeromorphicContinuationOfTheSupportedEulerMellinBarnesIntegrals"];
  <|"Expression"->kernel,"AnalyticContinuation"->DeleteDuplicates[continuation]|>
];



(* Finite linearity on identical domains does not change the integration
   order. Alpha-rename only bound variables, factor common outer objects
   (including the still unperformed momentum measure), and give the engine
   the sum of the kernels together with their actual coefficients. *)
sourceIntegrationCombine[IRProduct[factors_List],conditions_:True] :=
  canonicalizeIRProduct[sourceIntegrationCombine[#,conditions]&/@factors];
sourceIntegrationCombine[expression_IRSum,conditions_:True] := Module[
  {terms, variables, records, groups},
  terms = If[MatchQ[expression, IRSum[_List]], expression[[1]], {expression}];
  variables = Table[Unique["EFTrix`Private`parameter$",{Temporary}],
    Max[Prepend[Cases[expression, IRDeclaredIntegral[v_List, _, _, _] :> Length[v],
      {0, Infinity}], 0]]];
  records = Map[Function[term, Module[{factors, positions, integral, rename},
    factors = If[MatchQ[term, IRProduct[_List]], term[[1]], {term}];
    positions = Flatten@Position[factors,
      i_IRDeclaredIntegral /; FreeQ[i[[3]], _IRDeclaredIntegral], {1}];
    If[Length[positions] =!= 1, Return[<|"Term" -> term|>, Module]];
    integral = factors[[First[positions]]];
    rename=sourceIntegrationRename[integral,Take[variables,Length[integral[[1]]]],conditions];
    <|"Term" -> term, "Key" -> {Length[integral[[1]]], rename[[2]],rename[[4]]},
      "Integrand" -> rename[[3]],
      "Factors" -> Delete[factors, First[positions]]|>]], terms];
  groups = GatherBy[MapIndexed[Append[#1,"GroupKey"->
    If[KeyExistsQ[#1,"Key"],#1["Key"],First[#2]]]& ,records],#["GroupKey"]&];
  canonicalizeIRSum[Map[Function[group, Module[{common, coefficients, body, key},
    If[Length[group] === 1, Return[First[group]["Term"], Module]];
    key = First[group]["Key"];
    common = Fold[Intersection, Lookup[group, "Factors"]];
    coefficients = canonicalizeIRProduct[
      Fold[loopScalarRemoveFactorOnce, #["Factors"], common]] & /@ group;
    If[! AllTrue[coefficients,
        AssociationQ[wolframScalarIntegralData[#, Take[variables, key[[1]]], True]] &],
      Return[canonicalizeIRSum[Lookup[group, "Term"]], Module]];
    body = canonicalizeIRSum[MapThread[
      canonicalizeIRProduct[{#1, #2}] &, {coefficients, Lookup[group, "Integrand"]}]];
    canonicalizeIRProduct[Append[common,
      IRDeclaredIntegral[Take[variables, key[[1]]], key[[2]], body, key[[3]]]]]
  ]], groups]]
];
(* A binding remains the same mathematical domain when reconstruction has
   already combined its components. Normalize its projection coordinates even
   when no sum of separate declared integrals remains to trigger grouping. *)
sourceIntegrationCombine[integral_IRDeclaredIntegral,conditions_:True] :=
  sourceIntegrationCoordinateNormalize[integral,conditions];
sourceIntegrationCombine[expression_,_:True] := expression;

sourceIntegrationCompute[source_Association] := Module[
  {input=source,integrals, rules = {}, branches = {}, supportRules={},assumptions, properties, scalar, native,
   initialDomain, value, expression, remaining, valid, kernel,chart,pair,scalarRoots},
  expression=sourceScalarEnergySupport[input["Expression"],
    Lookup[Lookup[input,"ConstraintReduction",<||>],"PositiveEnergyProjectionDirections",{}],
    Lookup[input,"Assumptions",True]];
  expression = sourceIntegrationCombine[expression,Lookup[input,"Assumptions",True]];
  If[FailureQ[expression], Return[expression]];
  If[expression===IRScalar[0],
    Return[<|"Expression"->expression,"BranchConventions"->{}|>]];
  integrals = DeleteDuplicates@Cases[expression,
    integral_IRDeclaredIntegral /; FreeQ[integral[[3]], _IRDeclaredIntegral] :> integral,
    {0, Infinity}];
  scalarRoots=If[input["Integration"]["Variables"]==={} &&
      input["ResidualConstraints"]==={} && input["CutCount"]===0,
    sourceIntegrationScalarRoots[expression],{}];
  Do[
    properties = integral[[4]];
    If[Lookup[properties, "Measure", None] =!= "Lebesgue" ||
        ! MatchQ[integral[[1]], {__Symbol}], Continue[]];
    assumptions = And @@ Join[{Lookup[input, "Assumptions", True]},
      Lookup[Lookup[input, "AnalyticContext", <||>], "Conditions", {}]];
    initialDomain = assumptions && And @@ Lookup[properties, "ConvergenceConditions", {}];
    chart=sourceScalarShellIntegral[integral,initialDomain];
    If[chart===None,chart=sourceScalarDeltaZeroIntegral[integral,initialDomain]];
    If[FailureQ[chart],Return[chart,Module]];
    If[AssociationQ[chart],
      AppendTo[rules,integral->chart["Expression"]];
      supportRules=Join[supportRules,chart["SupportRules"]];
      AppendTo[branches,chart["AnalyticContinuation"]];Continue[]];
    If[!FreeQ[integral[[3]],IRPolePrescription[sign_]/;sign=!=0],
      chart=None;
      If[MemberQ[scalarRoots,integral],
        chart=sourceCausalConvolutionIntegral[integral,initialDomain];
        If[chart===None,chart=sourceCausalCompactSphereIntegral[integral,initialDomain]];
        If[chart===None,chart=sourceCausalDirichletOrbitIntegral[integral,initialDomain]];
        If[chart===None,chart=sourceCausalHomogeneousConeIntegral[integral,initialDomain]];
        If[chart===None,chart=sourceCausalQuadraticConeIntegral[integral,initialDomain]];
        If[chart===None,chart=sourceCausalSeparatedIntegral[integral,initialDomain]]];
      If[chart===None,chart=sourceEndpointBoundaryIntegral[integral,initialDomain]];
      If[chart===None,
        chart=sourceCausalEulerIntegral[integral,initialDomain];
        If[FailureQ[chart],Return[chart,Module]];
        If[AssociationQ[chart],
          AppendTo[rules,integral->chart["Expression"]];
          AppendTo[branches,chart["AnalyticContinuation"]];Continue[]]];
      If[FailureQ[chart],Return[chart,Module]];
      If[!AssociationQ[chart],Continue[]];
      value=ibpSourceAnalyticExpression[
        ConditionalExpression[chart["Expression"],chart["Conditions"]],chart["RestoreRules"]];
      If[FailureQ[value],Return[value,Module]];
      AppendTo[rules,integral->value];AppendTo[branches,chart["AnalyticContinuation"]];
      Continue[]];
    native = wolframScalarIntegralData[integral[[3]], integral[[1]],
      {assumptions, initialDomain},integral[[2]]];
    If[FailureQ[native], Return[native, Module]];
    If[native === None, Continue[]];
    scalar = native["Expression"];
    {assumptions, initialDomain} = native["Conditions"];
    kernel=analyticIntegralKernel[scalar,integral[[1]],native["Domains"],assumptions];
    If[FailureQ[kernel],Return[kernel,Module]];
    If[kernel===None,Continue[]];
    {scalar,valid}=kernel;
    If[Block[{$Assumptions = True}, TrueQ[FullSimplify[Not[initialDomain]]]], Continue[]];
    chart=sourceIntegrationScalarForm[scalar,integral[[1]],native["Domains"],initialDomain&&valid];
    If[FailureQ[chart],Return[chart,Module]];
    If[!AssociationQ[chart],Continue[]];
    properties=Join[properties,<|"AnalyticContinuation"->chart["AnalyticContinuation"]|>];
    value=chart["Expression"];
    If[FailureQ[value], Return[value, Module]];
    If[value === None, Continue[]];
    (* Admission is for the entire declared integral. A coordinate change or
       a closed Fourier radial factor by itself is not a completed route. *)
    If[!FreeQ[value,_Inactive|_Integrate|_Sum|_SeriesData|_MellinTransform|
        _MellinConvolve|_InverseMellinTransform],Continue[]];
    (* Only an explicitly declared continuation permits removing a convergence
       condition implied by the integral's initial domain. Other conditions
       from the engine remain part of the returned expression. *)
    If[FreeQ[value,_IRDeclaredIntegral] && KeyExistsQ[properties, "AnalyticContinuation"],
      pair=analyticConditionalData[value];
      value=ConditionalExpression[pair[[1]],Refine[pair[[2]],initialDomain]];
      AppendTo[branches, properties["AnalyticContinuation"]]];
    value = ibpSourceAnalyticExpression[ConditionalExpression[value,valid], native["RestoreRules"]];
    If[FailureQ[value], Return[value, Module]];
    If[integralSameBoundQ[integral,value],Continue[]];
    AppendTo[rules, integral -> value],
    {integral, integrals}];
  If[rules === {}, Return[None]];
  expression = canonicalizeIR[expression /. rules];
  If[FailureQ[expression], Return[expression]];
  If[expression===IRScalar[0],
    Return[<|"Expression"->expression,"BranchConventions"->DeleteDuplicates[branches]|>]];
  remaining = Join[input, <|"Expression" -> expression,
    "CutCount"->Length@DeleteDuplicates@Cases[expression,_IROnShellDelta,{0,Infinity}],
    "Integration" -> Join[input["Integration"], <|"DeclaredSubintegrals" ->
      DeleteDuplicates@Cases[expression, _IRDeclaredIntegral, {0, Infinity}],
      "SupportFactors"->DeleteCases[canonicalizeIR[#/.supportRules]&/@
        input["Integration"]["SupportFactors"],IRScalar[1]]|>]|>];
  If[remaining["Integration"]["Variables"] === {} &&
      remaining["Integration"]["DeclaredSubintegrals"] === {} &&
      remaining["ResidualConstraints"] === {} && remaining["CutCount"] === 0 &&
      remaining["Integration"]["SupportFactors"] === {},
    Return[<|"Expression" -> expression, "BranchConventions" -> DeleteDuplicates[branches]|>]];
  <|"Remainder" -> remaining, "BranchConventions" -> DeleteDuplicates[branches]|>
];

sourceIntegrationResultValue[prepared_Association] :=
  If[KeyExistsQ[prepared, "Expression"],
    IntegralReductionValue[prepared["Expression"],
      <|"BranchConventions" -> prepared["BranchConventions"]|>],
    IntegralReductionRemainder[prepared["Remainder"],
      <|"BranchConventions" -> prepared["BranchConventions"]|>]];
