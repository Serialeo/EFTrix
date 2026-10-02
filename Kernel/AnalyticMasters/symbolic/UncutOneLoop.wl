(* The massless uncut bubble is an endpoint-monomial Euler integral.
   Its Schwinger scale and beta integrals give Gamma functions at full D.
   The common quadratic prescription fixes the two timelike boundary values;
   no expansion or sign inferred from the physical process is used. *)
ClearAll[ibpUncutOneLoopChart,ibpUncutOneLoopInput];

ibpUncutOneLoopChart[problem_IBPReductionProblemIR,integral_IBPIntegralIR] := Module[
  {data=problem[[2]],powers,active,loop,quadratic,coefficients,shifts,factors,
   invariant,dimension,total,exponent,sigma,prefactor,boundary,conditions,
   continuationDimension=Unique["bubbleDimension$",{Temporary}]},
  If[Length[data["LoopMomenta"]]=!=1 || AnyTrue[data["Cut"],#=!=0&],Return[None]];
  powers=ibpIntegralEffectivePowers[integral,data];
  active=Select[Range[Length[powers]],powers[[#]]=!=0&];
  If[Length[active]=!=2 || !AllTrue[powers[[active]],IntegerQ[#]&&#>0&],Return[None]];
  sigma=DeleteDuplicates[data["Prescription"][[active]]];
  If[Length[sigma]=!=1 || !MemberQ[{-1,1},First[sigma]],Return[None]];
  sigma=First[sigma];loop=First[data["LoopMomenta"]];
  quadratic=oneLoopEulerQuadraticData[#,loop,data["ExternalMomenta"],
    data["ScalarProducts"],data["Parameters"]]&/@data["Propagators"][[active]];
  If[AnyTrue[quadratic,!AssociationQ[#]&] ||
      AnyTrue[quadratic,Together[#["MassSquared"]]=!=0&],Return[None]];
  coefficients=Coefficient[#["Momentum"],loop]&/@quadratic;
  If[MemberQ[coefficients,0],Return[None]];
  shifts=MapThread[Expand[#1["Momentum"]/#2-loop]&,{quadratic,coefficients}];
  factors=MapThread[Together[#1["Factor"] #2^2]&,{quadratic,coefficients}];
  invariant=Together[Expand[(shifts[[1]]-shifts[[2]])^2]/.data["ScalarProducts"]];
  If[invariant===0 || !FreeQ[invariant,Alternatives@@Join[{loop},data["ExternalMomenta"]]],Return[None]];
  dimension=data["Dimension"];total=Total[powers[[active]]];exponent=dimension/2-total;
  (* Specialization is a value of the JOINT meromorphic Gamma quotient.
     A numeric D can be a removable common pole; do not evaluate its
     individual Gamma factors before taking that value. *)
  prefactor=With[{d=continuationDimension},I sigma (-1)^total Pi^(d/2) *
    Times@@MapThread[Power,{factors,-powers[[active]]}] *
    Gamma[total-d/2] Times@@(Gamma/@(powers[[active]]+d/2-total))/
      (Times@@(Gamma/@powers[[active]]) Gamma[d-total])];
  prefactor=If[NumberQ[dimension],Limit[prefactor,continuationDimension->dimension],
    prefactor/.continuationDimension->dimension];
  boundary=Piecewise[{{(-invariant)^exponent,invariant<0},
    {Exp[-I sigma Pi exponent] invariant^exponent,invariant>0}}];
  conditions=Element[Join[{invariant},factors],Reals] && invariant!=0 && And@@(#>0&/@factors);
  <|"Expression"->prefactor boundary,"Conditions"->conditions,
    "ConvergenceDomain"->Re[dimension]>0 && Re[exponent]<0 &&
      And@@(Re[#]>0&/@(powers[[active]]+exponent))|>
];

ibpUncutOneLoopInput[chart_Association,requirements_Association,backend_] :=
  <|"Input"-><|"Operation"->"MellinBarnes","Form"->
      <|"Factor"->chart["Expression"],"Forms"->{},"Conditions"->chart["Conditions"]|>,
    "SectorConditions"->{},"Conditions"->And@@requirements["KinematicConditions"]|>,
    "Prefactor"->1,"Support"->IRScalar[1],"Backend"->backend,
    "KinematicConditions"->requirements["KinematicConditions"],
    "ConvergenceDomain"->chart["ConvergenceDomain"],
    "AnalyticContinuation"->"MeromorphicContinuationOfTheEulerBubbleWithItsCommonQuadraticPrescription"|>;
