(* F(f(k)) = Integral[ds F(s) delta(s-f(k))].  Real scalar projections of
   integration momenta become marked linear cut denominators. This keeps a
   non-rational measurement inside its scalar integral while the momentum
   kernel is presented to ordinary reverse-unitarity IBP. *)
ClearAll[loopScalarDistributionData,loopScalarDistributionProjectionQ,
  loopScalarDistributionCoordinates];

loopScalarDistributionProjectionQ[IRScalarProduct[_IRAlgebraSpace,left_,right_],loops_List] :=
  Xor[loopScalarContainsLoopQ[left,loops],loopScalarContainsLoopQ[right,loops]] &&
    FreeQ[{left,right},_IRDeclaredIntegral];
loopScalarDistributionProjectionQ[_,_] := False;

(* Choose independent projections modulo the on-shell equations. Giving
   dependent projections independent parameters would lose delta functions
   between those parameters under generic-kinematics IBP reduction. *)
loopScalarDistributionCoordinates[input_Association,loops_List,projections_List] := Module[
  {external,records,u,shells,polynomials,rows,constants,targets,rank,
   parameters={},dimensions={},rules={},denominators={},polynomial,row,constant,
   coefficients,parameter,scale,dimension,value,restore},
  If[projections==={},Return[<|"Rules"->{},"Denominators"->{},"Variables"->{},
    "Dimensions"->{}|>,Module]];
  external=loopScalarExternalData[input,loops,input["Expression"]];
  If[FailureQ[external],Return[external,Module]];
  records=external["Records"];
  restore=Thread[Lookup[external["Invariants"],"Value"]->Lookup[external["Invariants"],"Expression"]];
  restore=Select[restore,MatchQ[First[#],_Symbol]&];
  u=Table[Unique["EFTrix`Private`scalar$",{Temporary}],loopScalarScalarCoordinateCount[loops,records]];
  shells=DeleteDuplicates@Cases[input["Expression"],IROnShellDelta[q_,IRScalar[0]] /;
    loopScalarContainsLoopQ[q,loops]:>q,Infinity];
  polynomials=loopScalarScalarProductU[#,#,loops,records,u]&/@shells;
  If[AnyTrue[polynomials,FailureQ],Return[SelectFirst[polynomials,FailureQ],Module]];
  rows={};constants={};targets={};rank=0;
  Do[row=Coefficient[shellPolynomial,u];
    If[MatrixRank[Append[rows,row]]>rank,
      AppendTo[rows,row];AppendTo[constants,shellPolynomial/.Thread[u->0]];
      AppendTo[targets,0];rank++],{shellPolynomial,polynomials}];
  Do[
    polynomial=Together[loopScalarScalarProductU[projection[[2]],projection[[3]],loops,records,u]];
    If[FailureQ[polynomial],Return[polynomial,Module]];
    row=Coefficient[Expand[polynomial],u];constant=polynomial/.Thread[u->0];
    If[MatrixRank[Append[rows,row]]===rank,
      coefficients=LinearSolve[Transpose[rows],row];
      value=Together[constant+coefficients.(targets-constants)];
      AppendTo[rules,projection->ibpSourceScalarExpression[value,restore]],
      (* Clear scalar coefficient denominators by choosing the coordinate
         itself, rather than rescaling a delta after its insertion. *)
      scale=Denominator[polynomial];
      parameter=Unique["EFTrix`Private`projection$",{Temporary}];
      dimension=algebraMassDimension[loopScalarProduct[{IRScalar[scale],projection}],
        loopScalarParameterDeclarations[input]];
      If[FailureQ[dimension],Return[dimension,Module]];
      AppendTo[parameters,parameter];AppendTo[dimensions,dimension];
      AppendTo[rows,scale row];AppendTo[constants,scale constant];AppendTo[targets,parameter];rank++;
      AppendTo[rules,projection->IRScalar[parameter/scale]];
      AppendTo[denominators,IRScalarPropagatorDenominator[canonicalizeIRSum[{
        IRScalar[parameter],loopScalarProduct[{IRScalar[-scale],projection}]}],1,IRPolePrescription[0]]]
    ],{projection,projections}];
  <|"Rules"->rules,"Denominators"->denominators,"Variables"->parameters,"Dimensions"->dimensions|>
];

loopScalarDistributionData[input_Association,liftPropagatorPowers_:False] := Module[
  {variables,momenta,held,loops,weights,projections,parameters,dimensions,
   rules,denominators,expression,representation,factors,remaining,binding,coordinates},
  variables=input["Integration"]["Variables"];
  If[variables==={} || input["Expression"]===IRScalar[0],Return[None,Module]];
  If[!AllTrue[variables,MemberQ[{"Integration","CutIntegration","Outer"},#["Role"]] &&
      #["Domain"]==="Full" && #["Dimension"]===input["Integration"]["Dimension"]&],Return[None,Module]];
  momenta=Lookup[variables,"Variable"];
  (* A constraint on an outer momentum remains outside this family. Its
     unconstrained companion momenta can still be reduced at fixed values. *)
  held=Select[momenta,!FreeQ[{input["ResidualConstraints"],
    input["Integration"]["SupportFactors"]},#]&];
  loops=Complement[momenta,held];
  If[loops==={} || !FreeQ[input["Expression"],_IRDeclaredIntegral],Return[None,Module]];
  weights=DeleteDuplicates@Join[phaseSpaceOuterFactors[input["Expression"],loops],
    If[TrueQ[liftPropagatorPowers],Cases[input["Expression"],power:IRPower[_,exponent_] /;
      !IntegerQ[coefficientDomainToOrdinary[exponent]] &&
      loopScalarContainsLoopQ[power,loops]:>power,{0,Infinity}],{}]];
  projections=DeleteDuplicates@Cases[weights,
    p_IRScalarProduct /; loopScalarContainsLoopQ[p,loops] :> p,Infinity];
  If[!AllTrue[projections,loopScalarDistributionProjectionQ[#,loops]&],Return[None,Module]];
  coordinates=loopScalarDistributionCoordinates[input,loops,projections];
  If[FailureQ[coordinates],Return[coordinates,Module]];
  parameters=coordinates["Variables"];dimensions=coordinates["Dimensions"];
  rules=coordinates["Rules"];denominators=coordinates["Denominators"];
  expression=canonicalizeIR[input["Expression"]/.rules];
  remaining=Join[input,<|"Expression"->expression,"Integration"->Join[input["Integration"],<|
    "Variables"->Map[If[MemberQ[loops,#["Variable"]] && #["Role"]==="Outer",
      Append[#,"Role"->"CutIntegration"],#]&,variables]|>]|>];
  representation=loopScalarCovariantCutRepresentation[remaining,
    {"Integration","CutIntegration","Outer"},held];
  If[FailureQ[representation],Return[representation,Module]];
  factors=loopScalarFactorLoopPart[loopScalarProduct[
    Prepend[denominators,representation["Expression"]]],loops];
  If[FailureQ[factors],Return[factors,Module]];
  binding=If[parameters==={},None,<|"Variables"->parameters,
    "Domains"->ConstantArray[{-Infinity,Infinity},Length[parameters]],
    "Properties"-><|"VariableDimensions"->dimensions,"Measure"->"Lebesgue",
      "ConvergenceConditions"->{},
      "AnalyticContinuation"->"MeromorphicContinuationFromJointConvergenceDomain"|>|>];
  <|"Input"->remaining,"Context"->Join[KeyDrop[representation,"Expression"],factors,<|
    "CutBases"->Join[representation["CutBases"],denominators],
    "ParameterIntegral"->binding,"ParameterDimensions"->AssociationThread[parameters,dimensions],
    "Assumptions"->(Element[#,Reals]&/@parameters)|>]|>
];
