(* F(f(k)) = Integral[ds F(s) delta(s-f(k))].  Real scalar projections of
   integration momenta become marked linear cut denominators. This keeps a
   non-rational measurement inside its scalar integral while the momentum
   kernel is presented to ordinary reverse-unitarity IBP. *)
ClearAll[loopScalarDistributionData,loopScalarDistributionProjectionQ,
  loopScalarDistributionCoordinates,loopScalarDistributionRatios,
  loopScalarDistributionCausalDenominators];

(* F(D(k)) = Integral[ds F(s) delta(s-D(k))] keeps an original causal
   factor outside its real cut density. Rewrite its scalar base only; no
   sign, scale or declared Wilson-line damping coefficient is changed.
   This is needed only where one polynomial occurs with both boundary
   values, which one family line cannot hold distinct. A polynomial with a
   single prescription stays a family line carrying that prescription. *)
loopScalarDistributionCausalDenominators[expression_,cutLoops_List,virtualLoops_List] := Module[
  {poles,rules={},base,spaces,arguments,data,replacement,bases,negative,key},
  poles=DeleteDuplicates@Cases[expression,
    pole:(_IRPropagatorDenominator|_IRScalarPropagatorDenominator|
      IRTensor[_,{},_List,KeyValuePattern["AlgebraRole"->("LinearDenominator"|"ScalarDenominator")]]) /;
      loopScalarContainsLoopQ[pole,cutLoops] &&
        !loopScalarContainsLoopQ[pole,virtualLoops] &&
        MemberQ[{-1,1},loopScalarDenominatorPrescription[pole]]:>pole,{0,Infinity}];
  Do[
    replacement=Which[
      Head[pole]===IRPropagatorDenominator,
        spaces=DeleteDuplicates@Cases[pole[[1]],
          IRMomentum[_,space_]|IRExternalVector[_,space_,_Association]:>space,{0,Infinity}];
        If[Length[spaces]=!=1,Return[None,Module]];
        base=ReduceLorentzAlgebraIR[loopScalarSum[{
          IRScalarProduct[First[spaces],pole[[1]],pole[[1]]],
          loopScalarProduct[{IRScalar[-1],IRPower[pole[[2]],IRScalar[2]]}]}]];
        IRScalarPropagatorDenominator[base,pole[[3]],pole[[4]]],
      Head[pole]===IRScalarPropagatorDenominator,
        base=ReduceLorentzAlgebraIR[pole[[1]]];
        IRScalarPropagatorDenominator[base,pole[[2]],pole[[3]]],
      True,
        arguments=pole[[3]];data=pole[[4]];
        base=If[data["AlgebraRole"]==="LinearDenominator",
          ReduceLorentzAlgebraIR[IRScalarProduct[data["TensorSpace"],arguments[[1]],arguments[[2]]]],
          ReduceLorentzAlgebraIR[First[arguments]]];
        IRTensor["CausalScalarDenominator",{},{base,Last[arguments]},
          Append[data,"AlgebraRole"->"ScalarDenominator"]]
    ];
    If[FailureQ[base],Return[base,Module]];
    (* -D+i0 = -(D-i0): compare boundary values of one polynomial up to sign. *)
    negative=ReduceLorentzAlgebraIR[loopScalarProduct[{IRScalar[-1],base}]];
    If[FailureQ[negative],Return[negative,Module]];
    key=First[Sort[{base,negative}]];
    AppendTo[rules,<|"Rule"->(pole->replacement),"Base"->key,
      "Prescription"->If[key===base,1,-1]*loopScalarDenominatorPrescription[pole]|>],
    {pole,poles}];
  bases=Select[GatherBy[rules,#["Base"]&],Length[DeleteDuplicates[Lookup[#,"Prescription"]]]>1&];
  expression/.Lookup[Flatten[bases,1],"Rule",{}]
];

loopScalarDistributionProjectionQ[IRScalarProduct[_IRAlgebraSpace,left_,right_],loops_List] :=
  Xor[loopScalarContainsLoopQ[left,loops],loopScalarContainsLoopQ[right,loops]] &&
    FreeQ[{left,right},_IRDeclaredIntegral];
loopScalarDistributionProjectionQ[_,_] := False;

(* A/B inside a measurement is one coordinate, not two. On a real,
   sign-definite cut support insert |B| delta(t B-A); retaining B in the
   momentum kernel also retains any symbolic propagator power carried by B.
   Only independent affine numerator/denominator pairs are selected here.
   Other measurement factors continue through the scalar-coordinate route. *)
loopScalarDistributionRatios[input_Association,loops_List,weights_List] := Module[
  {candidates,external,records,u,shells,polynomials,rows,rank,rewritten=weights,
   variables={},dimensions={},cuts={},jacobians={},definitions={},numerator,inverse,denominator,
   parameter,changed,replace,orientation,a,b,scale,dimension,cut,row},
  candidates=DeleteDuplicates@Flatten[Cases[weights,IRProduct[factors_List]:>
    Flatten[Table[{n,d},
      {n,Select[factors,loopScalarDistributionProjectionQ[#,loops]&]},
      {d,Select[factors,MatchQ[#,IRPower[p_IRScalarProduct,-1|IRScalar[-1]] /;
        loopScalarDistributionProjectionQ[p,loops]]&]}],1],Infinity],1];
  If[candidates=!={},
    external=loopScalarExternalData[input,loops,input["Expression"]];
    If[FailureQ[external],Return[external]];
    records=external["Records"];
    u=Table[Unique["EFTrix`Private`scalar$",{Temporary}],loopScalarScalarCoordinateCount[loops,records]];
    shells=DeleteDuplicates@Cases[input["Expression"],IROnShellDelta[q_,IRScalar[0]] /;
      loopScalarContainsLoopQ[q,loops]:>q,Infinity];
    polynomials=loopScalarScalarProductU[#,#,loops,records,u]&/@shells;
    If[AnyTrue[polynomials,FailureQ],Return[SelectFirst[polynomials,FailureQ]]];
    rows=Coefficient[Expand[#],u]&/@polynomials;
    rank=If[rows==={},0,MatrixRank[rows]];
    Do[
      {numerator,inverse}=candidate;denominator=inverse[[1]];
      parameter=Unique["EFTrix`Private`projectionRatio$",{Temporary}];
      replace[expression_] := expression/.IRProduct[factors_List] /;
          MemberQ[factors,numerator] && MemberQ[factors,inverse] :>
        loopScalarProduct[Append[Fold[loopScalarRemoveFactorOnce,factors,
          {numerator,inverse}],IRScalar[parameter]]];
      changed=replace[rewritten];
      (* Do not split a ratio whose constituents are independently measured. *)
      If[changed===rewritten || !FreeQ[changed,numerator|denominator],Continue[]];
      orientation=loopScalarCutSupportOrientation[denominator,loops,{},input];
      If[orientation===0,Continue[]];
      {a,b}=Together[loopScalarScalarBaseToU[#,loops,records,u]]&/@{numerator,denominator};
      If[AnyTrue[{a,b},FailureQ],Return[SelectFirst[{a,b},FailureQ],Module]];
      If[MatrixRank[Join[rows,Coefficient[Expand[#],u]&/@{a,b}]]=!=rank+2,Continue[]];
      scale=PolynomialLCM[Denominator[a],Denominator[b]];
      If[!loopScalarPositiveUnderAssumptionsQ[scale,input],Continue[]];
      dimension=algebraMassDimension[loopScalarProduct[{numerator,inverse}],
        loopScalarParameterDeclarations[input]];
      If[FailureQ[dimension],Return[dimension,Module]];
      cut=IRScalarPropagatorDenominator[loopScalarProduct[{IRScalar[scale],
        loopScalarSum[{loopScalarProduct[{IRScalar[parameter],denominator}],
          loopScalarProduct[{IRScalar[-1],numerator}]}]}],1,IRPolePrescription[0]];
      AppendTo[cuts,cut];AppendTo[jacobians,loopScalarProduct[{IRScalar[scale orientation],denominator}]];
      AppendTo[definitions,parameter->loopScalarProduct[{numerator,inverse}]];
      AppendTo[variables,parameter];AppendTo[dimensions,dimension];rewritten=changed;
      row=Coefficient[Expand[scale*(parameter b-a)],u];AppendTo[rows,row];rank++,
      {candidate,candidates}]];
  <|"Expression"->If[variables==={},input["Expression"],loopScalarProduct[Join[
      {input["Expression"]/.Thread[weights->rewritten]},jacobians,cuts]]],
    "Weights"->rewritten,"Denominators"->cuts,"Variables"->variables,"Dimensions"->dimensions,
    "CoordinateDefinitions"->definitions|>
];

(* Choose independent projections modulo the on-shell equations. Giving
   dependent projections independent parameters would lose delta functions
   between those parameters under generic-kinematics IBP reduction. *)
loopScalarDistributionCoordinates[input_Association,loops_List,projections_List,extraCuts_List:{}] := Module[
  {external,records,u,shells,polynomials,rows,constants,targets,rank,
   parameters={},dimensions={},rules={},denominators={},definitions={},polynomial,row,constant,
   coefficients,parameter,scale,dimension,value,restore},
  If[projections==={},Return[<|"Rules"->{},"Denominators"->{},"Variables"->{},
    "Dimensions"->{},"CoordinateDefinitions"->{}|>,Module]];
  external=loopScalarExternalData[input,loops,input["Expression"]];
  If[FailureQ[external],Return[external,Module]];
  records=external["Records"];
  restore=Thread[Lookup[external["Invariants"],"Value"]->Lookup[external["Invariants"],"Expression"]];
  restore=Select[restore,MatchQ[First[#],_Symbol]&];
  u=Table[Unique["EFTrix`Private`scalar$",{Temporary}],loopScalarScalarCoordinateCount[loops,records]];
  shells=DeleteDuplicates@Cases[input["Expression"],IROnShellDelta[q_,IRScalar[0]] /;
    loopScalarContainsLoopQ[q,loops]:>q,Infinity];
  polynomials=Join[loopScalarScalarProductU[#,#,loops,records,u]&/@shells,
    loopScalarScalarBaseToU[#,loops,records,u]&/@extraCuts];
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
      AppendTo[definitions,parameter->loopScalarProduct[{IRScalar[scale],projection}]];
      AppendTo[denominators,IRScalarPropagatorDenominator[canonicalizeIRSum[{
        IRScalar[parameter],loopScalarProduct[{IRScalar[-scale],projection}]}],1,IRPolePrescription[0]]]
    ],{projection,projections}];
  <|"Rules"->rules,"Denominators"->denominators,"Variables"->parameters,"Dimensions"->dimensions,
    "CoordinateDefinitions"->definitions|>
];

loopScalarDistributionData[input_Association,liftPropagatorPowers_:False] := Module[
  {variables,momenta,held,loops,weights,projections,parameters,dimensions,
   rules,denominators,expression,representation,factors,remaining,binding,coordinates,ratios,projectedInput,
   causalProjections,virtualLoops},
  variables=input["Integration"]["Variables"];
  If[variables==={} || input["Expression"]===IRScalar[0],Return[None,Module]];
  If[!AllTrue[variables,MemberQ[{"Integration","CutIntegration","Outer"},#["Role"]] &&
      #["Domain"]==="Full" && #["Dimension"]===input["Integration"]["Dimension"]&],Return[None,Module]];
  momenta=Lookup[variables,"Variable"];
  (* Residual constraints hold their outer momenta fixed. Support inequalities
     remain weights of the integrated density; they do not fix a momentum. *)
  held=Select[momenta,!FreeQ[input["ResidualConstraints"],#]&];
  loops=Complement[momenta,held];
  If[loops==={} || !FreeQ[input["Expression"],_IRDeclaredIntegral],Return[None,Module]];
  virtualLoops=Intersection[loops,Lookup[Select[variables,#["Role"]==="Integration"&],"Variable",{}]];
  expression=loopScalarDistributionCausalDenominators[input["Expression"],
    Complement[loops,virtualLoops],virtualLoops];
  If[expression===None || FailureQ[expression],Return[expression,Module]];
  projectedInput=Append[input,"Expression"->expression];
  weights=DeleteDuplicates@Join[phaseSpaceOuterFactors[expression,loops],
    If[TrueQ[liftPropagatorPowers],Cases[expression,power:IRPower[_,exponent_] /;
      !IntegerQ[coefficientDomainToOrdinary[exponent]] &&
      loopScalarContainsLoopQ[power,loops]:>power,{0,Infinity}],{}]];
  ratios=loopScalarDistributionRatios[projectedInput,loops,weights];
  If[FailureQ[ratios],Return[ratios,Module]];
  weights=ratios["Weights"];projectedInput=Append[projectedInput,"Expression"->ratios["Expression"]];
  projections=DeleteDuplicates@Cases[weights,
    p_IRScalarProduct /; loopScalarContainsLoopQ[p,loops] :> p,Infinity];
  If[!AllTrue[projections,loopScalarDistributionProjectionQ[#,loops]&],Return[None,Module]];
  causalProjections=DeleteDuplicates@Cases[Cases[projectedInput["Expression"],
      pole:(_IRScalarPropagatorDenominator|IRTensor[_,{},_List,
        KeyValuePattern["AlgebraRole"->"ScalarDenominator"]]) /;
        !loopScalarContainsLoopQ[pole,virtualLoops] &&
          MemberQ[{-1,1},loopScalarDenominatorPrescription[pole]]:>pole,{0,Infinity}],
    projection_IRScalarProduct /;loopScalarContainsLoopQ[projection,loops]:>projection,Infinity];
  projections=DeleteDuplicates@Join[projections,causalProjections];
  coordinates=loopScalarDistributionCoordinates[projectedInput,loops,projections,ratios["Denominators"]];
  If[FailureQ[coordinates],Return[coordinates,Module]];
  parameters=Join[coordinates["Variables"],ratios["Variables"]];
  dimensions=Join[coordinates["Dimensions"],ratios["Dimensions"]];
  rules=coordinates["Rules"];
  (* New coordinate deltas still contain the momentum projection they fix.
     Only previously inserted ratio deltas consume the new coordinate rules. *)
  denominators=canonicalizeIR/@Join[coordinates["Denominators"],ratios["Denominators"]/.rules];
  expression=canonicalizeIR[projectedInput["Expression"]/.rules];
  remaining=Join[input,<|"Expression"->expression,"Integration"->Join[input["Integration"],<|
    "Variables"->Map[If[MemberQ[loops,#["Variable"]] && #["Role"]==="Outer",
      Append[#,"Role"->"CutIntegration"],#]&,variables]|>]|>];
  representation=loopScalarCovariantCutRepresentation[remaining,
    {"Integration","CutIntegration","Outer"},held];
  If[FailureQ[representation],Return[representation,Module]];
  factors=loopScalarFactorLoopPart[loopScalarProduct[
    Prepend[coordinates["Denominators"],representation["Expression"]]],loops];
  If[FailureQ[factors],Return[factors,Module]];
  binding=If[parameters==={},None,<|"Variables"->parameters,
    "Domains"->ConstantArray[{-Infinity,Infinity},Length[parameters]],
    "Properties"-><|"VariableDimensions"->dimensions,"Measure"->"Lebesgue",
      "CoordinateDefinitions"->Join[coordinates["CoordinateDefinitions"],ratios["CoordinateDefinitions"]],
      "ConvergenceConditions"->{},
      "AnalyticContinuation"->"MeromorphicContinuationFromJointConvergenceDomain"|>|>];
  <|"Input"->remaining,"Context"->Join[KeyDrop[representation,"Expression"],factors,<|
    "CutBases"->Join[representation["CutBases"],denominators],
    "ParameterIntegral"->binding,"ParameterDimensions"->AssociationThread[parameters,dimensions],
    "Assumptions"->(Element[#,Reals]&/@parameters)|>]|>
];
