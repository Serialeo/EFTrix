(* The original integral is the common input for direct evaluation and
   integral-defined boundaries. Geometry is owned by one mathematical family;
   no candidate reaches into another candidate's private implementation. *)
ClearAll[ibpWithFamilyIntegration,ibpFamilyIntegralInput,ibpFamilyIntegralInputData,ibpFamilyIntegralValue];
ibpWithFamilyIntegration[problem_IBPReductionProblemIR,conditions_,body_Function] :=
  ibpWithPositiveCutGeometry[problem,Function[coordinate,Module[{geometry=<||>,gram},
    gram[integral_IBPIntegralIR] := Module[{powers,active,key},
      powers=ibpIntegralEffectivePowers[integral,problem[[2]]];
      active=Union[Flatten@Position[problem[[2,"Cut"]],1],Flatten@Position[powers,p_/;p=!=0,{1},Heads->False]];
      key=With[{indices=active},HoldComplete[indices]];
      If[!KeyExistsQ[geometry,key],AssociateTo[geometry,key->ibpFamilyScalarGeometry[problem,conditions,active]]];
      geometry[key]];
    WithCleanup[body[coordinate,gram],Clear[geometry,gram]]
  ]]];

ibpFamilyIntegralInput[problem_IBPReductionProblemIR,integral_IBPIntegralIR,
    requirements_Association,execution_Association,coordinate_,gram_] :=
  Block[{$executionLogContext=Append[$executionLogContext,"Master"->ToString[integral,InputForm]]},
    executionLogSpan["MasterInput",<||>,Module[{result},
      result=ibpFamilyIntegralInputData[problem,integral,requirements,execution,coordinate,gram];
      If[AssociationQ[result] && $executionLogDirectory=!=None,
        result=Append[result,"Input"->Append[result["Input"],
          "LogContext"-><|"Master"->ToString[integral,InputForm]|>]]];
      result]]];

ibpFamilyIntegralInputData[problem_IBPReductionProblemIR,integral_IBPIntegralIR,
    requirements_Association,execution_Association,coordinate_,gram_] := Module[
  {data=problem[[2]],backend,powers,coordinates,input,domain,conditions,prefactor,g,sectors},
  backend=Lookup[execution,"AnalyticBackend",None];If[backend===None,Return[None]];
  If[AnyTrue[data["Cut"],#=!=0&],
    coordinates=If[coordinate===Automatic,ibpPositiveCutCoordinates[problem,integral],coordinate[integral,{}]];
    If[FailureQ[coordinates],Return[coordinates]];
    If[coordinates=!=None,coordinates=Append[coordinates,"Conditions"->
      (coordinates["Conditions"]&&And@@requirements["KinematicConditions"])]];
    input=If[coordinates===None,None,ibpPositiveCutIntegralData[coordinates,Lookup[backend[[2]],"Packages",<||>]]];
    If[FailureQ[input],Return[input]];
    If[!AssociationQ[input] || !KeyExistsQ[input,"ConvergenceDomain"],
      g=gram[integral];If[g===None || FailureQ[g],Return[g]];
      sectors=ibpFamilyCutInput[problem,integral,And@@requirements["KinematicConditions"],g];
      If[sectors===None || FailureQ[sectors],Return[sectors]];
      Return[<|"Input"->If[Length[sectors]===1,KeyDrop[First[sectors],"Support"],
          <|"Operation"->"Batch","CommonInput"-><||>,"Inputs"->(KeyDrop[#,"Support"]&/@sectors)|>],
        "ConvergenceDomain"->g["Conditions"],"ValueConditions"->None,"Prefactor"->1,
        "KinematicConditions"->analyticConditionList[g["Conditions"]],
        "Support"->If[Length[sectors]===1,First[sectors]["Support"],Lookup[sectors,"Support"]],
        "Backend"->backend,"AnalyticContinuation"->"OriginalPositiveEnergyDistributionOnTheDeclaredRealGramChart"|>]];
    domain=input["ConvergenceDomain"];
    If[TrueQ[FullSimplify[Not[domain],Assumptions->And@@requirements["KinematicConditions"]]],Return[None]];
    conditions=Lookup[input,"ContinuationConditions",input["Conditions"]];
    prefactor=If[input["Operation"]==="FeynmanIntegral",input["Prefactor"],1];
    Return[<|"Input"->KeyDrop[input,{"Support","ConvergenceDomain"}],
      "ConvergenceDomain"->domain,"ValueConditions"->conditions,"Prefactor"->prefactor,
      "Support"->coordinates["Support"],"Backend"->backend,
      "AnalyticContinuation"->
        "JointMeromorphicContinuationOfTheDimensionallyDefinedFutureConeConvolutionWithPrincipalUncutPowers"|>]];
  (* GFAD is an ordinary causal denominator, never a positive-energy cut. *)
  If[!KeyExistsQ[Lookup[backend[[2]],"Packages",<||>],"FeynCalc"],Return[None]];
  powers=ibpIntegralEffectivePowers[integral,data];
  If[!AllTrue[Pick[data["Prescription"],#=!=0&/@powers],MemberQ[{-1,1},#]&] ||
      Length[DeleteDuplicates[Pick[data["Prescription"],#=!=0&/@powers]]]>1,Return[None]];
  <|"Input"-><|"Operation"->"FeynmanIntegral","Propagators"->data["Propagators"],
      "Powers"->powers,"LoopMomenta"->data["LoopMomenta"],"ExternalMomenta"->data["ExternalMomenta"],
      "ScalarProducts"->data["ScalarProducts"],"Dimension"->data["Dimension"],
      "Prescription"->data["Prescription"],"Conditions"->And@@requirements["KinematicConditions"]|>,
    "ConvergenceDomain"->True,"ValueConditions"->None,"Prefactor"->1,"Support"->None,
    "Backend"->backend,"AnalyticContinuation"->"FeynmanPrescriptionFromConvergentParameterIntegral"|>
];
(* Assemble an already computed scalar. This operation never starts a
   backend; batch members retain their own support and continuation domain. *)
ibpFamilyIntegralValue[problem_IBPReductionProblemIR,integral_IBPIntegralIR,
    requirements_Association,data_Association,value_] := Module[
  {normalization,expression,scalar=value,condition=True,baseConditions},
  If[scalar===None || FailureQ[scalar],Return[scalar]];
  baseConditions=Lookup[data,"KinematicConditions",requirements["KinematicConditions"]];
  If[!ListQ[data["Support"]],
    {scalar,condition}=analyticConditionalData[scalar];
    condition=Block[{$Assumptions=True},Simplify[analyticDomainCondition[condition],Assumptions->
      If[data["ValueConditions"]===None,And@@baseConditions,data["ValueConditions"]]]];
    If[condition===False,Return[Failure["InconsistentFamilyValueDomain",<||>]]]];
  normalization=If[requirements["Normalization"]==="MinkowskiDMeasure",1,
    (I Pi^(problem[[2,"Dimension"]]/2))^-Length[problem[[2,"LoopMomenta"]]]];
  If[ListQ[data["Support"]],
    If[!ListQ[scalar] || Length[scalar]=!=Length[data["Support"]] || MemberQ[scalar,None],Return[None]];
    expression=IRSum[MapThread[Function[{v,s},With[{pair=analyticConditionalData[v]},
      ConditionalExpression[IRProduct[{IRScalar[normalization data["Prefactor"] pair[[1]]],s}],pair[[2]]]]],{scalar,data["Support"]}]],
    expression=normalization data["Prefactor"] scalar;
    If[data["Support"]=!=None,expression=IRProduct[{IRScalar[expression],data["Support"]}]]];
  FamilyIntegralEvaluationIR[{problem[[1]],integral},<|
    "ProblemID"->problem[[1]],"Integral"->integral,
    "Expression"->expression,"Normalization"->requirements["Normalization"],
    "KinematicConditions"->DeleteDuplicates@Join[baseConditions,analyticConditionList[condition]],
    "ConvergenceDomain"->data["ConvergenceDomain"],"AnalyticContinuation"->data["AnalyticContinuation"]|>]
];
