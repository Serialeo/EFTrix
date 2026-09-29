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

(* Positive dilation is a shared coordinate change, not an alternative
   integral evaluator. Every method receives the same unit-scale problem,
   reduction and known functions. The original objects remain at the source
   boundary; only newly computed values are transported back. *)
ClearAll[ibpMasterScaleInput,ibpMasterScaleValue];
ibpMasterScaleInput[item_Association] := Module[
  {problem=item["Problem"],masters,scaling,rules,conditions,restored,unit,data,
   requirements,known,reduction,fields,shapeParameters,knownConditions},
  masters=ibpRequiredMasters[problem,item["Reduction"]];
  If[Complement[masters,ibpMasterEvaluationIntegral/@item["Known"]]==={},
    Return[<|"Item"->item,"Scaling"->None|>]];
  conditions=And@@item["Requirements"]["KinematicConditions"];
  scaling=ibpFamilyScaling[problem,masters,conditions];
  If[FailureQ[scaling],Return[scaling]];
  If[scaling===None,Return[<|"Item"->item,"Scaling"->None|>]];
  rules=scaling["BoundaryRules"];
  (* A previously completed function may have a smaller domain than the
     requested family. Its unit-scale value must exist in this chart too;
     a restricted function is never sampled outside its actual domain. *)
  knownConditions=And@@Flatten[Map[Function[value,Join[
    value[[2,"KinematicConditions"]],
    analyticConditionList[Last[analyticConditionalData[value[[2,"Expression"]]]]]]],item["Known"]],1];
  conditions=Block[{$Assumptions=True},Simplify[(conditions&&knownConditions)/.rules]];
  (* A source may restrict an absolute scale, not just dimensionless ratios.
     Use this chart only where its unit-scale assumptions follow on the
     original domain. Otherwise all methods retain the original problem. *)
  restored=conditions/.scaling["RestoreRules"];
  If[conditions===False || !TrueQ[Block[{$Assumptions=True},Simplify[restored,
      Assumptions->And@@item["Requirements"]["KinematicConditions"]]]],
    Return[<|"Item"->item,"Scaling"->None|>]];
  unit=ibpFamilyBoundaryProblem[problem,rules];data=unit[[2]];
  shapeParameters=DeleteDuplicates@Join[First/@scaling["RestoreRules"],
    Select[Keys[scaling["Variables"]["MassDimensions"]],
      scaling["Variables"]["MassDimensions"][#]===0&]];
  unit=IBPReductionProblemIR[unit[[1]],Join[data,<|
    "BranchConditions"->analyticConditionList[conditions],
    "KinematicInvariantDimensions"->AssociationThread[
      shapeParameters,ConstantArray[0,Length[shapeParameters]]]|>]];
  requirements=Append[item["Requirements"],"KinematicConditions"->analyticConditionList[conditions]];
  fields={"Expression","KinematicConditions","ConvergenceDomain"};
  known=Map[Function[value,FamilyIntegralEvaluationIR[value[[1]],
    Join[value[[2]],Map[#/.rules&,KeyTake[value[[2]],fields]]]]],item["Known"]];
  reduction=item["Reduction"];
  reduction=IBPReductionResultIR[reduction[[1]],Append[reduction[[2]],
    "Results"->(reduction[[2,"Results"]]/.rules)]];
  <|"Item"->Join[item,<|"Problem"->unit,"Reduction"->reduction,
      "Known"->known,"Requirements"->requirements|>],
    "Scaling"->Append[scaling,"MasterWeights"->AssociationThread[masters,scaling["Homogeneity"]]]|>
];

ibpMasterScaleValue[value_FamilyIntegralEvaluationIR,item_Association,None] := value;
ibpMasterScaleValue[value_FamilyIntegralEvaluationIR,item_Association,scaling_Association] := Module[
  {data=value[[2]],integral=ibpMasterEvaluationIntegral[value],rules,factor,expression,conditions,
   assumptions,external,positiveFactors},
  rules=Join[scaling["RestoreRules"],scaling["ExternalRestoreRules"]];
  assumptions=And@@item["Requirements"]["KinematicConditions"];
  external=item["Problem"][[2,"ExternalMomenta"]];
  (* Theta distributions are invariant under strictly positive scaling.
     Remove only coefficient factors whose positivity follows from the
     ORIGINAL domain, never from the support being simplified. This restores
     the same momentum/squared-momentum form consumed by outer constraints. *)
  positiveFactors[body_,vectors_List] := Module[{factors=Factor[body]},
    factors=If[Head[factors]===Times,List@@factors,{factors}];
    Times@@Select[factors,!(FreeQ[#,Alternatives@@vectors] &&
      TrueQ[Block[{$Assumptions=True},Simplify[#>0,Assumptions->assumptions]]])&]];
  factor=(scaling["ScaleSign"] scaling["Scale"])^
    (scaling["MasterWeights"][integral]/scaling["ScaleDimension"]);
  expression=data["Expression"]/.rules;
  expression=expression/.{
    IRPositiveEnergyTheta[momentum_]:>IRPositiveEnergyTheta[positiveFactors[momentum,external]],
    IRTheta[IRScalar[supportScalar_]]:>IRTheta[IRScalar[positiveFactors[supportScalar,{}]]]};
  expression=IRProduct[{IRScalar[factor],expression}];
  conditions=DeleteDuplicates@Join[item["Requirements"]["KinematicConditions"],
    data["KinematicConditions"]/.rules];
  FamilyIntegralEvaluationIR[{item["Problem"][[1]],integral},Join[data,<|
    "ProblemID"->item["Problem"][[1]],"Expression"->expression,
    "KinematicConditions"->conditions,"ConvergenceDomain"->(data["ConvergenceDomain"]/.rules)|>]]
];
