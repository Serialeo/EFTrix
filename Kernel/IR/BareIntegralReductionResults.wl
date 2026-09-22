(* Structural checks consume already obtained mathematics. In particular they
   never call admission, an evaluator, or an earlier stage constructor. *)
ClearAll[integralReductionOutcomeCheck,integralReductionRemainderCheck,
  bareReductionSourceData,bareReductionCoverage,ValidateBareIntegralReductionResult,
  BareIntegralReductionOutcomes];

integralReductionRemainderCheck[input_Association] := Module[{facts},
  If[!ContainsAll[Keys[input],{"Expression","Integration","Parameters","Regulators",
      "SourceMomentumRouting","ResidualConstraints","MeasurementFactors","Assumptions"}],
    Return[Failure["ExplicitRemainingIntegralRequired",<||>]]];
  facts=integralReductionStructure[input];If[FailureQ[facts],facts,True]
];
integralReductionRemainderCheck[CutLaplaceContextIR[data_Association]] :=
  If[ContainsAll[Keys[data],{"Data","SquaredDistance","Assumptions","Dimension","DimensionSymbol","Frame"}] &&
      AssociationQ[data["Data"]] && ContainsAll[Keys[data["Data"]],
        {"Kernel","Character","CharacterArgument","CutCount","LoopCount","Coordinates","SupportFactors"}],
    True,Failure["ExplicitRemainingCutIntegralRequired",<||>]];
integralReductionRemainderCheck[input_TwoCutAngularIntegralIR] := ValidateTwoCutAngularIntegralIR[input];
integralReductionRemainderCheck[input_ScalarEndpointCollectionIR] := Module[{data=input[[2]],checks,origin},
  If[!ContainsAll[Keys[data],{"Integrals","Requirements"}] ||
      !MatchQ[data["Integrals"],{__ScalarEndpointParameterizationIR}],
    Return[Failure["ExplicitRemainingEndpointCollectionRequired",<||>]]];
  checks=ValidateScalarEndpointParameterizationIR/@data["Integrals"];
  checks=SelectFirst[checks,FailureQ,None];If[FailureQ[checks],Return[checks]];
  origin=integralReductionMergeOrigins[integralReductionOrigin/@data["Integrals"]];
  If[FailureQ[origin],Return[origin]];
  If[!AllTrue[{"Sources","CalculationTarget","AnalyticContext"},Lookup[data,#,None]===origin[#]&],
    Failure["RemainingEndpointCollectionCoverageMismatch",<||>],True]
];
integralReductionRemainderCheck[_] := Failure["UnsupportedRemainingIntegralRepresentation",<||>];

integralReductionOutcomeCheck[outcome:IntegralReductionOutcome[name_,data_Association]] := Module[
  {kind,required,sources,target,check,local},
  kind=Lookup[data,"Kind",None];
  If[!MemberQ[{"Value","Remainder"},kind] || !(StringQ[name] || (name===None && kind==="Remainder")),
    Return[Failure["InvalidIntegralReductionOutcome",<||>]]];
  required={"Sources","CalculationTarget","AnalyticContext","Kind",If[kind==="Value","Expression","Integral"]};
  If[Sort[Keys[data]]=!=Sort[required] || !bareAnalyticContextQ[data["AnalyticContext"]],
    Return[Failure["InvalidIntegralReductionOutcomeFields",<||>]]];
  sources=data["Sources"];target=data["CalculationTarget"];
  If[!MatchQ[sources,{__Association}] ||
      !AllTrue[sources,Sort[Keys[#]]==={"ID","Signature"} && IntegerQ[#["Signature"]]&] ||
      !DuplicateFreeQ[Lookup[sources,"ID"]] || !AssociationQ[target] ||
      Lookup[target,"Stage",None]=!="Bare" || Lookup[target,"Renormalization",Missing["Unspecified"]]=!=None,
    Return[Failure["IntegralReductionSourceAndTargetRequired",<||>]]];
  check=integralContextFieldFailure["IntegralReductionOutcome",data,"Result"];
  If[FailureQ[check],Return[check]];
  If[kind==="Value",
    If[!completedAnalyticExpressionQ[data["Expression"]],Return[Failure["CompletedAnalyticReductionValueRequired",<||>]]],
    check=integralReductionRemainderCheck[data["Integral"]];If[FailureQ[check],Return[check]];
    local=integralReductionOrigin[data["Integral"]];
    If[AnyTrue[Intersection[Keys[local],{"Sources","CalculationTarget"}],local[#]=!=data[#]&],
      Return[Failure["RemainingIntegralSourceMismatch",<||>]]];
    If[KeyExistsQ[local,"AnalyticContext"] && (!bareAnalyticContextQ[local["AnalyticContext"]] ||
        !AllTrue[Keys[local["AnalyticContext"]],ContainsAll[data["AnalyticContext"][#],local["AnalyticContext"][#]]&]),
      Return[Failure["RemainingIntegralAnalyticContextMismatch",<||>]]]];
  outcome
];
integralReductionOutcomeCheck[_] := Failure["IntegralReductionOutcomeRequired",<||>];

bareReductionSourceData[data_Association] := <|
  "InputIDs"->Lookup[data["SourceBindings"],"ID"],"SourceBindings"->data["SourceBindings"],
  "SourceTargets"->ConstantArray[data["CalculationTarget"],Length[data["SourceBindings"]]],
  "CalculationTarget"->data["CalculationTarget"]|>;
bareReductionCoverage[sourceData_Association,outcomes_List] :=
  bareCheckEvaluationSourceCoverage[sourceData,<|"Evaluations"->outcomes,
    "SourceBindings"->(#[[2,"Sources"]]&/@outcomes)|>];

ValidateBareIntegralReductionResult[result:BareIntegralReductionResult[data_Association]] := Module[
  {required,signature,outcomes,check,request},
  required={"SourceSignature","ProblemSignature","Request","SourceBindings","CalculationTarget",
    "IntegrationContext","Presentation","Outcomes"};
  If[Sort[Keys[data]]=!=Sort[required],Return[Failure["InvalidBareIntegralReductionFields",<||>]]];
  signature=stageResultSourceSignature[];If[FailureQ[signature],Return[signature]];
  If[data["SourceSignature"]=!=signature,Return[Failure["BareIntegralReductionSourceMismatch",<||>]]];
  outcomes=data["Outcomes"];request=data["Request"];
  If[!MatchQ[outcomes,{__IntegralReductionOutcome}] ||
      !MatchQ[data["SourceBindings"],{__Association}] ||
      !AllTrue[data["SourceBindings"],Sort[Keys[#]]==={"ID","Signature"} && IntegerQ[#["Signature"]]&] ||
      !IntegerQ[data["ProblemSignature"]] ||
      !AssociationQ[request] || Sort[Keys[request]]=!=Sort[{"Model","Name","LoopOrder","EFTPower"}] ||
      !IntegerQ[request["LoopOrder"]] || request["LoopOrder"]<0 ||
      !AssociationQ[data["IntegrationContext"]] ||
      Complement[Keys[data["IntegrationContext"]],Keys[$integralContextFields]]=!={} ||
      !reportDeclarationsQ[data["Presentation"]],
    Return[Failure["InvalidBareIntegralReductionData",<||>]]];
  check=SelectFirst[integralReductionOutcomeCheck/@outcomes,FailureQ,None];If[FailureQ[check],Return[check]];
  check=bareReductionCoverage[bareReductionSourceData[data],outcomes];If[FailureQ[check],Return[check]];
  result
];
ValidateBareIntegralReductionResult[_] := Failure["BareIntegralReductionResultRequired",<||>];

BareIntegralReductionOutcomes[BareIntegralReductionResult[data_Association]] :=
  Lookup[data,"Outcomes",Failure["IntegralReductionOutcomesRequired",<||>]];
BareIntegralReductionOutcomes[___] := Failure["BareIntegralReductionResultRequired",<||>];
