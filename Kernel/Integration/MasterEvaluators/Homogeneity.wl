(* Positive dilation is a general family equation, including the original
   measure, cut distributions and causal boundary values. Its unit-scale
   boundary is computed from that same family by the common integral adapter.
   The equations are sent to the exact third-party solver, not filled from a
   dimensional formula. Arbitrary remaining dimensionless ratios are retained.
   The plan constructs the scaling and the boundary inputs; Execute runs them. *)
ClearAll[ibpHomogeneousMasterPlan,ibpHomogeneousMasterExecute];
ibpHomogeneousMasterPlan[problem_IBPReductionProblemIR,reduction_IBPReductionResultIR,
    known_List,requirements_Association,execution_Association] := Module[
  {masters,scaling,boundaryProblem,boundaryRequirements,conditions,prepared,unknown},
  If[!KeyExistsQ[execution,"AnalyticBackend"],Return[None]];
  masters=ibpRequiredMasters[problem,reduction];
  scaling=ibpFamilyScaling[problem,masters,And@@requirements["KinematicConditions"]];
  If[scaling===None || FailureQ[scaling],Return[scaling]];
  boundaryProblem=ibpFamilyBoundaryProblem[problem,scaling["BoundaryRules"]];
  (* A dilation equation determines the full kinematic dependence only when
     no undetermined ratio function remains. Otherwise the direct integral
     route consumes the ORIGINAL multiscale family, rather than wrapping the
     same hard integral in a redundant boundary-plus-ODE job. *)
  If[!FreeQ[{boundaryProblem[[2,"Propagators"]],Last/@boundaryProblem[[2,"ScalarProducts"]]},
      Alternatives@@(First/@scaling["RestoreRules"])],Return[None]];
  conditions=And@@requirements["KinematicConditions"]/.scaling["BoundaryRules"];
  If[!analyticDomainConsistentQ[conditions],Return[None]];
  boundaryRequirements=<|"Normalization"->"MinkowskiDMeasure",
    "KinematicConditions"->analyticConditionList[conditions]|>;
  unknown=Select[Range[Length[masters]],!MemberQ[ibpMasterEvaluationIntegral/@known,masters[[#]]]&];
  prepared=ibpWithFamilyIntegration[boundaryProblem,conditions,Function[{coordinate,gram},
    Table[With[{input=ibpFamilyIntegralInput[boundaryProblem,masters[[i]],boundaryRequirements,
        execution,coordinate,gram]},If[FailureQ[input],Return[input,Module]];input],{i,unknown}]]];
  If[FailureQ[prepared],Return[prepared]];
  If[MemberQ[prepared,None],Return[None]];
  <|"Masters"->masters,"Scaling"->scaling,"Conditions"->conditions,"Unknown"->unknown,"Prepared"->prepared|>
];

ibpHomogeneousMasterExecute[problem_IBPReductionProblemIR,reduction_IBPReductionResultIR,
    known_List,requirements_Association,execution_Association,plan_Association] := Module[
  {masters=plan["Masters"],scaling=plan["Scaling"],unknown=plan["Unknown"],prepared=plan["Prepared"],
   conditions,slots={},t,functions,equations,limits,inputs,solution,restore,returned={},data,value,positions,active},
  active=Select[Range[Length[unknown]],!MemberQ[ibpMasterEvaluationIntegral/@known,masters[[unknown[[#]]]]]&];
  prepared=prepared[[active]];unknown=unknown[[active]];
  If[unknown==={},Return[{}]];
  Do[data=prepared[[j]];
    inputs=If[data["Input"]["Operation"]==="Batch",
      (Join[data["Input"]["CommonInput"],#]&/@data["Input"]["Inputs"]),{data["Input"]}];
    Do[AppendTo[slots,<|"Position"->j,"Input"->input,
      "Weight"->scaling["Homogeneity"][[unknown[[j]]]]|>],{input,inputs}],{j,Length[unknown]}];
  (* All scalar members have this same positive dilation coordinate. Required
     boundary values and these exact equations execute in one owned process. *)
  t=Unique["EFTrix`Private`familyScale$",{Temporary}];
  functions=Table[Unique["EFTrix`Private`scaledMaster$",{Temporary}],Length[slots]];
  equations=MapThread[t Derivative[1][#1][t]==#2 #1[t]&,{functions,Lookup[slots,"Weight"]}];
  limits=#[1]&/@functions;
  conditions=plan["Conditions"]&&t>0;
  solution=wolframAnalyticRun[<|"Operation"->"BoundaryDifferentialEquations",
    "EFTrixSource"->FileNameJoin[{$EFTrixKernelDirectory,"EFTrix.wl"}],
    "Equations"->equations,"Functions"->functions,"Variables"->{t},
    "BoundaryInputs"->Lookup[slots,"Input"],"BoundaryLimits"->limits,
    "Conditions"->conditions|>,execution["AnalyticBackend"]];
  If[FailureQ[solution],Return[solution]];
  If[solution===None,Return[{}]];
  restore=Join[scaling["RestoreRules"],{t->(scaling["ScaleSign"] scaling["Scale"])^(1/scaling["ScaleDimension"])}];
  solution=solution/.restore;
  Do[positions=Flatten@Position[Lookup[slots,"Position"],j];
    data=Map[#/.restore&,KeyDrop[prepared[[j]],{"Input","Backend"}]];
    (* Actual validity restrictions of the boundary transform with its ratios.
       A declared initial strip is not erased merely because the DE solved. *)
    value=If[ListQ[data["Support"]],solution[[positions]],First[solution[[positions]]]];
    value=ibpFamilyIntegralValue[problem,masters[[unknown[[j]]]],requirements,data,value];
    If[FailureQ[value],Return[value,Module]];
    If[value=!=None,AppendTo[returned,value]],{j,Length[unknown]}];
  returned
];
ibpDefineMasterEvaluator["Homogeneity",<|"Priority"->-5,
  "Plan"->ibpHomogeneousMasterPlan,"Execute"->ibpHomogeneousMasterExecute|>];
