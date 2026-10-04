(* Symbolic: required masters -> exact parameter/Euler integrals ->
   admitted Mellin-Barnes forms -> complete analytic special functions.
   Dimension and physical regulators remain symbolic. Admission precedes
   evaluation; this entry never invokes another master route. *)
Get[FileNameJoin[{DirectoryName[$InputFileName],"LightCone.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"EulerMellinBarnes.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"DirichletSphere.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"GramFiniteFibres.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"GramCutDensity.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"RealVirtual.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"TwoBody.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"TwoBodyProjected.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"UncutOneLoop.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"ThreeBody.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"ThreeBodyMeasured.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"IndependentCuts.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"MellinBarnes.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"Parameterization.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","common","ScalarIntegration.wl"}]];

(* Input charts of the parameter/Euler -> Mellin-Barnes line. Chart selection
   happens before evaluation. Only masters with a complete closed-form plan enter
   Symbolic; other masters remain outside this line. *)
(* Positive-energy cut masters in the light-cone parametrization. Each sign
   sector is an Euler integral whose Mellin-Barnes representation is built in
   memory; its independent blocks decide admission before any backend runs.
   Gamma, Meijer G and canonical hypergeometric blocks have explicit
   closed-form identities; no residue-family search runs after admission. *)
ClearAll[ibpMellinBarnesProjectiveInputs,ibpMellinBarnesBlockDimension];

ibpMellinBarnesBlockDimension[mb_Association] := Module[{vars=mb["Variables"],args,graph,i,j},
  If[vars==={},Return[0]];
  args=Join[mb["Numerator"],mb["Denominator"]];
  graph=Graph[vars,Flatten[Table[If[i<j && AnyTrue[args,!FreeQ[#,vars[[i]]]&&!FreeQ[#,vars[[j]]]&],
    UndirectedEdge[vars[[i]],vars[[j]]],{}],{i,Length[vars]},{j,Length[vars]}]]];
  Max[Length/@ConnectedComponents[graph]]
];

ibpMellinBarnesProjectiveInputs[problem_IBPReductionProblemIR,integrals_List,requirements_Association,
    execution_Association] := Module[{backend=Lookup[execution,"AnalyticBackend",None],results},
  If[backend===None,Return[ConstantArray[None,Length[integrals]]]];
  results=Map[Function[integral,Block[{$executionLogDirectory=wolframAnalyticLogDirectory[backend],
      $executionLogContext=Join[$executionLogContext,<|"ProblemID"->ToString[problem[[1]],InputForm],
        "Integral"->ToString[integral,InputForm],"Representation"->"ProjectiveEuler"|>]},
    Module[{frames,sectors={},representations={},inputs,alternatives,best,chart,
      frameProblem=problem,frameIntegral=integral,frameConditions=requirements["KinematicConditions"],
      mixed,sector,virtual,s,sigma,gramInput},
    chart=ibpUncutOneLoopChart[problem,integral];
    If[AssociationQ[chart],Return[ibpUncutOneLoopInput[chart,requirements,backend],Module]];
    chart=ibpGramCutChart[problem,integral,And@@requirements["KinematicConditions"]];
    If[AssociationQ[chart],
      gramInput=ibpGramCutInput[chart,requirements,backend];
      If[AssociationQ[gramInput] || FailureQ[gramInput],Return[gramInput,Module]]];
    chart=ibpLightConeNullProjectionCutChart[problem,integral];
    If[AssociationQ[chart],Return[ibpLightConeNullProjectionCutInput[chart,requirements,backend],Module]];
    If[ibpTwoBodyShape[problem[[2]]] &&
        AllTrue[Pick[ibpIntegralEffectivePowers[integral,problem[[2]]],problem[[2,"Cut"]],1],#===1&],
      chart=ibpTwoBodyChart[problem,integral];
      If[chart===None || FailureQ[chart],Return[chart,Module]];
      Return[ibpTwoBodyInput[chart,requirements,backend],Module]];
    chart=ibpTwoBodyProjectedChart[problem,integral];
    If[AssociationQ[chart],
      inputs=ibpTwoBodyProjectedInput[chart,requirements,backend];
      If[AssociationQ[inputs] || FailureQ[inputs],Return[inputs,Module]]];
    If[ibpThreeBodyMeasuredShape[problem[[2]]],
      chart=ibpThreeBodyMeasuredChart[problem,integral];
      If[chart===None || FailureQ[chart],Return[chart,Module]];
      Return[ibpThreeBodyMeasuredInput[chart,requirements,backend],Module]];
    If[ibpThreeBodyShape[problem[[2]]],
      chart=ibpThreeBodyChart[problem,integral];
      If[chart===None || FailureQ[chart],Return[chart,Module]];
      Return[ibpThreeBodyInput[chart,requirements,backend],Module]];
    If[ibpIndependentCutShape[problem[[2]]],
      chart=ibpIndependentCutChart[problem,integral];
      If[chart===None || FailureQ[chart],Return[chart,Module]];
      Return[ibpIndependentCutInput[chart,requirements,backend],Module]];
    mixed=Length[problem[[2,"LoopMomenta"]]]===2 && ibpRealVirtualCutRank[problem[[2]]]===1;
    If[mixed,
      chart=ibpRealVirtualSplit[problem,integral];
      If[chart===None || FailureQ[chart],Return[chart,Module]];
      If[Lookup[chart,"Chart",None]==="NullPair",
        Return[ibpRealVirtualNullPairInput[chart,requirements,backend],Module]];
      If[Lookup[chart,"Chart",None]==="DirichletSphere",
        Return[ibpRealVirtualAngularInput[chart,requirements,backend],Module]];
      frameProblem=chart["Problem"];frameIntegral=chart["Integral"];
      frameConditions=Join[frameConditions,chart["Conditions"]]];
    (* every parton basis is an exact representation; each sign sector keeps
       the one with the smallest Barnes blocks *)
    frames=Module[{list={},f,c=1},While[(f=executionLogSpan["LightConeFrame",<|"Choice"->c|>,
        ibpLightConeFrame[frameProblem,frameIntegral,c]])=!=None,
      If[FailureQ[f],Return[f,Module]];AppendTo[list,f];c++];list];
    If[FailureQ[frames],Return[frames,Module]];
    If[frames==={},Return[If[mixed,None,"ParameterChart"],Module]];
    Do[alternatives=MapIndexed[Function[{frame,index},executionLogSpan["LightConeSector",
        <|"Choice"->First[index],"Orientation"->s,"AlphaSign"->sigma|>,
        sector=ibpLightConeSector[frame,s,sigma,frameConditions];
        If[mixed && MatchQ[sector,{_Association}],
          virtual=ibpRealVirtualEuler[chart["Virtual"],
            First[sector]["Assumptions"]&&chart["ValueConditions"]];
          sector=If[virtual===None || FailureQ[virtual],virtual,{Join[First[sector],<|
            "Prefactor"->First[sector]["Prefactor"] virtual["Prefactor"],
            "ValueConditions"->First[sector]["ValueConditions"]&&chart["ValueConditions"],
            "Assumptions"->First[sector]["Assumptions"]&&chart["ValueConditions"],
            "ConvergenceConditions"->First[sector]["ConvergenceConditions"]&&virtual["Conditions"]|>]}]];
        sector]],frames];
      If[AnyTrue[alternatives,FailureQ],Return[SelectFirst[alternatives,FailureQ],Module]];
      If[MemberQ[alternatives,{}],Continue[]];
      alternatives=Cases[alternatives,{sector_Association}:>With[{mb=executionLogSpan["EulerMellinBarnes",
          <|"Orientation"->s,"AlphaSign"->sigma,"ProjectiveVariables"->Length[sector["Projective"]]|>,
          eulerMellinBarnes[sector]]},If[FailureQ[mb],mb,If[AssociationQ[mb],{sector,mb},Nothing]]]];
      If[AnyTrue[alternatives,FailureQ],Return[SelectFirst[alternatives,FailureQ],Module]];
      If[alternatives==={},Return[None,Module]];
      best=First@SortBy[alternatives,{ibpMellinBarnesBlockDimension[#[[2]]],Length[#[[2,"Variables"]]]}&];
      AppendTo[sectors,best[[1]]];AppendTo[representations,best[[2]]],
      {s,{1,-1}},{sigma,{1,-1}}];
    inputs=MapThread[Function[{sector,mb},With[{form=mellinBarnesAnalyticForm[mb,sector["Assumptions"]]},
      If[form===None,None,<|"Operation"->"MellinBarnes","Form"->form,
        "SectorConditions"->sector["Conditions"],"Conditions"->sector["Assumptions"]|>]]],{sectors,representations}];
    If[MemberQ[inputs,None],Return[None,Module]];
    If[inputs==={},inputs={<|"Operation"->"MellinBarnes","Form"-><|"Factor"->0,"Forms"->{},"Conditions"->True|>,
      "SectorConditions"->{},"Conditions"->True|>};sectors={<|"Support"->IRScalar[1]|>}];
    <|"Input"->If[Length[inputs]===1,First[inputs],
        <|"Operation"->"Batch","CommonInput"-><||>,"Inputs"->inputs|>],
      "ConvergenceDomain"->And@@Lookup[representations,"Conditions",True],
      "Prefactor"->1,"KinematicConditions"->requirements["KinematicConditions"],
      "Support"->If[Length[inputs]===1,First[sectors]["Support"],Lookup[sectors,"Support"]],
      "Backend"->backend,
      "AnalyticContinuation"->If[mixed,
        <|"Definition"->"JointMeromorphicContinuationOfTheCausalGaussianAndLightConeMellinBarnesRepresentation",
          "Boundary"->"OriginalQuadraticAndNullLinearPowerPrescriptions"|>,
        "MeromorphicContinuationOfTheLightConeMellinBarnesRepresentation"]|>]]],
    integrals];
  SelectFirst[results,FailureQ,results]
];

ClearAll[ibpMellinBarnesMasterInputs];
ibpMellinBarnesMasterInputs[problem_IBPReductionProblemIR,integrals_List,
    requirements_Association,execution_Association] := Module[{inputs,pending,ordinary,i},
  inputs=ibpMellinBarnesProjectiveInputs[problem,integrals,requirements,execution];
  If[FailureQ[inputs],Return[inputs]];
  pending=Flatten@Position[inputs,"ParameterChart",{1},Heads->False];
  If[pending==={},Return[inputs]];
  ordinary=ibpWithFamilyIntegration[problem,And@@requirements["KinematicConditions"],
    Function[{coordinate,gram},Table[
      ibpFamilyIntegralInput[problem,integrals[[i]],requirements,execution,coordinate,gram],
      {i,pending}]]];
  If[AnyTrue[ordinary,FailureQ],Return[SelectFirst[ordinary,FailureQ]]];
  inputs[[pending]]=ordinary;
  pending=Select[pending,AssociationQ[inputs[[#]]]&];
  ordinary=ibpMellinBarnesParameterInputs[inputs[[pending]]];
  If[FailureQ[ordinary],Return[ordinary]];
  If[AnyTrue[ordinary,FailureQ],Return[SelectFirst[ordinary,FailureQ]]];
  inputs[[pending]]=ordinary;inputs
];

(* All parameter charts of this family are constructed in one owned process.
   FeynCalc and its symbolic state are loaded once for that finite batch. *)
ClearAll[ibpMellinBarnesParameterInputs];
ibpMellinBarnesParameterInputs[data_List] := Module[{prepared},
  If[data==={},Return[{}]];
  prepared=wolframAnalyticBatch[
    (<|"Operation"->"PrepareSymbolic","Integral"->#["Input"]|>&/@data),First[data]["Backend"]];
  If[FailureQ[prepared],Return[prepared]];
  MapThread[Function[{original,form},If[form===None, None,
    Join[original,<|"Input"->form,"ConvergenceDomain"->analyticDomainCondition[
      original["ConvergenceDomain"]&&symbolicPreparedConditions[form]]|>]]],{data,prepared}]
];
