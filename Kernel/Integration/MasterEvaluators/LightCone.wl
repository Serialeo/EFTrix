(* Positive-energy cut masters in the light-cone parametrization. Each sign
   sector is an Euler integral whose Mellin-Barnes representation is built in
   memory; its independent blocks decide admission before any backend runs.
   One-fold blocks are Meijer G-functions and two-fold blocks use the residue
   families of the MB evaluator; a wider block is left to the next method. *)
ClearAll[ibpLightConeMasterInputs,ibpLightConeMaximumBlock,$ibpLightConeMaximumBlock];
$ibpLightConeMaximumBlock=2;

ibpLightConeMaximumBlock[mb_Association] := Module[{vars=mb["Variables"],args,graph},
  If[vars==={},Return[0]];
  args=Join[mb["Numerator"],mb["Denominator"]];
  graph=Graph[vars,Flatten[Table[If[i<j && AnyTrue[args,!FreeQ[#,vars[[i]]]&&!FreeQ[#,vars[[j]]]&],
    UndirectedEdge[vars[[i]],vars[[j]]],{}],{i,Length[vars]},{j,Length[vars]}]]];
  Max[Length/@ConnectedComponents[graph]]
];

ibpLightConeMasterInputs[problem_IBPReductionProblemIR,integrals_List,requirements_Association,
    execution_Association] := Module[{backend=Lookup[execution,"AnalyticBackend",None],results},
  If[backend===None,Return[ConstantArray[None,Length[integrals]]]];
  results=Map[Function[integral,Block[{$executionLogDirectory=wolframAnalyticLogDirectory[backend],
      $executionLogContext=Join[$executionLogContext,<|"ProblemID"->ToString[problem[[1]],InputForm],
        "Integral"->ToString[integral,InputForm],"Method"->"LightCone"|>]},
    Module[{frames,sectors={},representations={},inputs,alternatives,best},
    (* every parton basis is an exact representation; each sign sector keeps
       the one with the smallest Barnes blocks *)
    frames=Module[{list={},f,c=1},While[(f=executionLogSpan["LightConeFrame",<|"Choice"->c|>,
        ibpLightConeFrame[problem,integral,c]])=!=None,
      If[FailureQ[f],Return[f,Module]];AppendTo[list,f];c++];list];
    If[FailureQ[frames],Return[frames,Module]];
    If[frames==={},Return[None,Module]];
    Do[alternatives=MapIndexed[Function[{frame,index},executionLogSpan["LightConeSector",
        <|"Choice"->First[index],"Orientation"->s,"AlphaSign"->sigma|>,
        ibpLightConeSector[frame,s,sigma,requirements["KinematicConditions"]]]],frames];
      If[AnyTrue[alternatives,FailureQ],Return[SelectFirst[alternatives,FailureQ],Module]];
      If[MemberQ[alternatives,{}],Continue[]];
      alternatives=Cases[alternatives,{sector_Association}:>With[{mb=executionLogSpan["EulerMellinBarnes",
          <|"Orientation"->s,"AlphaSign"->sigma,"ProjectiveVariables"->Length[sector["Projective"]]|>,
          eulerMellinBarnes[sector]]},If[FailureQ[mb],mb,If[AssociationQ[mb],{sector,mb},Nothing]]]];
      If[AnyTrue[alternatives,FailureQ],Return[SelectFirst[alternatives,FailureQ],Module]];
      If[alternatives==={},Return[None,Module]];
      best=First@SortBy[alternatives,{ibpLightConeMaximumBlock[#[[2]]],Length[#[[2,"Variables"]]]}&];
      AppendTo[sectors,best[[1]]];AppendTo[representations,best[[2]]],
      {s,{1,-1}},{sigma,{1,-1}}];
    If[AnyTrue[representations,ibpLightConeMaximumBlock[#]>$ibpLightConeMaximumBlock&],Return[None,Module]];
    inputs=MapThread[<|"Operation"->"MellinBarnes","Representation"->#2,
      "SectorConditions"->#1["Conditions"],"Conditions"->#1["Assumptions"]|>&,{sectors,representations}];
    If[inputs==={},inputs={<|"Operation"->"MellinBarnes","Representation"-><|"Prefactor"->0,
      "Variables"->{},"Scales"->{},"Numerator"->{},"Denominator"->{},"Conditions"->True|>,
      "SectorConditions"->{},"Conditions"->True|>};sectors={<|"Support"->IRScalar[1]|>}];
    <|"Input"->If[Length[inputs]===1,First[inputs],
        <|"Operation"->"Batch","CommonInput"-><||>,"Inputs"->inputs|>],
      "ConvergenceDomain"->And@@Lookup[representations,"Conditions",True],"ValueConditions"->None,
      "Prefactor"->1,"KinematicConditions"->requirements["KinematicConditions"],
      "Support"->If[Length[inputs]===1,First[sectors]["Support"],Lookup[sectors,"Support"]],
      "Backend"->backend,
      "AnalyticContinuation"->"MeromorphicContinuationOfTheLightConeMellinBarnesRepresentation"|>]]],
    integrals];
  SelectFirst[results,FailureQ,results]
];

ibpDefineMasterIntegralEvaluator["LightCone",<|"Priority"->-5,
  "Inputs"->ibpLightConeMasterInputs,"Value"->ibpFamilyIntegralValue|>];
