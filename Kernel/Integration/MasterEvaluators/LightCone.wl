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
    execution_Association] := Module[{backend=Lookup[execution,"AnalyticBackend",None]},
  If[backend===None,Return[ConstantArray[None,Length[integrals]]]];
  Map[Function[integral,Module[{frames,sectors={},representations={},inputs,alternatives,best},
    (* every parton basis is an exact representation; each sign sector keeps
       the one with the smallest Barnes blocks *)
    frames=Module[{list={},f,c=1},While[(f=ibpLightConeFrame[problem,integral,c])=!=None,AppendTo[list,f];c++];list];
    If[frames==={},Return[None,Module]];
    Do[alternatives=ibpLightConeSector[#,s,sigma,requirements["KinematicConditions"]]&/@frames;
      If[MemberQ[alternatives,{}],Continue[]];
      alternatives=Cases[alternatives,{sector_Association}:>With[{mb=eulerMellinBarnes[sector]},
        If[AssociationQ[mb],{sector,mb},Nothing]]];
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
      "AnalyticContinuation"->"MeromorphicContinuationOfTheLightConeMellinBarnesRepresentation"|>]],
    integrals]
];

ibpDefineMasterIntegralEvaluator["LightCone",<|"Priority"->-5,
  "Inputs"->ibpLightConeMasterInputs,"Value"->ibpFamilyIntegralValue|>];
