(* A completed assembly stage contains unevaluated mathematics and a compact
   readable contribution map. Validation never assembles or integrates it. *)
ClearAll[bareAssemblyDiagramQ,bareAssemblyContributionQ,
  bareAssemblyResultCheck,ValidateBareIntegralAssemblyResult,BareIntegralAssemblyTasks];

bareAssemblyDiagramQ[row_Association] := Module[{t,vertices,edges,ids},
  If[Sort[Keys[row]]=!={"DiagramNumber","Topology"} || !IntegerQ[row["DiagramNumber"]] ||
      !AssociationQ[row["Topology"]],Return[False]];
  t=row["Topology"];
  If[!ContainsAll[Keys[t],{"Vertices","Edges","LoopOrder","CombinatorialFactor","QGRAFRawSign"}] ||
      !MatchQ[t["Vertices"],{___Association}] || !MatchQ[t["Edges"],{___Association}],Return[False]];
  vertices=t["Vertices"];edges=t["Edges"];ids=Lookup[vertices,"VertexNumber",{}];
  VectorQ[ids,IntegerQ] && DuplicateFreeQ[ids] &&
    AllTrue[vertices,ContainsAll[Keys[#],{"VertexNumber","Kind","ContourBranch","Fields"}] && ListQ[#["Fields"]]&] &&
    AllTrue[edges,ContainsAll[Keys[#],{"EdgeNumber","SourceVertex","SourceLeg",
        "TargetVertex","TargetLeg","Field","Sector"}] &&
      IntegerQ[#["EdgeNumber"]] && ContainsAll[ids,Lookup[#,{"SourceVertex","TargetVertex"}]] &&
      IntegerQ[#["SourceLeg"]] && #["SourceLeg"]>0 &&
      IntegerQ[#["TargetLeg"]] && #["TargetLeg"]>0&] &&
    AllTrue[vertices,Function[v,With[{id=v["VertexNumber"]},
      Sort[Join[Cases[edges,e_Association /; e["SourceVertex"]===id :> e["SourceLeg"]],
        Cases[edges,e_Association /; e["TargetVertex"]===id :> e["TargetLeg"]]]] ===
        Range[Length[v["Fields"]]]]]] &&
    DuplicateFreeQ[Lookup[edges,"EdgeNumber",{}]] && IntegerQ[t["LoopOrder"]]
];
bareAssemblyDiagramQ[_] := False;
bareAssemblyContributionQ[c_Association,diagrams_Association] := Module[{topology,graph,vertices,edges},
  If[Sort[Keys[c]]=!=Sort[{"DiagramNumber","CutNumber","CutGraphSignature","TaskNumbers",
        "Topology","Particles","WeightFactors"}] ||
      !KeyExistsQ[diagrams,c["DiagramNumber"]] ||
      !IntegerQ[c["CutNumber"]] || c["CutNumber"]<1 || !IntegerQ[c["CutGraphSignature"]] ||
      !MatchQ[c["TaskNumbers"],{__Integer}] || !AssociationQ[c["Topology"]] ||
      !MatchQ[c["Particles"],{___Association}] || !AssociationQ[c["WeightFactors"]] ||
      !ContainsAll[Keys[c["WeightFactors"]],{"DiagramCombinatorialFactor","CutOrbitMultiplicity"}] ||
      !MatchQ[c["WeightFactors"]["DiagramCombinatorialFactor"],_Integer|_Rational] ||
      !IntegerQ[c["WeightFactors"]["CutOrbitMultiplicity"]] || c["WeightFactors"]["CutOrbitMultiplicity"]<1,
    Return[False]];
  topology=c["Topology"];graph=diagrams[c["DiagramNumber"]];
  vertices=Lookup[graph["Vertices"],"VertexNumber",{}];edges=Lookup[graph["Edges"],"EdgeNumber",{}];
  ContainsAll[Keys[topology],{"VertexBranches","CutEdges","TVirtualEdges","AntiTVirtualEdges"}] &&
    AllTrue[Values[KeyTake[topology,{"VertexBranches","CutEdges","TVirtualEdges","AntiTVirtualEdges"}]],MatchQ[#,{___Association}]&] &&
    AllTrue[topology["VertexBranches"],ContainsAll[Keys[#],{"VertexNumber","Branch"}] &&
      MemberQ[vertices,#["VertexNumber"]] && MemberQ[{"T","AntiT"},#["Branch"]]&] &&
    Sort[Lookup[topology["VertexBranches"],"VertexNumber",{}]]===Sort[vertices] &&
    Sort[Flatten[Lookup[topology[#],"EdgeNumber",{}]&/@{"CutEdges","TVirtualEdges","AntiTVirtualEdges"}]]===Sort[edges] &&
    AllTrue[c["Particles"],ContainsAll[Keys[#],{"Field","Mode","Sector"}]&]
];
bareAssemblyContributionQ[_,_] := False;

bareAssemblyResultCheck[result:BareIntegralAssemblyResult[data_Association],checkTasks_] := Module[
  {required,summary,tasks,diagrams,diagramIndex,contributions,numbers,check,classes,born},
  required={"ProblemSignature","Request","IntegralTasks",
    "IntegrationContext","Diagrams","Contributions","Presentation","Classification"};
  If[!ContainsAll[Keys[data],required] || Complement[Keys[data],Append[required,"CutGraphs"]]=!={},
    Return[Failure["InvalidBareIntegralAssemblyFields",<||>]]];
  summary=data["Request"];tasks=data["IntegralTasks"];diagrams=data["Diagrams"];
  contributions=data["Contributions"];
  If[!reportDeclarationsQ[data["Presentation"]],
    Return[Failure["InvalidAssemblyPresentation",<||>]]];
  If[!IntegerQ[data["ProblemSignature"]] || !AssociationQ[summary] ||
      Sort[Keys[summary]]=!=Sort[{"Model","Name","LoopOrder","EFTPower"}] ||
      !IntegerQ[summary["LoopOrder"]] || summary["LoopOrder"]<0 ||
      !MatchQ[tasks,{__IntegralTaskIR}] || !DuplicateFreeQ[First/@tasks] ||
      !AssociationQ[data["IntegrationContext"]] ||
      Complement[Keys[data["IntegrationContext"]],Keys[$integralContextFields]]=!={} ||
      !MatchQ[diagrams,{__Association}] || !MatchQ[contributions,{__Association}] ||
      !FreeQ[result,_Failure|$Failed|$Aborted],
    Return[Failure["InvalidBareIntegralAssemblyData",<||>]]];
  If[TrueQ[checkTasks],
    check=SelectFirst[ValidateIntegralTaskIR/@tasks,FailureQ,None];
    If[FailureQ[check],Return[check]]];
  If[tasks=!={},check=bareSourceCollectionCheck[tasks];If[FailureQ[check],Return[check]]];
  If[!AllTrue[diagrams,bareAssemblyDiagramQ] ||
      !DuplicateFreeQ[Lookup[diagrams,"DiagramNumber",{}]],
    Return[Failure["BareAssemblyDiagramDescriptionsRequired",<||>]]];
  diagramIndex=AssociationThread[Lookup[diagrams,"DiagramNumber",{}],Lookup[diagrams,"Topology",{}]];
  If[!AllTrue[contributions,bareAssemblyContributionQ[#,diagramIndex]&] ||
      !DuplicateFreeQ[Lookup[contributions,"CutGraphSignature",{}]] ||
      !DuplicateFreeQ[Lookup[#,{"DiagramNumber","CutNumber"}]&/@contributions],
    Return[Failure["BareAssemblyContributionDescriptionsRequired",<||>]]];
  numbers=Flatten[Lookup[contributions,"TaskNumbers",{}]];
  If[Sort[numbers]=!=Range[Length[tasks]] ||
      !AllTrue[tasks,#[[2,"ContributionIdentity","ProblemSignature"]]===data["ProblemSignature"]&] ||
      !AllTrue[contributions,Function[c,AllTrue[c["TaskNumbers"],
        tasks[[#,2,"ContributionIdentity","CutGraphSignature"]]===c["CutGraphSignature"] &&
        tasks[[#,2,"ContributionIdentity","ContributionMetadata","CutParticleMultiplicity"]]===Length[c["Particles"]] &&
        tasks[[#,2,"ContributionIdentity","ContributionMetadata","ForwardGraphLoopOrder"]]===diagramIndex[c["DiagramNumber"]]["LoopOrder"]&]]],
    Return[Failure["BareAssemblyContributionCoverageMismatch",<||>]]];
  If[KeyExistsQ[data,"CutGraphs"] &&
      (!MatchQ[data["CutGraphs"],{___CutGraphIR}] ||
       (Hash[#[[1]],"SHA256"]&/@data["CutGraphs"])=!=Lookup[contributions,"CutGraphSignature",{}]),
    Return[Failure["BareAssemblyRetainedCutsMismatch",<||>]]];
  If[AssociationQ[data["Classification"]],
    classes=data["Classification"]["Contributions"];born=data["Classification"]["Born"];
    If[!And@@MapThread[Function[{c,row},Module[{additional},
        additional=contributionParticleMultisetDifference[c["Particles"],born["ParticleContent"]];
        !MissingQ[additional] &&
        row["AdditionalFinalStateMultiplicity"]===Length[additional] &&
        row["BranchLoopOrders"]===tasks[[First[c["TaskNumbers"]],2,"ContributionIdentity","ContributionMetadata","BranchLoopOrders"]]]],
        {contributions,classes}],Return[Failure["AssemblyClassificationCutMismatch",<||>]]]];
  result
];
bareAssemblyResultCheck[_,_] := Failure["BareIntegralAssemblyResultRequired",<||>];
ValidateBareIntegralAssemblyResult[result_] := bareAssemblyResultCheck[result,True];

(* Reading an already constructed result does not repeat source validation. *)
BareIntegralAssemblyTasks[BareIntegralAssemblyResult[data_Association]] :=
  If[MatchQ[Lookup[data,"IntegralTasks",None],{___IntegralTaskIR}],data["IntegralTasks"],
    Failure["BareAssemblyIntegralTasksRequired",<||>]];
BareIntegralAssemblyTasks[___] := Failure["BareIntegralAssemblyResultRequired",<||>];
