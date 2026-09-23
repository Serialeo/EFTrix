(* A completed graph-generation stage. Validation reads current structure;
   it never compiles a model, generates a graph or assembles an integrand. *)
ClearAll[graphGenerationGraphQ,graphClassificationQ,
  ValidateGraphGenerationResult];

graphClassificationQ[None,_List] := True;
graphClassificationQ[c_Association,signatures_List] := Module[{rows,born},
  If[Sort[Keys[c]]=!={"Born","Contributions"} || !AssociationQ[c["Born"]] ||
      !MatchQ[c["Contributions"],{___Association}],Return[False]];
  rows=c["Contributions"];born=c["Born"];
  Sort[Keys[born]]===Sort[{"CutParticleMultiplicity","ForwardGraphLoopOrder",
    "ConnectedComponentCount","DiagramCount","CutCount","ParticleContent"}] &&
  MatchQ[born["ParticleContent"], {___Association}] &&
  AllTrue[born["ParticleContent"], Sort[Keys[#]] === {"Field","Mode","Sector"} && FreeQ[#, _Missing] &] &&
  Length[born["ParticleContent"]] === born["CutParticleMultiplicity"] &&
  AllTrue[Values[KeyDrop[born,"ParticleContent"]],IntegerQ[#] && #>=0&] && born["CutCount"]>0 && born["DiagramCount"]>0 &&
  Lookup[rows,"CutGraphSignature",{}]===signatures &&
  AllTrue[rows,Sort[Keys[#]]===Sort[{"CutGraphSignature","WholeContributionClass",
      "AdditionalFinalStateMultiplicity","VirtualCorrectionLoopOrder","CorrectionOrder","BranchLoopOrders"}] &&
    IntegerQ[#["CutGraphSignature"]] && AssociationQ[#["BranchLoopOrders"]] &&
    Sort[Keys[#["BranchLoopOrders"]]]==={"AntiT","T"} &&
    AllTrue[Values[#["BranchLoopOrders"]],IntegerQ[#] && #>=0&] &&
    Total[Values[#["BranchLoopOrders"]]]===#["VirtualCorrectionLoopOrder"] &&
    AllTrue[Lookup[#,{"AdditionalFinalStateMultiplicity","VirtualCorrectionLoopOrder","CorrectionOrder"}],IntegerQ[#]&&#>=0&] &&
    #["CorrectionOrder"]===#["AdditionalFinalStateMultiplicity"]+#["VirtualCorrectionLoopOrder"] &&
    #["WholeContributionClass"]===If[#["CorrectionOrder"]===0,"Born",
      StringRepeat["R",#["AdditionalFinalStateMultiplicity"]]<>StringRepeat["V",#["VirtualCorrectionLoopOrder"]]]&]
];
graphClassificationQ[_,_] := False;

graphGenerationGraphQ[ForwardGraphIR[_,data_Association],problemID_] := Module[
  {vertices,edges,vertexIDs,edgeIDs},
  If[!ContainsAll[Keys[data],{"ProblemID","EnumerationID","Vertices","Edges","LoopOrder",
      "ConnectedComponentCount","PerturbativeOrder","CombinatorialFactor",
      "QGRAFRawSign","Provenance","CanonicalContent"}] || data["ProblemID"]=!=problemID,
    Return[False]];
  vertices=data["Vertices"];edges=data["Edges"];
  If[!MatchQ[vertices,{GraphVertexIR[_,_Association]...}] ||
      !MatchQ[edges,{GraphEdgeIR[_,_Association]...}],Return[False]];
  vertexIDs=First/@vertices;edgeIDs=First/@edges;
  VectorQ[vertexIDs,IntegerQ] && VectorQ[edgeIDs,IntegerQ] &&
    DuplicateFreeQ[vertexIDs] && DuplicateFreeQ[edgeIDs] &&
    AllTrue[vertices,ContainsAll[Keys[#[[2]]],{"Kind","ContourBranch","Fields",
      "CompiledVertexID","TopologyKey","PerturbativeOrder","EFTPower","MemberRuleIDs",
      "CandidateSourceRuleIDs","SourceVertexIDs","CanonicalColor","Provenance"}]&] &&
    AllTrue[edges,ContainsAll[Keys[#[[2]]],{"Source","Target","Field","DualField","Sector",
      "DualSector","Orientation","Statistics","Spin","SpinRepresentation",
      "PropagatorTopologyID","MemberRuleIDs","CanonicalColor","Provenance"}] &&
      ContainsAll[vertexIDs,Lookup[#[[2]],{"Source","Target"}]]&] &&
    IntegerQ[data["LoopOrder"]] && data["LoopOrder"]>=0 &&
    MatchQ[data["CombinatorialFactor"],_Integer|_Rational] && MemberQ[{-1,1},data["QGRAFRawSign"]] &&
    AssociationQ[data["Provenance"]] &&
    IntegerQ[Lookup[data["Provenance"],"QGRAFDiagramNumber",None]]
];
graphGenerationGraphQ[_,_] := False;

ValidateGraphGenerationResult[result:GraphGenerationResult[data_Association]] := Module[
  {problem,graphs,cuts,spec,signature,classes,born},
  If[Sort[Keys[data]]=!=Sort[{"SourceSignature","Problem","Measurement",
      "CutStateKinematics","CutScheme","ForwardGraphs","CutGraphs","Classification"}],
    Return[Failure["InvalidGraphGenerationResultFields",<||>]]];
  signature=stageResultSourceSignature[];
  If[FailureQ[signature],Return[signature]];
  If[data["SourceSignature"]=!=signature,
    Return[Failure["GraphGenerationSourceMismatch",<|
      "MessageTemplate"->"The graph result was produced by different framework source; regenerate it explicitly."|>]]];
  problem=data["Problem"];graphs=data["ForwardGraphs"];cuts=data["CutGraphs"];
  If[!FreeQ[result,_Failure|$Failed|$Aborted] ||
      !MatchQ[problem,CompiledMatrixElementProblem[_,_Association]] ||
      !ListQ[graphs] || !MatchQ[data["CutScheme"],CutScheme[_,_Association]] ||
      !MatchQ[data["CutStateKinematics"],CutStateKinematics[_Association]] ||
      !MatchQ[data["Measurement"],_MeasurementOperator|_IdentityMeasurement],
    Return[Failure["InvalidGraphGenerationResultData",<||>]]];
  If[!ContainsAll[Keys[problem[[2]]],{"Model","RuleDatabase","CalculationSpecification",
      "SourceContract","SourceVertexCatalog","RapidityRegulatorContext"}] ||
      !MatchQ[problem[[2,"SourceContract"]],SourceContract[_,_Association]],
    Return[Failure["GraphGenerationDefinitionsRequired",<||>]]];
  spec=problem[[2,"CalculationSpecification"]];
  If[!MatchQ[spec,ResolvedCalculationSpecification[_,_Association]] ||
      !ContainsAll[Keys[spec[[2]]],resolveCalculationRequiredRequestKeys[]] ||
      !AllTrue[graphs,graphGenerationGraphQ[#,problem[[1]]]&] ||
      !DuplicateFreeQ[First/@graphs] ||
      !DuplicateFreeQ[Lookup[#[[2,"Provenance"]],"QGRAFDiagramNumber"]&/@graphs],
    Return[Failure["InvalidGeneratedGraphCollection",<||>]]];
  If[!MatchQ[cuts,{___CutGraphIR}] || !DuplicateFreeQ[First/@cuts] ||
      !AllTrue[cuts,#[[2,"ProblemID"]]===problem[[1]] && MemberQ[graphs,#[[2,"ForwardGraph"]]]&] ||
      !graphClassificationQ[data["Classification"],Hash[#[[1]],"SHA256"]&/@cuts],
    Return[Failure["InvalidGeneratedCutCollection",<||>]]];
  If[AssociationQ[data["Classification"]],
    classes=data["Classification"]["Contributions"];born=data["Classification"]["Born"];
    If[!And@@MapThread[Function[{cut,row},
        row["AdditionalFinalStateMultiplicity"]===Length[cut[[2,"CutParticles"]]]-born["CutParticleMultiplicity"] &&
        row["BranchLoopOrders"]===cut[[2,"ContributionMetadata","BranchLoopOrders"]]],
        {cuts,classes}],Return[Failure["GraphClassificationCutMismatch",<||>]]]];
  result
];
ValidateGraphGenerationResult[___] := Failure["GraphGenerationResultRequired",<||>];
