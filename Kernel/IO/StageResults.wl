(* Stage-file encoding, filesystem operations and explicit stage handoffs. *)

(* Shared file operations and mathematical encoding *)
(* Explicit stage-file I/O only. No default path, discovery or cache lookup. *)
ClearAll[stageWriteFile,stageWriteResult,stageReadResult];

stageWriteFile[path_String,value_,format_String] := Module[
  {target,temp=None,created,result,cleanup,cleaned},
  target=ExpandFileName[path];
  If[FileExistsQ[target],Return[Failure["StageOutputAlreadyExists",<|"Path"->target|>]]];
  If[!DirectoryQ[DirectoryName[target]],
    Return[Failure["StageOutputDirectoryRequired",<|"Path"->target|>]]];
  cleanup[] := If[StringQ[temp] && FileExistsQ[temp],
    If[TrueQ[Quiet@Check[DeleteFile[temp];True,False]],True,
      Failure["StageOutputCleanupFailed",<|"Path"->temp|>]],True];
  result=CheckAbort[
    created=Quiet@Check[CreateFile[FileNameJoin[{DirectoryName[target],
      ".eftrix-stage-"<>CreateUUID[]}]],$Failed];
    If[!StringQ[created],Failure["StageOutputCreationFailed",<|"Path"->target|>],
      temp=created;
      If[!StringQ[Quiet@Check[Switch[format,"Text",Export[temp,value,"Text",CharacterEncoding->"UTF-8"],
          "WXF",Export[temp,stageEncode[value],format],_,Export[temp,value,format]],$Failed]],
        Failure["StageOutputWriteFailed",<|"Path"->target|>],
        If[StringQ[Quiet@Check[RenameFile[temp,target,OverwriteTarget->False],$Failed]],
          target,Failure["StageOutputPublishFailed",<|"Path"->target|>]]]],
    cleaned=cleanup[];If[FailureQ[cleaned],Print[cleaned]];Abort[]];
  cleaned=cleanup[];
  If[FailureQ[cleaned],Failure["StageOutputCleanupFailed",<|"Cause"->cleaned,"Result"->result|>],result]
];

(* Stage WXF files use only System mathematics. In memory a pending integral
   is ScalarIntegral and a boundary value is BoundaryValuePower; on disk
     ScalarIntegral[{x,...},{{a,b},...},f,<|"ConvergenceConditions"->c|>]
       = Inactive[Integrate][f,{x,a,b},...,Assumptions->c],
     BoundaryValuePower[b,p,s,w] = (b+I s w epsilon)^p,
   and the largest mathematical expression containing epsilon, outside every
   integral over it, is Inactive[Limit][...,epsilon->0,Direction->"FromAbove"].
   Every EFTrix data object h[arguments] of the container structure is
     <|"Head"->name,"Context"->context,"Arguments"->{arguments}|>.
   Named special functions and objects inside mathematical expressions keep
   their heads. Reading restores the in-memory
   objects exactly; it does not check them. *)
ClearAll[stageEpsilon,stageStandardForm,stageAssumptions,stageEncode,stageDecode,stageWrapLimits,stageBoundaryValue,
  stageDataHeadQ,stageTagHeads,stageUntagHeads,stageTagQ];
stageEpsilon=Symbol["EFTrix`Generated`boundaryEpsilon"];

stageDataHeadQ[head_Symbol] := Context[head]=!="System`" &&
  !MemberQ[{KampeDeFeriet,GammaNormalizedMeijerG,VectorDelta},head];
stageDataHeadQ[_] := False;

(* Only the container structure is encoded: an association inside arithmetic
   would be threaded over, so data heads within mathematical expressions keep
   their heads. *)
stageTagHeads[value_] := Which[
  stageDataHeadQ[Head[value]],<|"Head"->SymbolName[Head[value]],"Context"->Context@@{Head[value]},
    "Arguments"->(stageTagHeads/@List@@value)|>,
  MatchQ[Head[value],List|Association|Rule|RuleDelayed],stageTagHeads/@value,
  True,value];

stageTagQ[node_] := With[{value=node},AssociationQ[value] && Keys[value]==={"Head","Context","Arguments"}];
stageUntagHeads[value_] := value/.node:(_Association|Association[___])/;stageTagQ[node] :>
  With[{data=node},With[{result=Symbol[data["Context"]<>data["Head"]]@@stageUntagHeads[data["Arguments"]]},
    result/;True]];

(* From the root, containers (lists, associations, rules and EFTrix data
   heads) are entered; the first mathematical node that contains epsilon is
   the largest such expression and is wrapped. *)
stageWrapLimits[value_] := Which[
  FreeQ[value,stageEpsilon],value,
  MatchQ[Head[value],List|Association|Rule|RuleDelayed] || stageDataHeadQ[Head[value]],
    stageWrapLimits/@value,
  True,Inactive[Limit][value,stageEpsilon->0,Direction->"FromAbove"]];

(* Replacements inside an Association are not evaluated afterwards, so every
   right-hand side is evaluated when its rule applies. Integrate is HoldAll,
   and so is its inactive form: its arguments are built first. *)
stageStandardForm[value_] := value/.{
  BoundaryValuePower[base_,power_,sign_,width_] :>
    With[{result=Power[base+I sign width stageEpsilon,power]},result/;True],
  ScalarIntegral[variables_List,domains_List,body_,properties_] :>
    With[{result=Inactive[Integrate]@@Join[{stageStandardForm[body]},
        MapThread[If[MatchQ[#2,{_,_}],Prepend[#2,#1],Element[#1,#2]]&,{variables,stageStandardForm[domains]}],
        stageAssumptions[properties]]},result/;True]};
(* Recorded collection items hold their associations inactive. *)
stageAssumptions[properties_Association] := KeyValueMap[Assumptions->#2&,KeyTake[properties,{"ConvergenceConditions"}]];
stageAssumptions[Inactive[Association][rules___]] := Cases[{rules},("ConvergenceConditions"->c_):>(Assumptions->c)];
stageEncode[value_] := stageTagHeads[stageWrapLimits[stageStandardForm[value]]];

(* The base is linear in epsilon; the sign is the sign of the numeric factor
   of the epsilon coefficient, the remaining positive factor is the width. *)
stageBoundaryValue[sum_Plus,power_] := Module[{terms=List@@sum,linear,coefficient,factors},
  linear=Select[terms,!FreeQ[#,stageEpsilon]&];
  coefficient=Together[First[linear]/(I stageEpsilon)];
  factors=FactorTermsList[coefficient];
  BoundaryValuePower[Total[Complement[terms,linear]],power,Sign[First[factors]],
    Abs[First[factors]] Times@@Rest[factors]]
];

stageDecode[value_] := With[{epsilon=stageEpsilon},Module[{linearQ,decoded},
  linearQ[sum_] := Head[sum]===Plus && With[{linear=Select[List@@sum,!FreeQ[#,epsilon]&]},
    Length[linear]===1 && FreeQ[First[linear]/epsilon,epsilon]];
  decoded=stageUntagHeads[value]/.Inactive[Limit][body_,epsilon->0,Direction->"FromAbove"]:>With[{result=body/.{
      Power[base_,power_]/;linearQ[base]:>With[{boundary=stageBoundaryValue[base,power]},boundary/;True],
      sum_Plus/;linearQ[sum]:>With[{boundary=stageBoundaryValue[sum,1]},boundary/;True]}},result/;True];
  decoded//.Inactive[Integrate][body_,iterators:(_List|_Element)..,options___Rule]:>
    With[{result=ScalarIntegral[First/@{iterators},
        Replace[{iterators},{{_,a_,b_}:>{a,b},Element[_,d_]:>d},{1}],body,
        If[{options}==={},<||>,<|"ConvergenceConditions"->(Assumptions/.{options})|>]]},result/;True]
]];

(* A stage file holds exactly the result produced upstream. Reading trusts that
   upstream: no digest, source binding or structural re-validation. Ordinary
   WXF import evaluates the payload as a fresh expression. *)
stageWriteResult[path_String,result_] := stageWriteFile[path,result,"WXF"];

stageReadResult[path_String,tag_String] := Module[{result},
  result=Quiet@Check[Import[path,"WXF"],$Failed];
  If[result===$Failed,Failure[tag<>"ReadFailed",<|"Path"->path|>],stageDecode[result]]
];

(* Graph-stage handoff *)
(* Explicit graph-stage data handoff; shared file mechanics live in StageResults. *)
ClearAll[WriteGraphGenerationResult,ReadGraphGenerationResult];
WriteGraphGenerationResult[path_String,result_GraphGenerationResult] :=
  stageWriteResult[path,result];
WriteGraphGenerationResult[___] := Failure["ExplicitPathAndGraphGenerationResultRequired",<||>];
ReadGraphGenerationResult[path_String] :=
  stageReadResult[path,"GraphGeneration"];
ReadGraphGenerationResult[___] := Failure["ExplicitGraphGenerationPathRequired",<||>];

(* Assembly-stage handoff *)
(* Explicit paths only; no discovery, checkpoint state or stored answers. *)
ClearAll[WriteBareIntegralAssemblyResult,ReadBareIntegralAssemblyResult];
WriteBareIntegralAssemblyResult[path_String,result_BareIntegralAssemblyResult] :=
  stageWriteResult[path,result];
WriteBareIntegralAssemblyResult[___] := Failure["ExplicitPathAndBareIntegralAssemblyResultRequired",<||>];
ReadBareIntegralAssemblyResult[path_String] :=
  stageReadResult[path,"BareIntegralAssembly"];
ReadBareIntegralAssemblyResult[___] := Failure["ExplicitBareIntegralAssemblyPathRequired",<||>];

(* Family-stage handoff *)
(* Explicit family-stage handoff; no discovery, cache lookup or reduction. *)
ClearAll[WriteBareIntegralFamilyInventoryResult,ReadBareIntegralFamilyInventoryResult];
WriteBareIntegralFamilyInventoryResult[path_String,result_BareIntegralFamilyInventoryResult] :=
  stageWriteResult[path,result];
WriteBareIntegralFamilyInventoryResult[___] := Failure["ExplicitPathAndBareIntegralFamilyInventoryResultRequired",<||>];
ReadBareIntegralFamilyInventoryResult[path_String] :=
  stageReadResult[path,"BareIntegralFamilyInventory"];
ReadBareIntegralFamilyInventoryResult[___] := Failure["ExplicitBareIntegralFamilyInventoryPathRequired",<||>];

(* Reduction-stage handoff *)
(* Explicit stage handoff, using the current source contract. *)
ClearAll[WriteBareIntegralReductionResult,ReadBareIntegralReductionResult];
WriteBareIntegralReductionResult[path_String,result_BareIntegralReductionResult] :=
  stageWriteResult[path,result];
WriteBareIntegralReductionResult[___] := Failure["ExplicitPathAndBareIntegralReductionResultRequired",<||>];
ReadBareIntegralReductionResult[path_String] :=
  stageReadResult[path,"BareIntegralReduction"];
ReadBareIntegralReductionResult[___] := Failure["ExplicitBareIntegralReductionPathRequired",<||>];

(* Final outer-integral handoff *)
(* Explicit final-stage delivery without evaluation or re-validation. *)
ClearAll[WriteBareOuterIntegralResult,ReadBareOuterIntegralResult];
WriteBareOuterIntegralResult[path_String,result_BareOuterIntegralResult] :=
  stageWriteResult[path,result];
WriteBareOuterIntegralResult[___] := Failure["ExplicitPathAndBareOuterIntegralResultRequired",<||>];
ReadBareOuterIntegralResult[path_String] :=
  stageReadResult[path,"BareOuterIntegral"];
ReadBareOuterIntegralResult[___] := Failure["ExplicitBareOuterIntegralPathRequired",<||>];

(* Outer integration and ordered expansion handoff *)
(* Explicit stage-06 delivery without evaluation or re-validation. *)
ClearAll[WriteBareOrderedExpansionResult,ReadBareOrderedExpansionResult];
WriteBareOrderedExpansionResult[path_String,result_BareOrderedExpansionResult] :=
  stageWriteResult[path,result];
WriteBareOrderedExpansionResult[___] := Failure["ExplicitPathAndBareOrderedExpansionResultRequired",<||>];
ReadBareOrderedExpansionResult[path_String] :=
  stageReadResult[path,"BareOrderedExpansion"];
ReadBareOrderedExpansionResult[___] := Failure["ExplicitBareOrderedExpansionPathRequired",<||>];
