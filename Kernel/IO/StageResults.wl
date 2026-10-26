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

(* Stage WXF files hold ordinary records and System mathematics, like the
   in-memory stages. In memory a pending integral is ScalarIntegral and a
   boundary value is BoundaryValuePower; on disk
     ScalarIntegral[{x,...},{{a,b},...},f,<|"ConvergenceConditions"->c|>]
       = Inactive[Integrate][f,{x,a,b},...,Assumptions->c],
     BoundaryValuePower[b,p,s,w] = (b+I s w epsilon)^p,
   and the largest mathematical expression containing epsilon, outside every
   integral over it, is Inactive[Limit][...,epsilon->0,Direction->"FromAbove"].
   Symbols of EFTrix contexts are written in the neutral data namespace
   Data`; association keys take part in the renaming. A generated symbol
   (name$n, its context naming the process that made it) is written as
   Data`Generated`name$k, numbered per name by first occurrence in the file;
   reading puts the symbols of one file in a context of their own, so files
   read into one process never share a generated symbol. Reading restores
   the in-memory objects up to these names; it does not check them. *)
ClearAll[stageEpsilon,stageStandardForm,stageAssumptions,stageEncode,stageDecode,stageWrapLimits,stageBoundaryValue,
  stageSymbols,stageRename,stageShortNames,stageOwnNames];
stageEpsilon=Symbol["EFTrix`Generated`boundaryEpsilon"];

stageSymbols[value_,from_String,to_String] := value/.{
  a_Association :> With[{data=Association[stageSymbols[#,from,to]&/@Normal[a]]},data/;True],
  symbol_Symbol/;StringStartsQ[Context[symbol],from] :>
    With[{name=Symbol[to<>StringDrop[Context[symbol]<>SymbolName[symbol],StringLength[from]]]},name/;True]
};

(* Symbol renaming that enters association keys. *)
stageRename[value_,names_Association] := value/.{
  a_Association :> With[{data=Association[stageRename[#,names]&/@Normal[a]]},data/;True],
  symbol_Symbol/;KeyExistsQ[names,Unevaluated[symbol]] :> With[{name=names[Unevaluated[symbol]]},name/;True]};

stageShortNames[value_] := Module[{symbols,bases,counts=<||>},
  symbols=Select[executionGeneratedSymbols[HoldComplete[value]/.Association->Inactive[Association]],
    Replace[#,HoldComplete[s_]:>StringStartsQ[Context[Unevaluated[s]],"EFTrix`"]]&];
  bases=Replace[#,HoldComplete[s_]:>StringDelete[SymbolName[Unevaluated[s]],"$"~~DigitCharacter..~~EndOfString]]&/@symbols;
  stageRename[value,Association@MapThread[Function[{held,base},
    counts[base]=Lookup[counts,base,0]+1;
    Replace[held,HoldComplete[s_]:>(Unevaluated[s]->Symbol["EFTrix`Generated`"<>base<>"$"<>ToString[counts[base]]])]],
    {symbols,bases}]]];

stageOwnNames[value_] := Module[{context="EFTrix`Generated`R"<>StringDelete[CreateUUID[],"-"]<>"`",symbols},
  symbols=Select[executionGeneratedSymbols[HoldComplete[value]/.Association->Inactive[Association]],
    Replace[#,HoldComplete[s_]:>Context[Unevaluated[s]]==="EFTrix`Generated`"]&];
  stageRename[value,Association@Map[Replace[#,HoldComplete[s_]:>(Unevaluated[s]->Symbol[context<>SymbolName[Unevaluated[s]]])]&,symbols]]];

(* From the root, containers (lists, records, rules and the body of a
   function) are entered; the first mathematical node that contains epsilon
   is the largest such expression and is wrapped. *)
stageWrapLimits[value_] := Which[
  FreeQ[value,stageEpsilon],value,
  MatchQ[Head[value],List|Association|Rule|RuleDelayed],stageWrapLimits/@value,
  Head[value]===Function && Length[value]===2,Function[Evaluate[value[[1]]],Evaluate[stageWrapLimits[value[[2]]]]],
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
stageEncode[value_] := stageSymbols[stageShortNames[stageWrapLimits[stageStandardForm[value]]],"EFTrix`","Data`"];

(* The base is linear in epsilon; the sign is the sign of the numeric factor
   of the epsilon coefficient, the remaining positive factor is the width. *)
stageBoundaryValue[sum_Plus,power_] := Module[{terms=ExpressionArguments[sum],linear,coefficient,factors},
  linear=Select[terms,!FreeQ[#,stageEpsilon]&];
  coefficient=Together[FirstArgument[linear]/(I stageEpsilon)];
  factors=FactorTermsList[coefficient];
  BoundaryValuePower[Total[Complement[terms,linear]],power,Sign[FirstArgument[factors]],
    Abs[FirstArgument[factors]] Times@@Rest[factors]]
];

stageDecode[value_] := With[{epsilon=stageEpsilon},Module[{linearQ,decoded},
  linearQ[sum_] := Head[sum]===Plus && With[{linear=Select[ExpressionArguments[sum],!FreeQ[#,epsilon]&]},
    Length[linear]===1 && FreeQ[FirstArgument[linear]/epsilon,epsilon]];
  decoded=stageOwnNames[stageSymbols[value,"Data`","EFTrix`"]]/.Inactive[Limit][body_,epsilon->0,Direction->"FromAbove"]:>With[{result=body/.{
      Power[base_,power_]/;linearQ[base]:>With[{boundary=stageBoundaryValue[base,power]},boundary/;True],
      sum_Plus/;linearQ[sum]:>With[{boundary=stageBoundaryValue[sum,1]},boundary/;True]}},result/;True];
  decoded//.Inactive[Integrate][body_,iterators:(_List|_Element)..,options___Rule]:>
    With[{result=ScalarIntegral[FirstArgument/@{iterators},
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
(* The graph stage declares the algebra spaces of its model. *)
ClearAll[WriteGraphGenerationResult,ReadGraphGenerationResult];
WriteGraphGenerationResult[path_String,result_?(RecordQ["GraphStage"])] := stageWriteResult[path,result];
WriteGraphGenerationResult[___] := Failure["ExplicitPathAndGraphStageRequired",<||>];
ReadGraphGenerationResult[path_String] := With[{data=stageReadResult[path,"GraphGeneration"]},
  If[!FailureQ[data],$algebraSpaceDeclarations=Join[$algebraSpaceDeclarations,data["SpaceDefinitions"]]];
  data];
ReadGraphGenerationResult[___] := Failure["ExplicitGraphGenerationPathRequired",<||>];

(* Assembly-stage handoff *)
(* Explicit paths only; no discovery, checkpoint state or stored answers. *)
ClearAll[WriteBareIntegralAssemblyResult,ReadBareIntegralAssemblyResult];
WriteBareIntegralAssemblyResult[path_String,result_?(RecordQ["AssemblyStage"])] :=
  stageWriteResult[path,result];
WriteBareIntegralAssemblyResult[___] := Failure["ExplicitPathAndAssemblyStageRequired",<||>];
ReadBareIntegralAssemblyResult[path_String] :=
  stageReadResult[path,"BareIntegralAssembly"];
ReadBareIntegralAssemblyResult[___] := Failure["ExplicitBareIntegralAssemblyPathRequired",<||>];

(* Family-stage handoff *)
(* Explicit family-stage handoff; no discovery, cache lookup or reduction. *)
ClearAll[WriteBareIntegralFamilyInventoryResult,ReadBareIntegralFamilyInventoryResult];
WriteBareIntegralFamilyInventoryResult[path_String,result_?(RecordQ["FamilyStage"])] :=
  stageWriteResult[path,result];
WriteBareIntegralFamilyInventoryResult[___] := Failure["ExplicitPathAndFamilyStageRequired",<||>];
ReadBareIntegralFamilyInventoryResult[path_String] :=
  stageReadResult[path,"BareIntegralFamilyInventory"];
ReadBareIntegralFamilyInventoryResult[___] := Failure["ExplicitBareIntegralFamilyInventoryPathRequired",<||>];

(* Reduction-stage handoff *)
(* Explicit stage handoff, using the current source contract. *)
ClearAll[WriteBareIntegralReductionResult,ReadBareIntegralReductionResult];
WriteBareIntegralReductionResult[path_String,result_?(RecordQ["ReductionStage"])] :=
  stageWriteResult[path,result];
WriteBareIntegralReductionResult[___] := Failure["ExplicitPathAndReductionStageRequired",<||>];
ReadBareIntegralReductionResult[path_String] :=
  stageReadResult[path,"BareIntegralReduction"];
ReadBareIntegralReductionResult[___] := Failure["ExplicitBareIntegralReductionPathRequired",<||>];

(* Outer-integral (05-masters) handoff *)
(* Explicit stage-05 delivery without evaluation or re-validation. *)
ClearAll[WriteBareOuterIntegralResult,ReadBareOuterIntegralResult];
WriteBareOuterIntegralResult[path_String,result_?(RecordQ["OuterStage"])] :=
  stageWriteResult[path,result];
WriteBareOuterIntegralResult[___] := Failure["ExplicitPathAndOuterStageRequired",<||>];
ReadBareOuterIntegralResult[path_String] :=
  stageReadResult[path,"BareOuterIntegral"];
ReadBareOuterIntegralResult[___] := Failure["ExplicitBareOuterIntegralPathRequired",<||>];

(* Outer integration and ordered expansion handoff *)
(* Explicit stage-06 delivery without evaluation or re-validation. *)
ClearAll[WriteBareOrderedExpansionResult,ReadBareOrderedExpansionResult];
WriteBareOrderedExpansionResult[path_String,result_?(RecordQ["ExpansionStage"])] :=
  stageWriteResult[path,result];
WriteBareOrderedExpansionResult[___] := Failure["ExplicitPathAndExpansionStageRequired",<||>];
ReadBareOrderedExpansionResult[path_String] :=
  stageReadResult[path,"BareOrderedExpansion"];
ReadBareOrderedExpansionResult[___] := Failure["ExplicitBareOrderedExpansionPathRequired",<||>];

(* Independent numerical verification handoff. Completed item values are
   consumed directly, including when only some groups have finished. *)
ClearAll[WriteBareNumericalCheckResult,ReadBareNumericalCheckResult];
WriteBareNumericalCheckResult[path_String,result_?(RecordQ["NumericalCheckStage"])] := stageWriteResult[path,result];
WriteBareNumericalCheckResult[___] := Failure["ExplicitPathAndNumericalCheckStageRequired",<||>];
ReadBareNumericalCheckResult[path_String] := stageReadResult[path,"BareNumericalCheck"];
ReadBareNumericalCheckResult[___] := Failure["ExplicitBareNumericalCheckPathRequired",<||>];
