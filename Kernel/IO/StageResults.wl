(* Stage-file encoding, filesystem operations and explicit stage handoffs. *)

(* Shared file operations and mathematical encoding *)
(* Explicit stage-file I/O only. No default path, discovery or cache lookup. *)
ClearAll[stageWriteFile,stageWriteResult,stageReadResult];

(* The file is written beside its target and renamed over it, so an existing
   file is replaced in one step and never removed before its replacement is
   complete. *)
stageWriteFile[path_String,value_,format_String] := Module[
  {target,temp=None,created,result,cleanup,cleaned},
  target=ExpandFileName[path];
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
        If[StringQ[Quiet@Check[RenameFile[temp,target,OverwriteTarget->True],$Failed]],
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
   Data`; association keys take part in the renaming. Generated symbols
   retain their names and relative contexts: shortening them can reorder
   commutative expressions and change the identity of a completed item.
   Reading prefixes their original contexts with one file-owned context,
   so files read into one process never share a generated symbol. Reading restores
   the in-memory objects up to these names; it does not check them.
   Each rename is decided once per distinct symbol and applied in one
   dispatched traversal (stageRenameSymbols); reading maps a data symbol
   directly to its final name. *)
ClearAll[stageEpsilon,stageStandardForm,stageAssumptions,stageEncode,stageDecode,stageWrapLimits,stageBoundaryValue,
  stageAssociation,stageRenameSymbols,stageSymbols,stageReadName,stageIntegrals];
stageEpsilon=Symbol["EFTrix`Generated`boundaryEpsilon"];

(* The value with each distinct symbol s renamed to name[s], s held; None
   keeps it. Associations are made inert under the private head
   stageAssociation, so their keys are renamed in the same traversal; the
   head maps back exactly, leaving Inactive[Association] in the data alone. *)
stageRenameSymbols[value_,name_] := Module[{inert,rules},
  inert=HoldComplete[value]/.Association->stageAssociation;
  rules=Cases[Map[{#,name[#]}&,DeleteCases[executionDistinctSymbols[inert],HoldComplete[stageAssociation]]],
    {symbol_,new_/;new=!=None}:>executionSymbolRule[symbol,new]];
  If[rules==={},value,First[inert/.Dispatch[Append[rules,stageAssociation->Association]]]]];

stageSymbols[value_,from_String,to_String] := stageRenameSymbols[value,Function[held,Replace[held,
  HoldComplete[s_]:>If[StringStartsQ[Context[Unevaluated[s]],from],
    Symbol[to<>StringDrop[Context[Unevaluated[s]]<>SymbolName[Unevaluated[s]],StringLength[from]]],None]]]];

(* A data symbol read into context EFTrix`: a generated one, name$n, also
   under the file-owned context. *)
stageReadName[HoldComplete[s_],context_String] := If[!StringStartsQ[Context[Unevaluated[s]],"Data`"],None,
  With[{relative=StringDrop[Context[Unevaluated[s]],StringLength["Data`"]],name=SymbolName[Unevaluated[s]]},
    Symbol[If[StringMatchQ[name,__~~"$"~~DigitCharacter..],context,"EFTrix`"]<>relative<>name]]];

(* Inactive integrals as ScalarIntegral, the nested ones inside the same
   traversal. *)
stageIntegrals[value_] := value/.Inactive[Integrate][body_,iterators:(_List|_Element)..,options___Rule]:>
  With[{result=ScalarIntegral[FirstArgument/@{iterators},
      Replace[stageIntegrals[{iterators}],{{_,a_,b_}:>{a,b},Element[_,d_]:>d},{1}],stageIntegrals[body],
      If[{options}==={},<||>,<|"ConvergenceConditions"->(Assumptions/.stageIntegrals[{options}])|>]]},result/;True];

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
stageEncode[value_] := stageSymbols[stageWrapLimits[stageStandardForm[value]],"EFTrix`","Data`"];

(* The base is linear in epsilon; the sign is the sign of the numeric factor
   of the epsilon coefficient, the remaining positive factor is the width. *)
stageBoundaryValue[sum_Plus,power_] := Module[{terms=ExpressionArguments[sum],linear,coefficient,factors},
  linear=Select[terms,!FreeQ[#,stageEpsilon]&];
  coefficient=Together[FirstArgument[linear]/(I stageEpsilon)];
  factors=FactorTermsList[coefficient];
  BoundaryValuePower[Total[Complement[terms,linear]],power,Sign[FirstArgument[factors]],
    Abs[FirstArgument[factors]] Times@@Rest[factors]]
];

stageDecode[value_] := With[{epsilon=stageEpsilon},Module[{linearQ,decoded,
    context="EFTrix`Generated`R"<>StringDelete[CreateUUID[],"-"]<>"`"},
  linearQ[sum_] := Head[sum]===Plus && With[{linear=Select[ExpressionArguments[sum],!FreeQ[#,epsilon]&]},
    Length[linear]===1 && FreeQ[FirstArgument[linear]/epsilon,epsilon]];
  decoded=stageRenameSymbols[value,stageReadName[#,context]&]/.Inactive[Limit][body_,epsilon->0,Direction->"FromAbove"]:>With[{result=body/.{
      Power[base_,power_]/;linearQ[base]:>With[{boundary=stageBoundaryValue[base,power]},boundary/;True],
      sum_Plus/;linearQ[sum]:>With[{boundary=stageBoundaryValue[sum,1]},boundary/;True]}},result/;True];
  stageIntegrals[decoded]
]];

(* A stage file holds exactly the result produced upstream. Reading trusts that
   upstream: no digest, source binding or structural re-validation. Ordinary
   WXF import evaluates the payload as a fresh expression. *)
stageWriteResult[path_String,result_] := Module[{data=result,items},
  (* A stage owns the still-offered results it carries. Process-local file
     references are materialized here, never serialized as file paths. *)
  If[AssociationQ[data] && KeyExistsQ[data,"ItemResults"],
    items=bareStageItemPayload/@data["ItemResults"];
    If[AnyTrue[items,FailureQ],Return[SelectFirst[items,FailureQ]]];
    data=Append[data,"ItemResults"->items]];
  stageWriteFile[path,data,"WXF"]];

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
