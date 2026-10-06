(* The mathematical context of a stage and the runtime capabilities of one
   invocation. A saved stage carries only the mathematical context. *)
ClearAll[bareExecutionContext,bareMathematicalContext,$bareRuntimeContextFields];
$bareRuntimeContextFields={"IBPBackend","AnalyticBackend"};
bareMathematicalContext[context_Association] := KeyDrop[context,$bareRuntimeContextFields];

(* Runtime capabilities supplied for this invocation do not enter a saved
   mathematical remainder or replace its mathematical context. *)
bareExecutionContext[context_Association, execution_] :=
  If[! AssociationQ[execution] ||
      Complement[Keys[execution], $bareRuntimeContextFields] =!= {},
    Failure["InvalidBareExecution", <||>], Join[bareMathematicalContext[context], execution]];
