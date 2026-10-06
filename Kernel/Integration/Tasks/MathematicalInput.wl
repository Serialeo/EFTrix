(* 02 has already delivered complete mathematical integrals. Scheduling adds
   source identity alongside the mathematical data; it does not reinterpret it. *)
ClearAll[integralTaskInput,bareEvaluationSourceBinding];
integralTaskInput[task_MathematicalIntegral,binding_Association] :=
  Join[KeyDrop[task[[2]],"Origin"],<|"SourceBinding"->binding|>];
integralReductionStructure[input_Association] := <|
  "CoordinateRoles"->If[input["Integration"]["Variables"]==={},{},{"VectorIntegration"}]|>;

bareEvaluationSourceBinding[task_MathematicalIntegral] := <|"ID"->task[[1]]|>;
