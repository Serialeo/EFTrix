(* Finite instantiation of explicitly declared momentum-space rule templates.
   Reuses the finite list/product notation also used by source emissions. This
   code does not differentiate an action or know any model's vertex formula. *)
ClearAll[bulkFamilyMultiplicities, instantiateBulkVertexFamily,
  compileBulkVertexFamilies, bulkSymmetrizeKernel];

bulkFamilyMultiplicities[id_, data_Association, target_Association] := Module[
  {grade, lower, positive},
  grade = Lookup[data, "PerturbativeOrderPerMultiplicity", None];
  lower = Lookup[data, "MinimumMultiplicity", None];
  If[! AssociationQ[grade] || ! IntegerQ[lower] || lower < 1 ||
      ! AllTrue[Values[grade], IntegerQ[#] && # >= 0 &] ||
      ! ContainsAll[Keys[target], Keys[grade]],
    Return[Failure["InvalidBulkVertexFamilyGrade", <|"FamilyID" -> id|>]]];
  positive = Select[Keys[grade], grade[#] > 0 &];
  If[positive === {} || ! AllTrue[Values[target], IntegerQ[#] && # >= 0 &],
    Return[Failure["UnboundedBulkVertexFamily", <|"FamilyID" -> id, "Grade" -> grade|>]]];
  Range[lower, Min[Quotient[target[#], grade[#]] & /@ positive]]
];

(* A full Bose vertex has one assignment. Permute each leg's momentum and all
   of its indices together, once, inside the kernel. No factorial is inserted. *)
bulkSymmetrizeKernel[kernel_, bindings_List, slots_List, positions_List] := Module[
  {group, signatures, terms, rules},
  If[! DuplicateFreeQ[positions] ||
      ! AllTrue[positions, IntegerQ[#] && 1 <= # <= Length[slots] &],
    Return[Failure["InvalidBulkSymmetricSlots", <|"Positions" -> positions|>]]];
  group = slots[[positions]];
  signatures = {#["Field"], #["Orientation"], {#[[2]], #[[3]]} & /@ #["Indices"]} & /@ group;
  If[Length[DeleteDuplicates[signatures]] > 1,
    Return[Failure["NonidenticalBulkSymmetricSlots", <|"Slots" -> group|>]]];
  terms = Map[Function[permuted,
    rules = Join[
      MapThread[IRRayMomentum[#1["SlotID"]] -> IRRayMomentum[#2["SlotID"]] &,
        {group, permuted}],
      Flatten[MapThread[Thread[#1["Indices"] -> #2["Indices"]] &, {group, permuted}], 1]
    ];
    If[bindings === {}, kernel /. rules,
      IRBoundExpression[kernel, bindings] /. rules]
  ], Permutations[group]];
  If[Length[terms] === 1, First[terms], IRSum[terms]]
];

instantiateBulkVertexFamily[
  BulkVertexFamily[id_, data_Association], count_Integer, target_Association
] := Module[{template, parameter, slots, range, kernel, grade, order},
  parameter = Lookup[data, "MultiplicityParameter", None];
  template = Lookup[data, "RuleTemplate", None];
  If[! MatchQ[parameter, EmissionParameter[_]] || ! AssociationQ[template],
    Return[Failure["InvalidBulkVertexFamilyTemplate", <|"FamilyID" -> id|>]]];
  If[! AllTrue[{"Slots", "Kernel", "IndexBindings", "SymmetricSlotRange",
        "EFTPower", "TopologyRole"}, KeyExistsQ[template, #] &],
    Return[Failure["IncompleteBulkVertexFamilyTemplate", <|"FamilyID" -> id|>]]];
  template = instantiateEmissionTemplate[template, parameter[[1]], count];
  If[! compileEFTPowerQ[template["EFTPower"]],
    Return[Failure["InvalidBulkRuleEFTPower", <|"FamilyID" -> id,
      "EFTPower" -> template["EFTPower"]|>]]];
  slots = Flatten[template["Slots"], 1];
  range = template["SymmetricSlotRange"];
  If[! ListQ[slots] || ! AllTrue[slots, Function[slot, AssociationQ[slot] &&
        AllTrue[{"SlotID", "Field", "Orientation", "Indices"}, KeyExistsQ[slot, #] &]]],
    Return[Failure["InvalidBulkVertexFamilySlots", <|"FamilyID" -> id|>]]];
  If[! DuplicateFreeQ[Lookup[slots, "SlotID"]] ||
      ! AllTrue[slots, MatchQ[#["Indices"], {___IRIndex}] &] ||
      ! MatchQ[range, {_Integer, _Integer}] || ! ListQ[template["IndexBindings"]],
    Return[Failure["InvalidBulkVertexFamilySlots", <|"FamilyID" -> id|>]]];
  If[! FreeQ[{slots, template["Kernel"], template["IndexBindings"]}, _EmissionParameter | _EmissionIndex | _EmissionList |
        _EmissionSum | _EmissionProduct | _Failure | _Missing],
    Return[Failure["UnresolvedBulkVertexFamily", <|"FamilyID" -> id, "Multiplicity" -> count|>]]];
  kernel = bulkSymmetrizeKernel[template["Kernel"], template["IndexBindings"],
    slots, Range @@ range];
  If[FailureQ[kernel], Return[kernel]];
  grade = data["PerturbativeOrderPerMultiplicity"];
  order = AssociationMap[count Lookup[grade, #, 0] &, Keys[target]];
  BulkVertexRule[{id, count}, Join[KeyDrop[template, {"SymmetricSlotRange"}], <|
    "Slots" -> slots, "SlotSymmetry" -> {Range[Length[slots]]},
    "Kernel" -> kernel, "IndexBindings" -> {}, "PerturbativeOrder" -> order
  |>]]
];

compileBulkVertexFamilies[families_, target_Association] := Module[
  {rules, counts, failure},
  If[! MatchQ[families, {___BulkVertexFamily}] ||
      ! AllTrue[families, MatchQ[#, BulkVertexFamily[_, _Association]] &] ||
      ! DuplicateFreeQ[First /@ families],
    Return[Failure["InvalidBulkVertexFamilies", <||>]]];
  counts = bulkFamilyMultiplicities[#[[1]], #[[2]], target] & /@ families;
  failure = SelectFirst[counts, FailureQ, None];
  If[FailureQ[failure], Return[failure]];
  rules = Flatten[MapThread[Function[{family, multiplicities},
    instantiateBulkVertexFamily[family, #, target] & /@ multiplicities],
    {families, counts}], 1];
  failure = SelectFirst[rules, FailureQ, None];
  If[FailureQ[failure], failure, rules]
];
