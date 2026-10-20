(* Finite instantiation of explicitly declared momentum-space rule templates.
   Reuses the finite list/product notation also used by source emissions. This
   code does not differentiate an action or know any model's vertex formula. *)
ClearAll[bulkFamilyMultiplicities, instantiateBulkVertexFamily,
  compileBulkVertexFamilies, bulkSymmetrizeKernel];

bulkFamilyMultiplicities[id_, data_Association, target_Association, maximum_Integer] := Module[
  {grade, lower, positive},
  grade = Lookup[data, "PerturbativeOrderPerMultiplicity", None];
  lower = Lookup[data, "MinimumMultiplicity", None];
  If[! AssociationQ[grade] || ! IntegerQ[lower] || lower < 1 ||
      ! AllTrue[Values[grade], IntegerQ[#] && # >= 0 &] ||
      ! ContainsAll[Keys[target], Keys[grade]],
    Return[Failure["InvalidBulkVertexFamilyGrade", <|"FamilyID" -> id|>]]];
  positive = Select[Keys[grade], grade[#] > 0 &];
  If[positive === {},
    Return[Failure["UnboundedBulkVertexFamily", <|"FamilyID" -> id, "Grade" -> grade|>]]];
  Range[lower, maximum]
];

(* A full Bose vertex has one assignment. Permute each leg's momentum and all
   of its indices together, once, inside the kernel. No factorial is inserted.
   The kernel changes only through the legs it refers to: a permutation is
   determined by their images, and the remaining legs' arrangements give
   equal terms, counted once with their multiplicity. *)
bulkSymmetrizeKernel[kernel_, bindings_List, slots_List, positions_List] := Module[
  {group, signatures, referenced, multiplicity, terms, rules},
  If[! DuplicateFreeQ[positions] ||
      ! AllTrue[positions, IntegerQ[#] && 1 <= # <= Length[slots] &],
    Return[Failure["InvalidBulkSymmetricSlots", <|"Positions" -> positions|>]]];
  group = ObjectPart[slots, positions];
  signatures = {#["Field"], #["Orientation"], {ObjectPart[#, 2], ObjectPart[#, 3]} & /@ #["Indices"]} & /@ group;
  If[Length[DeleteDuplicates[signatures]] > 1,
    Return[Failure["NonidenticalBulkSymmetricSlots", <|"Slots" -> group|>]]];
  referenced = Select[group, Function[slot,
    ! FreeQ[{kernel, bindings}, (KeyValuePattern[{"Ray" -> slot["SlotID"]}]?(RecordQ["RayMomentum"]))] ||
      ! FreeQ[{kernel, bindings}, (KeyValuePattern[{"ExternalMomentum" -> slot["SlotID"]}]?(RecordQ["ExternalMomentum"]))] ||
      AnyTrue[slot["Indices"], ! FreeQ[{kernel, bindings}, #] &]]];
  multiplicity = Factorial[Length[group] - Length[referenced]];
  terms = Map[Function[images,
    rules = Join[
      MapThread[(KeyValuePattern[{"Ray" -> #1["SlotID"]}]?(RecordQ["RayMomentum"])) -> <|"Ray" -> #2["SlotID"]|> &,
        {referenced, images}],
      MapThread[(KeyValuePattern[{"ExternalMomentum" -> #1["SlotID"]}]?(RecordQ["ExternalMomentum"])) -> <|"ExternalMomentum" -> #2["SlotID"]|> &,
        {referenced, images}],
      Flatten[MapThread[Thread[#1["Indices"] -> #2["Indices"]] &, {referenced, images}], 1]
    ];
    Which[
      bindings === {} && multiplicity === 1, kernel /. rules,
      bindings === {}, Inactive[Apply][Times, {multiplicity, kernel /. rules}],
      multiplicity === 1, <|"Expression" -> kernel, "Bindings" -> bindings|> /. rules,
      True, <|"Expression" -> Inactive[Apply][Times, {multiplicity, kernel}], "Bindings" -> bindings|> /. rules]
  ], Permutations[group, {Length[referenced]}]];
  If[Length[terms] === 1, FirstArgument[terms], Inactive[Total][terms]]
];

instantiateBulkVertexFamily[
  (KeyValuePattern[{"FamilyID" -> id_, "Expansion" -> data_Association}]?(RecordQ["BulkVertexFamily"])), count_Integer, target_Association
] := Module[{template, parameter, slots, range, kernel, grade, order},
  parameter = Lookup[data, "MultiplicityParameter", None];
  template = Lookup[data, "RuleTemplate", None];
  If[! MatchQ[parameter, Indexed[Parameters`n, {_}]] || ! AssociationQ[template],
    Return[Failure["InvalidBulkVertexFamilyTemplate", <|"FamilyID" -> id|>]]];
  If[! AllTrue[{"Slots", "Kernel", "IndexBindings", "SymmetricSlotRange",
        "EFTPower", "TopologyRole"}, KeyExistsQ[template, #] &],
    Return[Failure["IncompleteBulkVertexFamilyTemplate", <|"FamilyID" -> id|>]]];
  template = instantiateEmissionTemplate[template, ObjectPart[parameter, 1], count];
  If[! NumberQ[template["EFTPower"]],
    Return[Failure["InvalidBulkRuleEFTPower", <|"FamilyID" -> id,
      "EFTPower" -> template["EFTPower"]|>]]];
  slots = Flatten[template["Slots"], 1];
  range = template["SymmetricSlotRange"];
  If[! ListQ[slots] || ! AllTrue[slots, Function[slot, AssociationQ[slot] &&
        AllTrue[{"SlotID", "Field", "Orientation", "Indices"}, KeyExistsQ[slot, #] &]]],
    Return[Failure["InvalidBulkVertexFamilySlots", <|"FamilyID" -> id|>]]];
  If[! DuplicateFreeQ[Lookup[slots, "SlotID"]] ||
      ! AllTrue[slots, MatchQ[#["Indices"], {(___?(RecordQ["Index"]))}] &] ||
      ! MatchQ[range, {_Integer, _Integer}] || ! ListQ[template["IndexBindings"]],
    Return[Failure["InvalidBulkVertexFamilySlots", <|"FamilyID" -> id|>]]];
  If[! FreeQ[{slots, template["Kernel"], template["IndexBindings"]}, (_?(RecordQ["ExpansionParameter"])) | (_?(RecordQ["ExpansionIndex"])) | (_?(RecordQ["EmissionList"])) |
        (_?(RecordQ["EmissionSum"])) | (_?(RecordQ["EmissionProduct"])) | _Failure | _Missing],
    Return[Failure["UnresolvedBulkVertexFamily", <|"FamilyID" -> id, "Multiplicity" -> count|>]]];
  kernel = bulkSymmetrizeKernel[template["Kernel"], template["IndexBindings"],
    slots, Range @@ range];
  If[FailureQ[kernel], Return[kernel]];
  grade = data["PerturbativeOrderPerMultiplicity"];
  order = AssociationMap[count Lookup[grade, #, 0] &, Keys[target]];
  <|"RuleID" -> {id, count}, "Interaction" -> Join[KeyDrop[template, {"SymmetricSlotRange"}], <|
    "Slots" -> slots, "SlotSymmetry" -> {Range[Length[slots]]},
    "Kernel" -> kernel, "IndexBindings" -> {}, "PerturbativeOrder" -> order
  |>]|>
];

compileBulkVertexFamilies[families_, target_Association, bounds_Association] := Module[
  {rules, counts, failure},
  If[! MatchQ[families, {(___?(RecordQ["BulkVertexFamily"]))}] ||
      ! AllTrue[families, MatchQ[#, (KeyValuePattern[{"FamilyID" -> _, "Expansion" -> _Association}]?(RecordQ["BulkVertexFamily"]))] &] ||
      ! DuplicateFreeQ[FirstArgument /@ families],
    Return[Failure["InvalidBulkVertexFamilies", <||>]]];
  counts = bulkFamilyMultiplicities[ObjectPart[#, 1], ObjectPart[#, 2], target,
    bounds[calculationIndexKey[FirstArgument[#]]]] & /@ families;
  failure = SelectFirst[counts, FailureQ, None];
  If[FailureQ[failure], Return[failure]];
  rules = Flatten[MapThread[Function[{family, multiplicities},
    instantiateBulkVertexFamily[family, #, target] & /@ multiplicities],
    {families, counts}], 1];
  failure = SelectFirst[rules, FailureQ, None];
  If[FailureQ[failure], failure, rules]
];
