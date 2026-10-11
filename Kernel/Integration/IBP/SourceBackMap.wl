(* Map a representative family's reduction back to one member source. Only the
   integral basis and the representative's reduction coefficients are
   relabelled; a source keeps its own combination, external factor and measure
   convention. *)

ClearAll[ibpFamilySourceBackMap];

(* The recorded source->representative signed permutation is bijective. Its inverse
   acts on propagator powers and momentum labels, not on source coefficients.
   Only the recorded unit-Jacobian signed permutation is inverted; no shift, scale or prescription change is inferred. *)
ibpFamilySourceBackMap[expression_, member_Association, class_Association] := Module[
  {integrals, mapped, sourceCore, representativeCore, mapping, inverseRules},
  sourceCore = member["Core"];
  representativeCore = class["RepresentativeCore"];
  mapping = member["MappingToRepresentative"];
  integrals = DeleteDuplicates@Cases[expression, Inactive[Integrate][_?(RecordQ["FamilyIntegral"])], {0, Infinity}];
  mapped = ibpFamilyMapIntegrals[
    integrals, representativeCore["Family"], sourceCore["Family"],
    Ordering[mapping["PropagatorIndexMap"]]
  ];
  inverseRules = ibpFamilyInverseMomentumRules@Join[
    mapping["LoopMomentumRules"], mapping["ExternalMomentumRules"]
  ];
  (* Integral labels contain only family names and integer powers, so their
     mapped RHS cannot expose a momentum relabelling. Apply both independent
     maps in one tree traversal, the rules compiled once for it. *)
  expression /. Dispatch[Join[Thread[integrals -> mapped], inverseRules]]
];
