(* Map a representative family's reduction back to one member family. Only the
   integral basis and the representative's reduction coefficients are
   relabelled; the integral keeps its own combination, external factor and measure
   convention. *)

ClearAll[ibpFamilyMemberBackMap];

(* The recorded member->representative signed permutation is bijective. Its inverse
   acts on propagator powers and momentum labels, not on the integral's coefficients.
   Only the recorded unit-Jacobian signed permutation is inverted; no shift, scale or prescription change is inferred. *)
ibpFamilyMemberBackMap[expression_, member_Association, class_Association] := Module[
  {integrals, mapped, memberCore, representativeCore, mapping, inverseRules},
  memberCore = member["Core"];
  representativeCore = class["RepresentativeCore"];
  mapping = member["MappingToRepresentative"];
  integrals = DeleteDuplicates@Cases[expression, Inactive[Integrate][_?(RecordQ["FamilyIntegral"])], {0, Infinity}];
  mapped = ibpFamilyMapIntegrals[
    integrals, representativeCore["Family"], memberCore["Family"],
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
