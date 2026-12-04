(* Exact family classification for the projections of one shared collection.
   The coefficients of each integral stay in its own projection. Only representative
   problems and the maps needed by reduction and by the reconstruction of each integral survive. *)
ClearAll[ibpFamilyInventoryMergedProblem, BuildIBPFamilyInventory];

ibpFamilyInventoryMergedProblem[class_Association] := Module[
  {representative=class["RepresentativeProblem"], maps, targets, preferred},
  maps=Lookup[class["Members"],"MappingToRepresentative"];
  targets=SortBy[DeleteDuplicates@Flatten[Lookup[maps,"MappedTargets"],1],ibpFamilyCanonicalString];
  preferred=SortBy[DeleteDuplicates@Flatten[Lookup[maps,"MappedPreferredIntegrals"],1],ibpFamilyCanonicalString];
  <|"ProblemID"->{representative[[1]],"InventoryRepresentative"},"Specification"->Join[representative[[2]],<|"Targets"->targets,"PreferredIntegrals"->preferred|>]|>
];

BuildIBPFamilyInventory[projections:{___?(RecordQ["IntegralFamilyProjection"])}] := Module[
  {classes={}, keyToClass=<||>, canonicalCache=<||>, projection, externalKinematics,
   problems, problem, core, externalIdentities, coreKey, canonical, key,
   classIndex, mapping, member, merged},
  Do[
    projection=projections[[inputIndex]];
    externalKinematics=Association[projection[[2,"ExternalKinematics"]]];
    problems=projection[[2,"Problems"]];
    Do[
      problem=problems[[problemIndex]];
      core=ibpFamilyReductionCoreData[problem[[2]]];
      externalIdentities=Lookup[externalKinematics,core["ExternalMomenta"]];
      coreKey={ibpFamilyCanonicalCoreKey[core],externalIdentities};
      If[!KeyExistsQ[canonicalCache,coreKey],
        AssociateTo[canonicalCache,coreKey->ibpFamilyCanonicalDataFromCore[core,externalIdentities]]];
      canonical=canonicalCache[coreKey];
      key=canonical["CanonicalString"];
      If[!KeyExistsQ[keyToClass,key],
        AppendTo[classes,<|"RepresentativeProblem"->problem,"RepresentativeCore"->core,
          "RepresentativeCanonical"->canonical,"Members"->{}|>];
        AssociateTo[keyToClass,key->Length[classes]]];
      classIndex=keyToClass[key];
      mapping=ibpFamilyDirectionMap[core,classes[[classIndex,"RepresentativeCore"]],
        canonical,classes[[classIndex,"RepresentativeCanonical"]]];
      member=<|"InputIndex"->inputIndex,"ProjectionProblemIndex"->problemIndex,
        "Core"->core,"MappingToRepresentative"->mapping|>;
      classes[[classIndex,"Members"]]=Append[classes[[classIndex,"Members"]],member],
      {problemIndex,Length[problems]}],
    {inputIndex,Length[projections]}];
  classes=Map[Function[class,
    merged=ibpFamilyInventoryMergedProblem[class];
    Join[KeyTake[class,{"RepresentativeCore","Members"}],
      <|"MergedProblem"->merged,"MemberCount"->Length[class["Members"]],
        "MergedTargetCount"->Length[merged[[2,"Targets"]]]|>]],classes];
  <|"InventoryID"->{"IBPFamilyInventory",Length[projections]},"Inventory"-><|"Classes"->classes|>|>
];

BuildIBPFamilyInventory[___] := Failure["IBPFamilyProjectionListRequired",<||>];
