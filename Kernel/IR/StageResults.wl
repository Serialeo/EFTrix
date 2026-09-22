(* Source identity belongs to the loaded framework, not to a scientific cache. *)
ClearAll[stageResultSourceSignature];
stageResultSourceSignature[] := If[AssociationQ[$EFTrixLoadedSourceIdentity],
  Hash[$EFTrixLoadedSourceIdentity,"SHA256"],
  Failure["EFTrixSourceIdentityUnavailable",<||>]];
