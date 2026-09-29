(* Notation belongs to the declaring mathematical/physical object. It has no
   effect on its algebra, admissibility or evaluation. *)
ClearAll[irPresentationQ,irPresentationSymbolQ];
irPresentationSymbolQ[a_Association] :=
  Sort[Keys[a]]===Sort[{"Expression","TeX","Name"}] &&
  StringQ[a["TeX"]] && StringLength[a["TeX"]]>0 &&
  StringQ[a["Name"]] && StringLength[a["Name"]]>0;
irPresentationSymbolQ[_] := False;
irPresentationQ[a_Association] :=
  Complement[Keys[a],{"TeX","Name","Description","Definitions","Symbols","LineStyle","ArrowAtField"}]==={} &&
  AllTrue[Values[KeyTake[a,{"TeX","Name","Description"}]],StringQ] &&
  AllTrue[Values[KeyTake[a,{"TeX","Name"}]],StringLength[#]>0&] &&
  MatchQ[Lookup[a,"Definitions",{}],{___String}] &&
  MemberQ[{"Solid","Dashed","Dotted","Wavy","Curly"},Lookup[a,"LineStyle","Solid"]] &&
  MemberQ[{"None","Into","OutOf"},Lookup[a,"ArrowAtField","None"]] &&
  ListQ[Lookup[a,"Symbols",{}]] && AllTrue[Lookup[a,"Symbols",{}],irPresentationSymbolQ];
irPresentationQ[_] := False;
