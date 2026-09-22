(* A shared mathematical representation. Coordinates are explicit operands,
   so a consuming endpoint theorem never depends on its producer's symbols. *)
ClearAll[ValidateTwoCutAngularIntegralIR];

ValidateTwoCutAngularIntegralIR[object:TwoCutAngularIntegralIR[data_Association]] := Module[
  {coordinates,variables,context,character,angular,failure},
  failure=integralContextFieldFailure["TwoCutAngularIntegral",data,"Representation"];
  If[FailureQ[failure],Return[failure]];
  If[!ContainsAll[Keys[data],{"Coordinates","Context","Character","InvariantPower","Angular","PhaseSpaceVolume"}] ||
      !AllTrue[Lookup[data,{"Coordinates","Context","Character","Angular","PhaseSpaceVolume"}],AssociationQ] ||
      Sort[Keys[data["PhaseSpaceVolume"]]]=!={"Coefficient","InvariantPower"},
    Return[Failure["InvalidTwoCutAngularIntegralData",<||>]]];
  {coordinates,context,character,angular}=Lookup[data,{"Coordinates","Context","Character","Angular"}];
  If[Sort[Keys[coordinates]]=!=Sort[{"TotalPlus","TotalProduct","Fractions","InvariantRatio"}] ||
      !MatchQ[coordinates["Fractions"],{_Symbol,_Symbol}] ||
      !AllTrue[Lookup[coordinates,{"TotalPlus","TotalProduct","InvariantRatio"}],MatchQ[#,_Symbol]&],
    Return[Failure["ExplicitTwoCutAngularCoordinatesRequired",<||>]]];
  variables=Flatten[Lookup[coordinates,{"TotalPlus","TotalProduct","Fractions","InvariantRatio"}]];
  If[!AllTrue[variables,MatchQ[#,_Symbol] && Context[#]=!="System`"&] || !DuplicateFreeQ[variables] ||
      !ContainsAll[Keys[context],{"Dimension","DimensionSymbol","SquaredDistance","Assumptions"}] ||
      !ContainsAll[Keys[character],{"Rates","FourierCoefficient","ReconstructionResidual"}] ||
      !MatchQ[character["Rates"],{_,_}] || character["ReconstructionResidual"]=!=0 ||
      !ContainsAll[Keys[angular],{"Expression","SourceExpression","ReconstructionResidual","InitialAngularDomain"}] ||
      angular["ReconstructionResidual"]=!=0 ||
      !FreeQ[{context,character,data["InvariantPower"]},Alternatives@@variables] ||
      !FreeQ[angular,Alternatives@@Lookup[coordinates,{"TotalPlus","TotalProduct"}]] ||
      !FreeQ[angular["Expression"],Alternatives@@coordinates["Fractions"]] || !FreeQ[data,_Missing],
    Return[Failure["InvalidTwoCutAngularIntegralStructure",<||>]]];
  object
];
ValidateTwoCutAngularIntegralIR[_] := Failure["TwoCutAngularIntegralRequired",<||>];

integralReductionStructureFields[TwoCutAngularIntegralIR] = {"InvariantPower"};
integralReductionStructure[TwoCutAngularIntegralIR[data_Association]] := KeyTake[data,{"InvariantPower"}];
