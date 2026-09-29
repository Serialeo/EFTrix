(* Request-level geometric declarations shared by integration modules. Each
   constructor validates one declared object once per request; it performs no
   integration and knows no process or graph identity. *)
ClearAll[requestGeometryFailure,integralPrepareLightConeFrame,integralPrepareSquaredDistance];
requestGeometryFailure[tag_, data_:<||>] := Failure[tag,data];

integralPrepareLightConeFrame[frame_Association] := Module[{basis,space,directions,gram},
  basis=phaseSpaceLightConeBasisData[frame];If[FailureQ[basis],Return[basis]];
  space=basis["MomentumSpace"];directions=Lookup[basis,{"ProjectionDirection","ConjugateDirection"}];
  gram=Table[coefficientDomainToOrdinary[ReduceAlgebraIR[IRScalarProduct[space,a,b]]],
    {a,directions},{b,directions}];
  IntegralLightConeFrame[<|"Basis"->basis,"Gram"->gram|>]
];
integralPrepareLightConeFrame[_] := requestGeometryFailure["DeclaredLightConeFrameRequired"];
integralRegisterContextField["LightConeFrame",integralPrepareLightConeFrame];

integralPrepareSquaredDistance[value_] := Module[{bparameter,b2},
  bparameter=ValidateIRScalarParameter[value];
  If[FailureQ[bparameter],Return[bparameter]];
  b2=coefficientDomainToOrdinary[bparameter[[2,"Expression"]]];
  If[bparameter[[2,"MassDimension"]]=!=-2 || bparameter[[2,"Domain"]]=!=Reals,
    Return[requestGeometryFailure["RealLengthSquaredDeclarationRequired"]]];
  IntegralSquaredDistance[<|"DistanceParameter"->bparameter,"SquaredDistance"->b2|>]
];
integralRegisterContextField["SquaredDistance",integralPrepareSquaredDistance];
