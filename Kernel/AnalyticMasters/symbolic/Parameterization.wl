(* The family convention represents p.q by an ordinary degree-two monomial.
   This conversion changes notation only; FeynCalc performs parameterization. *)
feynmanScalar[polynomial_, momenta_List] := Total[Map[Function[term,
  term[[2]] Switch[Total[term[[1]]],
    0, 1,
    2, Apply[FeynCalc`SPD, Flatten[MapThread[ConstantArray, {momenta, term[[1]]}]]],
    _, Throw[Failure["NonScalarFeynmanPolynomial", <||>], parameterTag]]],
  CoefficientRules[Expand[polynomial], momenta]]];

feynmanParameterData[] := Catch[Module[
  {momenta, denominators, rules, active, kernel, parameters, fp, coordinates,
   simplex, jacobian, value,gammaFactors,convergence,i},
  If[!MemberQ[$Packages,"FeynCalc`"],
    Block[{$Context="Global`",$ContextPath={"Global`","System`"},
        Global`$FeynCalcStartupMessages=False,FeynCalc`$FeynCalcStartupMessages=False},
      Get[request["Packages"]["FeynCalc"]]]];
  If[!StringQ[FeynCalc`$FeynCalcVersion],Return[Failure["FeynCalcPackageLoadFailed",<||>]]];
  momenta = Join[request["LoopMomenta"], request["ExternalMomenta"]];
  denominators = feynmanScalar[#, momenta] & /@ request["Propagators"];
  rules = (feynmanScalar[First[#], momenta] -> Last[#]) & /@ request["ScalarProducts"];
  active = Select[Range[Length[denominators]], request["Powers"][[#]] =!= 0 &];
  kernel = Times @@ Map[Function[i, FeynCalc`GFAD[
    {{denominators[[i]], request["Prescription"][[i]]}, request["Powers"][[i]]}]], active];
  parameters = Unique["feynmanParameter$",{Temporary}];
  (* FeynCalc 10.2.1 re-derives F by contracting Q.M^-1.Q; when a quadratic
     propagator's linear term and an eikonal direction both enter Q, Contract
     reaches its one-argument prepareProductContractions call and aborts.
     U and F themselves are unaffected, so only that internal check is off. *)
  fp = FeynCalc`FCFeynmanParametrize[kernel, request["LoopMomenta"],
    FeynCalc`Names -> parameters, FeynCalc`FinalSubstitutions -> rules,
    "Euclidean" -> Lookup[request, "Euclidean", False],
    FeynCalc`FCReplaceD -> {D -> request["Dimension"]},
    FeynCalc`FeynmanIntegralPrefactor -> "Unity", Check -> False];
  If[! MatchQ[fp, {_, _, _List}], Return[None]];
  (* Integrate the native projective measure in the standard simplex gauge.
     Successive fractions map that simplex to a cube, with its full
     Jacobian. In particular, sum x_i=1 eliminates a unit-mass U polynomial
     before asking the engine to evaluate the parameter integral. *)
  coordinates = Table[Unique["feynmanCoordinate$",{Temporary}], Max[0, Length[fp[[3]]] - 1]];
  simplex = Table[coordinates[[i]] Times @@ (1 - Take[coordinates, i - 1]),
    {i, Length[coordinates]}];
  AppendTo[simplex, Times @@ (1 - coordinates)];
  jacobian = Times @@ Table[(1 - coordinates[[i]])^(Length[coordinates] - i),
    {i, Length[coordinates]}];
  value = jacobian * (fp[[1]] /. Thread[fp[[3]] -> Take[simplex, Length[fp[[3]]]]]);
  gammaFactors=Cases[If[Head[fp[[2]]]===Times,List@@fp[[2]],{fp[[2]]}],
    (Gamma[arg_] | Power[Gamma[arg_],n_Integer?Positive]):>arg];
  convergence=Re[request["Dimension"]]>0&&And@@Thread[Re[gammaFactors]>0];
  <|"Expression"->value,"Coordinates"->coordinates,
    "Domains"->ConstantArray[{0,1},Length[coordinates]],"Conditions"->request["Conditions"],
    "Prefactor"->fp[[2]],"ConvergenceConditions"->convergence|>
], parameterTag];

(* Construct and classify the parameter density. This operation performs no
   integration and no regulator expansion; None stays outside Symbolic. *)
prepareSymbolic[input_Association] := Block[{request=Join[input,KeyTake[request,{"Packages","Version"}]]},
  Module[{data,prepared,kernel,inputs,item},
    If[request["Operation"]==="Batch",
      inputs=Table[prepared=prepareSymbolic[Join[request["CommonInput"],item]];
        If[prepared===None || FailureQ[prepared],Return[prepared,Module]];prepared,
        {item,request["Inputs"]}];
      Return[<|"Operation"->"Batch","CommonInput"-><||>,"Inputs"->inputs|>]];
    data=Switch[request["Operation"],
      "FeynmanIntegral",feynmanParameterData[],
      "CutIntegral",
        If[Lookup[request,"AuxiliaryLimits",{}]=!={},Return[None]];
        kernel=Refine[Factor[D[request["Expression"],
          Evaluate[Sequence@@MapThread[List,{request["Virtualities"],request["CutOrders"]}]]]/
          Times@@(Factorial/@request["CutOrders"]) /.
          Thread[request["Virtualities"]->request["MassesSquared"]]],request["Conditions"]];
        Join[KeyTake[request,{"Coordinates","Domains","Conditions"}],
          <|"Expression"->kernel,"Prefactor"->request["CutNormalization"]|>],
      "RieszCutIntegral",
        Join[KeyTake[request,{"Expression","Coordinates","Domains","Conditions"}],
          <|"Prefactor"->request["Prefactor"],"Specializations"->request["Specializations"],
            "ContinuationConditions"->request["ContinuationConditions"]|>],
      "Integrate",Append[KeyTake[request,{"Expression","Coordinates","Domains","Conditions"}],"Prefactor"->1],
      _,Return[None]];
    If[data===None || FailureQ[data],Return[data]];
    If[!completeQ[data["Prefactor"]],Return[None]];
    prepared=mellinBarnesPrepare[data["Expression"],data["Coordinates"],data["Domains"],data["Conditions"]];
    If[prepared===None,Return[None]];
    prepared=Append[prepared,"Forms"->Map[
      Append[#,"Conditions"->(Lookup[#,"Conditions",True]&&Lookup[data,"ConvergenceConditions",True])]&,
      prepared["Forms"]]];
    prepared=Append[prepared,"ConvergenceConditions"->Lookup[data,"ConvergenceConditions",True]];
    prepared=Append[prepared,"Prefactor"->data["Prefactor"] prepared["Prefactor"]];
    If[Lookup[data,"Specializations",{}]==={},prepared,
      symbolicSpecializeGamma[prepared,data["Specializations"],data["ContinuationConditions"]]]
  ]
];
