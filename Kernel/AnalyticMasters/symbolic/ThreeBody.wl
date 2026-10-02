(* Three massless future cuts with no linear measurement delta.
   Put k1,k2 on independent physical cut momenta and k3=P-k1-k2.
   x_i=(P-k_i)^2/s are Dalitz coordinates, x_i>0 and Sum x_i=1.
   At fixed x the two spatial vectors have a fixed Gram H and their FULL
   orientation is Stiefel V2(R^(D-1)). Every quadratic propagator becomes
   an affine orientation factor with a polynomial Dalitz center.

   The raw cut density, for normalized orientation, is
     s^(D-3) Pi^(D-3/2)/(2^(D-1) Gamma[D/2-1] Gamma[(D-1)/2])
       Product x_i^(D/2-2) dx1 dx2.
   Sequential two-body cuts derive the normalization. The Stiefel moments
   then give the Dirichlet/Mellin-Barnes/Srivastava-Daoust closed form.
   No dimensional or regulator expansion, cut removal, or solver trial. *)
ClearAll[ibpThreeBodyShape,ibpThreeBodyChart,ibpThreeBodyInput];

ibpThreeBodyShape[data_Association] := Module[{cut,energy,loops},
  loops=data["LoopMomenta"];cut=Flatten@Position[data["Cut"],1];
  energy=Lookup[data,"CutEnergyMomenta",{}];
  Length[loops]===2 && Length[cut]===3 && Length[energy]===Length[data["Cut"]] &&
    AllTrue[energy[[cut]],#=!=0&] &&
    MatrixRank[Table[Coefficient[energy[[i]],l],{i,cut},{l,loops}]]===2
];

ibpThreeBodyChart[problem_IBPReductionProblemIR,integral_IBPIntegralIR] := Module[
  {data=problem[[2]],loops,external,cut,powers,energy,matrix,chosen,inverse,shift,
   k,xi,replacements,propagators,total,s,scalar,dot,restGram,cutScales,loop,
   constant,directions,cross,diagonal,center,remainder,factors={},weights,
   prefactor,active,rules,term,power,conditions,spatialGram,spatialDeterminant,
   coefficients,angularDirections,centers={},i,j},
  WithCleanup[
  If[!ibpThreeBodyShape[data],Return[None]];
  loops=data["LoopMomenta"];external=data["ExternalMomenta"];
  cut=Flatten@Position[data["Cut"],1];energy=data["CutEnergyMomenta"];
  powers=ibpIntegralEffectivePowers[integral,data];
  If[AnyTrue[powers[[cut]],#=!=1&],Return[None]];
  matrix=Table[Coefficient[energy[[i]],l],{i,cut},{l,loops}];
  chosen=SelectFirst[Subsets[Range[3],{2}],Det[matrix[[#]]]=!=0&,None];
  matrix=matrix[[chosen]];inverse=Inverse[matrix];
  shift=Expand[energy[[cut[[chosen]]]]/.Thread[loops->0]];
  k=Table[Unique["EFTrix`Private`threeBodyMomentum$",{Temporary}],2];
  xi=Table[Unique["EFTrix`Private`dalitzCoordinate$",{Temporary}],3];
  replacements=Thread[loops->Expand[inverse.(k-shift)]];
  propagators=Expand[Expand[data["Propagators"]/.replacements]/.data["ScalarProducts"]];
  energy=Expand[energy/.replacements];
  total=Expand[Total[energy[[cut]]]];
  If[!FreeQ[total,Alternatives@@k],Return[None]];
  scalar[value_] := Together[Expand[value]/.data["ScalarProducts"]];
  dot[a_,b_] := scalar[a b];s=dot[total,total];
  If[s===0 || !FreeQ[s,Alternatives@@Join[k,external]],Return[None]];
  cutScales=Table[loop=SelectFirst[k,Coefficient[energy[[i]],#]=!=0&,None];
    If[loop===None,Return[None,Module]];
    constant=Together[Coefficient[propagators[[i]],loop,2]/Coefficient[energy[[i]],loop]^2];
    If[constant===0 || !FreeQ[constant,Alternatives@@k] ||
        scalar[energy[[i]]^2-propagators[[i]]/constant]=!=0,Return[None,Module]];
    constant,{i,cut}];
  weights=ConstantArray[data["Dimension"]/2-1,3];
  prefactor=Abs[Det[matrix]]^-data["Dimension"] Times@@(cutScales^-1);
  active=Select[Complement[Range[Length[powers]],cut],powers[[#]]=!=0&];
  Do[
    power=powers[[i]];
    constant=Expand[propagators[[i]]/.Thread[k->0]];
    directions=Expand[Coefficient[propagators[[i]],#]/.Thread[k->0]]&/@k;
    diagonal=Coefficient[propagators[[i]],#,2]&/@k;
    cross=Coefficient[propagators[[i]],Times@@k];
    remainder=Expand[propagators[[i]]-constant-k.directions-diagonal.(k^2)-cross Times@@k];
    If[remainder=!=0,Return[None,Module]];
    center=Expand[constant+cross s xi[[3]]/2+
      Sum[(1-xi[[j]]) dot[total,directions[[j]]]/2,{j,2}]];
    AppendTo[centers,center];
    (* The rest-frame angular vectors are the projections orthogonal to P.
       P-only directions have no angular dependence and are Dalitz factors. *)
    directions=Together[Expand[#-dot[total,#] total/s]]&/@directions;
    (* Pure positive Dalitz monomials change the Dirichlet weight exactly.
       Other factors retain all their simplex and orientation correlations. *)
    rules=CoefficientRules[center,xi];
    If[directions==={0,0} && Length[rules]===1 &&
        AllTrue[First[First[rules]],IntegerQ[#]&&#>=0&] && Last[First[rules]]=!=0,
      term=First[rules];weights-=power First[term];
      prefactor*=eulerMellinBarnesPowerConstant[Last[term],power,Replace[data["Prescription"][[i]],0->1]],
      AppendTo[factors,<|"Center"->center,"Direction"->directions,"Power"->power,
        "Prescription"->Replace[data["Prescription"][[i]],0->1]|>]],{i,active}];
  (* An inactive line or external axis is not part of this integral's domain.
     Only the angular directions occurring in its actual factors enter the
     rest-frame Gram. This also makes canonical value transport intrinsic to
     the active mathematical integral. *)
  angularDirections=DeleteCases[DeleteDuplicates@Flatten[Lookup[factors,"Direction",{}]],0];
  restGram=Table[Together[dot[total,a] dot[total,b]/s-dot[a,b]],
    {a,angularDirections},{b,angularDirections}];
  coefficients=DeleteDuplicates@Join[{s},Flatten[restGram],Flatten[matrix],cutScales,
    Flatten[(Last/@CoefficientRules[#,xi])&/@centers],
    Flatten[(Last/@CoefficientRules[#,Join[k,external]])&/@propagators[[Union[active,cut]]]]];
  conditions=s>0&&Det[matrix]!=0&&Element[coefficients,Reals]&&And@@(#>0&/@cutScales)&&
    And@@(#>=0&/@(Together[Det[restGram[[#,#]]]]&/@Rest[Subsets[Range[Length[angularDirections]]]]));
  spatialGram=s/4 {{(1-xi[[1]])^2,(1-xi[[1]]) (1-xi[[2]])-2 xi[[3]]},
    {(1-xi[[1]]) (1-xi[[2]])-2 xi[[3]],(1-xi[[2]])^2}};
  (* Det H=s^2 x1 x2 x3/4 on Sum x=1. This identity is intrinsic to
     three massless momenta, independent of any family or external axes. *)
  spatialDeterminant=s^2 Times@@xi/4;
  <|"Parameters"->xi,"Weights"->weights,"Factors"->factors,
    "SpatialGram"->spatialGram,"SpatialDeterminant"->spatialDeterminant,
    "TotalMomentum"->total,"Invariant"->s,"Dimension"->data["Dimension"],
    "ScalarProducts"->data["ScalarProducts"],"Conditions"->conditions,
    "Prefactor"->prefactor s^(data["Dimension"]-3) Pi^(data["Dimension"]-3/2)/
      (2^(data["Dimension"]-1) Gamma[data["Dimension"]/2-1] Gamma[(data["Dimension"]-1)/2]),
    "Support"->IRProduct[{IRPositiveEnergyTheta[total],IRTheta[IRScalar[s]]}]|>,
  Clear[scalar,dot]]
];

ibpThreeBodyInput[chart_Association,requirements_Association,backend_] := Module[
  {total=chart["TotalMomentum"],s=chart["Invariant"],scalar,dot,gram,mb,form},
  WithCleanup[
  scalar[value_] := Together[Expand[value]/.chart["ScalarProducts"]];
  dot[a_,b_] := scalar[a b];
  gram[a_,b_] := Together[dot[total,a] dot[total,b]/s-dot[a,b]];
  mb=eulerMellinBarnesDirichletStiefel[chart["Weights"],chart["Factors"],chart["Parameters"],
    chart["SpatialGram"],chart["SpatialDeterminant"],chart["Dimension"]-1,
    Function[{a,b},gram[a,b]],chart["Conditions"]];
  If[mb===None,Return[None]];
  mb=Append[mb,"Prefactor"->chart["Prefactor"] mb["Prefactor"]];
  form=mellinBarnesAnalyticForm[mb,And@@requirements["KinematicConditions"]];
  <|"Input"-><|"Operation"->"MellinBarnes","Form"->form,"SectorConditions"->{},
      "Conditions"->And@@requirements["KinematicConditions"]|>,
    "Prefactor"->1,"Support"->chart["Support"],"Backend"->backend,
    "KinematicConditions"->requirements["KinematicConditions"],"ConvergenceDomain"->True,
    "AnalyticContinuation"-><|"Definition"->"MasslessDalitzDirichletAndFullStiefelHypergeometricGerm",
      "GermDomain"->mb["GermDomain"],"GermParameters"->mb["GermParameters"],
      "Boundary"->"OriginalUncutPowerPrescriptions"|>|>,
  Clear[scalar,dot,gram]]
];
