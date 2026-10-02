(* Two massless future cuts k and P-k, with uncut affine factors.
   In the rest frame k=P/2+sqrt(P^2) u/2, u on S^(D-2).
   The cut density for normalized orientation is
     2^(2-D) Pi^((D-1)/2) (P^2)^(D/2-2)/Gamma[(D-1)/2].
   Quotienting by k^2=0 makes every remaining quadratic line affine.
   Full sphere moments then close in the same normalized Gamma-array germ. *)
ClearAll[ibpTwoBodyShape,ibpTwoBodyChart,ibpTwoBodyInput];

ibpTwoBodyShape[data_Association] := Module[{cut,energy,loop,scales},
  If[Length[data["LoopMomenta"]]=!=1,Return[False]];
  loop=First[data["LoopMomenta"]];cut=Flatten@Position[data["Cut"],1];
  energy=Lookup[data,"CutEnergyMomenta",{}];
  If[!(Length[cut]===2 && Length[energy]===Length[data["Cut"]] &&
    AllTrue[energy[[cut]],#=!=0 && Coefficient[#,loop]=!=0&] &&
    Coefficient[Expand[Total[energy[[cut]]]],loop]===0),Return[False]];
  scales=Coefficient[data["Propagators"][[#]],loop,2]/
    Coefficient[energy[[#]],loop]^2&/@cut;
  !MemberQ[scales,0] && And@@MapThread[
    Together[Expand[#1^2-#2/#3]/.data["ScalarProducts"]]===0&,
    {energy[[cut]],data["Propagators"][[cut]],scales}]
];

ibpTwoBodyChart[problem_IBPReductionProblemIR,integral_IBPIntegralIR] := Module[
  {data=problem[[2]],loop,external,cut,energy,powers,k,coefficient,offset,
   replacement,propagators,total,s,scalar,dot,cutScales,prefactor,active,
   constant,direction,diagonal,remainder,center,factors={},gramMatrix,
   coefficients,conditions,angularDirections,i},
  WithCleanup[
  If[!ibpTwoBodyShape[data],Return[None]];
  loop=First[data["LoopMomenta"]];external=data["ExternalMomenta"];
  cut=Flatten@Position[data["Cut"],1];energy=data["CutEnergyMomenta"];
  powers=ibpIntegralEffectivePowers[integral,data];
  If[AnyTrue[powers[[cut]],#=!=1&],Return[None]];
  coefficient=Coefficient[energy[[First[cut]]],loop];
  offset=Expand[energy[[First[cut]]]/.loop->0];
  k=Unique["EFTrix`Private`twoBodyMomentum$",{Temporary}];
  replacement=loop->Expand[(k-offset)/coefficient];
  propagators=Expand[Expand[data["Propagators"]/.replacement]/.data["ScalarProducts"]];
  energy=Expand[energy/.replacement];total=Expand[Total[energy[[cut]]]];
  scalar[value_] := Together[Expand[value]/.data["ScalarProducts"]];
  dot[a_,b_] := scalar[a b];s=dot[total,total];
  If[s===0 || !FreeQ[s,Alternatives@@Prepend[external,k]],Return[None]];
  cutScales=Table[constant=Together[Coefficient[propagators[[i]],k,2]];
    If[constant===0 || !FreeQ[constant,k] ||
        scalar[energy[[i]]^2-propagators[[i]]/constant]=!=0,Return[None,Module]];
    constant,{i,cut}];
  prefactor=Abs[coefficient]^-data["Dimension"] Times@@(cutScales^-1);
  active=Select[Complement[Range[Length[powers]],cut],powers[[#]]=!=0&];
  Do[
    constant=Expand[propagators[[i]]/.k->0];
    direction=Expand[Coefficient[propagators[[i]],k]];
    diagonal=Coefficient[propagators[[i]],k,2];
    remainder=Expand[propagators[[i]]-constant-k direction-diagonal k^2];
    If[remainder=!=0,Return[None,Module]];
    center=Together[constant+dot[total,direction]/2];
    direction=Together[Expand[direction-dot[total,direction] total/s]];
    AppendTo[factors,<|"Center"->center,"Direction"->direction,
      "Power"->powers[[i]],"Prescription"->Replace[data["Prescription"][[i]],0->1],
      "BoundaryPrescription"->data["Prescription"][[i]]|>],
    {i,active}];
  angularDirections=DeleteCases[DeleteDuplicates@Lookup[factors,"Direction",{}],0];
  gramMatrix=Table[Together[dot[total,a] dot[total,b]/s-dot[a,b]],
    {a,angularDirections},{b,angularDirections}];
  coefficients=DeleteDuplicates@Join[{s},Flatten[gramMatrix],{coefficient},cutScales,
    Lookup[factors,"Center",{}],
    Flatten[(Last/@CoefficientRules[#,Prepend[external,k]])&/@propagators[[Union[active,cut]]]]];
  conditions=s>0 && coefficient!=0 && Element[coefficients,Reals] && And@@(#>0&/@cutScales) &&
    And@@(#>=0&/@(Together[Det[gramMatrix[[#,#]]]]&/@Rest[Subsets[Range[Length[angularDirections]]]]));
  <|"Factors"->factors,"TotalMomentum"->total,"Invariant"->s,
    "Dimension"->data["Dimension"],"ScalarProducts"->data["ScalarProducts"],
    "Conditions"->conditions,"Prefactor"->prefactor 2^(2-data["Dimension"]) *
      Pi^((data["Dimension"]-1)/2) s^(data["Dimension"]/2-2)/Gamma[(data["Dimension"]-1)/2],
    "Support"->IRProduct[{IRPositiveEnergyTheta[total],IRTheta[IRScalar[s]]}]|>,
  Clear[scalar,dot]]
];

ibpTwoBodyInput[chart_Association,requirements_Association,backend_] := Module[
  {total=chart["TotalMomentum"],s=chart["Invariant"],scalar,dot,gram,mb,form},
  WithCleanup[
  scalar[value_] := Together[Expand[value]/.chart["ScalarProducts"]];
  dot[a_,b_] := scalar[a b];
  gram[a_,b_] := Together[(dot[total,a] dot[total,b]-s dot[a,b])/4];
  mb=eulerMellinBarnesDirichletSphere[{},chart["Factors"],{},chart["Dimension"]-1,
    Function[{a,b},gram[a,b]],chart["Conditions"]];
  If[mb===None,Return[None]];
  mb=Append[mb,"Prefactor"->chart["Prefactor"] mb["Prefactor"]];
  form=mellinBarnesAnalyticForm[mb,And@@requirements["KinematicConditions"]];
  <|"Input"-><|"Operation"->"MellinBarnes","Form"->form,"SectorConditions"->{},
      "Conditions"->And@@requirements["KinematicConditions"]|>,
    "Prefactor"->1,"Support"->chart["Support"],"Backend"->backend,
    "KinematicConditions"->requirements["KinematicConditions"],"ConvergenceDomain"->True,
    "AnalyticContinuation"-><|"Definition"->"MasslessTwoBodySphereHypergeometricGerm",
      "GermDomain"->mb["GermDomain"],"GermParameters"->mb["GermParameters"],
      "Boundary"->"OriginalUncutPowerPrescriptions"|>|>,
  Clear[scalar,dot,gram]]
];
