(* Two independent massless future cuts with delta(zeta-w.(p+r)).
   The active linear powers have the homogeneous form
     ((lambda n-w).p)^(-s) (n.p)^(-h)
       (-n.(p+r))^(-e) (-nbar.(p+r))^(-b),
   where n,nbar are null, M=n.nbar>0 and w is transverse, w^2=-W<0.
   Coordinates A=n.(p+r), u=n.p/A, pT=u k+sqrt[u(1-u)] L remove
   both shell deltas. The two transverse Gaussians and the A Mellin
   integral leave a beta integral times a Cauchy-power convolution.

   Write m=D-3, kappa=b-h-e, rho=s-kappa, B=b-m,
     alpha=(D-2)/2-b+e-rho/2, beta=(D-2)/2-rho/2,
     C=alpha+beta=D-2-s-h.
   Its Barnes numerator is
     Gamma[w] Gamma[w+1/2] Gamma[beta+w] Gamma[alpha-w]
       Gamma[B+(rho-1)/2-w] Gamma[rho/2-w].
   The original tilted power fixes exp[-i Pi theta w], theta=eta Sign[zeta].
   Thus this is one Meijer G, with no residue search. A nonempty germ has
   m>0, B>1/2, kappa>0, 0<rho<1, alpha,beta>0; line powers and dimension
   continue meromorphically together. In particular e=0 is a specialization
   of that same functional, not a fixed-transverse improper integral.

   At e=0 the convolution further reduces to three beta intervals. This
   exact identity avoids splitting G/Gamma[C] at its parameter poles.
   All sign sectors retain the original principal or causal power side. *)
ClearAll[eulerMellinBarnesHomogeneousOrbit,ibpIndependentCutShape,
  ibpIndependentCutChart,ibpIndependentCutInput];

(* Definition of a pure power orbit: the two endpoints continue separately
   as T^z/z and -T^z/z. Add at GENERAL z before specializing z=0, or any
   other physical exponent. This is the same rule for every such orbit. *)
eulerMellinBarnesHomogeneousOrbit[exponent_] := Module[
  {z=Unique["EFTrix`Private`orbitExponent$",{Temporary}],
   t=Unique["EFTrix`Private`orbitSplit$",{Temporary}],value},
  value=Together[t^z/z-t^z/z];value/.z->exponent
];

ibpIndependentCutShape[data_Association] := Module[{cut,energy,physical,loops=data["LoopMomenta"],i,j},
  cut=Flatten@Position[data["Cut"],1];energy=Lookup[data,"CutEnergyMomenta",{}];
  If[Length[loops]=!=2 || Length[cut]=!=3 || Length[energy]=!=Length[data["Cut"]],Return[False]];
  physical=Select[cut,energy[[#]]=!=0&];
  Length[physical]===2 && MatrixRank[Table[Coefficient[energy[[i]],loops[[j]]],
    {i,physical},{j,Length[loops]}]]===2
];

ibpIndependentCutChart[problem_IBPReductionProblemIR,integral_IBPIntegralIR] := Module[
  {data=problem[[2]],loops,external,energy,cut,physical,measurement,powers,matrix,
   k,replacements,propagators,linear,scalar,dot,vectorScale,constant,directions,
   active,factors,tilted,detector,conjugate,n,nbar,w,zeta,W,M,originalM,lambda,
   cutScales,loop,scale,pivot,kind,groups,prefactor,coefficients,i,j,part,axes,orbitPower},
  WithCleanup[
  If[!ibpIndependentCutShape[data],Return[None]];
  loops=data["LoopMomenta"];external=data["ExternalMomenta"];energy=data["CutEnergyMomenta"];
  cut=Flatten@Position[data["Cut"],1];physical=Select[cut,energy[[#]]=!=0&];
  measurement=First[Complement[cut,physical]];powers=ibpIntegralEffectivePowers[integral,data];
  If[AnyTrue[powers[[cut]],#=!=1&],Return[None]];
  matrix=Table[Coefficient[energy[[i]],loops[[j]]],{i,physical},{j,Length[loops]}];
  k=Table[Unique["EFTrix`Private`independentCutMomentum$",{Temporary}],2];
  replacements=Thread[loops->Expand[Inverse[matrix].(k-Expand[energy[[physical]]/.Thread[loops->0]])]];
  propagators=Expand[Expand[data["Propagators"]/.replacements]/.data["ScalarProducts"]];
  scalar[value_] := Together[Expand[value]/.data["ScalarProducts"]];
  dot[v_,q_] := scalar[v q];
  linear[value_] := Module[{c=Expand[value/.Thread[k->0]],v},
    v=Expand[Coefficient[value,#]/.Thread[k->0]]&/@k;
    If[Expand[value-c-k.v]=!=0,None,{c,v}]];
  vectorScale[value_,reference_] := Module[{index,coefficient},
    index=SelectFirst[external,Coefficient[reference,#]=!=0&,None];
    If[index===None,Return[None]];
    coefficient=Together[Coefficient[value,index]/Coefficient[reference,index]];
    If[Together[Expand[value-coefficient reference]]===0,coefficient,None]];
  active=Select[Complement[Range[Length[powers]],cut],powers[[#]]=!=0&];
  factors=Table[part=linear[propagators[[i]]];
    If[part===None || First[part]=!=0,Return[None,Module]];
    <|"Index"->i,"Directions"->Last[part],"Power"->powers[[i]],
      "Prescription"->Replace[data["Prescription"][[i]],0->1]|>,{i,active}];
  cutScales=Table[loop=SelectFirst[k,Coefficient[Expand[energy[[i]]/.replacements],#]=!=0&,None];
    constant=Together[Coefficient[propagators[[i]],loop,2]/
      Coefficient[Expand[energy[[i]]/.replacements],loop]^2];
    If[constant===0 || scalar[(Expand[energy[[i]]/.replacements])^2-
        propagators[[i]]/constant]=!=0,Return[None,Module]];
    constant,{i,physical}];
  part=linear[propagators[[measurement]]];If[part===None,Return[None]];
  zeta=First[part];directions=Last[part];
  If[directions[[1]]===0 || Expand[directions[[1]]-directions[[2]]]=!=0,Return[None]];
  w=-directions[[1]];W=-dot[w,w];If[W===0,Return[None]];
  coefficients=DeleteDuplicates@Join[Flatten[matrix],cutScales,{W,zeta},
    Flatten[(Last/@CoefficientRules[#,Join[k,external]])&/@propagators[[Union[active,cut]]]]];
  tilted=SelectFirst[factors,Count[#["Directions"],0]===1 &&
    dot[Total[#["Directions"]],Total[#["Directions"]]]=!=0&,None];
  If[tilted===None,
    axes=Select[Flatten[Lookup[factors,"Directions"]],#=!=0&&dot[#,#]===0&];
    If[axes==={},Return[None]];n=First[axes];
    nbar=SelectFirst[axes,dot[n,#]=!=0&,None];
    If[nbar===None || dot[n,w]=!=0 || dot[nbar,w]=!=0,Return[None]];
    orbitPower=0;
    Do[
      directions=part["Directions"];
      If[AllTrue[directions,vectorScale[#,n]=!=None&],orbitPower-=part["Power"],
        If[AllTrue[directions,vectorScale[#,nbar]=!=None&],orbitPower+=part["Power"],
          Return[None,Module]]],{part,factors}];
    Return[<|"Geometry"->"HomogeneousBoost","OrbitPower"->orbitPower,
      "Conditions"->Element[Join[coefficients,{dot[n,nbar]}],Reals]&&
        dot[n,nbar]!=0&&W>0&&And@@(#>0&/@cutScales)|>,Module]];
  If[tilted["Directions"][[1]]===0,
    k=Reverse[k];matrix=Reverse[matrix];
    factors=Map[Append[#,"Directions"->Reverse[#["Directions"]]]&,factors]];
  tilted=SelectFirst[factors,#["Index"]===tilted["Index"]&];
  If[zeta===0,Return[None]];
  detector=SelectFirst[factors,#["Directions"][[2]]===0 &&
    #["Directions"][[1]]=!=0 && dot[#["Directions"][[1]],#["Directions"][[1]]]===0&,None];
  If[detector===None,Return[None]];
  n=detector["Directions"][[1]];If[dot[n,w]=!=0,Return[None]];
  conjugate=SelectFirst[factors,#["Directions"][[1]]===#["Directions"][[2]] &&
    dot[#["Directions"][[1]],#["Directions"][[1]]]===0 &&
    dot[n,#["Directions"][[1]]]=!=0&,None];
  If[conjugate===None,Return[None]];
  nbar=-conjugate["Directions"][[1]];originalM=dot[n,nbar];
  nbar=Sign[originalM] nbar;M=Abs[originalM];
  If[dot[nbar,w]=!=0,Return[None]];
  scale=Together[dot[tilted["Directions"][[1]],w]/W];If[scale===0,Return[None]];
  lambda=vectorScale[Together[Expand[tilted["Directions"][[1]]/scale+w]],n];
  If[lambda===None || lambda===0,Return[None]];
  groups=AssociationThread[{"Tilted","Detector","Null","Conjugate"},ConstantArray[{},4]];
  prefactor=Abs[Det[matrix]]^-data["Dimension"];
  Do[
    directions=part["Directions"];kind=None;scale=None;
    If[directions[[2]]===0,
      scale=vectorScale[directions[[1]],lambda n-w];
      If[scale=!=None,kind="Tilted",
        scale=vectorScale[directions[[1]],n];If[scale=!=None,kind="Detector"]],
      If[directions[[1]]===directions[[2]],
        scale=vectorScale[directions[[1]],-n];
        If[scale=!=None,kind="Null",
          scale=vectorScale[directions[[1]],-nbar];If[scale=!=None,kind="Conjugate"]]]];
    If[kind===None || scale===0,Return[None,Module]];
    prefactor*=eulerMellinBarnesPowerConstant[scale,part["Power"],part["Prescription"]];
    groups[kind]=Append[groups[kind],{part["Power"],part["Prescription"] Sign[scale]}],{part,factors}];
  If[AnyTrue[Values[groups],Length[DeleteDuplicates[Last/@#]]>1&],Return[None]];
  groups=Map[If[#==={},<|"Power"->0,"Prescription"->1|>,
    <|"Power"->Total[First/@#],"Prescription"->Last[First[#]]|>]&,groups];
  prefactor*=Times@@(cutScales^-1);
  coefficients=DeleteDuplicates@Join[coefficients,{originalM,lambda}];
  <|"Geometry"->"TiltedEuler","Dimension"->data["Dimension"],"NullDirection"->n,"M"->M,"W"->W,
    "Lambda"->lambda,"Measurement"->zeta,"Groups"->groups,"Prefactor"->prefactor,
    "Conditions"->Element[coefficients,Reals]&&M>0&&W>0&&lambda!=0&&zeta!=0&&
      And@@(#>0&/@cutScales)|>,
  Clear[linear,scalar,dot,vectorScale]]
];

ibpIndependentCutInput[chart_Association,requirements_Association,backend_] := Module[
  {groups,m,s,h,e,b,kappa,rho,B,alpha,beta,totalWeight,
   eta,etaH,phase,prefactor,form,etaBeta,kBeta,betaSum,inputs={},supports={},f,sl,sz},
  If[chart["Geometry"]==="HomogeneousBoost",
    Return[<|"Input"-><|"Operation"->"MellinBarnes","Form"->
        <|"Factor"->eulerMellinBarnesHomogeneousOrbit[chart["OrbitPower"]],
          "Forms"->{},"Conditions"->chart["Conditions"]|>,
        "SectorConditions"->{},"Conditions"->And@@requirements["KinematicConditions"]|>,
      "Prefactor"->1,"Support"->None,"Backend"->backend,
      "KinematicConditions"->requirements["KinematicConditions"],"ConvergenceDomain"->True,
      "AnalyticContinuation"-><|"Definition"->"TwoEndpointMellinContinuationOfHomogeneousFutureCutBoostOrbit",
        "OrbitPower"->chart["OrbitPower"],
        "EndpointContinuation"->Function[{exponent,split},{split^exponent/exponent,-split^exponent/exponent}]|>|>,Module]];
  groups=chart["Groups"];m=chart["Dimension"]-3;
  {s,h,e,b}=Lookup[Lookup[groups,{"Tilted","Detector","Null","Conjugate"}],"Power"];
  kappa=b-h-e;rho=s-kappa;B=b-m;
  alpha=(chart["Dimension"]-2)/2-b+e-rho/2;beta=(chart["Dimension"]-2)/2-rho/2;
  totalWeight=chart["Dimension"]-2-s-h;eta=groups["Tilted"]["Prescription"];
  Do[
    etaH=eta sz;
    phase=Exp[-I Pi ((groups["Null"]["Prescription"] e+
        groups["Conjugate"]["Prescription"] b)(1+f)/2+
      groups["Detector"]["Prescription"] h(1-f)/2+
      eta*(s(1-sl)/2+sl rho(1-sl sz)/2))];
    prefactor=chart["Prefactor"] Pi^m (2/chart["M"])^b chart["W"]^(B-1)/4 *
      Abs[chart["Lambda"]]^-kappa Abs[chart["Measurement"]]^(1-2B-rho) phase;
    If[e===0,
      etaBeta=m-2b-rho+1;kBeta=-m-etaBeta;
      betaSum=Gamma[etaBeta] Gamma[kBeta]/Gamma[-m]+
        Exp[-I Pi etaH rho] (Gamma[etaBeta] Gamma[m+1]/Gamma[etaBeta+m+1]+
          Gamma[kBeta] Gamma[m+1]/Gamma[kBeta+m+1]);
      form=<|"Factor"->prefactor Gamma[-m/2] Gamma[b-m/2] Gamma[kappa] Gamma[rho]/
        (Gamma[b] Gamma[s]) betaSum,"Forms"->{},"Conditions"->chart["Conditions"]|>,
      (* G/Gamma[C] is one meromorphic expression. Do not specialize its
         reciprocal Gamma separately at a parameter pole. *)
      form=<|"Kind"->"MeijerG","Upper"->{{1-alpha,1-B-(rho-1)/2,1-rho/2},{}},
        "Lower"->{{0,1/2,beta},{}},"Argument"->-1,"BoundarySide"->etaH,
        "GammaNormalizations"->{totalWeight},
        "Factor"->prefactor 2^(rho-1) Exp[-I Pi etaH rho/2] Gamma[kappa]/
          (Gamma[b] Gamma[s]),"Conditions"->chart["Conditions"]|>];
    AppendTo[inputs,<|"Operation"->"MellinBarnes","Form"->form,
      "SectorConditions"->{sl f chart["Lambda"]>0,sz chart["Measurement"]>0},
      "Conditions"->And@@requirements["KinematicConditions"]|>];
    AppendTo[supports,IRPositiveEnergyTheta[f chart["NullDirection"]]],
    {f,{1,-1}},{sl,{1,-1}},{sz,{1,-1}}];
  <|"Input"-><|"Operation"->"Batch","CommonInput"-><||>,"Inputs"->inputs|>,
    "Prefactor"->1,"Support"->supports,"Backend"->backend,
    "KinematicConditions"->requirements["KinematicConditions"],"ConvergenceDomain"->True,
    "AnalyticContinuation"-><|"Definition"->"IndependentFutureCutEulerConvolutionAndOneFoldBarnesContinuation",
      "GermDomain"->Function[{dimension,tiltedPower,detectorPower,nullPower,conjugatePower},
        With[{transverse=dimension-3,k=conjugatePower-detectorPower-nullPower,
            r=tiltedPower-conjugatePower+detectorPower+nullPower},
          Re[transverse]>0&&Re[conjugatePower-transverse]>1/2&&Re[k]>0&&0<Re[r]<1&&
            Re[(dimension-2)/2-conjugatePower+nullPower-r/2]>0&&Re[(dimension-2-r)/2]>0]],
      "GermParameters"->{chart["Dimension"],s,h,e,b},
      "Boundary"->"OriginalUncutPowerPrescriptions"|>|>
];
