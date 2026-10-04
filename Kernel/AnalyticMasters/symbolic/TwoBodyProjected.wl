(* Two future massless cuts with three independent projections of their sum
   K and one null projection of a constituent p. In a null/transverse frame
     n.K=A, nb.K=B, w.K=b, n.p=a, n.nb=M, w^2=-W,
   let u=a/A and T=2 A B/M-b^2/W. The unfixed transverse radius and K^2
   are T x1 and T x2, x1+x2=1. The K measure is
     pi^((D-3)/2) T^((D-3)/2)/(Gamma[(D-3)/2] |M| sqrt(W)),
   times x1^((D-5)/2) dx1. The null-constrained two-body measure is
     pi^(D/2-1)/(2 Gamma[D/2-1] |A|) (T x2 u(1-u))^(D/2-2).
   Its remaining normalized sphere has dimension D-2. Uncut quadratics
   are affine on that sphere and use the common Dirichlet-sphere moments.
   All coordinates, delta Jacobians and causal sides come from the input. *)
ClearAll[ibpTwoBodyProjectedChart,ibpTwoBodyProjectedInput];

ibpTwoBodyProjectedChart[problem_IBPReductionProblemIR,integral_IBPIntegralIR] := Module[
  {data=problem[[2]],loops,external,energy,cut,physical,measurement,powers,active,
   matrix,shift,k,rules,propagators,linear,totalRows,innerRows,inner,axes,n,nb,w,
   scalar,dot,vectorScale,nu,A,B,b,a,u,M,W,T,t,xi,mean,rows,products,
   cutScales,constant,directions,diagonal,remainder,center,coefficients,
   weights,prefactor,factors={},power,term,conditions,i,j,loop},
  WithCleanup[
  loops=data["LoopMomenta"];energy=Lookup[data,"CutEnergyMomenta",{}];
  cut=Flatten@Position[data["Cut"],1];
  If[Length[loops]=!=2 || Length[cut]=!=6 || Length[energy]=!=Length[data["Cut"]],Return[None]];
  physical=Select[cut,energy[[#]]=!=0&];measurement=Complement[cut,physical];
  If[Length[physical]=!=2,Return[None]];
  powers=ibpIntegralEffectivePowers[integral,data];
  If[AnyTrue[powers[[cut]],#=!=1&],Return[None]];
  active=Select[Complement[Range[Length[powers]],cut],powers[[#]]=!=0&];
  external=Select[data["ExternalMomenta"],!FreeQ[
    {data["Propagators"][[Union[active,cut]]],energy[[physical]]},#]&];
  matrix=Coefficient[#,loops]&/@{Total[energy[[physical]]],energy[[First[physical]]]};
  If[Together[Det[matrix]]===0,Return[None]];
  shift=Expand[{Total[energy[[physical]]],energy[[First[physical]]]}-matrix.loops];
  If[!FreeQ[shift,Alternatives@@loops],Return[None]];
  k=Table[Unique["EFTrix`Private`projectedPairMomentum$",{Temporary}],2];
  rules=Thread[loops->Expand[Inverse[matrix].(k-shift)]];
  propagators=Expand[Expand[data["Propagators"]/.rules]/.data["ScalarProducts"]];
  energy=Expand[energy/.rules];
  scalar[value_] := Together[Expand[value]/.data["ScalarProducts"]];
  dot[v_,q_] := scalar[v q];
  vectorScale[value_,reference_] := Module[{pivot,scale},
    pivot=SelectFirst[external,Coefficient[reference,#]=!=0&,None];
    If[pivot===None,Return[None]];
    scale=Together[Coefficient[value,pivot]/Coefficient[reference,pivot]];
    If[Together[Expand[value-scale reference]]===0,scale,None]];
  cutScales=Table[loop=SelectFirst[k,Coefficient[energy[[i]],#]=!=0&,None];
    If[loop===None,Return[None,Module]];
    constant=Together[Coefficient[propagators[[i]],loop,2]/Coefficient[energy[[i]],loop]^2];
    If[constant===0 || scalar[energy[[i]]^2-propagators[[i]]/constant]=!=0,Return[None,Module]];
    constant,{i,physical}];
  linear=Table[constant=Expand[propagators[[i]]/.Thread[k->0]];
    directions=Expand[Coefficient[propagators[[i]],#]/.Thread[k->0]]&/@k;
    If[Expand[propagators[[i]]-constant-k.directions]=!=0,Return[None,Module]];
    {constant,directions},{i,measurement}];
  totalRows=Select[linear,Last[#][[2]]===0&];innerRows=Complement[linear,totalRows];
  If[Length[totalRows]=!=3 || Length[innerRows]=!=1,Return[None]];
  inner=First[innerRows];axes=-totalRows[[All,2,1]];
  i=SelectFirst[Range[3],axes[[#]]=!=0 && dot[axes[[#]],axes[[#]]]===0 &&
    vectorScale[inner[[2,2]],axes[[#]]]=!=None&,None];
  If[i===None,Return[None]];n=axes[[i]];A=totalRows[[i,1]];
  j=SelectFirst[DeleteCases[Range[3],i],dot[axes[[#]],axes[[#]]]===0 &&
    dot[n,axes[[#]]]=!=0&,None];
  If[j===None,Return[None]];nb=axes[[j]];B=totalRows[[j,1]];
  w=axes[[First@Complement[Range[3],{i,j}]]];b=totalRows[[First@Complement[Range[3],{i,j}],1]];
  M=dot[n,nb];W=-dot[w,w];
  If[dot[n,w]=!=0 || dot[nb,w]=!=0 || W===0 || A===0,Return[None]];
  rows=Table[Coefficient[{n,nb,w}[[j]],external[[i]]],{j,3},{i,Length[external]}];
  If[MatrixRank[rows]<Length[external],Return[None]];
  products=Table[external[[i]] k[[1]]->Together[
    LinearSolve[Transpose[rows],UnitVector[Length[external],i]].{A,B,b}],{i,Length[external]}];
  scalar[value_] := Together[Expand[value]/.data["ScalarProducts"]/.products];
  nu=-vectorScale[inner[[2,2]],n];If[nu===0,Return[None]];
  a=scalar[inner[[1]]+k[[1]]inner[[2,1]]]/nu;
  If[!FreeQ[a,Alternatives@@k],Return[None]];
  u=Together[a/A];T=Together[2 A B/M-b^2/W];
  xi=Table[Unique["EFTrix`Private`projectedPairRadial$",{Temporary}],2];
  t=T xi[[2]];mean=u k[[1]]+t(1-2u)n/(2A);
  scalar[value_] := Together[Expand[value]/.data["ScalarProducts"] /.
    Join[{k[[1]]^2->t},products]];
  weights={(data["Dimension"]-3)/2,data["Dimension"]/2-1};
  prefactor=Abs[Det[matrix]]^-data["Dimension"] Times@@(cutScales^-1) *
    Pi^((data["Dimension"]-3)/2) T^((data["Dimension"]-3)/2)/
      (Gamma[(data["Dimension"]-3)/2] Abs[M] Sqrt[W]) *
    Pi^(data["Dimension"]/2-1) (T u(1-u))^(data["Dimension"]/2-2)/
      (2 Gamma[data["Dimension"]/2-1] Abs[nu A]);
  Do[
    power=powers[[i]];constant=Expand[propagators[[i]]/.k[[2]]->0];
    directions=Expand[Coefficient[propagators[[i]],k[[2]],1]];
    diagonal=Coefficient[propagators[[i]],k[[2]],2];
    remainder=Expand[propagators[[i]]-constant-k[[2]]directions-diagonal k[[2]]^2];
    If[remainder=!=0,Return[None,Module]];
    center=scalar[constant+mean directions];
    If[!PolynomialQ[center,xi],Return[None,Module]];
    rules=CoefficientRules[center,xi];
    If[directions===0 && Length[rules]===1 && Last[First[rules]]=!=0,
      term=First[rules];weights-=power First[term];
      prefactor*=eulerMellinBarnesPowerConstant[Last[term],power,Replace[data["Prescription"][[i]],0->1]],
      AppendTo[factors,<|"Center"->center,"Direction"->directions,"Power"->power,
        "Prescription"->Replace[data["Prescription"][[i]],0->1],
        "BoundaryPrescription"->data["Prescription"][[i]]|>]],{i,active}];
  coefficients=DeleteDuplicates@Join[{A,B,b,a,M,W},Flatten[matrix],cutScales,
    Flatten[(Last/@CoefficientRules[#,Join[k,external]])&/@propagators[[Union[active,cut]]]]];
  conditions=Element[coefficients,Reals]&&Det[matrix]!=0&&M!=0&&W>0&&A!=0&&nu!=0&&
    And@@Thread[cutScales>0];
  <|"Parameters"->xi,"Weights"->weights,"Factors"->factors,"TotalMomentum"->k[[1]],
    "Invariant"->t,"NullDirection"->n,"TotalProjection"->A,"Fraction"->u,
    "ScalarRules"->Join[data["ScalarProducts"],{k[[1]]^2->t},products],
    "Dimension"->data["Dimension"],"Conditions"->conditions,"Prefactor"->prefactor,
    "Support"->IRProduct[IRTheta[IRScalar[#]]&/@{T,u,1-u}]|>,
  Clear[scalar,dot,vectorScale]]
];

ibpTwoBodyProjectedInput[chart_Association,requirements_Association,backend_] := Module[
  {scalar,gram,K=chart["TotalMomentum"],t=chart["Invariant"],n=chart["NullDirection"],
   A=chart["TotalProjection"],u=chart["Fraction"],mb,form,inputs,supports},
  WithCleanup[
  scalar[value_] := Together[Expand[value]/.chart["ScalarRules"]];
  gram[v_,w_] := Together[t u(1-u) ((scalar[K v]scalar[n w]+scalar[n v]scalar[K w])/A-
    t scalar[n v]scalar[n w]/A^2-scalar[v w])];
  mb=eulerMellinBarnesDirichletSphere[chart["Weights"],chart["Factors"],chart["Parameters"],
    chart["Dimension"]-2,Function[{v,w},gram[v,w]],chart["Conditions"]];
  If[mb===None || FailureQ[mb],Return[mb]];
  mb=Append[mb,"Prefactor"->chart["Prefactor"] mb["Prefactor"]];
  form=mellinBarnesAnalyticForm[mb,And@@requirements["KinematicConditions"]];
  If[form===None || FailureQ[form],Return[form]];
  inputs=Table[<|"Operation"->"MellinBarnes","Form"->form,"SectorConditions"->{sign A>0},
    "Conditions"->And@@requirements["KinematicConditions"]|>,{sign,{1,-1}}];
  supports=Table[IRProduct[{chart["Support"],IRPositiveEnergyTheta[sign n]}],{sign,{1,-1}}];
  <|"Input"-><|"Operation"->"Batch","CommonInput"-><||>,"Inputs"->inputs|>,
    "Prefactor"->1,"Support"->supports,"Backend"->backend,
    "KinematicConditions"->requirements["KinematicConditions"],"ConvergenceDomain"->True,
    "AnalyticContinuation"-><|"Definition"->"ProjectedTwoBodyRadialDirichletAndNullConstrainedSphereGerm",
      "GermDomain"->mb["GermDomain"],"GermParameters"->mb["GermParameters"],
      "Boundary"->"OriginalUncutPowerPrescriptions"|>|>,Clear[scalar,gram]]
];
