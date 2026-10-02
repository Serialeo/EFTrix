(* Three massless future cuts, two linear deltas on one cut momentum k,
   and optionally a third delta fixing n.l on an independent cut momentum.
   The linear directions satisfy n^2=n.w=0, w^2=-W<0. With
     s=P^2, B=P.n, C=P.w, a=n.k, b=w.k,
     rho^2=(a C/B-b)^2/W, T=s(1-a/B)-B rho^2/a,
   the transverse radius is r^2=(a T/B) x1 and R^2=(P-k)^2=T x2,
   x1+x2=1. Future support requires P future, s>0, a/B>0, T>0.

   The outer measured cut has density
     Omega_(D-4)/(4 |a| Sqrt[W]) (a T/B)^((D-3)/2) x1^((D-5)/2).
   The inner two-body cut has density
     Omega_(D-2)/2^(D-1) (T x2)^(D/2-2)
   times a normalized sphere in D-1 spatial dimensions. All uncut
   quadratics are affine factors on that sphere. Their angular Gram is
     ((R.v)(R.w)-R^2 v.w)/4,
   so no square roots of the simplex parameters enter the Gamma array.

   If the third delta is nu (n.l-c), set A=n.R and z=c/A. Its support is
   0<z<1, the mean is z R+t(1-2z)n/(2A), and the inner density becomes
     Pi^(D/2-1)/(2 Gamma[D/2-1] |nu A|) [t z(1-z)]^(D/2-2).
   The remaining sphere has D-2 spatial dimensions, with angular Gram
     t z(1-z) ((R.v n.w+n.v R.w)/A-t n.v n.w/A^2-v.w).
   The measured density and propagators therefore share ONE Dirichlet-
   sphere/Euler/MB/Srivastava-Daoust construction. *)
ClearAll[ibpThreeBodyMeasuredCoordinates,ibpThreeBodyMeasuredShape,
  ibpThreeBodyMeasuredChart,ibpThreeBodyMeasuredInput];

ibpThreeBodyMeasuredCoordinates[data_Association] := Module[
  {cut,energy,physical,measurement,loops=data["LoopMomenta"],external=data["ExternalMomenta"],
   raw,matrix,constant,directions,row,j,pairs,choice,outerDirections,n,w,total,
   pivot,remaining,independent,scalar,dot,i,remainingKind=None,transformed},
  WithCleanup[
  cut=Flatten@Position[data["Cut"],1];energy=Lookup[data,"CutEnergyMomenta",{}];
  If[Length[loops]=!=2 || !MemberQ[{5,6},Length[cut]] ||
      Length[energy]=!=Length[data["Cut"]],Return[None]];
  physical=Select[cut,energy[[#]]=!=0&];measurement=Complement[cut,physical];
  If[Length[physical]=!=3,Return[None]];
  matrix=Table[Coefficient[energy[[i]],loops[[j]]],{i,physical},{j,Length[loops]}];
  If[MatrixRank[matrix]=!=2,Return[None]];
  scalar[value_] := Together[Expand[value]/.data["ScalarProducts"]];
  dot[v_,q_] := scalar[v q];
  raw=Table[directions=Expand[Coefficient[data["Propagators"][[i]],#]/.Thread[loops->0]]&/@loops;
    constant=Expand[data["Propagators"][[i]]/.Thread[loops->0]];
    If[Expand[data["Propagators"][[i]]-constant-loops.directions]=!=0,Return[None,Module]];
    directions,{i,measurement}];
  pairs=Subsets[Range[Length[measurement]],{2}];
  choice=SelectFirst[Tuples[{Range[3],pairs}],Function[candidate,
    row=matrix[[First[candidate]]];j=SelectFirst[Range[2],row[[#]]=!=0&,None];
    j=!=None && AllTrue[raw[[Last[candidate]]],
      Together[Expand[#-row #[[j]]/row[[j]]]]==={0,0}&] &&
      (outerDirections=SortBy[raw[[Last[candidate],j]]/row[[j]],dot[#,#]=!=0&];
       First[outerDirections]=!=0 && dot[First[outerDirections],First[outerDirections]]===0 &&
       dot[First[outerDirections],Last[outerDirections]]===0 &&
       dot[Last[outerDirections],Last[outerDirections]]=!=0)],None];
  If[choice===None,Return[None]];
  {n,w}=outerDirections;total=Expand[Total[energy[[physical]]]];
  If[!FreeQ[total,Alternatives@@loops] ||
      MatrixRank[Table[Coefficient[{total,n,w}[[j]],external[[i]]],
        {j,3},{i,Length[external]}]]<Length[external],Return[None]];
  remaining=Complement[Range[Length[measurement]],Last[choice]];
  If[remaining=!={},
    directions=raw[[First[remaining]]];
    independent=SelectFirst[DeleteCases[Range[3],First[choice]],
      Det[matrix[[{First[choice],#}]]]=!=0&,None];
    transformed=Together/@Expand[directions.Inverse[matrix[[{First[choice],independent}]]]];
    If[transformed[[2]]===0,
      (* An additional scalar projection of the measured momentum fixes its
         radial invariant. A projection already in span(n,w) is dependent. *)
      If[MatrixRank[Table[Coefficient[{n,w,transformed[[1]]}[[j]],external[[i]]],
          {j,3},{i,Length[external]}]]<3,Return[None]];
      remainingKind="MeasuredRadial",
      pivot=SelectFirst[external,Coefficient[n,#]=!=0&,None];
      If[!AllTrue[directions,Together[Expand[#-Coefficient[#,pivot]/Coefficient[n,pivot] n]]===0&],
        Return[None]];
      remainingKind="InnerNull"]];
  <|"Physical"->physical,"Measurement"->measurement,"Matrix"->matrix,
    "Measured"->First[choice],"Pair"->Last[choice],"RemainingKind"->remainingKind|>,
  Clear[scalar,dot]]
];

ibpThreeBodyMeasuredShape[data_Association] := AssociationQ[ibpThreeBodyMeasuredCoordinates[data]];

ibpThreeBodyMeasuredChart[problem_IBPReductionProblemIR,integral_IBPIntegralIR] := Module[
  {data=problem[[2]],coordinates,cut,physical,measurement,loops,external,energy,powers,
   matrix,measured,chosen,pair,outerDirections,shift,k,replacements,propagators,total,scalar,dot,
   cutScales,loop,constant,directions,linear,n,a,w,b,s,B,wProjection,W,rhoSquared,threshold,
   xi,t,rest,weights,factors={},prefactor,active,diagonal,remainder,center,
   coefficients,conditions,centers={},power,row,rules,term,i,j,remaining,nu,pivot,c,A,z,
   mean,nullMeasurement=None,sphereDimension,innerDensity,support,
   radialConstraint,radialSlope,radialStar,radialRules={},chartParameters},
  WithCleanup[
  coordinates=ibpThreeBodyMeasuredCoordinates[data];If[coordinates===None,Return[None]];
  loops=data["LoopMomenta"];external=data["ExternalMomenta"];
  cut=Flatten@Position[data["Cut"],1];energy=data["CutEnergyMomenta"];
  physical=coordinates["Physical"];measurement=coordinates["Measurement"];
  powers=ibpIntegralEffectivePowers[integral,data];
  If[AnyTrue[powers[[cut]],#=!=1&],Return[None]];
  (* Choose the null/transverse pair acting on one physical cut momentum.
     This selects coordinates by linear and Gram structure, before building
     any analytic representation, also when another momentum is measured. *)
  matrix=coordinates["Matrix"];measured=coordinates["Measured"];pair=coordinates["Pair"];
  chosen=SelectFirst[DeleteCases[Range[3],measured],Det[matrix[[{measured,#}]]]=!=0&,None];
  If[chosen===None,Return[None]];
  chosen={measured,chosen};matrix=matrix[[chosen]];
  shift=Expand[energy[[physical[[chosen]]]]/.Thread[loops->0]];
  k=Table[Unique["EFTrix`Private`measuredThreeBodyMomentum$",{Temporary}],2];
  xi=Table[Unique["EFTrix`Private`measuredRadialCoordinate$",{Temporary}],2];
  replacements=Thread[loops->Expand[Inverse[matrix].(k-shift)]];
  propagators=Expand[Expand[data["Propagators"]/.replacements]/.data["ScalarProducts"]];
  energy=Expand[energy/.replacements];total=Expand[Total[energy[[physical]]]];
  If[!FreeQ[total,Alternatives@@k],Return[None]];
  scalar[value_] := Together[Expand[value]/.data["ScalarProducts"]];
  dot[v_,z_] := scalar[v z];s=dot[total,total];
  If[s===0 || !FreeQ[s,Alternatives@@Join[k,external]],Return[None]];
  cutScales=Table[loop=SelectFirst[k,Coefficient[energy[[i]],#]=!=0&,None];
    If[loop===None,Return[None,Module]];
    constant=Together[Coefficient[propagators[[i]],loop,2]/Coefficient[energy[[i]],loop]^2];
    If[constant===0 || !FreeQ[constant,Alternatives@@k] ||
        scalar[energy[[i]]^2-propagators[[i]]/constant]=!=0,Return[None,Module]];
    constant,{i,physical}];
  linear=Table[constant=Expand[propagators[[i]]/.Thread[k->0]];
    directions=Expand[Coefficient[propagators[[i]],#]/.Thread[k->0]]&/@k;
    If[Expand[propagators[[i]]-constant-k.directions]=!=0,
      Return[None,Module]];
    {constant,directions},{i,measurement}];
  outerDirections=linear[[pair]];
  If[AnyTrue[outerDirections,Last[#][[2]]=!=0&],Return[None]];
  outerDirections=SortBy[({First[#],-Last[#][[1]]}&/@outerDirections),dot[Last[#],Last[#]]=!=0&];
  {a,n}=First[outerDirections];{b,w}=Last[outerDirections];
  If[n===0 || dot[n,n]=!=0 || dot[n,w]=!=0 || dot[w,w]===0,Return[None]];
  row=Table[Coefficient[{total,n,w}[[j]],external[[i]]],{j,3},{i,Length[external]}];
  If[MatrixRank[row] < Length[external],Return[None]];
  B=dot[total,n];wProjection=dot[total,w];W=-dot[w,w];If[B===0 || a===0,Return[None]];
  rhoSquared=Together[(a wProjection/B-b)^2/W];
  threshold=Together[s*(1-a/B)-B rhoSquared/a];
  t=threshold xi[[2]];rest=total-k[[1]];
  (* Products with every original external are fixed by its coordinates in
     span(P,n,w); they do not depend on the remaining outer orientation. *)
  replacements=Table[external[[i]] k[[1]]->Together[
    LinearSolve[Transpose[row],UnitVector[Length[external],i]].{(s-t)/2,a,b}],{i,Length[external]}];
  scalar[value_] := Together[Expand[value]/.data["ScalarProducts"] /.
    Join[{k[[1]]^2->0},replacements]];
  weights={(data["Dimension"]-3)/2,data["Dimension"]/2-1};
  prefactor=Abs[Det[matrix]]^-data["Dimension"] Times@@(cutScales^-1);
  mean=rest/2;sphereDimension=data["Dimension"]-1;
  innerDensity=2 Pi^((data["Dimension"]-1)/2)/Gamma[(data["Dimension"]-1)/2]/
    2^(data["Dimension"]-1) threshold^(data["Dimension"]/2-2);
  support={IRPositiveEnergyTheta[total],IRTheta[IRScalar[s]],
    IRTheta[IRScalar[a/B]],IRTheta[IRScalar[threshold]]};
  remaining=Complement[Range[Length[measurement]],pair];
  If[remaining=!={},
    {constant,directions}=linear[[First[remaining]]];
    If[coordinates["RemainingKind"]==="MeasuredRadial",
      radialConstraint=scalar[constant+k[[1]] directions[[1]]];
      If[directions[[2]]=!=0 || !PolynomialQ[radialConstraint,xi[[2]]] ||
          Exponent[radialConstraint,xi[[2]]]=!=1,Return[None]];
      radialSlope=Together[Coefficient[radialConstraint,xi[[2]]]];
      radialStar=Together[-(radialConstraint/.xi[[2]]->0)/radialSlope];
      If[!FreeQ[radialStar,Alternatives@@Join[k,xi]],Return[None]];
      radialRules=Thread[xi->{1-radialStar,radialStar}];
      prefactor*=radialStar^(weights[[2]]-1)*(1-radialStar)^(weights[[1]]-1)/Abs[radialSlope];
      weights={};t=t/.radialRules;
      replacements=replacements/.radialRules;
      support=Join[support,{IRTheta[IRScalar[radialStar]],IRTheta[IRScalar[1-radialStar]]}],
    pivot=SelectFirst[external,Coefficient[n,#]=!=0&,None];
    nu=Together[Coefficient[directions[[2]],pivot]/Coefficient[n,pivot]];
    If[nu===0 || Together[Expand[directions[[2]]-nu n]]=!=0,Return[None]];
    c=-scalar[constant+k[[1]] directions[[1]]]/nu;
    A=dot[rest,n];If[A===0,Return[None]];z=Together[c/A];
    If[!FreeQ[z,Alternatives@@Join[k,xi]],Return[None]];
    nullMeasurement=<|"Direction"->n,"RestProjection"->A,"Fraction"->z|>;
    mean=z rest+t(1-2z)n/(2A);sphereDimension=data["Dimension"]-2;
    innerDensity=Pi^(data["Dimension"]/2-1)/(2 Gamma[data["Dimension"]/2-1] Abs[nu A]) *
      threshold^(data["Dimension"]/2-2) (z*(1-z))^(data["Dimension"]/2-2);
    support=Join[support,{IRTheta[IRScalar[z]],IRTheta[IRScalar[1-z]]}]]];
  chartParameters=If[radialRules==={},xi,{}];
  active=Select[Complement[Range[Length[powers]],cut],powers[[#]]=!=0&];
  Do[
    power=powers[[i]];
    constant=Expand[propagators[[i]]/.k[[2]]->0];
    directions=Expand[Coefficient[propagators[[i]],k[[2]]]];
    diagonal=Coefficient[propagators[[i]],k[[2]],2];
    directions=Expand[directions/.k[[2]]->0];
    remainder=Expand[propagators[[i]]-constant-k[[2]] directions-diagonal k[[2]]^2];
    If[remainder=!=0,Return[None,Module]];
    center=scalar[constant+mean directions]/.radialRules;
    If[!PolynomialQ[center,chartParameters],Return[None,Module]];
    AppendTo[centers,center];
    rules=CoefficientRules[center,chartParameters];
    If[directions===0 && Length[rules]===1 && Last[First[rules]]=!=0,
      term=First[rules];weights-=power First[term];
      prefactor*=eulerMellinBarnesPowerConstant[Last[term],power,Replace[data["Prescription"][[i]],0->1]],
      AppendTo[factors,<|"Center"->center,"Direction"->directions,"Power"->power,
        "Prescription"->Replace[data["Prescription"][[i]],0->1],
        "BoundaryPrescription"->data["Prescription"][[i]]|>]],{i,active}];
  coefficients=DeleteDuplicates@Join[{s,W,B,a,b,wProjection},Flatten[matrix],cutScales,
    Flatten[(Last/@CoefficientRules[#,chartParameters])&/@centers],
    Flatten[(Last/@CoefficientRules[#,Join[k,external]])&/@propagators[[Union[active,cut]]]]];
  conditions=Element[coefficients,Reals]&&Det[matrix]!=0&&s>0&&W>0&&B!=0&&a!=0&&And@@(#>0&/@cutScales);
  If[radialRules=!={},conditions=conditions&&Element[radialSlope,Reals]&&radialSlope!=0];
  prefactor*=2 Pi^((data["Dimension"]-3)/2)/Gamma[(data["Dimension"]-3)/2]/(4 Abs[a] Sqrt[W]) *
    (a threshold/B)^((data["Dimension"]-3)/2) *
    innerDensity;
  <|"Parameters"->chartParameters,"Weights"->weights,"Factors"->factors,"RestMomentum"->rest,
    "RestInvariant"->t,"ScalarRules"->Join[data["ScalarProducts"],{k[[1]]^2->0},replacements],
    "Dimension"->data["Dimension"],"SphereDimension"->sphereDimension,
    "NullMeasurement"->nullMeasurement,"Conditions"->conditions,"Prefactor"->prefactor,
    "Support"->IRProduct[support]|>,
  Clear[scalar,dot]]
];

ibpThreeBodyMeasuredInput[chart_Association,requirements_Association,backend_] := Module[
  {scalar,gram,rest=chart["RestMomentum"],t=chart["RestInvariant"],mb,form,
   projection=chart["NullMeasurement"],n,A,z},
  WithCleanup[
  scalar[value_] := Together[Expand[value]/.chart["ScalarRules"]];
  If[projection===None,
    gram[v_,w_] := Together[(scalar[rest v] scalar[rest w]-t scalar[v w])/4],
    n=projection["Direction"];A=projection["RestProjection"];z=projection["Fraction"];
    gram[v_,w_] := Together[t z(1-z) ((scalar[rest v] scalar[n w]+
      scalar[n v] scalar[rest w])/A-t scalar[n v] scalar[n w]/A^2-scalar[v w])]];
  mb=eulerMellinBarnesDirichletSphere[chart["Weights"],chart["Factors"],chart["Parameters"],
    chart["SphereDimension"],Function[{v,w},gram[v,w]],chart["Conditions"]];
  If[mb===None,Return[None]];
  mb=Append[mb,"Prefactor"->chart["Prefactor"] mb["Prefactor"]];
  form=mellinBarnesAnalyticForm[mb,And@@requirements["KinematicConditions"]];
  <|"Input"-><|"Operation"->"MellinBarnes","Form"->form,"SectorConditions"->{},
      "Conditions"->And@@requirements["KinematicConditions"]|>,
    "Prefactor"->1,"Support"->chart["Support"],"Backend"->backend,
    "KinematicConditions"->requirements["KinematicConditions"],"ConvergenceDomain"->True,
    "AnalyticContinuation"-><|"Definition"->"MeasuredThreeBodyRadialDirichletAndTwoBodySphereHypergeometricGerm",
      "GermDomain"->mb["GermDomain"],"GermParameters"->mb["GermParameters"],
      "Boundary"->"OriginalUncutPowerPrescriptions"|>|>,
  Clear[scalar,gram]]
];
