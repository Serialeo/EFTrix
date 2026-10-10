(* Real scalar-product coordinates of a simple-cut integral. The external
   span has one timelike direction; its orthogonal complement is Euclidean.
   Integrating the transverse orientations gives the Gram-cone measure
     |det G|^(-L/2) pi^(L m/2)/Gamma_L(m/2) det(H)^((m-L-1)/2),
   H_ij=v_i.G^-1.v_j-q_i.q_j, m=D-E.
   The off-diagonal coordinate is q_i.q_j, not twice that product.

   Independent scalar deltas either fix every coordinate or leave an
   ellipsoidal fibre. Its normalized moments are sphere moments in dimension
   k+2 lambda+2. Dimension is continued together with the Gram power and its
   Gamma normalization; neither factor is specialized separately. *)
ClearAll[ibpGramScalarPolynomial,ibpGramCutChart,ibpGramCutCoordinateChart,ibpGramCutInput];

(* Scalar cuts may fix a physical momentum which is a sum of the supplied
   loop coordinates. Use it as a loop coordinate before classifying its
   Gram fibre. Each real affine basis change carries its D-dimensional
   Jacobian; it changes no propagator, mass shell, or prescription. *)
ibpGramCutChart[problem_?(RecordQ["IBPProblem"]),integral:Inactive[Integrate][_?(RecordQ["FamilyIntegral"])],
    assumptions_:True] := Module[
  {chart,data=problem[[2]],loops,energies,candidates,matrix,shift,rules,changed,mb},
  chart=ibpGramCutCoordinateChart[problem,integral,assumptions];
  If[AssociationQ[chart] || FailureQ[chart],Return[chart]];
  loops=data["LoopMomenta"];
  If[loops==={},Return[None]];
  energies=DeleteCases[Lookup[data,"CutEnergyMomenta",{}],0];
  candidates=Subsets[DeleteDuplicates[Join[Expand/@energies,loops]],{Length[loops]}];
  Do[
    matrix=Coefficient[#,loops]&/@candidate;
    If[TrueQ[Together[Det[matrix]]===0] ||
        !TrueQ[Refine[Element[Flatten[matrix],Reals]&&Det[matrix]!=0,assumptions]],Continue[]];
    shift=Expand[candidate-matrix.loops];
    If[!FreeQ[shift,Alternatives@@loops],Continue[]];
    rules=Thread[loops->(Together/@LinearSolve[matrix,loops-shift])];
    If[AllTrue[rules,First[#]===Last[#]&],Continue[]];
    changed=<|"ProblemID"->problem[[1]],"Specification"->Join[data,<|
      "Propagators"->(Expand/@(data["Propagators"]/.rules)),
      "CutEnergyMomenta"->(Expand/@(data["CutEnergyMomenta"]/.rules))|>]|>;
    chart=ibpGramCutCoordinateChart[changed,integral,assumptions];
    If[FailureQ[chart],Return[chart,Module]];
    If[AssociationQ[chart],
      mb=chart["MellinBarnes"];
      mb=Append[mb,"Prefactor"->Abs[Det[matrix]]^(-data["Dimension"])mb["Prefactor"]];
      Return[Append[chart,"MellinBarnes"->mb],Module]],
    {candidate,candidates}];
  None
];

ibpGramScalarPolynomial[expression_,momenta_List,pairs_List,coordinates_List,
    products_List] := Module[{rules,indices,position,terms={}},
  rules=CoefficientRules[Expand[Expand[expression]/.products],momenta];
  Do[
    Switch[Total[First[rule]],
      0,AppendTo[terms,Last[rule]],
      2,
        indices=Flatten@MapThread[ConstantArray,{Range[Length[momenta]],First[rule]}];
        position=FirstPosition[pairs,Sort[indices],None,{1},Heads->False];
        If[position===None,Return[None,Module]];
        AppendTo[terms,Last[rule]coordinates[[First[position]]]],
      _,Return[None,Module]],
    {rule,rules}];
  Expand[Total[terms]]
];

ibpGramCutCoordinateChart[problem_?(RecordQ["IBPProblem"]),integral:Inactive[Integrate][_?(RecordQ["FamilyIntegral"])],
    assumptions_:True] := Module[
  {data=problem[[2]],loops,external,momenta,L,externalCount,m,pairs,u,polynomials,
   cut,physical,energy,powers,rows,constants,pivots,free,z,solution,rules,
   matrix,jacobian,G,inverse,v,a,H,lambda,determinant,anchor,future,
   total,coefficients,tSquared,cross,complement,schur,conditions,
   positive,block,blockMinors,gramMinors,energyValues,massValues,energyCoefficients,numeratorFactors,
   quadratic,linear,center,height,shapeConditions,covariance,ball,
   factors={},constant,direction,power,prefactor,mb,support,signature,
   candidates,selected,active,activeExpressions,finiteFibre,numerator,i,j,index,pair,scalar},
  WithCleanup[
  loops=data["LoopMomenta"];L=Length[loops];
  cut=Flatten@Position[data["Cut"],1];
  energy=Lookup[data,"CutEnergyMomenta",{}];
  powers=ibpIntegralEffectivePowers[integral,data];
  If[L===0 || cut==={} || Length[energy]=!=Length[powers] ||
      AnyTrue[powers[[cut]],#=!=1&],Return[None]];
  numeratorFactors=Select[Complement[Range[Length[powers]],cut],powers[[#]]=!=0&];
  (* This real Gram chart evaluates ordinary factors. Prescribed poles
     remain in the causal routes even when scalar deltas fix their bases. *)
  If[AnyTrue[data["Prescription"][[numeratorFactors]],#=!=0&],Return[None]];
  physical=Select[cut,energy[[#]]=!=0&];
  If[physical==={},Return[None]];
  If[AnyTrue[energy[[physical]],FreeQ[#,Alternatives@@loops]&],Return[None]];
  (* The integral's external span is determined by its active factors and
     physical cut momenta. Inactive ISP directions belong to the family
     coordinates, not to this master's geometry or canonical parameter map. *)
  active=Union[cut,numeratorFactors];
  activeExpressions={Expand/@(data["Propagators"][[active]]/.data["ScalarProducts"]),
    energy[[physical]]};
  external=Select[data["ExternalMomenta"],!FreeQ[activeExpressions,#]&];
  externalCount=Length[external];
  If[externalCount===0,Return[None]];
  momenta=Join[loops,external];
  energyCoefficients=Coefficient[#,momenta]&/@energy[[physical]];
  pairs=Join[Flatten[Table[{i,L+j},{i,L},{j,externalCount}],1],
    Flatten[Table[{i,j},{i,L},{j,i,L}],1]];
  u=Table[executionSymbol["gramCoordinate"],Length[pairs]];
  scalar[value_] := ibpGramScalarPolynomial[value,momenta,pairs,u,data["ScalarProducts"]];
  polynomials=MapIndexed[If[MemberQ[active,First[#2]],scalar[#1],0]&,
    data["Propagators"]];
  If[MemberQ[polynomials,None],Return[None]];
  G=Table[Together[Expand[external[[i]]external[[j]]]/.data["ScalarProducts"]],{i,externalCount},{j,externalCount}];
  If[!FreeQ[G,Alternatives@@momenta] || TrueQ[Together[Det[G]]===0],Return[None]];
  inverse=Inverse[G];
  total=Expand[Total[energy[[physical]]]];
  future=FreeQ[total,Alternatives@@loops] && total=!=0;
  (* Otherwise a null external n and any external w with n.w>0 give the
     timelike anchor n+t, t=w-w^2/(2 n.w) n null, anchor^2=2 n.w>0. Its time
     orientation is not assumed: both orientations are retained below. *)
  If[future,
    anchor=total,
    candidates=Select[Tuples[Range[externalCount],2],#[[1]]=!=#[[2]] &&
      G[[#[[1]],#[[1]]]]===0 && G[[#[[1]],#[[2]]]]=!=0&];
    selected=SelectFirst[candidates,
      TrueQ[Refine[G[[#[[1]],#[[2]]]]>0,assumptions]]&,None];
    If[selected===None,Return[None]];
    anchor=external[[selected[[2]]]]+
      Together[1-G[[selected[[2]],selected[[2]]]]/(2G[[selected[[1]],selected[[2]]]])]external[[selected[[1]]]]];
  coefficients=Coefficient[anchor,#]&/@external;
  tSquared=Together[coefficients.G.coefficients];
  index=SelectFirst[Range[externalCount],coefficients[[#]]=!=0&,None];
  If[index===None || tSquared===0,Return[None]];
  complement=Delete[Range[externalCount],index];cross=G.coefficients;
  schur=G[[complement,complement]]-
    Outer[Times,cross[[complement]],cross[[complement]]]/tSquared;
  signature=And@@Table[Det[-schur[[Range[i],Range[i]]]]>0,{i,externalCount-1}];
  rows=Coefficient[#,u]&/@polynomials[[cut]];
  constants=polynomials[[cut]]/.Thread[u->0];
  If[Length[cut]>Length[u],Return[None]];
  pivots=SelectFirst[Subsets[Range[Length[u]],{Length[cut]}],
    !TrueQ[Together[Det[rows[[All,#]]]]===0]&,None];
  If[pivots===None,Return[None]];
  free=Complement[Range[Length[u]],pivots];z=u[[free]];
  matrix=rows[[All,pivots]];
  solution=LinearSolve[matrix,-constants-rows[[All,free]].z];
  rules=Thread[u[[pivots]]->solution];
  jacobian=1/Abs[Det[matrix]];
  v=Partition[Take[u,L externalCount],externalCount];
  a=Table[pair=Sort[{i,j}];
    u[[First@FirstPosition[pairs,pair,None,{1},Heads->False]]],{i,L},{j,L}];
  H=Map[Together,(v.inverse.Transpose[v]-a)/.rules,{2}];
  determinant=Factor[Det[H]];
  m=data["Dimension"]-externalCount;lambda=(m-L-1)/2;
  (* A fixed dimension outside the ordinary Gram germ is a cone-supported
     distribution, not the pointwise density used by this chart. *)
  If[NumberQ[m] && !TrueQ[Re[m]>L-1],Return[None]];
  prefactor=jacobian Abs[Det[G]]^(-L/2) Pi^(L m/2-L(L-1)/4)/
    Times@@Table[Gamma[(m-j+1)/2],{j,L}];
  energyValues=Together/@((scalar[# anchor]/.rules)&/@energy[[physical]]);
  massValues=Together/@((scalar[Expand[#^2]]/.rules)&/@energy[[physical]]);
  If[MemberQ[Join[energyValues,massValues],None] ||
      !FreeQ[massValues,Alternatives@@z],Return[None]];
  conditions=assumptions && tSquared>0 && Det[G]!=0 && Det[matrix]!=0 && signature &&
    Element[Flatten[{G,matrix,coefficients,constants,massValues,energyCoefficients}],Reals] &&
    And@@Thread[massValues>=0];
  If[z==={},
    gramMinors=Table[Det[H[[Range[i],Range[i]]]],{i,L}];
    mb=<|"Variables"->{},"Numerator"->{},"Denominator"->{},
      "Prefactor"->prefactor determinant^lambda Times@@Table[
        (polynomials[[i]]/.rules)^(-powers[[i]]),{i,numeratorFactors}],
      "Conditions"->Re[m]>L-1,"ValueConditions"->conditions|>;
    positive=gramMinors,
    (* A constant principal block reduces positivity to the determinant.
       Thus the entire remaining Gram support is one ellipsoid. *)
    block=SelectFirst[Table[Delete[Range[L],i],{i,L}],
      FreeQ[H[[#,#]],Alternatives@@z]&,None];
    If[block===None || !PolynomialQ[determinant,z] ||
        Max[Total/@(First/@CoefficientRules[determinant,z])]>2,
      finiteFibre=None;
      If[L===2 && Length[z]===2 && future &&
          AllTrue[powers[[numeratorFactors]],IntegerQ[#]&&#<=0&],
        numerator=Expand[Times@@Table[(polynomials[[i]]/.rules)^(-powers[[i]]),
          {i,numeratorFactors}]];
        finiteFibre=ibpGramQuadraticFibre[H,z,lambda,numerator,energyValues,conditions];
        (* This fibre already classified every physical energy on each
           connected positive-Gram interval. Only the anchor orientation remains. *)
        If[AssociationQ[finiteFibre],energyValues={tSquared}]];
      If[finiteFibre===None,
        If[L=!=2 || Length[z]=!=2 || Length[physical]=!=2 ||
            numeratorFactors=!={} || !FreeQ[energyValues,Alternatives@@z],Return[None]];
        finiteFibre=ibpGramFiniteTwoFibre[H,
          (Coefficient[#,loops]&/@energy[[physical]]),z,lambda,conditions]];
      If[!AssociationQ[finiteFibre],Return[None]];
      mb=<|"Variables"->{},"Numerator"->{},"Denominator"->{},
        "Prefactor"->prefactor finiteFibre["Expression"],
        "Conditions"->Re[m]>L-1&&finiteFibre["ConvergenceDomain"],
        "ValueConditions"->conditions&&finiteFibre["Conditions"]|>;
      Return[<|"MellinBarnes"->mb,"Conditions"->conditions,
        "ConvergenceDomain"->mb["Conditions"],"Anchor"->anchor,
        "FutureAnchor"->future,"Energies"->energyValues,"Support"->1,
        "TransverseDimension"->m,"GramPower"->lambda,
        "ContinuationDefinition"->"JointGramConeAndFiniteIntervalFibreContinuation"|>,Module]];
    blockMinors=Table[Det[H[[Take[block,i],Take[block,i]]]],{i,Length[block]}];
    quadratic=-Table[D[determinant,z[[i]],z[[j]]]/2,{i,Length[z]},{j,Length[z]}];
    If[!FreeQ[quadratic,Alternatives@@z] || TrueQ[Together[Det[quadratic]]===0],Return[None]];
    linear=(Coefficient[determinant,#]&/@z)/.Thread[z->0];
    center=LinearSolve[quadratic,linear/2];
    height=Factor[determinant/.Thread[z->center]];
    shapeConditions=And@@Table[Det[quadratic[[Range[i],Range[i]]]]>0,{i,Length[z]}];
    covariance=height Inverse[quadratic];
    (* The positive Gram fibre is a connected ellipsoid. Each nonzero
       causal cut momentum has a nonzero inner product with a timelike
       anchor, so its energy sign is constant on this fibre. Classify it at
       the centre while retaining both anchor time sectors below. *)
    energyValues=Together/@(energyValues/.Thread[z->center]);
    ball=Pi^(Length[z]/2) Gamma[lambda+1]/Gamma[lambda+1+Length[z]/2] *
      height^(lambda+Length[z]/2)/Sqrt[Det[quadratic]];
    Do[
      power=powers[[i]];
      direction=Together/@Coefficient[polynomials[[i]]/.rules,z];
      constant=Together[(polynomials[[i]]/.rules)/.Thread[z->center]];
      If[!FreeQ[direction,Alternatives@@z],Return[None,Module]];
      AppendTo[factors,<|"Center"->constant,"Direction"->direction,
        "Power"->power,"Prescription"->Replace[data["Prescription"][[i]],0->1],
        "BoundaryPrescription"->data["Prescription"][[i]]|>],
      {i,numeratorFactors}];
    mb=eulerMellinBarnesDirichletSphere[{},factors,{},Length[z]+2lambda+2,
      Function[{left,right},If[left===0 || right===0,0,left.covariance.right]],
      conditions&&shapeConditions];
    If[mb===None,Return[None]];
    mb=Append[mb,"Prefactor"->prefactor ball mb["Prefactor"]];
    mb=Append[mb,"Conditions"->(mb["Conditions"]&&Re[m]>L-1&&Re[lambda]>-1)];
    conditions=conditions&&shapeConditions;
    positive=Append[blockMinors,height]];
  support=Apply[Times,HeavisideTheta[#]&/@positive];
  <|"MellinBarnes"->mb,"Conditions"->conditions,"ConvergenceDomain"->mb["Conditions"],
    "Anchor"->anchor,"FutureAnchor"->future,"Energies"->energyValues,
    "Support"->support,"TransverseDimension"->m,"GramPower"->lambda|>,
  Clear[scalar]]
];

ibpGramCutInput[chart_Association,requirements_Association,backend_] := Module[
  {form,signs,inputs,supports},
  form=mellinBarnesAnalyticForm[chart["MellinBarnes"],chart["Conditions"]];
  If[form===None,Return[None]];
  signs=If[TrueQ[chart["FutureAnchor"]],{1},{1,-1}];
  inputs=Table[<|"Operation"->"MellinBarnes","Form"->form,
    "SectorConditions"->Thread[sign chart["Energies"]>0],
    "Conditions"->And@@requirements["KinematicConditions"]|>,{sign,signs}];
  supports=Table[Apply[Times,{chart["Support"],HeavisideTheta[Indexed[sign chart["Anchor"],1]]}],{sign,signs}];
  <|"Input"->If[Length[inputs]===1,First[inputs],
      <|"Operation"->"Batch","CommonInput"-><||>,"Inputs"->inputs|>],
    "Prefactor"->1,"Support"->If[Length[supports]===1,First[supports],supports],
    "Backend"->backend,"KinematicConditions"->requirements["KinematicConditions"],
    "ConvergenceDomain"->chart["ConvergenceDomain"],
    "AnalyticContinuation"-><|"Definition"->Lookup[chart,"ContinuationDefinition",
        "JointGramConeAndEllipsoidalMomentContinuation"],
      "TransverseDimension"->chart["TransverseDimension"],"GramPower"->chart["GramPower"]|>|>
];
