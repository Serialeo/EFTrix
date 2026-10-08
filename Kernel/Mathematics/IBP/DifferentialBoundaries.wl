(* Master integrals from their differential equations, with boundary values
   from the asymptotic expansion at a singular point.

   Light-cone frame. When the external momenta of a family span a plane with
   two null directions, n and nbar (n.nbar = N) are read from the external
   Gram matrix and oriented along the total momentum of the cut lines. A
   loop momentum has the components A = n.k, C = nbar.k and the transverse
   product G (the records of Kernel/Mathematics/Asymptotics/LightConeComponents.wl);
   the measure is d^Dk = dA dC d^(D-2)k_T / N. A cut line with energy vector
   q on its massless shell carries theta(n.q).

   Region. For a limit v -> 0 of a kinematic parameter, v -> lambda v and
   every scaling A ~ lambda^a, C ~ lambda^c, k_T ~ lambda^t of the loop
   components with a, c, t in $ibpRegionWeights is tried; the leading term of
   a region is kept when its support is not empty and it is not scaleless.
   Its lambda degree is the local exponent it contributes.

   Region integral. Delta functions linear in a component with a constant
   coefficient are integrated with their Jacobian. A remaining one-loop
   transverse delta in G, G = -k_T^2 in the Lorentz metric, gives
     Integral[d^dT k_T delta(alpha+beta G) f(G)] = Omega_dT/2 t^((dT-2)/2) f(-t)/|beta|,
   t = alpha/beta > 0, Omega_dT = 2 Pi^(dT/2)/Gamma[dT/2].

   Solution. For a diagonal system the logarithmic derivatives integrate
   exactly to products of powers of their letters, each base oriented
   positive on the chamber of the boundary point; a master is C S there, C
   fixed by the leading region term at v -> 0. The value is stated on that
   chamber. A coupled system or a boundary outside this form is not of this
   form (None). *)
ClearAll[ibpDifferentialFrame,ibpLightConeComponent,ibpLightConeRecords,ibpBoundaryEliminate,ibpBoundaryIntegral,
  ibpBoundaryRegions,ibpSignOn,ibpPositivePowers,ibpAbelianPotential,ibpDifferentialChamberValue,ibpDifferentialMasterValue,$ibpRegionWeights];
$ibpRegionWeights={0,1/2,1,3/2,2};

ibpSignOn[x_,conditions_] := Which[TrueQ[Simplify[x>0,conditions]],1,TrueQ[Simplify[x<0,conditions]],-1,True,0];

(* b^e for symbolic e with b = c prod f_i^k_i of fixed-sign factors on the
   chamber is |c|^e prod (sign_i f_i)^(k_i e) when b > 0; other powers stay. *)
ibpPositivePowers[expression_,conditions_] := expression/.Power[b_,e_]/;!IntegerQ[e] && !FreeQ[b,_Symbol] &&
    !MatchQ[b,_Symbol]:>Module[{list=FactorList[Together[b]],signs,content,factors},
  content=Times@@Power@@@Select[list,FreeQ[#[[1]],_Symbol]&];
  factors=Select[list,!FreeQ[#[[1]],_Symbol]&];
  signs=ibpSignOn[#[[1]],conditions]&/@factors;
  content=content Times@@MapThread[#1^#2[[2]]&,{signs,factors}];
  If[MemberQ[signs,0] || !TrueQ[content>0],Power[b,e],
    content^e Times@@MapThread[(#1 #2[[1]])^(#2[[2]] e)&,{signs,factors}]]];

ibpDifferentialFrame[problem_IBPProblem,conditions_] := Module[
  {data=problem[[2]],externals,loops,gram,roots,n,nbar,energy,signs,normalization,b},
  externals=data["ExternalMomenta"];loops=data["LoopMomenta"];
  If[Length[externals]=!=2,Return[None]];
  gram=Table[Expand[externals[[i]] externals[[j]]]/.data["ScalarProducts"],{i,2},{j,2}];
  If[!FreeQ[gram,Alternatives@@externals],Return[None]];
  roots=Which[
    gram[[2,2]]===0,{{0,1},{2 gram[[1,2]],-gram[[1,1]]}},
    gram[[1,1]]===0,{{1,0},{-gram[[2,2]],2 gram[[1,2]]}},
    True,{1,#}&/@(b/.Solve[gram[[1,1]]+2 b gram[[1,2]]+b^2 gram[[2,2]]==0,b])];
  If[Length[roots]=!=2,Return[None]];
  {n,nbar}=roots.externals;
  (* The cut momenta add up to an external momentum: the total momentum. *)
  energy=Expand[Total[DeleteCases[Lookup[data,"CutEnergyMomenta",{}],0]]];
  If[energy===0 || !FreeQ[energy,Alternatives@@loops],Return[None]];
  signs=ibpSignOn[Together[Expand[# energy]/.data["ScalarProducts"]],conditions]&/@{n,nbar};
  If[MemberQ[signs,0],Return[None]];
  {n,nbar}=signs {n,nbar};
  normalization=Together[Expand[n nbar]/.data["ScalarProducts"]];
  <|"N"->normalization,"Loops"->loops,"Externals"->externals,"ScalarProducts"->data["ScalarProducts"],
    "Components"->Association@Map[#-><|"A"->Together[Expand[n #]/.data["ScalarProducts"]],
      "C"->Together[Expand[nbar #]/.data["ScalarProducts"]]|>&,externals]|>
];

(* A polynomial in loop and external symbols, in light-cone symbols. *)
ibpLightConeComponent[p_,frame_Association] := Module[{loops=frame["Loops"],externals=frame["Externals"],c=frame["Components"]},
  Expand[Expand[p]/.Flatten[{
    Table[loops[[i]] loops[[j]]->(lcA[i] lcC[j]+lcC[i] lcA[j])/frame["N"]+lcG[i,j],{i,Length[loops]},{j,i+1,Length[loops]}],
    Table[loops[[i]]^2->2 lcA[i] lcC[i]/frame["N"]+lcG[i,i],{i,Length[loops]}],
    Table[loops[[i]] e->(c[e]["C"] lcA[i]+c[e]["A"] lcC[i])/frame["N"],{i,Length[loops]},{e,externals}]}]/.
    frame["ScalarProducts"]]];

ibpLightConeRecords[problem_IBPProblem,integral_FamilyIntegral,frame_Association] := Module[
  {data=problem[[2]],powers,records={},q,nq},
  powers=ibpIntegralEffectivePowers[integral,data];
  Do[Which[
      data["Cut"][[j]]===1,
        If[powers[[j]]=!=1,Return[None,Module]];
        AppendTo[records,<|"Kind"->"Delta","Rational"->{ibpLightConeComponent[data["Propagators"][[j]],frame],1}|>];
        q=Lookup[data,"CutEnergyMomenta",ConstantArray[0,Length[powers]]][[j]];
        If[q=!=0,
          If[Expand[Expand[q^2-data["Propagators"][[j]]]/.data["ScalarProducts"]]=!=0,Return[None,Module]];
          nq=Total[MapIndexed[Coefficient[q,#1] lcA[First[#2]]&,frame["Loops"]]]+
            Total[Coefficient[q,#] frame["Components"][#]["A"]&/@frame["Externals"]];
          AppendTo[records,<|"Kind"->"Theta","Rational"->{Expand[nq],1}|>]],
      powers[[j]]===0,Null,
      True,AppendTo[records,<|"Kind"->"Denominator","Rational"->{ibpLightConeComponent[data["Propagators"][[j]],frame],1},
        "Power"->powers[[j]],"Prescription"->data["Prescription"][[j]]|>]],{j,Length[powers]}];
  If[!FreeQ[records,Alternatives@@Join[frame["Loops"],frame["Externals"]]],Return[None]];
  records
];

(* Delta functions linear in one component with a constant coefficient are
   integrated: {records, Jacobian}. *)
ibpBoundaryEliminate[records_List,conditions_] := Module[{current=records,jacobian=1,found,p,symbol,c,magnitude},
  While[True,
    found=None;
    Do[If[current[[i,"Kind"]]==="Delta" && FreeQ[current[[i,"Rational"]][[2]],_?lcSymbolQ],
        p=current[[i,"Rational"]][[1]];
        symbol=SelectFirst[Union[Cases[p,_lcA|_lcC,{0,Infinity}]],
          Exponent[p,#]===1 && FreeQ[D[p,#],_?lcSymbolQ]&,None];
        If[symbol=!=None,found={i,symbol};Break[]]],{i,Length[current]}];
    If[found===None,Break[]];
    {p,symbol}={current[[found[[1]],"Rational"]][[1]],found[[2]]};
    c=D[p,symbol];
    magnitude=Abs[current[[found[[1]],"Rational"]][[2]]/c];
    magnitude=Refine[magnitude,conditions];
    If[!FreeQ[magnitude,Abs],Return[None,Module]];
    jacobian*=magnitude;
    current=lcSubstitute[Delete[current,found[[1]]],{symbol->Expand[symbol-p/c]}]];
  {current,jacobian}
];

(* The one-loop integral of leading region records, or None. *)
ibpBoundaryIntegral[records_List,frame_Association,dimension_,conditions_] := Module[
  {eliminated,reduced,jacobian,transverse,poly,rest,alpha,beta,t,dT=dimension-2,thetas,value},
  If[Length[frame["Loops"]]=!=1,Return[None]];
  eliminated=ibpBoundaryEliminate[records,conditions];
  If[eliminated===None,Return[None]];
  {reduced,jacobian}=eliminated;
  If[!FreeQ[reduced,_lcA|_lcC],Return[None]];
  transverse=Select[reduced,#["Kind"]==="Delta"&];
  If[Length[transverse]=!=1 || !FreeQ[transverse[[1,"Rational"]][[2]],_?lcSymbolQ],Return[None]];
  poly=transverse[[1,"Rational"]][[1]]/transverse[[1,"Rational"]][[2]];
  If[!PolynomialQ[poly,lcG[1,1]] || Exponent[poly,lcG[1,1]]=!=1,Return[None]];
  beta=Coefficient[poly,lcG[1,1]];alpha=poly/.lcG[1,1]->0;
  If[!FreeQ[{alpha,beta},_?lcSymbolQ],Return[None]];
  t=Together[alpha/beta];
  Switch[ibpSignOn[t,conditions],-1,Return[0],0,Return[None]];
  rest=Select[reduced,#["Kind"]=!="Delta"&];
  thetas=Select[rest,#["Kind"]==="Theta"&];
  With[{signs=ibpSignOn[Together[#["Rational"][[1]]/#["Rational"][[2]]/.lcG[1,1]->-t],conditions]&/@thetas},
    If[MemberQ[signs,-1],Return[0]];If[MemberQ[signs,0],Return[None]]];
  value=Times@@Map[Switch[#["Kind"],
      "Value",#["Rational"][[1]]/#["Rational"][[2]],
      "Denominator",(#["Rational"][[2]]/#["Rational"][[1]])^#["Power"],
      "Power",(#["Rational"][[1]]/#["Rational"][[2]])^#["Exponent"],
      _,1]&,Select[rest,#["Kind"]=!="Theta"&]]/.lcG[1,1]->-t;
  If[!FreeQ[value,_?lcSymbolQ],Return[None]];
  jacobian/frame["N"] Pi^(dT/2)/Gamma[dT/2] t^((dT-2)/2) value/Refine[Abs[beta],conditions]
];

(* Leading regions of the limit v -> 0 on a chamber: <|"Regions"->{{degree,
   records}..},"Undecided"->n|>. A theta whose leading term is a constant
   is decided by its sign. *)
ibpBoundaryRegions[records_List,v_Symbol,frame_Association,dimension_,conditions_] := Module[
  {scaled,loops=Length[frame["Loops"]],thetas,others,regions,undecided=0},
  scaled=lcSubstitute[records,{v->lcLambda v}];
  thetas=Select[scaled,#["Kind"]==="Theta"&];others=Select[scaled,#["Kind"]=!="Theta"&];
  regions=Map[Function[weights,Module[{leading,rules,leadThetas,signs},
    rules=lcScalingRules[loops,lcScalingMaps[IdentityMatrix[loops],weights]];
    leadThetas=lcLeadingRational[#["Rational"],rules]&/@thetas;
    If[MemberQ[leadThetas,None],Return[Nothing,Module]];
    signs=Map[If[FreeQ[#[[2]],_?lcSymbolQ],ibpSignOn[Together[#[[2,1]]/#[[2,2]]],conditions],2]&,leadThetas];
    If[MemberQ[signs,-1],Return[Nothing,Module]];
    If[MemberQ[signs,0],undecided++;Return[Nothing,Module]];
    leading=Quiet@lcRegionLeading[others,IdentityMatrix[loops],weights,dimension-2];
    If[FailureQ[leading],undecided++;Return[Nothing,Module]];
    If[leading["Outcome"]=!="Leading",Return[Nothing,Module]];
    leading=Append[leading,"Records"->Join[leading["Records"],
      MapThread[Append[#1,"Rational"->#2[[2]]]&,{Pick[thetas,signs,2],Pick[leadThetas,signs,2]}]]];
    If[lcHomogeneousScaling[leading["Records"],loops,dimension-2]=!=None ||
      lcScalelessSubintegral[leading["Records"],Range[loops],frame["N"]]=!=None,Return[Nothing,Module]];
    {leading["Power"],leading["Records"]}]],Tuples[$ibpRegionWeights,{loops,3}]];
  <|"Regions"->DeleteDuplicatesBy[regions,{Expand[#[[1]]],#[[2]]}&],"Undecided"->undecided|>
];

(* Phi with d Phi/dv_r = a_r for a closed one-form of rational functions;
   every logarithm has a base positive on the chamber. None otherwise. *)
ibpAbelianPotential[forms_Association,conditions_] := Catch[Module[{phi=0,integrate},
  integrate[f_,v_] := Module[{parts=Apart[Together[f],v],terms},
    terms=If[Head[parts]===Plus,List@@parts,{parts}];
    Total[Map[Function[term,Module[{den=Factor[Denominator[Together[term]]],linear,sign},
      linear=Select[If[Head[den]===Times,List@@den,{den}],!FreeQ[#,v]&];
      Which[
        linear==={},Integrate[term,v],
        Length[linear]===1 && PolynomialQ[linear[[1]],v] && Exponent[linear[[1]],v]===1,
          sign=ibpSignOn[linear[[1]],conditions];
          If[sign===0,Throw[None,ibpAbelianPotential]];
          Together[term linear[[1]]/Coefficient[linear[[1]],v]] Log[sign linear[[1]]],
        Length[linear]===1 && MatchQ[linear[[1]],Power[b_,k_Integer]/;k>1 && PolynomialQ[b,v] && Exponent[b,v]===1],
          Integrate[term,v],
        True,Throw[None,ibpAbelianPotential]]]],terms]]];
  KeyValueMap[Function[{v,a},phi+=integrate[Together[a-D[phi,v]],v]],forms];
  If[AnyTrue[Keys[forms],Together[D[phi,#]-forms[#]]=!=0&],None,phi]],ibpAbelianPotential];

(* Value of one master of a diagonal system on one chamber, 0 when its
   support is empty there, or None. Each limit v -> 0 that keeps the signs of
   the other letters is tried until one fixes the constant. *)
ibpDifferentialChamberValue[problem_IBPProblem,master_FamilyIntegral,forms_Association,frame_Association,
    letters_List,conditions_] := Module[{dimension=problem[[2,"Dimension"]],phi,solution,records,limits},
  records=ibpLightConeRecords[problem,master,frame];
  If[records===None,Return[None]];
  phi=ibpAbelianPotential[forms,conditions];
  If[phi===None,Return[None]];
  solution=Times@@(Exp/@If[Head[#]===Plus,List@@#,{#}]&[Expand[phi]]);
  limits=Select[Keys[forms],Function[v,MemberQ[letters,v] &&
    AllTrue[DeleteCases[letters,v],ibpSignOn[#/.v->0,conditions]=!=0 &&
      ibpSignOn[#/.v->0,conditions]===ibpSignOn[#,conditions]&]]];
  Catch[Do[Module[{regions,exponent,boundary,coefficient},
      regions=ibpBoundaryRegions[records,v,frame,dimension,conditions];
      If[regions["Regions"]==={} && regions["Undecided"]===0,Throw[0,ibpDifferentialChamberValue]];
      exponent=Together[v forms[v]/.v->0];
      regions=Select[regions["Regions"],Together[#[[1]]-exponent]===0&];
      If[Length[regions]=!=1,Continue[]];
      boundary=ibpBoundaryIntegral[regions[[1,2]],frame,dimension,conditions];
      If[boundary===None,Continue[]];
      If[boundary===0,Throw[0,ibpDifferentialChamberValue]];
      coefficient=Together[ibpPositivePowers[boundary,conditions]/ibpPositivePowers[solution,conditions]];
      coefficient=Together[coefficient/.v->0];
      If[!FreeQ[coefficient,Alternatives@@Keys[forms]] || !FreeQ[coefficient,ComplexInfinity|Indeterminate],Continue[]];
      Throw[coefficient solution,ibpDifferentialChamberValue]],{v,limits}];
    None,ibpDifferentialChamberValue]
];

(* Every master of a diagonal system as a piecewise function on the chambers
   of its letters (signs of the irreducible denominator factors), or None. *)
ibpDifferentialMasterValue[problem_IBPProblem,system_Association,conditions_] := Module[
  {masters=system["Masters"],invariants=system["Invariants"],letters,chambers,frame,values},
  If[!AllTrue[Values[system["Matrices"]],DiagonalMatrixQ],Return[None]];
  letters=Select[DeleteDuplicates@Flatten[(First/@FactorList[Denominator[Together[#]]])&/@
      Flatten[Values[system["Matrices"]]]],!FreeQ[#,Alternatives@@invariants]&];
  letters=DeleteDuplicatesBy[letters,Abs[#]&];
  chambers=Select[(conditions&&And@@MapThread[#1 #2>0&,{#,letters}])&/@Tuples[{1,-1},Length[letters]],
    FindInstance[#,Select[analyticExpressionScalarSymbols[#],FreeQ[problem[[2,"Dimension"]],#]&],Reals]=!={}&];
  values=Table[Module[{pieces},
    pieces=Map[Function[chamber,Module[{frame=ibpDifferentialFrame[problem,chamber],value},
      If[frame===None,value=None,
        value=ibpDifferentialChamberValue[problem,master,
          Association[KeyValueMap[#1->#2[[First@FirstPosition[masters,master],First@FirstPosition[masters,master]]]&,
            system["Matrices"]]],frame,letters,chamber]];
      {value,chamber}]],chambers];
    If[MemberQ[pieces[[All,1]],None],None,Piecewise[Select[pieces,#[[1]]=!=0&],0]]],{master,masters}];
  If[MemberQ[values,None],None,AssociationThread[masters,values]]
];

(* Master values of one family by its differential equations in its
   kinematic invariants, with the IBP backend of the execution context:
   integral -> FamilyIntegralEvaluation for every master solved; <||> when
   the family is not of this form. Backend failures propagate. *)
ClearAll[ibpDifferentialMasterEvaluations];
ibpDifferentialMasterEvaluations[problem_IBPProblem,masters_List,requirements_Association,execution_Association] := Module[
  {backend=Lookup[execution,"IBPBackend",None],data=problem[[2]],invariants,conditions,system,values},
  If[backend===None || masters==={},Return[<||>]];
  invariants=Select[Keys[data["KinematicInvariantDimensions"]],
    !FreeQ[{data["Propagators"],data["ScalarProducts"]},#]&];
  conditions=And@@requirements["KinematicConditions"]&&And@@(Element[#,Reals]&/@invariants);
  system=ibpFamilyDifferentialSystem[problem,
    IBPReductionResult[{problem[[1]],"DifferentialMasters"},<|"Results"->{},"Masters"->masters|>],invariants,backend];
  If[FailureQ[system],Return[system]];
  If[system===None,Return[<||>]];
  values=ibpDifferentialMasterValue[problem,system,conditions];
  If[values===None,Return[<||>]];
  (* Requested masters are rows on the closed basis. *)
  values=(#.Lookup[values,system["Masters"]]&)/@system["Requested"];
  Association@KeyValueMap[#1->FamilyIntegralEvaluation[{problem[[1]],#1},<|"ProblemID"->problem[[1]],"Integral"->#1,
      "Expression"->#2,"KinematicConditions"->requirements["KinematicConditions"],"ConvergenceDomain"->True,
      "AnalyticContinuation"->"DifferentialEquationWithAsymptoticRegionBoundary"|>]&,values]
];
