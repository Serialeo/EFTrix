(* A bilinear cone A t phi-B y^2>0 with t,phi>0 has the positive
   scale orbit u=t phi, lambda=phi. Its density t^r phi^s y^n G^b
   gives lambda^(kappa-1), kappa=s-r, before the original causal
   factors P_e(lambda)=Product[(c_j lambda+i sigma_j e_j w_j)^(-q_j)].
   Here q_j are positive integers, c_j nonzero real and w_j positive.

   Put q=Sum[q_j], z=kappa-q, C=Product[c_j^(-q_j)]. For fixed widths
   the original Mellin integral converges in -q<Re[z]<0. Its continuation
   to -q<Re[z]<1 is the SAME family defined by
     Int[0,1] lambda^(kappa-1) P_e +
     Int[1,Infinity](lambda^(kappa-1) P_e-C lambda^(z-1))-C/z.
   In 0<Re[z]<1 this equals the full difference integral. At zero its
   absolute difference is bounded by 2 Abs[C] lambda^(Re[z]-1);
   at infinity by Abs[C] Sum[q_j e_j w_j/Abs[c_j]] lambda^(Re[z]-2).
   Dominated convergence therefore permits EVERY independent width limit,
   including mixed prescriptions. The limit is the existing two-endpoint
   Mellin continuation of the pure-power orbit. Parameter specialization
   comes afterwards; specializing z=0 before this limit is not this family.

   The u integral is Euler beta and y has Abel damping. Their common germ
   requires Re[b]>-1, Re[r+b]<-1 and Re[2 r+2 b+n+3]>0. Both the original
   finite-width strip and the continued strip must have a common parameter
   domain for all summands. No source label or physical answer selects it.
   Beta: DLMF 5.12.3; Gamma-Laplace: DLMF 5.9.1. *)
ClearAll[sourceCausalHomogeneousConeIntegral,sourceCausalHomogeneousConeForm,
  sourceCausalMellinFourierForm,sourceHomogeneousFixedConditions];

(* Continuing exponent parameters removes their convergence strip, not the
   branch cell of fixed geometric spectators used to prove the support. *)
sourceHomogeneousFixedConditions[conditions_,parameters_List] :=
  And@@Select[analyticConditionList[conditions/.
    Element[values:(_List|_Alternatives),set_]:>And@@(Element[#,set]&/@(List@@values))],
    FreeQ[#,Alternatives@@parameters]&];

sourceCausalHomogeneousConeIntegral[original_IRDeclaredIntegral,conditions_] :=
 Block[{$Assumptions=True},Module[{integral=original,properties,variables,poles,native},
  properties=integral[[4]];
  If[Lookup[properties,"Measure",None]=!="Lebesgue"||!MemberQ[{2,3},Length[integral[[1]]]]||
      integral[[2]]=!=ConstantArray[{-Infinity,Infinity},Length[integral[[1]]]]||
      !FreeQ[integral[[3]],_IRDeclaredIntegral|_IROnShellDelta|_IRDelta|_DiracDelta|
        _Derivative|_IRPlusDistribution],Return[None]];
  variables=Table[Unique["EFTrix`Private`homogeneousCoordinate$",{Temporary}],Length[integral[[1]]]];
  integral=integralRenameDeclared[integral,variables];
  poles=DeleteDuplicates@Cases[integral[[3]],
    pole:(_IRPropagatorDenominator|_IRScalarPropagatorDenominator|_IRTensor)/;
      !FreeQ[pole,IRPolePrescription[sign_]/;sign=!=0]:>pole,{0,Infinity}];
  If[poles==={},Return[None]];
  native=sourceCausalConeNative[integral[[3]],variables,poles,conditions,integral[[2]]];
  If[!AssociationQ[native],Return[native]];
  sourceCausalHomogeneousConeForm[native,variables]
 ]];

sourceCausalHomogeneousConeForm[input_Association,coordinates_List] :=
 Block[{$Assumptions=True},Module[
  {variables=coordinates,native=input,pair,scope,bases,markers,
   phi,y,t,phases,phase,frequency,candidates,gram,A,B,support,region,proof,
   interior,thetas,body,gramMarker=Unique["EFTrix`Private`homogeneousGram$",{Temporary}],
   terms,coefficient,r,s,n,b,polePowers,factors,base,power,index,q,z,common,
   finite={},continued={},orbits={},dependent,parameters},
  If[Length[variables]===2,Return[sourceCausalMellinFourierForm[input,coordinates]]];
  If[Length[variables]=!=3,Return[None]];
  pair=analyticIntegralKernel[native["Expression"],variables,native["Domains"],native["Conditions"]];
  If[!ListQ[pair],Return[pair]];
  scope=native["Conditions"]&&pair[[2]];bases=native["Bases"];markers=native["Markers"];
  phi=SelectFirst[variables,Function[x,AllTrue[bases,
    PolynomialQ[#,x]&&Exponent[#,x]===1&&Together[#/.x->0]===0&&
      FreeQ[Coefficient[#,x],Alternatives@@variables]&&
      TrueQ[Refine[Element[Coefficient[#,x],Reals]&&Coefficient[#,x]!=0,scope]]&]],None];
  If[phi===None,Return[None]];
  phases=DeleteDuplicates[Together/@Cases[pair[[1]],Power[E,arg_]/;
    !FreeQ[arg,Alternatives@@variables]:>arg,{0,Infinity}]];
  If[Length[phases]=!=1,Return[None]];phase=First[phases];
  y=SelectFirst[DeleteCases[variables,phi],Function[x,
    PolynomialQ[phase,x]&&Exponent[phase,x]===1&&
      FreeQ[Together[phase-Coefficient[phase,x] x],Alternatives@@variables]&&
      FreeQ[Coefficient[phase,x],Alternatives@@variables]],None];
  If[y===None,Return[None]];
  t=First@Complement[variables,{phi,y}];frequency=Together[Coefficient[phase,y]/I];
  If[!TrueQ[Refine[Element[frequency,Reals]&&frequency!=0,scope]],Return[None]];
  (* Only the variable phase is integrated. An affine constant remains in
     the coefficient and its meromorphic-parameter admission below. *)
  phase=I frequency y;
  candidates=Join[Cases[pair[[1]],Power[g_,p_]/;FreeQ[p,Alternatives@@variables]:>g,{0,Infinity}],
    Flatten[Cases[pair[[1]],theta_HeavisideTheta:>List@@theta,{0,Infinity}],1]];
  candidates=DeleteDuplicates@Flatten[With[{g=Numerator[Together[#]]},{g,-g}]&/@candidates,1];
  gram=SelectFirst[candidates,Function[g,
    If[!PolynomialQ[g,variables],False,
    A=Together[Coefficient[Coefficient[g,phi],t]];B=Together[-Coefficient[g,y,2]];
    Together[g-A t phi+B y^2]===0&&FreeQ[{A,B},Alternatives@@variables]&&
      TrueQ[Refine[Element[{A,B},Reals]&&A>0&&B>0,scope]]]],None];
  If[gram===None,Return[None]];
  A=Together[Coefficient[Coefficient[gram,phi],t]];B=Together[-Coefficient[gram,y,2]];
  support=integralRationalRegion[analyticKernelSupport[pair[[1]],variables,scope],variables,scope];
  region=phi>0&&t>0&&gram>0;
  proof=With[{v=variables,p=support,c=region},Resolve[ForAll[v,Equivalent[p,c]],Reals]];
  If[!TrueQ[FullSimplify[proof,Assumptions->scope]],Return[None]];
  interior=scope&&Element[variables,Reals]&&region;
  thetas=DeleteDuplicates@Cases[pair[[1]],theta_HeavisideTheta/;
    !FreeQ[theta,Alternatives@@variables]:>theta,{0,Infinity}];
  If[!AllTrue[Flatten[List@@#&/@thetas],
      TrueQ[FullSimplify[#>0,Assumptions->interior]]&],Return[None]];
  body=Refine[pair[[1]]/.Thread[thetas->1],interior];
  If[!FreeQ[body,_Piecewise|_ConditionalExpression],Return[None]];
  body=sourceConeGramPowers[body,gram,gramMarker,variables,{phi,t,y},interior];
  body=sourceEulerPositivePowers[sourceConeFactorDensity[body/Exp[phase]],variables,
    interior&&Element[gramMarker,Reals]&&gramMarker>0];
  body=sourceConeGramPowers[body,gram,gramMarker,variables,{phi,t,y},interior];
  body=sourceConeGramPowers[body,gramMarker,gramMarker,variables,
    Join[variables,{gramMarker}],interior&&Element[gramMarker,Reals]&&gramMarker>0];
  dependent=Alternatives@@Join[variables,{gramMarker},markers];
  If[!sourceConePowerDensityQ[body,dependent],Return[None]];
  body=Expand[body];terms=If[Head[body]===Plus,List@@body,{body}];
  Do[
    coefficient=1;r=0;s=0;n=0;b=0;polePowers=ConstantArray[0,Length[markers]];
    factors=If[Head[term]===Times,List@@term,{term}];
    Do[
      {base,power}=If[Head[factor]===Power,List@@factor,{factor,1}];
      Which[FreeQ[factor,dependent],coefficient*=factor,
        base===t&&FreeQ[power,dependent],r+=power,
        base===phi&&FreeQ[power,dependent],s+=power,
        base===y&&IntegerQ[power]&&power>=0,n+=power,
        base===gramMarker&&FreeQ[power,dependent],b+=power,
        MemberQ[markers,base]&&IntegerQ[power]&&power<=0,
          index=First@FirstPosition[markers,base];polePowers[[index]]+=power,
        True,Return[None,Module]],{factor,factors}];
    q=-Total[polePowers];If[q===0,Return[None,Module]];
    {r,s,b}=Together/@{r,s,b};z=Together[s-r-q];
    common=Re[b]>-1&&Re[r+b]<-1&&Re[2r+2b+n+3]>0;
    AppendTo[finite,common&&-q<Re[z]<0];AppendTo[continued,common&&0<Re[z]<1];
    AppendTo[orbits,z],{term,DeleteCases[terms,0]}];
  If[!sourceFourierInitialDomainQ[And@@finite,scope]||
      !sourceFourierInitialDomainQ[And@@continued,scope],Return[None]];
  parameters=sourceConeContinuationParameters[analyticExpressionScalarSymbols[{finite,continued}],native,scope];
  If[!FreeQ[{A,B,frequency,bases,native["BoundaryWeights"]},Alternatives@@parameters]||
      !sourceConeNativeAliasesIndependentQ[{native["Expression"],A,B,frequency,bases,
        native["BoundaryWeights"]},parameters,native["RestoreRules"]]||
      !sourceConeMeromorphicParametersQ[First[analyticConditionalData[native["Expression"]]],parameters,interior],Return[None]];
  <|"Expression"->Total[eulerMellinBarnesHomogeneousOrbit/@orbits],
    "Conditions"->pair[[2]]&&sourceHomogeneousFixedConditions[native["Conditions"],parameters],
    "RestoreRules"->native["RestoreRules"],
    "ConvergenceDomain"->And@@finite,"ContinuedDomain"->And@@continued,
    "OrbitPowers"->DeleteDuplicates[orbits],
    "AnalyticContinuation"->{"TwoEndpointMellinContinuationOfTheHomogeneousBilinearCone",
      "ParameterContinuationBeforeIndependentOriginalCausalWidthLimits"}|>
 ]];

(* The same positive Mellin orbit after an ordinary Euler fibre has already
   been integrated. The remaining Fourier moment is Abel regulated; its
   local integrability requires Re[p+n]>-1. No completed Euler result is
   reconstructed or integrated again. *)
sourceCausalMellinFourierForm[native_Association,variables_List] :=
 Block[{$Assumptions=True},Module[
  {pair,scope,bases=native["Bases"],markers=native["Markers"],phi,y,phases,phase,
   frequency,support,proof,interior,thetas,body,terms,factors,base,power,r,p,n,q,z,
   dependent,finite={},continued={},orbits={},parameters,scale},
  If[Length[variables]=!=2||native["Domains"]=!=ConstantArray[{-Infinity,Infinity},2],Return[None]];
  pair=analyticIntegralKernel[native["Expression"],variables,native["Domains"],native["Conditions"]];
  If[!ListQ[pair],Return[pair]];scope=native["Conditions"]&&pair[[2]];
  phi=SelectFirst[variables,Function[x,AllTrue[bases,
    PolynomialQ[#,x]&&Exponent[#,x]===1&&Together[#/.x->0]===0&&
      FreeQ[Coefficient[#,x],Alternatives@@variables]&&
      TrueQ[Refine[Element[Coefficient[#,x],Reals]&&Coefficient[#,x]!=0,scope]]&]],None];
  If[phi===None,Return[None]];y=First@DeleteCases[variables,phi];
  phases=DeleteDuplicates@Cases[pair[[1]],Power[E,arg_]/;!FreeQ[arg,Alternatives@@variables]:>arg,{0,Infinity}];
  If[Length[phases]=!=1,Return[None]];phase=First[phases];
  If[!PolynomialQ[phase,y]||Exponent[phase,y]=!=1||
      !FreeQ[Together[phase-Coefficient[phase,y] y],Alternatives@@variables],Return[None]];
  frequency=Together[Coefficient[phase,y]/I];
  If[!FreeQ[frequency,Alternatives@@variables]||!TrueQ[Refine[Element[frequency,Reals]&&frequency!=0,scope]],Return[None]];
  phase=I frequency y;
  support=integralRationalRegion[analyticKernelSupport[pair[[1]],variables,scope],variables,scope];
  proof=With[{v=variables,s=support,x=phi,w=y},Resolve[ForAll[v,Implies[w!=0,Equivalent[s,x>0]]],Reals]];
  If[!TrueQ[FullSimplify[proof,Assumptions->scope]],Return[None]];
  interior=scope&&Element[variables,Reals]&&phi>0&&y!=0;
  thetas=DeleteDuplicates@Cases[pair[[1]],theta_HeavisideTheta/;!FreeQ[theta,Alternatives@@variables]:>theta,{0,Infinity}];
  If[!AllTrue[Flatten[List@@#&/@thetas],TrueQ[FullSimplify[#>0,Assumptions->interior]]&],Return[None]];
  body=sourceEulerPositivePowers[Refine[(pair[[1]]/.Thread[thetas->1])/Exp[phase],interior],variables,interior];
  If[!FreeQ[body,_Piecewise|_ConditionalExpression],Return[None]];
  dependent=Alternatives@@Join[variables,markers];body=Expand[body,dependent];
  terms=If[Head[body]===Plus,List@@body,{body}];
  Do[r=0;p=0;n=0;q=0;factors=If[Head[term]===Times,List@@term,{term}];
    Do[{base,power}=If[Head[factor]===Power,List@@factor,{factor,1}];
      Which[FreeQ[factor,dependent],Null,
        base===phi&&FreeQ[power,dependent],r+=power,
        FreeQ[power,dependent]&&PolynomialQ[base,phi]&&Exponent[base,phi]===1&&
          Together[base/.phi->0]===0&&FreeQ[scale=Coefficient[base,phi],dependent]&&
          TrueQ[Refine[scale>0,interior]],r+=power,
        base===Abs[y]&&FreeQ[power,dependent],p+=power,
        base===y&&IntegerQ[power],n+=power,
        MemberQ[markers,base]&&IntegerQ[power]&&power<=0,q-=power,
        True,Return[None,Module]],{factor,factors}];
    If[q===0,Return[None,Module]];z=Together[r+1-q];
    AppendTo[finite,Re[p+n]>-1&&-q<Re[z]<0];
    AppendTo[continued,Re[p+n]>-1&&0<Re[z]<1];AppendTo[orbits,z],
    {term,DeleteCases[terms,0]}];
  If[!sourceFourierInitialDomainQ[And@@finite,scope]||!sourceFourierInitialDomainQ[And@@continued,scope],Return[None]];
  parameters=sourceConeContinuationParameters[analyticExpressionScalarSymbols[{finite,continued}],native,scope];
  If[!FreeQ[{frequency,bases,native["BoundaryWeights"]},Alternatives@@parameters]||
      !sourceConeNativeAliasesIndependentQ[{native["Expression"],frequency,bases,
        native["BoundaryWeights"]},parameters,native["RestoreRules"]]||
      !sourceConeMeromorphicParametersQ[First[analyticConditionalData[native["Expression"]]],parameters,interior],Return[None]];
  <|"Expression"->Total[eulerMellinBarnesHomogeneousOrbit/@orbits],
    "Conditions"->pair[[2]]&&sourceHomogeneousFixedConditions[native["Conditions"],parameters],
    "RestoreRules"->native["RestoreRules"],"ConvergenceDomain"->And@@finite,"ContinuedDomain"->And@@continued,
    "AnalyticContinuation"->{"PositiveMellinOrbitWithAnAbelFourierSpectator",
      "ParameterContinuationBeforeIndependentOriginalCausalWidthLimits"}|>
 ]];
