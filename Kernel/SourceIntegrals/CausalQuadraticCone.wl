(* Complete scalar Fourier integrals on a quadratic cone, not a pointwise
   prescription simplification. For phi>0, A(t)>0 and B>0, the kernel is
     C(t) phi^d y^n (A(t)phi-B y^2)^b exp(i c(t)y)
       Product_j(c_j phi+i s_j epsilon_j)^(-q_j).
   Every epsilon_j tends to zero independently. With a=d-Sum q_j,
   theta=Re(a+b)+(n+1)/2, the y absolute moment is proportional to
     |C| A^(Re b+(n+1)/2) B^(-(n+1)/2) phi^theta.
   On phi<1, dominated convergence applies when theta>-1. On phi>1,
   the prescription difference has one extra inverse phi, hence is L1 for
   theta<0. The full difference tends to zero in L1, including all cone
   corners and the t endpoints. No epsilon ratios are used.
   A second t bound, |C| A^(-Re a-1), proves full Fubini after Fourier
   Abel damping. The phi beta and y Gamma-Laplace integrals then leave a
   finite Euler interval. Only a nonempty common parameter germ is admitted;
   the resulting whole analytic family is continued without specialisation.
   Euler beta: DLMF 5.12.3; Gamma-Laplace: DLMF 5.9.1. *)
ClearAll[sourceConeEndpointTerms,sourceConeGaussUnit,sourceConeEndpointValue,
  sourceConeEndpointOffsets,sourceConeFactorDensity,sourceConeGramPowers,sourceConePowerDensityQ,
  sourceCausalConePole,sourceConeMeromorphicParametersQ,sourceConeMeromorphicParameterFormQ,
  sourceConeContinuationParameters,sourceConeNativeAliasesIndependentQ,
  sourceCausalConeNative,sourceCausalQuadraticConeIntegral,sourceCausalQuadraticConeForm];

(* Extract only factors already shared by the finite summands. Factoring
   the entire analytic density as one rational function would combine and
   expand large special-function coefficients just to expose its support. *)
sourceConeFactorDensity[expression_Times] := Times@@(sourceConeFactorDensity/@List@@expression);
sourceConeFactorDensity[expression_Plus] := Module[{terms,factors,common},
  terms=sourceConeFactorDensity/@List@@expression;
  factors=If[Head[#]===Times,List@@#,{#}]&/@terms;
  common=Fold[Intersection,factors];
  If[common==={},Return[Total[terms]]];
  (Times@@common) Total[Times@@Fold[loopScalarRemoveFactorOnce,#,common]&/@factors]
];
sourceConeFactorDensity[expression_] := expression;

(* A positive Gram scale may be exposed only after rational principal
   powers have been separated. Use the same cone on both sides of that
   normalization; the marker keeps its full noninteger power intact. *)
sourceConeGramPowers[expression_,gram_,marker_,variables_List,transverse_List,conditions_] :=
  expression/.Power[g_,exponent_]/;FreeQ[exponent,Alternatives@@variables]&&
      FreeQ[Together[g/gram],Alternatives@@transverse]&&
      TrueQ[Refine[Together[g/gram]>0,conditions]]:>
        Together[g/gram]^exponent marker^exponent;

(* The cone moments act on algebraic powers of the radial and Fourier
   coordinates. Functions of only the Euler coordinates stay coefficients.
   Classify this shape before distributing its finite algebraic sums. *)
sourceConePowerDensityQ[expression_,dependent_] := If[FreeQ[expression,dependent],True,
  AtomQ[expression] || MemberQ[{Plus,Times,Power},Head[expression]]&&
    AllTrue[List@@expression,sourceConePowerDensityQ[#,dependent]&]];

(* Only the exponent parameters continue; geometric bases stay in their
   fixed branch cell. This grammar excludes Abs/Re/sign or branch choices
   of those parameters, even if an initial real-domain Refine hid them. *)
sourceConeContinuationParameters[parameters_List,native_Association,conditions_] := Module[{clauses,dependencies},
  clauses=analyticConditionList[conditions/.Element[values:(_List|_Alternatives),set_]:>
    And@@(Element[#,set]&/@(List@@values))];
  dependencies=Join[analyticExpressionScalarSymbols/@clauses,
    (Union[{First[#]},analyticExpressionScalarSymbols[Last[#]]]&/@native["RestoreRules"])];
  FixedPoint[Function[current,Union[current,Flatten[Select[dependencies,!DisjointQ[#,current]&]]]],parameters]
];

(* Native invariant aliases are fixed spectators only when their mathematical
   operands are independent of the continued parameters. Space declarations
   do not turn a fixed invariant into a function of dimensional metadata. *)
sourceConeNativeAliasesIndependentQ[expression_,parameters_List,rules_List] :=
  AllTrue[Select[rules,!FreeQ[expression,First[#]]&],
    DisjointQ[analyticExpressionScalarSymbols[Last[#]],parameters]&];

sourceConeMeromorphicParametersQ[expression_,parameters_List,conditions_] :=
  !AnyTrue[DeleteDuplicates@Cases[expression,Gamma[arg_]:>arg,{0,Infinity}],
    TrueQ[Refine[Element[#,Integers]&&#<=0,conditions]]&]&&
  sourceConeMeromorphicParameterFormQ[expression,parameters,conditions];

sourceConeMeromorphicParameterFormQ[expression_,parameters_List,conditions_] := Which[
  !FreeQ[expression,Indeterminate|_DirectedInfinity],False,
  FreeQ[expression,Alternatives@@parameters],True,
  AtomQ[expression],MemberQ[parameters,expression],
  MemberQ[{Plus,Times},Head[expression]],
    AllTrue[List@@expression,sourceConeMeromorphicParameterFormQ[#,parameters,conditions]&],
  Head[expression]===Power,
    If[FreeQ[First[expression],Alternatives@@parameters],
      !TrueQ[Refine[First[expression]==0,conditions]]&&PolynomialQ[Last[expression],parameters],
      IntegerQ[Last[expression]]&&sourceConeMeromorphicParameterFormQ[First[expression],parameters,conditions]],
  Head[expression]===Gamma,PolynomialQ[First[expression],parameters],
  True,False];

sourceConeGaussUnit[function:(Hypergeometric2F1|Hypergeometric2F1Regularized)[a_,b_,c_,z_],x_] :=
 Module[{head=Head[function],factor},Which[
  Together[z-x]===0||Together[z-(1-x)]===0,function,
  Together[z+x/(1-x)]===0,(1-x)^a head[a,c-b,c,x],
  Together[z+(1-x)/x]===0,x^a head[a,c-b,c,1-x],
  Together[z-1/x]===0||Together[z-1/(1-x)]===0,
    If[IntegerQ[Together[a-b]],function,With[{u=If[Together[z-1/x]===0,x,1-x]},
      factor=If[head===Hypergeometric2F1,Gamma[c],1];
      (-1)^(-a)u^a factor Gamma[b-a]/(Gamma[b]Gamma[c-a])*
        Hypergeometric2F1[a,1+a-c,1+a-b,u]+
      (-1)^(-b)u^b factor Gamma[a-b]/(Gamma[a]Gamma[c-b])*
        Hypergeometric2F1[b,1+b-c,1+b-a,u]]],
  True,function]];

sourceConeEndpointOffsets[record_Association] := If[record["Gauss"]===None,{{0},{0}},
  With[{function=record["Gauss"]},
    If[record["GaussSide"]===1,{{0},{0,function[[3]]-function[[1]]-function[[2]]}},
      {{0,function[[3]]-function[[1]]-function[[2]]},{0}}]]];

sourceConeEndpointValue[record_Association] := Module[
  {A=record["LeftPower"]+1,B=record["RightPower"]+1,function=record["Gauss"],weight},
  If[function===None,Return[record["Coefficient"]Gamma[A]Gamma[B]/Gamma[A+B]]];
  weight=If[record["GaussSide"]===1,A,B];
  record["Coefficient"]Gamma[A]Gamma[B]/Gamma[A+B]*
    If[Head[function]===Hypergeometric2F1Regularized,1/Gamma[function[[3]]],1]*
    HypergeometricPFQ[{function[[1]],function[[2]],weight},{function[[3]],A+B},1]
 ];

sourceConeEndpointTerms[expression_,variable_,lower_,upper_,conditions_] := Module[
  {x=Unique["EFTrix`Private`coneEuler$",{Temporary}],
   endpoint=Unique["EFTrix`Private`coneEndpoint$",{Temporary}],
   kernel,terms,factors,coefficient,left,right,base,power,gauss,side,records={}},
  kernel=sourceEulerPositivePowers[
    Factor[expression/.variable->lower+(upper-lower)x],{x},
    conditions&&Element[x,Reals]&&0<x<1];
  kernel=kernel/.function:(_Hypergeometric2F1|_Hypergeometric2F1Regularized):>
    sourceConeGaussUnit[function,x];
  kernel=kernel/.(1-x)->endpoint;
  kernel=kernel/.Power[base_,power_Integer?Positive]/;
      !FreeQ[base,x]&&PolynomialQ[base,x]:>Expand[base^power];
  terms=List@@If[Head[Expand[kernel]]===Plus,Expand[kernel],{Expand[kernel]}];
  Do[
    coefficient=1;left=0;right=0;gauss=None;side=0;
    factors=If[Head[term]===Times,List@@term,{term}];
    Do[
      {base,power}=If[Head[factor]===Power,List@@factor,{factor,1}];
      Which[
        FreeQ[factor,x|endpoint],coefficient*=factor,
        base===x&&FreeQ[power,x|endpoint],left+=power,
        base===endpoint&&FreeQ[power,x|endpoint],right+=power,
        MatchQ[factor,_Hypergeometric2F1|_Hypergeometric2F1Regularized]&&gauss===None&&
          FreeQ[Take[List@@factor,3],x|endpoint]&&MemberQ[{x,endpoint},factor[[4]]],
            gauss=factor;side=If[factor[[4]]===x,1,2],
        True,Return[None,Module]],{factor,factors}];
    AppendTo[records,<|"Coefficient"->coefficient,
      "LeftPower"->Together[left],"RightPower"->Together[right],
      "Gauss"->gauss,"GaussSide"->side|>],{term,terms}];
  records
];

sourceCausalConePole[pole:IRPropagatorDenominator[_,_,order_Integer,
    IRPolePrescription[sign:1|-1]]] := Module[{base},
  base=ReduceLorentzAlgebraIR[loopScalarDenominatorIRPolynomial[ReplacePart[pole,3->1]]];
  If[FailureQ[base],Return[base]];
  <|"Base"->base,"Order"->order,"Prescription"->sign,"BoundaryWeight"->1|>
];
sourceCausalConePole[pole_] := sourceEndpointBoundaryFactor[pole];

sourceCausalConeNative[expression_,variables_List,poles_List,conditions_,domains_List] := Module[
  {data,markers,tags,encoded,native,pair},
  data=sourceCausalConePole/@poles;
  If[AnyTrue[data,FailureQ],Return[SelectFirst[data,FailureQ]]];
  If[!AllTrue[data,AssociationQ] || !AllTrue[Lookup[data,"BoundaryWeight"],
      FreeQ[#,Alternatives@@variables]&&
        TrueQ[Refine[wolframScalarNative[#]>0,conditions]]&],Return[None]];
  markers=Table[Unique["EFTrix`Private`conePole$",{Temporary}],Length[poles]];
  tags=Table[Unique["EFTrix`Private`coneBase$",{Temporary}],Length[poles]];
  encoded=canonicalizeIRSum[Prepend[
    MapThread[canonicalizeIRProduct[{IRScalar[#1],#2}]&,{tags,Lookup[data,"Base"]}],
    expression/.Thread[poles->MapThread[IRPower[IRScalar[#1],-#2]&,
      {markers,Lookup[data,"Order"]}]]]];
  native=wolframScalarIntegralData[encoded,variables,conditions,domains];
  If[!AssociationQ[native],Return[native]];
  pair=analyticConditionalData[native["Expression"]];
  Join[native,<|"Expression"->ConditionalExpression[
      First[pair]/.Thread[tags->0],Last[pair]],
    "Bases"->(Coefficient[First[pair],#]&/@tags),"Markers"->markers,
    "BoundaryWeights"->(wolframScalarNative/@Lookup[data,"BoundaryWeight"])|>]
];

sourceCausalQuadraticConeIntegral[original_IRDeclaredIntegral,conditions_] :=
 Block[{$Assumptions=True},Module[{properties,variables,integral,poles,native},
  properties=original[[4]];
  If[Lookup[properties,"Measure",None]=!="Lebesgue" || !MemberQ[{3,4},Length[original[[1]]]] ||
      original[[2]]=!=ConstantArray[{-Infinity,Infinity},Length[original[[1]]]] ||
      !FreeQ[original[[3]],_IRDeclaredIntegral|_IROnShellDelta|_IRDelta|_DiracDelta|
        _Derivative|_IRPlusDistribution],Return[None]];
  variables=Table[Unique["EFTrix`Private`coneCoordinate$",{Temporary}],Length[original[[1]]]];
  integral=integralRenameDeclared[original,variables];
  poles=DeleteDuplicates@Cases[integral[[3]],
    pole:(_IRPropagatorDenominator|_IRScalarPropagatorDenominator|_IRTensor)/;
      !FreeQ[pole,IRPolePrescription[s_]/;s=!=0]:>pole,{0,Infinity}];
  If[poles==={},Return[None]];
  native=sourceCausalConeNative[integral[[3]],variables,poles,conditions,integral[[2]]];
  If[!AssociationQ[native],Return[native]];
  sourceCausalQuadraticConeForm[native,variables]
 ]];

sourceCausalQuadraticConeForm[input_Association,coordinates_List] :=
 Block[{$Assumptions=True},Module[
   {variables=coordinates,native=input,kernel,scope,bases,markers,
   phi,other,y,t,euler,extra,phases,phase,frequency,positive,gramCandidates,gram,
   quadratic,B,curvature,center,height,lower,upper,interior,factors,thetas,commonThetas,
   ratios,gramMarker=Unique["EFTrix`Private`coneGram$",{Temporary}],body,
   terms,coefficient,d,n,b,polePowers,base,power,index,a,alpha,theta,
   endpointRecords,closedRecords,boundRecords,closedEuler,convergence={},values={},valid,
   frequencyScope,relevant,margin=Unique["EFTrix`Private`coneMargin$",{Temporary}],
   separated,sign,value,ratio,record,domain,differenceDomain,limitDomain,parameters,continued={}},
  If[!MemberQ[{3,4},Length[variables]],Return[None]];
  kernel=analyticIntegralKernel[native["Expression"],variables,native["Domains"],native["Conditions"]];
  If[!ListQ[kernel],Return[kernel]];
  scope=native["Conditions"]&&kernel[[2]];
  bases=native["Bases"];markers=native["Markers"];
  phi=SelectFirst[variables,Function[coordinate,
    AllTrue[bases,PolynomialQ[#,coordinate]&&Exponent[#,coordinate]===1&&
      Together[#/.coordinate->0]===0&&
      FreeQ[Coefficient[#,coordinate],Alternatives@@variables]&&
      TrueQ[Refine[Element[Coefficient[#,coordinate],Reals]&&
        Coefficient[#,coordinate]!=0,scope]]&]],None];
  If[phi===None,Return[None]];
  other=DeleteCases[variables,phi];
  phases=DeleteDuplicates@Cases[kernel[[1]],Power[E,arg_]/;
    !FreeQ[arg,Alternatives@@variables]:>arg,{0,Infinity}];
  If[Length[phases]=!=1 || !FreeQ[First[phases],phi],Return[None]];
  y=SelectFirst[other,PolynomialQ[First[phases],#]&&Exponent[First[phases],#]===1&,None];
  If[y===None,Return[None]];euler=DeleteCases[other,y];
  (* Radial/Fourier-dependent special functions are outside this power
     moment identity. Decide that before normalizing their large density;
     functions of the remaining Euler coordinates still stay coefficients. *)
  If[!FreeQ[kernel[[1]],function:(_Hypergeometric2F1|_Hypergeometric2F1Regularized|
      _HypergeometricPFQ|_AppellF1|_KampeDeFeriet|_SrivastavaDaoust|_GammaNormalizedMeijerG|_MeijerG)/;
      !FreeQ[function,phi|y]],Return[None]];
  (* The entire actual kernel must vanish in the other open phi sector. *)
  If[!TrueQ[Refine[kernel[[1]]==0,scope&&Element[variables,Reals]&&phi<0]],Return[None]];
  phase=Together[Coefficient[First[phases],y] y];frequency=Together[Coefficient[phase,y]/I];
  positive=sourceConeFactorDensity[Refine[kernel[[1]],scope&&Element[variables,Reals]&&phi>0]];
  positive=positive/.piece:HoldPattern[Piecewise[{{density_,guard_}},0]]:>
    Module[{clauses=analyticConditionList[guard],arguments},
      If[!AllTrue[clauses,MatchQ[#,Greater[_,_]|Less[_,_]]&],Return[piece,Module]];
      arguments=clauses/.{Greater[left_,right_]:>left-right,Less[left_,right_]:>right-left};
      arguments=sourceEulerSupportArguments[arguments,variables,scope];
      If[TrueQ[Refine[Element[arguments,Reals],scope&&Element[variables,Reals]&&phi>0]],
        density Times@@(HeavisideTheta/@arguments),piece]];
  positive=sourceConeFactorDensity[positive];
  commonThetas=Cases[If[Head[positive]===Times,List@@positive,{positive}],_HeavisideTheta];
  If[commonThetas=!={},
    positive=(positive/.Thread[commonThetas->1])Times@@(HeavisideTheta/@
      sourceEulerSupportArguments[Flatten[List@@#&/@commonThetas],variables,
        scope&&Element[variables,Reals]&&phi>0])];
  (* The support still names the cone when an integer Gram power has
     already been expanded in the density. No global factorization is
     needed to recover that geometric candidate. *)
  gramCandidates=Join[Cases[positive,Power[g_,exponent_]/;
      FreeQ[exponent,Alternatives@@variables]:>g,{0,Infinity}],
    Flatten[Cases[positive,theta_HeavisideTheta:>List@@theta,{0,Infinity}],1]];
  gramCandidates=DeleteDuplicates@Flatten[
    With[{p=Numerator[Together[#]]},{p,-p}]&/@gramCandidates,1];
  gramCandidates=Select[gramCandidates,PolynomialQ[#,variables]&&
    Exponent[#,phi]===1&&Exponent[#,y]===2&&Together[Coefficient[#,y]]===0&&
    Together[#/.{phi->0,y->0}]===0&];
  gram=SelectFirst[gramCandidates,Function[g,
    quadratic=Together[Coefficient[g,phi]];B=Together[-Coefficient[g,y,2]];
    t=SelectFirst[euler,FreeQ[quadratic,Alternatives@@DeleteCases[euler,#]]&&
      PolynomialQ[quadratic,#]&&Exponent[quadratic,#]===2&,None];
    t=!=None&&FreeQ[B,Alternatives@@variables]&&
      TrueQ[Refine[Element[Join[{B},Last/@CoefficientRules[quadratic,{t}]],Reals]&&
        B>0&&Coefficient[quadratic,t,2]<0,scope]]],None];
  If[gram===None,Return[None]];
  positive=positive/.HeavisideTheta[argument_]/;
    FreeQ[Together[argument/gram],Alternatives@@variables]&&
      TrueQ[Refine[Together[argument/gram]>0,scope]]:>HeavisideTheta[gram];
  positive=positive/.Power[theta_HeavisideTheta,order_Integer?Positive]:>theta;
  quadratic=Together[Coefficient[gram,phi]];B=Together[-Coefficient[gram,y,2]];
  If[Together[gram-quadratic phi+B y^2]=!=0,Return[None]];
  curvature=-Coefficient[quadratic,t,2];center=Together[Coefficient[quadratic,t]/(2curvature)];
  height=Factor[quadratic/.t->center];
  If[!TrueQ[Refine[height>0,scope]],Return[None]];
  {lower,upper}=Refine[center+{-1,1}Sqrt[height/curvature],scope];
  extra=DeleteCases[euler,t];
  If[extra=!={}&&!TrueQ[Refine[lower==0,scope]],Return[None]];
  interior=scope&&Element[variables,Reals]&&phi>0&&lower<t<upper&&gram>0&&
    If[extra==={},True,0<First[extra]<upper-t];
  sign=sourceEulerRealSign[frequency,scope&&Element[t,Reals]&&lower<t<upper];
  If[sign===0,Return[None]];
  relevant=analyticExpressionScalarSymbols[{frequency,lower,upper}];
  frequencyScope=And@@Select[analyticConditionList[scope],
    analyticExpressionScalarSymbols[#]==={}||
      !DisjointQ[analyticExpressionScalarSymbols[#],relevant]&];
  separated=With[{coordinate=t,c=frequency,l=lower,u=upper,m=margin,s=frequencyScope},
    Resolve[Exists[m,m>0&&ForAll[coordinate,
      Implies[s&&l<coordinate<u,c^2>=m]]],Reals]];
  If[!TrueQ[FullSimplify[separated,Assumptions->frequencyScope]],Return[None]];
  thetas=DeleteDuplicates@Cases[positive,_HeavisideTheta,{0,Infinity}];
  If[!AllTrue[Flatten[List@@#&/@thetas],
      TrueQ[Refine[Factor[Together[#/gram]]>0,interior]]||
        TrueQ[FullSimplify[Factor[Together[#]]>0,Assumptions->interior]]&],Return[None]];
  If[extra=!={}&&!AllTrue[{First[extra]<0,First[extra]>upper-t},
      TrueQ[Refine[positive==0,
        scope&&Element[variables,Reals]&&phi>0&&gram>0&&lower<t<upper&&#]]&],Return[None]];
  If[!TrueQ[(positive/.HeavisideTheta[gram]->0)==0],Return[None]];
  body=Refine[positive/.Thread[thetas->1],interior];
  (* Preserve the exact positive scale of every occurrence of the Gram
     power before factoring principal powers of phi and interval endpoints. *)
  body=sourceConeGramPowers[body,gram,gramMarker,variables,{phi,y},interior];
  body=sourceConeGramPowers[
    sourceEulerPositivePowers[sourceConeFactorDensity[body/Exp[phase]],variables,
      interior&&Element[gramMarker,Reals]&&gramMarker>0],
    gram,gramMarker,variables,{phi,y},interior];
  (* Refine may recombine a positive scalar scale with the marker inside
     one principal power. Separate that scale for the moment classifier. *)
  body=sourceConeGramPowers[body,gramMarker,gramMarker,variables,
    {phi,y,gramMarker},interior&&Element[gramMarker,Reals]&&gramMarker>0];
  If[!sourceConePowerDensityQ[body,Alternatives@@Join[{phi,y,gramMarker},markers]],Return[None]];
  terms=If[Head[Expand[body]]===Plus,List@@Expand[body],{Expand[body]}];
  Do[
    coefficient=1;d=0;n=0;b=0;polePowers=ConstantArray[0,Length[markers]];
    factors=If[Head[term]===Times,List@@term,{term}];
    Do[
      {base,power}=If[Head[factor]===Power,List@@factor,{factor,1}];
      Which[
        FreeQ[factor,Alternatives@@Join[{phi,y,gramMarker},markers]],coefficient*=factor,
        base===phi&&FreeQ[power,Alternatives@@Join[variables,{gramMarker},markers]],d+=power,
        base===y&&IntegerQ[power]&&power>=0,n+=power,
        base===gramMarker&&FreeQ[power,Alternatives@@Join[variables,{gramMarker},markers]],b+=power,
        MemberQ[markers,base]&&IntegerQ[power]&&power<=0,
          index=First@FirstPosition[markers,base];polePowers[[index]]+=power,
        True,Return[None,Module]],{factor,factors}];
    a=Together[d+Total[polePowers]];b=Together[b];
    coefficient*=Times@@MapThread[#1^#2&,
      {Coefficient[#,phi]&/@bases,polePowers}];
    theta=Re[a+b]+(n+1)/2;alpha=Together[2(a+b)+n+3];
    domain=Re[b]>-1&&-1<theta<0&&Re[a+b]<-1;
    differenceDomain=domain;
    If[extra==={},
      endpointRecords=sourceConeEndpointTerms[coefficient,t,lower,upper,scope];
      If[!ListQ[endpointRecords],Return[None,Module]];
      differenceDomain=differenceDomain&&And@@Flatten[Map[Function[record,Join[
        (Re[record["LeftPower"]+#+b]+(n+3)/2>0&/@First[sourceConeEndpointOffsets[record]]),
        (Re[record["RightPower"]+#+b]+(n+3)/2>0&/@Last[sourceConeEndpointOffsets[record]])]],endpointRecords]];
      domain=domain&&And@@Flatten[Map[Function[record,Join[
        ({Re[record["LeftPower"]+#+b]+(n+3)/2>0,
          Re[record["LeftPower"]+#-a]>0}&/@First[sourceConeEndpointOffsets[record]]),
        ({Re[record["RightPower"]+#+b]+(n+3)/2>0,
          Re[record["RightPower"]+#-a]>0}&/@Last[sourceConeEndpointOffsets[record]])]],endpointRecords]];
      closedRecords=sourceConeEndpointTerms[
        coefficient quadratic^(-a-1) (sign frequency)^(-alpha),t,lower,upper,scope];
      If[!ListQ[closedRecords],Return[None,Module]];
      domain=domain&&And@@Flatten[Map[Function[record,Join[
        (Re[record["LeftPower"]+#]>-1&/@First[sourceConeEndpointOffsets[record]]),
        (Re[record["RightPower"]+#]>-1&/@Last[sourceConeEndpointOffsets[record]])]],closedRecords]];
      closedEuler=(upper-lower)Total[sourceConeEndpointValue/@closedRecords],
      boundRecords=sourceEulerSimplexRecords[
        coefficient quadratic^(b+(n+1)/2),{t,First[extra]},upper,scope];
      If[!ListQ[boundRecords],Return[None,Module]];
      domain=domain&&And@@(sourceEulerSimplexDomain/@boundRecords);
      boundRecords=sourceEulerSimplexRecords[coefficient quadratic^(-a-1),
        {t,First[extra]},upper,scope];
      If[!ListQ[boundRecords],Return[None,Module]];
      domain=domain&&And@@(sourceEulerSimplexDomain/@boundRecords);
      closedRecords=sourceEulerSimplexRecords[
        coefficient quadratic^(-a-1)(sign frequency)^(-alpha),
        {t,First[extra]},upper,scope];
      If[!ListQ[closedRecords],Return[None,Module]];
      domain=domain&&And@@(sourceEulerSimplexDomain/@closedRecords);
      closedEuler=Total[sourceEulerSimplexValue[#,upper]&/@closedRecords]];
    AppendTo[convergence,domain];
    (* On the old common germ, F_epsilon = F_Gamma + D_epsilon. The
       absolute difference is bounded by the y moment times
       Sum_j integral_0^infinity phi^theta Min[2,delta_j/phi] dphi,
       hence by const Sum_j delta_j^(theta+1). It only needs the first
       endpoint bound above. When the closed Euler factor is a Gamma
       family, this identity continues the SAME finite-width family to
       that larger difference domain before taking all independent limits.
       Geometry and frequency remain in the same fixed real branch cell. *)
    limitDomain=domain;
    If[extra==={}&&AllTrue[closedRecords,#["Gauss"]===None&],
      parameters=sourceConeContinuationParameters[analyticExpressionScalarSymbols[{a,b,
        Lookup[endpointRecords,"LeftPower"],Lookup[endpointRecords,"RightPower"]}],native,scope];
      If[FreeQ[{quadratic,B,frequency,bases,native["BoundaryWeights"]},Alternatives@@parameters]&&
          sourceConeNativeAliasesIndependentQ[{native["Expression"],quadratic,B,frequency,bases,
            native["BoundaryWeights"]},parameters,native["RestoreRules"]]&&
          sourceConeMeromorphicParametersQ[First[analyticConditionalData[native["Expression"]]],parameters,interior],
        limitDomain=differenceDomain]];
    AppendTo[continued,limitDomain];
    value=B^(a+b+1)Gamma[b+1]Gamma[-a-b-1]/Gamma[-a] *
      Gamma[alpha]((-I sign)^(-alpha)+(-1)^n(I sign)^(-alpha))*closedEuler;
    AppendTo[values,value],{term,DeleteCases[terms,0]}];
  convergence=And@@convergence;
  If[!sourceFourierInitialDomainQ[convergence,scope],Return[None]];
  valid=kernel[[2]];
  <|"Expression"->Total[values],"Conditions"->valid,
    "RestoreRules"->native["RestoreRules"],"ConvergenceDomain"->convergence,
    "ContinuedDomain"->And@@continued,
    "AnalyticContinuation"->{
      "UniformIndependentOriginalPrescriptionLimitOnTheCompleteQuadraticCone",
      "JointMeromorphicContinuationOfTheQuadraticConeEulerFourierIntegral"}|>
 ]];
