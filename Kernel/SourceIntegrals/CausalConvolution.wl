(* Fourier closure of two compact beta densities, followed by their two
   positive Mellin coordinates. This consumes the actual nine-stratum Euler
   overlap expression, not its provenance or a source identifier.

   Write g[R,p](s)=(R^2-s^2)^p on (-R,R), nu=p+1/2, and eta=-1-r,
   where r is the power of each inverse light-cone coordinate. Poisson's
   Bessel integral and its Mellin transform give
     Int x^(-1-eta) (Sqrt[L x])^nu J_nu(Sqrt[L x]) dx
       =2^(nu-2 eta) L^eta Gamma[nu-eta]/Gamma[1+eta].
   References: DLMF 10.9.4, 10.22.43, 16.15.1.

   The remaining causal moment has numerator c^(1+eta)d^(1+eta), two
   factors of c+d, and either two factors of c, two of d, or one of each.
   All ORIGINAL widths remain independent. For fixed positive widths its
   germ is -2<Re[eta]<0. Fourier interchange is justified with exp(-delta y^2)
   in the smaller common germ
     -1/2<Re[eta]<0,
     Re[eta]<Re[nu]<Min[Re[eta]+1/4,1/2+2 Re[eta]].
   The original Gram family also requires Re[nu]>0.

   Feynman combination with a common positive real shift rho gives a
   simplex numerator (rho+i Sum[sigma_j width_j t_j])^(2 eta). In the
   continued strip 0<Re[eta]<1/2 the mixed c,d case is integrable at all
   simplex vertices. For the pure c case the grouped endpoint weight is
   (1-u)u^(-1-eta): subtract F(0), and RETAIN
     F(0) Beta[-eta,2]=-F(0)/(eta(1-eta)).
   The 2 Re[eta]-Holder bound for the numerator controls the remainder by
   C E^(2 Re[eta]) u^(2 Re[eta]), E=rho+Max[widths]. Both endpoint term and
   remainder therefore tend to zero independently of every width ratio.
   Parameter continuation precedes the width limits and specialization.
   This is a proved boundary value, not a scaleless-integral shortcut. *)
ClearAll[sourceConvolutionFunctionForm,sourceConvolutionOverlap,sourceConvolutionLinearFactor,
  sourceConvolutionChart,sourceCausalConvolutionIntegral];

sourceConvolutionFunctionForm[value_] := value/.{
  HoldPattern[KampeDeFeriet[{{a_},{b_},{c_}},{{d_},{},{}},x_,z_]] :>
    With[{parameters=Together/@{a,b,c,d},arguments=Together/@{x,z}},
      With[{pairs=Sort[Transpose[{parameters[[{2,3}]],arguments}]]},
        sourceConvolutionAppell[parameters[[1]],pairs,parameters[[4]]]]],
  Hypergeometric2F1[a_,b_,c_,x_] :>
    sourceConvolutionGauss[Sort[Together/@{a,b}],Together[c],Together[x]],
  Gamma[a_] :> Gamma[Together[a]],Power[b_,e_] :> b^Together[e]};

(* Admission against the explicit Euler-overlap family. Only the small
   dimensionless branch expressions are normalized. No integral is run or
   previous result revalidated. Equality strata are matched as well. *)
sourceConvolutionOverlap[piece:HoldPattern[Piecewise[branches_List,0]],variable_,coordinates_List] := Module[
  {radii,functions,p,abstract,template,left=Unique["overlapLeft$",{Temporary}],
   right=Unique["overlapRight$",{Temporary}],actual,expected,af,ef,scope,ratio,i},
  If[Length[branches]=!=9,Return[None]];
  radii=DeleteDuplicates@Cases[piece,Power[rad_,1/2]/;
    FreeQ[rad,variable]&&!FreeQ[rad,Alternatives@@coordinates]&&PolynomialQ[rad,coordinates]:>rad,{0,Infinity}];
  If[Length[radii]=!=2,Return[None]];
  functions=Cases[piece,HoldPattern[KampeDeFeriet[{{a_},{b_},{c_}},{{d_},{},{}},_,_]]:>{a,b,c,d},{0,Infinity}];
  If[functions==={},Return[None]];p=Together[First[First[functions]]-1];
  If[!FreeQ[p,Alternatives@@Prepend[coordinates,variable]]||
      !AllTrue[functions,Together[#[[2]]+p]===0&&Together[#[[3]]+p]===0&&
        Together[#[[4]]-2p-2]===0&],Return[None]];
  abstract=piece/.Power[base_,power_]/;MemberQ[radii,base]:>
    {left,right}[[First@FirstPosition[radii,base]]]^(2power);
  template=ibpGramIntervalOverlap[{-left,variable-right},{left,variable+right},{p,p}];
  template=With[{value=template},analyticFunctionForm[HoldComplete[value]]];
  actual=sourceConvolutionFunctionForm[abstract];expected=sourceConvolutionFunctionForm[template];
  If[Length[expected[[1]]]=!=9,Return[None]];
  scope=left>0&&right>0&&Element[variable,Reals];
  Do[
    af=Cases[actual[[1,i,1]],_sourceConvolutionAppell|_sourceConvolutionGauss,{0,Infinity}];
    ef=Cases[expected[[1,i,1]],_sourceConvolutionAppell|_sourceConvolutionGauss,{0,Infinity}];
    If[af=!=ef||!TrueQ[FullSimplify[Equivalent[actual[[1,i,2]],expected[[1,i,2]]],scope]],Return[None,Module]];
    ratio=(actual[[1,i,1]]/.{_sourceConvolutionAppell->1,_sourceConvolutionGauss->1})/
      (expected[[1,i,1]]/.{_sourceConvolutionAppell->1,_sourceConvolutionGauss->1});
    If[!TrueQ[FullSimplify[ratio==1,scope&&actual[[1,i,2]]]],Return[None,Module]],{i,9}];
  <|"RadiiSquared"->radii,"Power"->p|>
];
sourceConvolutionOverlap[___] := None;

(* The Fourier identity is linear in the overlap. Propagate that degree
   through finite sums, products and support cases; nonlinear occurrences
   and guards depending on the overlap do not belong to this form. *)
sourceConvolutionLinearFactor[expression_,overlap_] := Module[{walk,result},
  walk[value_] := Module[{parts,default},
    Which[value===overlap,{1,1},FreeQ[value,overlap],{0,value},
      Head[value]===Times,
        parts=walk/@(List@@value);
        If[MemberQ[parts,None]||Total[First/@parts]>1,None,{Total[First/@parts],Times@@(Last/@parts)}],
      Head[value]===Plus,
        parts=walk/@(List@@value);
        If[MemberQ[parts,None]||Length[DeleteDuplicates[First/@parts]]=!=1,None,
          {First[First[parts]],Total[Last/@parts]}],
      Head[value]===Piecewise&&FreeQ[value[[1,All,2]],overlap],
        parts=walk/@value[[1,All,1]];default=walk[If[Length[value]===2,value[[2]],0]];
        If[MemberQ[Append[parts,default],None]||
            !AllTrue[Append[parts,default],First[#]===1||Last[#]===0&],None,
          {1,Piecewise[Transpose[{Last/@parts,value[[1,All,2]]}],Last[default]]}],
      Head[value]===ConditionalExpression&&FreeQ[value[[2]],overlap],
        parts=walk[value[[1]]];If[parts===None,None,{First[parts],ConditionalExpression[Last[parts],value[[2]]]}],
      True,None]];
  WithCleanup[result=walk[expression],Clear[walk]];
  If[ListQ[result]&&First[result]===1,Last[result],None]
];

(* Factor the two quadratic radii into an invertible linear chart. The pole
   row space identifies the causal coordinates; support fixes their signs.
   The full support must be exactly the positive orthant. *)
sourceConvolutionChart[radii_List,bases_List,variables_List,support_,conditions_] := Module[
  {rows,rank,pairs,causal,other,factors,forms,matrix,inverse,coordinates,rules,
   region,positive,scope,coefficients,proof},
  If[!AllTrue[bases,PolynomialQ[#,variables]&&
      Together[#-(Coefficient[#,variables].variables)]===0&],Return[None]];
  rows=Coefficient[#,variables]&/@bases;rank=MatrixRank[rows];If[rank=!=2,Return[None]];
  pairs=Table[
    factors=Select[Rest[FactorList[rad]],!FreeQ[First[#],Alternatives@@variables]&];
    If[Length[factors]=!=2||!AllTrue[factors,Last[#]===1&&PolynomialQ[First[#],variables]&&
        Together[First[#]-Coefficient[First[#],variables].variables]===0&],Return[None,Module]];
    causal=Select[First/@factors,MatrixRank[Append[rows,Coefficient[#,variables]]]===rank&];
    If[Length[causal]=!=1,Return[None,Module]];
    other=First@Complement[First/@factors,causal];{other,First[causal]}, {rad,radii}];
  forms=Flatten[Transpose[pairs]];matrix=Coefficient[#,variables]&/@forms;
  If[!TrueQ[Refine[Det[matrix]!=0,conditions]],Return[None]];
  inverse=Inverse[matrix];coordinates=Table[Unique["convolutionCoordinate$",{Temporary}],4];
  positive=And@@Thread[coordinates>0];
  Do[
    rules=Thread[variables->Together/@(inverse.(signs coordinates))];
    scope=Refine[conditions/.rules,Element[coordinates,Reals]];
    region=Refine[support/.rules,scope&&Element[coordinates,Reals]];
    If[!TrueQ[Refine[region,scope&&positive]],Continue[]];
    proof=With[{v=coordinates,s=region,p=positive},Resolve[ForAll[v,Equivalent[s,p]],Reals]];
    If[!TrueQ[FullSimplify[proof,scope]],Continue[]];
    coefficients=Together/@((radii/.rules)/{coordinates[[1]]coordinates[[3]],coordinates[[2]]coordinates[[4]]});
    If[!FreeQ[coefficients,Alternatives@@coordinates]||
        !TrueQ[Refine[And@@Thread[coefficients>0],scope]],Continue[]];
    Return[<|"Coordinates"->coordinates,"Rules"->rules,"RadiusFactors"->coefficients,
      "Jacobian"->Abs[Det[inverse]],"Conditions"->scope|>,Module],
    {signs,Tuples[{-1,1},4]}];
  None
];

sourceCausalConvolutionIntegral[integral_IRDeclaredIntegral,conditions_] := Block[{$Assumptions=True},Module[
  {variables=integral[[1]],poles,native,pair,body,phases,phase,y,rest,frequency,pieces,
   overlap=None,description,scope,support,chart,coordinates,bases,markers,ratios,classes,
   stripped,terms,factors,base,power,exponents,orders,coefficient,eta,nu,
   initial={},continued={},constants={},parameters,validity,index},
  If[Length[variables]=!=5||integral[[2]]=!=ConstantArray[{-Infinity,Infinity},5]||
      Lookup[integral[[4]],"Measure",None]=!="Lebesgue"||
      FreeQ[integral[[3]],_KampeDeFeriet]||
      !FreeQ[integral[[3]],_IRDeclaredIntegral|_IROnShellDelta|_IRDelta|_DiracDelta|
        _Derivative|_IRPlusDistribution],Return[None]];
  poles=DeleteDuplicates@Cases[integral[[3]],pole:(_IRPropagatorDenominator|_IRScalarPropagatorDenominator|_IRTensor)/;
    !FreeQ[pole,IRPolePrescription[sign_]/;sign=!=0]:>pole,{0,Infinity}];
  If[poles==={},Return[None]];
  native=sourceCausalConeNative[integral[[3]],variables,poles,conditions,integral[[2]]];
  If[!AssociationQ[native],Return[native]];
  pair=analyticConditionalData[native["Expression"]];
  body=pair[[1]]/.Power[b_,e_]:>With[{base=Together[b],power=Together[e]},base^power];
  phases=DeleteDuplicates@Cases[body,Power[E,arg_]/;!FreeQ[arg,Alternatives@@variables]:>arg,{0,Infinity}];
  If[Length[phases]=!=1,Return[None]];phase=First[phases];
  y=SelectFirst[variables,PolynomialQ[phase,#]&&Exponent[phase,#]===1&&
    Together[phase-Coefficient[phase,#]#]===0&&FreeQ[Coefficient[phase,#],Alternatives@@variables]&,None];
  If[y===None,Return[None]];rest=DeleteCases[variables,y];frequency=Together[Coefficient[phase,y]/I];
  scope=native["Conditions"]&&pair[[2]]&&Element[variables,Reals];
  If[!TrueQ[Refine[Element[frequency,Reals]&&frequency!=0,scope]]||!FreeQ[native["Bases"],y],Return[None]];
  pieces=SortBy[DeleteDuplicates@Cases[body,_Piecewise,{0,Infinity}],LeafCount];
  Do[description=sourceConvolutionOverlap[piece,y,rest];
    If[AssociationQ[description],overlap=piece;Break[]],{piece,pieces}];
  If[overlap===None,Return[None]];
  stripped=sourceConvolutionLinearFactor[body,overlap];
  If[stripped===None,Return[None]];
  If[!FreeQ[stripped,_KampeDeFeriet|_AppellF1|_Hypergeometric2F1|_SrivastavaDaoust],Return[None]];
  support=analyticKernelSupport[stripped,rest,scope];
  chart=sourceConvolutionChart[description["RadiiSquared"],native["Bases"],rest,support,scope];
  If[!AssociationQ[chart],Return[chart]];
  coordinates=chart["Coordinates"];markers=native["Markers"];
  scope=chart["Conditions"]&&And@@Thread[coordinates>0];
  bases=Together/@(native["Bases"]/.chart["Rules"]);
  classes=Table[
    ratios=Together/@(base/{coordinates[[3]],coordinates[[4]],coordinates[[3]]+coordinates[[4]]});
    index=SelectFirst[Range[3],FreeQ[ratios[[#]],Alternatives@@coordinates]&&
      TrueQ[Refine[Element[ratios[[#]],Reals]&&ratios[[#]]!=0,scope]]&,None];
    If[index===None,Return[None,Module]];index,{base,bases}];
  stripped=sourceEulerPositivePowers[Refine[(stripped/Exp[phase])/.chart["Rules"],scope],coordinates,scope];
  stripped=Expand[stripped,Alternatives@@Join[coordinates,markers]];
  If[!FreeQ[stripped,y|_Piecewise|_ConditionalExpression],Return[None]];
  terms=If[Head[stripped]===Plus,List@@stripped,{stripped}];nu=Together[description["Power"]+1/2];
  Do[
    exponents=ConstantArray[0,4];orders=ConstantArray[0,3];coefficient=1;
    factors=If[Head[term]===Times,List@@term,{term}];
    Do[{base,power}=If[Head[factor]===Power,List@@factor,{factor,1}];
      Which[FreeQ[factor,Alternatives@@Join[coordinates,markers]],coefficient*=factor,
        MemberQ[coordinates,base]&&FreeQ[power,Alternatives@@Join[coordinates,markers]],
          exponents[[First@FirstPosition[coordinates,base]]]+=power,
        Head[base]===Times&&FreeQ[power,Alternatives@@Join[coordinates,markers]]&&
            AllTrue[List@@base,MemberQ[coordinates,#]&],
          Scan[(exponents[[First@FirstPosition[coordinates,#]]]+=power)&,List@@base],
        MemberQ[markers,base]&&IntegerQ[power]&&power<=0,
          orders[[classes[[First@FirstPosition[markers,base]]]]]-=power,
        True,Return[None,Module]],{factor,factors}];
    exponents=Together/@exponents;eta=Together[-1-exponents[[1]]];
    If[exponents[[3;;4]]=!={1,1}||Together[exponents[[2]]-exponents[[1]]]=!=0||
        !MemberQ[{{2,0,2},{0,2,2},{1,1,2}},orders],Return[None,Module]];
    AppendTo[initial,-1/2<Re[eta]<0&&0<Re[nu]&&Re[eta]<Re[nu]&&
      Re[nu]<Re[eta]+1/4&&Re[nu]<1/2+2Re[eta]];
    AppendTo[continued,0<Re[eta]<1/2&&0<Re[nu]&&Re[eta]<Re[nu]&&
      Re[nu]<Re[eta]+1/4&&Re[nu]<1/2+2Re[eta]];
    AppendTo[constants,coefficient],{term,terms}];
  If[!sourceFourierInitialDomainQ[And@@initial,scope]||
      !sourceFourierInitialDomainQ[And@@continued,scope],Return[None]];
  parameters=sourceConeContinuationParameters[analyticExpressionScalarSymbols[{initial,continued}],native,scope];
  If[!FreeQ[{chart["RadiusFactors"],frequency,native["BoundaryWeights"]},Alternatives@@parameters]||
      !sourceConeNativeAliasesIndependentQ[{constants,chart["RadiusFactors"],frequency},parameters,native["RestoreRules"]]||
      !AllTrue[constants,sourceConeMeromorphicParametersQ[#,parameters,scope]&],Return[None]];
  validity=FullSimplify[pair[[2]],native["Conditions"]&&Element[variables,Reals]];
  If[!FreeQ[validity,Alternatives@@variables],Return[None]];
  <|"Expression"->0,"Conditions"->validity,"RestoreRules"->native["RestoreRules"],
    "ConvergenceDomain"->And@@DeleteDuplicates[initial],"ContinuedDomain"->And@@DeleteDuplicates[continued],
    "AnalyticContinuation"->{"FiniteIntervalConvolutionFourierAbelGerm",
      "PositiveTwoCoordinateCausalMellinContinuation",
      "ParameterContinuationBeforeIndependentOriginalCausalWidthLimits"}|>
]];
