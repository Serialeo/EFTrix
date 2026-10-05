(* A compact two-fraction cone with a Dirichlet-sphere density.  The Fourier
   coordinate is y, A=L a(1-a/Q), and y^2<A phi.  For an even density phi^h,
   y=+/-Sqrt[A phi(1-r)] and alpha=2h+3 give the complete Fourier moment
     2 Gamma[alpha] Cos[Pi alpha/2] Abs[f]^(-alpha) A^((1-alpha)/2)
       r^(B-1) (1-r)^(-(1+alpha)/2).
   The initial Abel germ is 0<Re[alpha]<1.  A normalized T~Beta(A0,B-A0)
   then combines with r~Beta(B,(1-alpha)/2): R=r T has the normalized
   Beta(A0,B+(1-alpha)/2-A0) law.  Its Beta normalization is retained.

   The admitted sphere factors, including their common angular coordinate,
   are P1=z(1-R)+x(1-z)R-2 Sqrt[H] U and
       P2=(1-z)(1-R)+xzR+2 Sqrt[H] U,
   H=xz(1-z)R(1-R). Both lie in [0,1], with P1+P2>=x.
   Recentring at 1 gives a genuine uniform small-argument germ on the cube,
   unlike expanding the original unbounded arguments proportional to 1/z.
   Each scalar monomial and angular pair is an explicit column of the
   normalized Srivastava-Daoust array below. There is no residual integral.

   For 0<nu<1/4, R~Beta(nu+j,1-nu), j>=0, and sphere parameter nu+p,
   the single p=1,2 factors and the paired p=1 factors are bounded after
   angular/R integration by K x^-3 z^-3 (1-z)^-3.  The complementary sums
   s1=1-(1-x)z and s2=1-(1-x)(1-z) are >=x. Thus alphaX>3+q1+q2,
   betaX>0, alphaZ>3, betaZ>3 is a sufficient common endpoint germ.
   Positive original denominator bases give |P+i epsilon w|^-p<=P^-p;
   this germ permits all original independent boundary limits. Continuing
   this same family retains the inherited fixed geometric branch cell. *)
ClearAll[sourceCompactSphereMoment,sourceCompactRationalRecords,
  sourceCompactSphereFunction,sourceCompactCoefficientForm,sourceCompactCommonPowers,
  sourceCompactSphereChart,sourceCausalCompactSphereIntegral,sourceCompactSphereForm];

sourceCompactSphereMoment[weights_List,powers_List,sphere_] := Module[
  {columns={},active,scalar,slopes,indices,angular,upper,lower},
  scalar={{{0,0,1,0,1,0},{0,0,0,1,0,1},{0,1,0,1,1,0}},
    {{0,0,0,1,1,0},{0,0,1,0,0,1},{0,1,1,0,1,0}},
    {{0,1,1,0,0,0}},{{0,1,0,1,0,0}}};
  active=Select[Range[4],powers[[#]]=!=0&];
  Do[Do[AppendTo[columns,{UnitVector[4,j],index,0,1}],{index,scalar[[j]]}],{j,active}];
  Do[If[powers[[j]]=!=0&&powers[[k]]=!=0,
    AppendTo[columns,{UnitVector[4,j]+UnitVector[4,k],{1,0,1,1,1,1},1,If[j===k,1,-2]}]],
    {j,2},{k,j,2}];
  If[columns==={},Return[Beta@@weights[[1]] * Beta@@weights[[2]]]];
  slopes=Transpose[columns[[All,1]]];indices=Transpose[columns[[All,2]]];angular=columns[[All,3]];
  upper=Join[MapThread[List,{powers,slopes}],MapThread[List,{Flatten[weights],indices}]];
  lower=Join[Table[{Total[weights[[j]]],indices[[2j-1]]+indices[[2j]]},{j,3}],{{sphere,angular}}];
  upper=Select[upper,Function[row,AnyTrue[Last[row],#=!=0&]]];
  lower=Select[lower,Function[row,AnyTrue[Last[row],#=!=0&]]];
  Beta@@weights[[1]] * Beta@@weights[[2]] *
    SrivastavaDaoust[upper,lower,columns[[All,4]],{ConstantArray[0,Length[active]],slopes[[active]]}]
];

(* Numerators are finite polynomials; only the small coordinate denominator
   is factored. Spectator special functions never enter this algebra. *)
sourceCompactRationalRecords[coefficient_,coordinates:{x_,z_}] := Module[
  {rational=Together[coefficient],numerator,denominator,bases,powers=ConstantArray[0,6],
   constant=1,ratio,position,records},
  bases={x,1-x,z,1-z,1-(1-x)z,1-(1-x)(1-z)};
  numerator=Numerator[rational];denominator=FactorList[Denominator[rational]];
  Do[If[FreeQ[First[factor],x|z],constant*=First[factor]^Last[factor];Continue[]];
    position=SelectFirst[Range[6],FreeQ[ratio=Together[First[factor]/bases[[#]]],x|z]&,None];
    If[position===None,Return[None,Module]];
    constant*=Together[First[factor]/bases[[position]]]^Last[factor];
    powers[[position]]+=Last[factor],{factor,denominator}];
  If[!PolynomialQ[numerator,coordinates],Return[None]];
  records=polynomialCoordinateCoefficients[numerator,coordinates];
  Map[<|"Coefficient"->Last[#]/constant,
    "Powers"->(-powers+{First[#][[1]],0,First[#][[2]],0,0,0})|>&,records]
];

sourceCompactSphereFunction[function_SrivastavaDaoust,x_,z_,r_,scope_] := Module[
  {upper=function[[1]],lower=function[[2]],arguments=Together/@function[[3]],
   boundary=FullSimplify[function[[4]],scope],left,right,powers,a,b,c},
  left={r*(1-x*(1-z)/z),-r^2*x*(1-z)/z,r*x*(1-z)/z};
  right={r*(1-x*z/(1-z)),-r^2*x*z/(1-z),r*x*z/(1-z)};
  Which[
    Dimensions[upper]==={2,2}&&Dimensions[lower]==={2,2}&&Length[arguments]===3,
      If[(Last/@upper)=!={{1,2,2},{1,2,1}}||(Last/@lower)=!={{1,2,1},{0,1,1}}||
          !MatchQ[boundary,{{1|-1},{{1,2,2}}}],Return[None]];
      powers=Which[AllTrue[Together/@(arguments-left),#===0&],{upper[[1,1]],0},
        AllTrue[Together/@(arguments-right),#===0&],{0,upper[[1,1]]},True,Return[None]];
      {a,b,c}={upper[[2,1]],lower[[1,1]],lower[[2,1]]},
    Dimensions[upper]==={3,2}&&Dimensions[lower]==={2,2}&&Length[arguments]===8,
      If[(Last/@upper)=!={{1,0,2,2,1,1,0,0},{0,1,0,0,1,1,2,2},{1,1,2,1,2,1,2,1}}||
          (Last/@lower)=!={{1,1,2,1,2,1,2,1},{0,0,1,1,1,1,1,1}}||
          !MatchQ[boundary,{{1|-1,1|-1},{{1,0,2,2,1,1,0,0},{0,1,0,0,1,1,2,2}}}]||
          !AllTrue[Together/@(arguments-Join[right[[{1}]],left[[{1}]],right[[{2,3}]],
            {2r^2*x,-2r*x},left[[{2,3}]]]),#===0&],Return[None]];
      powers={upper[[2,1]],upper[[1,1]]};{a,b,c}={upper[[3,1]],lower[[1,1]],lower[[2,1]]},
    True,Return[None]];
  If[!MemberQ[{{1,0},{0,1},{2,0},{0,2},{1,1}},powers]||
      !FreeQ[{a,b,c},x|z|r],Return[None]];
  <|"Powers"->powers,"A"->Together[a],"B"->Together[b],"C"->Together[c],
    "Nu"->Together[c-Max[powers]]|>
];
sourceCompactSphereFunction[___] := None;

(* Exact Gamma recurrences and positive constant powers are encoded before
   rational coefficient algebra. This avoids treating 2^(d+1) and 2^d as
   unrelated atoms, without expanding any coordinate-dependent function. *)
sourceCompactCoefficientForm[expression_,coordinates_List,scope_] := Module[
  {value=expression,gammas,parameters,groups,rules={},base,offset,powers,parts,
   factors,exponent,aliases=<||>,restore={},tag,key,denominator,encode},
  value=value/.Gamma[a_]:>Gamma[Together[a]];
  gammas=DeleteDuplicates@Cases[value,Gamma[a_]:>a,{0,Infinity}];
  parameters=analyticExpressionScalarSymbols[gammas];
  groups=GatherBy[gammas,Function[a,{Coefficient[a,#]&/@parameters,
    With[{c=a/.Thread[parameters->0]},If[MatchQ[c,_Integer|_Rational],Mod[c,1],c]]}]];
  Do[base=First@SortBy[group,(#/.Thread[parameters->0])&];
    Do[offset=Together[a-base];If[IntegerQ[offset],AppendTo[rules,Gamma[a]->Gamma[base]Pochhammer[base,offset]]],
      {a,group}],{group,groups}];
  value=value/.rules;
  powers=DeleteDuplicates@Cases[value,p:Power[b_,e_]/;FreeQ[b,Alternatives@@coordinates]&&
    !IntegerQ[e]&&TrueQ[Refine[b>0,scope]]:>p,{0,Infinity}];
  parameters=analyticExpressionScalarSymbols[Last/@powers];
  denominator=LCM@@Join[{1},Denominator/@Cases[Last/@powers,_Rational,{0,Infinity}]];
  encode[b_,e_] := Module[{monomials,result=1,primitive,weight},
    If[!PolynomialQ[e,parameters],Return[b^e]];
    monomials=polynomialCoordinateCoefficients[e,parameters];
    Do[primitive=Times@@MapThread[Power,{parameters,First[monomial]}];weight=Last[monomial];
      If[primitive===1,result*=b^weight;Continue[]];
      If[!IntegerQ[denominator*weight],Return[b^e,Module]];
      key=With[{fixedBase=b,fixedPower=primitive},HoldComplete[fixedBase,fixedPower]];
      tag=Lookup[aliases,key,None];If[tag===None,tag=Unique["compactPower$",{Temporary}];
        AssociateTo[aliases,key->tag];AppendTo[restore,tag->b^(primitive/denominator)]];
      result*=tag^(denominator*weight),{monomial,monomials}];result];
  rules=Map[Function[power,base=First[power];exponent=Together[Last[power]];
    factors=If[Head[base]===Times,List@@base,{base}];
    parts=Flatten[Map[If[MatchQ[#,_Integer|_Rational]&&#>0,FactorInteger[#],{{#,1}}]&,factors],1];
    power->Times@@(encode[First[#],Last[#]*exponent]&/@parts)],powers];
  <|"Expression"->(value/.rules),"RestoreRules"->restore|>
];

sourceCompactCommonPowers[expression_,coordinates_List,scope_] := Module[{powers,value},
  value=PowerExpand[expression,Assumptions->scope];
  powers=Together[# D[value,#]/value]&/@coordinates;
  If[!FreeQ[powers,Alternatives@@coordinates],Return[None]];
  <|"Powers"->powers,"Coefficient"->(value/.Thread[coordinates->1])|>
];

sourceCompactSphereChart[native_Association,variables_List] := Module[
  {pair,clauses,free,bound,scope,body,bases=native["Bases"],phi,phases,phase,y,a,c,f,
   candidates,quadratic,scale,length,region,support,proof,thetas,
   unit=Table[Unique["compactUnit$",{Temporary}],4],unitRules,unitScope,unitRegion,unitSupport},
  pair=analyticConditionalData[native["Expression"]];body=sourceConeFactorDensity[First[pair]];
  clauses=DeleteDuplicates@analyticConditionList[{native["Conditions"],Last[pair]}];
  free=And@@Select[clauses,FreeQ[#,Alternatives@@variables]&];
  bound=And@@Select[clauses,!FreeQ[#,Alternatives@@variables]&];scope=free&&Element[variables,Reals];
  phi=SelectFirst[variables,Function[v,AllTrue[bases,PolynomialQ[#,v]&&Exponent[#,v]===1&&
    Together[#/.v->0]===0&&FreeQ[Coefficient[#,v],Alternatives@@variables]&&
      TrueQ[Refine[Coefficient[#,v]>0,scope]]&]],None];
  If[phi===None,Return[None]];
  phases=DeleteDuplicates@Cases[body,Power[E,e_]/;!FreeQ[e,Alternatives@@variables]:>e,{0,Infinity}];
  If[Length[phases]=!=1,Return[None]];phase=First[phases];
  y=SelectFirst[DeleteCases[variables,phi],PolynomialQ[phase,#]&&Exponent[phase,#]===1&&
    FreeQ[Together[phase-Coefficient[phase,#]#],Alternatives@@variables]&,None];
  If[y===None,Return[None]];f=Together[Coefficient[phase,y]/I];
  a=Select[Complement[variables,{y,phi}],!FreeQ[f,#]&];If[Length[a]=!=1,Return[None]];
  a=First[a];c=First@Complement[variables,{y,a,phi}];f=Together[f*a];
  If[!FreeQ[f,Alternatives@@variables]||!TrueQ[Refine[Element[f,Reals]&&f!=0,scope]],Return[None]];
  thetas=DeleteDuplicates@Cases[body,_HeavisideTheta,{0,Infinity}];
  candidates=Numerator[Together[#]]&/@Flatten[List@@#&/@thetas];
  Do[If[!PolynomialQ[g,variables]||Coefficient[g,y,2]===0,Continue[]];
    quadratic=Together[Coefficient[g,phi]/(-Coefficient[g,y,2])];
    If[!PolynomialQ[quadratic,a]||Exponent[quadratic,a]=!=2||
        !FreeQ[quadratic,phi|y|c],Continue[]];
    scale=Coefficient[quadratic,a];length=Together[-scale/Coefficient[quadratic,a,2]];
    If[Together[quadratic-scale*a*(1-a/length)]=!=0||
        !FreeQ[{scale,length},Alternatives@@variables]||
        !TrueQ[Refine[scale>0&&length>0,scope]],Continue[]];
    region=a>0&&c>0&&a+c<length&&phi>0&&scale*a*(1-a/length)*phi>y^2;
    support=integralRationalRegion[analyticKernelSupport[body,variables,free],variables,free];
    (* Remove positive geometric scales before quantifier elimination. *)
    unitRules=Thread[{a,c,phi,y}->{length*unit[[1]],length*unit[[2]],
      length*unit[[3]],length*Sqrt[scale]*unit[[4]]}];
    unitScope=free&&Element[unit,Reals];
    unitSupport=FullSimplify[support/.unitRules,unitScope];
    unitRegion=unit[[1]]>0&&unit[[2]]>0&&unit[[1]]+unit[[2]]<1&&unit[[3]]>0&&
      unit[[1]]*(1-unit[[1]])*unit[[3]]>unit[[4]]^2;
    proof=With[{v=unit,s=unitSupport,d=unitRegion},Resolve[ForAll[v,Equivalent[s,d]],Reals]];
    If[!TrueQ[FullSimplify[proof,scope]]||!TrueQ[FullSimplify[bound,scope&&region]],Continue[]];
    Return[<|"Body"->body,"Variables"->{y,a,c,phi},"Scale"->scale,"Length"->length,
      "FrequencyNumerator"->f,"Phase"->I*f*y/a,"Thetas"->thetas,"Scope"->free,
      "Region"->region|>,Module],{g,candidates}];None
];

sourceCompactSphereForm[native_Association,chart_Association] := Module[
  {y,a,c,phi,x=Unique["compactFraction$",{Temporary}],z=Unique["compactSplit$",{Temporary}],
   r=Unique["compactRadius$",{Temporary}],xb=Unique["compactComplement$",{Temporary}],
   zb=Unique["compactComplement$",{Temporary}],length=chart["Length"],scale=chart["Scale"],
   scope,rule,functions,descriptions,tags,unique,canonical,body,factors,common,polynomial,
   monomial,encoded,records,values={},domains={},nu,h,alpha,phidegree,poleTags,allTags,degree,
   radialMin,radialTerms,k,br,bs,data,plain,pA,pB,weights,p,items,prefactor,parameters,raw},
  {y,a,c,phi}=chart["Variables"];
  scope=chart["Scope"]&&0<x<1&&0<z<1&&0<r<1&&phi>0&&
    Element[{x,z,r,phi},Reals];
  rule={a->length*x,c->length*(1-x)*z,y->Sqrt[scale*length*x*(1-x)*phi*(1-r)]};
  body=chart["Body"]/Exp[chart["Phase"]];
  (* Check the actual functions and their boundary data before replacing
     them by coefficient tags or selecting a square-root branch. *)
  If[!SameQ[body/.y->-y,body],Return[None]];
  functions=DeleteDuplicates@Cases[chart["Body"],_SrivastavaDaoust,{0,Infinity}];
  descriptions=sourceCompactSphereFunction[#/.rule,x,z,r,scope]&/@functions;
  If[functions==={}||!AllTrue[descriptions,AssociationQ]||
      Length[DeleteDuplicates[Lookup[descriptions,"Nu"]]]=!=1,Return[None]];
  nu=First[descriptions]["Nu"];
  If[!AllTrue[descriptions,IntegerQ[Together[#["A"]-nu]]&&Together[#["A"]-nu]>=0&],Return[None]];
  unique=DeleteDuplicates[descriptions];tags=Table[Unique["compactFunction$",{Temporary}],Length[unique]];
  canonical=tags[[First@FirstPosition[unique,#]]]&/@descriptions;
  raw=With[{value=chart["Body"]},HoldComplete[value]];
  body=sourceConeFactorDensity[body/.Thread[functions->canonical]]/.Thread[chart["Thetas"]->1];
  (* Keep distinct original causal monomials until their common absolute
     germ is established; boundary cancellation cannot hide a contact. *)
  poleTags=Table[Unique["compactCausalRatio$",{Temporary}],Length[native["Markers"]]];
  If[!PolynomialQ[body/.Thread[native["Markers"]->(1/poleTags)],poleTags],Return[None]];
  body=body/.Thread[native["Markers"]->(native["Bases"]/poleTags)];
  body=sourceEulerPositivePowers[body/.rule,{x,z,r,phi},scope];
  degree=sourceFourierHomogeneousDegrees[body,{phi},scope];
  If[degree===None||Together[First[degree]-2nu+3/2]=!=0,Return[None]];
  allTags=Join[tags,poleTags];
  factors=If[Head[body]===Times,List@@body,{body}];
  common=Times@@Select[factors,FreeQ[#,Alternatives@@allTags]&];
  polynomial=Times@@Select[factors,!FreeQ[#,Alternatives@@allTags]&];
  monomial=sourceCompactCommonPowers[common/.{(1-x)->xb,(1-z)->zb},
    {phi,x,xb,z,zb,r},scope&&xb>0&&zb>0];If[monomial===None,Return[None]];
  polynomial=PowerExpand[polynomial,Assumptions->scope];
  If[!PolynomialQ[polynomial,allTags],Return[None]];
  encoded=sourceCompactCoefficientForm[polynomial,{x,z,r,phi},scope];
  records=polynomialCoordinateCoefficients[encoded["Expression"],allTags];
  If[AnyTrue[First/@records,Total[Take[#,Length[tags]]]>1&],Return[None]];
  records=Map[Function[record,With[{functionPowers=Take[First[record],Length[tags]]},
    <|"Coefficient"->Factor[Last[record]],"Function"->If[Total[functionPowers]===0,None,
      unique[[First@FirstPosition[functionPowers,1]]]]|>]],records];
  Do[data=record["Function"];plain=data===None;
    If[record["Coefficient"]===0,Continue[]];
    phidegree=Together[phi D[record["Coefficient"],phi]/record["Coefficient"]];
    If[!FreeQ[phidegree,x|z|r|phi],Return[None,Module]];
    h=Together[First[monomial["Powers"]]+phidegree];alpha=Together[2h+3];
    If[Together[alpha-4nu]=!=0,Return[None,Module]];
    polynomial=Together[record["Coefficient"]/phi^phidegree];
    radialMin=Exponent[Denominator[polynomial],r];
    If[!PolynomialQ[Together[polynomial*r^radialMin],r],Return[None,Module]];
    radialTerms=polynomialCoordinateCoefficients[Together[polynomial*r^radialMin],{r}];
    {pA,pB}=If[plain,{0,0},data["Powers"]];
    Do[k=First[First[part]]-radialMin;br=Together[Last[monomial["Powers"]]+k+1];bs=Together[(1-alpha)/2];
      If[!plain&&(Together[br-data["B"]]=!=0||Together[br+bs-data["A"]-1+nu]=!=0),Return[None,Module]];
      items=sourceCompactRationalRecords[Last[part],{x,z}];If[items===None,Return[None,Module]];
      prefactor=monomial["Coefficient"]*length^2*2Gamma[alpha]Cos[Pi*alpha/2]*
        Abs[chart["FrequencyNumerator"]/length]^-alpha*(scale*length)^((1-alpha)/2)*Beta[br,bs];
      Do[p=item["Powers"];
        weights={{Together[monomial["Powers"][[2]]+(3+alpha)/2+p[[1]]],
            Together[monomial["Powers"][[3]]+(5-alpha)/2+p[[2]]]},
          {Together[monomial["Powers"][[4]]+1+p[[3]]+pA],
            Together[monomial["Powers"][[5]]+1+p[[4]]+pB]},
          If[plain,{1,1},{data["A"],1-nu}]};
        AppendTo[domains,0<Re[nu]<1/4&&Re[br]>0&&
          Re[weights[[1,1]]]>3-p[[5]]-p[[6]]&&Re[weights[[1,2]]]>0&&
          Re[weights[[2,1]]]>3&&Re[weights[[2,2]]]>3];
        AppendTo[values,prefactor*item["Coefficient"]*
          sourceCompactSphereMoment[weights,{pA,pB,-p[[5]],-p[[6]]},If[plain,1,data["C"]]]],
        {item,items}],{part,radialTerms}],{record,records}];
  domains=And@@DeleteDuplicates[domains];
  If[!sourceFourierInitialDomainQ[domains,chart["Scope"]],Return[None]];
  parameters=sourceConeContinuationParameters[analyticExpressionScalarSymbols[domains],native,chart["Scope"]];
  If[!FreeQ[{scale,length,chart["FrequencyNumerator"],native["Bases"],native["BoundaryWeights"]},Alternatives@@parameters]||
      !sourceDirichletOrbitParameterAnalyticQ[raw,parameters]||
      !sourceConeNativeAliasesIndependentQ[native["Expression"],parameters,native["RestoreRules"]],Return[None]];
  <|"Expression"->(Total[values]/.encoded["RestoreRules"]),
    "Conditions"->sourceHomogeneousFixedConditions[chart["Scope"],parameters],
    "RestoreRules"->native["RestoreRules"],"ConvergenceDomain"->domains,
    "AnalyticContinuation"->{"PositiveCompactConeIndependentCausalBoundary",
      "FourierRadialBetaProductAndSharedSphereMoments",
      "CompactPolynomialSrivastavaDaoustContinuation"}|>
];

sourceCausalCompactSphereIntegral[integral_IRDeclaredIntegral,conditions_] := Block[{$Assumptions=True},Module[
  {variables=integral[[1]],poles,native,chart},
  If[Length[variables]=!=4||integral[[2]]=!=ConstantArray[{-Infinity,Infinity},4]||
      Lookup[integral[[4]],"Measure",None]=!="Lebesgue"||FreeQ[integral[[3]],_SrivastavaDaoust]||
      !FreeQ[integral[[3]],_IRDeclaredIntegral|_IROnShellDelta|_IRDelta|_DiracDelta|_Derivative|_IRPlusDistribution],Return[None]];
  poles=DeleteDuplicates@Cases[integral[[3]],
    pole:(_IRPropagatorDenominator|_IRScalarPropagatorDenominator|_IRTensor)/;
      !FreeQ[pole,IRPolePrescription[sign_]/;sign=!=0]:>pole,{0,Infinity}];
  If[poles==={}||!AllTrue[sourceCausalConePole/@poles,
      AssociationQ[#]&&IntegerQ[#["Order"]]&&#["Order"]>0&],Return[None]];
  native=sourceCausalConeNative[integral[[3]],variables,poles,conditions,integral[[2]]];
  If[!AssociationQ[native],Return[native]];
  chart=sourceCompactSphereChart[native,variables];If[!AssociationQ[chart],Return[chart]];
  sourceCompactSphereForm[native,chart]
]];
