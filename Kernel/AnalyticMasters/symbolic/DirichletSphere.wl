(* Dirichlet simplex times normalized orientation moments. Affine factors
   L_j=C_j+A_j(x)+Y_j have scalar columns and orientation columns. Each
   column records the factor indices, simplex monomials and moment indices
   it raises. Their normalized Pochhammer array is a multiple-series germ;
   the equivalent Gamma array is its Mellin-Barnes representation.
   Terminating parameters use finite Pochhammers, not Gamma pole quotients;
   an array is a value only when all its arguments vanish. *)
ClearAll[eulerMellinBarnesPowerConstant,eulerMellinBarnesDirichletOrientation,
  eulerMellinBarnesDirichletSphere,eulerMellinBarnesDirichletStiefel,
  eulerMellinBarnesFiniteOrientation,eulerMellinBarnesBoundaryPairSphere];

(* A nonpositive integer upper parameter makes every incident series
   direction finite. Contract these directions before specializing a
   normalization centre. Their finite Pochhammers cancel its apparent
   inverse powers, including at a zero centre. Infinite directions retain
   the original normalized array. *)
eulerMellinBarnesFiniteOrientation[data_Association,restore_List] := Module[
  {upper=data["NormalizedUpper"],lower=data["NormalizedLower"],finiteRows,columns,
   remaining,bounds,indices,shiftUpper,shiftLower,coefficient,terms={},
   pochhammer,term},
  finiteRows=Select[upper,IntegerQ[First[#]]&&First[#]<=0&];
  If[finiteRows==={},Return[data]];
  (* At a fixed lower pole the value depends on a joint parameter family
     and its outer Gamma normalization. Do not specialize that family in
     this normalized angular module. Symbolic parameters retain the full
     meromorphic expression for the final assembly. *)
  If[AnyTrue[lower,IntegerQ[First[#]]&&First[#]<=0&&AnyTrue[Last[#],#=!=0&]&],Return[None]];
  columns=Select[Range[Length[data["Arguments"]]],
    Function[column,AnyTrue[finiteRows,Last[#][[column]]>0&]]];
  If[columns==={},Return[data]];
  remaining=Complement[Range[Length[data["Arguments"]]],columns];
  bounds=Table[Min[Cases[finiteRows,{a_,slopes_}/;slopes[[j]]>0:>
    Floor[-a/slopes[[j]]]]],{j,columns}];
  pochhammer[a_,n_Integer] := Times@@Table[a+j,{j,0,n-1}];
  WithCleanup[
  Do[
    indices=ConstantArray[0,Length[data["Arguments"]]];indices[[columns]]=multiIndex;
    If[AnyTrue[finiteRows,Last[#].indices>-First[#]&],Continue[]];
    shiftUpper=(Last[#].indices)&/@upper;shiftLower=(Last[#].indices)&/@lower;
    coefficient=Together[data["Prefactor"] *
      Times@@MapThread[pochhammer,{First/@upper,shiftUpper}] /
      Times@@MapThread[pochhammer,{First/@lower,shiftLower}] *
      Times@@MapThread[#1^#2/Factorial[#2]&,{data["Arguments"][[columns]],multiIndex}]];
    coefficient=coefficient/.restore;
    term=Join[data,<|"Prefactor"->coefficient,
      "NormalizedUpper"->MapThread[{#1+#2,#3[[remaining]]}&,{First/@upper,shiftUpper,Last/@upper}],
      "NormalizedLower"->MapThread[{#1+#2,#3[[remaining]]}&,{First/@lower,shiftLower,Last/@lower}],
      "Arguments"->data["Arguments"][[remaining]]|>];
    term=KeyDrop[term,{"NormalizedTerms"}];
    term["NormalizedUpper"]=Select[term["NormalizedUpper"],AnyTrue[Last[#],#=!=0&]&];
    term["NormalizedLower"]=Select[term["NormalizedLower"],AnyTrue[Last[#],#=!=0&]&];
    (* Finite directions have been summed exactly. Their normalization
       centers are no longer function coordinates of a convergence germ. *)
    term["Conditions"]=data["GermDomain"]@@
      Append[data["GermParameters"],term["Arguments"]];
    AppendTo[terms,term/.restore],{multiIndex,Tuples[Range[0,#]&/@bounds]}];
  Join[data,<|"Prefactor"->1,"NormalizedTerms"->terms,
    "Conditions"->And@@Lookup[terms,"Conditions",True]|>],Clear[pochhammer]]
];

eulerMellinBarnesPowerConstant[constant_,power_,sign_] := constant^-power *
  If[IntegerQ[power] || sign===1,1,
    Exp[I Pi power (1-sign) (1-Sign[constant])/2]];

eulerMellinBarnesDirichletOrientation[weights_List,factors_List,parameters_List,
    orientation_Function,momentParameters_List,momentWeights_List,germBound_,conditions_] := Module[
  {count=Length[factors],centers,constants,powers,signs,columns={},scalar,row,
   zero,vertices,coefficient,rules,slopes,indices,moments,upper,lower,arguments,
   variables,prefactor,germ,upperActive,lowerActive,auxiliary,
   polynomials,zeroMoments,type,i,term,restore={},result},
  centers=#["Center"]&/@factors;powers=#["Power"]&/@factors;
  signs=#["Prescription"]&/@factors;
  zero=Thread[parameters->0];vertices=Table[Thread[parameters->UnitVector[Length[parameters],i]],
    {i,Length[parameters]}];
  constants=Table[If[parameters==={},centers[[i]],
    SelectFirst[centers[[i]]/.#&/@vertices,#=!=0&,None]],{i,count}];
  Do[If[MemberQ[{None,0},constants[[i]]],
    If[!IntegerQ[powers[[i]]]||powers[[i]]>0,Return[None,Module]];
    constants[[i]]=executionSymbol["orientationNormalization"];
    AppendTo[restore,constants[[i]]->0]],{i,count}];
  prefactor=If[weights==={},1,Times@@(Gamma/@weights)/Gamma[Total[weights]]] *
    Times@@MapThread[eulerMellinBarnesPowerConstant,{constants,powers,signs}];
  zeroMoments=ConstantArray[0,Length[momentParameters]];
  Do[
    scalar=Expand[centers[[i]]-constants[[i]]];
    (* U=Sum x=1 replaces a scalar constant by barycentric monomials. *)
    If[parameters=!={},coefficient=scalar/.zero;
      scalar=Expand[scalar-coefficient+coefficient Total[parameters]]];
    row=UnitVector[count,i];
    rules=If[parameters==={},If[scalar===0,{},{{}->scalar}],CoefficientRules[scalar,parameters]];
    Do[If[Last[term]=!=0,AppendTo[columns,
      {row,First[term],zeroMoments,-Last[term]/constants[[i]]}]],{term,rules}],{i,count}];
  auxiliary=Table[executionSymbol["orientationSource"],count];
  polynomials=orientation[constants,auxiliary];
  Do[
    rules=CoefficientRules[Expand[polynomials[[type]]],Join[auxiliary,parameters]];
    Do[If[Last[term]=!=0,AppendTo[columns,{Take[First[term],count],
      Drop[First[term],count],momentWeights[[type]],Last[term]}]],{term,rules}],
    {type,Length[polynomials]}];
  slopes=If[columns==={},ConstantArray[{},count],Transpose[columns[[All,1]]]];
  indices=If[columns==={},ConstantArray[{},Length[weights]],Transpose[columns[[All,2]]]];
  moments=If[columns==={},ConstantArray[{},Length[momentParameters]],Transpose[columns[[All,3]]]];
  upper=Join[MapThread[List,{powers,slopes}],MapThread[List,{weights,indices}]];
  lower=Join[If[weights==={},{},{{Total[weights],Total[indices]}}],
    MapThread[List,{momentParameters,moments}]];
  arguments=If[columns==={},{},Together/@columns[[All,4]]];
  variables=Table[executionSymbol["barnesCoordinate"],Length[columns]];
  upperActive=Select[upper,AnyTrue[Last[#],#=!=0&]&];
  lowerActive=Select[lower,AnyTrue[Last[#],#=!=0&]&];
  germ=And@@Thread[Re[weights]>0] && And@@Thread[Re[momentParameters]>0] &&
    germBound Total[Abs[arguments]]<1;
  result=<|"Variables"->variables,"Scales"->-arguments,
    "Numerator"->Join[-variables,First/@lowerActive,
      (First[#]+Last[#].variables)&/@upperActive],
    "Denominator"->Join[(First[#]+Last[#].variables)&/@lowerActive,First/@upperActive],
    "Prefactor"->prefactor,"NormalizedUpper"->upperActive,"NormalizedLower"->lowerActive,
    "Arguments"->arguments,"Conditions"->germ,
    (* This is a domain in independent function coordinates and parameters.
       The physical point can lie outside it; continuation does not turn
       the defining nonempty origin germ into a Boolean False. *)
    "GermDomain"->Function[{dirichletWeights,orientationParameters,coordinates},
      And@@Thread[Re[dirichletWeights]>0] && And@@Thread[Re[orientationParameters]>0] &&
        germBound Total[Abs[coordinates]]<1],
    "GermParameters"->{weights,momentParameters},
    "ValueConditions"->conditions&&And@@Thread[
      Pick[constants,Map[!(IntegerQ[#]&&#<=0)&,powers]]!=0]|>;
  eulerMellinBarnesFiniteOrientation[result,restore]
];

(* Antipodal endpoint factors c1(1+u_axis), c2(1-u_axis) have an exact
   beta marginal. Include their powers in that marginal before expanding
   the other factors. This covers the physical endpoint of an angular
   family without asserting convergence of its centre Taylor series. *)
eulerMellinBarnesBoundaryPairSphere[weights_List,factors_List,parameters_List,
    sphereDimension_,gram_Function,conditions_] := Module[
  {pair,first,second,c1,c2,d1,d2,p1,p2,axis,a,t,remaining,transformed,
   projection,perpendicular,mb,normalization,scope},
  If[weights=!={} || parameters=!={} || Length[factors]<2 ||
      (NumberQ[sphereDimension]&&!TrueQ[Re[sphereDimension]>1]),Return[None]];
  pair=SelectFirst[Subsets[Range[Length[factors]],{2}],Function[indices,
    Module[{left=factors[[First[indices]]],right=factors[[Last[indices]]],sum},
      (* Endpoint powers without a causal prescription can be absorbed
         into the beta measure. Prescribed factors must retain their full
         boundary family, including at a vanishing outer normalization. *)
      If[Lookup[left,"BoundaryPrescription",None]=!=0 ||
          Lookup[right,"BoundaryPrescription",None]=!=0 ||
          MemberQ[{left["Center"],right["Center"]},0] ||
          AllTrue[{left["Power"],right["Power"]},IntegerQ[#]&&#<=0&],Return[False]];
      sum=left["Direction"]/left["Center"]+right["Direction"]/right["Center"];
      Together[gram[left["Direction"],left["Direction"]]-left["Center"]^2]===0 &&
        Together[gram[right["Direction"],right["Direction"]]-right["Center"]^2]===0 &&
        Together[gram[left["Direction"],right["Direction"]]+left["Center"]right["Center"]]===0 &&
        AllTrue[factors,Together[gram[sum,#["Direction"]]]===0&]]],None];
  If[pair===None,Return[None]];
  {first,second}=factors[[pair]];
  {c1,c2}={first["Center"],second["Center"]};
  {d1,d2}={first["Direction"],second["Direction"]};
  {p1,p2}={first["Power"],second["Power"]};
  axis=d1/c1;a=(sphereDimension-1)/2;
  t=Table[executionSymbol["angularBeta"],2];
  remaining=Delete[factors,List/@pair];
  projection=Together[gram[#["Direction"],axis]]&/@remaining;
  transformed=MapThread[Append[#1,"Center"->(#1["Center"]+(t[[1]]-t[[2]])#2)]&,
    {remaining,projection}];
  perpendicular=Function[{left,right},4t[[1]]t[[2]]*
    (gram[left,right]-gram[left,axis]gram[right,axis])];
  scope=conditions&&Element[{c1,c2},Reals]&&c1!=0&&c2!=0;
  mb=eulerMellinBarnesDirichletSphere[{a-p1,a-p2},transformed,t,
    sphereDimension-1,perpendicular,scope];
  If[mb===None || FailureQ[mb],Return[mb]];
  normalization=2^(-p1-p2)Gamma[2a]/Gamma[a]^2 *
    eulerMellinBarnesPowerConstant[c1,p1,first["Prescription"]] *
    eulerMellinBarnesPowerConstant[c2,p2,second["Prescription"]];
  Join[mb,<|"Prefactor"->normalization mb["Prefactor"],
    "Conditions"->(mb["Conditions"]&&Re[sphereDimension]>1)|>]
];

(* Sphere: <exp(W.u)>=Sum (W.W/4)^m/((d/2)_m m!).
   Its scalar/pair column degrees are 1/2. Multinomial bounds give an
   absolute germ at 4 Sum |z_t|<1 before meromorphic continuation. *)
eulerMellinBarnesDirichletSphere[weights_List,factors_List,parameters_List,
    sphereDimension_,gram_Function,conditions_] := Module[{pair},
  pair=eulerMellinBarnesBoundaryPairSphere[weights,factors,parameters,
    sphereDimension,gram,conditions];
  If[AssociationQ[pair] || FailureQ[pair],Return[pair]];
  eulerMellinBarnesDirichletOrientation[weights,factors,parameters,
    Function[{constants,auxiliary},With[{source=Total[MapThread[#1 #2["Direction"]/#3&,
      {auxiliary,factors,constants}]]},{gram[source,source]/4}]],
    {sphereDimension/2},{{1}},4,conditions]
];

(* Stiefel V2(R^d): with X=sourceGram/4, t=Tr X, q=Det X,
     <exp(a.u+b.v)>=Sum t^m q^n/(m! n! (d/2)_(m+2n) ((d-1)/2)_n).
   Conditional averaging on u and its orthogonal sphere proves this via
   terminating Chu-Vandermonde. For two vectors with fixed spatial Gram H,
   t=Tr(H G_source)/4 and q=Det(H) Det(G_source)/16; no frame square roots
   occur. Scalar/trace/determinant degrees are 1/2/4. The factorial bound
   N!/(K! (m+2n)! n!) <= 3^N <=81^K gives a nonzero absolute germ. *)
eulerMellinBarnesDirichletStiefel[weights_List,factors_List,parameters_List,
    spatialGram_List,spatialDeterminant_,sphereDimension_,gram_Function,conditions_] :=
  eulerMellinBarnesDirichletOrientation[weights,factors,parameters,
    Function[{constants,auxiliary},Module[{sources,g},
      sources=Table[Total[MapThread[#1 #2["Direction"][[i]]/#3&,
        {auxiliary,factors,constants}]],{i,2}];
      g=Table[gram[sources[[i]],sources[[j]]],{i,2},{j,2}];
      {Tr[spatialGram.g]/4,spatialDeterminant Det[g]/16}]],
    {sphereDimension/2,(sphereDimension-1)/2},{{1,0},{2,1}},81,conditions];


(* Average over the unit sphere S^(n-1) of Product_j (C_j+d_j.u+i s_j 0)^(-p_j)
   for collinear directions d_j=lambda_j e. With U=e.u/|e| the normalized
   density is proportional to (1-U^2)^((n-3)/2). For integer powers, partial
   fractions in U leave single factors and a polynomial:
     <(A+B U)^(-k)>=A^(-k) 2F1(k/2,(k+1)/2;n/2;B^2/A^2),
     <U^(2j)>=(1/2)_j/(n/2)_j, odd moments vanish.
   Each centre carries its own prescription, A_j=C_j+i s_j 0; a linear form
   f of the centres in a coefficient gets f(C)+i 0 Sum_j s_j df/dA_j exactly.
   Non-collinear directions, or a non-integer power together with another
   U-dependent factor, have no such form and give None. *)
ClearAll[dirichletSphereAverage,dirichletSphereValue];
dirichletSphereAverage[factors_List,sphereDimension_,gram_Function] := Module[
  {directions=#["Direction"]&/@factors,centers=Factor[#["Center"]]&/@factors,powers=#["Power"]&/@factors,
   signs=#["BoundaryPrescription"]&/@factors,nonzero,e,G,lambdas,moving,constant,a,l,g,u,boundary,
   linear,product,terms,average,value},
  nonzero=Select[directions,#=!=0&];
  constant=Times@@MapThread[If[#4===0,BoundaryValuePower[#1,-#2,#3,1],1]&,{centers,powers,signs,directions}];
  If[nonzero==={},Return[constant]];
  e=First[nonzero];G=Factor[gram[e,e]];If[G===0,Return[None]];
  lambdas=Map[If[#===0,0,Factor[gram[e,#]/G]]&,directions];
  If[!AllTrue[Range[Length[factors]],directions[[#]]===0 ||
      Together[gram[directions[[#]],directions[[#]]]-lambdas[[#]]^2 G]===0&],Return[None]];
  moving=Flatten@Position[directions,d_/;d=!=0,{1},Heads->False];
  If[Length[moving]>1 && !AllTrue[powers[[moving]],IntegerQ],Return[None]];
  a=Table[executionSymbol["sphereCenter"],Length[moving]];l=Table[executionSymbol["sphereSlope"],Length[moving]];
  g=executionSymbol["sphereScale"];u=executionSymbol["sphereProjection"];
  (* The sign of the prescription is the sign of the numeric factor of its
     coefficient; the remaining factor is the width. *)
  boundary[f_,power_] := With[{width=Together[Total[MapThread[D[f,#1] #2&,{a,signs[[moving]]}]]]},
    If[width===0,f^power,With[{split=FactorTermsList[width]},
      BoundaryValuePower[f,power,Sign[First[split]],Abs[First[split]] Times@@Rest[split]]]]];
  (* <(alpha+beta u)^(-k)> for alpha free of u; any other u-free factor is a
     product of linear forms of the centres after FactorList. *)
  linear[f_] := PolynomialQ[f,a] && Max[Total/@(First/@CoefficientRules[f,a])]===1;
  average[term_] := Module[{result=1,k,alpha,beta,m},
    Do[Which[
      FreeQ[f,u],
        result*=Times@@(Which[FreeQ[#[[1]],Alternatives@@a],#[[1]]^#[[2]],
          linear[#[[1]]],boundary[#[[1]],#[[2]]],True,Throw[None,dirichletSphereAverage]]&/@FactorList[f]),
      f===u || MatchQ[f,Power[u,_Integer?Positive]],
        m=Exponent[f,u];result*=If[OddQ[m],0,Pochhammer[1/2,m/2]/Pochhammer[sphereDimension/2,m/2]],
      PolynomialQ[If[Head[f]===Power,First[f],f],u] && Exponent[If[Head[f]===Power,First[f],f],u]===1,
        {alpha,k}=If[Head[f]===Power,{First[f],-Last[f]},{f,-1}];
        beta=Coefficient[alpha,u];alpha=Factor[alpha-beta u];beta=Factor[beta];
        result*=If[IntegerQ[k]&&k<=0,
          Sum[Binomial[-k,2j] alpha^(-k-2j) beta^(2j) Pochhammer[1/2,j]/Pochhammer[sphereDimension/2,j],{j,0,Floor[-k/2]}],
          boundary[alpha,-k] Hypergeometric2F1[k/2,(k+1)/2,sphereDimension/2,beta^2 boundary[alpha,-2]]],
      True,Throw[None,dirichletSphereAverage]],{f,If[Head[term]===Times,List@@term,{term}]}];
    result];
  product=Times@@MapThread[Power[#1+#2 g u,-#3]&,{a,l,powers[[moving]]}];
  terms=If[Length[moving]===1 && !IntegerQ[First[powers[[moving]]]],{product},
    With[{split=Apart[product,u]},If[Head[split]===Plus,List@@split,{split}]]];
  (* Slopes and scale are inserted before the prescriptions are read, so a
     width that vanishes for the actual directions gives an ordinary power. *)
  terms=terms/.Thread[l->lambdas[[moving]]]/.g->Sqrt[G];
  value=Catch[Total[average/@terms],dirichletSphereAverage];
  If[value===None,Return[None]];
  constant*(value/.Thread[a->centers[[moving]]])
];

(* The Dirichlet-sphere quantity
     Integral over Sum x=1 of Product x^(w-1) <Product (C_j+d_j.u+i s_j 0)^(-p_j)>.
   A sphere average polynomial in the simplex coordinates gives Dirichlet
   moments; otherwise the simplex integral is kept with the last coordinate
   eliminated, continued from Re[w]>0. *)
dirichletSphereValue[weights_List,factors_List,parameters_List,sphereDimension_,gram_Function] := Module[
  {average=dirichletSphereAverage[factors,sphereDimension,gram],simplex,free},
  If[average===None,Return[None]];
  If[parameters==={},Return[average]];
  If[PolynomialQ[average,parameters],
    Return[Total[Map[Last[#] Times@@MapThread[Gamma,{weights+First[#]}]/Gamma[Total[weights+First[#]]]&,
      CoefficientRules[Expand[average],parameters]]]]];
  simplex=Most[parameters];free=Last[parameters]->1-Total[simplex];
  If[simplex==={},Return[average/.free]];
  ScalarIntegral[simplex,Table[{0,1-Total[Take[simplex,i-1]]},{i,Length[simplex]}],
    (Times@@MapThread[Power[#1,#2-1]&,{parameters,weights}] average)/.free,
    <|"ConvergenceConditions"->Thread[Re[weights]>0]|>]
];
