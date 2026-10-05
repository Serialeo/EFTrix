(* Euler's integral for affine power factors on the unit interval.
   Write each rational base as C x^m (1-x)^n Product[(1-z_j x)^k_j].
   All normalized nonendpoint factors must be positive on [0,1], so the
   original principal phase stays in the SINGLE factor C^power. No signed
   or complex factor is separately raised to that power.
   The finite numerator is combined at common endpoints before integration.
   The Gauss/Appell identities (DLMF 15.6.1, 16.15.1), or their normalized
   multivariate Euler form, continue the origin germ along real z_j<1. *)
ClearAll[sourceEulerAffinePowerData,sourceEulerAffinePowerForm,sourceEulerAffineGermQ,
  sourceEulerAffineProducts];

(* Distribute genuine sums of different power kernels, while treating a
   polynomial in the Euler coordinate as one numerator over its coefficient
   field. Expanding those outer coefficients would duplicate the same
   affine-power analysis thousands of times. *)
sourceEulerAffineProducts[expression_,coordinate_] := Module[{factors,position},
  If[PolynomialQ[expression,coordinate],Return[{expression}]];
  If[Head[expression]===Plus,Return[Flatten[sourceEulerAffineProducts[#,coordinate]&/@(List@@expression),1]]];
  If[Head[expression]=!=Times,Return[{expression}]];
  factors=List@@expression;
  position=SelectFirst[Range[Length[factors]],Head[factors[[#]]]===Plus&&
    !PolynomialQ[factors[[#]],coordinate]&,None];
  If[position===None,Return[{expression}]];
  Flatten[sourceEulerAffineProducts[Times@@ReplacePart[factors,position->#],coordinate]&/@
    (List@@factors[[position]]),1]
];

(* Geometric cell variables not coupled to the Euler exponents are fixed
   spectators of this identity. Retain the full connected component of
   parameter constraints, including indirect couplings, for its germ. *)
sourceEulerAffineGermQ[domain_,conditions_] := Module[{clauses,symbols,related,selected},
  If[domain===True,Return[True]];
  clauses=analyticConditionList[conditions/.Element[values:(_List|_Alternatives),set_]:>
    And@@(Element[#,set]&/@(List@@values))];
  symbols=analyticExpressionScalarSymbols/@clauses;
  related=FixedPoint[Function[current,Union[current,Flatten[
    Select[symbols,!DisjointQ[#,current]&]]]],analyticExpressionScalarSymbols[domain]];
  selected=Pick[clauses,(#==={}||!DisjointQ[#,related])&/@symbols,True];
  sourceFourierInitialDomainQ[domain,And@@selected]
];

sourceEulerAffinePowerData[base_,power_,coordinate_,conditions_] := Module[
  {rational=Together[base],numerator,denominator,factors,constant=1,left=0,right=0,
   binomials={},factor,multiplicity,a,b,ratio},
  numerator=Numerator[rational];denominator=Denominator[rational];
  If[!PolynomialQ[numerator,coordinate]||!PolynomialQ[denominator,coordinate],Return[None]];
  factors=Join[FactorList[numerator],{First[#],-Last[#]}&/@FactorList[denominator]];
  Do[
    {factor,multiplicity}=entry;
    If[FreeQ[factor,coordinate],constant*=factor^multiplicity;Continue[]];
    If[Exponent[factor,coordinate]=!=1,Return[None,Module]];
    {a,b}=Together[Coefficient[factor,coordinate,#]]&/@{0,1};
    Which[a===0,constant*=b^multiplicity;left+=multiplicity,
      Together[a+b]===0,constant*=a^multiplicity;right+=multiplicity,
      True,
        ratio=Together[b/a];
        If[!TrueQ[Refine[a!=0&&Element[ratio,Reals]&&1+ratio>0,conditions]],Return[None,Module]];
        constant*=a^multiplicity;AppendTo[binomials,{-ratio,multiplicity power}]],
    {entry,factors}];
  <|"Coefficient"->constant^power,"Left"->left power,"Right"->right power,
    "Binomials"->binomials|>
];

sourceEulerAffinePowerForm[expression_,coordinate_,conditions_] := Module[
  {terms,factors,base,power,data,coefficient,left,right,binomials,records={},polynomial,monomials,
   groups,normalized={},rows,domain,alpha,beta,arguments,powers,n,value,values={}},
  terms=sourceEulerAffineProducts[expression,coordinate];
  Do[
    coefficient=1;left=0;right=0;binomials={};
    factors=If[Head[term]===Times,List@@term,{term}];
    polynomial=Times@@Select[factors,PolynomialQ[#,coordinate]&];
    factors=Select[factors,!PolynomialQ[#,coordinate]&];
    monomials=polynomialCoordinateCoefficients[polynomial,{coordinate}];
    Do[
      If[FreeQ[factor,coordinate],coefficient*=factor;Continue[]];
      {base,power}=If[Head[factor]===Power,List@@factor,{factor,1}];
      If[!FreeQ[power,coordinate],Return[None,Module]];
      data=sourceEulerAffinePowerData[base,power,coordinate,conditions];
      If[data===None,Return[None,Module]];
      coefficient*=data["Coefficient"];left+=data["Left"];right+=data["Right"];
      binomials=Join[binomials,data["Binomials"]],{factor,factors}];
    binomials=Sort@Select[({#[[1,1]],Together[Total[Last/@#]]}&/@GatherBy[binomials,First]),Last[#]=!=0&];
    records=Join[records,(<|"Alpha"->Together[left+First[First[#]]+1],"Beta"->Together[right+1],
      "Coefficient"->coefficient Last[#],"Binomials"->binomials|>&/@monomials)],{term,DeleteCases[terms,0]}];
  groups=GatherBy[records,#["Binomials"]&];
  Do[
    rows=KeyDrop[#,"Binomials"]&/@group;
    rows=Append[First[#],"Coefficient"->Total[Lookup[#,"Coefficient"]]]&/@
      GatherBy[rows,Lookup[#,{"Alpha","Beta"}]&];
    rows=Select[rows,#["Coefficient"]=!=0&];
    (* When every monomial is already endpoint integrable, finite linearity
       supplies the identity directly; no large coefficient polynomial
       needs to be simplified merely to reconstruct the same sum. *)
    If[!sourceEulerAffineGermQ[And@@(Re[#["Alpha"]]>0&&Re[#["Beta"]]>0&/@rows),conditions],
      rows=sourceEndpointEulerNormalize[rows,conditions]];
    normalized=Join[normalized,Append[#,"Binomials"->First[group]["Binomials"]]&/@rows],
    {group,groups}];
  domain=And@@(Re[#["Alpha"]]>0&&Re[#["Beta"]]>0&/@normalized);
  If[!sourceEulerAffineGermQ[domain,conditions],Return[None]];
  Do[
    {alpha,beta}=Lookup[record,{"Alpha","Beta"}];
    arguments=First/@record["Binomials"];powers=-(Last/@record["Binomials"]);n=Length[arguments];
    value=record["Coefficient"]Gamma[alpha]Gamma[beta];
    value*=Switch[n,0,1/Gamma[alpha+beta],
      1,Hypergeometric2F1Regularized[First[powers],alpha,alpha+beta,First[arguments]],
      2,AppellF1[alpha,Sequence@@powers,alpha+beta,Sequence@@arguments]/Gamma[alpha+beta],
      _,SrivastavaDaoust[Prepend[MapThread[List,{powers,IdentityMatrix[n]}],{alpha,ConstantArray[1,n]}],
        {{alpha+beta,ConstantArray[1,n]}},arguments,{ConstantArray[0,n],IdentityMatrix[n]}]/Gamma[alpha+beta]];
    AppendTo[values,value],{record,normalized}];
  <|"Expression"->Total[values],"ConvergenceDomain"->domain|>
];
