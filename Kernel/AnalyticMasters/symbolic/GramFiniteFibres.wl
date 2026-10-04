(* A two-momentum Gram cone can have two free coordinates without a
   constant principal block. In physical cut coordinates its diagonals may
   depend on u alone while the off-diagonal is affine in v. Integrating v
   first gives a beta factor times (H11 H22)^(lambda+1/2). Two concave
   quadratic diagonals then leave the overlap of their finite intervals.
   Euler's integral closes that overlap as Appell F1 (DLMF 16.15.1).
   Coincident endpoints use their combined powers before specialization.
   This chart contains no uncut factors or causal boundary replacements. *)
ClearAll[ibpGramIntervalOverlap,ibpGramFiniteTwoFibre];

ibpGramIntervalOverlap[lower_List,upper_List,powers_List] := Module[
  {groups={{1},{2},{1,2}},pieces={},left,right,leftGuard,rightGuard,
   width,alpha,beta,constant,arguments,exponents,value,guard,i},
  Do[
    left=lower[[First[leftGroup]]];right=upper[[First[rightGroup]]];
    leftGuard=If[Length[leftGroup]===2,lower[[1]]==lower[[2]],
      lower[[First[leftGroup]]]>lower[[First[Complement[Range[2],leftGroup]]]]];
    rightGuard=If[Length[rightGroup]===2,upper[[1]]==upper[[2]],
      upper[[First[rightGroup]]]<upper[[First[Complement[Range[2],rightGroup]]]]];
    width=right-left;guard=leftGuard&&rightGuard&&width>0;
    If[guard===False,Continue[]];
    alpha=1+Total[powers[[leftGroup]]];
    beta=1+Total[powers[[rightGroup]]];
    constant=width^(alpha+beta-1);arguments={};exponents={};
    Do[
      If[!MemberQ[leftGroup,i],
        constant*=(left-lower[[i]])^powers[[i]];
        AppendTo[arguments,-width/(left-lower[[i]])];AppendTo[exponents,-powers[[i]]]];
      If[!MemberQ[rightGroup,i],
        constant*=(upper[[i]]-left)^powers[[i]];
        AppendTo[arguments,width/(upper[[i]]-left)];AppendTo[exponents,-powers[[i]]]],
      {i,2}];
    value=constant Gamma[alpha]Gamma[beta]/Gamma[alpha+beta] *
      Switch[Length[arguments],
        0,1,
        1,Hypergeometric2F1[alpha,First[exponents],alpha+beta,First[arguments]],
        2,AppellF1[alpha,exponents[[1]],exponents[[2]],alpha+beta,
          arguments[[1]],arguments[[2]]]];
    AppendTo[pieces,{value,guard}],
    {leftGroup,groups},{rightGroup,groups}];
  Piecewise[pieces,0]
];

ibpGramFiniteTwoFibre[gram_List,physicalMatrix_List,coordinates_List,
    power_,conditions_] := Module[
  {physical,determinant,variable,fibre,diagonals,offDiagonal,slope,
   curvatures,centers,heights,coefficients,offset,scope,lower,upper,overlap,value},
  If[Dimensions[gram]=!={2,2} || Dimensions[physicalMatrix]=!={2,2} ||
      Length[coordinates]=!=2 ||
      (NumberQ[power]&&!TrueQ[Re[power]>-1]),Return[None]];
  determinant=Together[Det[physicalMatrix]];
  If[!TrueQ[Refine[Element[Flatten[physicalMatrix],Reals]&&determinant!=0,
      conditions]],Return[None]];
  physical=Map[Together,physicalMatrix.gram.Transpose[physicalMatrix],{2}];
  Do[
    fibre=coordinates[[position]];variable=coordinates[[3-position]];
    diagonals=Diagonal[physical];offDiagonal=physical[[1,2]];
    If[!FreeQ[diagonals,fibre] ||
        !AllTrue[diagonals,PolynomialQ[#,variable]&&Exponent[#,variable]===2&] ||
        !PolynomialQ[offDiagonal,fibre] || Exponent[offDiagonal,fibre]=!=1,
      Continue[]];
    slope=Together[Coefficient[offDiagonal,fibre]];
    If[!FreeQ[slope,variable] || slope===0,Continue[]];
    offset=Together[offDiagonal-slope fibre];
    If[!PolynomialQ[offset,variable],Continue[]];
    curvatures=-Coefficient[diagonals,variable,2];
    centers=MapThread[Together[#1/(2 #2)]&,
      {Coefficient[diagonals,variable],curvatures}];
    heights=MapThread[Factor[#1/.variable->#2]&,{diagonals,centers}];
    coefficients=Flatten[Last/@CoefficientRules[#,{variable}]&/@Append[diagonals,offset]];
    scope=Element[Join[coefficients,{slope}],Reals]&&And@@Thread[curvatures>0];
    If[!TrueQ[Refine[scope,conditions]],Continue[]];
    If[AnyTrue[heights,TrueQ[Refine[#<=0,conditions]]&],
      Return[<|"Expression"->0,"Conditions"->scope,
        "ConvergenceDomain"->Re[power]>-1|>,Module]];
    lower=centers-Sqrt[heights/curvatures];upper=centers+Sqrt[heights/curvatures];
    overlap=ibpGramIntervalOverlap[lower,upper,ConstantArray[power+1/2,2]];
    value=Abs[determinant]^(-2 power)/Abs[slope] *
      Sqrt[Pi]Gamma[power+1]/Gamma[power+3/2] *
      Times@@(curvatures^(power+1/2)) * overlap;
    (* The height guard is part of the cut support, rather than a
       restriction of the external kinematic domain to nonempty fibres. *)
    value=Piecewise[{{value,And@@Thread[heights>0]}},0];
    Return[<|"Expression"->value,"Conditions"->scope,
      "ConvergenceDomain"->Re[power]>-1|>,Module],
    {position,2}];
  None
];

(* A positive 2 x 2 Gram slice with one affine principal minor h(t) and
   det H = h(t) k(t)/q(t) - q(t) (v-v0(t))^2, where q is affine and k
   is concave quadratic. The v integral and every polynomial numerator
   moment are finite beta moments. Positivity leaves the intersection of
   k's finite interval with two affine half-lines; its Euler integral is
   Appell F1, including coincident endpoints. No momentum labels enter. *)
ClearAll[ibpGramPolynomialInterval,ibpGramQuadraticFibre];

ibpGramPolynomialInterval[lower_List,upper_List,numerator_,variable_,energies_List] := Module[
  {pieces={},left,right,guard,width,alpha,beta,constant,arguments,exponents,
   coefficients,value,hypergeometric,terms,polynomial,division,remainder,equalities,zero,endpoint,basis,i},
  Do[
    (* Equal endpoints share one value; use the least complicated representative
       so polynomial divisions do not introduce avoidable quadratic radicals. *)
    left=First@MinimalBy[lower[[leftGroup,1]],LeafCount];
    right=First@MinimalBy[upper[[rightGroup,1]],LeafCount];
    guard=And@@Join[(lower[[#,1]]==left&/@leftGroup),
      (lower[[#,1]]<left&/@Complement[Range[Length[lower]],leftGroup]),
      (upper[[#,1]]==right&/@rightGroup),
      (upper[[#,1]]>right&/@Complement[Range[Length[upper]],rightGroup]),
      {right>left},Thread[(energies/.variable->(left+right)/2)>0]];
    If[guard===False,Continue[]];
    alpha=1+Total[lower[[leftGroup,2]]];beta=1+Total[upper[[rightGroup,2]]];
    (* Extract endpoint zeros before expanding the numerator. Individual
       beta moments can have poles where the original polynomial moment
       converges; their meromorphic sum must not become Infinity-Infinity. *)
    polynomial=numerator;
    Do[
      basis=If[endpoint===1,variable-left,right-variable];
      While[Exponent[polynomial,variable]>0,
        division=PolynomialQuotientRemainder[polynomial,basis,variable];
        remainder=Together[Last[division]];
        If[remainder=!=0,
          equalities=SortBy[Cases[guard,_Equal,{0,Infinity}],LeafCount];
          Do[
            zero=Numerator[Together[Subtract@@List@@equality]];
            (* f^m=0 and f=0 describe the same endpoint stratum. Use its
               square-free equation before reducing the polynomial remainder. *)
            If[PolynomialQ[zero,DeleteDuplicates@Cases[zero,_Symbol,{0,Infinity}]],
              zero=Times@@(First/@FactorSquareFreeList[zero]);
              remainder=Simplify[Factor[remainder],zero==0],
              remainder=Simplify[remainder,equality]];
            If[remainder===0,Break[]],{equality,equalities}]];
        If[remainder=!=0,Break[]];
        polynomial=First[division];
        If[endpoint===1,alpha++,beta++]],
      {endpoint,2}];
    width=right-left;constant=width^(alpha+beta-1);arguments={};exponents={};
    Do[If[!MemberQ[leftGroup,i],
      constant*=(left-lower[[i,1]])^lower[[i,2]];
      AppendTo[arguments,-width/(left-lower[[i,1]])];AppendTo[exponents,-lower[[i,2]]]],
      {i,Length[lower]}];
    Do[If[!MemberQ[rightGroup,i],
      constant*=(upper[[i,1]]-left)^upper[[i,2]];
      AppendTo[arguments,width/(upper[[i,1]]-left)];AppendTo[exponents,-upper[[i,2]]]],
      {i,Length[upper]}];
    coefficients=CoefficientList[Expand[polynomial/.variable->variable+left],variable];
    terms=Table[If[coefficients[[i+1]]===0,0,
      hypergeometric=Switch[Length[arguments],
        0,1,
        1,Hypergeometric2F1[alpha+i,First[exponents],alpha+beta+i,First[arguments]],
        2,AppellF1[alpha+i,exponents[[1]],exponents[[2]],alpha+beta+i,
          arguments[[1]],arguments[[2]]]];
      coefficients[[i+1]] width^i Gamma[alpha+i]Gamma[beta]/Gamma[alpha+beta+i] hypergeometric],
      {i,0,Length[coefficients]-1}];
    value=constant Total[terms];AppendTo[pieces,{value,guard}],
    {leftGroup,Rest@Subsets[Range[Length[lower]]]},
    {rightGroup,Rest@Subsets[Range[Length[upper]]]}];
  Piecewise[pieces,0]
 ];

ibpGramQuadraticFibre[gram_List,coordinates_List,power_,numerator_,
    energies_List,conditions_] := Module[
  {determinant,variable,fibre,diagonal,q,b,k,curvature,center,height,scope,
   lower,upper,slopes,offsets,roots,choices,signs,guard,prefactor,polynomial,
   exponents,coefficient,terms,pieces,result,factors,shapeGuard,quadratic,directions,energyGuard,j,n,i},
  If[Dimensions[gram]=!={2,2} || Length[coordinates]=!=2 ||
      !PolynomialQ[numerator,coordinates] ||
      (NumberQ[power]&&!TrueQ[Re[power]>-1]),Return[None]];
  determinant=Factor[Det[gram]];
  Do[
    fibre=coordinates[[position]];variable=coordinates[[3-position]];
    diagonal=SelectFirst[Diagonal[gram],FreeQ[#,fibre]&&
      PolynomialQ[#,variable]&&Exponent[#,variable]<=1&,None];
    If[diagonal===None || !FreeQ[energies,fibre] ||
        !PolynomialQ[determinant,fibre] || Exponent[determinant,fibre]=!=2,Continue[]];
    q=Factor[-Coefficient[determinant,fibre,2]];b=Factor[Coefficient[determinant,fibre]/2];
    If[q===0 || !PolynomialQ[q,variable] || Exponent[q,variable]>1,Continue[]];
    k=Factor[(q (determinant/.fibre->0)+b^2)/diagonal];
    If[!PolynomialQ[k,variable] || Exponent[k,variable]>2,Continue[]];
    curvature=Factor[-Coefficient[k,variable,2]];
    If[!TrueQ[Refine[curvature>=0,conditions]],Continue[]];
    scope=Element[Flatten[Last/@CoefficientRules[#,coordinates]&/@
      Join[Flatten[gram],{numerator},energies]],Reals];
    pieces={};
    Do[
      shapeGuard=Refine[If[quadratic,curvature>0,curvature==0],conditions&&scope];
      If[shapeGuard===False,Continue[]];
      If[quadratic,
        center=Factor[Coefficient[k,variable]/(2curvature)];height=Factor[k/.variable->center];
        shapeGuard=shapeGuard&&height>0;factors={diagonal,q},
        (* On the zero-curvature stratum k is affine, so its positivity
           is another half-line, not an empty quadratic interval. *)
        factors=Refine[{diagonal,q,Factor[k+curvature variable^2]},conditions&&scope&&shapeGuard]];
      slopes=Factor/@Coefficient[factors,variable];
      offsets=Factor/@(factors/.variable->0);
      roots=MapThread[If[#1===0,0,Factor[-#2/#1]]&,{slopes,offsets}];
      choices=Map[Function[slope,With[{sign=Refine[Sign[slope],conditions&&scope&&shapeGuard]},
        If[MemberQ[{-1,0,1},sign],{sign},{1,-1,0}]]],slopes];
      Do[
        guard=Refine[shapeGuard&&And@@MapThread[
          If[#1===0,#2==0&&#3>0,#1 #2>0]&,{signs,slopes,offsets}],conditions&&scope];
        If[guard===False,Continue[]];
        terms={};
        Do[
          coefficient=Binomial[n,2j] Pochhammer[1/2,j]/Pochhammer[power+3/2,j];
          polynomial=Expand[Coefficient[numerator,fibre,n] If[n===2j,1,b^(n-2j)]];
          If[polynomial===0,Continue[]];
          exponents={power+1/2+j,-power-1-n};
          If[quadratic,
            lower={{center-Sqrt[height/curvature],First[exponents]}};
            upper={{center+Sqrt[height/curvature],First[exponents]}};
            prefactor=curvature^First[exponents],
            lower={};upper={};prefactor=1;AppendTo[exponents,First[exponents]]];
          Do[If[signs[[i]]===0,prefactor*=offsets[[i]]^exponents[[i]],
            prefactor*=(signs[[i]]slopes[[i]])^exponents[[i]];
            If[signs[[i]]===1,AppendTo[lower,{roots[[i]],exponents[[i]]}],
              AppendTo[upper,{roots[[i]],exponents[[i]]}]]],{i,Length[factors]}];
          If[lower==={} || upper==={},
            (* As at a finite midpoint, a physical cut energy has constant
               sign on a connected positive-Gram component. On an unbounded
               component its affine asymptote classifies that same sign. *)
            directions=Join[If[lower==={}, {-1},{}],If[upper==={}, {1},{}]];
            energyGuard=And@@Flatten[Table[With[{slope=Coefficient[energy,variable]},
              direction slope>0 || (slope==0&&(energy/.variable->0)>0)],
              {direction,directions},{energy,energies}]];
            If[TrueQ[Refine[guard&&energyGuard,conditions&&scope]===False],Continue[]];
            Return[None,Module]];
          result=ibpGramPolynomialInterval[lower,upper,polynomial,variable,energies];
          AppendTo[terms,coefficient prefactor result],
          {n,0,Exponent[numerator,fibre]},{j,0,Floor[n/2]}];
        AppendTo[pieces,{Total[Flatten[terms]],guard}],{signs,Tuples[choices]}],
      {quadratic,{True,False}}];
    Return[<|"Expression"->Sqrt[Pi]Gamma[power+1]/Gamma[power+3/2] Piecewise[pieces,0],
      "Conditions"->scope,"ConvergenceDomain"->Re[power]>-1|>,Module],{position,2}];
  None
 ];
