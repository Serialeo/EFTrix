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
