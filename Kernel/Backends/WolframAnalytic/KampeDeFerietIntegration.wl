(* A finite Euler integral of one affine power times a Gauss function has a
   Kampé-de-Fériet value.  This is one exact special-function capability of
   the existing analytic backend, not a master/DE routing condition.  The
   transformation is used only on a real interval where the original
   principal powers and the defining continuation from the origin agree. *)

ClearAll[kampeDeFerietIntegralData,kampeDeFerietDomainQ,kampeDeFerietEndpointQ,
  kampeDeFerietPrimitive,kampeDeFerietIntegrate];

kampeDeFerietIntegralData[expression_,variable_Symbol] := Module[
  {factors,hyper,hyperData,monomial,affine,remaining,power,alpha,base,n,
   constant,linear,z,coefficient},
  factors=If[Head[expression]===Times,List@@expression,{expression}];
  hyper=Select[factors,
    MemberQ[{Hypergeometric2F1,HypergeometricPFQ},Head[#]] &&
      !FreeQ[#,variable]&];
  If[Length[hyper]=!=1,Return[None]];
  hyperData=hypergeometricData[First[hyper]];
  If[Length[hyperData[[1]]]=!=2 || Length[hyperData[[2]]]=!=1,
    Return[None]];
  z=Cancel[hyperData[[3]]/variable^2];
  If[!FreeQ[z,variable] || z===0,Return[None]];
  remaining=DeleteCases[factors,First[hyper],{1},1];
  monomial=Select[remaining,#===variable ||
      (Head[#]===Power && First[#]===variable)&];
  If[Length[monomial]=!=1,Return[None]];
  power=If[First[monomial]===variable,1,First[monomial][[2]]];
  alpha=power+1;
  remaining=DeleteCases[remaining,First[monomial],{1},1];
  affine=Select[remaining,Head[#]===Power &&
      With[{candidate=First[#]},PolynomialQ[candidate,variable] &&
        Exponent[candidate,variable]===1 &&
        !TrueQ[(candidate/.variable->0)===0]]&];
  If[Length[affine]=!=1,Return[None]];
  {base,n}=List@@First[affine];
  constant=base/.variable->0;
  linear=Coefficient[base,variable];
  If[!FreeQ[{constant,linear,n,alpha},variable] || constant===0,
    Return[None]];
  remaining=DeleteCases[remaining,First[affine],{1},1];
  If[AnyTrue[remaining,!FreeQ[#,variable]&],Return[None]];
  coefficient=Times@@remaining;
  <|"Coefficient"->coefficient,"Alpha"->alpha,"AffineConstant"->constant,
    "AffineSlope"->linear,"AffinePower"->n,
    "Upper"->hyperData[[1]],"Lower"->hyperData[[2]],"ArgumentScale"->z|>
];

(* Quantifier elimination is deliberately restricted to conjuncts whose
   scalar symbols are consequences of the supplied real domain.  Dropping an
   unrelated complex condition strengthens the implication being proved; it
   never adds an assumption.  This matters when a larger integral problem
   carries conditions on coordinates absent from this one-dimensional
   kernel. *)
kampeDeFerietDomainQ[required_,conditions_] := Module[
  {conclusion=required,conjuncts,symbols,realSymbols,usable},
  conjuncts=If[Head[conditions]===And,List@@conditions,{conditions}];
  symbols=DeleteDuplicates@Cases[{required,conditions},
    symbol_Symbol /; Context[symbol]=!="System`",Infinity];
  realSymbols=Select[symbols,TrueQ[FullSimplify[Element[#,Reals],
    Assumptions->conditions]]&];
  usable=Select[conjuncts,ContainsAll[realSymbols,
    DeleteDuplicates@Cases[#,
      symbol_Symbol /; Context[symbol]=!="System`",Infinity]]&];
  usable=Refine[And@@usable,Element[realSymbols,Reals]] &&
    Element[realSymbols,Reals];
  conclusion=Refine[conclusion,Element[realSymbols,Reals]];
  fractionalDomainQ[conclusion,usable]
];

kampeDeFerietEndpointQ[endpoint_,data_Association,conditions_] := Module[
  {alpha=data["Alpha"],constant=data["AffineConstant"],
   linear=data["AffineSlope"],upper=data["Upper"],lower=data["Lower"],
   z=data["ArgumentScale"],rho,x,y,excess,required},
  rho=linear/constant;x=z endpoint^2;y=rho^2 endpoint^2;
  excess=1+First[lower]-Total[upper];
  required=Element[endpoint,Reals] && endpoint>=0 && constant>0 &&
    constant+linear endpoint>0 && Re[alpha]>0;
  If[endpoint=!=0,required=required && Abs[y]<1 &&
    (Abs[x]<1 || (Abs[x]==1 && Re[excess]>0))];
  kampeDeFerietDomainQ[required,conditions]
];

kampeDeFerietPrimitive[0,_,_] := 0;
kampeDeFerietPrimitive[endpoint_,data_Association,variable_Symbol] := Module[
  {alpha=data["Alpha"],constant=data["AffineConstant"],
   linear=data["AffineSlope"],n=data["AffinePower"],
   upper=data["Upper"],lower=data["Lower"],z=data["ArgumentScale"],
   a,b,d,rho,x,y,even,odd},
  {a,b}=upper;d=First[lower];rho=linear/constant;
  x=z endpoint^2;y=rho^2 endpoint^2;
  even=constant^n endpoint^alpha/alpha * EFTrix`KampeDeFeriet[
    {{alpha/2},{a,b},{-n/2,(1-n)/2}},
    {{1+alpha/2},{d},{1/2}},x,y];
  odd=constant^n n rho endpoint^(alpha+1)/(alpha+1) *
    EFTrix`KampeDeFeriet[
      {{(alpha+1)/2},{a,b},{(1-n)/2,(2-n)/2}},
      {{(alpha+3)/2},{d},{3/2}},x,y];
  even+odd
];

kampeDeFerietIntegrate[expression_,variable_Symbol,{lower_,upper_},conditions_] :=
 Module[{data,primitiveUpper,primitiveLower},
  data=kampeDeFerietIntegralData[expression,variable];
  If[data===None,Return[None]];
  If[!kampeDeFerietEndpointQ[lower,data,conditions] ||
      !kampeDeFerietEndpointQ[upper,data,conditions],Return[None]];
  primitiveUpper=kampeDeFerietPrimitive[upper,data,variable];
  primitiveLower=kampeDeFerietPrimitive[lower,data,variable];
  data["Coefficient"] (primitiveUpper-primitiveLower)
];

kampeDeFerietIntegrate[_,_,_,_] := None;
