(* Exact affine fibres of an ordinary supported density. The inequalities
   select disjoint intervals before an Euler identity is applied. Finite
   intervals and half lines retain the absolute coordinate Jacobian and all
   principal powers. Admission requires closure of the entire integral. *)
ClearAll[sourceEulerPositivePowers,sourceEulerFibres,sourceEulerInterval,
  sourceEulerForm,sourceEulerGuardSupport,sourceEulerBetaCube,
  sourceEulerSupportArguments,sourceEulerPeel,sourceEulerRealSign];

(* Order comparisons are meaningful only for real factors. Complex phase
   factors keep their principal power throughout the change of coordinate. *)
sourceEulerRealSign[expression_,conditions_] := If[
  TrueQ[Refine[Element[expression,Reals],conditions]],
  Which[TrueQ[Refine[expression>0,conditions]],1,
    TrueQ[Refine[expression<0,conditions]],-1,True,0],0];

(* For real rational supports, n/d>0 is AE equivalent to n d>0.
   This exposes the polynomial signs without assuming the denominator's
   sign. Ordinary zero sets carry no cut/contact distributions here. *)
sourceEulerSupportArguments[arguments_List,variables_List,conditions_] := Module[
  {polynomial,denominator,coefficients,numeratorCoefficients,denominatorCoefficients,result,
   factors,scope,argument},
  result=Map[Function[argument,
    polynomial=Numerator[Together[argument]];denominator=Denominator[Together[argument]];
    If[PolynomialQ[polynomial,variables]&&PolynomialQ[denominator,variables],
      numeratorCoefficients=Last/@CoefficientRules[polynomial,variables];
      denominatorCoefficients=Last/@CoefficientRules[denominator,variables];
      coefficients=Join[numeratorCoefficients,denominatorCoefficients];
      If[TrueQ[Refine[Element[coefficients,Reals]&&
          Or@@(#!=0&/@numeratorCoefficients)&&Or@@(#!=0&/@denominatorCoefficients),conditions]],
        Factor[polynomial denominator],argument],argument]],arguments];
  result=DeleteDuplicates[result];
  (* Keep actual affine supports as coordinate bounds even when a nonlinear
     support implies them. They prove signs needed to factor that nonlinear
     support; deleting them first can hide an otherwise affine fibre. *)
  Do[
    argument=result[[i]];
    If[PolynomialQ[argument,variables]&&
        AllTrue[CoefficientRules[argument,variables],Total[First[#]]<=1&],Continue[]];
    scope=conditions&&Element[variables,Reals]&&And@@Thread[Delete[result,i]>0];
    factors=If[Head[Factor[argument]]===Times,List@@Factor[argument],{Factor[argument]}];
    result[[i]]=Times@@(Switch[sourceEulerRealSign[#,scope],1,1,-1,-1,_,#]&/@factors),
    {i,Length[result]}];
  result
];

(* A finite polynomial numerator is a finite Euler moment, not a parameter
   expansion. For an ORIGINAL complete half line, alpha+beta=-m makes its
   affine distance from the finite endpoint a finite sum of pure powers.
   The declared two-endpoint Mellin functional applies to those orbits.
   A finite original interval cannot acquire that definition by a
   projective change of coordinate. Fixed endpoint poles are treated only
   after the common density's negative powers cancel. *)
sourceEulerBetaCube[expression_,coordinate_,conditions_,completeHalfLine_] := Module[
  {endpoint=Unique["sourceEulerEndpoint$",{Temporary}],kernel,terms,factors,
   alpha,beta,total,coefficient,values={},convergence={},orbit=False,base,power,records={}},
  kernel=expression/.(1-coordinate)->endpoint;
  kernel=kernel/.Power[base_,power_Integer?Positive]/;
      !FreeQ[base,coordinate]&&PolynomialQ[base,coordinate]:>Expand[base^power];
  kernel=Expand[kernel];terms=If[Head[kernel]===Plus,List@@kernel,{kernel}];
  Do[
    factors=If[Head[term]===Times,List@@term,{term}];alpha=1;beta=1;coefficient=1;
    Do[
      {base,power}=If[Head[factor]===Power,List@@factor,{factor,1}];
      Which[FreeQ[factor,coordinate|endpoint],coefficient*=factor,
        base===coordinate&&FreeQ[power,coordinate|endpoint],alpha+=power,
        base===endpoint&&FreeQ[power,coordinate|endpoint],beta+=power,
        True,Return[None,Module]],{factor,factors}];
    {alpha,beta}=Together/@{alpha,beta};total=Together[alpha+beta];
    If[TrueQ[completeHalfLine]&&IntegerQ[total]&&total<=0,orbit=True;Continue[]];
    AppendTo[records,<|"Alpha"->alpha,"Beta"->beta,"Coefficient"->coefficient|>],{term,terms}];
  If[AnyTrue[records,IntegerQ[#["Beta"]]&&#["Beta"]<=0&],
    If[TrueQ[completeHalfLine],Return[None]];
    Return[sourceEndpointEulerSum[records,conditions]]];
  Do[
    {alpha,beta,coefficient}=Lookup[record,{"Alpha","Beta","Coefficient"}];
    If[AnyTrue[{alpha,beta},NumberQ[#]&&!TrueQ[Re[#]>0]&],Return[None,Module]];
    AppendTo[values,coefficient Gamma[alpha]Gamma[beta]/Gamma[alpha+beta]];
    AppendTo[convergence,Re[alpha]>0&&Re[beta]>0],{record,records}];
  <|"Expression"->Total[values],"ConvergenceDomain"->And@@convergence,
    "MellinOrbitUsed"->orbit|>
];

sourceEulerPositivePowers[expression_,variables_List,scope_] := FixedPoint[
  Function[value,Refine[value/.Power[base_,power_]/;
      !FreeQ[base,Alternatives@@variables]&&FreeQ[power,Alternatives@@variables]:>
    Module[{rational=Together[base],factored,factors,positive,other,numerator,denominator},
      numerator=Numerator[rational];denominator=Denominator[rational];
      If[denominator=!=1&&PolynomialQ[numerator,variables]&&PolynomialQ[denominator,variables],
        If[sourceEulerRealSign[denominator,scope]===1,Return[numerator^power denominator^-power,Module]];
        If[sourceEulerRealSign[denominator,scope]===-1,Return[(-numerator)^power(-denominator)^-power,Module]]];
      factored=Factor[rational];
      factors=If[Head[factored]===Times,List@@factored,{factored}];
      positive={};other={};
      Do[Switch[sourceEulerRealSign[factor,scope],1,AppendTo[positive,factor],
        -1,AppendTo[positive,-factor];AppendTo[other,-1],
        _,AppendTo[other,factor]],{factor,factors}];
      If[positive==={},factored^power,
        Times@@(#^power&/@positive) (Times@@other)^power]],scope]],expression];

(* The fibre classifier uses every actual theta involving the coordinate.
   Other supports provide parameter signs. It does not replace the domain
   by a necessary projection or assume a preferred momentum component. *)
sourceEulerFibres[expression_,variables_List,domains_List,conditions_] := Module[
  {factors,arguments,dependent,independent,variable,scope,intervals,body,domain,ordered,kernel},
  If[!FreeQ[expression,_DiracDelta|_Derivative|_IRDelta|_IROnShellDelta|
      _IRPlusDistribution|_Inactive],Return[None]];
  kernel=Refine[expression,conditions&&Element[variables,Reals]];
  If[!FreeQ[kernel,_Piecewise],Return[None]];
  factors=If[Head[kernel]===Times,List@@kernel,{kernel}];
  arguments=Flatten[List@@#&/@Select[factors,Head[#]===HeavisideTheta&]];
  arguments=sourceEulerSupportArguments[arguments,variables,conditions];
  Do[
    variable=variables[[position]];
    dependent=Together/@Select[arguments,!FreeQ[#,variable]&];
    If[!AllTrue[dependent,
        PolynomialQ[#,variable]&&Exponent[#,variable]<=1&],Continue[]];
    body=Times@@Select[factors,Head[#]=!=HeavisideTheta&];
    If[!FreeQ[body,Power[E,arg_]/;!FreeQ[arg,variable]]||
        !FreeQ[body,head_[args___]/;
          MemberQ[{EFTrix`SrivastavaDaoust,EFTrix`GammaNormalizedMeijerG,
            Hypergeometric2F1,Hypergeometric2F1Regularized,HypergeometricPFQ,
            MeijerG},head]&&!FreeQ[{args},variable]],Continue[]];
    independent=Select[arguments,FreeQ[#,variable]&];
    scope=conditions&&Element[variables,Reals]&&And@@Thread[independent>0];
    domain=domains[[position]];
    ordered=Which[domain==={-Infinity,Infinity},True,
      Last[domain]===Infinity,TrueQ[Refine[Element[First[domain],Reals],scope]],
      First[domain]===-Infinity,TrueQ[Refine[Element[Last[domain],Reals],scope]],
      True,TrueQ[Refine[Last[domain]>First[domain],scope]]];
    If[!ordered||dependent==={}&&domain==={-Infinity,Infinity},Continue[]];
    intervals=If[dependent==={},
      {<|"Domain"->domain,"Condition"->True|>},
      integralAffineIntervals[dependent,variable,domain,scope]];
    If[!ListQ[intervals],Continue[]];
    Return[<|"Coordinate"->variable,"Position"->position,"Intervals"->intervals,
      "Body"->body,"OuterSupport"->Times@@(HeavisideTheta/@independent),
      "Scope"->scope|>,Module],{position,Length[variables]}];
  None
];

sourceEulerGuardSupport[guard_,variables_List,conditions_] := Module[
  {clauses=analyticConditionList[Refine[guard,conditions]],free,bound,strict,polynomial},
  free=And@@Select[clauses,FreeQ[#,Alternatives@@variables]&];
  bound=And@@Select[clauses,!FreeQ[#,Alternatives@@variables]&];
  (* These fibres contain only ordinary densities. A branch confined to a
     nonzero polynomial zero set in the remaining coordinates has zero
     Lebesgue measure; it is not a separate endpoint/contact integral. *)
  If[AnyTrue[analyticConditionList[bound],Function[clause,
      If[Head[clause]=!=Equal||Length[clause]=!=2,False,
        polynomial=Numerator[Together[Subtract@@clause]];
        PolynomialQ[polynomial,variables]&&TrueQ[Refine[
          Or@@(#!=0&/@(Last/@CoefficientRules[polynomial,variables])),conditions&&free]]]]],
    Return[{0,free}]];
  strict=integralStrictSupport[bound];
  If[strict===None,Return[None]];
  {strict,free}
];

sourceEulerInterval[body_,variable_,domain_List,conditions_] := Module[
  {coordinate=Unique["sourceEulerCoordinate$",{Temporary}],lower=First[domain],
   upper=Last[domain],rule,jacobian,scope,kernel,value,pair},
  Which[
    FreeQ[domain,_DirectedInfinity]&&TrueQ[Refine[upper>lower,conditions]],
      rule=variable->lower+(upper-lower) coordinate;jacobian=upper-lower,
    upper===Infinity&&lower=!=-Infinity&&TrueQ[Refine[lower>0,conditions]],
      rule=variable->lower/(1-coordinate);jacobian=lower/(1-coordinate)^2,
    upper===Infinity&&lower=!=-Infinity,
      rule=variable->lower+coordinate/(1-coordinate);jacobian=(1-coordinate)^-2,
    lower===-Infinity&&upper=!=Infinity,
      rule=variable->upper-coordinate/(1-coordinate);jacobian=(1-coordinate)^-2,
    True,Return[None]];
  scope=conditions&&0<coordinate<1&&Element[coordinate,Reals];
  kernel=sourceEulerPositivePowers[
    Factor[sourceEulerPositivePowers[(body/.rule) jacobian,{coordinate},scope]],{coordinate},scope];
  value=sourceEulerBetaCube[kernel,coordinate,scope,!FreeQ[domain,_DirectedInfinity]];
  If[AssociationQ[value],Return[{value["Expression"],value["ConvergenceDomain"],value["MellinOrbitUsed"]}]];
  value=mellinBarnesIntegrate[kernel,{coordinate},{{0,1}},scope];
  If[value===None||FailureQ[value],Return[value]];
  pair=analyticConditionalData[value];
  {pair[[1]],pair[[2]],False}
];

(* Eliminate algebraic fibres in the ORIGINAL density before applying an
   Abel Fourier identity. In particular, a Mellin orbit must not be found
   by discarding contact terms of an already transformed Fourier kernel. *)
sourceEulerPeel[expression_,variables_List,domains_List,conditions_] := Module[
  {pair=analyticConditionalData[expression],fibres,outer,outerDomains,values={},
   convergence={},value,guard,kernel,domain,valid,orbit=False,result},
  fibres=sourceEulerFibres[Factor[pair[[1]]],variables,domains,conditions&&pair[[2]]];
  If[!AssociationQ[fibres],Return[<|"Expression"->pair[[1]],"Coordinates"->variables,
    "Domains"->domains,"ConvergenceDomain"->pair[[2]],"MellinOrbitUsed"->False|>]];
  outer=Delete[variables,fibres["Position"]];outerDomains=Delete[domains,fibres["Position"]];
  Do[
    guard=sourceEulerGuardSupport[interval["Condition"],outer,conditions&&pair[[2]]];
    If[guard===None,Return[None,Module]];
    If[guard[[1]]===0,Continue[]];
    value=sourceEulerInterval[fibres["Body"],fibres["Coordinate"],interval["Domain"],
      fibres["Scope"]&&interval["Condition"]];
    If[value===None||FailureQ[value],Return[value,Module]];
    orbit=orbit||value[[3]];
    kernel=fibres["OuterSupport"]guard[[1]]value[[1]];
    domain=analyticIntegralKernel[ConditionalExpression[kernel,value[[2]]],outer,outerDomains,
      conditions&&pair[[2]]&&guard[[2]]];
    If[domain===None||FailureQ[domain],Return[domain,Module]];
    valid=domain[[2]];
    AppendTo[values,Piecewise[{{domain[[1]],guard[[2]]}},0]];
    AppendTo[convergence,Implies[guard[[2]],valid]],{interval,fibres["Intervals"]}];
  kernel=Total[values];valid=pair[[2]]&&And@@convergence;
  If[kernel===0,Return[<|"Expression"->0,"Coordinates"->{},"Domains"->{},
    "ConvergenceDomain"->valid,"MellinOrbitUsed"->orbit|>]];
  result=sourceEulerPeel[kernel,outer,outerDomains,conditions&&valid];
  If[!AssociationQ[result],Return[result]];
  Join[result,<|"ConvergenceDomain"->valid&&result["ConvergenceDomain"],
    "MellinOrbitUsed"->orbit||result["MellinOrbitUsed"]|>]
];

sourceEulerForm[expression_,variables_List,domains_List,conditions_] := Module[
  {peeled=sourceEulerPeel[expression,variables,domains,conditions],value,pair},
  If[!AssociationQ[peeled],Return[peeled]];
  If[peeled["Coordinates"]==={},Return[KeyDrop[peeled,{"Coordinates","Domains"}]]];
  value=mellinBarnesIntegrate[peeled["Expression"],peeled["Coordinates"],peeled["Domains"],
    conditions&&peeled["ConvergenceDomain"]];
  If[value===None||FailureQ[value],Return[value]];
  pair=analyticConditionalData[value];
  <|"Expression"->pair[[1]],"ConvergenceDomain"->peeled["ConvergenceDomain"]&&pair[[2]],
    "MellinOrbitUsed"->peeled["MellinOrbitUsed"]|>
];
