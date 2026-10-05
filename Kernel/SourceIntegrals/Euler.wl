(* Exact affine fibres of an ordinary supported density. The inequalities
   select disjoint intervals before an Euler identity is applied. Finite
   intervals and half lines retain the absolute coordinate Jacobian and all
   principal powers. Admission requires closure of the entire integral. *)
ClearAll[sourceEulerPositivePowers,sourceEulerFibres,sourceEulerInterval,
  sourceEulerForm,sourceEulerGuardSupport,sourceEulerBetaCube,
  sourceEulerSupportArguments,sourceEulerPeel,sourceEulerRealSign,sourceEulerFibreCandidateQ];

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

(* The complete density is combined before either Euler endpoint is removed.
   A projective coordinate change cannot give an individual pure power a
   value: both endpoints retain the common auxiliary family. *)
sourceEulerBetaCube[expression_,coordinate_,conditions_] := Module[
  {endpoint=Unique["sourceEulerEndpoint$",{Temporary}],kernel,terms,factors,
   polynomial,monomials,density,coefficient,degrees,records={}},
  kernel=expression/.(1-coordinate)->endpoint;
  terms=sourceEulerAffineProducts[kernel,{coordinate,endpoint}];
  Do[
    factors=If[Head[term]===Times,List@@term,{term}];
    polynomial=Times@@Select[factors,PolynomialQ[#,{coordinate,endpoint}]&];
    monomials=polynomialCoordinateCoefficients[polynomial,{coordinate,endpoint}];
    If[monomials==={},Continue[]];
    density=Times@@Select[factors,!PolynomialQ[#,{coordinate,endpoint}]&];
    degrees=sourceFourierHomogeneousDegrees[density,{coordinate,endpoint},
      conditions&&Element[endpoint,Reals]&&endpoint>0];
    If[degrees===None,Return[None,Module]];
    coefficient=density/.{coordinate->1,endpoint->1};
    records=Join[records,Map[Function[monomial,With[{powers=degrees+First[monomial]+1},
      <|"Alpha"->Together[powers[[1]]],"Beta"->Together[powers[[2]]],
        "Coefficient"->coefficient Last[monomial]|>]],monomials]],{term,terms}];
  sourceEndpointEulerSum[records,conditions]
];

(* A changed coordinate can repeat the same rational power in many numerator
   monomials. Share its algebra and sign proof within this invocation only;
   a different support or coordinate set starts a fresh computation. *)
sourceEulerPositivePowers[expression_,variables_List,scope_] := Module[{factorPower,realSign},
  realSign[value_] := realSign[value]=sourceEulerRealSign[value,scope];
  factorPower[base_,power_] := factorPower[base,power]=
    Module[{rational=Together[base],factored,factors,positive,other,numerator,denominator},
      numerator=Numerator[rational];denominator=Denominator[rational];
      If[denominator=!=1&&PolynomialQ[numerator,variables]&&PolynomialQ[denominator,variables],
        If[realSign[denominator]===1,Return[numerator^power denominator^-power,Module]];
        If[realSign[denominator]===-1,Return[(-numerator)^power(-denominator)^-power,Module]]];
      factored=Factor[rational];
      factors=If[Head[factored]===Times,List@@factored,{factored}];
      positive={};other={};
      Do[Switch[realSign[factor],1,AppendTo[positive,factor],
        -1,AppendTo[positive,-factor];AppendTo[other,-1],
        _,AppendTo[other,factor]],{factor,factors}];
      If[positive==={},factored^power,
        Times@@(#^power&/@positive) (Times@@other)^power]];
  WithCleanup[FixedPoint[Function[value,Refine[value/.Power[base_,power_]/;
      !FreeQ[base,Alternatives@@variables]&&FreeQ[power,Alternatives@@variables]:>
        factorPower[base,power],scope]],expression],Clear[factorPower,realSign]]
];

(* The fibre classifier uses every actual theta involving the coordinate.
   Other supports provide parameter signs. It does not replace the domain
   by a necessary projection or assume a preferred momentum component. *)
sourceEulerFibreCandidateQ[body_,variable_] :=
  FreeQ[body,Power[E,arg_]/;!FreeQ[arg,variable]]&&
    FreeQ[body,head_[args___]/;
      MemberQ[{EFTrix`KampeDeFeriet,EFTrix`SrivastavaDaoust,EFTrix`GammaNormalizedMeijerG,
        AppellF1,Hypergeometric2F1,Hypergeometric2F1Regularized,HypergeometricPFQ,
        MeijerG},head]&&!FreeQ[{args},variable]];

sourceEulerFibres[expression_,variables_List,domains_List,conditions_,candidates_List] := Module[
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
    (* An iterated outer bound can depend on an earlier coordinate. Such a
       coordinate cannot be deleted without first changing the joint cell. *)
    If[!FreeQ[Delete[domains,position],variable],Continue[]];
    dependent=Together/@Select[arguments,!FreeQ[#,variable]&];
    If[!AllTrue[dependent,PolynomialQ[#,variable]&],Continue[]];
    body=Times@@Select[factors,Head[#]=!=HeavisideTheta&];
    If[!sourceEulerFibreCandidateQ[body,variable],Continue[]];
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
      integralFactoredAffineIntervals[dependent,variable,domain,scope]];
    If[!ListQ[intervals],Continue[]];
    Return[<|"Coordinate"->variable,"Position"->position,"Intervals"->intervals,
      "Body"->body,"OuterSupport"->Times@@(HeavisideTheta/@independent),
      "Scope"->scope|>,Module],
    {position,Select[Range[Length[variables]],MemberQ[candidates,variables[[#]]]&]}];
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
   upper=Last[domain],rule,jacobian,scope,kernel,value,pair,valid=True,
   factors,coefficient,density},
  Which[
    FreeQ[domain,_DirectedInfinity]&&TrueQ[Refine[upper>lower,conditions]],
      rule=variable->lower+(upper-lower) coordinate;jacobian=upper-lower,
    upper===Infinity&&lower=!=-Infinity&&lower=!=0&&TrueQ[Refine[lower>=0,conditions]],
      valid=lower!=0;rule=variable->lower/(1-coordinate);jacobian=lower/(1-coordinate)^2,
    upper===Infinity&&lower=!=-Infinity,
      rule=variable->lower+coordinate/(1-coordinate);jacobian=(1-coordinate)^-2,
    lower===-Infinity&&upper=!=Infinity,
      rule=variable->upper-coordinate/(1-coordinate);jacobian=(1-coordinate)^-2,
    True,Return[None]];
  scope=conditions&&valid&&0<coordinate<1&&Element[coordinate,Reals];
  (* Outer-variable coefficients do not participate in this one-dimensional
     Euler identity. Keep their existing analytic branches intact instead
     of repeatedly simplifying them with the transformed fibre. *)
  factors=If[Head[body]===Times,List@@body,{body}];
  coefficient=Times@@Select[factors,FreeQ[#,variable]&];
  density=Times@@Select[factors,!FreeQ[#,variable]&];
  kernel=sourceEulerPositivePowers[
    sourceConeFactorDensity[sourceEulerPositivePowers[(density/.rule) jacobian,{coordinate},scope]],
    {coordinate},scope];
  value=sourceEulerBetaCube[kernel,coordinate,scope];
  If[AssociationQ[value],Return[{coefficient value["Expression"],valid&&value["ConvergenceDomain"]}]];
  value=sourceEulerAffinePowerForm[kernel,coordinate,scope];
  If[AssociationQ[value],Return[{coefficient value["Expression"],valid&&value["ConvergenceDomain"]}]];
  value=mellinBarnesIntegrate[kernel,{coordinate},{{0,1}},scope];
  If[value===None||FailureQ[value],Return[value]];
  pair=analyticConditionalData[value];
  {coefficient pair[[1]],valid&&pair[[2]]}
];

(* Eliminate algebraic fibres in the ORIGINAL density before applying an
   Abel Fourier identity. In particular, a Mellin orbit must not be found
   by discarding contact terms of an already transformed Fourier kernel. *)
sourceEulerPeel[expression_,variables_List,domains_List,conditions_,candidates_List] := Module[
  {pair=analyticConditionalData[expression],fibres,outer,outerDomains,values={},
   convergence={},value,guard,kernel,domain,valid,result},
  If[DisjointQ[candidates,variables],Return[<|"Expression"->pair[[1]],"Coordinates"->variables,
    "Domains"->domains,"ConvergenceDomain"->pair[[2]]|>]];
  fibres=sourceEulerFibres[Factor[pair[[1]]],variables,domains,conditions&&pair[[2]],candidates];
  If[!AssociationQ[fibres],Return[<|"Expression"->pair[[1]],"Coordinates"->variables,
    "Domains"->domains,"ConvergenceDomain"->pair[[2]]|>]];
  outer=Delete[variables,fibres["Position"]];outerDomains=Delete[domains,fibres["Position"]];
  Do[
    guard=sourceEulerGuardSupport[interval["Condition"],outer,conditions&&pair[[2]]];
    If[guard===None,Return[None,Module]];
    If[guard[[1]]===0,Continue[]];
    value=sourceEulerInterval[fibres["Body"],fibres["Coordinate"],interval["Domain"],
      fibres["Scope"]&&interval["Condition"]];
    If[value===None||FailureQ[value],Return[value,Module]];
    kernel=fibres["OuterSupport"]guard[[1]]value[[1]];
    domain=analyticIntegralKernel[ConditionalExpression[kernel,value[[2]]],outer,outerDomains,
      conditions&&pair[[2]]&&guard[[2]]];
    If[domain===None||FailureQ[domain],Return[domain,Module]];
    valid=domain[[2]];
    AppendTo[values,Piecewise[{{domain[[1]],guard[[2]]}},0]];
    AppendTo[convergence,Implies[guard[[2]],valid]],{interval,fibres["Intervals"]}];
  kernel=Total[values];valid=pair[[2]]&&And@@convergence;
  If[kernel===0,Return[<|"Expression"->0,"Coordinates"->{},"Domains"->{},
    "ConvergenceDomain"->valid|>]];
  result=sourceEulerPeel[kernel,outer,outerDomains,conditions&&valid,Intersection[candidates,outer]];
  If[!AssociationQ[result],Return[result]];
  Join[result,<|"ConvergenceDomain"->valid&&result["ConvergenceDomain"]|>]
];

sourceEulerForm[expression_,variables_List,domains_List,conditions_] := Module[
  {peeled=sourceEulerPeel[expression,variables,domains,conditions,variables],value,pair},
  If[!AssociationQ[peeled],Return[peeled]];
  If[peeled["Coordinates"]==={},Return[KeyDrop[peeled,{"Coordinates","Domains"}]]];
  value=mellinBarnesIntegrate[peeled["Expression"],peeled["Coordinates"],peeled["Domains"],
    conditions&&peeled["ConvergenceDomain"]];
  If[value===None||FailureQ[value],Return[value]];
  pair=analyticConditionalData[value];
  <|"Expression"->pair[[1]],"ConvergenceDomain"->peeled["ConvergenceDomain"]&&pair[[2]]|>
];

(* A finite Dirichlet simplex with powers of its three complementary sums.
   The normalized Gamma array follows directly from the Dirichlet moments;
   the origin germ continues radially to the positive endpoint (1,1,1). *)
sourceEulerSimplexRecords[expression_,coordinates:{_,_},length_,conditions_] := Module[
  {x=coordinates[[1]],y=coordinates[[2]],bases,kernel,terms,records={},
   coefficient,powers,factors,base,power,position,ratio,interior},
  bases={x,y,length-x-y,length-x,length-y,x+y};
  interior=conditions&&Element[coordinates,Reals]&&x>0&&y>0&&x+y<length;
  kernel=sourceEulerPositivePowers[Factor[expression],coordinates,interior];
  kernel=kernel/.Power[base_,power_]/;
    !FreeQ[base,Alternatives@@coordinates]&&FreeQ[power,Alternatives@@coordinates]&&
      PolynomialQ[base,coordinates]:>Module[{parts,signs},
        parts=Factor[base];parts=If[Head[parts]===Times,List@@parts,{parts}];
        signs=sourceEulerRealSign[#,interior]&/@parts;
        If[Length[parts]>1&&!MemberQ[signs,0]&&Times@@signs===1,
          Times@@MapThread[(#1 #2)^power&,{parts,signs}],base^power]];
  kernel=kernel/.Power[base_,power_Integer?Positive]/;
    !FreeQ[base,Alternatives@@coordinates]&&PolynomialQ[base,coordinates]:>Expand[base^power];
  terms=If[Head[Expand[kernel]]===Plus,List@@Expand[kernel],{Expand[kernel]}];
  Do[
    coefficient=1;powers=ConstantArray[0,6];
    factors=If[Head[term]===Times,List@@term,{term}];
    Do[
      {base,power}=If[Head[factor]===Power,List@@factor,{factor,1}];
      If[FreeQ[factor,Alternatives@@coordinates],coefficient*=factor;Continue[]];
      If[!FreeQ[power,Alternatives@@coordinates],Return[None,Module]];
      position=SelectFirst[Range[6],Function[i,
        ratio=Together[base/bases[[i]]];
        FreeQ[ratio,Alternatives@@coordinates]&&
          (IntegerQ[power]||TrueQ[Refine[ratio>0,conditions]])],None];
      If[position===None,Return[None,Module]];
      coefficient*=Together[base/bases[[position]]]^power;
      powers[[position]]+=power,{factor,factors}];
    AppendTo[records,<|"Coefficient"->coefficient,"Powers"->(Together/@powers)|>],
    {term,DeleteCases[terms,0]}];
  records
];

sourceEulerSimplexDomain[record_Association] := With[
  {p=record["Powers"]},
  And@@Thread[Re[Take[p,3]]>-1]&&
    Re[p[[2]]+p[[3]]+p[[4]]]>-2&&
    Re[p[[1]]+p[[3]]+p[[5]]]>-2&&
    Re[p[[1]]+p[[2]]+p[[6]]]>-2
];

sourceEulerSimplexValue[record_Association,length_] := Module[
  {p=record["Powers"],alpha,rows,upper,lower,arguments,boundary,form},
  alpha=Take[p,3]+1;rows=IdentityMatrix[3];
  upper=Join[MapThread[List,{alpha,rows}],
    MapThread[List,{-Drop[p,3],rows}]];
  lower={{Total[alpha],{1,1,1}}};arguments=If[#===0,0,1]&/@Drop[p,3];
  boundary={{0,0,0},rows};
  form=mellinBarnesAnalyticForm[<|"Variables"->{},"Scales"->{},
    "Numerator"->{},"Denominator"->{},"Conditions"->True,"ValueConditions"->True,
    "Prefactor"->record["Coefficient"]length^(Total[p]+2)*
      Times@@Gamma[alpha]/Gamma[Total[alpha]],
    "NormalizedUpper"->upper,"NormalizedLower"->lower,
    "Arguments"->arguments,"Boundary"->boundary|>,True];
  First[analyticConditionalData[mellinBarnesFormValue[form]]]
];
