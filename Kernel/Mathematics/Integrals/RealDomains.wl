(* A cylindrical cell is an iterated interval in the declared variable order.
   Finite cells also admit a triangular affine map to a unit cube. These are
   changes of coordinates, not changes of integration order or integral
   formulas. Other real regions retain their ImplicitRegion representation.
   No distribution is removed. *)
ClearAll[integralCellCoordinates,integralCellIntervals,integralIntervalScope];

(* Infinite endpoints bound a real integration coordinate; they are not
   scalar parameter values or convergence conditions. This scope also
   preserves reversed intervals and closed distributional endpoints. *)
integralIntervalScope[variable_,{lower_,upper_},closed : (True|False) : False] := Module[{inside},
  inside[lo_,hi_] := And[
    Which[lo===-Infinity,True,lo===Infinity,False,
      closed,lo<=variable,True,lo<variable],
    Which[hi===Infinity,True,hi===-Infinity,False,
      closed,variable<=hi,True,variable<hi]];
  Element[variable,Reals]&&(inside[lower,upper]||inside[upper,lower])
];
ClearAll[integralConstantPhaseQ,integralConeCoordinates,integralSupportArguments,integralStrictSupport,
  integralSupportInterval];

(* For a density with constant phase, Tonelli permits changing integration
   order without cancellations hiding a divergent absolute integral. The
   eventual Euler operations still retain their endpoint convergence domain. *)
integralConstantPhaseQ[expression_,variables_List,conditions_] := Module[
  {factors,arguments,scope,positive,known,clauses},
  factors=If[Head[expression]===Times,List@@expression,{expression}];
  arguments=Cases[factors,HeavisideTheta[v_]:>v];
  scope=conditions&&Element[variables,Reals]&&And@@Thread[arguments>0];
  clauses=If[Head[conditions]===And,List@@conditions,{conditions}];
  known=Join[arguments,Cases[clauses,Greater[a_,b_]:>a-b],Cases[clauses,Less[a_,b_]:>b-a]];
  positive[v_] := TrueQ[Refine[v>0,scope]] ||
    AnyTrue[known,Function[g,With[{ratio=Factor[v/g]},
      TrueQ[Refine[ratio>0,scope]] || AnyTrue[known,TrueQ[Refine[Factor[ratio/#]>0,scope]]&]]]];
  AllTrue[Select[factors,!FreeQ[#,Alternatives@@variables]&&Head[#]=!=HeavisideTheta&],
    TrueQ[Refine[#>=0,scope]] || TrueQ[Refine[#<=0,scope]] ||
      (Head[#]===Power&&TrueQ[Refine[Element[#[[2]],Reals],scope]]&&positive[#[[1]]])&]
];

(* A positive homogeneous linear support fixes the sign of the total
   coordinate. The second coordinate is a fraction, initially unrestricted;
   its actual interval is still determined by all the other supports. *)
integralConeCoordinates[expression_,variables:{_,_},domains_List,conditions_] := Module[
  {arguments,linear,coefficient,factors,a,b,total,fraction,rules,scope,kernel},
  If[domains=!=ConstantArray[{-Infinity,Infinity},2] ||
      !FreeQ[expression,_DiracDelta|_Derivative] ||
      !integralConstantPhaseQ[expression,variables,conditions],Return[None]];
  arguments=Cases[If[Head[expression]===Times,List@@expression,{expression}],HeavisideTheta[v_]:>v];
  Do[
    factors=If[Head[Factor[argument]]===Times,List@@Factor[argument],{Factor[argument]}];
    coefficient=Times@@Select[factors,FreeQ[#,Alternatives@@variables]&];
    linear=If[TrueQ[Refine[coefficient>0,conditions]],Cancel[argument/coefficient],argument];
    If[!PolynomialQ[linear,variables] || (linear/.Thread[variables->0])=!=0 ||
        Max[Total/@(First/@CoefficientRules[linear,variables])]=!=1,Continue[]];
    {a,b}=Coefficient[linear,#]&/@variables;
    If[!TrueQ[Refine[Element[{a,b},Reals]&&a!=0&&b!=0,conditions]],Continue[]];
    total=Unique["totalCoordinate$",{Temporary}];fraction=Unique["fractionCoordinate$",{Temporary}];
    rules=Thread[variables->{total fraction/a,total(1-fraction)/b}];
    scope=conditions&&total>0&&Element[fraction,Reals];
    kernel=(expression/.rules)/.{HeavisideTheta[v_]:>HeavisideTheta[Factor[v]],
      Power[v_,p_]/;!FreeQ[v,total|fraction]:>Factor[v]^p};
    kernel=Refine[kernel total/Abs[a b],scope];
    Return[<|"Expression"->kernel,"Coordinates"->{total,fraction},
      "Domains"->{{0,Infinity},{-Infinity,Infinity}}|>,Module],{argument,arguments}];
  None
];
integralConeCoordinates[_,_,_,_] := None;

(* Each replacement is equivalent on the other supports. Updating one
   argument at a time preserves their conjunction, including empty regions. *)
integralSupportArguments[arguments_List,conditions_] := Module[
  {result=Factor/@arguments,others,scope,factors,positive},
  Do[
    others=Delete[result,i];scope=conditions&&And@@Thread[others>0];
    positive[f_] := TrueQ[Refine[f>0,scope]] ||
      AnyTrue[others,TrueQ[Refine[Factor[f/#]>0,scope]]&];
    factors=If[Head[result[[i]]]===Times,List@@result[[i]],{result[[i]]}];
    result[[i]]=Times@@(Which[positive[#],1,positive[-#],-1,True,#]&/@factors),
    {i,Length[result]}];
  result
];

integralStrictSupport[True] := 1;
integralStrictSupport[False] := 0;
integralStrictSupport[condition_And] := Times@@(integralStrictSupport/@(List@@condition));
integralStrictSupport[condition:(_Less|_Greater)] :=
  Times@@(HeavisideTheta[If[Head[condition]===Less,Last[#]-First[#],First[#]-Last[#]]]&/@
    Partition[List@@condition,2,1]);
integralStrictSupport[condition_Inequality] := Module[{parts=List@@condition},
  If[!AllTrue[parts[[2;; ;;2]],MemberQ[{Less,Greater},#]&],Return[None]];
  Times@@Table[HeavisideTheta[If[parts[[i+1]]===Less,parts[[i+2]]-parts[[i]],
    parts[[i]]-parts[[i+2]]]],{i,1,Length[parts]-2,2}]
];
integralStrictSupport[_] := None;

integralSupportInterval[arguments_List,variable_Symbol,domain_List,conditions_] := Module[
  {dependent,region,parameters,signs,cell,parts,guard,intervals,support,factors,coordinates},
  dependent=Select[arguments,!FreeQ[#,variable]&];
  If[dependent==={},Return[None]];
  region=domain[[1]]<variable<domain[[2]]&&And@@Thread[dependent>0];
  parameters=DeleteCases[DeleteDuplicates@Cases[region,s_Symbol/;Context[s]=!="System`",Infinity],variable];
  If[!TrueQ[Refine[Element[parameters,Reals],conditions]] ||
      !AllTrue[dependent,PolynomialQ[#,Append[parameters,variable]]&],Return[None]];
  (* This interval route solves arrangements of affine hyperplanes, including
     products whose sign selects several cells. Nonlinear algebraic supports
     use the quadratic coordinate route; do not launch an unrestricted CAD
     over every external invariant as an implicit integration fallback. *)
  coordinates=Append[parameters,variable];
  factors=Flatten[(First/@Rest[FactorList[#]])&/@dependent];
  If[!AllTrue[factors,Max[Total/@(First/@CoefficientRules[#,coordinates])]<=1&],Return[None]];
  signs=And@@Map[Which[TrueQ[Refine[#>0,conditions]],#>0,
    TrueQ[Refine[#<0,conditions]],#<0,True,True]&,parameters];
  cell=CylindricalDecomposition[region&&signs,Append[parameters,variable]];
  If[!FreeQ[cell,_CylindricalDecomposition] || Head[cell]===Or,Return[None]];
  parts=If[Head[cell]===And,List@@cell,{cell}];
  guard=And@@Select[parts,FreeQ[#,variable]&];
  intervals=integralCellIntervals[cell,{variable},conditions&&guard];
  If[!ListQ[intervals],Return[None]];
  support=integralStrictSupport[Refine[guard,conditions]];
  If[!FreeQ[support,None],Return[None]];
  <|"Domain"->First[intervals],"Conditions"->conditions&&guard,"Support"->support|>
];

(* One-dimensional affine supports give lower or upper bounds according to
   the sign of the slope. The sign sectors and the chosen extrema form a
   disjoint partition; zero slopes retain their constant-support condition. *)
ClearAll[integralAffineParameters,integralAffineIntervals,integralFactoredAffineIntervals];
integralAffineParameters[expression_,arguments_List,variable_Symbol,domain_List,conditions_] := Module[
  {values={},symbols={},coefficient,polynomial,factors,mapped,support,scope,restore,ratio},
  coefficient[value_] := Module[{v=Factor[value]},
    If[NumberQ[v],Return[v]];
    Do[ratio=Cancel[v/values[[i]]];
      If[MatchQ[ratio,_Integer|_Rational],Return[ratio symbols[[i]],Module]],{i,Length[values]}];
    AppendTo[values,v];AppendTo[symbols,Unique["affineCoefficient$",{Temporary}]];Last[symbols]
  ];
  polynomial[value_] := If[PolynomialQ[value,variable]&&Exponent[value,variable]<=1,
    coefficient[Coefficient[value,variable,0]]+variable coefficient[Coefficient[value,variable,1]],value];
  factors=If[Head[expression]===Times,List@@expression,{expression}];
  mapped=Times@@Map[Function[factor,If[FreeQ[factor,variable],factor,
    If[Head[factor]===Power,polynomial[factor[[1]]]^factor[[2]],polynomial[factor]]]],factors];
  support=polynomial/@arguments;
  If[!TrueQ[Refine[Element[values,Reals],conditions]],Return[None]];
  scope=conditions&&Element[symbols,Reals]&&And@@MapThread[Which[
    TrueQ[Refine[#1>0,conditions]],#2>0,TrueQ[Refine[#1<0,conditions]],#2<0,
    TrueQ[Refine[#1==0,conditions]],#2==0,True,True]&,{values,symbols}];
  restore=Thread[symbols->values];
  <|"Expression"->mapped,"Arguments"->support,"Conditions"->scope,"Restore"->restore,
    "Domain"->(domain/.MapThread[Rule,{values,symbols}])|>
];
integralAffineIntervals[arguments_List,variable_Symbol,domain_List,conditions_] := Module[
  {branches={{ {First[domain]}, {Last[domain]}, True}},next,c0,c1,sectors,lo,hi,
   guard,lower,upper,pieces={},ordering,faces,clauses},
  If[!AllTrue[arguments,PolynomialQ[#,variable]&&Exponent[#,variable]<=1&],Return[None]];
  Do[
    c0=Coefficient[argument,variable,0];c1=Coefficient[argument,variable,1];
    If[!TrueQ[Refine[Element[{c0,c1},Reals],conditions]],Return[None,Module]];
    sectors=Which[TrueQ[Refine[c1>0,conditions]],{1},TrueQ[Refine[c1<0,conditions]],{-1},
      c1===0 || TrueQ[Refine[c1==0,conditions]],{0},True,{1,-1,0}];
    next={};
    Do[
      {lo,hi,guard}=branch;
      Switch[sector,1,guard=guard&&c1>0;lo=Append[lo,-c0/c1],
        -1,guard=guard&&c1<0;hi=Append[hi,-c0/c1],0,guard=guard&&c1==0&&c0>0];
      guard=Refine[guard,conditions];
      If[guard=!=False,AppendTo[next,{lo,hi,guard}]],{branch,branches},{sector,sectors}];
    branches=next,{argument,arguments}];
  Do[
    {lo,hi,guard}=branch;lo=DeleteDuplicates[lo];hi=DeleteDuplicates[hi];
    If[Length[lo]>1,lo=DeleteCases[lo,-Infinity]];
    If[Length[hi]>1,hi=DeleteCases[hi,Infinity]];
    Do[
      lower=lo[[i]];upper=hi[[j]];
      ordering=And@@Join[Table[If[k>i,lower>lo[[k]],lower>=lo[[k]]],{k,Length[lo]}],
        Table[If[k>j,upper<hi[[k]],upper<=hi[[k]]],{k,Length[hi]}]];
      ordering=Refine[guard&&ordering&&lower<upper,conditions];
      If[ordering=!=False,
        faces={ordering};clauses=If[Head[ordering]===And,List@@ordering,{ordering}];
        Do[faces=Flatten[({#/.weak->Apply[If[Head[weak]===LessEqual,Less,Greater],List@@weak],
              #/.weak->Apply[Equal,List@@weak]}&/@faces),1],
          {weak,Select[clauses,MatchQ[#,_LessEqual|_GreaterEqual]&]}];
        faces=DeleteCases[Refine[#,conditions]&/@faces,False];
        pieces=Join[pieces,(<|"Domain"->{lower,upper},"Condition"->#|>&/@faces)]],
      {i,Length[lo]},{j,Length[hi]}],{branch,branches}];
  pieces
];

(* A product of real affine factors selects sign cells of the same affine
   arrangement. Enumerate those signs, retain the parameter-only sign of
   every support, and use the existing disjoint interval construction.
   Zeros of a factor are excluded by the original strict support itself. *)
integralFactoredAffineIntervals[arguments_List,variable_Symbol,domain_List,conditions_] := Module[
  {records={},linear={},factors,coefficient,powers,base,power,index,guard,
   intervals,pieces={}},
  If[AllTrue[arguments,PolynomialQ[#,variable]&&Exponent[#,variable]<=1&],
    Return[integralAffineIntervals[arguments,variable,domain,conditions]]];
  Do[
    If[!PolynomialQ[argument,variable],Return[None,Module]];
    factors=FactorList[argument];coefficient=1;powers={};
    Do[
      {base,power}=factor;
      If[FreeQ[base,variable],coefficient*=base^power;Continue[]];
      If[!PolynomialQ[base,variable]||Exponent[base,variable]=!=1||
          !TrueQ[Refine[Element[base,Reals],conditions&&Element[variable,Reals]]],Return[None,Module]];
      If[!MemberQ[linear,base],AppendTo[linear,base]];
      index=First@FirstPosition[linear,base,None,{1}];AppendTo[powers,{index,power}],
      {factor,factors}];
    AppendTo[records,{coefficient,powers}],{argument,arguments}];
  Do[
    guard=Refine[And@@Map[Function[record,
      First[record] Times@@(signs[[First[#]]]^Last[#]&/@Last[record])>0],records],conditions];
    If[guard===False,Continue[]];
    intervals=integralAffineIntervals[signs linear,variable,domain,conditions&&guard];
    If[!ListQ[intervals],Return[intervals,Module]];
    pieces=Join[pieces,Append[#,"Condition"->(guard&&#["Condition"])]&/@intervals],
    {signs,Tuples[{-1,1},Length[linear]]}];
  DeleteDuplicates[pieces]
];

(* A real affine expression c0+c1 p fixes p to be real when its known
   coefficients are real and c1 is nonzero. Expose this consequence before
   constructing real regions; scaled external invariants need no new input. *)
ClearAll[integralRealConditions];
integralRealConditions[conditions_] := Module[{clauses,real,parameters,scope=conditions,changed=True,c0,c1},
  clauses=If[Head[conditions]===And,List@@conditions,{conditions}];
  real=Flatten[Cases[clauses,Element[e_,Reals]:>
    If[MemberQ[{Alternatives,List},Head[e]],List@@e,{e}]]];
  parameters=DeleteDuplicates@Cases[real,s_Symbol/;Context[s]=!="System`",Infinity];
  While[changed,
    changed=False;
    Do[
      If[TrueQ[Refine[Element[p,Reals],scope]],Continue[]];
      Do[
        If[!PolynomialQ[e,p] || Exponent[e,p]=!=1,Continue[]];
        c0=Coefficient[e,p,0];c1=Coefficient[e,p,1];
        If[TrueQ[Refine[Element[{c0,c1},Reals]&&c1!=0,scope]],
          scope=scope&&Element[p,Reals];changed=True;Break[]],{e,real}],
      {p,parameters}]];
  scope
];

integralCellIntervals[cell_,variables_List,conditions_] := Module[
  {constraints=If[Head[cell]===And,List@@cell,{cell}],pairs={},parts,head,lower,upper,
   domains={},scope=True,a,b,remaining,extra},
  Do[
    If[constraint===True,Continue[]];
    If[AtomQ[constraint],Return[None,Module]];
    head=Head[constraint];parts=List@@constraint;
    Which[
      MemberQ[{Less,LessEqual},head],pairs=Join[pairs,Partition[parts,2,1]],
      MemberQ[{Greater,GreaterEqual},head],pairs=Join[pairs,Reverse/@Partition[parts,2,1]],
      head===Inequality && AllTrue[parts[[2;; ;;2]],MemberQ[{Less,LessEqual,Greater,GreaterEqual},#]&],
        pairs=Join[pairs,Table[If[MemberQ[{Less,LessEqual},parts[[j+1]]],
          parts[[{j,j+2}]],parts[[{j+2,j}]]],{j,1,Length[parts]-2,2}]],
      FreeQ[constraint,Alternatives@@variables] && TrueQ[Simplify[constraint,Assumptions->conditions]],Null,
      True,Return[None,Module]],{constraint,constraints}];
  remaining=pairs;
  Do[
    lower=Select[remaining,Last[#]===variables[[i]] && FreeQ[First[#],Alternatives@@Drop[variables,i-1]]&];
    upper=Select[remaining,First[#]===variables[[i]] && FreeQ[Last[#],Alternatives@@Drop[variables,i-1]]&];
    If[Length[lower]>1 || Length[upper]>1,Return[None,Module]];
    {a,b}={If[lower==={},-Infinity,First[First[lower]]],
      If[upper==={},Infinity,Last[First[upper]]]};
    If[!TrueQ[Simplify[a<b,Assumptions->conditions&&scope]],Return[None,Module]];
    AppendTo[domains,{a,b}];scope=scope&&a<variables[[i]]<b;
    remaining=Complement[remaining,Join[lower,upper]],{i,Length[variables]}];
  extra=And@@(First[#]<Last[#]&/@remaining);
  If[!TrueQ[Simplify[extra,Assumptions->conditions]],Return[None]];
  domains
];

integralCellCoordinates[cell_,variables_List,conditions_] := Module[
  {domains=integralCellIntervals[cell,variables,conditions],rules={},coordinates,
   jacobian=1,cube=True,a,b,width},
  If[domains===None || !FreeQ[domains,_DirectedInfinity],Return[None]];
  coordinates=Table[Unique["cellCoordinate$",{Temporary}],Length[variables]];
  Do[
    {a,b}=domains[[i]]/.rules;width=Together[b-a];
    AppendTo[rules,variables[[i]]->a+width coordinates[[i]]];
    jacobian=jacobian width;cube=cube&&0<coordinates[[i]]<1,
    {i,Length[variables]}];
  <|"Coordinates"->coordinates,"Rules"->rules,
    "Jacobian"->Factor[jacobian],"Interior"->cube|>
];

(* A rational special-function argument with a pole at a finite endpoint
   becomes polynomial after the corresponding projective coordinate change.
   Only this one coordinate changes; outer variables remain parameters.
   Both orientations use the positive Jacobian on the positive real axis. *)
ClearAll[integralProjectiveCoordinate];
integralProjectiveCoordinate[expression_,variable_Symbol,{lower_,upper_},conditions_] := Module[
  {arguments,argument,numerator,denominator,endpoint=None,coordinate,rule,jacobian,kernel},
  If[!FreeQ[{lower,upper},variable|_DirectedInfinity] ||
      !FreeQ[expression,_DiracDelta|_Derivative] ||
      !TrueQ[Refine[Element[{lower,upper},Reals]&&lower<upper,conditions]],Return[None]];
  arguments=DeleteDuplicates@Flatten[Cases[expression,
    head_Symbol[args___] /; !MemberQ[{Plus,Times,Power},head] &&
      MemberQ[Attributes[head],NumericFunction] :> {args},{0,Infinity}],1];
  arguments=Join[arguments,Cases[expression,HoldPattern[Power[E,argument_]]:>argument,{0,Infinity}]];
  (* A rational endpoint pole can be inside an algebraic power, e.g. a
     Bessel or Fourier argument Sqrt[x/(1-x)]. The same exact projective
     coordinate removes that pole without expanding the special function. *)
  arguments=DeleteDuplicates@Join[arguments,Cases[arguments,
    HoldPattern[Power[base_,power_]] /; FreeQ[power,variable] && !FreeQ[base,variable] :> base,
    {0,Infinity}]];
  Do[
    If[FreeQ[argument,variable],Continue[]];
    {numerator,denominator}=Through[{Numerator,Denominator}[Together[argument]]];
    If[!PolynomialQ[numerator,variable] || !PolynomialQ[denominator,variable] ||
        Exponent[numerator,variable]>1 || Exponent[denominator,variable]=!=1,Continue[]];
    endpoint=SelectFirst[{lower,upper},
      TrueQ[Refine[(denominator/.variable->#)==0 &&
        (numerator/.variable->#)!=0,conditions]]&,None];
    If[endpoint=!=None,Break[]],{argument,arguments}];
  If[endpoint===None,Return[None]];
  coordinate=Unique["projectiveCoordinate$",{Temporary}];
  rule=variable->If[endpoint===lower,
    (lower coordinate+upper)/(1+coordinate),(upper coordinate+lower)/(1+coordinate)];
  jacobian=(upper-lower)/(1+coordinate)^2;
  kernel=FullSimplify[jacobian (expression/.rule),Assumptions->conditions&&coordinate>0];
  {kernel,coordinate,{0,Infinity}}
];

(* Conditions of values cannot be made true by adding them as assumptions.
   This native helper is shared by source-parameter and residual operations.
   Quantification uses the actual domain (continuous or discrete) supplied by
   its owner. An unresolved implication remains an unresolved integral. *)
ClearAll[analyticConditionalData,analyticReducePiecewise,integralDomainValidity];

(* Native special functions can introduce exceptional integer branches even
   when the integral's open convergence domain excludes them. Reduce over
   Complexes keeps Re/Im constraints and integer conditions together; merely
   assuming every parameter real would change the regulator domain. Remove
   only branches whose intersection with the supplied domain is empty. *)
analyticReducePiecewise[expression_,conditions_] := Module[{head=Head[expression],parameters,pieces},
  If[AtomQ[expression] || FreeQ[expression,_Piecewise],Return[expression]];
  If[MemberQ[{Function,Integrate,Sum,Product,Limit,Inactive[Integrate],Inactive[Sum],
      Inactive[Product],Inactive[Limit],ImplicitRegion},head],Return[expression]];
  If[head===Piecewise,
    parameters=DeleteDuplicates@Cases[{conditions,expression[[1,All,2]]},
      symbol_Symbol /; Context[symbol]=!="System`",Infinity];
    pieces=Select[expression[[1]],!TrueQ[Block[{$Assumptions=True},
      Reduce[conditions&&#[[2]],parameters,Complexes]]===False]&];
    Return[Piecewise[({analyticReducePiecewise[#[[1]],conditions&&#[[2]]],#[[2]]}&/@pieces),
      analyticReducePiecewise[If[Length[expression]===2,expression[[2]],0],conditions]]]];
  Map[analyticReducePiecewise[#,conditions]&,expression]
];

analyticConditionalData[expression_] := Module[{parts,used=False,guard,pieces,rest,head=Head[expression]},
  If[FreeQ[expression,_ConditionalExpression],Return[{expression,True}]];
  If[head===ConditionalExpression,
    parts=analyticConditionalData[expression[[1]]];Return[{parts[[1]],parts[[2]]&&expression[[2]]}]];
  If[head===Piecewise,
    pieces=Table[guard=Not[used]&&piece[[2]];used=used||piece[[2]];
      parts=analyticConditionalData[piece[[1]]];{parts[[1]],piece[[2]],Implies[guard,parts[[2]]]},
      {piece,expression[[1]]}];
    rest=analyticConditionalData[If[Length[expression]===2,expression[[2]],0]];
    Return[{Piecewise[Take[#,2]&/@pieces,rest[[1]]],
      And@@Append[pieces[[All,3]],Implies[Not[used],rest[[2]]]]}]];
  If[MemberQ[{EFTrix`IRDeclaredIntegral,Function,Inactive,Integrate,Sum,Product,Limit,
      Inactive[Integrate],Inactive[Sum],Inactive[Product],Inactive[Limit],EFTrix`IRAlgebraSpace,EFTrix`IRTensor,EFTrix`IRMomentum,
      EFTrix`IRExternalVector,EFTrix`IRScalarParameter},head],Return[{expression,True}]];
  If[AtomQ[expression],Return[{expression,True}]];
  parts=analyticConditionalData/@(List@@expression);
  {head@@(First/@parts),And@@(Last/@parts)}
];


(* Universal validity is checked per validity clause and per branch of the
   region's top-level disjunctions; both splittings are equivalences.
   Quantifier elimination receives only region clauses of degree at most two
   in every bound coordinate (the virtual-substitution class). Omitting other
   clauses weakens the premise, so a proof stays a proof and an unproved
   clause leaves the integral unresolved. No unrestricted CAD is launched
   over a nonlinear region. *)
ClearAll[integralQuadraticClauseQ,integralDomainBranches,
  integralRationalRegion,integralAffineSupportConsequences];

(* A rational inequality describes a real region only where its denominator
   is nonzero. Resolve must receive that region as a polynomial predicate:
   an undefined denominator in the antecedent is not its false complement.
   Even real denominator factors contribute a nonzero condition, not a sign.
   Keeping them separate also avoids doubling the degree of a square. *)
integralRationalRegion[condition:(True|False),_List,_] := condition;
integralRationalRegion[condition:(_And|_Or|_Not|_Implies|_Equivalent),variables_List,assumptions_] :=
  Map[integralRationalRegion[#,variables,assumptions]&,condition];
integralRationalRegion[condition_,variables_List,assumptions_] := Module[
  {head=Head[condition],value,numerator,denominator,coefficients,factors,sign=1,nonzero={},base,power},
  If[!MemberQ[{Greater,Less,GreaterEqual,LessEqual,Equal,Unequal},head]||Length[condition]=!=2,
    Return[condition]];
  value=Together[Subtract@@condition];denominator=Denominator[value];
  If[FreeQ[denominator,Alternatives@@variables],Return[condition]];
  numerator=Numerator[value];
  If[!PolynomialQ[numerator,variables]||!PolynomialQ[denominator,variables],Return[condition]];
  coefficients=Join[Last/@CoefficientRules[numerator,variables],Last/@CoefficientRules[denominator,variables]];
  If[!TrueQ[Refine[Element[coefficients,Reals],assumptions]],Return[condition]];
  factors=FactorList[denominator];
  Do[
    {base,power}=factor;AppendTo[nonzero,base!=0];
    sign*=If[TrueQ[Refine[Element[base,Reals],assumptions&&Element[variables,Reals]]],
      base^Mod[power,2],base^power],{factor,factors}];
  And@@Append[nonzero,head[If[MemberQ[{Equal,Unequal},head],numerator,numerator sign],0]]
];

(* Positive affine supports with opposite slopes imply a positive sum
   independent of that coordinate. Retain this low-degree consequence
   before selecting a bounded quantifier-elimination class. *)
integralAffineSupportConsequences[clauses_List,variables_List] := Module[
  {arguments,pairs,sums={},left,right,sum},
  arguments=DeleteDuplicates@Cases[clauses,
    condition:(Greater|Less)[_,_]:>If[Head[condition]===Greater,
      Subtract@@condition,-Subtract@@condition],{1}];
  Do[
    pairs=Subsets[Select[arguments,PolynomialQ[#,variable]&&Exponent[#,variable]===1&],{2}];
    Do[
      {left,right}=pair;
      If[Together[Coefficient[left,variable]+Coefficient[right,variable]]=!=0,Continue[]];
      sum=Together[left+right];
      If[integralQuadraticClauseQ[sum>0,variables],AppendTo[sums,sum>0]],
      {pair,pairs}],{variable,variables}];
  DeleteDuplicates@Join[clauses,sums]
];

integralQuadraticClauseQ[clause_,variables_List] := Which[
  FreeQ[clause,Alternatives@@variables] || MatchQ[clause,Element[_,Reals]],True,
  MatchQ[clause,(Greater|Less|GreaterEqual|LessEqual|Equal|Unequal)[_,_]],
    With[{value=Together[Subtract@@clause]},
      AllTrue[{Numerator[value],Denominator[value]},
        PolynomialQ[#,variables] && AllTrue[variables,Function[x,Exponent[#,x]<=2]]&]],
  True,False];
integralDomainBranches[clauses_List,variables_List,assumptions_] := DeleteDuplicates[
  Select[analyticConditionList[integralRationalRegion[
    And@@integralAffineSupportConsequences[#,variables],variables,assumptions]],
    integralQuadraticClauseQ[#,variables]&]&/@Fold[
    Function[{branches,clause},If[Head[clause]===Or,
      Flatten[Table[Join[branch,analyticConditionList[disjunct]],
        {branch,branches},{disjunct,DeleteDuplicates[List@@clause]}],1],
      Append[#,clause]&/@branches]],
    {{}},clauses]];

integralDomainValidity[validity_,variables_List,scope_,assumptions_,parameters_List] := Module[
  {condition,domain,branches,region=integralRationalRegion[scope,variables,assumptions]},
  condition=Block[{$Assumptions=True},Simplify[validity,Assumptions->region&&assumptions]];
  If[!FreeQ[condition,Alternatives@@variables],
    domain=If[parameters==={} || TrueQ[Block[{$Assumptions=True},
      Simplify[Element[parameters,Reals],Assumptions->assumptions]]],Reals,Complexes];
    branches=integralDomainBranches[analyticConditionList[scope],variables,assumptions];
    condition=And@@Map[Function[target,If[FreeQ[target,Alternatives@@variables],target,
      And@@Map[Function[branch,
        With[{v=Select[variables,!FreeQ[{branch,target},#]&],s=And@@branch,c=target},
          Block[{$Assumptions=True},Resolve[ForAll[v,Implies[s,c]],domain]]]],branches]]],
      analyticConditionList[condition]]];
  condition=Block[{$Assumptions=True},Simplify[condition,Assumptions->assumptions]];
  If[condition===False || !FreeQ[condition,Alternatives@@variables] ||
      !FreeQ[condition,_ForAll|_Exists|_Resolve|_Reduce|Undefined|Indeterminate],None,condition]
];
