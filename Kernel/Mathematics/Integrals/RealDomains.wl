(* A cylindrical cell is an iterated interval in the declared variable order.
   Finite cells also admit a triangular affine map to a unit cube. These are
   changes of coordinates, not changes of integration order or integral
   formulas. Other real regions retain their ImplicitRegion representation.
   No distribution is removed. *)
ClearAll[integralCellCoordinates,integralCellIntervals];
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


integralDomainValidity[validity_,variables_List,scope_,assumptions_,parameters_List] := Module[
  {condition,domain},
  condition=Block[{$Assumptions=True},Simplify[validity,Assumptions->scope&&assumptions]];
  If[!FreeQ[condition,Alternatives@@variables],
    domain=If[parameters==={} || TrueQ[Block[{$Assumptions=True},
      Simplify[Element[parameters,Reals],Assumptions->assumptions]]],Reals,Complexes];
    condition=With[{v=variables,s=scope,c=condition},Block[{$Assumptions=True},
      Resolve[ForAll[v,Implies[s,c]],domain]]]];
  condition=Block[{$Assumptions=True},Simplify[condition,Assumptions->assumptions]];
  If[condition===False || !FreeQ[condition,Alternatives@@variables] ||
      !FreeQ[condition,_ForAll|_Exists|_Resolve|_Reduce|Undefined|Indeterminate],None,condition]
];
