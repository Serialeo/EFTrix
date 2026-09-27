(* A finite cylindrical cell is an iterated interval in the declared variable
   order. Its triangular affine map to a unit cube is a change of coordinates,
   not a change of integration order or an integral formula. Only a complete
   cell with proved positive widths is transformed. Other real regions retain
   their original ImplicitRegion representation. No distribution is removed. *)
ClearAll[integralCellCoordinates];
integralCellCoordinates[cell_,variables_List,conditions_] := Module[
  {constraints=If[Head[cell]===And,List@@cell,{cell}],pairs={},parts,head,lower,upper,
   rules={},coordinates,jacobian=1,cube=True,width,a,b,remaining,extra},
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
  coordinates=Table[Unique["cellCoordinate$",{Temporary}],Length[variables]];
  remaining=pairs;
  Do[
    lower=Select[remaining,Last[#]===variables[[i]] && FreeQ[First[#],Alternatives@@Drop[variables,i-1]]&];
    upper=Select[remaining,First[#]===variables[[i]] && FreeQ[Last[#],Alternatives@@Drop[variables,i-1]]&];
    If[Length[lower]=!=1 || Length[upper]=!=1,Return[None,Module]];
    {a,b}={First[First[lower]],Last[First[upper]]}/.rules;
    If[!FreeQ[{a,b},_DirectedInfinity],Return[None,Module]];
    width=Together[b-a];
    If[!TrueQ[Simplify[width>0,Assumptions->conditions&&cube]],Return[None,Module]];
    AppendTo[rules,variables[[i]]->a+width coordinates[[i]]];
    jacobian=jacobian width;cube=cube&&0<coordinates[[i]]<1;
    remaining=Complement[remaining,Join[lower,upper]],{i,Length[variables]}];
  extra=And@@(First[#]<Last[#]&/@remaining);
  If[!TrueQ[Simplify[extra,Assumptions->conditions]],Return[None]];
  <|"Coordinates"->coordinates,"Rules"->rules,
    "Jacobian"->Factor[jacobian],"Interior"->cube|>
];

(* Conditions of values cannot be made true by adding them as assumptions.
   This native helper is shared by source-parameter and residual operations.
   Quantification uses the actual domain (continuous or discrete) supplied by
   its owner. An unresolved implication remains an unresolved integral. *)
ClearAll[analyticConditionalData,integralDomainValidity];
analyticConditionalData[expression_] := Module[{parts,used=False,guard,pieces,rest,head=Head[expression]},
  If[FreeQ[expression,_ConditionalExpression],Return[{expression,True}]];
  If[head===ConditionalExpression,
    parts=analyticConditionalData[expression[[1]]];Return[{parts[[1]],parts[[2]]&&expression[[2]]}]];
  If[head===Piecewise,
    pieces=Table[guard=Not[used]&&piece[[2]];used=used||piece[[2]];
      parts=analyticConditionalData[piece[[1]]];{parts[[1]],piece[[2]],Implies[guard,parts[[2]]]},
      {piece,expression[[1]]}];
    rest=analyticConditionalData[expression[[2]]];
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
