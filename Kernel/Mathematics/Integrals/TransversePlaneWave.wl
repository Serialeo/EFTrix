(* Rotational average of a transverse plane wave. A vector w whose metric is
   the orthogonal complement of a basis B in a parent space may enter an
   integrand only through phases Exp[I w.W + r], linear in w. When every other
   vector of the integrand, of its definitions and of its time direction lies
   in the span of B, the integral over the full Lebesgue measure of the
   integration vectors is invariant under rotations of the complement, and the
   phase may be replaced by its average over them:
     <Exp[I w.W]> = Hypergeometric0F1[dT/2, -(w.w)(W⊥.W⊥)/4],
   dT the dimension of the complement, W⊥ the part of W orthogonal to B, all
   products in the parent metric. The scalar w.w, in which a function of
   rotational invariants may also depend on w, becomes a new parameter, so w
   no longer enters the integrand; its definition is returned as an invariant.
   An integrand outside this form is returned as None. *)
ClearAll[transversePlaneWaveVectors,transversePlaneWave];

(* The vectors an expression contains after the vector definitions. *)
transversePlaneWaveVectors[expression_,definitions_List] := With[{vectors=Keys[$vectorGeometry["Vectors"]]},
  Select[vectors,!FreeQ[expression/.definitions,#]&]];

transversePlaneWave[input_Association,loops_List] := vectorIntegralScope[input,Module[
  {expression=input["Expression"],definitions=Lookup[input["Geometry"],"VectorDefinitions",{}],
   phases,isolated,candidates,w,metric,parent,basis,dimension,others,tau,coefficients,
   vectorsW,square,gram,inverse,projected,invariant,conditions,rules,averaged},
  phases=DeleteDuplicates@Cases[expression,Power[E,x_]/;vectorIntegralContainsQ[x,loops]:>x,{0,Infinity}];
  isolated[v_] := expression/.{Power[E,x_]/;!FreeQ[x,v]:>1,Dot[v,_,v]:>1};
  candidates=Select[Keys[$vectorGeometry["Vectors"]],Function[v,
    !MemberQ[loops,v] && KeyExistsQ[$vectorGeometry["Metrics"][$vectorGeometry["Vectors"][v]["Metric"]],"ParentSpace"] &&
    (!FreeQ[phases,v] || !FreeQ[expression,Dot[v,_,v]]) && FreeQ[isolated[v],v] &&
    FreeQ[input["Constraints"],v] && FreeQ[definitions,v]]];
  If[Length[candidates]=!=1,Return[None]];
  w=First[candidates];
  metric=$vectorGeometry["Metrics"][$vectorGeometry["Vectors"][w]["Metric"]];
  parent=metric["ParentSpace"];basis=metric["OrthogonalTo"];dimension=metric["Dimension"];
  others=Complement[transversePlaneWaveVectors[{isolated[w],input["Constraints"]},definitions],Join[loops,{w}]];
  If[!SubsetQ[basis,others] || !SubsetQ[basis,Lookup[$vectorGeometry,"FutureDirections",{}]],Return[None]];
  (* Products of the parts orthogonal to B, through the inverse Gram matrix
     of B formed once. *)
  gram=Table[vectorIntegralDot[parent,a,b],{a,basis},{b,basis}];
  inverse=Inverse[gram];
  projected[a_,b_] := vectorIntegralDot[parent,a,b]-(vectorIntegralDot[parent,a,#]&/@basis).inverse.
    (vectorIntegralDot[parent,#,b]&/@basis);
  (* Each phase exponent is linear in w: I w.W plus a w-free remainder. *)
  rules=Map[Function[x,Module[{normal,marked,tauSymbols},
    normal=vectorIntegralNormalize[x/.definitions];
    marked=normal/.{Dot[w,_,v_]:>Indexed[tau,{v}],Dot[v_,_,w]:>Indexed[tau,{v}]};
    tauSymbols=DeleteDuplicates@Cases[marked,Indexed[tau,{_}],{0,Infinity}];
    If[tauSymbols==={} || !PolynomialQ[marked,tauSymbols] || Max[Total/@(First/@CoefficientRules[marked,tauSymbols])]>1,
      Return[None,Module]];
    coefficients=Coefficient[marked,#]/I&/@tauSymbols;
    vectorsW=#[[2,1]]&/@tauSymbols;
    square=Together@Sum[coefficients[[i]] coefficients[[j]] projected[vectorsW[[i]],vectorsW[[j]]],
      {i,Length[vectorsW]},{j,Length[vectorsW]}];
    {x,marked/.Indexed[tau,{_}]->0,square}]],phases];
  If[MemberQ[rules,None],Return[None]];
  invariant=executionSymbol["invariant"];
  conditions=analyticConditionList[vectorIntegralInvariantConditions[Dot[w,parent,w]]/.Dot[w,parent,w]->invariant];
  averaged=(expression/.Map[Function[rule,Power[E,rule[[1]]]->
    Exp[rule[[2]]] Hypergeometric0F1[dimension/2,-invariant rule[[3]]/4]],rules])/.Dot[w,_,w]->invariant;
  <|"Input"->Join[input,<|"Expression"->averaged,
      "Parameters"->Append[input["Parameters"],invariant-><|"Domain"->Reals,"Assumptions"->conditions,
        "MassDimension"->2 $vectorGeometry["Vectors"][w]["MassDimension"]|>],
      "Assumptions"->input["Assumptions"]&&And@@conditions|>],
    "Invariants"->{<|"Value"->invariant,"Expression"->Dot[w,parent,w],
      "MassDimension"->2 $vectorGeometry["Vectors"][w]["MassDimension"]|>}|>
]];
