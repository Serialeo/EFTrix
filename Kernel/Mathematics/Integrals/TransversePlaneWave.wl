(* Rotational average of a transverse plane wave. A vector w whose metric is
   the orthogonal complement of a basis B in a parent space may enter an
   integrand only through phases Exp[I w.W + r], linear in w. When every other
   vector of the integrand, of its definitions and of its time direction lies
   in the span of B, the integral over the full Lebesgue measure of the
   integration vectors is invariant under rotations of the complement, and the
   phase may be replaced by its average over them:
     <Exp[I w.W]> = Hypergeometric0F1[dT/2, -(w.w)(W⊥.W⊥)/4],
   dT the dimension of the complement, W⊥ the part of W orthogonal to B, all
   products in the parent metric. For a smaller projected loop measure, B and
   dT refer to that space and w.w denotes w's squared projection onto it.
   The scalar w.w becomes a new parameter, so w
   no longer enters the integrand; its definition is returned as an invariant.
   An integrand outside this form is returned as None. *)
ClearAll[transversePlaneWaveVectors,transversePlaneWave];

(* The vectors an expression contains after the vector definitions. *)
transversePlaneWaveVectors[expression_,definitions_List] := With[{vectors=Keys[$vectorGeometry["Vectors"]]},
  Select[vectors,!FreeQ[expression/.definitions,#]&]];

transversePlaneWave[input_Association,loops_List] := vectorIntegralScope[input,Module[
  {expression=Expand[input["Expression"]],definitions=Lookup[input["Geometry"],"VectorDefinitions",{}],
   phases,candidates,w,metric,parent,basis,dimension,others,tau,coefficients,loopMetrics,
   vectorsW,square,gram,inverse,projected,parallel,invariant,invariantExpression,conditions,rules,averaged,terms},
  phases=DeleteDuplicates@Cases[expression,Power[E,x_]/;vectorIntegralContainsQ[x,loops]:>x,{0,Infinity}];
  If[phases==={},Return[None]];
  candidates=Select[Keys[$vectorGeometry["Vectors"]],Function[v,
    !MemberQ[loops,v] && KeyExistsQ[$vectorGeometry["Metrics"][$vectorGeometry["Vectors"][v]["Metric"]],"ParentSpace"] &&
    !FreeQ[phases,v] && FreeQ[expression/.(Power[E,x_]/;!FreeQ[x,v]:>1),v] &&
    FreeQ[input["Constraints"],v] && FreeQ[definitions,v]]];
  If[Length[candidates]=!=1,Return[None]];
  w=First[candidates];
  metric=$vectorGeometry["Metrics"][$vectorGeometry["Vectors"][w]["Metric"]];
  parent=metric["ParentSpace"];basis=metric["OrthogonalTo"];dimension=metric["Dimension"];
  (* Rotations must preserve the integration measure. For a projected loop
     measure its own space, rather than the space declaring w, is averaged. *)
  loopMetrics=DeleteDuplicates[$vectorGeometry["Vectors"][#]["Metric"]&/@loops];
  If[Length[loopMetrics]=!=1,Return[None]];
  If[First[loopMetrics]=!=parent,
    metric=$vectorGeometry["Metrics"][First[loopMetrics]];
    If[Lookup[metric,"ParentSpace",None]=!=parent,Return[None]];
    basis=metric["OrthogonalTo"];dimension=metric["Dimension"]];
  others=Complement[transversePlaneWaveVectors[{expression,
    input["Constraints"]},definitions],Join[loops,{w}]];
  If[!SubsetQ[basis,others] || !SubsetQ[basis,Lookup[$vectorGeometry,"FutureDirections",{}]],Return[None]];
  (* The first component of a loop momentum is its energy along the sum of
     the future directions, which lies in the span of B, so the rotations fix
     it. Without future directions, as for every other component, it is a
     coordinate that the rotations need not fix. *)
  If[!FreeQ[{expression,input["Constraints"]}/.definitions,
      Indexed[v_,i_]/;MemberQ[loops,v] &&
        !(MatchQ[i,1|{1}] && Lookup[$vectorGeometry,"FutureDirections",{}]=!={})],Return[None]];
  (* Products of the parts orthogonal to B, through the inverse Gram matrix
     of B formed once. *)
  gram=Table[vectorIntegralDot[parent,a,b],{a,basis},{b,basis}];
  inverse=If[basis==={},{},Inverse[gram]];
  parallel[a_,b_] := If[basis==={},0,(vectorIntegralDot[parent,a,#]&/@basis).inverse.
    (vectorIntegralDot[parent,#,b]&/@basis)];
  projected[a_,b_] := vectorIntegralDot[parent,a,b]-parallel[a,b];
  (* Angular averaging is linear. Expand polynomial phase combinations,
     then require each summand to be a single plane wave times a w-free
     coefficient; a phase inside another nonlinear function is not this form. *)
  terms=Map[Function[term,Module[{factors,waves,coefficient},
    factors=If[Head[term]===Times,List@@term,{term}];
    waves=Select[factors,MatchQ[#,Power[E,x_]/;!FreeQ[x,w]]&];
    coefficient=Times@@Complement[factors,waves];
    If[!FreeQ[coefficient,w],Return[None,Module]];
    {coefficient,Total[Last/@waves]}]],If[Head[expression]===Plus,List@@expression,{expression}]];
  If[MemberQ[terms,None],Return[None]];
  phases=DeleteDuplicates[Last/@terms];
  (* Each phase exponent is linear in w: I w.W plus a w-free remainder. *)
  rules=Map[Function[x,Module[{normal,marked,tauSymbols},
    normal=vectorIntegralNormalize[x/.definitions];
    If[!FreeQ[normal,Dot[w,_,w]],Return[None,Module]];
    marked=normal/.{Dot[w,_,v_]:>Indexed[tau,{v}]+parallel[w,v],
      Dot[v_,_,w]:>Indexed[tau,{v}]+parallel[w,v]};
    If[!FreeQ[marked,w],Return[None,Module]];
    tauSymbols=DeleteDuplicates@Cases[marked,Indexed[tau,{_}],{0,Infinity}];
    If[tauSymbols==={},Return[{x,marked,0},Module]];
    If[!PolynomialQ[marked,tauSymbols] || Max[Total/@(First/@CoefficientRules[marked,tauSymbols])]>1,
      Return[None,Module]];
    coefficients=Coefficient[marked,#]/I&/@tauSymbols;
    vectorsW=#[[2,1]]&/@tauSymbols;
    square=Together@Sum[coefficients[[i]] coefficients[[j]] projected[vectorsW[[i]],vectorsW[[j]]],
      {i,Length[vectorsW]},{j,Length[vectorsW]}];
    {x,marked/.Indexed[tau,{_}]->0,square}]],phases];
  If[MemberQ[rules,None],Return[None]];
  invariant=executionSymbol["invariant"];
  invariantExpression=Together[projected[w,w]];
  conditions=If[Lookup[$vectorGeometry["Vectors"][w],"Domain",None]===Reals,
    {Element[invariant,Reals],metric["EuclideanNormFactor"] invariant>=0},{}];
  rules=Map[Function[rule,rule[[1]]->Exp[rule[[2]]] Hypergeometric0F1[dimension/2,-invariant rule[[3]]/4]],rules];
  averaged=Total[#[[1]](#[[2]]/.rules)&/@terms];
  <|"Input"->Join[input,<|"Expression"->averaged,
      "Parameters"->Append[input["Parameters"],invariant-><|"Domain"->$vectorGeometry["Vectors"][w]["Domain"],"Assumptions"->conditions,
        "MassDimension"->2 $vectorGeometry["Vectors"][w]["MassDimension"]|>],
      "Assumptions"->input["Assumptions"]&&And@@conditions|>],
    "Invariants"->{<|"Value"->invariant,"Expression"->invariantExpression,
      "MassDimension"->2 $vectorGeometry["Vectors"][w]["MassDimension"]|>}|>
]];
