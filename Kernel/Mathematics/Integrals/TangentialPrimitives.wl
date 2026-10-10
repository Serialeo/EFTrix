(* Local normal-crossing charts and primitives of closed Frobenius one-forms.
   The chart, logarithm branch and exact monomial approach curve are part of
   the normalization. These operations do not determine physical boundary
   constants and do not classify an unevaluated integral as a completed value. *)
ClearAll[tangentialMonomialChart,tangentialPrimitive];

(* The polynomials are already oriented and shifted to the proposed corner;
   variables are in the order of its iterated limits. A positive lexicographic
   leading coefficient is the routing criterion for this local sector.
   Construct a unimodular upper-triangular monomial map: every exponent
   difference from the leading monomial becomes componentwise nonnegative. *)
tangentialMonomialChart[polynomials_List,variables_List] := Module[
  {rules,leading,differences,n=Length[variables],matrix,column,relevant,
   coordinates,units,ratios,radius,monomials},
  If[!AllTrue[polynomials,PolynomialQ[#,variables]&],Return[None]];
  rules=SortBy[CoefficientRules[#,variables],First]&/@polynomials;
  If[!AllTrue[rules,#=!={} && TrueQ[Last[First[#]]>0]&],Return[None]];
  leading=First/@rules;
  differences=DeleteCases[DeleteDuplicates[Flatten[
    MapThread[Function[{terms,base},(First[#]-base)&/@terms],
      {rules,First/@leading}],1]],ConstantArray[0,n]];
  matrix=IdentityMatrix[n];
  Do[column=matrix[[All,j]];
    Do[relevant=Select[differences,
        First[FirstPosition[#,Except[0],{},{1},Heads->False]]===i&];
      column[[i]]=Max[0,Sequence@@(Ceiling[-Dot[#,column]/#[[i]]]&/@relevant)],
      {i,j-1,1,-1}];
    matrix[[All,j]]=column,{j,2,n}];
  coordinates=Table[executionSymbol["tangent"],{n}];
  monomials=(Times@@(coordinates^#))&/@matrix;
  units=MapThread[Function[{terms,base},Total[
    (Last[#] Times@@(coordinates^((First[#]-base).matrix)))&/@terms]],
    {rules,First/@leading}];
  ratios=MapThread[Function[{terms,base},Total[Abs[Last[#]]&/@Rest[terms]]/Last[base]],
    {rules,leading}];
  (* On 0 < coordinate < radius the nonconstant part of each unit has
     absolute value less than half its positive constant coefficient. *)
  radius=1/(2+2 Ceiling[Max[0,Sequence@@ratios]]);
  <|"Variables"->coordinates,"Rules"->Thread[variables->monomials],
    "Matrix"->matrix,"Orders"->((First[#].matrix)&/@leading),
    "Units"->units,"Radius"->radius|>
];

(* forms gives the coefficients of a CLOSED one-form in d(variable).
   scale and positive weights specify the exact curve t^weights scale in
   a contraction-invariant positive chart. exponentBounds are componentwise
   lower exponents of its finitely many Frobenius families in the dlog basis.
   poleOrder bounds the Mellin pole at zero (log degree + 1 suffices).

   For H(z) = MC Integral[t^z gamma^*forms], its finite part is
     Limit[Sum[Binomial[p,k] z^k/k! D[H(z),{z,k}],{k,0,p}],z->0].
   The kernel below performs this operation without a new finite-part head.
   Integrate in the recorded convergence domain, continue meromorphically,
   THEN take the auxiliary z limit. Physical regulator poles are untouched.
   The finite path from scale to the endpoint restores the zero-exponent
   logarithmic part, including dx/x and dlog(x/y). *)
tangentialPrimitive[forms_Association,scale_List,weights_List,
    exponentBounds_List,poleOrder_Integer] /; poleOrder>=0 := Module[
  {variables=Keys[forms],t=executionSymbol["radial"],
   z=executionSymbol["mellin"],s=executionSymbol["path"],
   radialPath,finitePath,radial,finite,kernel,conditions,regularized},
  If[AllTrue[Values[forms],#===0&],Return[0]];
  radialPath=scale t^weights;
  radial=Total[scalarSubstituteCoordinates[Values[forms],Thread[variables->radialPath]] *
    weights scale t^(weights-1)];
  kernel=Sum[Binomial[poleOrder,k] (z Log[t])^k/k!,{k,0,poleOrder}];
  conditions=DeleteCases[DeleteDuplicates[Join[Thread[scale>0],Thread[weights>0],
    (Re[z+Dot[weights,#]]>0)&/@exponentBounds]],True];
  regularized=With[{body=ScalarIntegral[{t},{{0,1}},t^z kernel radial,
      <|"ConvergenceConditions"->conditions|>],auxiliary=z},
    Inactive[Limit][body,auxiliary->0]];
  finitePath=scale (variables/scale)^s;
  finite=Total[scalarSubstituteCoordinates[Values[forms],Thread[variables->finitePath]] *
    finitePath Log[variables/scale]];
  regularized+ScalarIntegral[{s},{{0,1}},finite,
    <|"ConvergenceConditions"->DeleteCases[DeleteDuplicates[
      Join[Thread[scale>0],Thread[variables>0]]],True]|>]
];
