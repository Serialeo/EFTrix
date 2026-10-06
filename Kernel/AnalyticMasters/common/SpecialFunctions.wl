(* The Kampé-de-Fériet function is the meromorphic continuation from its
   defining double hypergeometric series at the origin.  Parameter groups are
   respectively shared by both summation indices, specific to the first
   index, and specific to the second index.  Convergence and continuation
   conditions belong to the surrounding analytic result, as for System
   hypergeometric functions. *)

(* The {{a},{b1},{b2}} / {{c},{},{}} specialization is exactly Appell F1,
   with the same principal continuation and inherited boundary prescription.
   Keep the existing terminating and elementary degeneracies available when
   parameters or arguments specialize; do not truncate a singular family. *)
KampeDeFeriet[{{a_},{b1_},{b2_}},{{c_},{},{}},x_,y_] /;
    AnyTrue[{a,b1,b2,c},IntegerQ[#]&&#<=0&] || SameQ[a,c] || SameQ[c,b1+b2] ||
      SameQ[x,y] || SameQ[x,0] || SameQ[x,1] || SameQ[y,0] || SameQ[y,1] ||
      AllTrue[{a,b1,b2,c,x,y},NumericQ] := AppellF1[a,b1,b2,c,x,y];

(* Closed functions remain mathematical values during structural source
   transformations. Convert under HoldComplete, before extracting a large
   density can invoke System Appell simplification. No parameter, argument,
   convergence condition or continuation record is changed. *)
ClearAll[analyticFunctionForm,analyticFunctionKey];
analyticFunctionForm[held_HoldComplete] := Module[
  {head=executionSymbol["closedAppell"],value},
  value=held/.AppellF1->head;
  With[{tag=head},value=FixedPoint[Function[expression,
    expression/.HoldPattern[tag[a_,b1_,b2_,c_,x_,y_]]:>
      KampeDeFeriet[{{a},{b1},{b2}},{{c},{},{}},x,y]],value]];
  ReleaseHold[value/.head->AppellF1]
];

(* Collection identities use one held representation of this same function.
   This never releases the native Appell head for evaluation and never changes
   the saved result; structural optimization cannot make a completed item new. *)
analyticFunctionKey[held_HoldComplete] := Module[
  {head=executionSymbol["closedAppellKey"],value},
  With[{tag=head},SetAttributes[tag,HoldAllComplete]];
  WithCleanup[
    With[{tag=head},value=FixedPoint[Function[expression,
      expression/.HoldPattern[KampeDeFeriet[{{a_},{b1_},{b2_}},{{c_},{},{}},x_,y_]]:>
        tag[a,b1,b2,c,x,y]],held]];
    value/.head->AppellF1,
    With[{tag=head},ClearAttributes[tag,HoldAllComplete]]]
];

KampeDeFeriet[
    {upperBoth_List,upperX_List,upperY_List},
    {lowerBoth_List,lowerX_List,lowerY_List},0,0] := 1;

KampeDeFeriet[
    {upperBoth_List,upperX_List,upperY_List},
    {lowerBoth_List,lowerX_List,lowerY_List},x_,0] :=
  HypergeometricPFQ[Join[upperBoth,upperX],Join[lowerBoth,lowerX],x];

KampeDeFeriet[
    {upperBoth_List,upperX_List,upperY_List},
    {lowerBoth_List,lowerX_List,lowerY_List},0,y_] :=
  HypergeometricPFQ[Join[upperBoth,upperY],Join[lowerBoth,lowerY],y];

kampeDeFerietDerivativeX[
    {upperBoth_List,upperX_List,upperY_List},
    {lowerBoth_List,lowerX_List,lowerY_List},x_,y_] :=
  ((Times@@Join[upperBoth,upperX])/(Times@@Join[lowerBoth,lowerX])) *
    KampeDeFeriet[
      {1+upperBoth,1+upperX,upperY},
      {1+lowerBoth,1+lowerX,lowerY},x,y];

kampeDeFerietDerivativeY[
    {upperBoth_List,upperX_List,upperY_List},
    {lowerBoth_List,lowerX_List,lowerY_List},x_,y_] :=
  ((Times@@Join[upperBoth,upperY])/(Times@@Join[lowerBoth,lowerY])) *
    KampeDeFeriet[
      {1+upperBoth,upperX,1+upperY},
      {1+lowerBoth,lowerX,1+lowerY},x,y];

KampeDeFeriet /: Derivative[upperOrders_,lowerOrders_,1,0][KampeDeFeriet] /;
    Union[Flatten[{upperOrders,lowerOrders}]] === {0} :=
  kampeDeFerietDerivativeX;

KampeDeFeriet /: Derivative[upperOrders_,lowerOrders_,0,1][KampeDeFeriet] /;
    Union[Flatten[{upperOrders,lowerOrders}]] === {0} :=
  kampeDeFerietDerivativeY;

(* Gamma-normalized Meijer G is a single meromorphic special function.
   On nonpinched parameters it equals G/Times@@Gamma[normalizations].
   Continuing that quotient JOINTLY retains removable singularities and
   genuine parameter poles. In particular a reciprocal Gamma zero cannot
   erase a simultaneous G pole. The atomic representation is the closed
   function, not an unperformed contour or a parameter-limit request.

   Empty normalization has no such quotient and reduces exactly to System
   MeijerG. Conjugating the parameters before the value gives the lower
   boundary while preserving holomorphic parameter continuation. *)
GammaNormalizedMeijerG[upper_List,lower_List,argument_,{},side_] := Module[
  {above=MeijerG[upper,lower,argument],below},
  If[side===1,Return[above]];
  below=Conjugate[MeijerG[Conjugate[upper],Conjugate[lower],argument]];
  If[side===-1,below,Piecewise[{{above,side>0},{below,side<0}}]]
];
