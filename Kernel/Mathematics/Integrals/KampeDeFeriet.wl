(* The Kampé-de-Fériet function is the meromorphic continuation from its
   defining double hypergeometric series at the origin.  Parameter groups are
   respectively shared by both summation indices, specific to the first
   index, and specific to the second index.  Convergence and continuation
   conditions belong to the surrounding analytic result, as for System
   hypergeometric functions. *)

EFTrix`KampeDeFeriet[
    {upperBoth_List,upperX_List,upperY_List},
    {lowerBoth_List,lowerX_List,lowerY_List},0,0] := 1;

EFTrix`KampeDeFeriet[
    {upperBoth_List,upperX_List,upperY_List},
    {lowerBoth_List,lowerX_List,lowerY_List},x_,0] :=
  HypergeometricPFQ[Join[upperBoth,upperX],Join[lowerBoth,lowerX],x];

EFTrix`KampeDeFeriet[
    {upperBoth_List,upperX_List,upperY_List},
    {lowerBoth_List,lowerX_List,lowerY_List},0,y_] :=
  HypergeometricPFQ[Join[upperBoth,upperY],Join[lowerBoth,lowerY],y];

EFTrix`Private`kampeDeFerietDerivativeX[
    {upperBoth_List,upperX_List,upperY_List},
    {lowerBoth_List,lowerX_List,lowerY_List},x_,y_] :=
  ((Times@@Join[upperBoth,upperX])/(Times@@Join[lowerBoth,lowerX])) *
    EFTrix`KampeDeFeriet[
      {1+upperBoth,1+upperX,upperY},
      {1+lowerBoth,1+lowerX,lowerY},x,y];

EFTrix`Private`kampeDeFerietDerivativeY[
    {upperBoth_List,upperX_List,upperY_List},
    {lowerBoth_List,lowerX_List,lowerY_List},x_,y_] :=
  ((Times@@Join[upperBoth,upperY])/(Times@@Join[lowerBoth,lowerY])) *
    EFTrix`KampeDeFeriet[
      {1+upperBoth,upperX,1+upperY},
      {1+lowerBoth,lowerX,1+lowerY},x,y];

EFTrix`KampeDeFeriet /: Derivative[upperOrders_,lowerOrders_,1,0][EFTrix`KampeDeFeriet] /;
    Union[Flatten[{upperOrders,lowerOrders}]] === {0} :=
  EFTrix`Private`kampeDeFerietDerivativeX;

EFTrix`KampeDeFeriet /: Derivative[upperOrders_,lowerOrders_,0,1][EFTrix`KampeDeFeriet] /;
    Union[Flatten[{upperOrders,lowerOrders}]] === {0} :=
  EFTrix`Private`kampeDeFerietDerivativeY;
