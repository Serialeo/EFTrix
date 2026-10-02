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

(* Normalized Srivastava-Daoust function. Each parameter row {a,theta}
   means (a)_(theta.n); the coefficient is the product of upper rows divided
   by lower rows and n!. Zero slopes omit that axis from a parameter row.
   This is the normalized, sparse specialization of the standard Gamma-array
   definition, with terminating parameters defined by finite Pochhammers.

   Boundary={delta,N} specifies the branch of this same hypergeometric germ:
     z_t(r,epsilon)=z_t r^(Sum_j N_jt)
       Product_j(1+i epsilon delta_j)^(-N_jt), 0<=r<=1.
   Continue in r first, then take epsilon->0+. delta_j=eta_j Sign[C_j]
   implements C_j+i eta_j epsilon Abs[C_j] for each original affine power.
   It retains mixed prescriptions, including negative-axis boundary values.
   No unresolved integral or infinite sum is part of the returned object. *)
ClearAll[EFTrix`Private`srivastavaDaoustCoefficient,
  EFTrix`Private`srivastavaDaoustDerivative];

EFTrix`Private`srivastavaDaoustCoefficient[upper_List,lower_List,indices_List] :=
  (Times@@(Pochhammer[First[#],Last[#].indices]&/@upper))/
    ((Times@@(Pochhammer[First[#],Last[#].indices]&/@lower)) Times@@(Factorial/@indices));

EFTrix`SrivastavaDaoust[upper_List,lower_List,arguments_List,boundary_List] /;
    AllTrue[arguments,#===0&] := 1;

(* A zero coordinate selects the defining germ's exact restriction; its
   slope column and boundary column disappear together. Constant parameter
   rows contribute (a)_0=1, even when a is a nonpositive integer. *)
EFTrix`SrivastavaDaoust[upper_List,lower_List,arguments_List,boundary_List] /;
    MemberQ[arguments,0] && !AllTrue[arguments,#===0&] := Module[
  {axes=Flatten@Position[arguments,Except[0],{1},Heads->False],restrict},
  restrict[rows_] := Select[({First[#],Last[#][[axes]]}&/@rows),AnyTrue[Last[#],#=!=0&]&];
  EFTrix`SrivastavaDaoust[restrict[upper],restrict[lower],arguments[[axes]],
    {First[boundary],Last[boundary][[All,axes]]}]
];

EFTrix`Private`srivastavaDaoustDerivative[upper_List,lower_List,arguments_List,
    boundary_List,index_Integer] := Module[{up,down,shift},
  up=Last[#][[index]]&/@upper;down=Last[#][[index]]&/@lower;
  shift[rows_] := ({First[#]+Last[#][[index]],Last[#]}&/@rows);
  (Times@@MapThread[Pochhammer,{First/@upper,up}])/
    (Times@@MapThread[Pochhammer,{First/@lower,down}]) *
    EFTrix`SrivastavaDaoust[shift[upper],shift[lower],arguments,boundary]
];

(* Gamma-normalized Meijer G is a single meromorphic special function.
   On nonpinched parameters it equals G/Times@@Gamma[normalizations].
   Continuing that quotient JOINTLY retains removable singularities and
   genuine parameter poles. In particular a reciprocal Gamma zero cannot
   erase a simultaneous G pole. The atomic representation is the closed
   function, not an unperformed contour or a parameter-limit request.

   Empty normalization has no such quotient and reduces exactly to System
   MeijerG. Conjugating the parameters before the value gives the lower
   boundary while preserving holomorphic parameter continuation. *)
EFTrix`GammaNormalizedMeijerG[upper_List,lower_List,argument_,{},side_] := Module[
  {above=MeijerG[upper,lower,argument],below},
  If[side===1,Return[above]];
  below=Conjugate[MeijerG[Conjugate[upper],Conjugate[lower],argument]];
  If[side===-1,below,Piecewise[{{above,side>0},{below,side<0}}]]
];
