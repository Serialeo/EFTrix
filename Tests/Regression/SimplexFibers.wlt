(* Liouville fibers of a linear form in the outer integration. *)
Begin["EFTrix`Private`"];

VerificationTest[
 Module[{a,b,d,j,value,exact},
  value=First@outerIntegrateScalar[ScalarIntegral[{a,b},{{-Infinity,Infinity},{-Infinity,Infinity}},
    a^(d/2-2) b^(d/2-2) (1-a-b)^(d/2-3) (a+b)^(-j-d) Boole[a>0 && b>0 && a+b<1],<||>],
    Element[d,Reals] && Element[j,Reals],<||>,<||>,{}];
  exact=Beta[d/2-1,d/2-1] Beta[-j-2,d/2-2];
  FullSimplify[value/exact]],
 1,TestID->"energy-weighted-simplex-reduces-to-Beta"]

VerificationTest[
 Module[{x,y,q,d,reduced},
  reduced=outerSimplexReduce[<|"Integrand"->(x/q)^(d/2-2) (y/q)^(d/2-2) (x+y)^(-d),
    "Support"->(x/q>0 && y/q>0 && 1-x/q-y/q>0),"Validity"->True|>,{x,y},q>0 && Element[d,Reals]];
  {Length[reduced["Variables"]],FreeQ[reduced["Integrand"],x|y]}],
 {1,True},TestID->"scaled-positivity-and-bound-recognized"]

VerificationTest[
 Module[{x,y},
  outerSimplexReduce[<|"Integrand"->x^(1/3) y^(1/5) (1+x)^(-1/2),
    "Support"->(x>0 && y>0 && x+y<1),"Validity"->True|>,{x,y},True]],
 None,TestID->"factor-of-one-coordinate-is-another-route"]

End[];
