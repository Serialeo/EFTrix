(* The positive half-line Euler integral of a product of powers with at
   most two affine factors. For v > 0,
     v^(a-1) (1+b v)^p (1+c v)^q
   integrates to b^(-a) B(a,-p-q-a) 2F1(-q,a;-p-q;1-c/b), the Beta function
   written through Gamma functions, where ordered limits find its poles.
   The supplied sign decision orients the affine factors on the declared
   parameter domain. The value is the meromorphic continuation from
   Re[a] > 0, Re[-p-q-a] > 0; no exponent is specialized or expanded. *)
ClearAll[affineEulerIntegral];

affineEulerIntegral[constant_,factors_List,v_Symbol,sign_] := Catch[Module[
  {coefficient=constant,a=1,affine={},b,c,p,f,value,end},
  Do[{f,p}=factor;
    If[!FreeQ[p,v],Throw[None,affineEulerIntegral]];
    If[FreeQ[f,v],coefficient*=f^p;Continue[]];
    If[!PolynomialQ[f,v] || Exponent[f,v]=!=1,Throw[None,affineEulerIntegral]];
    b=Together[f/.v->0];c=Together[Coefficient[f,v]];
    If[sign[c]=!=1,Throw[None,affineEulerIntegral]];
    If[b===0,a+=p;coefficient*=c^p,
      If[sign[b]=!=1,Throw[None,affineEulerIntegral]];
      coefficient*=b^p;AppendTo[affine,Together[c/b]->p]],{factor,factors}];
  affine=List@@@Normal@Select[Merge[affine,Total],!TrueQ[Expand[#]===0]&];
  If[!MemberQ[{1,2},Length[affine]],Throw[None,affineEulerIntegral]];
  end=-Total[affine[[All,2]]]-a;
  value=coefficient affine[[1,1]]^(-a) Gamma[a] Gamma[end]/Gamma[Expand[a+end]];
  If[Length[affine]===2,value*=Hypergeometric2F1[-affine[[2,2]],a,
    -Total[affine[[All,2]]],1-affine[[2,1]]/affine[[1,1]]]];
  <|"Value"->value,"Conditions"->{Re[a]>0,Re[end]>0}|>
],affineEulerIntegral];
