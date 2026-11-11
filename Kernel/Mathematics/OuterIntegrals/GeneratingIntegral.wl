(* Generating integral of a transverse measurement: the Mellin transform of
   the rotational average of a plane wave (Hypergeometric0F1, see
   Kernel/Mathematics/Integrals/TransversePlaneWave.wl),
     Integrate[v^(a-1) Hypergeometric0F1[c,-beta v],{v,0,Infinity}]
       = Gamma[a] Gamma[c]/(Gamma[c-a] beta^a),
   beta > 0, convergent for 0 < Re a < Re c/2 + 1/4 and continued
   meromorphically. When the facts give only beta >= 0, beta > 0 is stated
   with the value: at beta = 0 the integral is scaleless. The power is read from the logarithmic derivative of the
   remaining factors in v and its coefficient from their value at v = 1. *)
ClearAll[outerGeneratingIntegral];
outerGeneratingIntegral[f_,v_Symbol,{l_,u_},assumptions_] := Module[
  {factors,kernels,c,z,beta,rest,a,coefficient,positive=assumptions&&v>0},
  If[l=!=0 || u=!=Infinity,Return[None]];
  factors=If[Head[f]===Times,List@@f,{f}];
  kernels=Select[factors,MatchQ[#,Hypergeometric0F1[_,x_]/;!FreeQ[x,v]]&];
  If[Length[kernels]=!=1,Return[None]];
  {c,z}=List@@First[kernels];
  If[!FreeQ[c,v] || !PolynomialQ[z,v] || Exponent[z,v]=!=1 || (z/.v->0)=!=0,Return[None]];
  beta=Together[-Coefficient[z,v]];
  If[outerSignOn[beta,assumptions]=!=1 && !TrueQ[Simplify[beta>=0,assumptions]] &&
      !(TrueQ[Refine[Element[beta,Reals],assumptions && Denominator[beta]!=0]] &&
        outerScaleEmptyQ[beta<0,assumptions]),Return[None]];
  rest=Times@@Delete[factors,FirstPosition[factors,First[kernels],{1}]];
  a=Simplify[Together[v D[rest,v]/rest],positive]+1;
  If[!FreeQ[a,v],Return[None]];
  coefficient=rest/.v->1;
  <|"Value"->coefficient Gamma[a] Gamma[c]/(Gamma[c-a] beta^a),
    "Conditions"->{Re[a]>0,Re[a]<Re[c]/2+1/4,beta>0}|>
];
