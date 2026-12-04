(* Two massless cut momenta and a virtual triangle whose quadratic lines are
   l, l+p2 and l+p1+p2. Their positions and the measured fraction are matched
   as scalar products, up to particle exchange and reflection of l. *)
ClearAll[nullTrianglePrepare,nullTriangleChart,nullTriangleProfile,nullTriangleValue];
nullTrianglePrepare[input_Association,_Association] := Module[
  {vars=Lookup[input["Integration"]["Variables"],"Variable"],classes,real,loop,cut,frame,answer},
  If[Length[vars]=!=3,Return[None]];
  real=Intersection[vars,Cases[input["Expression"],DiracDelta[Dot[k_,_,k_]]:>k,Infinity]];
  If[Length[real]=!=2,Return[None]];
  loop=First@Complement[vars,real];
  cut=Append[input,"Integration"->Append[input["Integration"],"Variables"->
    Select[input["Integration"]["Variables"],MemberQ[real,#["Variable"]]&]]];
  frame=radialCutFrame[cut,2];If[frame===None,Return[None]];
  classes=radialCutClasses[input["Expression"]];If[!MatchQ[classes,{_,_}],Return[None]];
  Do[answer=nullTriangleChart[input,classes,frame,order,sgn loop];
    If[AssociationQ[answer],Return[answer,Module]],{order,Permutations[real]},{sgn,{1,-1}}];
  None];
nullTriangleChart[input_,classes_,frame_,real_,loop_] := Catch[Module[
  {dim,q,n,nb,metric,g,basis,tab,x,h,l,u,v,w,z,shells,props,dots,dotRules,
   base,pow,side,width,b,ratio,index,directions=<||>,candidates,signs,scalarRules,
   rest,delta,slope,bound,scale,scales={},orientation,r,profile,rows={},sign,
   bulk,end,quot,p,physical,components,angle,fractionSlope,measured},
  {dim,q,n,nb,metric,g}=Rest[frame];basis=Join[real,{loop,n,nb}];
  (* h=(p1+p2)^2, x=n.p1/q, l=1+n.loop/q; u,v,w are the three
     quadratic denominators divided by h. The measured quark label is absent. *)
  tab={{0,h/2,h(w-v-1)/2,q x,g h(1-x)/(2q)},
       {h/2,0,h(v-u)/2,q(1-x),g h x/(2q)},
       {h(w-v-1)/2,h(v-u)/2,h u,q(l-1),g h(w-u-l)/(2q)},
       {q x,q(1-x),q(l-1),0,g},{g h(1-x)/(2q),g h x/(2q),g h(w-u-l)/(2q),g,0}};
  (* Coefficients are extracted in the unreflected basis. *)
  components[k_] := Module[{c=Coefficient[k,#]&/@Join[real,{If[Head[loop]===Times,-loop,loop],n,nb}]},
    If[Head[loop]===Times,c[[3]]*=-1];If[Expand[k-c.basis]=!=0,Throw[None,nullTriangleChart]];c];
  dots=Union@Cases[classes,Dot[_,metric,_],Infinity];
  dotRules=Dispatch[(#->Factor[components[#[[1]]].tab.components[#[[3]]]])&/@dots];
  props=Union@Cases[classes,_BoundaryValuePower,Infinity];
  candidates={u,v,w,l,l-1};
  scalarRules=Dispatch[Table[
    {base,pow,side,width}=List@@prop;b=Factor[base/.dotRules];
    If[!IntegerQ[pow] || pow>=0 || !MemberQ[{-1,1},side] ||
       !TrueQ[Simplify[width>0,input["Assumptions"]]],Throw[None,nullTriangleChart]];
    If[!FreeQ[b,u|v|w|l],
      index=SelectFirst[Range[5],FreeQ[Factor[b/candidates[[#]]],u|v|w|l]&,None];
      If[index===None,Throw[None,nullTriangleChart]];
      ratio=Factor[b/candidates[[index]]];
      sign=Simplify[Sign[ratio],input["Assumptions"]&&h>0&&0<x<1];
      If[!MemberQ[{-1,1},sign],Throw[None,nullTriangleChart]];
      AssociateTo[directions,index->Append[Lookup[directions,index,{}],sign side]],
      If[!TrueQ[Simplify[b!=0,input["Assumptions"]&&h>0&&0<x<1]],Throw[None,nullTriangleChart]]];
    prop->b^pow,{prop,props}]];
  If[!ContainsAll[Keys[directions],{1,2,3}] || !AllTrue[Values[directions],SameQ@@#&],
    Throw[None,nullTriangleChart]];
  signs=Union@@Lookup[directions,{1,2,3}];If[Length[signs]=!=1,Throw[None,nullTriangleChart]];
  shells=Join[Lookup[input["Constraints"],"Distribution"],DiracDelta[Dot[#,metric,#]]&/@real,
    HeavisideTheta[Indexed[#,{1}]]&/@real];
  Do[If[!ContainsAll[class[[1]],shells],Throw[None,nullTriangleChart]];
    rest=Complement[class[[1]],shells];
    If[Length[rest]=!=2 || Count[rest,_DiracDelta]=!=1 || Count[rest,_HeavisideTheta]=!=1,Throw[None,nullTriangleChart]];
    delta=Factor[First[FirstCase[rest,_DiracDelta]]/.dotRules];
    physical=Select[Keys[input["Parameters"]],!FreeQ[delta,#]&&TrueQ[Simplify[0<#<=1,input["Assumptions"]]]&];
    If[Length[physical]=!=1,Throw[None,nullTriangleChart]];z=First[physical];
    orientation=Which[Expand[delta-(z-1)]===0||Expand[delta+(z-1)]===0,0,
      Expand[delta-(z-1+x)]===0||Expand[delta+(z-1+x)]===0,1,
      Expand[delta-(z-x)]===0||Expand[delta+(z-x)]===0,-1,True,Throw[None,nullTriangleChart]];
    angle=Factor[First[FirstCase[rest,_HeavisideTheta]]/.dotRules];
    slope=Coefficient[angle,h];If[slope===0||!FreeQ[slope,h]||Together[angle-(angle/.h->0)-slope h]=!=0,Throw[None,nullTriangleChart]];
    bound=Factor[-(angle/.h->0)/slope];scale=Factor[bound z^2/(x(1-x))];
    sign=Simplify[Sign[angle/.h->0],input["Assumptions"]&&0<x<1];
    If[!MemberQ[{-1,1},sign]||!FreeQ[scale,x|h|z|u|v|w|l|dim]||
      !TrueQ[Simplify[scale>0,input["Assumptions"]]],Throw[None,nullTriangleChart]];
    AppendTo[scales,scale];
    r=Factor[h^3 u v w (class[[2]]/.scalarRules/.dotRules)];
    If[!FreeQ[r,h|z|_Dot|_Indexed|_BoundaryValuePower]||!FreeQ[r,Alternatives@@basis]||!PolynomialQ[r,{u,v,w}]||
      AnyTrue[Keys[CoefficientRules[r,{u,v,w}]],Total[#]>1&],Throw[None,nullTriangleChart]];
    AppendTo[rows,{orientation,sign r}],{class,classes}];
  If[Count[rows,{0,_}]=!=1 || !SameQ@@scales,Throw[None,nullTriangleChart]];
  end=FirstCase[rows,{0,r_}:>r];
  {fractionSlope,bulk}=SelectFirst[rows,First[#]=!=0&];
  (* The Euler variable is t=1-x. Take the measured fraction from its delta. *)
  measured=If[fractionSlope===1,1-x,x];
  quot=Factor[FullSimplify[-end/bulk]];
  p=Exponent[quot,x];If[!IntegerQ[p]||p<0||Factor[quot-measured^p]=!=0,Throw[None,nullTriangleChart]];
  profile=nullTriangleProfile[bulk,{u,v,w,l,x},dim];If[profile===None,Throw[None,nullTriangleChart]];
  (* At the unmeasured endpoint x=0 a reflected full-jet weight must
     suppress the pole before its Taylor coefficients can be integrated. *)
  If[fractionSlope===-1 && AnyTrue[profile,First[#]+p<=0&],Throw[None,nullTriangleChart]];
  <|"Terms"->profile,"FractionSlope"->fractionSlope,"Dimension"->dim,"Q"->q,"Fraction"->z,"ScaleSquared"->First[scales],
    "Power"->p,"Side"->First[signs]|>
],nullTriangleChart];

(* Write the numerator as T(l)+u U(l)+v V(l)+w W(l). Canceling either
   outside quadratic line leaves a null-separated bubble. A transverse
   dilation about that null line fixes n.loop and scales the conjugate
   component quadratically: such bubbles vanish in dimensional regularization.
   Canceling v leaves the timelike bubble. After Feynman combination the
   l moments localize at l=y0+x y1 because n^2=0. With y2=t and
   y0=(1-t)w the F polynomial is -h y0 y2 and l=(1-t)(x+(1-x)w). *)
nullTriangleProfile[r_,{u_,v_,w_,l_,x_},dim_] := Module[
  {a=(dim-4)/2,triangle,bubble,coeff,tri,bb,betaT,betaB,plain,euler,parts},
  {triangle,bubble}={r/.{u->0,v->0,w->0},Coefficient[r,v]};
  (* All fractions must have at most a simple remaining light-cone pole.
     In particular there can be no unaccounted prescription at l=1. *)
  If[!PolynomialQ[Cancel[l r],{l,u,v,w}] || Exponent[Cancel[l r],l]>2,Return[None]];
  coeff[poly_]:=Table[Factor[Coefficient[Cancel[l poly],l,k]],{k,0,2}];
  tri=coeff[triangle];bb=coeff[bubble];
  (* Relative to B(1+a,1+a). Triangle carries Gamma(1-a)/Gamma(-a)=-a. *)
  betaT={(2(1+2a))/a,(1+2a)/a,(1+a)/a};
  betaB={(1+2a)/a,1,1/2};
  plain=Factor[x (bb.betaB-a (tri[[2]] betaT[[2]]/a+
      tri[[3]] betaT[[3]] (x/a+(1-x)/(1+a))))];
  euler=Factor[-tri[[1]] betaT[[1]]];
  If[!AllTrue[{plain,euler},PolynomialQ[#,x]&],Return[None]];
  parts=MapIndexed[Function[{poly,index},KeyValueMap[{First[#1],First[index]-1,#2}&,
    Association@CoefficientRules[poly,{x}]]],{plain,euler}];
  MapAt[Factor[FullSimplify[#]]&,Join@@parts,{All,3}]];
nullTriangleValue[data_Association] := Module[{a=(data["Dimension"]-4)/2,side=data["Side"],factor,terms=data["Terms"],common,factors,canDivide},
  If[terms==={},Return[0]];
  factors=If[Head[#]===Times,List@@#,{#}]&/@terms[[All,3]];
  canDivide[f_] := NumberQ[f] || MatchQ[f,Power[b_,_]/;NumericQ[b]&&TrueQ[b>0]] ||
    (FreeQ[f,data["Dimension"]] && AllTrue[factors,MemberQ[#,f]&]);
  common=Times@@Select[First[factors],canDivide];
  factor=FullSimplify[common Pi^(3+2a)/(8 data["Q"])] I side Exp[-I side Pi a]
    Gamma[-a] Gamma[1+a] data["ScaleSquared"]^(2a)/(a Gamma[2+2a]);
  factor Total[(Factor[FullSimplify[#[[3]]/common]] EulerFractionGerm[a,0,#[[1]],#[[2]],data["Power"],data["FractionSlope"],data["Fraction"]])&/@terms]];
