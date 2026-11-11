(* Mathematical routes used when continuing outer-integral remainders. *)
Begin["EFTrix`Private`"];

VerificationTest[
 Module[{x,y,z,a,b,c,degree},
  degree=outerHomogeneousDegree[x+Sqrt[y^2+z^2],{x,y,z},{a,b,c}];
  {degree[[1]]/.{a->1,b->1,c->1},degree[[2]]/.a->1}],
 {{0,0},1},TestID->"algebraic-boundary-positive-scaling"]

VerificationTest[
 Module[{x,y,mu,a,b,result,expected},
  result=ellipsoidTangentMoment[1-x^2-y^2,mu,{{1+x,-a},{1-x,-b}},{x,y},True];
  expected=2^(2mu+2-a-b) Beta[1/2,mu+1] Beta[mu+3/2-a,mu+3/2-b];
  FullSimplify[result["Value"]/expected,mu>0 && 0<a<1 && 0<b<1]],
 1,TestID->"opposite-tangent-moments-reduce-to-Beta"]

VerificationTest[
 Module[{x,y,mu,result},
  result=ellipsoidTangentMoment[1-x^2-y^2,mu,{{1+x,-(2mu+1)},{1+3x/5+4y/5,-2}},{x,y},True];
  result["Value"]],
 0,TestID->"two-tangent-meromorphic-uniqueness-restriction"]

VerificationTest[
 Module[{x,y},
  {ellipsoidTangentMoment[1-x^2-y^2,3/5,{{2+x,-1/5}},{x,y},True],
   outerEllipsoidReduce[<|"Integrand"->(1-x^2-y^2)^(3/5)/(1+x)^(1/5),
     "Support"->(x^2+y^2<1 && x>0),"Validity"->True|>,{x,y},True]}],
 {None,None},TestID->"massive-form-and-clipped-ellipsoid-use-other-routes"]

VerificationTest[
 Module[{x,y,t,analytic,numeric},
  analytic=ellipsoidTangentMoment[1-x^2-y^2,3/5,{{1+x,-1/5},{1+3x/5+4y/5,-2/7}},{x,y},True]["Value"];
  numeric=NIntegrate[(1-x^2)^(11/10) (1-t^2)^(3/5)/(1+x)^(1/5)/
    (1+3x/5+4 Sqrt[1-x^2]t/5)^(2/7),{x,-1,-3/5,1},{t,-1,1},
    WorkingPrecision->20,AccuracyGoal->8,PrecisionGoal->8,MaxRecursion->15,
    Method->{"GlobalAdaptive","SymbolicProcessing"->0}];
  Abs[N[analytic,20]-numeric]<10^-8],
 True,TestID->"two-tangent-moments-independent-disk-quadrature"]

VerificationTest[
 Module[{x,y,t,analytic,numeric},
  analytic=ellipsoidTangentMoment[1-x^2-y^2,3/5,
    {{-2(1+x),-1/5},{(1+I)(1+3x/5+4y/5),-2/7}},{x,y},True]["Value"];
  numeric=NIntegrate[(1-x^2)^(11/10) (1-t^2)^(3/5) (-2(1+x))^(-1/5)
    ((1+I)(1+3x/5+4 Sqrt[1-x^2]t/5))^(-2/7),{x,-1,-3/5,1},{t,-1,1},
    WorkingPrecision->20,AccuracyGoal->8,PrecisionGoal->8,MaxRecursion->15,
    Method->{"GlobalAdaptive","SymbolicProcessing"->0}];
  Abs[N[analytic,20]-numeric]<10^-8],
 True,TestID->"tangent-moments-preserve-negative-and-complex-amplitudes"]

VerificationTest[
 Module[{x,y},
  ellipsoidTangentMoment[1-x^2-y^2,3/5,{{1+I x,-1/5}},{x,y},True]],
 None,TestID->"complex-normalized-form-is-not-a-real-tangent-form"]

VerificationTest[
 Module[{x,b,result},
  result=outerGeneratingIntegral[x^(-3/4) Hypergeometric0F1[7/3,-b x],x,{0,Infinity},x>0 && b>=0];
  {AssociationQ[result],outerGeneratingIntegral[x^(-3/4) Hypergeometric0F1[7/3,b x],x,{0,Infinity},x>0 && b>0],
   outerGeneratingIntegral[x^(-3/4) Hypergeometric0F1[7/3,-b x],x,{0,Infinity},x>0 && Element[b,Complexes]]}],
 {True,None,None},TestID->"Mellin-parameter-sign-and-real-domain"]

VerificationTest[
 Module[{directory=CreateDirectory[],x,stage,result},WithCleanup[
  stage=<|"Normalization"->1,"OrderedExpansion"->None,"Outcomes"->{
    <|"Method"->"Done","Outcome"-><|"Kind"->"Value","Expression"->7|>|>,
    <|"Method"->"Partial","Outcome"-><|"Kind"->"Remainder",
      "Integral"-><|"Expression"->ScalarIntegral[{x},{{0,1}},x^a,<||>]|>|>|>}|>;
  WriteBareOrderedExpansionResult[FileNameJoin[{directory,"06-outer.wxf"}],stage];
  result=ReadBareCalculationStages[directory];
  {ExpressionForm[result],result["Outcomes"][[1]]===stage["Outcomes"][[1]] &&
    integralCanonicalBound[result["Outcomes"][[2,"Outcome","Integral","Expression"]]]===
    integralCanonicalBound[stage["Outcomes"][[2,"Outcome","Integral","Expression"]]]},
  DeleteDirectory[directory,DeleteContents->True]]],
 {"OuterStage",True},TestID->"resume-current-06-remainder-without-reopening-05"]

VerificationTest[
 Module[{k,n,t,series,density,discrete,numeric},
  series=Inactive[Sum][Pochhammer[1/4,k]Pochhammer[1/3,k](1/20)^k*
    Hypergeometric2F1[1/4+k,1/3+k,3/2+k,1/5]/(Pochhammer[3/2,k]k!)*
    Pochhammer[3/5+k,n](1/8)^n/n!*(1+(-1)^(k+n))/2*Beta[(1+k+n)/2,7/5],
    {k,0,Infinity},{n,0,Infinity}];
  density=momentSeriesDensity[series,t]["Density"];
  discrete=Sum[N[First[series]/.{k->i,n->j},25],{i,0,14},{j,0,14}];
  numeric=NIntegrate[Evaluate[density],{t,-1,1},WorkingPrecision->20,AccuracyGoal->10,PrecisionGoal->10];
  Abs[numeric-discrete]<10^-10],
 True,TestID->"Beta-moment-series-agrees-with-independent-numerical-sum"]

VerificationTest[
 Module[{x,y,t,mu=3/5,d,a=3/5,c=4/5,b,forms,analytic,numeric},
  d=2mu+3;b=d-a-c;
  forms={{1+x,-a},{1+y,-c},{2+x/4+y/3,-b}};
  analytic=momentUniqueValue[mu,forms,1,IdentityMatrix[2],{0,0},{x,y},True]["Value"];
  numeric=NIntegrate[(1-x^2)^(mu+1/2)(1-t^2)^mu/
    ((1+x)^a(1+Sqrt[1-x^2]t)^c(2+x/4+Sqrt[1-x^2]t/3)^b),
    {x,-1,0,1},{t,-1,1},WorkingPrecision->20,AccuracyGoal->8,PrecisionGoal->8,
    MaxRecursion->15,Method->{"GlobalAdaptive","SymbolicProcessing"->0}];
  Abs[N[analytic,20]-numeric]<10^-8],
 True,TestID->"massive-two-tangent-moment-independent-disk-quadrature"]

VerificationTest[
 Module[{x,y,t,mu=3/5,c=4/5,b,analytic,numeric},
  b=2mu+3-c;
  analytic=momentUniqueValue[mu,{{1+x,-c},{2+x/4+y/3,-b}},1,IdentityMatrix[2],{0,0},{x,y},True]["Value"];
  numeric=NIntegrate[(1-x^2)^(mu+1/2)(1-t^2)^mu/
    ((1+x)^c(2+x/4+Sqrt[1-x^2]t/3)^b),
    {x,-1,1},{t,-1,1},WorkingPrecision->20,AccuracyGoal->8,PrecisionGoal->8,
    MaxRecursion->15,Method->{"GlobalAdaptive","SymbolicProcessing"->0}];
  Abs[N[analytic,20]-numeric]<10^-8],
 True,TestID->"massive-one-tangent-moment-independent-disk-quadrature"]

VerificationTest[
 Module[{x,y,p,forms,positive,negative,wrong},
  p=1-x^2-y^2;forms={{1+x,-3/5},{1+y,-4/5},{2+x/4+y/3,-14/5}};
  positive=p^(3/5)Times@@Power@@@forms;
  negative=(-p)^(3/5)Times@@Power@@@forms;
  wrong=momentEllipsoidFiber[positive/(2+x/4+y/3),p,{x,y},True];
  {FullSimplify[momentEllipsoidFiber[negative,p,{x,y},True]["Value"]/
       momentEllipsoidFiber[positive,p,{x,y},True]["Value"]==Exp[3Pi I/5]],wrong}],
 {True,None},TestID->"ellipsoid-fiber-preserves-principal-phase-and-routes-exponent-sum"]

VerificationTest[
 Module[{u,f,result,numeric},
  f=u^(-3/5)(1-u)^(-2/5)(1+u/3)^(-3/4)Hypergeometric2F1[1/2,1/4,3/2,-u/3];
  result=momentBetaGauss[f,u,0<u<1]["Value"];
  numeric=NIntegrate[f,{u,0,1},WorkingPrecision->20,AccuracyGoal->10,PrecisionGoal->10];
  Abs[N[result,20]-numeric]<10^-9],
 True,TestID->"Euler-transformation-Beta-Gauss-independent-quadrature"]

VerificationTest[
 Module[{u,a},momentBetaGauss[u^(a-1)(1-u)^(-a-1),u,0<u<1]["Value"]],
 0,TestID->"Beta-meromorphic-exponent-sum-restriction"]

VerificationTest[
 Module[{k,t,x,series},
  series=Inactive[Sum][Pochhammer[1/4,k]Pochhammer[1/3,k]*(x/20)^k*
    Hypergeometric2F1[1/4+k,1/3+k,3/2+k,1/5]/(Pochhammer[3/2,k]k!)*
    (1+(-1)^k)/2*Beta[(1+k)/2,7/5],{k,0,Infinity}];
  outerMomentSeriesReduce[series^2,{x},<|x->{0,1}|>,True]],
 None,TestID->"nonlinear-products-of-moment-sums-use-other-routes"]

VerificationTest[
 Module[{x,s,input},
  s=ScalarIntegral[{x},{{0,1}},x^a,<||>];input=<|"Phase"->"Integral","Integral"->s|>;
  {outerIntegrationResumeItem[input,<|"Value"->s|>],
   outerIntegrationResumeItem[input,<|"Value"->s,"Pending"->{<|"Plan"->1|>}|>],
   outerIntegrationResumeItem[input,<|"Value"->1/(a+1)|>],
   outerIntegrationResumeItem[<|"Phase"->"Cube"|>,<|"Value"->None|>]}],
 {False,True,True,True},TestID->"resume-retries-unchanged-integrals-and-keeps-completed-parents"]

VerificationTest[
 Module[{x,y,a,expression,atomic,table},
  expression=RegularFactor[ScalarIntegral[{x},{{0,1}},x^a,<||>]]+
    2RegularFactor[ScalarIntegral[{y},{{0,1}},y^a,<||>]]+RegularFactor[Exp[a]];
  {atomic,table}=orderedLimitRegularAtoms[expression,{<|"Parameter"->a|>}];
  {Length[table],atomic===3RegularFactor[orderedLimitRegularAtom[1][a]]+RegularFactor[Exp[a]]}],
 {1,True},TestID->"regular-atom-index-shares-alpha-equivalent-integrals-and-preserves-other-factors"]

VerificationTest[
 Module[{p,a,parts},
  parts=orderedLimitPrincipal[1/(Gamma[p+a]+2Gamma[p+a+1]),
    <|"Parameter"->p,"Point"->-1/2|>,{a->0}];
  {Simplify[parts["Poles"][[1,"Location"]]+a+1/2],FullSimplify[parts["Poles"][[1,"Residue"]]]}],
 {0,-1/(4Sqrt[Pi])},TestID->"moving-pole-of-integer-shifted-Gamma-denominator"]

VerificationTest[
 Module[{p},orderedLimitPrincipal[1/(Gamma[p]+Gamma[p+1]),
   <|"Parameter"->p,"Point"->-1|>,{}]["Poles"]],
 {},TestID->"Gamma-pole-cancels-denominator-polynomial-zero"]

VerificationTest[
 Module[{p,a,f,g,h,parts,support,e},
  e=(RegularFactor[f[p]]-RegularFactor[g[p]])/(p-a)+RegularFactor[h[p]]/(p+a);
  support=orderedLimitPoleTerms[e,p,0,{a->0}];
  parts=orderedLimitPrincipal[e,<|"Parameter"->p,"Point"->0|>,{a->0}];
  {Length[support],Sort[Lookup[parts["Poles"],"Location"]]===Sort[{-a,a}],
   Expand[Total[(#["Residue"]/(p-#["Location"])^#["Order"])&/@parts["Poles"]]-
     ((RegularFactor[f[a]]-RegularFactor[g[a]])/(p-a)+RegularFactor[h[-a]]/(p+a))]}],
 {2,True,0},TestID->"principal-support-preserves-differences-of-distinct-regular-factors"]

VerificationTest[
 Module[{t,z=7/5,b=2/3,results},
  results=Table[Together[Normal[orderedLimitGammaSeries[Gamma[z+b t]^k,t,3]]-
    Normal[Series[Gamma[z+b t]^k,{t,0,3}]]],{k,{-2,-1,1,2}}];
  FullSimplify[results]],
 {0,0,0,0},TestID->"affine-Gamma-jets-and-integer-powers"]

VerificationTest[
 Module[{t},Table[FullSimplify[Normal[orderedLimitGammaSeries[Gamma[-2+3t]^k,t,1]]-
    Normal[Series[Gamma[-2+3t]^k,{t,0,1}]]],{k,{-2,-1,1,2}}]],
 {0,0,0,0},TestID->"Gamma-jets-at-negative-integer-poles-and-reciprocal-zeros"]

VerificationTest[
 Module[{f,p,t},Block[{$scalarFunctions=<|f->Function[{p},2/7+3p]|>},
  FullSimplify[Normal[orderedLimitFactorSeries[Gamma[f[t]]^2,t,2]]-
    Normal[Series[Gamma[2/7+3t]^2,{t,0,2}]]]]],
 0,TestID->"Gamma-jet-exposes-declared-affine-argument"]

VerificationTest[
 Module[{t,a=2/3,b=5/7,r=orderedLimitRegularAtom[1],f,jet,polynomial,expected},
  f=Derivative[1,0][r][a-2t+t^2,b+3t];
  jet=Normal[orderedLimitFactorSeries[RegularFactor[f],t,3]]/.RegularFactor[q_]:>q;
  jet=jet/.r->Function[{x,y},x^4+y^3+x^2 y];
  polynomial=4(a-2t+t^2)^3+2(a-2t+t^2)(b+3t);
  expected=Sum[Coefficient[Expand[polynomial],t,k]t^k,{k,0,3}];
  Expand[jet-expected]],
 0,TestID->"regular-atom-Taylor-jet-with-derivative-and-polynomial-arguments"]

VerificationTest[
 Module[{t,r=orderedLimitRegularAtom[2]},
  {Normal[orderedLimitFactorSeries[RegularFactor[r[1+t]],t,-1]],
   Normal[orderedLimitFactorSeries[RegularFactor[Sin[t]/t],t,0]]/.RegularFactor[q_]:>q}],
 {0,1},TestID->"regular-atom-negative-order-and-removable-quotient-route"]

VerificationTest[
 Module[{t,a=3/7,polynomial,rational,meromorphic},
  polynomial=(a+t)^3(1+t+t^2);
  rational=(1-t^2)/(1-t);
  meromorphic=(Gamma[1+t]/t^2)(polynomial+rational);
  {orderedLimitPolynomialFormQ[polynomial,t],orderedLimitPolynomialFormQ[rational,t],
   Expand[Normal[orderedLimitSeries[meromorphic,{t,0,2}]]-Normal[Series[meromorphic,{t,0,2}]]]}],
 {True,False,0},TestID->"structural-polynomial-route-preserves-removable-rational-factors"]

VerificationTest[
 Module[{directory=CreateDirectory[],x,y,u,v,steps,first,second,saved,events,inside=False,fail=True},
  WithCleanup[
   steps={<|"Operation"->"Laurent","Parameter"->x,"Point"->0,"Order"->0|>,
     <|"Operation"->"Laurent","Parameter"->y,"Point"->0,"Order"->1|>};
   Block[{$executionLogDirectory=directory,
     $integralItemRecorder=bareStageItemRecorder[directory,FileNameJoin[{directory,"failures"}],<||>,"06-outer"]},
    Internal`InheritedBlock[{orderedLimitLaurent},
     PrependTo[DownValues[orderedLimitLaurent],
      HoldPattern[orderedLimitLaurent[value_,step_Association]/;!TrueQ[inside]]:>
       Block[{inside=True},
        If[fail && value===2/(1-y),Failure["TestStop",<||>],orderedLimitLaurent[value,step]]]];
     first=bareOrderedExpansionItems[1/x+2/(1-y),<||>,steps,True,{},1,<||>,0];
     saved=bareStageReadItems[directory]["ItemResults"];
     fail=False;
     second=bareOrderedExpansionItems[1/u+2/(1-v),<||>,steps/.{x->u,y->v},True,{},1,<|"ItemResults"->saved|>,0]]];
   events=ImportString[#,"RawJSON"]&/@StringSplit[
     Import[FileNameJoin[{directory,"progress-"<>ToString[$ProcessID]<>".jsonl"}],"Text"],"\n"];
   {FailureQ[first["Tree"]],Length[first["Failures"]],Length[saved],Length[second["Used"]],
    second["Tree"]["Variable"]===u,second["Tree"]["Coefficients"][-1]["Variable"]===v,
    second["Tree"]["Coefficients"][-1]["Coefficients"],second["Tree"]["Coefficients"][0]["Coefficients"],
    Count[events,e_/;e["Event"]==="ItemFailed"]},
   DeleteDirectory[directory,DeleteContents->True]]],
 {True,1,1,1,True,True,<|0->1|>,<|0->2,1->2|>,1},
 TestID->"ordered-items-persist-and-resume-renamed-input-with-only-the-failed-summand"]

VerificationTest[
 Module[{x,result},Block[{
   $integralItemRecorder=<|"CollectionItem"->Function[{key,value},Failure["StageItemRecordFailed",<||>]]|>},
  result=bareOrderedExpansionItems[1+x,<||>,{<|"Operation"->"Laurent","Parameter"->x,"Point"->0,"Order"->1|>},True,{},1,<||>,0];
  FailureQ[result] && !FreeQ[result,Failure["StageItemRecordFailed",_]]]],
 True,TestID->"ordered-item-write-failure-propagates"]

VerificationTest[
 Module[{x,result},
  result=bareOrderedExpansionItems[Gamma[1+x]/x+1/(1-x),<||>,
    {<|"Operation"->"Laurent","Parameter"->x,"Point"->0,"Order"->0|>},True,{},2,<||>,0];
  {result["Failures"],result["Tree"]["Coefficients"]}],
 {{},<|-1->1,0->1-EulerGamma|>},TestID->"summands-run-as-independent-parallel-items-and-their-trees-add"]

VerificationTest[
 Module[{a,x,y,r,s,expression,result},
  r=RegularFactor[ScalarIntegral[{x},{{0,1}},x^a,<||>]];s=RegularFactor[ScalarIntegral[{y},{{0,1}},y^(1+a),<||>]];
  expression=r/a+(2r+3s)+5/a;
  result=bareOrderedExpansionItems[expression,<||>,{<|"Operation"->"Laurent","Parameter"->a,"Point"->0,"Order"->0|>},True,{},1,<||>,0];
  {result["Failures"],result["Tree"]["Coefficients"]}],
 {{},<|-1->6,0->5/2|>},TestID->"summands-sharing-a-regular-integral-are-one-item-integrated-once"]

VerificationTest[
 Module[{p,f,keep,pruned,unknown},
  pruned=orderedLimitPoleFilter[<|0->Gamma[p]RegularFactor[f[p]]/Gamma[2p]^2|>,p];
  keep=orderedLimitPrincipalPart[<|"Expression"->Gamma[p]^2 RegularFactor[f[p]]/Gamma[2p],
    "Parameter"->p,"Location"->0|>];
  unknown=1/(Exp[p]-1)^2;
  {pruned,keep[[1,"Order"]],keep[[1,"Residue"]]===2RegularFactor[f[0]],
   orderedLimitPoleFilter[<|0->unknown|>,p][0]===unknown,
   orderedLimitPoleFilter[<|0->PolyGamma[1,p]/Gamma[p]^2|>,p]}],
 {<||>,1,True,True,<||>},TestID->"principal-order-bounds-use-reciprocal-Gamma-zeros-and-retain-unknown-forms"]

VerificationTest[
 Module[{p,result},
  result=orderedLimitApply[1/p+2/(p-1),<|"Operation"->"PrincipalParts","Parameter"->p,"Point"->0|>,{}];
  {Lookup[result["Poles"],"Residue"],Expand[result["Remainder"]-2/(p-1)]}],
 {{1},0},TestID->"principal-step-keeps-only-coinciding-poles-and-the-remainder"]

VerificationTest[
 Module[{x,y,node,step,result},
  node=<|"Operation"->"Laurent","Variable"->y,"Point"->0,"Order"->1,
    "Coefficients"-><|0->1/x,1->2/x^2|>|>;
  step=<|"Operation"->"Laurent","Parameter"->x,"Point"->1+y,"Order"->1|>;
  result=orderedLimitApply[node,step,{}];
  Map[#["Coefficients"]&,result["Coefficients"]]],
 <|0-><|0->1,1->-1|>,1-><|0->1,1->-2|>|>,TestID->"moving-Laurent-point-couples-fixed-point-series"]

VerificationTest[
 Module[{x,y,node,step,result},
  node=<|"Operation"->"Laurent","Variable"->y,"Point"->0,"Order"->1,
    "Coefficients"-><|0->1/(1-x),1->1/(1-x)|>|>;
  step=<|"Operation"->"Laurent","Parameter"->x,"Point"->y,"Order"->1|>;
  result=orderedLimitApply[node,step,{}];
  Map[#["Coefficients"]&,result["Coefficients"]]],
 <|0-><|0->1,1->1|>,1-><|0->2,1->3|>|>,
 TestID->"moving-point-identical-expressions-with-different-orders-remain-distinct"]

VerificationTest[
 Module[{x,y,node,step},
  node=<|"Operation"->"Laurent","Variable"->y,"Point"->0,"Order"->1,"Coefficients"-><||>|>;
  step=<|"Operation"->"Laurent","Parameter"->x,"Point"->y,"Order"->1|>;
  orderedLimitApply[node,step,{}]===node],
 True,TestID->"moving-point-empty-series-remains-empty"]

VerificationTest[
 Module[{p,t,node,step,result,expected,polynomial},
  node=<|"Operation"->"PrincipalParts","Parameter"->p,"Point"->0,
    "Poles"->{<|"Location"->t,"Order"->2,"Residue"->Gamma[1+t]/t^2|>,
      <|"Location"->-2t,"Order"->1,"Residue"->Exp[t]/t|>},
    "Remainder"->(1+t)/t^2-Gamma[1+t]/(t^2(p-t)^2)-Exp[t]/(t(p+2t))|>;
  step=<|"Operation"->"Laurent","Parameter"->t,"Point"->0,"Order"->1|>;
  result=orderedLimitApply[node,step,{}];
  expected=Normal[Series[node["Remainder"],{t,0,1}]];
  polynomial=Total[KeyValueMap[#2 t^#1&,result["Remainder"]["Coefficients"]]];
  Together[polynomial-expected]===0],
 True,TestID->"principal-remainder-reuses-residue-jets-with-moving-poles"]

VerificationTest[
 Module[{p,t,steps,a,b,flat},
  steps={<|"Operation"->"PrincipalParts","Parameter"->p,"Point"->0|>,
    <|"Operation"->"Laurent","Parameter"->t,"Point"->0,"Order"->1|>};
  a=Gamma[1+t]/(p-t)^2+1/(t(p+1));b=Exp[t]/(t(p-t))+3/(p+2t);
  flat[tree_] := Join[Association[({"Pole",Together[#["Location"]],#["Order"]}->#["Residue"]["Coefficients"])&/@tree["Poles"]],
    <|"Remainder"->tree["Remainder"]["Coefficients"]|>];
  With[{sum=flat[orderedLimitTreeSum[orderedLimitExpansion[#,steps]&/@{a,b}]],whole=flat[orderedLimitExpansion[a+b,steps]]},
   {Sort[Keys[sum]]===Sort[Keys[whole]],
    Union[Flatten[Values/@Values[Merge[{sum,whole},Together[Merge[{#[[1]],Map[-#&,#[[2]]]},Total]]&]]]]}]],
 {True,{0}},TestID->"tree-of-a-sum-is-the-sum-of-the-trees-of-its-summands"]

VerificationTest[
 Module[{a,b,c,d,x,y},
  {orderedLimitLinearSummands[x(a+b Gamma[c])+y],orderedLimitLinearSummands[(a+b)(c+d)],
   orderedLimitLinearSummands[x (a+b) Gamma[c+d+x+y]^2]}==={{y,a x,b x Gamma[c]},{(a+b)(c+d)},{x (a+b) Gamma[c+d+x+y]^2}}],
 True,TestID->"linear-summands-distribute-only-a-product-dominated-by-one-sum"]

VerificationTest[
 Module[{q,f,g,r=orderedLimitRegularAtom[1]},Block[{$scalarFunctions=<|g->Function[{q},(1+q)^2-2q],f->Function[{q},g[q]+Log[-2q]]|>},
  orderedLimitRealForm[<|"Operation"->"Laurent","Variable"->q,"Point"->0,"Order"->0,"Coefficients"-><|
      0->f[q] r[0]-Log[2] r[0]+3 Derivative[1][r][0]+g[q]-1|>|>,q>0]["Coefficients"][0]===
   q^2+(1+q^2+I Pi+Log[q]) r[0]+3 Derivative[1][r][0]]],
 True,TestID->"real-form-evaluates-declared-functions-and-keeps-one-coefficient-per-atom-Taylor-coefficient"]

VerificationTest[
 Module[{p,t,node,step},
  node=<|"Operation"->"PrincipalParts","Parameter"->p,"Point"->0,
    "Poles"->{<|"Location"->1/t,"Order"->1,"Residue"->1|>},"Remainder"->0|>;
  step=<|"Operation"->"Laurent","Parameter"->t,"Point"->0,"Order"->0|>;
  {orderedLimitSplitPrincipalQ[node,step],
   orderedLimitSplitPrincipalQ[Append[node,"Poles"->{<|"Location"->t,"Order"->1,"Residue"->1|>}],Append[step,"Point"->p]]}],
 {False,False},TestID->"singular-or-coupled-pole-location-keeps-direct-remainder-expansion"]

VerificationTest[
 Module[{t,s},
  s=orderedLimitCoefficientSeries[(Exp[t]-1)/t^2,t,2];
  {s[[1]],s[[2]],s[[3]]}],
 {-1,3,{1,1/2,1/6,1/24}},TestID->"coefficient-jets-preserve-orders-after-leading-cancellation"]

VerificationTest[
 Module[{t,a,b,s,e},
  e=(1+2t+t^2)(a+b t)/(t^2(1-t));
  s=orderedLimitCoefficientSeries[e,t,2];
  Expand[Total[MapIndexed[#1 t^(s[[1]]+First[#2]-1)&,s[[3]]]]-Normal[Series[e,{t,0,2}]]]],
 0,TestID->"coefficient-jet-convolution-agrees-with-rational-series"]

VerificationTest[
 Module[{t},orderedLimitLaurent[Sqrt[t],<|"Operation"->"Laurent","Parameter"->t,"Point"->0,"Order"->1|>]],
 _Failure,SameTest->MatchQ,TestID->"fractional-powers-still-report-non-Laurent-series"]

VerificationTest[
 Module[{a,b},
  executionCanonicalHash[HoldComplete[f[a,a]]]==executionCanonicalHash[HoldComplete[f[b,b]]]],
 True,TestID->"item-graph-hash-preserves-generated-symbol-renaming"]

VerificationTest[
 Module[{a},DuplicateFreeQ[executionCanonicalHash/@{
   HoldComplete[f[a]],HoldComplete[g[a]],HoldComplete[f[a,a]],
   HoldComplete[f[{a}]],HoldComplete[f["a"]]}]],
 True,TestID->"item-graph-hash-distinguishes-heads-multiplicity-and-atom-types"]

VerificationTest[
 Module[{a=1,b=2},
  executionCanonicalHash[HoldComplete[f[a]]]==executionCanonicalHash[HoldComplete[f[b]]]],
 True,TestID->"item-graph-hash-keeps-held-symbol-own-values-unevaluated"]

VerificationTest[
 Module[{directory=CreateDirectory[],destination=CreateDirectory[],key=StringRepeat["a",64],
     path,input,canonical,read,restored,copied,before,result},WithCleanup[
  input=<|"Variable"->Unique["x"]|>;
  canonical=integralItemCanonicalResult[input,input["Variable"]^2,{}];
  path=FileNameJoin[{directory,"result-"<>StringTake[key,32]<>".wxf"}];
  bareStageItemWrite[path,<|"Key"->key,"Result"->canonical|>];
  read=Internal`InheritedBlock[{stageReadResult},
    stageReadResult[_,"StageItem"]:=Throw["PayloadReadDuringIndex"];
    Catch[bareStageReadItems[directory]]];
  restored=integralItemRestoreResult[input,read["ItemResults"][key],{}];
  before=FileDate[path];
  bareStageItemRecorder[directory,directory,<||>,"06-outer"]["CollectionItem"][key,read["ItemResults"][key]];
  copied=FileNameJoin[{destination,FileNameTake[path]}];
  bareStageRecordCollection[copied,key,read["ItemResults"][key]];
  result={Keys[read["ItemResults"]]==={key},restored===input["Variable"]^2,
    FileDate[path]===before,stageReadResult[copied,"StageItem"]["Result"]===canonical};
  DeleteFile[path];
  Append[result,MatchQ[integralItemRestoreResult[input,read["ItemResults"][key],{}],
    Failure["StageItemReadFailed",_]]],
  DeleteDirectory[directory,DeleteContents->True];DeleteDirectory[destination,DeleteContents->True]]],
 {True,True,True,True,True},TestID->"continuation-loads-only-consumed-items-and-preserves-completed-files"]

VerificationTest[
 Module[{directory=CreateDirectory[],read,stage,result,key=StringRepeat["n",140],path},WithCleanup[
  path=FileNameJoin[{directory,"result-variable-key.wxf"}];
  bareStageItemWrite[path,<|"Key"->key,"Result"->HoldComplete[23]|>];
  read=bareStageReadItems[directory];
  stage=FileNameJoin[{directory,"stage.wxf"}];
  stageWriteResult[stage,<|"ItemResults"->read["ItemResults"]|>];
  result=stageReadResult[stage,"StageItem"];
  {Keys[read["ItemResults"]]==={key},result===<|"ItemResults"-><|key->HoldComplete[23]|>|>,
    FreeQ[result,_stageItemReference]},
  DeleteDirectory[directory,DeleteContents->True]]],
 {True,True,True},TestID->"item-index-variable-key-and-self-contained-stage-write"]

End[];
