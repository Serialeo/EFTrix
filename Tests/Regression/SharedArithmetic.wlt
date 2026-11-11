(* Generic mathematics and representation tests; no detector baseline. *)
Begin["EFTrix`Private`"];

VerificationTest[
 Block[{$scalarFunctions=<||>},Module[{a,x,y,p,e,s},
  p=Sum[(a+j) x^j/(j+1),{j,0,8}];e={p^2,(1+y) p};s=scalarFunctionShare[e];
  {scalarFunctionEvaluate[s]===e,LeafCount[{s,$scalarFunctions}]<LeafCount[e]}]],
 {True,True},TestID->"shared-arithmetic-exact-and-smaller"]

VerificationTest[
 Block[{$scalarFunctions=<||>},Module[{p,x,f,s},
  f=scalarFunctionDefine[Sum[(p+j) x^j/(j+1),{j,0,8}]];
  s=orderedLimitPowerSeries[f^2/.p->2/7+z,z,2];
  Expand[scalarFunctionEvaluate[Normal[s]]-
    Normal[Series[Sum[(2/7+z+j) x^j/(j+1),{j,0,8}]^2,{z,0,2}]]]]],
 0,TestID->"shared-arithmetic-Taylor"]

VerificationTest[
 Block[{$scalarFunctions=<||>},Module[{a,p,x,f,s,actual},
  f=scalarFunctionDefine[Sum[(p+j) x^j/(j+1),{j,0,8}]];
  s=ScalarIntegral[{x},{{0,1}},x^a f,<||>];
  actual=eulerLeafIntegrate[s,{p,a},{2/7,0},{{0,0},{1,0},{0,1}},$scalarFunctions];
  actual===<|{0,0}->Sum[(2/7+j)/(j+1)^2,{j,0,8}],
    {1,0}->Sum[1/(j+1)^2,{j,0,8}],{0,1}->-Sum[(2/7+j)/(j+1)^3,{j,0,8}]|>]],
 True,TestID->"shared-regular-integral-requested-coefficients"]

VerificationTest[
 Block[{$scalarFunctions=<||>},Module[{a,p,x,f,s,steps,result},
  f=scalarFunctionDefine[Sum[(p+j) x^j/(j+1),{j,0,8}]];
  s=RegularFactor[ScalarIntegral[{x},{{0,1}},x^a f,<||>]];
  steps={<|"Operation"->"Laurent","Parameter"->p,"Point"->2/7,"Order"->1|>,
    <|"Operation"->"Limit","Parameter"->a,"Point"->0|>};
  result=bareOrderedExpansionItems[s,$scalarFunctions,steps,True,{{1}},1,<||>,0];
  Lookup[result["Tree"]["Coefficients"],{0,1}]]],
 {15372971/8890560,9778141/6350400},TestID->"shared-regular-integral-ordered-limit-values"]

VerificationTest[
 orderedLimitAtomValues[<|"Value"->Derivative[2][orderedLimitRegularAtom[1]][0]|>,
  <|orderedLimitRegularAtom[1]-><|{0}-><|{2}->3/7|>|>|>],
 <|"Value"->6/7|>,TestID->"Taylor-value-substitution-evaluates-in-records"]

VerificationTest[
 Module[{x,y,z},
  integralCanonicalBound[ScalarIntegral[{x},{{0,1}},x+ScalarIntegral[{x},{{0,x}},x,<||>],<||>]]===
  integralCanonicalBound[ScalarIntegral[{y},{{0,1}},y+ScalarIntegral[{z},{{0,y}},z,<||>],<||>]]],
 True,TestID->"canonical-integral-nested-shadowing"]

VerificationTest[
 Block[{$scalarFunctions=<||>},Module[{x=executionSymbol["x"],y=executionSymbol["y"],p,f,record,restored},
  f=scalarFunctionDefine[Sum[(p+j) x^j/(j+1),{j,0,8}]];
  record=integralItemCanonicalResult[<|"Variable"->x,"Parameter"->p|>,<|"Value"->f,"Functions"->$scalarFunctions|>,{}];
  restored=integralItemRestoreResult[<|"Variable"->y,"Parameter"->p|>,record,{}];
  Block[{$scalarFunctions=restored["Functions"]},
   scalarFunctionEvaluate[restored["Value"]]===Sum[(p+j) y^j/(j+1),{j,0,8}]]]],
 True,TestID->"shared-item-generated-symbol-restoration"]

VerificationTest[
 Block[{$scalarFunctions=<||>},Module[{p,x,f,context,data,result},
  f=scalarFunctionDefine[Sum[(p+j) x^j/(j+1),{j,0,8}]];
  context=<|"MemberItems"->{{{2,1}},{{3,1}}}|>;
  data=celestialRemainderAssemblyData[context,<|1-><|"Value"->f,"Functions"->$scalarFunctions,"Conditions"->{}|>|>,{1,2}];
  result=celestialRemainderAssemble[data[[1,"Data"]],{<||>,<||>}];
  Block[{$scalarFunctions=result["Functions"]},
    Expand[scalarFunctionEvaluate[result["Value"]]-5 Sum[(p+j) x^j/(j+1),{j,0,8}]]]]],
 0,TestID->"shared-source-assembly-declarations"]

VerificationTest[
 Block[{$scalarFunctions=<||>},Module[{p,x,f},
  f=scalarFunctionDefine[Gamma[p] Sum[x^j/(j+1),{j,0,8}]];
  orderedLimitPoles[f,p,0,{}]]],
 {0},TestID->"declared-function-poles-remain-visible"]

VerificationTest[
 Block[{$scalarFunctions=<||>},Module[{p,x,f},
  f=scalarFunctionDefine[p Sum[x^j/(j+1),{j,0,8}]];
  orderedLimitPoles[Gamma[f],p,0,{}]]],
 {0},TestID->"declared-Gamma-argument-poles-remain-visible"]

VerificationTest[
 Block[{$scalarFunctions=<||>},Module[{p,x,f,polynomial,actual,expected},
  polynomial=Sum[x^j/(j+1),{j,0,8}];f=scalarFunctionDefine[p (1+p) polynomial];
  actual=orderedLimitSeries[1/f,{p,0,1}];
  expected=Series[1/(p (1+p) polynomial),{p,0,1}];
  Together[scalarFunctionEvaluate[Normal[actual]]-Normal[expected]]]],
 0,TestID->"inverse-declared-zero-has-correct-Laurent-pole"]

VerificationTest[
 Module[{x,a,steps,result},
  steps={<|"Operation"->"Laurent","Parameter"->a,"Point"->0,"Order"->0|>};
  result=Reap[outerEulerIntegral[x^a Boole[x<0],{x},<|x->{0,1}|>,True,<||>,<||>,steps],
    scalarFunctionDefinitions];
  {First[result],Last[result]}],
 {0,{{<||>}}},TestID->"empty-Euler-candidate-keeps-empty-function-table"]

VerificationTest[
 Module[{x,a,id,steps,plan,input,context,results,advanced,n=1},
  steps={<|"Operation"->"Laurent","Parameter"->a,"Point"->0,"Order"->0|>};
  plan=outerEulerPlan[x^a Boole[x<0],{x},<|x->{0,1}|>,True,<||>,<||>,steps];
  input=<|"IBPBackend"-><||>|>;
  context=outerIntegrationCollectionPrepare[{<|"Items"->{input}|>}]["Context"];
  results=<|1-><|"Value"->id,"Functions"-><||>,"Conditions"->{},"Truncation"->{},
    "Pending"->{<|"Id"->id,"Plan"->plan,"Success"->{{},{}},"Fallback"->{99,{},{}}|>}|>|>;
  advanced=outerIntegrationAdvance[context,results];
  While[advanced["Inputs"]=!={},
    Do[results[++n]=outerIntegrationEvaluate[item],{item,advanced["Inputs"]}];
    advanced=outerIntegrationAdvance[advanced["Context"],results]];
  outerIntegrationOutcome[advanced["Context"],results,1]],
 <|"Value"->0,"Functions"-><||>,"Conditions"->{},"Truncation"->{}|>,
 TestID->"empty-Euler-candidate-collection-sum"]

VerificationTest[
 Module[{r,s,v,l,u,assumptions,rules,integrands,result,numeric},
  l=r-Sqrt[s];u=r+Sqrt[s];
  assumptions=Element[{r,s,v},Reals] && s>0 && r>Sqrt[s] && l<v<u;
  rules={r->7/3,s->2/3};
  integrands={(r+s)^6 (1+v^2) (v-l)^(1/3) (u-v)^(2/5),
    (-(v-l))^(1/3) (u-v)^(2/5)};
  Map[Function[f,
    result=outerChamberMellin[f,v,{l,u},assumptions];
    numeric=NIntegrate[Evaluate[f/.rules],{v,l/.rules,u/.rules},
      WorkingPrecision->40,AccuracyGoal->25,PrecisionGoal->25];
    AssociationQ[result] && Abs[N[result["Value"]/.rules,35]-numeric]<10^-20],integrands]],
 {True,True},TestID->"algebraic-chamber-endpoints-and-principal-branch-numerical"]

VerificationTest[
 Module[{f,g,h,k,unused,functions,prepared},
  functions=<|f->Function[g[#]+k[1][#]],g->Function[h[#]],h->Function[g[#]],
    k[1]->Function[#^2],unused->Function[Exp[#]]|>;
  prepared=integralFunctionDependencies[functions];
  {integralReferencedFunctions[f[x],functions,prepared]===KeyTake[functions,Sort[{f,g,h,k[1]}]],
   integralReferencedFunctions[k[1][x],functions,prepared]===KeyTake[functions,{k[1]}],
   integralReferencedFunctions[x+1,functions,prepared]===<||>}],
 {True,True,True},TestID->"function-closure-transitive-cyclic-and-compound-names"]

VerificationTest[
 Module[{f,g,functions,prepared,results},
  functions=<|f->Function[g[#]],g->Function[#^2]|>;
  prepared=integralFunctionDependencies[functions];
  results=Internal`InheritedBlock[{integralFunctionIndex},
    integralFunctionIndex[_Association]:=Throw["IndexRebuilt"];
    Catch[integralReferencedFunctions[#,functions,prepared]&/@{f[x],g[x],1}]];
  results==={KeyTake[functions,Sort[{f,g}]],KeyTake[functions,{g}],<||>}],
 True,TestID->"prepared-function-closures-reuse-name-index"]

VerificationTest[
 Module[{before,after,result,pole,x,a,names},
  names=Function[{},Flatten[Names["EFTrix`Private`"<>#<>"$*"]&/@
    {"factor","multiply","kind","lower","normalize","normalizationIds","normalizations","endpoint","moment"}]];
  before=names[];
  result=eulerLeafIntegrate[ScalarIntegral[{x},{{0,1}},x^a/(1+x),<||>],{a},{0},{{0},{1},{2}},<||>];
  pole=eulerLeafIntegrate[ScalarIntegral[{x},{{0,1}},x^a/(1+x)^3,<||>],{a},{0},{{0},{1}},<||>];
  after=Complement[names[],before];
  {result===<|{0}->Log[2],{1}->-Pi^2/12,{2}->3 Zeta[3]/4|>,pole[{0}]===3/8,
   AllTrue[after,ToExpression[#,InputForm,
     Function[s,OwnValues[s]==={} && DownValues[s]==={},HoldAllComplete]]&]}],
 {True,True,True},TestID->"regular-integral-releases-local-helper-definitions"]

VerificationTest[
 Module[{x,a,value},
  value=eulerLeafIntegrate[ScalarIntegral[{x},{{0,Infinity}},(1+x)^a/(1+x)^8,<||>],
    {a},{0},{{0},{1},{2},{3}},<||>];
  value],
 <|{0}->1/7,{1}->1/49,{2}->1/343,{3}->1/2401|>,
 TestID->"half-line-repeated-pole-Taylor-coefficients"]

VerificationTest[
 And@@Flatten@Table[{
  Together[mplPoleMoment[-1,{-1},m,"HalfLine"]-1/(m-1)^2]===0,
  Together[mplPoleMoment[-1,{-1,-1},m,"HalfLine"]-1/(m-1)^3]===0,
  Together[mplPoleMoment[-1,{0},m,"HalfLine"]+HarmonicNumber[m-2]/(m-1)]===0,
  Together[mplPoleMoment[0,{-1},m,"HalfLine"]-(-1)^m/(m-1)^2]===0,
  Together[mplStandard[mplPoleMoment[-1,{0,-1},m,"HalfLine"]]-(Zeta[2]-HarmonicNumber[m-2,2])/(m-1)]===0},
  {m,{2,3,8}}],
 True,TestID->"half-line-repeated-pole-endpoint-finite-parts"]

VerificationTest[
 Module[{x,a,b,p,coefficients},
  p=3+7 x^2+a x^5+b x^8;coefficients=CoefficientRules[p,{x}];
  {mplPolynomialExpandedQ[p,x],mplPolynomialExpandedQ[(1+x)^8,x],
   And@@Flatten@Table[Together[mplPolynomialPoleJet[coefficients,point,3][[j+1]]-
     (D[p,{x,j}]/j!/.x->point)]===0,{point,{0,1,a/b,I,Sqrt[2]}},{j,0,3}]}],
 {True,False,True},TestID->"sparse-polynomial-pole-jet-at-rational-and-algebraic-points"]

VerificationTest[
 Module[{f,g,h,unused,functions},
  functions=<|f->Function[g[#]],g->Function[h[#]],h->Function[g[#]],unused->Function[Exp[#]]|>;
  Internal`InheritedBlock[{integralFunctionDependencies},
   integralFunctionDependencies[_Association]:=Throw["WholeTableIndexed"];
   {Catch[integralReferencedFunctions[1,functions]]===<||>,
    Catch[integralReferencedFunctions[f[x],functions]]===KeyTake[functions,Sort[{f,g,h}]]}]],
 {True,True},TestID->"single-function-closure-visits-only-reached-definitions"]

End[];
