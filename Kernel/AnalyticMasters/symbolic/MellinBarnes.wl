(* Deterministic closed-form grammar for the Symbolic line. Classification
   uses the actual Gamma arguments, slopes and convergence region. No residue
   search or closed-form trial is an admission criterion. Each admitted form
   is evaluated once by its defining Gamma/Meijer/hypergeometric identity. *)
ClearAll[mellinBarnesBlocks,mellinBarnesTaylorForm,mellinBarnesUnitSlopes,
  mellinBarnesGammaPolynomial,mellinBarnesPolynomialValue,
  mellinBarnesAnalyticForm,mellinBarnesMeijerValue,mellinBarnesFormValue];

(* Gamma[a+n]/Gamma[a] is a finite polynomial for nonnegative integer n,
   including a at a Gamma pole. Apply this identity before evaluating any
   Gamma constants; an apparent zero prefactor must not erase the answer. *)
mellinBarnesGammaPolynomial[data_Association] := Module[
  {num=data["Numerator"],den=data["Denominator"],polynomial=1,position,shift,arg,j},
  Do[
    position=SelectFirst[Range[Length[num]],
      With[{n=Together[num[[#]]-arg]},IntegerQ[n]&&n>=0]&,None];
    If[position===None,Continue[]];
    shift=Together[num[[position]]-arg];
    polynomial*=Times@@Table[arg+j,{j,0,shift-1}];
    num=Delete[num,position];den=Delete[den,First@FirstPosition[den,arg]],
    {arg,data["Denominator"]}];
  Join[data,<|"Numerator"->num,"Denominator"->den,"Polynomial"->Expand[polynomial]|>]
];

mellinBarnesBlocks[data_Association] := Module[{vars=data["Variables"],args,graph,i,j},
  args=Join[data["Numerator"],data["Denominator"]];
  graph=Graph[vars,Flatten[Table[If[i<j && AnyTrue[args,
    !FreeQ[#,vars[[i]]]&&!FreeQ[#,vars[[j]]]&],UndirectedEdge[vars[[i]],vars[[j]]],{}],
    {i,Length[vars]},{j,Length[vars]}]]];
  Map[Function[block,<|"Variables"->block,
    "Scales"->data["Scales"][[Flatten[Position[vars,#]&/@block]]],
    "Numerator"->Select[data["Numerator"],!FreeQ[#,Alternatives@@block]&],
    "Denominator"->Select[data["Denominator"],!FreeQ[#,Alternatives@@block]&]|>],ConnectedComponents[graph]]
];

mellinBarnesTaylorForm[block_Association,conditions_] := Module[
  {vars=block["Variables"],num=block["Numerator"],den=block["Denominator"],k,
   upper,lower,slopes,groups,position,a,b,x,degree,region,shared,constant,v,arg,part,i},
  k=Length[vars];If[!MemberQ[{1,2},k],Return[None]];
  Do[position=FirstPosition[num,-v,None,{1},Heads->False];
    If[position===None,Return[None,Module]];num=Delete[num,position],{v,vars}];
  groups=Join[IdentityMatrix[k],If[k===2,{{1,1}},{}]];
  upper=ConstantArray[{},Length[groups]];lower=upper;
  Do[Do[
    slopes=Coefficient[arg,#]&/@vars;
    If[!MemberQ[groups,slopes] || !FreeQ[arg-slopes.vars,Alternatives@@vars],Return[None,Module]];
    position=First@FirstPosition[groups,slopes];
    If[part===1,upper[[position]]=Append[upper[[position]],arg/.Thread[vars->0]],
      lower[[position]]=Append[lower[[position]],arg/.Thread[vars->0]]],
    {arg,If[part===1,num,den]}],{part,2}];
  If[!TrueQ[Refine[And@@Thread[Re[num/.Thread[vars->0]]>0],conditions]],Return[None]];
  If[AnyTrue[den/.Thread[vars->0],
      TrueQ[Refine[Element[#,Integers]&&#<=0,conditions]]&],Return[None]];
  x=-block["Scales"];
  If[k===1,
    region=Which[Length[upper[[1]]]<=Length[lower[[1]]],True,
      Length[upper[[1]]]===Length[lower[[1]]]+1,Abs[First[x]]<1,True,False],
    degree=Table[Length[upper[[3]]]+Length[upper[[i]]]-Length[lower[[3]]]-Length[lower[[i]]]-1,{i,2}];
    shared=Length[upper[[3]]]-Length[lower[[3]]];
    region=Which[AnyTrue[degree,#>0&],False,AllTrue[degree,#<0&],True,
      degree==={0,0} && shared>0,Total[Abs[x]^(1/shared)]<1,
      degree==={0,0},And@@Thread[Abs[x]<1],True,False]];
  If[region===False || !TrueQ[Simplify[region,Assumptions->conditions]],Return[None]];
  constant=Times@@Gamma[num/.Thread[vars->0]]/Times@@Gamma[den/.Thread[vars->0]];
  If[k===1,<|"Kind"->"Hypergeometric","Upper"->First[upper],"Lower"->First[lower],
      "Arguments"->x,"Factor"->constant|>,
    <|"Kind"->"KampeDeFeriet","Upper"->upper[[{3,1,2}]],"Lower"->lower[[{3,1,2}]],
      "Arguments"->x,"Factor"->constant|>]
];

mellinBarnesUnitSlopes[block_Association,conditions_] := Module[
  {num=block["Numerator"],den=block["Denominator"],variable=First[block["Variables"]],
   scale=First[block["Scales"]],slopes,l,u=executionSymbol["meijerVariable"],x,
   factor=1,expand,a1={},a2={},b1={},b2={},g,j},
  slopes=Coefficient[Join[num,den],variable];
  If[MemberQ[slopes,0] || !AllTrue[slopes,IntegerQ[#]||Head[#]===Rational&] ||
      !FreeQ[Join[num,den]-slopes variable,variable] ||
      Total[Abs[Take[slopes,Length[num]]]]<=Total[Abs[Drop[slopes,Length[num]]]] ||
      !TrueQ[Simplify[scale>0,Assumptions->conditions]],Return[None]];
  l=LCM@@Denominator[slopes];factor=l;
  num=num/.variable->l u;den=den/.variable->l u;x=scale^l;
  expand[arg_,sign_] := Module[{k=Abs[Coefficient[arg,u]],w},
    If[k===1,Return[{arg}]];w=arg/k;
    factor*=((2 Pi)^((1-k)/2) k^((arg/.u->0)-1/2))^sign;
    x*=k^(sign Coefficient[arg,u]);Table[w+j/k,{j,0,k-1}]];
  num=Flatten[expand[#,1]&/@num];den=Flatten[expand[#,-1]&/@den];
  Do[If[Coefficient[g,u]===1,AppendTo[a1,1-(g/.u->0)],AppendTo[b1,g/.u->0]],{g,num}];
  Do[If[Coefficient[g,u]===1,AppendTo[b2,1-(g/.u->0)],AppendTo[a2,g/.u->0]],{g,den}];
  <|"Kind"->"MeijerG","Upper"->{a1,a2},"Lower"->{b1,b2},"Argument"->x,"Factor"->factor|>
];

mellinBarnesAnalyticForm[data_Association,conditions_] := Module[
  {normalized,vars=data["Variables"],constant,forms,form,
   scope=conditions&&data["Conditions"],valueConditions=Lookup[data,"ValueConditions",data["Conditions"]],scales,base},
  (* A proved Dirichlet-orientation germ supplies normalized Pochhammer
     arrays. Terminating upper parameters are specialized as Pochhammers
     before any standalone Gamma at a nonpositive integer can be evaluated.
     An array whose arguments all vanish is its constant term; any other
     array is a multiple series with no standard closed form and gives None. *)
  If[KeyExistsQ[data,"NormalizedTerms"],
    forms=mellinBarnesAnalyticForm[#,conditions]&/@data["NormalizedTerms"];
    If[MemberQ[forms,None],Return[None]];
    Return[<|"Kind"->"FiniteSum","Factor"->data["Prefactor"],"Conditions"->valueConditions,"Forms"->forms|>]];
  If[KeyExistsQ[data,"NormalizedUpper"],
    Return[If[AllTrue[data["Arguments"],#===0&],
      <|"Kind"->"Closed","Value"->1,"Factor"->data["Prefactor"],"Conditions"->valueConditions|>,None]]];
  normalized=mellinBarnesGammaPolynomial[data];
  If[normalized["Polynomial"]=!=1,
    scales=Table[executionSymbol["barnesScale"],Length[vars]];
    base=mellinBarnesAnalyticForm[Append[KeyDrop[normalized,"Polynomial"],"Scales"->scales],
      scope&&And@@MapThread[Equal,{scales,data["Scales"]}]];
    If[base===None,Return[None]];
    Return[<|"Kind"->"GammaPolynomial","Variables"->vars,"Scales"->scales,
      "RestoreRules"->Thread[scales->data["Scales"]],
      "Polynomial"->normalized["Polynomial"],"Form"->base,"Conditions"->valueConditions|>]];
  If[AnyTrue[Join[normalized["Numerator"],normalized["Denominator"]],
      FreeQ[#,Alternatives@@vars] && IntegerQ[#] && #<=0&],Return[None]];
  constant=normalized["Prefactor"] Times@@Gamma[Select[normalized["Numerator"],FreeQ[#,Alternatives@@vars]&]]/
    Times@@Gamma[Select[normalized["Denominator"],FreeQ[#,Alternatives@@vars]&]];
  forms=Table[
    (* Canonical Taylor poles are a different mathematical shape from general
       one-fold contours; the shape selects exactly one defining identity. *)
    form=Which[
      Length[block["Variables"]]===1 && TrueQ[Simplify[First[block["Scales"]]>0,Assumptions->scope]],
        mellinBarnesUnitSlopes[block,scope],
      True,mellinBarnesTaylorForm[block,scope]];
    If[form===None,Return[None,Module]];form,{block,mellinBarnesBlocks[normalized]}];
  <|"Factor"->constant,"Forms"->forms,"Conditions"->valueConditions|>
];

(* Multiplication by a Barnes coordinate is the exact Euler derivative in
   its scale. The polynomial is finite; no parameter series is introduced. *)
mellinBarnesPolynomialValue[form_Association] := Module[
  {pair=analyticConditionalData[mellinBarnesFormValue[form["Form"]]],
   scales=form["Scales"],terms,value,powers,i},
  If[scales==={},Return[ConditionalExpression[form["Polynomial"] pair[[1]],pair[[2]]]]];
  terms=Map[Function[term,
    powers=First[term];value=pair[[1]];
    Do[value=Nest[Function[body,scales[[i]] D[body,scales[[i]]]],value,powers[[i]]],
      {i,Length[scales]}];Last[term] value],
    CoefficientRules[form["Polynomial"],form["Variables"]]];
  ConditionalExpression[Total[terms]/.form["RestoreRules"],pair[[2]]]
];

mellinBarnesMeijerValue[form_Association] := Module[
  {normalizations=Lookup[form,"GammaNormalizations",{}]},
  GammaNormalizedMeijerG[form["Upper"],form["Lower"],form["Argument"],
    normalizations,Lookup[form,"BoundarySide",1]]
];

mellinBarnesFormValue[form_Association] := Switch[Lookup[form,"Kind",None],
  "FiniteSum",With[{pairs=analyticConditionalData/@(mellinBarnesFormValue/@form["Forms"])},
    ConditionalExpression[form["Factor"] Total[First/@pairs],form["Conditions"]&&And@@(Last/@pairs)]],
  "Closed",ConditionalExpression[form["Factor"] form["Value"],Lookup[form,"Conditions",True]],
  "GammaPolynomial",mellinBarnesPolynomialValue[form],
  "Hypergeometric",form["Factor"] HypergeometricPFQ[form["Upper"],form["Lower"],First[form["Arguments"]]],
  "KampeDeFeriet",form["Factor"] KampeDeFeriet[form["Upper"],form["Lower"],Sequence@@form["Arguments"]],
  "MeijerG",form["Factor"] mellinBarnesMeijerValue[form],
  _,ConditionalExpression[form["Factor"] Times@@(mellinBarnesFormValue/@form["Forms"]),form["Conditions"]]
];

(* Scalar parameter chart of the Symbolic line. A form is admitted by the
   shared closed-form grammar before evaluation; other forms stay outside. *)
ClearAll[mellinBarnesCube,mellinBarnesIntegrate,mellinBarnesSectorIntegrate];

mellinBarnesCube[expression_,variables_List,conditions_] := Module[
  {factors,powers=ConstantArray[0,Length[variables]],ends=ConstantArray[0,Length[variables]],
   prefactor=1,numerator={},denominator={},mbVariables={},scales={},validity=True,
   factor,base,power,multiplicity,rules,constant,terms,z,weights,endpoint,i},
  factors=If[Head[expression]===Times,List@@expression,{expression}];
  Do[
    If[FreeQ[factor,Alternatives@@variables],prefactor*=factor;Continue[]];
    {base,power}=If[Head[factor]===Power,List@@factor,{factor,1}];
    If[!FreeQ[power,Alternatives@@variables] || !PolynomialQ[base,variables],Return[None,Module]];
    base=Total[(Simplify[Last[#],Assumptions->conditions] Times@@(variables^First[#]))&/@CoefficientRules[base,variables]];
    (* Only positive endpoint factors are split off a principal power. *)
    Do[
      multiplicity=Exponent[base,variables[[i]],Min];
      powers[[i]]+=multiplicity power;
      base=Cancel[base/variables[[i]]^multiplicity];
      While[!FreeQ[base,variables[[i]]] &&
          Simplify[endpoint=Expand[base/.variables[[i]]->1],Assumptions->conditions]===0,
        ends[[i]]+=power;base=Cancel[(base-endpoint)/(1-variables[[i]])]],{i,Length[variables]}];
    If[FreeQ[base,Alternatives@@variables],prefactor*=base^power;Continue[]];
    rules=CoefficientRules[Expand[base],variables];
    constant=With[{coefficients=Association[rules],zero=ConstantArray[0,Length[variables]]},
      If[KeyExistsQ[coefficients,zero],coefficients[zero],0]];
    If[IntegerQ[power]&&TrueQ[Refine[constant<0,conditions]],
      prefactor*=(-1)^power;base=-base;constant=-constant;rules=CoefficientRules[Expand[base],variables]];
    If[!TrueQ[Refine[constant>0,conditions]],Return[None,Module]];
    terms=Select[rules,First[#]=!=ConstantArray[0,Length[variables]]&];
    (* Polynomial numerators require finite expansion, not a singular MB
       representation with 1/Gamma[-integer]. *)
    If[IntegerQ[power] && power>=0,Return[None,Module]];
    z=Table[executionSymbol["barnesCoordinate"],Length[terms]];
    weights=Last/@terms/constant;
    mbVariables=Join[mbVariables,z];scales=Join[scales,weights];
    numerator=Join[numerator,-z,{-power+Total[z]}];AppendTo[denominator,-power];
    powers+=Transpose[First/@terms].z;
    prefactor*=constant^power;
    (* Positive coefficients define a positive polynomial on the cube at
       every positive scale. A Taylor polydisc is needed only for the other
       principal-branch chart, not for the positive Meijer-G chart. *)
    If[!AllTrue[weights,TrueQ[Refine[#>0,conditions]]&],
      validity=validity&&Total[Abs[weights]]<1],
    {factor,factors}];
  numerator=Join[numerator,1+powers,1+ends];
  denominator=Join[denominator,2+powers+ends];
  (* The endpoint bounds and a separating Barnes contour supply an initial
     domain. The resulting special functions retain their meromorphic
     parameter dependence; no dimension or exponent is expanded. *)
  validity=validity&&And@@Thread[Re[1+(powers/.Thread[mbVariables->0])]>0]&&
    And@@Thread[Re[1+ends]>0];
  validity=eulerMellinBarnesContourDomain[numerator,mbVariables,validity];
  If[validity===False || TrueQ[Refine[Not[validity],conditions]],Return[None]];
  <|"Prefactor"->prefactor,"Variables"->mbVariables,"Scales"->scales,
    "Numerator"->numerator,"Denominator"->denominator,"Conditions"->validity|>
];

(* Representation construction is separate from executing an admitted form. *)
ClearAll[mellinBarnesPrepare];
mellinBarnesPrepare[expression_,variables_List,domains_List,conditions_] := Module[
  {coordinates,rules,jacobian,kernel,data,form,terms,forms,interior,term,endpoints,markers},
  If[variables==={},Return[If[completeQ[expression],
    <|"Operation"->"Symbolic","Forms"->{},"Prefactor"->expression|>,None]]];
  If[!FreeQ[expression,_HeavisideTheta|_UnitStep|_DiracDelta|_Derivative|_Piecewise|_Inactive],Return[None]];
  If[!FreeQ[domains,Alternatives@@variables],Return[None]];
  coordinates=Table[executionSymbol["eulerCoordinate"],Length[variables]];
  If[AllTrue[domains,FreeQ[#,Infinity|-Infinity]&&TrueQ[Refine[#[[2]]>#[[1]],conditions]]&],
    rules=MapThread[#1->#2[[1]]+(#2[[2]]-#2[[1]])#3&,{variables,domains,coordinates}];
    jacobian=Times@@(Subtract@@Reverse[#]&/@domains),
    If[!AllTrue[domains,#==={0,Infinity}&],Return[None]];
    rules=MapThread[#1->#2/(1-#2)&,{variables,coordinates}];
    jacobian=Times@@((1-#)^-2&/@coordinates)];
  interior=conditions&&And@@Thread[0<coordinates]&&And@@Thread[coordinates<1];
  kernel=Refine[expression/.rules,interior] jacobian;
  kernel=kernel/.Power[base_,power_]/;!FreeQ[base,Alternatives@@coordinates]:>
    With[{rational=Together[base]},With[{n=Numerator[rational],d=Denominator[rational]},
      If[d=!=1 && PolynomialQ[n,coordinates] && PolynomialQ[d,coordinates],
        Which[TrueQ[Refine[d>0,interior]],n^power d^-power,
          TrueQ[Refine[d<0,interior]],(-n)^power (-d)^-power,
          True,base^power],base^power]]];
  (* Finite linearity is a structural decomposition, performed before the
     closed-form grammar is selected. Endpoint principal powers stay intact. *)
  endpoints=1-coordinates;markers=Table[executionSymbol["endpointFactor"],Length[coordinates]];
  kernel=kernel/.Thread[endpoints->markers];
  kernel=kernel/.Power[base_,power_Integer?Positive]/;
    !FreeQ[base,Alternatives@@coordinates]&&PolynomialQ[base,coordinates]:>Expand[base^power];
  kernel=Expand[kernel]/.Thread[markers->endpoints];
  terms=If[Head[kernel]===Plus,List@@kernel,{kernel}];
  forms=Table[data=mellinBarnesCube[term,coordinates,conditions];
    If[data===None,Return[None,Module]];
    form=mellinBarnesAnalyticForm[data,conditions];
    If[form===None,Return[None,Module]];form,{term,terms}];
  <|"Operation"->"Symbolic","Forms"->forms,"Prefactor"->1|>
];

mellinBarnesIntegrate[expression_,variables_List,domains_List,conditions_] := Module[{prepared},
  prepared=mellinBarnesPrepare[expression,variables,domains,conditions];
  If[prepared===None,None,symbolicPreparedValue[prepared]]
];

ClearAll[symbolicPreparedValue];
symbolicPreparedValue[data_Association] := data["Prefactor"] If[data["Forms"]==={},1,
  Total[mellinBarnesFormValue/@data["Forms"]]];

ClearAll[symbolicPreparedConditions,symbolicGammaFactors,symbolicGammaReduce,symbolicSpecializeGamma];
symbolicPreparedConditions[data_Association] := If[data["Operation"]==="Batch",
  And@@(symbolicPreparedConditions/@data["Inputs"]),
  Lookup[data,"ConvergenceConditions",True]&&And@@Lookup[data["Forms"],"Conditions",True]];

symbolicGammaFactors[expression_] := Module[
  {factors=If[Head[expression]===Times,List@@expression,{expression}],
   coefficient=1,num={},den={},factor,arg,power},
  Do[Which[
    MatchQ[factor,Gamma[_]],AppendTo[num,First[factor]],
    MatchQ[factor,Power[Gamma[_],_Integer]],
      arg=factor[[1,1]];power=factor[[2]];
      If[power>0,num=Join[num,ConstantArray[arg,power]],den=Join[den,ConstantArray[arg,-power]]],
    FreeQ[factor,_Gamma],coefficient*=factor,
    True,Return[None,Module]],{factor,factors}];
  <|"Prefactor"->coefficient,"Numerator"->num,"Denominator"->den|>
];

(* Integer Gamma shifts are finite identities, also across apparent poles.
   Combine the full finite sum before any cone exponent is specialized. *)
symbolicGammaReduce[expression_] := Module[{expanded=Expand[expression],terms,values,data,term},
  terms=If[Head[expanded]===Plus,List@@expanded,{expanded}];
  values=Table[data=symbolicGammaFactors[term];If[data===None,Return[None,Module]];
    data=mellinBarnesGammaPolynomial[data];
    data["Prefactor"] data["Polynomial"] Times@@Gamma[data["Numerator"]]/
      Times@@Gamma[data["Denominator"]],{term,terms}];
  Factor[Together[Total[values]]]
];

(* Cone-power specialization is a value of the already integrated analytic
   Gamma family. This regular Gamma case needs substitution only. Singular
   special-function parameter limits do not belong to this input form. *)
symbolicSpecializeGamma[prepared_Association,rules_List,conditions_] := Module[
  {pair=analyticConditionalData[symbolicPreparedValue[prepared]],variables=First/@rules,
   value,arguments},
  value=symbolicGammaReduce[pair[[1]]];If[value===None,Return[None]];
  If[!FreeQ[value,(head_[arguments___]/;!MemberQ[{Plus,Times,Power,Gamma},head] &&
      !FreeQ[{arguments},Alternatives@@variables])],Return[None]];
  (* Reciprocal Gamma is entire. Only Gamma factors in the numerator need
     a regular-value domain; denominator poles may give an exact zero. *)
  arguments=Cases[value/.Power[Gamma[arg_],n_Integer?Negative]:>
    Inactive[Gamma][arg]^n,Gamma[arg_]:>arg,{0,Infinity}]/.rules;
  If[!AllTrue[arguments,TrueQ[Refine[Re[#]>0,conditions]] ||
      (NumberQ[#]&&!TrueQ[Element[#,Integers]&&#<=0])&],Return[None]];
  value=Cancel[value]/.rules;
  If[!completeQ[value] || !FreeQ[value,Alternatives@@variables],Return[None]];
  <|"Operation"->"Symbolic","Prefactor"->1,
    "Forms"->{<|"Factor"->value,"Forms"->{},"Conditions"->conditions|>}|>
];

(* Every master input already contains the classified form. *)
mellinBarnesSectorIntegrate[] := With[{value=mellinBarnesFormValue[request["Form"]]},
  With[{pair=analyticConditionalData[value]},
    ConditionalExpression[Piecewise[{{pair[[1]],And@@request["SectorConditions"]}},0],pair[[2]]]]];
