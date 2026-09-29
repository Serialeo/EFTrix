(* Euler densities on a finite box are converted to a Gamma-function MB
   integrand. The conic-hull package takes residues; FeynGKZ sums the result.
   All data below belong to this operation, not to a persistent solver IR. *)
ClearAll[mellinBarnesLoad,mellinBarnesCube,mellinBarnesEvaluate,mellinBarnesIntegrate];

mellinBarnesLoad[] := Module[{paths=request["Packages"],value,directory=Directory[]},
  If[!ContainsAll[Keys[paths],{"FeynGKZ","MBConicHulls"}],Return[None]];
  If[TrueQ[mellinBarnesLoaded],Return[True]];
  value=WithCleanup[
    Block[{$Path=Join[DirectoryName/@Lookup[paths,{"FeynGKZ","MBConicHulls"}],$Path],
        $Context="Global`",$ContextPath={"System`"},Global`FeynGKZPath=directory},
      CheckAbort[
        Check[Get[paths["FeynGKZ"]];$ContextPath={"System`"};
          Get[paths["MBConicHulls"]];True,Failure["MellinBarnesPackageLoadFailed",<||>]],
        Failure["MellinBarnesPackageAborted",<||>]]],SetDirectory[directory]];
  If[FailureQ[value],Return[value]];
  mellinBarnesLoaded=True;True
];

mellinBarnesCube[expression_,variables_List,conditions_] := Module[
  {factors,powers=ConstantArray[0,Length[variables]],ends=ConstantArray[0,Length[variables]],
   prefactor=1,numerator={},denominator={},mbVariables={},scales={},validity=True,
   factor,base,power,multiplicity,rules,constant,terms,z,weights,endpoint},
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
    z=Table[Unique["barnesCoordinate$",{Temporary}],Length[terms]];
    weights=Last/@terms/constant;
    mbVariables=Join[mbVariables,z];scales=Join[scales,weights];
    numerator=Join[numerator,-z,{-power+Total[z]}];AppendTo[denominator,-power];
    powers+=Transpose[First/@terms].z;
    prefactor*=constant^power;
    validity=validity&&Total[Abs[weights]]<1,
    {factor,factors}];
  numerator=Join[numerator,1+powers,1+ends];
  denominator=Join[denominator,2+powers+ends];
  (* This absolute-convergence polydisc fixes the original branch and the
     complete Taylor residue family. No arbitrary conic-hull solution is chosen. *)
  validity=validity&&And@@Thread[Re[1+(powers/.Thread[mbVariables->0])]>0]&&
    And@@Thread[Re[1+ends]>0];
  If[TrueQ[Refine[Not[validity],conditions]],Return[None]];
  <|"Prefactor"->prefactor,"Variables"->mbVariables,"Scales"->scales,
    "Numerator"->numerator,"Denominator"->denominator,"Conditions"->validity|>
];

mellinBarnesEvaluate[data_Association,conditions_] := Module[
  {loaded,mb,plan,origin,series,value,variables=data["Variables"],indices,validity,
   numerator,denominator,prefactor},
  loaded=mellinBarnesLoad[];If[loaded=!=True,Return[loaded]];
  If[variables==={},
    value=data["Prefactor"] Times@@Gamma[data["Numerator"]]/Times@@Gamma[data["Denominator"]],
    numerator=Select[data["Numerator"],!FreeQ[#,Alternatives@@variables]&];
    denominator=Select[data["Denominator"],!FreeQ[#,Alternatives@@variables]&];
    prefactor=data["Prefactor"] Times@@Gamma[Select[data["Numerator"],FreeQ[#,Alternatives@@variables]&]]/
      Times@@Gamma[Select[data["Denominator"],FreeQ[#,Alternatives@@variables]&]];
    mb=executionLogSpan["MellinBarnesRepresentation",<|"VariableCount"->Length[variables]|>,
      MBConicHulls`MBRep[prefactor,variables,data["Scales"],
        {numerator,denominator},MBConicHulls`CanonicalTransform->False]];
    plan=executionLogSpan["MellinBarnesResidueFamilies",<||>,
      MBConicHulls`ResolveMB[mb,MBConicHulls`RunInParallel->False,
        MBConicHulls`PrintSolutions->False]];
    origin=SelectFirst[Range[Length[plan[[1]]]],Function[i,
      Length[plan[[1,i]]]===1 &&
        Sort[plan[[8,4,1]][[plan[[2,First[plan[[1,i]]]]]]]]===Sort[-variables]],None];
    If[origin===None,Return[None]];
    series=executionLogSpan["MellinBarnesResidues",<|"SeriesIndex"->origin|>,
      MBConicHulls`EvaluateSeries[plan,{},origin,MBConicHulls`RunInParallel->False,
        MBConicHulls`RearrangeSeries->False,MBConicHulls`PrintSeries->False]];
    indices=Table[Subscript[MBConicHulls`n,i],{i,series[[3]]}];
    (* Noncanonical residue summation domains need a further representation
       change before FeynGKZ's 0..Infinity summation contract applies. *)
    If[!AllTrue[series[[4]],TrueQ[Refine[#,Element[indices,Integers]&&And@@Thread[indices>=0]]]&],
      Return[None]];
    If[series[[3]]>2,Return[None]];
    value=mellinBarnesClosedForm[series[[2]],indices];
    If[value===None || FailureQ[value],Return[value]]];
  validity=Refine[data["Conditions"],conditions];
  ConditionalExpression[value,validity]
];

mellinBarnesIntegrate[expression_,variables_List,domains_List,conditions_] := Module[
  {coordinates,rules,jacobian,kernel,data,values,expanded,interior,reflected},
  If[!ContainsAll[Keys[request["Packages"]],{"FeynGKZ","MBConicHulls"}],Return[None]];
  If[variables==={},Return[expression]];
  If[!FreeQ[expression,_HeavisideTheta|_UnitStep|_DiracDelta|_Derivative|_Piecewise],Return[None]];
  If[!FreeQ[domains,Alternatives@@variables],Return[None]];
  coordinates=Table[Unique["eulerCoordinate$",{Temporary}],Length[variables]];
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
  (* Preserve endpoint factors before using linearity: expanding a Jacobian
     such as 1-t would impose convergence on two artificially singular terms. *)
  data=mellinBarnesCube[kernel,coordinates,conditions];
  If[Length[coordinates]===1 &&
      !(AssociationQ[data]&&TrueQ[Refine[data["Conditions"],conditions]]),
    reflected=mellinBarnesCube[Factor[kernel/.First[coordinates]->1-First[coordinates]],coordinates,conditions];
    If[AssociationQ[reflected] && (data===None || TrueQ[Refine[reflected["Conditions"],conditions]]),
      data=reflected]];
  If[AssociationQ[data],Return[mellinBarnesEvaluate[data,conditions]]];
  expanded=Expand[kernel];
  If[Head[expanded]===Plus,
    values=mellinBarnesIntegrate[#,coordinates,ConstantArray[{0,1},Length[coordinates]],conditions]&/@(List@@expanded);
    If[AnyTrue[values,FailureQ],Return[SelectFirst[values,FailureQ]]];
    Return[If[MemberQ[values,None],None,Total[values]]]];
  None
];

(* A Mellin-Barnes representation (prefactor, variables, scales, Gamma
   arguments, convergence domain) is a product of independent blocks:
   variables sharing no Gamma argument integrate separately. A one-fold block
   is Meijer's G-function of its scale; its contour separates the left and
   right pole families exactly as the straight contour of the construction.
   Rational slopes are made integral by rescaling and reduced to unit slopes
   by Gauss's multiplication formula. Wider blocks use the residue families. *)
ClearAll[mellinBarnesBlocks,mellinBarnesMeijer,mellinBarnesUnitSlopes,mellinBarnesRepresentationValue];

mellinBarnesUnitSlopes[numerator_List,denominator_List,variable_,scale_] := Module[
  {slopes,l,u=Unique["meijerVariable$",{Temporary}],num,den,x,factor=1,expand},
  slopes=Coefficient[Join[numerator,denominator],variable];
  If[MemberQ[slopes,0] || !AllTrue[slopes,Head[#]===Integer || Head[#]===Rational&],Return[None]];
  l=LCM@@Denominator[slopes];factor=l;
  num=numerator/.variable->l u;den=denominator/.variable->l u;x=scale^l;
  (* Gamma(k w) = (2 Pi)^((1-k)/2) k^(k w - 1/2) Prod_j Gamma(w + j/k) *)
  expand[arg_,sign_]:=Module[{k=Abs[Coefficient[arg,u]],w},
    If[k===1,Return[{arg},Module]];w=arg/k;
    factor=factor ((2 Pi)^((1-k)/2) k^((arg/.u->0)-1/2))^sign;x=x k^(sign Coefficient[arg,u]);
    Table[w+j/k,{j,0,k-1}]];
  num=Flatten[expand[#,1]&/@num];den=Flatten[expand[#,-1]&/@den];
  <|"Numerator"->num,"Denominator"->den,"Variable"->u,"Scale"->x,"Factor"->factor|>
];

(* (1/2 Pi i) Int du x^u Prod Gamma(num)/Prod Gamma(den), unit slopes. *)
mellinBarnesMeijer[data_Association,originalScale_,conditions_] := Module[
  {u=data["Variable"],a1={},a2={},b1={},b2={},value,expanded},
  Do[If[Coefficient[g,u]===1,AppendTo[a1,1-(g/.u->0)],AppendTo[b1,g/.u->0]],{g,data["Numerator"]}];
  Do[If[Coefficient[g,u]===1,AppendTo[b2,1-(g/.u->0)],AppendTo[a2,g/.u->0]],{g,data["Denominator"]}];
  value=executionLogSpan["MeijerG",<|"Order"->{Length[b1],Length[a1],Length[a1]+Length[a2],Length[b1]+Length[b2]}|>,
    MeijerG[{a1,a2},{b1,b2},data["Scale"]]];
  If[!completeQ[value],Return[None]];
  expanded=executionLogSpan["MeijerGExpansion",<||>,FunctionExpand[value]];
  If[FailureQ[expanded],Return[expanded]];
  If[MemberQ[{$Failed,$Aborted},expanded],Return[Failure["MeijerGExpansionFailed",<||>]]];
  (* A genuine G-function is already exact. An incomplete expansion,
     including an undefined Piecewise endpoint, cannot replace it by zero.
     The original positive MB scale fixes its branch before slope rescaling. *)
  If[completeQ[expanded],value=expanded];
  If[!FreeQ[value,MeijerG] &&
      !TrueQ[Simplify[originalScale>0,Assumptions->conditions]],Return[None]];
  data["Factor"] value
];

mellinBarnesBlocks[data_Association] := Module[{vars=data["Variables"],args,graph,components},
  args=Join[data["Numerator"],data["Denominator"]];
  graph=Graph[vars,Flatten[Table[If[i<j && AnyTrue[args,!FreeQ[#,vars[[i]]]&&!FreeQ[#,vars[[j]]]&],
    UndirectedEdge[vars[[i]],vars[[j]]],{}],{i,Length[vars]},{j,Length[vars]}]]];
  components=ConnectedComponents[graph];
  Map[Function[block,<|"Variables"->block,
    "Scales"->data["Scales"][[Flatten[Position[vars,#]&/@block]]],
    "Numerator"->Select[data["Numerator"],!FreeQ[#,Alternatives@@block]&],
    "Denominator"->Select[data["Denominator"],!FreeQ[#,Alternatives@@block]&]|>],components]
];

mellinBarnesRepresentationValue[data_Association,conditions_] := Module[
  {blocks,constant,values,validity,vars=data["Variables"]},
  constant=data["Prefactor"] Times@@Gamma[Select[data["Numerator"],FreeQ[#,Alternatives@@vars]&]]/
    Times@@Gamma[Select[data["Denominator"],FreeQ[#,Alternatives@@vars]&]];
  If[vars==={},Return[ConditionalExpression[constant,data["Conditions"]]]];
  blocks=mellinBarnesBlocks[data];
  values=Table[Switch[Length[block["Variables"]],
      1,With[{unit=mellinBarnesUnitSlopes[block["Numerator"],block["Denominator"],
          First[block["Variables"]],First[block["Scales"]]]},If[unit===None,None,
          mellinBarnesMeijer[unit,First[block["Scales"]],conditions&&data["Conditions"]]]],
      _,mellinBarnesSeriesValue[block,conditions]],
    {block,blocks}];
  If[AnyTrue[values,FailureQ],Return[SelectFirst[values,FailureQ]]];
  If[MemberQ[values,None],Return[None]];
  validity=And@@Cases[values,ConditionalExpression[_,c_]:>c];
  values=values/.ConditionalExpression[v_,_]:>v;
  ConditionalExpression[constant Times@@values,data["Conditions"]&&validity]
];

(* One light-cone sector: its MB value where the sector conditions hold. *)
ClearAll[mellinBarnesSectorIntegrate];
mellinBarnesSectorIntegrate[] := Module[{value,condition=True},
  value=mellinBarnesRepresentationValue[request["Representation"],request["Conditions"]];
  If[value===None || FailureQ[value],Return[value]];
  If[Head[value]===ConditionalExpression,{value,condition}=List@@value];
  ConditionalExpression[Piecewise[{{value,And@@request["SectorConditions"]}},0],condition]
];

(* The package evaluates canonical residue sums. The adapter only maps its
   named special functions and retains the absolute convergence domain. *)
ClearAll[mellinBarnesClosedForm,mellinBarnesRatioFactors,mellinBarnesSeriesConvergence,mellinBarnesSeriesValue];

mellinBarnesClosedForm[summands_List,indices_List] := Module[{value},
  value=executionLogSpan["FeynGKZClosedForm",<|"SumDimension"->Length[indices]|>,
    Total[FeynGKZ`GetClosedForm[{summands/.Thread[indices->
      Table[Subscript[FeynGKZ`n,i],{i,Length[indices]}]],Length[indices]}]]];
  If[FailureQ[value],Return[value]];
  value=value/.{
    Global`F1[a_,b_,c_,d_,x_,y_]:>AppellF1[a,b,c,d,x,y],
    Global`F2[a_,b_,c_,d_,e_,x_,y_]:>EFTrix`KampeDeFeriet[{{a},{b},{c}},{{},{d},{e}},x,y],
    Global`F3[a_,b_,c_,d_,e_,x_,y_]:>EFTrix`KampeDeFeriet[{{},{a,c},{b,d}},{{e},{},{}},x,y],
    Global`F4[a_,b_,c_,d_,x_,y_]:>EFTrix`KampeDeFeriet[{{a,b},{},{}},{{},{c},{d}},x,y],
    Global`KdF[{upper_List,lower_List},{x_,y_}]:>EFTrix`KampeDeFeriet[upper,lower,x,y]};
  If[!FreeQ[value,MBConicHulls`n|FeynGKZ`n|Olsson`serrecog2var|Olsson`Olsson],Return[None]];
  If[!FreeQ[value,head_[___]/;MemberQ[{"Global`","Olsson`","Olsson`Private`","FeynGKZ`","FeynGKZ`Private`"},Context[head]]],
    Return[None]];
  If[!completeQ[value] || value===Null,None,value]
];

(* {x, upper shifts, lower shifts} of a ratio x Prod(n+a)/Prod(n+b), with
   each linear factor classified by the indices it contains *)
mellinBarnesRatioFactors[ratio_,indices_List] := Module[{num,den,factors,x=1,upper={},lower={},lin,g},
  {num,den}=Through[{Numerator,Denominator}[Together[ratio]]];
  factors=Join[{#[[1]],#[[2]]}&/@FactorList[num],{#[[1]],-#[[2]]}&/@FactorList[den]];
  Do[g=f[[1]];
    If[FreeQ[g,Alternatives@@indices],x=x g^f[[2]];Continue[]];
    If[!PolynomialQ[g,indices] || AnyTrue[indices,Exponent[g,#]>1&],Return[None,Module]];
    lin=Coefficient[g,#]&/@indices;
    (* lambda(n + a) with a common coefficient lambda (e.g. a - n): lambda
       goes to the argument *)
    With[{lambda=DeleteDuplicates[DeleteCases[lin,0]]},
      If[Length[lambda]=!=1 || !FreeQ[lambda,Alternatives@@indices],Return[None,Module]];
      g=Expand[g/First[lambda]];x=x First[lambda]^f[[2]];lin=lin/First[lambda]];
    If[!AllTrue[lin,MemberQ[{0,1},#]&] || Total[Exponent[g,#]&/@indices]>Count[lin,1],
      Return[None,Module]];
    If[f[[2]]>0,upper=Join[upper,ConstantArray[{lin,g/.Thread[indices->0]},f[[2]]]],
      lower=Join[lower,ConstantArray[{lin,g/.Thread[indices->0]},-f[[2]]]]],
    {f,factors}];
  {x,upper,lower}
];

mellinBarnesSeriesConvergence[summand_,indices_List] := Module[
  {ratios,data,k=Length[indices],x,groups,region,take,sep,bothU,bothL,p},
  ratios=Table[FunctionExpand[Together[(summand/.indices[[i]]->indices[[i]]+1)/summand]],{i,k}];
  data=mellinBarnesRatioFactors[#,indices]&/@ratios;
  If[MemberQ[data,None],Return[None]];
  x=data[[All,1]];
  groups=Union[Cases[data[[All,{2,3}]],{lin_List,_}:>lin,{3}]];
  If[!SubsetQ[Join[IdentityMatrix[k],If[k===2,{{1,1}},{}]],groups],Return[None]];
  take[i_,part_,c_]:=Sort[Cases[data[[i,part]],{c,s_}:>s]];
  (* a factor in a combination of indices appears identically in the ratio
     of every index it contains *)
  Do[If[take[i,2,c]=!=take[j,2,c] || take[i,3,c]=!=take[j,3,c],Return[None,Module]],
    {c,groups},{i,Flatten@Position[c,1]},{j,Flatten@Position[c,1]}];
  (* separate parameters of each index; the factorial is the lower shift 1 *)
  sep=Table[With[{c=IdentityMatrix[k][[i]]},
    If[MemberQ[take[i,3,c],1],{take[i,2,c],DeleteCases[take[i,3,c],1,1,1]},
      {Append[take[i,2,c],1],take[i,3,c]}]],{i,k}];
  If[k===1 || !MemberQ[groups,{1,1}],
    region=And@@Table[Which[Length[sep[[i,1]]]<=Length[sep[[i,2]]],True,
      Length[sep[[i,1]]]===Length[sep[[i,2]]]+1,Abs[x[[i]]]<1,True,False],{i,k}],
    bothU=take[1,2,{1,1}];bothL=take[1,3,{1,1}];
    (* A+B_i against C+D_i+1 in each direction *)
    p=Table[Length[bothU]+Length[sep[[i,1]]]-Length[bothL]-Length[sep[[i,2]]]-1,{i,2}];
    region=Which[
      AnyTrue[p,#>0&],False,
      AllTrue[p,#<0&],True,
      p==={0,0} && Length[bothU]>Length[bothL],
        Abs[x[[1]]]^(1/(Length[bothU]-Length[bothL]))+Abs[x[[2]]]^(1/(Length[bothU]-Length[bothL]))<1,
      p==={0,0},Abs[x[[1]]]<1 && Abs[x[[2]]]<1,
      True,False]];
  If[region===False,Return[None]];
  region
];

(* All residue series representations; each closed form holds on its
   convergence region. The regions must cover the given domain. *)
mellinBarnesSeriesValue[block_Association,conditions_] := Module[
  {loaded,mb,plan,scales,values={},series,indices,regions,value,domain},
  loaded=mellinBarnesLoad[];If[loaded=!=True,Return[loaded]];
  scales=Table[Unique["mbScale$",{Temporary}],Length[block["Variables"]]];
  mb=executionLogSpan["MellinBarnesRepresentation",<|"VariableCount"->Length[block["Variables"]]|>,
    MBConicHulls`MBRep[1,block["Variables"],scales,{block["Numerator"],block["Denominator"]},
      MBConicHulls`CanonicalTransform->False]];
  plan=executionLogSpan["MellinBarnesResidueFamilies",<||>,
    MBConicHulls`ResolveMB[mb,MBConicHulls`RunInParallel->False,MBConicHulls`PrintSolutions->False]];
  Do[
    series=Quiet@executionLogSpan["MellinBarnesResidues",<|"SeriesIndex"->i|>,
      MBConicHulls`EvaluateSeries[plan,{},i,MBConicHulls`RunInParallel->False,
        MBConicHulls`RearrangeSeries->True,MBConicHulls`PrintSeries->False]];
    If[series[[3]]>2,Continue[]];
    indices=Table[Subscript[MBConicHulls`n,j],{j,series[[3]]}];
    If[!AllTrue[series[[4]],TrueQ[Refine[#,Element[indices,Integers]&&And@@Thread[indices>=0]]]&],Continue[]];
    value=mellinBarnesClosedForm[series[[2]],indices];
    If[FailureQ[value],Return[value,Module]];
    If[value===None,Continue[]];
    regions=mellinBarnesSeriesConvergence[#,indices]&/@series[[2]];
    If[MemberQ[regions,None],Continue[]];
    AppendTo[values,{value,And@@regions}/.Thread[scales->block["Scales"]]],
    {i,Length[plan[[1]]]}];
  If[values==={},Return[None]];
  domain=Or@@values[[All,2]];
  If[!TrueQ[Simplify[domain,conditions]] && Reduce[conditions && !domain,Reals]=!=False,Return[None]];
  Piecewise[values,0]
];
