(* Whole-basis differential evaluation. Admission and domain construction use
   the original supported integrals, not a solved interior value. The current
   complete chart keeps the cuts and Gram fixed and varies affine uncut
   factors along a zero-free segment to a constantizing anchor. On a compact
   angular sphere, same-sign strictly bounded factors at both ends remain so
   on their affine segment. Together with PositiveCuts' common large-D cone
   domain this permits parameter differentiation and the boundary limit of
   the full finite-order cut distributions. It creates no contact terms at
   the cone boundary. Outside this chart the existing remainder stays real;
   merely solving an interior ODE is never a completed family integral. *)
ClearAll[ibpDifferentialCutData,ibpPrepareAutomaticDifferentialSystem,
  ibpDifferentialKnownScalar,ibpDifferentialKnownClosure,ibpSolveAutomaticDifferentialSystem];

ibpDifferentialCutData[problem_IBPReductionProblemIR,masters_List,anchor_Rule,
    requirements_Association,coordinates_,includeBoundary : (True | False) : True] := Module[
  {data=problem[[2]],variable=First[anchor],cut,active,powers,interior={},boundaries={},
   domains={},chart,point,domain,representation,condition,a,b,g,h,checks},
  cut=Flatten@Position[data["Cut"],1];
  powers=ibpIntegralEffectivePowers[#,data]&/@masters;
  If[!FreeQ[{data["Propagators"][[cut]],data["CutEnergyMomenta"],
      data["ScalarProducts"],data["Dimension"],powers},variable],Return[None]];
  active=Select[Range[Length[data["Propagators"]]],Function[index,AnyTrue[powers,#[[index]]=!=0&]]];
  (* All varying factors are affine in the same actual parameter. *)
  If[!AllTrue[data["Propagators"][[active]],
      PolynomialQ[#,variable] && Exponent[#,variable]<=1&],Return[None]];
  Do[
    chart=coordinates[master,{}];
    If[chart===None || FailureQ[chart],Return[chart,Module]];
    point=coordinates[master,{anchor}];
    If[point===None || FailureQ[point],Return[point,Module]];
    chart=Append[chart,"Conditions"->(chart["Conditions"]&&And@@requirements["KinematicConditions"])];
    representation=ibpPositiveCutIntegralDomain[chart];
    If[FailureQ[representation],Return[representation,Module]];
    If[!AssociationQ[representation] || !KeyExistsQ[representation,"ConvergenceDomain"],Return[None,Module]];
    domain=representation["ConvergenceDomain"];
    If[TrueQ[FullSimplify[Not[domain],Assumptions->chart["Conditions"]]],Return[None,Module]];
    a=chart["AngularConstants"];b=point["AngularConstants"];
    g=Diagonal[chart["AngularGram"]];h=Diagonal[point["AngularGram"]];
    If[Length[a]=!=Length[b],Return[None,Module]];
    checks=Element[Join[a,b],Reals] && And@@Thread[a^2-g>0] &&
      And@@Thread[b^2-h>0] && And@@Thread[a b>0];
    If[!TrueQ[FullSimplify[checks,Assumptions->chart["Conditions"]&&domain]],Return[None,Module]];
    condition=And@@Select[Join[requirements["KinematicConditions"],
      If[Head[domain]===And,List@@domain,{domain}]],FreeQ[#,variable]&];
    point=Append[point,"Conditions"->(point["Conditions"]&&condition)];
    If[includeBoundary,AppendTo[boundaries,point]];
    AppendTo[interior,KeyTake[chart,{"Conditions","Support"}]];AppendTo[domains,domain],
    {master,masters}];
  domain=And@@domains;
  If[TrueQ[FullSimplify[Not[domain&&And@@Join[requirements["KinematicConditions"],
      Lookup[interior,"Conditions"]]],Assumptions->True]],Return[None]];
  <|"Interior"->interior,"BoundaryData"->boundaries,"ConvergenceDomain"->domain|>
];

ibpPrepareAutomaticDifferentialSystem[problem_IBPReductionProblemIR,
    reduction_IBPReductionResultIR,requirements_Association,execution_Association,coordinates_] := Module[
  {masters=ibpRequiredMasters[problem,reduction],anchors,data,anchor,derivatives=<||>,terms,targets,targetData,domain,variable,derivativeData},
  If[masters==={} || !ContainsAll[Keys[execution],{"IBPBackend","AnalyticBackend"}] ||
      !KeyExistsQ[problem[[2]],"CutEnergyMomenta"],Return[None]];
  anchors=ibpConstantBoundaryRules[problem,masters];
  (* Inspect candidate mathematical charts only; no backend is tried here. *)
  Do[
    data=ibpDifferentialCutData[problem,masters,anchor,requirements,coordinates];
    If[FailureQ[data],Return[data,Module]];
    If[AssociationQ[data],
      variable=First[anchor];
      If[!KeyExistsQ[derivatives,variable],
        derivativeData=ibpDifferentialData[problem,{variable}];
        If[FailureQ[derivativeData],Return[derivativeData,Module]];
        terms=ibpDifferentialTargets[problem,masters,{variable},derivativeData];
        If[FailureQ[terms],Return[terms,Module]];
        AssociateTo[derivatives,variable-><|"DerivativeData"->derivativeData,"DerivativeTerms"->terms|>]];
      terms=derivatives[variable]["DerivativeTerms"];
      targets=Complement[DeleteDuplicates[IBPIntegralIR[problem[[2,"Family"]],#[[2]]]&/@Flatten[terms,2]],masters];
      domain=data["ConvergenceDomain"];
      If[targets=!={},
        targetData=ibpDifferentialCutData[problem,targets,anchor,requirements,coordinates,False];
        If[FailureQ[targetData],Return[targetData,Module]];
        If[targetData===None,Continue[]];domain=domain&&targetData["ConvergenceDomain"]];
      If[TrueQ[FullSimplify[Not[domain&&And@@Join[requirements["KinematicConditions"],
          Lookup[data["Interior"],"Conditions"]]],Assumptions->True]],Continue[]];
      Return[Join[data,<|"Anchor"->anchor,"Masters"->masters,"ConvergenceDomain"->domain,
        "DerivativeData"->derivatives[variable]["DerivativeData"],
        "DerivativeTerms"->terms,"DerivativeTargets"->targets|>],Module]],
    {anchor,anchors}];
  None
];

(* Only the explicitly declared support is removed on its interior. A known
   completed value supplies the corresponding function in the system; it is
   not integrated again or used as an unqualified pointwise boundary. *)
ibpDifferentialKnownScalar[value_FamilyIntegralEvaluationIR,support_,normalization_] :=
  With[{factors=If[Head[support]===IRProduct,support[[1]],{support}]},
    With[{scalar=wolframScalarExpression[value[[2,"Expression"]] /.
        Thread[factors->ConstantArray[IRScalar[1],Length[factors]]]]},
      If[scalar===None,None,scalar/normalization]]];

(* Known basis functions can turn some original DE rows into algebraic
   equations for all remaining members. Let native Solve eliminate them only
   when it returns a unique explicit vector and the entire original system
   verifies. No known function or boundary integral is recalculated. *)
ibpDifferentialKnownClosure[equations_List,functions_List,variable_Symbol,
    known_Association,conditions_] := Module[
  {remaining,substitutions,current,algebraic,solutions,values,combined,identity},
  If[known===<||>,Return[known]];
  remaining=Complement[Range[Length[functions]],Keys[known]];
  substitutions=ibpExactDEFunctionRules[functions[[Keys[known]]],{variable},Values[known]];
  current=Simplify[equations/.substitutions,Assumptions->conditions];
  If[MemberQ[current,False],Return[Failure["DifferentialKnownMasterEquationMismatch",<||>]]];
  algebraic=Select[DeleteCases[current,True],FreeQ[#,_Derivative]&];
  If[algebraic==={},Return[known]];
  solutions=Quiet@Solve[algebraic,(#[variable]&/@functions[[remaining]])];
  If[!MatchQ[solutions,{{__Rule}}],Return[known]];
  values=(#[variable]&/@functions[[remaining]])/.First[solutions];
  If[!FreeQ[values,Alternatives@@functions] ||
      !AllTrue[values,completedFamilyIntegralExpressionQ],Return[known]];
  combined=Join[known,AssociationThread[remaining,values]];
  identity=ibpExactDEIdentity[equations/.
    ibpExactDEFunctionRules[functions,{variable},Lookup[combined,Range[Length[functions]]]],conditions];
  If[FailureQ[identity],Return[identity]];
  If[TrueQ[identity],combined,known]
];

ibpSolveAutomaticDifferentialSystem[problem_IBPReductionProblemIR,
    reduction_IBPReductionResultIR,known_List,requirements_Association,
    execution_Association,prepared_Association,coordinates_] := Module[
  {anchor=prepared["Anchor"],variable,data=prepared,system,basis,functions,conditions,
   equations,boundaries={},values,inputs,knownRules={},knownValues=<||>,normalization,
   position,scalar,unknown,solution,result,domain,direction,targets},
  variable=First[anchor];
  system=ibpFamilyDifferentialSystem[problem,reduction,prepared["Masters"],{variable},execution["IBPBackend"],
    KeyTake[prepared,{"DerivativeData","DerivativeTerms"}]];
  If[FailureQ[system],Return[system]];
  basis=system["Masters"];
  If[basis=!=prepared["Masters"],
    data=ibpDifferentialCutData[problem,basis,anchor,requirements,coordinates];
    If[data===None || FailureQ[data],Return[data]]];
  (* The shifted targets are the actual distributional derivatives. Their
     original joint domains must overlap before a local solution can be
     identified with the full supported family. No numerical anchor is used. *)
  targets=system["DerivativeTargets"];
  targets=Complement[targets,Join[basis,prepared["Masters"],prepared["DerivativeTargets"]]];
  If[targets=!={},
    result=ibpDifferentialCutData[problem,targets,anchor,requirements,coordinates,False];
    If[result===None || FailureQ[result],Return[result]];
    domain=prepared["ConvergenceDomain"]&&data["ConvergenceDomain"]&&result["ConvergenceDomain"],
    domain=prepared["ConvergenceDomain"]&&data["ConvergenceDomain"]];
  conditions=domain&&And@@Join[requirements["KinematicConditions"],
    Lookup[data["Interior"],"Conditions"]];
  If[TrueQ[FullSimplify[Not[conditions],Assumptions->True]],Return[None]];
  functions=Table[Unique["EFTrix`Private`masterFunction$",{Temporary}],Length[basis]];
  normalization=If[requirements["Normalization"]==="MinkowskiDMeasure",1,
    (I Pi^(problem[[2,"Dimension"]]/2))^-Length[problem[[2,"LoopMomenta"]]]];
  Do[
    position=FirstPosition[basis,value[[2,"Integral"]],None];
    If[position===None,Return[Failure["DifferentialKnownMasterOutsideBasis",<||>],Module]];
    position=First[position];
    scalar=ibpDifferentialKnownScalar[value,data["Interior"][[position,"Support"]],normalization];
    If[scalar===None,Return[None,Module]];
    AssociateTo[knownValues,position->scalar];
    knownRules=Join[knownRules,ibpExactDEFunctionRules[{functions[[position]]},{variable},{scalar}]],
    {value,known}];
  equations=Thread[(Derivative[1][#][variable]&/@functions)==
    system["Matrices"][variable].(#[variable]&/@functions)];
  knownValues=ibpDifferentialKnownClosure[equations,functions,variable,knownValues,conditions];
  If[FailureQ[knownValues],Return[knownValues]];
  knownRules=ibpExactDEFunctionRules[functions[[Keys[knownValues]]],{variable},Values[knownValues]];
  unknown=Complement[Range[Length[basis]],Keys[knownValues]];
  If[unknown==={},Return[<|"Masters"->basis,"Values"->Lookup[knownValues,Range[Length[basis]]],
    "Support"->Lookup[data["Interior"],"Support"],"ConvergenceDomain"->domain|>]];
  direction=Which[TrueQ[Simplify[variable>Last[anchor],Assumptions->conditions]],"FromAbove",
    TrueQ[Simplify[variable<Last[anchor],Assumptions->conditions]],"FromBelow",True,"TwoSided"];
  inputs={};
  Do[
    result=ibpPositiveCutRieszData[data["BoundaryData"][[i]]];
    If[result===None,result=ibpPositiveCutAngularInput[data["BoundaryData"][[i]]]];
    If[FailureQ[result],Return[result,Module]];
    AppendTo[inputs,KeyDrop[result,"Support"]];
    AppendTo[boundaries,Inactive[Limit][functions[[i]][variable],anchor,Direction->direction]],
    {i,unknown}];
  result=.;
  (* Equations of known members may still constrain unknown members. Keep
     those algebraic constraints in the coupled system, rather than dropping
     their rows or demanding an identity before the unknowns are solved. *)
  equations=Simplify[equations/.knownRules,Assumptions->conditions];
  If[MemberQ[equations,False],Return[Failure["DifferentialKnownMasterEquationMismatch",<||>]]];
  equations=DeleteCases[equations,True];
  solution=wolframAnalyticRun[<|"Operation"->"BoundaryDifferentialEquations",
    "EFTrixSource"->FileNameJoin[{$EFTrixKernelDirectory,"EFTrix.wl"}],
    "Equations"->equations,"Functions"->functions[[unknown]],
    "Variables"->{variable},"BoundaryInputs"->inputs,"BoundaryLimits"->boundaries,"Conditions"->conditions|>,execution["AnalyticBackend"]];
  If[solution===None || FailureQ[solution],Return[solution]];
  If[!ListQ[solution] || Length[solution]=!=Length[unknown],
    Return[Failure["DifferentialBasisCoverageMismatch",<||>]]];
  values=ConstantArray[None,Length[basis]];values[[unknown]]=solution;
  KeyValueMap[(values[[#1]]=#2)&,knownValues];
  <|"Masters"->basis,"Values"->values,"Support"->Lookup[data["Interior"],"Support"],
    "ConvergenceDomain"->domain|>
];
