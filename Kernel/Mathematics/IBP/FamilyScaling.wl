(* Positive dilations of a scalar family. The mass dimensions of its
   parameters and momenta follow from the homogeneity of its propagators and
   scalar products; a dilation by one dimensionful parameter of fixed sign
   leaves the remaining parameters as dimensionless ratios, and the family at
   unit scale is rebuilt from its definition. *)
ClearAll[ibpFamilyVariables,ibpFamilyWeights,ibpFamilyScaling,ibpFamilyBoundaryProblem];

ibpFamilyWeights[problem_?(RecordQ["IBPProblem"]),parameters_List] := Module[
  {data=problem[[2]],momenta,declared,unknown,weights,degrees,all,eqs={},euler,coefficientEquations,
   solution,values,rule,i},
  momenta=Join[data["LoopMomenta"],data["ExternalMomenta"]];
  declared=Association[Normal[Lookup[data,"KinematicInvariantDimensions",<||>]]];
  declared=Join[AssociationThread[data["LoopMomenta"],ConstantArray[1,Length[data["LoopMomenta"]]]],declared];
  unknown=Complement[Join[parameters,data["ExternalMomenta"]],Keys[declared]];
  weights=Table[executionSymbol["invariantDimension"],Length[unknown]];
  degrees=Table[executionSymbol["propagatorDimension"],Length[data["Propagators"]]];
  all=Join[KeyTake[declared,Join[momenta,parameters]],AssociationThread[unknown,weights]];
  WithCleanup[
  euler[value_] := Total[KeyValueMap[#2 #1 D[value,#1]&,all]];
  coefficientEquations[value_] := Module[{numerator=Numerator[Together[value]],variables},
    variables=If[PolynomialQ[numerator,Join[momenta,parameters]],Join[momenta,parameters],momenta];
    If[PolynomialQ[numerator,variables],Thread[Last/@CoefficientRules[numerator,variables]==0],{value==0}]];
  Do[eqs=Join[eqs,coefficientEquations[(euler[First[rule]]/.data["ScalarProducts"])-euler[Last[rule]]]],
    {rule,data["ScalarProducts"]}];
  Do[eqs=Join[eqs,coefficientEquations[euler[data["Propagators"][[i]]]-degrees[[i]] data["Propagators"][[i]]]],
    {i,Length[degrees]}];
  solution=Quiet@Solve[eqs,Join[weights,degrees]];
  If[!MatchQ[solution,{{___Rule}}],Return[<||>]];
  values=weights/.First[solution];
  Join[declared,Association@Cases[Thread[unknown->values],Rule[left_,right_] /;
    IntegerQ[right] || Head[right]===Rational:>(left->right)]],
  Clear[euler,coefficientEquations]]
];

ibpFamilyVariables[problem_?(RecordQ["IBPProblem"])] := Module[
  {data=problem[[2]],momenta,observables,parameters,dimensions},
  momenta=Join[data["LoopMomenta"],data["ExternalMomenta"]];
  observables=DeleteDuplicates@Join[Last/@data["ScalarProducts"],Flatten[
    Last/@CoefficientRules[Expand[#],momenta]&/@data["Propagators"]]];
  parameters=Select[data["Parameters"],!FreeQ[observables,#] &&
    FreeQ[{data["Dimension"],Values[data["SymbolicIBP"]]},#]&];
  dimensions=ibpFamilyWeights[problem,parameters];
  <|"Parameters"->parameters,
    "MassDimensions"->KeyTake[dimensions,parameters],
    "MomentumDimensions"->KeyTake[dimensions,momenta]|>
];

(* A positive dilation is an exact change of variables of the full loop
   measure, causal boundary values and positive-energy distributions. It
   separates a dimensionful scale from dimensionless ratios without splitting
   signed powers. The boundary remains the original integral at unit scale. *)
ibpFamilyScaling[problem_?(RecordQ["IBPProblem"]),masters_List,conditions_] := Module[
  {data=problem[[2]],kinematics,parameters,dimensions,candidates,scale,sign,w,momenta,
   scalarRules,weights,degrees={},degree,polynomial,ratios,ratioSymbols,restore,boundaryRules,powers,p},
  kinematics=ibpFamilyVariables[problem];parameters=kinematics["Parameters"];
  dimensions=kinematics["MassDimensions"];
  If[!ContainsAll[Keys[dimensions],parameters],Return[None]];
  candidates=Select[parameters,dimensions[#]=!=0 &&
    (TrueQ[Simplify[#>0,Assumptions->conditions]] || TrueQ[Simplify[#<0,Assumptions->conditions]])&];
  If[candidates==={},Return[None]];
  scale=First[candidates];w=dimensions[scale];
  sign=If[TrueQ[Simplify[scale>0,Assumptions->conditions]],1,-1];
  momenta=Join[data["LoopMomenta"],data["ExternalMomenta"]];
  If[!ContainsAll[Keys[kinematics["MomentumDimensions"]],momenta],Return[None]];
  weights=Join[kinematics["MomentumDimensions"],dimensions];
  scalarRules=data["ScalarProducts"];
  Do[polynomial=Expand[p];degree=Together[Total[KeyValueMap[#2 #1 D[polynomial,#1]&,weights]]/polynomial];
    If[!FreeQ[degree,Alternatives@@Join[momenta,parameters]] || !(IntegerQ[degree] || Head[degree]===Rational),Return[None,Module]];
    AppendTo[degrees,degree],{p,data["Propagators"]}];
  (* Gram entries scale as scalar products. An inconsistent dimensional
     declaration is not repaired by choosing a numerical reference point. *)
  If[!AllTrue[scalarRules,Function[rule,
      Together[(Total[KeyValueMap[#2 #1 D[First[rule],#1]&,weights]]/.scalarRules)-
        Total[KeyValueMap[#2 #1 D[Last[rule],#1]&,dimensions]]]===0]],Return[None]];
  If[KeyExistsQ[data,"CutEnergyMomenta"] &&
      !AllTrue[DeleteCases[data["CutEnergyMomenta"],0],Function[value,
        With[{weight=Together[Total[KeyValueMap[#2 #1 D[value,#1]&,weights]]/value]},
          IntegerQ[weight] || Head[weight]===Rational]]],Return[None]];
  ratios=DeleteCases[parameters,scale];
  (* Dimensionless coordinates retain their identity. Only dimensionful
     parameters need new ratio coordinates. *)
  ratios=Select[ratios,dimensions[#]=!=0&];
  ratioSymbols=Table[executionSymbol["dimensionless"],Length[ratios]];
  boundaryRules=Join[{scale->sign},Thread[ratios->ratioSymbols]];
  restore=Thread[ratioSymbols->Map[#/(sign scale)^(dimensions[#]/w)&,ratios]];
  powers=ibpIntegralEffectivePowers[#,data]&/@masters;
  <|"Scale"->scale,"ScaleSign"->sign,"ScaleDimension"->w,
    "BoundaryRules"->boundaryRules,"RestoreRules"->restore,
    "ExternalRestoreRules"->Thread[data["ExternalMomenta"]->Map[
      #/(sign scale)^(kinematics["MomentumDimensions"][#]/w)&,data["ExternalMomenta"]]],
    "Homogeneity"->(Length[data["LoopMomenta"]] data["Dimension"]-#.degrees&/@powers),
    "Variables"->kinematics|>
];

(* Rebuild boundary mathematics from the family definition, never by
   substituting a singular point into a connection matrix. *)
ibpFamilyBoundaryProblem[problem_?(RecordQ["IBPProblem"]),replacements_List] := Module[
  {data=problem[[2]],fixed=First/@replacements,changed,parameters,dimensions},
  changed=Map[#/.replacements&,KeyDrop[data,{"Parameters","KinematicInvariantDimensions","BranchConditions"}]];
  (* A scale that cancels from the rescaled family is no parameter of it. *)
  parameters=Select[DeleteDuplicates@Flatten[analyticExpressionScalarSymbols[#/.replacements]&/@data["Parameters"]],
    !FreeQ[Lookup[changed,{"Dimension","Propagators","ScalarProducts","NumericRules","MomentumConservation"},{}],#]&];
  dimensions=Association@Cases[Normal[Lookup[data,"KinematicInvariantDimensions",<||>]]/.
    replacements,Rule[left_Symbol,right_]:>(left->right)];
  <|"ProblemID"->problem[[1]],"Specification"->Join[changed,<|
    "Parameters"->parameters,"KinematicInvariantDimensions"->dimensions,
    "BranchConditions"->Select[Lookup[data,"BranchConditions",{}],FreeQ[#,Alternatives@@fixed]&]|>]|>
];
