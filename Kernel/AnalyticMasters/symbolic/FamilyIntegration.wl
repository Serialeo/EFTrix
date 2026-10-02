(* Symbolic family inputs: exact parameter and positive-cut representations. *)

ClearAll[ibpPositiveCutCoordinates,ibpPositiveCutIntegralData,ibpPositiveCutEuclideanData];

ibpPositiveCutCoordinates[problem_IBPReductionProblemIR, integral_IBPIntegralIR,
    replacements_List:{}] := ibpWithPositiveCutGeometry[problem,
  Function[coordinates,coordinates[integral,replacements]]];

ibpPositiveCutIntegralData[data_Association, packages_Association] := Module[{parameters,input,euclidean},
  parameters=ibpPositiveCutRieszParameters[data];
  If[FailureQ[parameters],Return[parameters]];
  If[AssociationQ[parameters] && KeyExistsQ[parameters,"ConvergenceDomain"] &&
      !TrueQ[FullSimplify[Not[parameters["ConvergenceDomain"]],Assumptions->data["Conditions"]]],
    Return[ibpPositiveCutRieszData[data,parameters]]];
  input=ibpPositiveCutAngularDomain[data];
  If[input===None || FailureQ[input],Return[input]];
  If[KeyExistsQ[packages,"FeynCalc"],
    euclidean=ibpPositiveCutEuclideanData[data,input];
    If[FailureQ[euclidean],Return[euclidean]];
    If[AssociationQ[euclidean],Return[euclidean]]];
  Join[ibpPositiveCutAngularInput[data],input]
];

(* Stereographic coordinates convert the FULL simple-shell sphere measure
   into an ordinary Euclidean loop measure. A vanishing affine sphere factor
   selects the pole algebraically: A_j^2=G_jj. With n_parallel=(1-k^2)/(1+k^2),
   its numerator is 2 A_j, and every other factor has numerator
   A_i+B_i+(A_i-B_i) k^2+2 b_perp_i.k, B_i=G_ij/A_j.
   No angular integral is evaluated here. FeynCalc receives the resulting
   quadratic denominators, their exact powers and their Euclidean Gram.
   The initial joint domain is inherited from the original shell integral. *)
ibpPositiveCutEuclideanData[data_Association, angular_Association] := Module[
  {constants, gram, powers, poles, pole, longitudinal, leading, indices,
   constantIndices, loop, external, scalarProducts, masses, dimension, prefactor,
   propagators, conditions,i,j},
  constants = data["AngularConstants"]; gram = data["AngularGram"];
  powers = Last /@ data["UncutFactors"];
  poles = Select[Range[Length[powers]], constants[[#]] =!= 0 &&
    Together[constants[[#]]^2 - gram[[#, #]]] === 0 &];
  If[poles === {}, Return[None]];
  pole = First[poles];
  longitudinal = Together /@ (gram[[All, pole]]/constants[[pole]]);
  leading = Together /@ (constants - longitudinal);
  constantIndices = Flatten@Position[leading, 0];
  If[! AllTrue[constantIndices, Function[i,
      AllTrue[Range[Length[powers]],
        Together[gram[[i, #]] - longitudinal[[i]] longitudinal[[#]]] === 0 &]]],
    Return[None]];
  indices = Complement[Range[Length[powers]], constantIndices];
  loop = Unique["EFTrix`Private`stereographicLoop$",{Temporary}];
  external = Table[Unique["EFTrix`Private`stereographicDirection$",{Temporary}], Length[indices]];
  scalarProducts = Flatten[Table[external[[i]] external[[j]] ->
    Together[(gram[[indices[[i]], indices[[j]]]] -
      longitudinal[[indices[[i]]]] longitudinal[[indices[[j]]]])/
        (leading[[indices[[i]]]] leading[[indices[[j]]]])],
    {i, Length[indices]}, {j, i, Length[indices]}]];
  propagators = Prepend[MapThread[loop^2 + 2 loop #2 +
    Together[(constants[[#1]] + longitudinal[[#1]])/leading[[#1]]] &,
      {indices, external}], 1 + loop^2];
  masses = Together[(constants[[#]]^2 - gram[[#, #]])/leading[[#]]^2] & /@ indices;
  dimension = data["Dimension"] - 2;
  conditions = angular["Conditions"] && And @@ (# != 0 & /@ leading[[indices]]) &&
    And @@ (# >= 0 & /@ masses) && Re[dimension - Total[powers]] > 0;
  (* Normalized quadratic factors are nonnegative on the real Euclidean
     domain. Extract their signed leading constants without splitting any
     principal power of a signed quantity. The sphere conformal Jacobian
     combines with the exact two-body radial measure to give the factor 1/2. *)
  prefactor = data["CutNormalization"] data["Jacobian"] *
    data["Invariant"]^((data["Dimension"] - 4)/2)/2 *
    Times @@ ((2 constants[[#]])^-powers[[#]] & /@ constantIndices) *
    Times @@ (leading[[#]]^-powers[[#]] & /@ indices);
  <|"Operation" -> "FeynmanIntegral", "Euclidean" -> True,
    "Propagators" -> propagators,
    "Powers" -> Prepend[powers[[indices]], dimension - Total[powers]],
    "LoopMomenta" -> {loop}, "ExternalMomenta" -> external,
    "ScalarProducts" -> scalarProducts, "Dimension" -> dimension,
    "Prescription" -> ConstantArray[1, Length[propagators]],
    "Conditions" -> conditions, "Prefactor" -> prefactor,
    "Support" -> data["Support"], "ConvergenceDomain" -> angular["ConvergenceDomain"]|>
];

(* Scalar variables and measure of the ORIGINAL family. No dimensional
   expansion or physical-process classification is used. Positive-energy
   cuts are pulled back with their delta derivative and every theta factor;
   the real Lorentz chart is stated, not silently continued across its Gram
   boundary. Its angular measure follows repeated Euclidean radial integration
   in the space orthogonal to a timelike external span. *)
ClearAll[ibpFamilyVariables,ibpFamilyWeights,ibpFamilyScaling,ibpFamilyScalarGeometry,
  ibpFamilyCutInput,ibpFamilyBoundaryProblem,ibpTimelikeReference];

ibpFamilyWeights[problem_IBPReductionProblemIR,parameters_List] := Module[
  {data=problem[[2]],momenta,declared,unknown,weights,degrees,all,eqs={},euler,coefficientEquations,
   solution,values,rule,p,i},
  momenta=Join[data["LoopMomenta"],data["ExternalMomenta"]];
  declared=Association[Normal[Lookup[data,"KinematicInvariantDimensions",<||>]]/.
    Rule[left_,IRScalar[right_]]:>(left->right)];
  declared=Join[AssociationThread[data["LoopMomenta"],ConstantArray[1,Length[data["LoopMomenta"]]]],declared];
  unknown=Complement[Join[parameters,data["ExternalMomenta"]],Keys[declared]];
  weights=Table[Unique["EFTrix`Private`invariantDimension$",{Temporary}],Length[unknown]];
  degrees=Table[Unique["EFTrix`Private`propagatorDimension$",{Temporary}],Length[data["Propagators"]]];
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

ibpFamilyVariables[problem_IBPReductionProblemIR] := Module[
  {data=problem[[2]],momenta,observables,parameters,jacobian,independent={},invariants={},rank=0,rows,
   dimensions,selected,i},
  momenta=Join[data["LoopMomenta"],data["ExternalMomenta"]];
  observables=DeleteDuplicates@Join[Last/@data["ScalarProducts"],Flatten[
    Last/@CoefficientRules[Expand[#],momenta]&/@data["Propagators"]]];
  parameters=Select[data["Parameters"],!FreeQ[observables,#] &&
    FreeQ[{data["Dimension"],Values[data["SymbolicIBP"]]},#]&];
  jacobian=Outer[D,observables,parameters];
  Do[selected=Append[independent,i];
    If[MatrixRank[jacobian[[All,selected]]]>rank,independent=selected;rank++],{i,Length[parameters]}];
  rows={};rank=0;
  Do[If[MatrixRank[Append[rows,jacobian[[i]]]]>rank,AppendTo[invariants,i];AppendTo[rows,jacobian[[i]]];rank++],
    {i,Length[observables]}];
  dimensions=ibpFamilyWeights[problem,parameters];
  <|"Parameters"->parameters,"IndependentParameters"->parameters[[independent]],
    "IndependentInvariants"->observables[[invariants]],"CoefficientCoordinates"->observables,
    "MassDimensions"->KeyTake[dimensions,parameters],
    "MomentumDimensions"->KeyTake[dimensions,momenta]|>
];

(* A positive dilation is an exact change of variables of the full loop
   measure, causal boundary values and positive-energy distributions. It
   separates a dimensionful scale from dimensionless ratios without splitting
   signed powers. The boundary remains the original integral at unit scale. *)
ibpFamilyScaling[problem_IBPReductionProblemIR,masters_List,conditions_] := Module[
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
  ratioSymbols=Table[Unique["EFTrix`Private`dimensionless$",{Temporary}],Length[ratios]];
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
ibpFamilyBoundaryProblem[problem_IBPReductionProblemIR,replacements_List] := Module[
  {data=problem[[2]],fixed=First/@replacements,changed,parameters,dimensions},
  changed=Map[#/.replacements&,KeyDrop[data,{"Parameters","KinematicInvariantDimensions","BranchConditions"}]];
  parameters=DeleteDuplicates@Flatten[analyticExpressionScalarSymbols[#/.replacements]&/@data["Parameters"]];
  dimensions=Association@Cases[Normal[Lookup[data,"KinematicInvariantDimensions",<||>]]/.
    replacements,Rule[left_Symbol,right_]:>(left->right)];
  IBPReductionProblemIR[problem[[1]],Join[changed,<|
    "Parameters"->parameters,"KinematicInvariantDimensions"->dimensions,
    "BranchConditions"->Select[Lookup[data,"BranchConditions",{}],FreeQ[#,Alternatives@@fixed]&]|>]]
];

(* A Lorentzian external span need not contain a timelike member of the
   declared basis. In particular, two nonorthogonal null directions supply
   a timelike sum or difference. Keep the resulting orientation explicit in
   the positive-energy support; choosing this chart does not fix a time cone. *)
ibpTimelikeReference[external_List,scalar_,conditions_] := Module[{reference,pairs},
  reference=SelectFirst[external,TrueQ[Simplify[scalar[#,#]>0,Assumptions->conditions]]&,None];
  If[reference=!=None,Return[reference,Module]];
  pairs=Subsets[external,{2}];
  SelectFirst[Join[Total/@pairs,Subtract@@@pairs],
    TrueQ[Simplify[scalar[#,#]>0,Assumptions->conditions]]&,None]
];

(* For L transverse vectors in n=D-E Euclidean dimensions, changing to their
   Gram T gives pi^(Ln/2-L(L-1)/4)/Product Gamma[(n-i+1)/2]
   times det(T)^((n-L-1)/2) dT. Parallel coordinates u=l.p contribute
   Abs[det G]^(-L/2). Cut propagators are selected first as independent scalar
   coordinates, so ALL their delta derivatives act on the full density. *)
ibpFamilyScalarGeometry[problem_IBPReductionProblemIR,conditions_,active_List] := Module[
  {data=problem[[2]],loops,external,cut,cutRows,directions,reference,referenceIsSum=True,s,scalar,basis,gram,
   trial,norms,variables,pairs,u,loopGram,transverse,rawRules,polynomials,constant,
   matrix,rank=0,order,rows,offset,z,inverse,gramInverse,gramDeterminant,jacobian,t,minor,measure,energy,real,domain,
   physical,causal,cutMomentum,cutLoop,cutScale,massSquared,support,p,l,a,b,i,j,q},
  loops=data["LoopMomenta"];external=data["ExternalMomenta"];cut=Flatten@Position[data["Cut"],1];
  If[cut==={} || !KeyExistsQ[data,"CutEnergyMomenta"],Return[None]];
  WithCleanup[
  scalar[a_,b_] := Together[Expand[a b]/.data["ScalarProducts"]];
  polynomials=Expand[Expand[data["Propagators"][[active]]]/.data["ScalarProducts"]];
  (* Only directions present in this integral constrain the transverse
     angular measure. Auxiliary denominators with zero power supply no axis. *)
  directions=DeleteCases[DeleteDuplicates@Join[
    Flatten[Table[Expand[Coefficient[p,l]/.Thread[loops->0]],{p,polynomials},{l,loops}],1],
    Expand[data["CutEnergyMomenta"][[cut]]/.Thread[loops->0]]],0];
  reference=Expand[Total[data["CutEnergyMomenta"][[cut]]]];
  If[reference===0 || !FreeQ[reference,Alternatives@@loops],
    referenceIsSum=False;
    reference=ibpTimelikeReference[directions,scalar,conditions];
    If[reference===None,reference=ibpTimelikeReference[external,scalar,conditions]]];
  If[reference===None,Return[None]];
  s=scalar[reference,reference];
  If[s===0 || !FreeQ[s,Alternatives@@Join[loops,external]],Return[None]];
  basis={reference};gram={{s}};
  Do[trial=Append[basis,p];
    t=Table[scalar[a,b],{a,trial},{b,trial}];
    If[Together[Det[t]]=!=0,basis=trial;gram=t],{p,directions}];
  norms=Table[(-1)^(i-1) Det[gram[[1;;i,1;;i]]]>0,{i,Length[basis]}];
  If[!FreeQ[gram,Alternatives@@Join[loops,external]],Return[None]];
  pairs=Flatten[Table[{i,j},{i,Length[loops]},{j,i,Length[loops]}],1];
  variables=Table[Unique["EFTrix`Private`loopScalar$",{Temporary}],Length[pairs]+Length[loops] Length[basis]];
  loopGram=ConstantArray[0,{Length[loops],Length[loops]}];
  Do[loopGram[[Sequence@@pairs[[i]]]]=variables[[i]];loopGram[[Sequence@@Reverse[pairs[[i]]]]]=variables[[i]],{i,Length[pairs]}];
  u=Partition[Drop[variables,Length[pairs]],Length[basis]];
  gramInverse=Inverse[gram];gramDeterminant=Det[gram];
  rawRules=Join[Table[Times@@loops[[pairs[[i]]]]->variables[[i]],{i,Length[pairs]}],
    Flatten[Table[loops[[i]] p->Together[u[[i]].gramInverse.(scalar[#,p]&/@basis)],{i,Length[loops]},{p,external}],1]];
  polynomials=Expand[polynomials/.rawRules/.data["ScalarProducts"]];
  matrix=Outer[Coefficient,polynomials,variables];constant=Expand[polynomials-matrix.variables];
  If[!FreeQ[{matrix,constant},Alternatives@@Join[loops,external,variables]],Return[None]];
  cutRows=Flatten[FirstPosition[active,#]&/@cut];
  order=Join[cutRows,Complement[Range[Length[polynomials]],cutRows]];
  rows={};offset={};
  Do[If[MatrixRank[Append[rows,matrix[[i]]]]>rank,
      AppendTo[rows,matrix[[i]]];AppendTo[offset,constant[[i]]];rank++,
      If[MemberQ[cutRows,i],Return[None,Module]]],{i,order}];
  Do[If[rank===Length[variables],Break[]];
    If[MatrixRank[Append[rows,UnitVector[Length[variables],i]]]>rank,
      AppendTo[rows,UnitVector[Length[variables],i]];AppendTo[offset,0];rank++],{i,Length[variables]}];
  z=Table[Unique["EFTrix`Private`familyCoordinate$",{Temporary}],Length[variables]];
  inverse=Thread[variables->LinearSolve[rows,z-offset]];jacobian=1/Abs[Det[rows]];
  transverse=Map[Together,(u.gramInverse.Transpose[u]-loopGram)/.inverse,{2}];
  minor=Table[Together[Det[transverse[[1;;i,1;;i]]]],{i,Length[loops]}];
  measure=jacobian Abs[gramDeterminant]^(-Length[loops]/2) *
    Pi^(Length[loops] (data["Dimension"]-Length[basis])/2-Length[loops](Length[loops]-1)/4) /
    Product[Gamma[(data["Dimension"]-Length[basis]-i+1)/2],{i,Length[loops]}] *
    Last[minor]^((data["Dimension"]-Length[basis]-Length[loops]-1)/2);
  energy=Table[Together[(Expand[q reference]/.rawRules/.data["ScalarProducts"])/Sqrt[s]/.inverse],
    {q,DeleteCases[data["CutEnergyMomenta"][[cut]],0]}];
  real=Element[DeleteDuplicates@Flatten[{gram,matrix,constant,
    Table[Coefficient[b,p],{b,basis},{p,external}]}],Reals];
  domain=conditions&&And@@norms&&real&&Re[data["Dimension"]]>Length[basis]+Length[loops]-1;
  If[!analyticDomainConsistentQ[domain],Return[None]];
  (* A sum of future causal cut momenta is itself future causal. The real
     timelike Gram chart computes its interior density; its continuation
     retains the cone support, including threshold distributions. Auxiliary
     linear cuts have zero energy momentum and do not enter this theorem. *)
  physical=Select[cut,data["CutEnergyMomenta"][[#]]=!=0&];
  causal=referenceIsSum && AllTrue[physical,Function[index,
    cutMomentum=Expand[data["CutEnergyMomenta"][[index]]];
    cutLoop=SelectFirst[loops,Coefficient[cutMomentum,#]=!=0&,None];
    If[cutLoop===None,Return[False,Function]];
    cutScale=Together[Coefficient[data["Propagators"][[index]],cutLoop,2]/
      Coefficient[cutMomentum,cutLoop]^2];
    If[cutScale===0,Return[False,Function]];
    massSquared=Together[Expand[cutMomentum^2-data["Propagators"][[index]]/cutScale]/.
      data["ScalarProducts"]];
    FreeQ[massSquared,Alternatives@@Join[loops,external]] &&
      TrueQ[Simplify[massSquared>=0,Assumptions->conditions]]]];
  support=If[causal,IRTheta[IRScalar[s]],IRScalar[1]];
  <|"Coordinates"->z,"CutPositions"->Range[Length[cut]],"CutIndices"->cut,
    "Propagators"->AssociationThread[active,Together[polynomials/.inverse]],"EnergyProjections"->energy,
    "Measure"->measure,"GramSupport"->(Times@@(HeavisideTheta/@minor)),
    "Conditions"->domain,"ReferenceMomentum"->reference,"FutureReference"->referenceIsSum,
    "Support"->support,"Dimension"->data["Dimension"]|>,
  Clear[scalar]]
];

ibpFamilyCutInput[problem_IBPReductionProblemIR,integral_IBPIntegralIR,
    conditions_,geometry_:Automatic] := Module[
  {data=problem[[2]],g,cut,powers,active,epsilon,polynomials,kernel,inputs,auxiliary,i,sign},
  powers=ibpIntegralEffectivePowers[integral,data];
  g=If[geometry===Automatic,ibpFamilyScalarGeometry[problem,conditions,
    Union[Flatten@Position[data["Cut"],1],Flatten@Position[powers,p_/;p=!=0,{1},Heads->False]]],geometry];
  If[g===None || FailureQ[g],Return[g]];
  cut=g["CutIndices"];
  If[!AllTrue[powers[[cut]],IntegerQ[#]&&#>0&],Return[None]];
  active=Select[Complement[Range[Length[powers]],cut],powers[[#]]=!=0&];
  epsilon=Unique["EFTrix`Private`causalBoundary$",{Temporary}];
  auxiliary=AnyTrue[data["Prescription"][[active]],#=!=0&];
  polynomials=g["Propagators"];
  kernel=g["Measure"] g["GramSupport"] Times@@Table[
    (polynomials[i]+If[data["Prescription"][[i]]===0,0,I data["Prescription"][[i]] epsilon])^-powers[[i]],{i,active}];
  inputs=Table[<|"Operation"->"CutIntegral",
    "Expression"->kernel Times@@(HeavisideTheta[sign #]&/@g["EnergyProjections"]),
    "Coordinates"->Drop[g["Coordinates"],Length[cut]],
    "Domains"->ConstantArray[{-Infinity,Infinity},Length[g["Coordinates"]]-Length[cut]],
    "Virtualities"->Take[g["Coordinates"],Length[cut]],"MassesSquared"->ConstantArray[0,Length[cut]],
    "CutOrders"->(powers[[cut]]-1),"CutNormalization"->1,
    "Conditions"->g["Conditions"]&&If[auxiliary,epsilon>0,True],
    "AuxiliaryLimits"->If[auxiliary,{epsilon->0},{}],
    "Support"->IRProduct[{IRPositiveEnergyTheta[sign g["ReferenceMomentum"]],g["Support"]}]|>,
    {sign,If[g["FutureReference"],{1},{1,-1}]}];
  inputs
];

(* The original integral is the common input for direct evaluation and
   integral-defined boundaries. Geometry is owned by one mathematical family;
   no candidate reaches into another candidate's private implementation. *)
ClearAll[ibpWithFamilyIntegration,ibpFamilyIntegralInput,ibpFamilyIntegralInputData,ibpFamilyIntegralValue];
ibpWithFamilyIntegration[problem_IBPReductionProblemIR,conditions_,body_Function] :=
  ibpWithPositiveCutGeometry[problem,Function[coordinate,Module[{geometry=<||>,gram},
    gram[integral_IBPIntegralIR] := Module[{powers,active,key},
      powers=ibpIntegralEffectivePowers[integral,problem[[2]]];
      active=Union[Flatten@Position[problem[[2,"Cut"]],1],Flatten@Position[powers,p_/;p=!=0,{1},Heads->False]];
      key=With[{indices=active},HoldComplete[indices]];
      If[!KeyExistsQ[geometry,key],AssociateTo[geometry,key->ibpFamilyScalarGeometry[problem,conditions,active]]];
      geometry[key]];
    WithCleanup[body[coordinate,gram],Clear[geometry,gram]]
  ]]];

ibpFamilyIntegralInput[problem_IBPReductionProblemIR,integral_IBPIntegralIR,
    requirements_Association,execution_Association,coordinate_,gram_] :=
  Block[{$executionLogContext=Append[$executionLogContext,"Master"->ToString[integral,InputForm]]},
    executionLogSpan["MasterInput",<||>,Module[{result},
      result=ibpFamilyIntegralInputData[problem,integral,requirements,execution,coordinate,gram];
      If[AssociationQ[result] && $executionLogDirectory=!=None,
        result=Append[result,"Input"->Append[result["Input"],
          "LogContext"-><|"Master"->ToString[integral,InputForm]|>]]];
      result]]];

ibpFamilyIntegralInputData[problem_IBPReductionProblemIR,integral_IBPIntegralIR,
    requirements_Association,execution_Association,coordinate_,gram_] := Module[
  {data=problem[[2]],backend,powers,coordinates,input,domain,prefactor,g,sectors},
  backend=Lookup[execution,"AnalyticBackend",None];If[backend===None,Return[None]];
  If[AnyTrue[data["Cut"],#=!=0&],
    coordinates=If[coordinate===Automatic,ibpPositiveCutCoordinates[problem,integral],coordinate[integral,{}]];
    If[FailureQ[coordinates],Return[coordinates]];
    If[coordinates=!=None,coordinates=Append[coordinates,"Conditions"->
      (coordinates["Conditions"]&&And@@requirements["KinematicConditions"])]];
    input=If[coordinates===None,None,ibpPositiveCutIntegralData[coordinates,Lookup[backend[[2]],"Packages",<||>]]];
    If[FailureQ[input],Return[input]];
    If[!AssociationQ[input] || !KeyExistsQ[input,"ConvergenceDomain"],
      g=gram[integral];If[g===None || FailureQ[g],Return[g]];
      sectors=ibpFamilyCutInput[problem,integral,And@@requirements["KinematicConditions"],g];
      If[sectors===None || FailureQ[sectors],Return[sectors]];
      Return[<|"Input"->If[Length[sectors]===1,KeyDrop[First[sectors],"Support"],
          <|"Operation"->"Batch","CommonInput"-><||>,"Inputs"->(KeyDrop[#,"Support"]&/@sectors)|>],
        "ConvergenceDomain"->g["Conditions"],"Prefactor"->1,
        "KinematicConditions"->analyticConditionList[g["Conditions"]],
        "Support"->If[Length[sectors]===1,First[sectors]["Support"],Lookup[sectors,"Support"]],
        "Backend"->backend,"AnalyticContinuation"->"OriginalPositiveEnergyDistributionOnTheDeclaredRealGramChart"|>]];
    domain=input["ConvergenceDomain"];
    If[TrueQ[FullSimplify[Not[domain],Assumptions->And@@requirements["KinematicConditions"]]],Return[None]];
    prefactor=If[input["Operation"]==="FeynmanIntegral",input["Prefactor"],1];
    Return[<|"Input"->KeyDrop[input,{"Support","ConvergenceDomain"}],
      "ConvergenceDomain"->domain,"Prefactor"->prefactor,
      "Support"->coordinates["Support"],"Backend"->backend,
      "AnalyticContinuation"->
        "JointMeromorphicContinuationOfTheDimensionallyDefinedFutureConeConvolutionWithPrincipalUncutPowers"|>]];
  (* GFAD is an ordinary causal denominator, never a positive-energy cut. *)
  If[!KeyExistsQ[Lookup[backend[[2]],"Packages",<||>],"FeynCalc"],Return[None]];
  powers=ibpIntegralEffectivePowers[integral,data];
  If[!AllTrue[Pick[data["Prescription"],#=!=0&/@powers],MemberQ[{-1,1},#]&] ||
      Length[DeleteDuplicates[Pick[data["Prescription"],#=!=0&/@powers]]]>1,Return[None]];
  <|"Input"-><|"Operation"->"FeynmanIntegral","Propagators"->data["Propagators"],
      "Powers"->powers,"LoopMomenta"->data["LoopMomenta"],"ExternalMomenta"->data["ExternalMomenta"],
      "ScalarProducts"->data["ScalarProducts"],"Dimension"->data["Dimension"],
      "Prescription"->data["Prescription"],"Conditions"->And@@requirements["KinematicConditions"]|>,
    "ConvergenceDomain"->True,"Prefactor"->1,"Support"->None,
    "Backend"->backend,"AnalyticContinuation"->"FeynmanPrescriptionFromConvergentParameterIntegral"|>
];
(* Assemble an already computed scalar. This operation never starts a
   backend; batch members retain their own support and continuation domain. *)
ibpFamilyIntegralValue[problem_IBPReductionProblemIR,integral_IBPIntegralIR,
    requirements_Association,data_Association,value_] := Module[
  {normalization,expression,scalar=value,condition=True,baseConditions},
  If[scalar===None || FailureQ[scalar],Return[scalar]];
  baseConditions=Lookup[data,"KinematicConditions",requirements["KinematicConditions"]];
  If[!ListQ[data["Support"]],
    {scalar,condition}=analyticConditionalData[scalar];
    condition=Block[{$Assumptions=True},Simplify[analyticDomainCondition[condition],Assumptions->
      (And@@baseConditions&&data["ConvergenceDomain"])]];
    If[condition===False,Return[Failure["InconsistentFamilyValueDomain",<||>]]]];
  normalization=If[requirements["Normalization"]==="MinkowskiDMeasure",1,
    (I Pi^(problem[[2,"Dimension"]]/2))^-Length[problem[[2,"LoopMomenta"]]]];
  If[ListQ[data["Support"]],
    If[!ListQ[scalar] || Length[scalar]=!=Length[data["Support"]] || MemberQ[scalar,None],Return[None]];
    expression=IRSum[MapThread[Function[{v,s},With[{pair=analyticConditionalData[v]},
      ConditionalExpression[IRProduct[{IRScalar[normalization data["Prefactor"] pair[[1]]],s}],pair[[2]]]]],{scalar,data["Support"]}]],
    expression=normalization data["Prefactor"] scalar;
    If[data["Support"]=!=None,expression=IRProduct[{IRScalar[expression],data["Support"]}]]];
  FamilyIntegralEvaluationIR[{problem[[1]],integral},<|
    "ProblemID"->problem[[1]],"Integral"->integral,
    "Expression"->expression,"Normalization"->requirements["Normalization"],
    "KinematicConditions"->DeleteDuplicates@Join[baseConditions,analyticConditionList[condition]],
    "ConvergenceDomain"->data["ConvergenceDomain"],"AnalyticContinuation"->data["AnalyticContinuation"]|>]
];
