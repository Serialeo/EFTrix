(* Scalar-product coordinates of a fully defined vector integral. The input
   is mathematical data from assembly; no physical notation is accepted here. *)
ClearAll[ibpNativeCoordinates,ibpNativeToCoordinates,ibpNativeProjectWeights,
  ibpNativeShells,ibpNativeBoundaryDirection,ibpNativeDenominators,ibpNativeFactors,ibpNativeSummands,ibpNativeComponents,
  ibpNativeProjection,ibpNativeParameterDimensions,ibpNativeConstraintChart];

ibpNativeShells[expression_,loops_List] := Module[{shells,terms,records={},p,g,positive,negative,support},
  shells=DeleteDuplicates@Cases[expression,
    delta:DiracDelta[Dot[p_,g_,p_]]/;vectorIntegralContainsQ[p,loops]:>delta,{0,Infinity}];
  terms=ibpNativeFactors/@ibpNativeSummands[expression];
  Do[
    If[!AllTrue[terms,MemberQ[#,delta]&],Return[None,Module]];
    {p,g}=(List@@delta[[1]])[[{1,2}]];
    positive=HeavisideTheta[Indexed[p,1]];negative=HeavisideTheta[-Indexed[p,1]];
    support=Which[AllTrue[terms,MemberQ[#,positive]&],positive,
      AllTrue[terms,MemberQ[#,negative]&],negative,True,None];
    AppendTo[records,<|"Distribution"->delta,"Base"->Dot[p,g,p],
      "Momentum"->Which[support===positive,p,support===negative,-p,True,0],"Support"->support|>],{delta,shells}];
  records
];

ibpNativeCoordinates[input_Association,loops_List] := Module[
  {g=First[input["Integration"]["Variables"]]["Metric"],vectors,available,external={},scale,scales,
   loopSymbols,externalSymbols,u,externalRules={},invariants={},scalarRules={},value,
   invariant,forward={},problemBasis,i,j,l=Length[loops],e,conditions={},definitions,rows={},row,
   coefficients,quad,linearRules,gram,basisDot},
  vectors=Keys[input["Geometry"]["Vectors"]];
  definitions=Lookup[input["Geometry"],"VectorDefinitions",{}];
  available=Select[Complement[vectors,loops],!FreeQ[input["Expression"],#]&];
  quad=Cases[input["Expression"],Dot[p_,_,p_]/;vectorIntegralContainsQ[p,loops]:>p,{0,Infinity}];
  available=SortBy[available,-Count[quad,#,Infinity]&];
  Do[row=Coefficient[Expand[v/.definitions],vectors];
    If[MatrixRank[Append[rows,row]]>Length[rows],AppendTo[rows,row];AppendTo[external,v]],{v,available}];
  e=Length[external];
  coefficients=Association@Map[Function[v,v->If[rows==={}, {},
    LinearSolve[Transpose[rows],Coefficient[Expand[v/.definitions],vectors]]]],available];
  scale=SelectFirst[Keys[input["Parameters"]],input["Parameters"][#]["MassDimension"]===1&&
    TrueQ[Refine[#>0,input["Assumptions"]]]&,1];
  scales=scale^(1-vectorIntegralDimension[#])&/@external;
  loopSymbols=Table[executionSymbol["loop"],l];externalSymbols=Table[executionSymbol["external"],e];
  u=Table[executionSymbol["scalarProduct"],l(l+1)/2+l e];gram=ConstantArray[0,{e,e}];
  Do[
    value=vectorIntegralDot[g,external[[i]]/.definitions,external[[j]]/.definitions];
    conditions=Join[conditions,Cases[vectorIntegralInvariantConditions/@Cases[value,_Dot,{0,Infinity}],Except[True],{1}]];
    value=Together[scales[[i]]scales[[j]]value];
    If[FreeQ[value,_Dot],invariant=value,
      invariant=executionSymbol["invariant"];
      AppendTo[invariants,<|"Value"->invariant,"Expression"->value,
        "MassDimension"->vectorIntegralDimension[value]|>]];
    AppendTo[scalarRules,externalSymbols[[i]]externalSymbols[[j]]->invariant];
    gram[[i,j]]=gram[[j,i]]=invariant/(scales[[i]]scales[[j]]),{i,e},{j,i,e}];
  Do[AppendTo[externalRules,Dot[a,g,b]->Together[coefficients[a].gram.coefficients[b]]],
    {a,available},{b,available}];
  Do[AppendTo[forward,Dot[loops[[i]],g,loops[[j]]]->u[[ibpLoopCoordinateIndex[i,j,l]]]];
     AppendTo[forward,Dot[loops[[j]],g,loops[[i]]]->u[[ibpLoopCoordinateIndex[i,j,l]]]],{i,l},{j,i,l}];
  Do[value=Together[coefficients[v].Table[u[[ibpExternalCoordinateIndex[i,j,l,e]]]/scales[[j]],{j,e}]];
    AppendTo[forward,Dot[loops[[i]],g,v]->value];AppendTo[forward,Dot[v,g,loops[[i]]]->value],{i,l},{v,available}];
  problemBasis=Join[(Times@@loopSymbols[[#]]&/@ibpLoopPairs[l]),Flatten[Outer[Times,loopSymbols,externalSymbols]]];
  linearRules=Map[#->Together[coefficients[#].(externalSymbols/scales)]&,available];
  <|"Metric"->g,"LoopSymbols"->loopSymbols,"ExternalMomenta"->externalSymbols,"UVariables"->u,
    "CoordinateRules"->Join[forward,externalRules],"ProblemBasis"->problemBasis,"ScalarRules"->scalarRules,
    "VectorRules"->Join[Thread[loops->loopSymbols],linearRules],"Assumptions"->input["Assumptions"],
    "ExternalRecords"->MapThread[<|"Primitive"->#1,"Scale"->#2,"BackendMomentum"->#3|>&,
      {external,scales,externalSymbols}],"Invariants"->invariants,
    "BranchConditions"->DeleteDuplicates[conditions/.externalRules]|>
];
ibpNativeToCoordinates[expression_,coordinates_Association] :=
  Expand[vectorIntegralNormalize[expression]/.coordinates["CoordinateRules"]];

(* Proportional boundary polynomials share a pole hypersurface. Its side
   changes with the real sign of the normalization; width magnitudes remain
   attached to the scalar boundary values when opposite sides coincide. *)
ibpNativeBoundaryDirection[pole_BoundaryValuePower,coordinates_Association] := Module[{polynomial,pivot},
  polynomial=ibpNativeToCoordinates[pole[[1]],coordinates];
  pivot=Last@First@CoefficientRules[polynomial,coordinates["UVariables"]];
  <|"Pole"->pole,"Polynomial"->Cancel[polynomial/pivot],
    "Orientation"->Refine[pole[[3]] Sign[pivot],coordinates["Assumptions"]]|>
];

(* Introduce only independent real polynomial projections. A dependent
   projection is expressed in existing coordinates using its exact affine
   relation on the quadratic delta constraints. *)
ibpNativeProjectWeights[input_Association,loops_List,coordinates_Association,shells_List] := Module[
  {body=input["Expression"],weights,candidates,poles,groups,polynomials,rows={},constants={},targets={},
   rank=0,row,constant,polynomial,coefficients,parameter,rules={},cuts={},variables={},dimensions={},
   u=coordinates["UVariables"],polesToLift,base,positions},
  weights=Cases[body,
    w:Power[_,p_]/;!IntegerQ[p]&&vectorIntegralContainsQ[w,loops]:>w,{0,Infinity}];
  weights=Join[weights,Cases[body,w:Abs[_]/;vectorIntegralContainsQ[w,loops]:>w,{0,Infinity}]];
  candidates=DeleteDuplicates@Cases[weights,d_Dot/;vectorIntegralContainsQ[d,loops]:>d,{0,Infinity}];
  poles=DeleteDuplicates@Cases[body,p_BoundaryValuePower/;vectorIntegralContainsQ[p,loops]:>p,{0,Infinity}];
  groups=GatherBy[ibpNativeBoundaryDirection[#,coordinates]&/@poles,#["Polynomial"]&];
  polesToLift=Select[groups,Length[DeleteDuplicates[Lookup[#,"Orientation"]]]>1&];
  candidates=DeleteDuplicates@Join[candidates,First/@Lookup[Flatten[polesToLift,1],"Pole",{}]];
  polynomials=ibpNativeToCoordinates[#["Base"],coordinates]&/@shells;
  Do[row=Coefficient[polynomial,u];If[MatrixRank[Append[rows,row]]>rank,
    AppendTo[rows,row];AppendTo[constants,polynomial/.Thread[u->0]];AppendTo[targets,0];rank++],
    {polynomial,polynomials}];
  Do[
    polynomial=ibpNativeToCoordinates[candidate,coordinates];
    If[!PolynomialQ[polynomial,u]||AnyTrue[First/@CoefficientRules[polynomial,u],Total[#]>1&],Return[None,Module]];
    row=Coefficient[polynomial,u];constant=polynomial/.Thread[u->0];
    If[MatrixRank[Append[rows,row]]===rank,
      coefficients=LinearSolve[Transpose[rows],row];
      AppendTo[rules,candidate->Together[constant+coefficients.(targets-constants)]],
      parameter=executionSymbol["projection"];AppendTo[rules,candidate->parameter];
      AppendTo[variables,parameter];AppendTo[dimensions,vectorIntegralDimension[candidate]];
      AppendTo[cuts,<|"Base"->parameter-candidate,"CutMomentum"->0|>];
      AppendTo[rows,row];AppendTo[constants,constant];AppendTo[targets,parameter];rank++],{candidate,candidates}];
  body=body/.Join[(#["Distribution"]->1&/@shells),(#["Support"]->1&/@Select[shells,#["Support"]=!=None&])];
  body=body/.rules;
  <|"Expression"->body,"Cuts"->Join[(<|"Base"->#["Base"],"CutMomentum"->#["Momentum"]|>&/@shells),cuts],
    "Binding"->If[variables==={},None,<|"Variables"->variables,"Domains"->ConstantArray[{-Infinity,Infinity},Length[variables]],
      "Properties"-><|"ConvergenceConditions"->{}|>|>],
    "ParameterDimensions"->AssociationThread[variables,dimensions],"Assumptions"->(Element[#,Reals]&/@variables)|>
];
(* Finite linearity only at Plus/Times nodes. Analytic powers and functions
   remain intact; common support is checked term by term even in a product
   containing a parenthesized sum. *)
ibpNativeSummands[e_Plus] := Flatten[ibpNativeSummands/@(List@@e),1];
ibpNativeSummands[e_Times] := Times@@@Tuples[ibpNativeSummands/@(List@@e)];
ibpNativeSummands[e_] := {e};
ibpNativeFactors[e_Times] := List@@e;
ibpNativeFactors[e_] := {e};
ibpNativeComponents[expression_,loops_List] := Module[{terms},
  terms=ibpNativeSummands[expression];
  Map[Function[term,With[{factors=ibpNativeFactors[term]},
    <|"ExternalFactor"->Times@@Select[factors,!vectorIntegralContainsQ[#,loops]&],
      "LoopIntegrand"->Times@@Select[factors,vectorIntegralContainsQ[#,loops]&]|>]],terms]
];

ibpNativeDenominators[components_List,cuts_List,loops_List,coordinates_Association] := Module[
  {expressions=Lookup[components,"LoopIntegrand"],poles,powers,records={},rules={},u,z,index,
   add,cutCoordinates,formalScalars,entry,cutFactor},
  u=coordinates["UVariables"];
  add[b_,sign_,cut_,momentum_] := Module[{poly=Together[ibpNativeToCoordinates[b,coordinates]],
      clearing,normalization,position,record,orientation},
    clearing=Denominator[poly];normalization=1/clearing;poly=Expand[Numerator[poly]];
    If[vectorIntegralContainsQ[clearing,loops]||!FreeQ[clearing,Alternatives@@u]||!PolynomialQ[poly,u],Return[None]];
    orientation=If[sign===0,0,Refine[Sign[clearing],coordinates["Assumptions"]] sign];
    If[!MemberQ[{-1,0,1},orientation],Return[None]];
    position=SelectFirst[Range[Length[records]],records[[#,"UPolynomial"]]===poly&&
      records[[#,"Prescription"]]===orientation&&records[[#,"CutQ"]]===cut&,None];
    If[position=!=None,Return[{position,normalization}]];
    record=<|"UPolynomial"->poly,"ProblemPolynomial"->Expand[poly/.Thread[u->coordinates["ProblemBasis"]]],
      "Prescription"->orientation,"CutQ"->cut,"CutSupportOrientation"->0,"BranchConditions"->{},
      "CutMomentum"->Expand[momentum/.coordinates["VectorRules"]]|>;
    AppendTo[records,record];{Length[records],normalization}];
  poles=DeleteDuplicates@Cases[expressions,p_BoundaryValuePower/;vectorIntegralContainsQ[p,loops]:>p,{0,Infinity}];
  powers=DeleteDuplicates@Cases[expressions,p:Power[b_,n_Integer?Negative]/;
    vectorIntegralContainsQ[b,loops]:>p,{0,Infinity}];
  Do[If[!IntegerQ[pole[[2]]]||!TrueQ[Refine[pole[[4]]>0,coordinates["Assumptions"]]],Return[None]];
    entry=add[pole[[1]],pole[[3]],False,0];If[entry===None,Return[None]];
    AppendTo[rules,pole->{entry[[1]],pole[[2]],entry[[2]]^pole[[2]]}],{pole,poles}];
  Do[entry=add[power[[1]],0,False,0];If[entry===None,Return[None]];
    AppendTo[rules,power->{entry[[1]],power[[2]],entry[[2]]^power[[2]]}],{power,powers}];
  cutCoordinates=(add[#["Base"],0,True,#["CutMomentum"]]&/@cuts);
  If[MemberQ[cutCoordinates,None],Return[None]];
  z=Table[executionSymbol["denominator"],Length[records]];
  rules=(First[#]->Last[#][[3]] z[[Last[#][[1]]]]^Last[#][[2]]&/@rules);
  cutFactor=Times@@(1/(Abs[#[[2]]] z[[#[[1]]]])&/@cutCoordinates);
  formalScalars=(Refine[cutFactor,coordinates["Assumptions"]] ibpNativeToCoordinates[#/.rules,coordinates]&/@expressions);
  If[vectorIntegralContainsQ[formalScalars,loops]||
    AnyTrue[formalScalars,!PolynomialQ[Numerator[Together[#]],Join[u,z]]||
      !PolynomialQ[Denominator[Together[#]],Join[u,z]]&],Return[None]];
  <|"Records"->records,"FormalScalars"->formalScalars,"DenominatorVariables"->z|>
];
ibpNativeParameterDimensions[parameters_List,input_Association] := Association@Map[
  #->Lookup[Lookup[input["Parameters"],#,<||>],"MassDimension",0]&,parameters];

(* Eliminate explicitly declared affine constraints on the outer vector
   coordinates. This is a mathematical change of variables after assembly. *)
ibpNativeConstraintChart[input_Association] := Module[
  {constraints=input["Constraints"],remaining=Lookup[input["Integration"]["Variables"],"Variable",{}],
   rules={},removed={},binding=None,jacobian=1,linear,transverse,n,basis,gram,other,normalization,x,target,solution,part,
   conditions=input["Assumptions"],parameters=input["Parameters"],held,body},
  held=Select[remaining,!FreeQ[constraints,#]&];
  Do[
    linear=Select[constraints,#["Variables"]==={q}&&#["Projection"]["Kind"]==="LinearFunctional"&];
    transverse=Select[constraints,#["Variables"]==={q}&&#["Projection"]["Kind"]==="OrthogonalProjection"&&#["Target"]===0&];
    If[Length[linear]=!=1||Length[transverse]=!=1,Continue[]];
    n=First[linear]["Projection"]["Vector"];basis=First[transverse]["Projection"]["KernelBasis"];
    gram=First[transverse]["Projection"]["KernelGram"];
    If[Length[basis]=!=2||!MemberQ[basis,n]||Diagonal[gram]=!={0,0},Continue[]];
    other=First@DeleteCases[basis,n];normalization=gram[[1,2]];target=First[linear]["Target"];
    If[!TrueQ[Refine[Element[{target,normalization},Reals]&&normalization!=0,conditions]],Continue[]];
    x=executionSymbol["outerCoordinate"];solution=(target other+x n)/normalization;
    AppendTo[rules,q->solution];removed=Join[removed,Lookup[Join[linear,transverse],"Distribution"]];
    jacobian/=Abs[normalization];
    part=<|"Variables"->{x},"Domains"->{{-Infinity,Infinity}},"Properties"-><|"ConvergenceConditions"->{}|>|>;
    binding=scalarMergeBindings[binding,part];remaining=DeleteCases[remaining,q];
    AssociateTo[parameters,x-><|"Domain"->Reals,"MassDimension"->1,"Assumptions"->{}|>];
    conditions=conditions&&Element[x,Reals],{q,held}];
  body=input["Expression"]/.Thread[removed->1];
  body=If[Head[body]===Plus,Total[jacobian*(List@@body)],jacobian body];
  <|"Input"->Join[input,<|"Expression"->body,
    "Geometry"->Append[input["Geometry"],"VectorDefinitions"->rules],
    "Integration"->Append[input["Integration"],"Variables"->
      Select[input["Integration"]["Variables"],MemberQ[remaining,#["Variable"]]&]],
    "Constraints"->Select[constraints,!MemberQ[removed,#["Distribution"]]&],
    "Assumptions"->conditions,"Parameters"->parameters|>],"Binding"->binding|>
];

ibpNativeProjection[source_Association] := vectorIntegralScope[source,Module[
  {sourceID=Lookup[Lookup[source,"SourceBinding",<||>],"ID","MathematicalIntegral"],input,chart,
   momenta,held,loops,coordinates,shells,lifted,factorComponents,denominators,
   loopSymbols,externalRecords,uVariables,scalarRules,externalData,invariants,
   componentExternalFactors,componentMarkers,parameterBindings,extraParameterDimensions,
   extraAssumptions,projectionInput,denominatorRecords,decompositionData,
   rawSubfamilies,subfamilies,componentIntegralRows,componentIntegralGroups,componentIntegralIndex,
   componentCombinations,decompositionParameters,parameterMarkers,components,dimension,externalMomenta,
   excludedSymbols,familyPolynomials,parameters,parameterDimensions,dimensionSymbols,kinematicParameters,
   kinematicDimensions,branchConditions,problems,cutMomenta,blockFactorization,projection},
  chart=ibpNativeConstraintChart[source];input=chart["Input"];projectionInput=input;
  $vectorParameters=input["Parameters"];
  momenta=Lookup[input["Integration"]["Variables"],"Variable",{}];If[momenta==={},Return[None]];
  held=Select[momenta,!FreeQ[input["Constraints"],#]&];loops=Complement[momenta,held];If[loops==={},Return[None]];
  coordinates=ibpNativeCoordinates[input,loops];
  {loopSymbols,externalRecords,uVariables,scalarRules,invariants}=Lookup[coordinates,
    {"LoopSymbols","ExternalRecords","UVariables","ScalarRules","Invariants"}];
  externalData=KeyTake[coordinates,"BranchConditions"];
  shells=ibpNativeShells[input["Expression"],loops];If[shells===None,Return[None]];
  cutMomenta=DeleteCases[Lookup[shells,"Momentum",{}],0];
  lifted=ibpNativeProjectWeights[input,loops,coordinates,shells];If[!AssociationQ[lifted],Return[lifted]];
  factorComponents=ibpNativeComponents[lifted["Expression"],loops];
  componentExternalFactors=vectorIntegralNormalize[#/.Lookup[input["Geometry"],"VectorDefinitions",{}]]&/@
    Lookup[factorComponents,"ExternalFactor"];
  componentMarkers=Table[executionSymbol["component"],Length[factorComponents]];
  parameterBindings=ConstantArray[scalarMergeBindings[chart["Binding"],lifted["Binding"]],Length[factorComponents]];
  extraParameterDimensions=lifted["ParameterDimensions"];extraAssumptions=lifted["Assumptions"];
  denominators=ibpNativeDenominators[factorComponents,lifted["Cuts"],loops,coordinates];
  If[!AssociationQ[denominators],Return[denominators]];denominatorRecords=denominators["Records"];
  decompositionData=ibpFamilyDecomposeDenominators[MapThread[Times,
    {componentMarkers,denominators["FormalScalars"]}],uVariables,denominatorRecords,
    Join[coordinates,<|"DenominatorVariables"->denominators["DenominatorVariables"],
      "SymbolicMarkers"->{},"ComponentMarkers"->componentMarkers|>]];
  If[decompositionData===None||FailureQ[decompositionData],Return[decompositionData]];
  rawSubfamilies = decompositionData["Subfamilies"];
  (* Integral labels distinguish subfamilies within this projection. Reduction
     results are bound to the complete problem definition and target set. *)
  subfamilies = MapIndexed[
    Function[{subfamily, index},
      Module[{family, componentIntegralData, integralData},
        family = "F" <> ToString[First[index]];
        componentIntegralData = ibpFamilyIntegralCombinations[
          subfamily["ComponentCoefficients"],
          subfamily["ScalarUBasis"],
          uVariables,
          subfamily["FamilyData"],
          family
        ];
        If[FailureQ[componentIntegralData],
          Return[componentIntegralData, Module]
        ];
        integralData = <|
          "Targets" -> DeleteDuplicates@Flatten[
            Lookup[componentIntegralData["Components"], "Targets", {}],
            1
          ],
          "BranchConditions" -> componentIntegralData["BranchConditions"]
        |>;
        Join[
          KeyDrop[subfamily, {"ComponentCoefficients", "ScalarUBasis"}],
          <|
            "Family" -> family,
            "IntegralData" -> integralData,
            "ComponentIntegralCombinations" ->
              KeyTake[
                componentIntegralData["Components"],
                {"Marker", "Combination"}
              ]
          |>
        ]
      ]
    ],
    rawSubfamilies
  ];
  If[AnyTrue[subfamilies, FailureQ],
    Return[SelectFirst[subfamilies, FailureQ], Module]
  ];
  (* A subfamily whose integrals all vanish on the cut contributes zero. *)
  subfamilies = Select[subfamilies, #["IntegralData"]["Targets"] =!= {} &];
  componentIntegralRows = Flatten[
    Lookup[subfamilies, "ComponentIntegralCombinations", {}],
    1
  ];
  componentIntegralGroups = GatherBy[
    componentIntegralRows,
    #["Marker"] &
  ];
  componentIntegralIndex = Association@Map[
    First[#]["Marker"] -> Total[Lookup[#, "Combination"]] &,
    componentIntegralGroups
  ];
  componentCombinations = Lookup[
    componentIntegralIndex,
    componentMarkers,
    0
  ];
  decompositionParameters = Lookup[
    decompositionData, "ParameterIntegrals", {}
  ];
  parameterMarkers = Lookup[decompositionParameters, "Marker", {}];
  components = ibpProjectionComponentData[
    componentExternalFactors,
    componentCombinations,
    parameterBindings,
    decompositionParameters
  ];
  components = DeleteCases[
    components, KeyValuePattern["IntegralCombination" -> 0]
  ];
  extraParameterDimensions = Merge[
    Join[
      {extraParameterDimensions},
      Lookup[decompositionParameters, "ParameterDimensions", {}]
    ],
    First
  ];
  extraAssumptions = DeleteDuplicates@Join[
    extraAssumptions,
    Flatten[Lookup[decompositionParameters, "Assumptions", {}], 1]
  ];
  dimension = input["Integration"]["Dimension"];
  externalMomenta = Lookup[externalRecords,"BackendMomentum",{}];
  excludedSymbols = Join[
    loopSymbols, externalMomenta, parameterMarkers
  ];
  familyPolynomials = Flatten[
    (#["FamilyData"]["ProblemPolynomials"] &) /@ subfamilies,
    1
  ];
  parameters = With[{used = {
      dimension,
      familyPolynomials,
      extraAssumptions,
      Lookup[components, "IntegralCombination", {}],
      Last /@ scalarRules,
      Values /@ Lookup[Lookup[subfamilies, "FamilyData"], "SymbolicIBP"]
    }},
    Sort@DeleteDuplicates@Join[
      Complement[analyticExpressionScalarSymbols[used],excludedSymbols],
      Select[Keys[input["Parameters"]], ! FreeQ[used, #] &]]];
  parameterDimensions = ibpNativeParameterDimensions[
    Complement[parameters, Join[
      Lookup[invariants, "Value", {}], Keys[extraParameterDimensions]
    ]], projectionInput];
  If[FailureQ[parameterDimensions], Return[parameterDimensions, Module]];
  parameterDimensions = Join[parameterDimensions,
    AssociationThread[Lookup[invariants, "Value", {}],
      Lookup[invariants, "MassDimension", {}]],
    extraParameterDimensions];
  dimensionSymbols = Select[parameters, ! FreeQ[dimension, #] &];
  kinematicParameters = Select[parameters, ! MemberQ[dimensionSymbols, #] &];
  kinematicDimensions = KeyTake[parameterDimensions, kinematicParameters];
  branchConditions = DeleteDuplicates@Join[
    externalData["BranchConditions"],
    extraAssumptions,
    Flatten[Lookup[denominatorRecords, "BranchConditions"], 1],
    decompositionData["BranchConditions"],
    Flatten[
      (#["IntegralData"]["BranchConditions"] &) /@ subfamilies,
      1
    ]
  ];
  problems = MapIndexed[
    Function[{subfamily, index},
      Module[{familyData, integralData, topSector, cut, active,
        cutEnergyMomenta, base, position, loopPosition},
        familyData = subfamily["FamilyData"];
        integralData = subfamily["IntegralData"];
        topSector = familyData["TopSector"];
        cut = familyData["Cut"];
        active = subfamily["ActiveDenominatorIndices"];
        cutEnergyMomenta = ConstantArray[0, Length[cut]];
        Do[
          If[cut[[i]] === 1,
            cutEnergyMomenta[[i]]=denominatorRecords[[active[[i]],"CutMomentum"]]
          ],
          {i, Length[cut]}
        ];
        IBPProblem[
          {sourceID, "IBPFamilyProjection", First[index]},
          Join[<|
            "Family" -> subfamily["Family"],
            "Dimension" -> dimension,
            "Propagators" -> familyData["ProblemPolynomials"],
            "LoopMomenta" -> loopSymbols,
            "ExternalMomenta" -> externalMomenta,
            "MomentumConservation" -> {},
            "ScalarProducts" -> scalarRules,
            "TopSector" -> topSector,
            "NumericRules" -> {},
            "Cut" -> cut,
            "Prescription" -> familyData["Prescription"],
            "SymbolicIBP" -> familyData["SymbolicIBP"],
            "Targets" -> integralData["Targets"],
            "PreferredIntegrals" -> {},
            "Parameters" -> parameters,
            "BranchConditions" -> branchConditions,
            "KinematicInvariantDimensions" -> kinematicDimensions
          |>, If[cutMomenta === {}, <||>,
            <|"CutEnergyMomenta" -> cutEnergyMomenta|>]]
        ]
      ]
    ],
    subfamilies
  ];
  If[AnyTrue[problems, FailureQ],
    Return[SelectFirst[problems, FailureQ], Module]
  ];
  blockFactorization = ibpProjectionFactorIndependentLoopBlocks[
    problems, components
  ];
  problems = blockFactorization["Problems"];
  components = blockFactorization["Components"];
  projection = IntegralFamilyProjection[
    {sourceID, "IBPFamilyProjection"},
    <|
      "Problems" -> problems,
      "Components" -> components,
      "FamilyMeasure" -> "MinkowskiDMeasure","ExternalRecords"->externalRecords,
      "ExternalKinematics" -> Join[
        Thread[Lookup[invariants, "Value", {}] -> Lookup[invariants, "Expression", {}]],
        (#1["BackendMomentum"] -> (#1["Scale"]#1["Primitive"]/.Lookup[input["Geometry"],"VectorDefinitions",{}]) & /@ externalRecords),
        (Indexed[#["BackendMomentum"],1]->vectorIntegralEnergy[#["Scale"](#["Primitive"]/.Lookup[input["Geometry"],"VectorDefinitions",{}])]&/@externalRecords)]
    |>
  ];
  <|"Projection"->ibpProjectionCollectComponents[projection],
    "SourceIntegrationData"->Join[KeyTake[input,{"Constraints","Assumptions","Geometry","Parameters"}],
      <|"Integration"->Append[input["Integration"],"Variables"->
        Select[input["Integration"]["Variables"],MemberQ[held,#["Variable"]]&]]|>]|>
]];
