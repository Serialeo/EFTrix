(* Leading-power measurement in the method of regions. Every factor of a
   compiled measurement term is counted with the declared mode scaling of the
   cut particle whose momentum it contains, the declared scaling of each
   dimensionful measurement parameter, and the light-cone components named by
   the model's momentum-component convention. In each term the power of the
   factors other than exponentials decides first: equal to the declared
   leading power the term is kept, a numeric positive difference is
   suppressed, a numeric negative difference is a real error, and a
   difference depending on other parameters is a different power of lambda,
   outside the leading-power coefficient; no exponential factor can restore
   that power. In a kept term an exponential whose argument scales as a
   positive power is replaced by its leading term 1, and one of power zero is
   kept. An argument growing as a negative power has no leading term in the
   region; it is a real error, not a vanishing term.
   Scalings are never inferred from names; an unscaled object is an error. *)
ClearAll[measurementPowerCountingContext,measurementScalarExponent,measurementVectorComponents,
  measurementScaling,measurementTermFactors,measurementLeadingTerm,MeasurementLeadingPower];

measurementPowerCountingContext[measurementData_Association,cutGraph:CutGraphIR[_,graph_Association],
    routing_MomentumRoutingIR,problem_] := Module[
  {specification,counting,definition,convention,modes,particles,parameters,scalings,vectors=<||>,
   symbols=<||>,regulators},
  specification=problem[[2,"CalculationSpecification",2]];
  counting=specification["PowerCounting"];
  If[!MatchQ[counting,ResolvedPowerCounting[_,_Association]],
    Return[Failure["ResolvedPowerCountingRequired",<|"PowerCounting"->counting|>]]];
  definition=counting[[2,"Definition"]];
  convention=Lookup[definition,"MomentumComponentConvention",Missing["NotDeclared"]];
  If[!AssociationQ[convention]||!ContainsAll[Keys[convention],{"NDot","NBarDot","Transverse"}],
    Return[Failure["MomentumComponentConventionRequired",<|"Convention"->convention|>]]];
  modes=definition["ModeScalings"];
  particles=Map[Function[particle,Module[{mode=particle[[2]]["Mode"]},
    If[!KeyExistsQ[modes,mode],Return[Failure["UndeclaredParticleModeScaling",
      <|"Particle"->particle[[1]],"Mode"->mode|>],Module]];
    measurementEdgeMomentum[routing,particle[[2]]["EdgeID"]]->modes[mode]["Momentum"]]],graph["CutParticles"]];
  If[!FreeQ[particles,_Failure],Return[SelectFirst[particles,FailureQ]]];
  parameters=Lookup[measurementData,"Parameters",<||>];
  scalings=Lookup[measurementData,"Scalings",<||>];
  If[!AssociationQ[scalings]||!SubsetQ[Keys[parameters],Keys[scalings]]||
      !AllTrue[Values[scalings],MatchQ[#,_Integer|_Rational]&],
    Return[Failure["InvalidMeasurementScalings",<|"Scalings"->scalings,"Parameters"->Keys[parameters]|>]]];
  (* A dimensionless parameter is of order one; a dimensionful one carries
     its declared power of lambda. *)
  KeyValueMap[Function[{key,parameter},With[{scaling=Lookup[scalings,key,
        If[Last[parameter]["MassDimension"]===0,0,Missing["Undeclared",key]]]},
      Switch[Head[parameter],
        IRExternalVector,AssociateTo[vectors,parameter[[1]]->scaling],
        IRScalarParameter,AssociateTo[symbols,parameter[[2,"Expression",1]]->scaling]]]],
    Select[parameters,MatchQ[#,_IRExternalVector|_IRScalarParameter]&]];
  regulators=Select[Lookup[specification,"Regulators",{}],MatchQ[#,_IRScalarParameter]&];
  <|"Momenta"->Association[particles],"Convention"->convention,"Vectors"->vectors,"Symbols"->symbols,
    "LeadingPower"->counting[[2,"LeadingPower"]],
    "Regulators"->(#[[2,"Expression",1]]&/@regulators),
    "Assumptions"->And@@Flatten[Lookup[Last/@Join[regulators,
      Select[Lookup[specification,"Parameters",{}],MatchQ[#,_IRScalarParameter]&]],"Assumptions",{}]]|>
];

(* A scalar coefficient scales through its declared dimensionful symbols. *)
measurementScalarExponent[value_,context_Association] := Module[{symbols=context["Symbols"],used},
  used=Select[Keys[symbols],!FreeQ[value,#]&];
  Which[
    used==={},0,
    AnyTrue[used,MissingQ[symbols[#]]&],
      Failure["MeasurementScalingRequired",<|"Parameter"->symbols[First@Select[used,MissingQ[symbols[#]]&]]|>],
    Head[value]===Plus,
      With[{parts=measurementScalarExponent[#,context]&/@List@@value},
        If[AnyTrue[parts,FailureQ],SelectFirst[parts,FailureQ],Min[parts]]],
    Head[value]===Times,
      With[{parts=measurementScalarExponent[#,context]&/@List@@value},
        If[AnyTrue[parts,FailureQ],SelectFirst[parts,FailureQ],Total[parts]]],
    Head[value]===Power&&FreeQ[Last[value],Alternatives@@used],
      With[{base=measurementScalarExponent[First[value],context]},
        If[FailureQ[base],base,Last[value] base]],
    MemberQ[used,value],symbols[value],
    True,Failure["UnscaledMeasurementCoefficient",<|"Value"->value|>]]
];

(* Light-cone component exponents of a vector argument. Basis vectors are
   marked so that their scalar product selects the other vector's component. *)
measurementVectorComponents[vector_,context_Association] := Module[
  {convention=context["Convention"],parts,scale},
  Which[
    KeyExistsQ[context["Momenta"],vector],context["Momenta"][vector],
    vector===convention["NDot"],"NDot",
    vector===convention["NBarDot"],"NBarDot",
    MatchQ[vector,_IRExternalVector],
      Which[
        vector[[2]]=!=convention["Transverse"],
          Failure["NonTransverseMeasurementVector",<|"Vector"->vector[[1]]|>],
        !KeyExistsQ[context["Vectors"],vector[[1]]]||MissingQ[context["Vectors"][vector[[1]]]],
          Failure["MeasurementScalingRequired",<|"Parameter"->vector[[1]]|>],
        True,{"Transverse",context["Vectors"][vector[[1]]]}],
    MatchQ[vector,IRSum[_List]],
      parts=measurementVectorComponents[#,context]&/@vector[[1]];
      If[AnyTrue[parts,FailureQ],Return[SelectFirst[parts,FailureQ]]];
      If[!AllTrue[parts,AssociationQ],Return[Failure["MixedMeasurementVectorSum",<|"Vector"->vector|>]]];
      Merge[parts,Min],
    MatchQ[vector,IRProduct[_List]],
      parts=SelectFirst[vector[[1]],!MatchQ[#,_IRScalar]&,None];
      scale=measurementScalarExponent[Times@@Cases[vector[[1]],IRScalar[c_]:>c],context];
      If[FailureQ[scale],Return[scale]];
      With[{components=measurementVectorComponents[parts,context]},
        If[AssociationQ[components],scale+components,
          Failure["UnscaledMeasurementVector",<|"Vector"->vector|>]]],
    True,Failure["UnscaledMeasurementVector",<|"Vector"->vector|>]]
];

measurementScaling[expression_,context_Association] := Module[{parts,x,y},
  Switch[Head[expression],
    IRScalar,measurementScalarExponent[First[expression],context],
    IRProduct|IRSum,
      parts=measurementScaling[#,context]&/@First[expression];
      Which[AnyTrue[parts,FailureQ],SelectFirst[parts,FailureQ],
        Head[expression]===IRProduct,Total[parts],
        AllTrue[parts,NumericQ],Min[parts],
        True,Failure["UndecidedMeasurementSumScaling",<|"Expression"->expression|>]],
    IRPower,
      With[{base=measurementScaling[expression[[1]],context],
          exponent=Replace[expression[[2]],IRScalar[e_]:>e]},
        Which[FailureQ[base],base,
          !FreeQ[exponent,_IRScalarProduct|_IRMomentum|_IRExternalVector],
            Failure["MomentumDependentMeasurementExponent",<|"Expression"->expression|>],
          True,exponent base]],
    IRAbs,measurementScaling[First[expression],context],
    IRScalarProduct,
      x=measurementVectorComponents[expression[[2]],context];
      y=measurementVectorComponents[expression[[3]],context];
      Which[
        FailureQ[x],x,FailureQ[y],y,
        StringQ[x]&&StringQ[y],0,
        StringQ[x]&&AssociationQ[y],y[x],
        StringQ[y]&&AssociationQ[x],x[y],
        ListQ[x]&&ListQ[y],x[[2]]+y[[2]],
        ListQ[x]&&AssociationQ[y],x[[2]]+y["Transverse"],
        ListQ[y]&&AssociationQ[x],y[[2]]+x["Transverse"],
        AssociationQ[x]&&AssociationQ[y],
          Min[x["NDot"]+y["NBarDot"],x["NBarDot"]+y["NDot"],x["Transverse"]+y["Transverse"]],
        True,Failure["UnscaledMeasurementProduct",<|"Expression"->expression|>]],
    IRCutStateOperator,0,
    _,Failure["UnscaledMeasurementFactor",<|"Factor"->expression|>]]
];

measurementTermFactors[term_] := If[MatchQ[term,IRProduct[_List]],
  Flatten[measurementTermFactors/@First[term]],{term}];

(* One term of the expanded measurement sum at the declared leading power. *)
measurementLeadingTerm[term_,context_Association] := Module[
  {factors=measurementTermFactors[term],exponentials,kept={},others,power,difference,parts,s,regulators},
  exponentials=Cases[factors,_IRExp];
  others=DeleteCases[factors,_IRExp];
  power=measurementScaling[#,context]&/@others;
  If[AnyTrue[power,FailureQ],Return[SelectFirst[power,FailureQ]]];
  power=Total[power];
  difference=Together[power-context["LeadingPower"]];
  regulators=context["Regulators"];
  Which[
    TrueQ[difference==0],Null,
    NumericQ[difference]&&difference>0,Return[None],
    NumericQ[difference],Return[Failure["PowerEnhancedMeasurementTerm",<|"Term"->term,"Power"->power|>]],
    SubsetQ[regulators,Select[Variables[difference],!NumericQ[#]&]],
      Return[Failure["RegulatorDependentMeasurementPower",<|"Term"->term,"Power"->power|>]],
    TrueQ[Refine[difference<0,context["Assumptions"]]],
      Return[Failure["PowerEnhancedMeasurementTerm",<|"Term"->term,"Power"->power|>]],
    True,Return[None]];
  Do[
    parts=If[MatchQ[First[exponential],IRSum[_List]],First[exponential][[1]],{First[exponential]}];
    parts=Select[parts,Function[part,
      s=measurementScaling[part,context];
      If[FailureQ[s],Return[s,Module]];
      If[!NumericQ[s],Return[Failure["UndecidedMeasurementPhaseScaling",<|"Phase"->part,"Power"->s|>],Module]];
      If[s<0,Return[Failure["UnexpandedMeasurementPhase",<|"Term"->term,"Phase"->part,"Power"->s|>],Module]];
      s===0]];
    If[parts=!={},AppendTo[kept,IRExp[If[Length[parts]===1,First[parts],IRSum[parts]]]]],
    {exponential,exponentials}];
  IRProduct[Join[others,kept]]
];

MeasurementLeadingPower[expression_,context_Association] := Module[{terms,values},
  terms=cutMeasurementTerms[expression];
  values=measurementLeadingTerm[#,context]&/@terms;
  If[AnyTrue[values,FailureQ],Return[SelectFirst[values,FailureQ]]];
  values=DeleteCases[values,None];
  Which[values==={},IRScalar[0],Length[values]===1,First[values],True,IRSum[values]]
];
