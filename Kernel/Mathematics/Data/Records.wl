(* Ordinary declaration records and standard inactive arithmetic.
   Keys describe the mathematical or physical data; no record carries a
   class head or a serialized type tag. Shape tests route current forms. *)
ClearAll[RecordQ,ExpressionForm,ExpressionArguments,
  ObjectPart,ReplaceObjectPart,FirstArgument,ordinaryCoefficientQ,
  recordForm,stageForm,recordFieldsOf,objectPartValue,objectPartStep,
  objectPosition,replaceObjectRule];
$recordFields=<|
  "KiraJob" -> {"WorkID", "KiraInput"},
  "TopologyVertexKey" -> {"TopologyFields", "PerturbativeOrder", "EFTPower", "Role"},
  "CompiledVertex" -> {"VertexID", "CompiledVertex"},
  "CompiledPropagator" -> {"PropagatorID", "CompiledPropagator"},
  "QGRAFVertex" -> {"VertexNumber", "VertexData"},
  "QGRAFPropagator" -> {"PropagatorNumber", "PropagatorData"},
  "QGRAFDiagram" -> {"QGRAFDiagramID", "DiagramData"},
  "QGRAFJob" -> {"WorkID", "QGRAFInput"},
  "IncidenceGraphCanonicalContent" -> {"NodeColors", "NodeCount", "CanonicalArcs"},
  "MarkedCutCanonicalContent" -> {"MarkingContext", "ForwardCanonicalContent", "NodeColors", "NodeCount", "CanonicalArcs"},
  "MomentumBasisElement" -> {"BasisEdge", "BasisMomentum"},
  "EdgeMomentumAssignment" -> {"EdgeID", "MomentumAssignment"},
  "SourceMomentumRouting" -> {"RoutingMode", "SourceRouting"},
  "MomentumRouting" -> {"RoutingID", "MomentumRouting"},
  "MeasurementParticle" -> {"ParticleOrdinal", "CutParticle"},
  "CutParticleIndex" -> {"CutParticleID", "Contour", "IndexSlot", "IndexSpace", "Variance"},
  "CompiledMeasurement" -> {"MeasurementID", "CompiledMeasurement"},
  "CompiledCutStateKinematics" -> {"CompiledKinematics"},
  "BareIntegrand" -> {"IntegrandID", "BareIntegrand"},
  "CutPhaseSpaceIntegrand" -> {"IntegrandID", "CutPhaseSpaceIntegrand"},
  "OnShellPhaseSpace" -> {"IntegralID", "OnShellPhaseSpace"},
  "AlgebraSpace" -> {"SpaceName"},
  "Momentum" -> {"VectorLabel", "VectorSpace"},
  "ExternalVector" -> {"ExternalVector", "VectorSpace", "Declaration"},
  "LightConeDirection" -> {"Basis", "Direction", "VectorName"},
  "Index" -> {"IndexLabel", "IndexSpace", "Variance", "Scope"},
  "Tensor" -> {"Tensor", "Indices", "Arguments", "Properties"},
  "LocalIndexOwner" -> {"LocalScope"},
  "FreeIndexOwner" -> {"FreeScope"},
  "RayMomentum" -> {"Ray"},
  "PolePrescription" -> {"BoundarySign"},
  "PropagatorDenominator" -> {"Momentum", "Mass", "Multiplicity", "Prescription"},
  "ScalarPropagatorDenominator" -> {"Base", "Multiplicity", "Prescription"},
  "ScalarProduct" -> {"Metric", "LeftVector", "RightVector"},
  "IndexBinding" -> {"FromIndex", "ToIndex"},
  "MatrixElement" -> {"MatrixSpace", "Indices", "Matrix"},
  "NCProduct" -> {"AlgebraSpace", "OrderedFactors"},
  "Trace" -> {"TraceSpace", "Trace"},
  "ScalarParameter" -> {"ParameterID", "Declaration"},
  "CutIndex" -> {"ParticleIndex", "IndexName"},
  "CutPhaseSpaceFactor" -> {"PrescriptionID", "Factor"},
  "PositiveEnergyTheta" -> {"PositiveEnergyVector"},
  "OnShellDelta" -> {"OnShellMomentum", "Mass"},
  "MomentumMap" -> {"MomentumMapping"},
  "ConjugationMap" -> {"MapID", "Conjugation"},
  "BoundExpression" -> {"Expression", "Bindings"},
  "DummyMomentum" -> {"DummyMomentum"},
  "ExternalMomentum" -> {"ExternalMomentum"},
  "PositionDifference" -> {"LeftPosition", "RightPosition"},
  "CutStateConstraintDelta" -> {"Mode", "Projection", "Target", "Momenta"},
  "CutState" -> {"CutState"},
  "Model" -> {"ModelID", "Definition"},
  "Field" -> {"FieldID", "Definition"},
  "SourceOperator" -> {"OperatorID", "Definition"},
  "BulkPropagatorRule" -> {"RuleID", "Propagator"},
  "BulkVertexRule" -> {"RuleID", "Interaction"},
  "BulkVertexFamily" -> {"FamilyID", "Expansion"},
  "BulkBranchOverride" -> {"RuleID", "Branch", "Kernel"},
  "CutRule" -> {"RuleID", "Definition"},
  "CutScheme" -> {"SchemeID", "Prescription"},
  "CutParticle" -> {"ParticleID", "State"},
  "CutStateVariable" -> {"Particle", "StateVariable"},
  "CanonicalGraphLabel" -> {"ObjectID", "CanonicalLabel"},
  "BranchAssignment" -> {"VertexID", "Branch"},
  "GraphVertex" -> {"VertexID", "Properties"},
  "GraphEdge" -> {"EdgeID", "Properties"},
  "ForwardGraph" -> {"ForwardGraphID", "Graph"},
  "CutGraph" -> {"CutID", "Cut"},
  "SourceVertex" -> {"VertexID", "SourceVertex"},
  "Rules" -> {"ModelID", "Rules"},
  "SourceVertices" -> {"CatalogID", "Vertices"},
  "CalculationSpecification" -> {"SpecificationID", "Specification"},
  "Calculation" -> {"CalculationID", "Declarations"},
  "BranchConjugationMap" -> {"MapID", "Adjoint"},
  "RapidityRegulatorBinding" -> {"BindingID", "Binding"},
  "RapidityRegulatorPrescription" -> {"PrescriptionID", "Regulator"},
  "SourceRaySlot" -> {"SlotID", "Field", "Slot"},
  "SourceEmissionRule" -> {"RuleID", "Emission"},
  "SourceMomentumMode" -> {"Mode", "Convention"},
  "SourceOpenIndex" -> {"OpenIndex", "Slot"},
  "SourceContract" -> {"ContractID", "Definition"},
  "SourceTopologyKey" -> {"Branch", "TopologyFields", "PerturbativeOrder", "EFTPower"},
  "SourceKernelTerm" -> {"TermID", "Term"},
  "LocalField" -> {"SlotID", "LocalField"},
  "SourceFactor" -> {"FactorID", "SourceFactor"},
  "SourceFactorIndex" -> {"FactorID", "IndexName"},
  "WilsonLine" -> {"LineID", "Definition"},
  "WilsonEndpoint" -> {"LineID", "Endpoint", "Channel"},
  "FieldIndex" -> {"SlotID", "IndexName"},
  "OperatorOpenIndex" -> {"Reference", "Variance"},
  "OperatorInsertion" -> {"InsertionID", "Insertion"},
  "OperatorEndpoint" -> {"EndpointChannel", "EndpointIndex"},
  "OrderedProduct" -> {"OrderedOperators"},
  "StatisticsConvention" -> {"ConventionID", "Orders"},
  "SummedStateKernel" -> {"StateSum"},
  "StateKernel" -> {"StateKernel"},
  "EmissionList" -> {"ListIndex", "IndexRange", "Body"},
  "EmissionProduct" -> {"ProductIndex", "IndexRange", "Body"},
  "EmissionSum" -> {"SumIndex", "IndexRange", "Body"},
  "MeasurementMember" -> {"Observable", "AllowedValues"},
  "ParticlesWhere" -> {"ParticleCondition"},
  "ParticleMomentum" -> {"ParticleMomentum"},
  "ParticleQuantumNumber" -> {"Particle", "QuantumNumber"},
  "ParticleField" -> {"ParticleField"},
  "ParticleIndices" -> {"ParticleIndices"},
  "ParticleOrdinal" -> {"ParticleOrdinal"},
  "ParticleProperty" -> {"Particle", "Property"},
  "ParticleQuantumNumbers" -> {"ParticleQuantumNumbers"},
  "ParticleSector" -> {"ParticleSector"},
  "ParticleSpin" -> {"ParticleSpin"},
  "ParticleSpinRepresentation" -> {"ParticleSpinRepresentation"},
  "ParticleStateDomain" -> {"ParticleStateDomain"},
  "ParticleStateVariable" -> {"ParticleStateVariable"},
  "ParticleAt" -> {"ParticleCollection", "ParticlePosition"},
  "ParticleColorCharge" -> {"ChargedParticle", "ChargeIndex"},
  "ParticleColorCharges" -> {"ColorCharges"},
  "MeasurementDirectionDelta" -> {"DirectionDelta"},
  "CutColorInsertion" -> {"ColorInsertionLines"},
  "CutColorLine" -> {"LineIndices", "LineCharges"},
  "CelestialEdge" -> {"EdgePoints", "EdgeExponent"},
  "CelestialRemainder" -> {"CelestialRemainderOf"},
  "CelestialKernel" -> {"CelestialPoints", "CelestialEdges", "CelestialFourierPoint", "CelestialFourierScale",
    "CelestialFourierVector", "CelestialDirections", "CelestialScaling"},
  "ReduceOver" -> {"Collection", "BoundParticle", "Reduction", "Integrand"},
  "MeasurementOperator" -> {"MeasurementID", "Measurement"},
  "CutStateLightConeProjection" -> {"ProjectionDirection"},
  "CutStateTransverseProjection" -> {"TransverseSpace"},
  "CutStateMomentumConstraint" -> {"ConstraintID", "MomentumConstraint"},
  "CutStateKinematics" -> {"Kinematics"},
  "FieldReference" -> {"Field"},
  "IntegrationVariable" -> {"Variable", "VariableSpace", "Domain"},
  "Representation" -> {"Representation"},
  "CalculationRequest" -> {"RequestID", "Request"},
  "CutEdgeMark" -> {"Edge", "CutRuleID"},
  "MathematicalIntegral" -> {"IntegralID", "Integral"},
  "IBPProblem" -> {"ProblemID", "Specification"},
  "IntegralFamilyProjection" -> {"ProjectionID", "Projection"},
  "IntegralFamilyInventory" -> {"InventoryID", "Inventory"},
  "MasterIntegralCombination" -> {"CombinationID", "Combination"},
  "IBPReductionResult" -> {"ReductionID", "Reduction"},
  "FamilyIntegralEvaluation" -> {"EvaluationID", "Evaluation"},
  "MasterEvaluationRemainder" -> {"RemainderID", "Remainder"},
  "IntegralReductionInput" -> {"Input", "Origin"},
  "IntegralReductionWork" -> {"Method", "Prepared", "Origin"},
  "IntegralReductionOutcome" -> {"Method", "Outcome"},
  "IntegralReductionValue" -> {"Value", "Functions", "AnalyticContextAdditions"},
  "IntegralReductionRemainder" -> {"RemainingIntegral", "AnalyticContextAdditions"},
  "IntegralReductionMasterCombination" -> {"MasterCombination", "AnalyticContextAdditions"},
  "IntegralRuntimeCapability" -> {"RuntimeCapability"},
  "OuterIntegration" -> {"OuterIntegral", "AnalyticContext"},
  "FamilyIntegral" -> {"Family", "Powers"},
  "VectorDelta" -> {"Vector", "Dimension"}
|>;
(* Records of the integration stages:
   MathematicalIntegral: a fully defined integral of stage 02. Expression uses
     ordinary arithmetic; Integration, Geometry, Parameters, Constraints and
     Assumptions define it; Origin is provenance, omitted before dispatch.
   IBPProblem: propagator polynomials, independent vector coordinates, Gram
     data, integral powers and boundary conditions of one IBP family.
   MasterIntegralCombination: an exact master combination of one integral.
     Projection and Reductions define the master basis and coefficients;
     OuterIntegralData keeps the outer measure, support and binders;
     MasterResults holds the known analytic work. A proved constant or zero
     combination carries Expression instead.
   MasterEvaluationRemainder: the unresolved part of one family's master
     evaluation (problem, reduction, known values, remaining masters).
   IntegralReductionOutcome: the outcome of one or more integrals, Kind
     Value, MasterCombination or Remainder, with the method that produced it.
   IntegralRuntimeCapability: where a stage refers to the runtime capability
     (IBPBackend) of the invocation that continues it.
   Mathematical objects without a System function are records inside inactive
   System heads, which keep them atomic in arithmetic:
   Inactive[Integrate][<|"Family"->f,"Powers"->p|>] is the integral of the
     polynomial family f with propagator powers p;
   Inactive[DiracDelta][<|"Vector"->v,"Dimension"->d|>] is the d-dimensional
     Dirac distribution of the vector v.
   Stage results:
   AssemblyStage: integrals, integration context and the readable
     contributions; FamilyProgress holds the items of an unfinished family stage.
   FamilyStage: every integral routed once; completed outcomes are kept and each
     shared collection is classified but not executed.
   ReductionStage: the outcomes of the integrals; ReductionProgress holds the
     integrals completed by an unfinished round; the IBPMasterCombination goal
     adds the MasterCatalog of actual master problems and member maps.
   OuterStage: 05-masters, the master values and outer integral groups. The sum of the
     Outcomes is the Bare contribution (Normalization 1); Parameters,
     Assumptions, Definitions,
     Geometry, Regulators, BranchConventions and FunctionDefinitions specify
     the problem, and Functions declares once each master function
     f -> Function[...] that the outcomes and other functions refer to as
     f[...]. Each Remainder is one linear group of outer integrals.
   ExpansionStage: 06-outer. The outer groups are integrated in items, one
     for the scalar integral of each term class of their outermost
     integrals; the exact value is the sum of the Outcomes, Functions the
     master functions and shared functions they still refer to, declared
     once. OrderedExpansion is the tree of Request.OrderedLimits, a Failure,
     or None while integrals remain.
   NumericalStage: explicit stage 07, a branch of 02. NumericalIntegration
     declares its point and pySecDec backend; each of the Groups holds the
     numbers k of its integrals I_k (IntegralNumbers) and the stage-02
     integrals. Items hold the completed groups numerical-g; a failed group
     keeps its inputs in Groups, Failures records its cause, and Summary
     reports completion and the integration targets met.
   ComparisonStage: explicit stage 08, the closing report. Point and
     Tolerance are those of the comparison; Comparison holds one row per
     coefficient, the analytic value of 06 against the numerical value of
     07. *)
$recordForms=Association@KeyValueMap[Sort[#2]->#1&,$recordFields];
(* A stage result is the record of its calculation stage, recognized by the
   fields that only this stage holds. *)
$stageForms={"GraphStage","AssemblyStage","FamilyStage","ReductionStage","OuterStage","ExpansionStage","NumericalStage",
  "ComparisonStage"};
stageForm[a_Association] := Which[
  KeyExistsQ[a,"NumericalIntegration"],"NumericalStage",
  KeyExistsQ[a,"Comparison"] && KeyExistsQ[a,"Tolerance"],"ComparisonStage",
  KeyExistsQ[a,"ForwardGraphs"] && KeyExistsQ[a,"CutGraphs"] && KeyExistsQ[a,"CalculationSpecification"],"GraphStage",
  KeyExistsQ[a,"Integrals"] && KeyExistsQ[a,"CutContributions"],"AssemblyStage",
  !KeyExistsQ[a,"Outcomes"],Association,
  KeyExistsQ[a,"InputIntegralBindings"],"FamilyStage",
  KeyExistsQ[a,"OrderedExpansion"],"ExpansionStage",
  KeyExistsQ[a,"Normalization"],"OuterStage",
  KeyExistsQ[a,"IntegralBindings"],"ReductionStage",
  True,Association];
recordForm[a_Association] := With[{form=Lookup[$recordForms,Key[Sort[Keys[a]]],None]},
  If[form===None,stageForm[a],form]];
recordForm[_] := None;
(* The fields of a positional record, or None. *)
recordFieldsOf[value_] := If[AssociationQ[value],Lookup[$recordFields,recordForm[value],None],None];
ordinaryCoefficientQ[x_] := Which[
  NumberQ[x],FreeQ[x,Indeterminate|ComplexInfinity|_DirectedInfinity],
  Head[x]===Symbol,!MemberQ[{True,False,$Failed,$Aborted,Indeterminate,ComplexInfinity,Infinity},x],
  StringQ[x] || AssociationQ[x] || ListQ[x] || MatchQ[x,_Failure|_Missing|_Rule|_RuleDelayed],False,
  Head[x]===Inactive[Total] || Head[x]===Inactive[Apply] || Head[x]===Inactive[Power] ||
    Head[x]===Inactive[Exp] || Head[x]===Inactive[Abs] || Head[x]===Inactive[Log] ||
    Head[x]===Inactive[Gamma] || Head[x]===Inactive[BesselJ] || Head[x]===Inactive[BesselK] ||
    MemberQ[{NonCommutativeMultiply,Dot,Tr,DiracDelta,HeavisideTheta},Head[x]],False,
  MatchQ[x,Indexed[Parameters`n,{_}]|Indexed[Indices`i,{_}]],True,
  True,AllTrue[List@@x,ordinaryCoefficientQ]
];
(* Forms fixed by the head alone. *)
$expressionHeadForms=<|Inactive[Total]->"Sum",Inactive[Power]->"Power",Inactive[Exp]->"Exp",
  Inactive[Abs]->"Abs",Inactive[Log]->"Log",Inactive[Gamma]->"Gamma",Inactive[BesselJ]->"BesselJ",
  Inactive[BesselK]->"BesselK",Inactive[DiracDelta]->"Delta",Inactive[HeavisideTheta]->"Theta"|>;
ExpressionForm[value_] := Which[
  KeyExistsQ[$expressionHeadForms,Head[value]],$expressionHeadForms[Head[value]],
  MatchQ[value,Inactive[Apply][Times,_List]],"Product",
  MatchQ[value,Indexed[Parameters`n,{_}]],"ExpansionParameter",
  MatchQ[value,Indexed[Indices`i,{_}]],"ExpansionIndex",
  AssociationQ[value],recordForm[value],ordinaryCoefficientQ[value],"Scalar",True,Head[value]
];
(* Only an association is a record, and a form fixed by the head is decided
   by the head, so these tests do not classify the whole value. The forms are
   fixed when this file loads, so the test of each form is defined once here
   rather than selected anew in every pattern test; a record form takes
   precedence over a head form of the same name. *)
RecordQ[k_String] := Function[value,ExpressionForm[value]===k];
RecordQ["Product"] = Function[value,MatchQ[value,Inactive[Apply][Times,_List]]];
KeyValueMap[With[{head=#1,k=#2},RecordQ[k]=Function[value,Head[value]===head]]&,$expressionHeadForms];
Scan[With[{k=#},RecordQ[k]=Function[value,AssociationQ[value] && recordForm[value]===k]]&,
  Join[Keys[$recordFields],$stageForms]];
ExpressionArguments[value_] := Which[
  MatchQ[value,Inactive[Apply][Times,_List]],{value[[2]]},
  recordFieldsOf[value]=!=None,Lookup[value,recordFieldsOf[value]],
  MatchQ[value,Indexed[Parameters`n,{_}]|Indexed[Indices`i,{_}]],value[[2]],
  True,List@@value
];
FirstArgument[value_] := If[StringQ[ExpressionForm[value]] && ExpressionForm[value]=!="Scalar",First[ExpressionArguments[value]],First[value]];
SetAttributes[ObjectPart,HoldAll];
objectPartStep[value_,i_Integer] := Which[
  recordFieldsOf[value]=!=None,value[recordFieldsOf[value][[i]]],
  MatchQ[value,Inactive[Apply][Times,_List]] && i===1,value[[2]],
  MatchQ[value,Indexed[Parameters`n,{_}]|Indexed[Indices`i,{_}]],value[[2,i]],
  True,Part[value,i]
];
objectPartStep[value_,key_] := Part[value,key];
objectPartValue[value_,{}] := value;
objectPartValue[value_,{All,rest___}] := Map[objectPartValue[#,{rest}]&,value];
objectPartValue[value_,{index_,rest___}] := objectPartValue[objectPartStep[value,index],{rest}];
ObjectPart[value_,indices___] := objectPartValue[value,{indices}];
objectPosition[_,{}] := {};
objectPosition[value_,{index_,rest___}] := Module[{key},
  key=Which[
    IntegerQ[index] && recordFieldsOf[value]=!=None,Key[recordFieldsOf[value][[index]]],
    MatchQ[value,Inactive[Apply][Times,_List]] && index===1,2,
    True,index];
  Prepend[objectPosition[Part[value,key],{rest}],key]
];
replaceObjectRule[value_,Rule[position_,replacement_]] := objectPosition[value,If[ListQ[position],position,{position}]]->replacement;
ReplaceObjectPart[value_,rules_List] := ReplacePart[value,replaceObjectRule[value,#]&/@rules];
ReplaceObjectPart[value_,rule_Rule] := ReplacePart[value,replaceObjectRule[value,rule]];
ObjectPart/:Set[ObjectPart[s_Symbol,positions___],value_] := (s=ReplaceObjectPart[s,{positions}->value];value);
