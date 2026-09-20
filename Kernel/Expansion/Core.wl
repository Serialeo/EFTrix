(* Ordered analytic expression expansion after a completed analytic source.
   This module is intentionally downstream of Bare completion.  It performs no
   graph construction, integration, subtraction, counterterm insertion or
   renormalization.

   The first production operation is exact one-variable Taylor/Laurent SeriesAt.
   User requests are compiled once into local coordinates; execution retains a
   sparse mixed-power coefficient tree, stage history and pole/valuation ledger.
   Unsupported parameter-dependent special functions fail rather than being
   frozen as coefficients. *)

ClearAll[
  expressionExpansionFailure,
  expressionExpansionSourceTasks,
  expressionExpansionParameterEntries,
  expressionExpansionRequirementEntries,
  expressionExpansionCatalogData,
  ExpansionParameterCatalog,
  expansionScalarOrdinary,
  expansionHeadContext,
  expansionUnsupportedLocalNodes,
  expansionChartDeclarationData,
  expansionMultiChartDeclarationData,
  expansionPipelineDeclarationData,
  expansionRequestData,
  ValidateExpressionExpansionRequest,
  expansionDerivedCoordinateData,
  expansionCoordinateGraphData,
  ExpansionCoordinateGraph,
  expansionStageData,
  expansionLocalVariable,
  expansionCompileSeriesStage,
  expansionCompileSeriesSequence,
  expansionCompilePipeline,
  expansionSeriesTerms,
  expansionApplySeriesStage,
  expansionMaterializeTerms,
  expansionValuationData,
  expansionPoleLedger,
  expansionCoefficientFeynCalcCheck,
  expansionBuildStageIR,
  expansionExecuteCompiledStages,
  expansionResultData,
  expansionChartIRData,
  expansionAtlasData,
  expansionSelectChart,
  expansionHistoryRows,
  expansionPoleRows,
  expansionCoefficientFromStages,
  expansionBuildData,
  ExpandAnalyticExpression,
  ExpansionHistory,
  ExpansionPoleLedger,
  ExpansionStageExpression,
  ExpansionCoefficient,
  ExpansionChartIDs,
  ExpansionChartExpression,
  ValidateExpansionStageIR,
  ValidateExpansionChartIR,
  ValidateExpressionExpansionIR,
  ValidateExpressionExpansionAtlasIR
];

expressionExpansionFailure[tag_,data_:<||>] := Failure[tag,data];

(* Convert only scalar arithmetic wrappers needed for series. Semantic scalar
   operands such as IRTransverseRadius remain explicit atoms. *)
expansionScalarOrdinary[IRScalar[x_]] := expansionScalarOrdinary[x];
expansionScalarOrdinary[IRSum[x_List]] := Total[expansionScalarOrdinary/@x];
expansionScalarOrdinary[IRProduct[x_List]] := Times@@(expansionScalarOrdinary/@x);
expansionScalarOrdinary[IRPower[b_,e_]] :=
  expansionScalarOrdinary[b]^expansionScalarOrdinary[e];
expansionScalarOrdinary[IRExp[x_]] := Exp[expansionScalarOrdinary[x]];
expansionScalarOrdinary[IRLog[x_]] := Log[expansionScalarOrdinary[x]];
expansionScalarOrdinary[IRAbs[x_]] := Abs[expansionScalarOrdinary[x]];
expansionScalarOrdinary[IRGamma[x_]] := Gamma[expansionScalarOrdinary[x]];
expansionScalarOrdinary[IRBesselJ[n_,x_]] :=
  BesselJ[expansionScalarOrdinary[n],expansionScalarOrdinary[x]];
expansionScalarOrdinary[IRBesselK[n_,x_]] :=
  BesselK[expansionScalarOrdinary[n],expansionScalarOrdinary[x]];
expansionScalarOrdinary[x_IRKampeDeFeriet] :=
  IRKampeDeFeriet@@(expansionScalarOrdinary/@(List@@x));
expansionScalarOrdinary[x_] := x;

expansionHeadContext[head_Symbol] := Context[Unevaluated[head]];
expansionHeadContext[_] := "System`";
expansionUnsupportedLocalNodes[expression_,local_] := DeleteDuplicates@Cases[
  HoldComplete[expression],
  sub_ /;
    !AtomQ[Unevaluated[sub]] &&
    expansionHeadContext[Head[Unevaluated[sub]]] =!= "System`" &&
    Head[Unevaluated[sub]] =!= IRKampeDeFeriet &&
    !FreeQ[Unevaluated[sub],local] :> HoldForm[sub],
  Infinity
];
