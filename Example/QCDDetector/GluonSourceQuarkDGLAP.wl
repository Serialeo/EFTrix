(* Full-QCD quark DGLAP light-ray detector on the local gluon field-strength source.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Example/QCDDetector/GluonSourceQuarkDGLAP.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/QCDDetector/GluonSourceQuarkDGLAP.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Example/QCDDetector/GluonSourceQuarkDGLAP.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/QCDDetector/GluonSourceQuarkDGLAP.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/QCDDetector/GluonSourceQuarkDGLAP.wl --numerical stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/QCDDetector/GluonSourceQuarkDGLAP.wl --compare stageDirectory

   Default output: GluonSourceQuarkDGLAP/Stages/Order<order>/. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[QCDGluonSourceQuarkDGLAPRequest, QCDGluonSourceQuarkDGLAPProblem];

QCDGluonSourceQuarkDGLAPRequest[order_] := QCDDetectorRequest["QCDDetector.GluonSource.QuarkDGLAP.Bare", order];

QCDGluonSourceQuarkDGLAPProblem[request_] := QCDGluonSourceProblem[
  request, QCDQuarkDGLAPDetector, QCDGluonSourcePresentation["quark DGLAP", "q"]
];

RunCalculationScript[QCDGluonSourceQuarkDGLAPProblem, QCDGluonSourceQuarkDGLAPRequest,
  $InputFileName, QCDDetectorStagePath[$InputFileName], QCDDetectorNumericalPoint];
