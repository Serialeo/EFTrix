(* Full-QCD gluon DGLAP light-ray detector on the local gluon field-strength source.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Example/QCDDetector/GluonSourceGluonDGLAP.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/QCDDetector/GluonSourceGluonDGLAP.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Example/QCDDetector/GluonSourceGluonDGLAP.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/QCDDetector/GluonSourceGluonDGLAP.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/QCDDetector/GluonSourceGluonDGLAP.wl --numerical stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/QCDDetector/GluonSourceGluonDGLAP.wl --compare stageDirectory

   Default output: GluonSourceGluonDGLAP/Stages/Order<order>/. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[QCDGluonSourceGluonDGLAPRequest, QCDGluonSourceGluonDGLAPProblem];

QCDGluonSourceGluonDGLAPRequest[order_] := QCDDetectorRequest["QCDDetector.GluonSource.GluonDGLAP.Bare", order];

QCDGluonSourceGluonDGLAPProblem[request_] := QCDGluonSourceProblem[
  request, QCDGluonDGLAPDetector, QCDGluonSourcePresentation["gluon DGLAP", "g"]
];

RunCalculationScript[QCDGluonSourceGluonDGLAPProblem, QCDGluonSourceGluonDGLAPRequest,
  $InputFileName, QCDDetectorStagePath[$InputFileName], QCDDetectorNumericalPoint];
