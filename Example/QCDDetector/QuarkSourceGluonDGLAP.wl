(* Full-QCD gluon DGLAP light-ray detector on the conserved quark vector current.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Example/QCDDetector/QuarkSourceGluonDGLAP.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/QCDDetector/QuarkSourceGluonDGLAP.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Example/QCDDetector/QuarkSourceGluonDGLAP.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/QCDDetector/QuarkSourceGluonDGLAP.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/QCDDetector/QuarkSourceGluonDGLAP.wl --numerical stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/QCDDetector/QuarkSourceGluonDGLAP.wl --compare stageDirectory

   Default output: QuarkSourceGluonDGLAP/Stages/Order<order>/. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[QCDQuarkSourceGluonDGLAPRequest, QCDQuarkSourceGluonDGLAPProblem];

QCDQuarkSourceGluonDGLAPRequest[order_] := QCDDetectorRequest["QCDDetector.QuarkSource.GluonDGLAP.Bare", order];

QCDQuarkSourceGluonDGLAPProblem[request_] := QCDQuarkSourceProblem[
  request, QCDGluonDGLAPDetector, QCDQuarkSourcePresentation["gluon DGLAP", "g"]
];

RunCalculationScript[QCDQuarkSourceGluonDGLAPProblem, QCDQuarkSourceGluonDGLAPRequest,
  $InputFileName, QCDDetectorStagePath[$InputFileName], QCDDetectorNumericalPoint];
