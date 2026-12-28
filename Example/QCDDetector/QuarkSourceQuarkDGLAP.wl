(* Full-QCD quark DGLAP light-ray detector on the conserved quark vector current.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Example/QCDDetector/QuarkSourceQuarkDGLAP.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/QCDDetector/QuarkSourceQuarkDGLAP.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Example/QCDDetector/QuarkSourceQuarkDGLAP.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/QCDDetector/QuarkSourceQuarkDGLAP.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/QCDDetector/QuarkSourceQuarkDGLAP.wl --numerical stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/QCDDetector/QuarkSourceQuarkDGLAP.wl --compare stageDirectory

   Default output: QuarkSourceQuarkDGLAP/Stages/Order<order>/. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[QCDQuarkSourceQuarkDGLAPRequest, QCDQuarkSourceQuarkDGLAPProblem];

QCDQuarkSourceQuarkDGLAPRequest[order_] := QCDDetectorRequest["QCDDetector.QuarkSource.QuarkDGLAP.Bare", order];

QCDQuarkSourceQuarkDGLAPProblem[request_] := QCDQuarkSourceProblem[
  request, QCDQuarkDGLAPDetector, QCDQuarkSourcePresentation["quark DGLAP", "q"]
];

RunCalculationScript[QCDQuarkSourceQuarkDGLAPProblem, QCDQuarkSourceQuarkDGLAPRequest,
  $InputFileName, QCDDetectorStagePath[$InputFileName], QCDDetectorNumericalPoint];
