(* Full-QCD bilinear BFKL light-ray detector on the local gluon field-strength source.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Example/QCDDetector/GluonSourceBFKL2.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/QCDDetector/GluonSourceBFKL2.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Example/QCDDetector/GluonSourceBFKL2.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/QCDDetector/GluonSourceBFKL2.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/QCDDetector/GluonSourceBFKL2.wl --numerical stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/QCDDetector/GluonSourceBFKL2.wl --compare stageDirectory

   Default output: GluonSourceBFKL2/Stages/Order<order>/. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[QCDGluonSourceBFKL2Request, QCDGluonSourceBFKL2Problem];

QCDGluonSourceBFKL2Request[order_] := QCDDetectorRequest["QCDDetector.GluonSource.BFKL2.Bare", order];

QCDGluonSourceBFKL2Problem[request_] := QCDGluonSourceProblem[
  request, QCDBFKL2Detector, QCDGluonSourcePresentation["bilinear BFKL", "B"]
];

RunCalculationScript[QCDGluonSourceBFKL2Problem, QCDGluonSourceBFKL2Request,
  $InputFileName, QCDDetectorStagePath[$InputFileName], QCDDetectorNumericalPoint];
