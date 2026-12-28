(* Full-QCD bilinear BFKL light-ray detector on the conserved quark vector current.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Example/QCDDetector/QuarkSourceBFKL2.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/QCDDetector/QuarkSourceBFKL2.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Example/QCDDetector/QuarkSourceBFKL2.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/QCDDetector/QuarkSourceBFKL2.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/QCDDetector/QuarkSourceBFKL2.wl --numerical stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/QCDDetector/QuarkSourceBFKL2.wl --compare stageDirectory

   Default output: QuarkSourceBFKL2/Stages/Order<order>/. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[QCDQuarkSourceBFKL2Request, QCDQuarkSourceBFKL2Problem];

QCDQuarkSourceBFKL2Request[order_] := QCDDetectorRequest["QCDDetector.QuarkSource.BFKL2.Bare", order];

QCDQuarkSourceBFKL2Problem[request_] := QCDQuarkSourceProblem[
  request, QCDBFKL2Detector, QCDQuarkSourcePresentation["bilinear BFKL", "B"]
];

RunCalculationScript[QCDQuarkSourceBFKL2Problem, QCDQuarkSourceBFKL2Request,
  $InputFileName, QCDDetectorStagePath[$InputFileName], QCDDetectorNumericalPoint];
