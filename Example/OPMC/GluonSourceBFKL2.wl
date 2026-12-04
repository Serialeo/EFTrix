(* OPMC bilinear BFKL detector on the gluon current-soft source.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Example/OPMC/GluonSourceBFKL2.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/OPMC/GluonSourceBFKL2.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Example/OPMC/GluonSourceBFKL2.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/OPMC/GluonSourceBFKL2.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/OPMC/GluonSourceBFKL2.wl --numerical stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/OPMC/GluonSourceBFKL2.wl --compare stageDirectory

   Default output: GluonSourceBFKL2/Stages/Order<order>/. The analytic goal ends at 06.
   --numerical starts or continues the numerical integration 07, which needs 02
   alone; --compare writes the comparison 08 of 06 with 07. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[OPMCGluonSourceBFKL2Request, OPMCGluonSourceBFKL2Problem];

OPMCGluonSourceBFKL2Request[order_] := OPMCRequest["OPMC.GluonSource.BFKL2.Bare", order];

OPMCGluonSourceBFKL2Problem[request_] := OPMCGluonProblem[
  request, OPMCBFKL2Detector, OPMCGluonSourcePresentation["BFKL2"]
];

RunExample[OPMCGluonSourceBFKL2Problem, OPMCGluonSourceBFKL2Request,
  $InputFileName, FileNameJoin[{DirectoryName[$InputFileName], "GluonSourceBFKL2"}], OPMCNumericalPoint];
