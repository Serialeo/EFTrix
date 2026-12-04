(* OPMC bilinear BFKL detector on the quark current-soft source.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Example/OPMC/QuarkSourceBFKL2.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/OPMC/QuarkSourceBFKL2.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Example/OPMC/QuarkSourceBFKL2.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/OPMC/QuarkSourceBFKL2.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/OPMC/QuarkSourceBFKL2.wl --numerical stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/OPMC/QuarkSourceBFKL2.wl --compare stageDirectory

   Default output: QuarkSourceBFKL2/Stages/Order<order>/. The analytic goal ends at 06.
   --numerical starts or continues the numerical integration 07, which needs 02
   alone; --compare writes the comparison 08 of 06 with 07. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[OPMCQuarkSourceBFKL2Request, OPMCQuarkSourceBFKL2Problem, OPMCQuarkSourceBFKL2Presentation];

OPMCQuarkSourceBFKL2Request[order_] := OPMCRequest["OPMC.QuarkSource.BFKL2.Bare", order];

OPMCQuarkSourceBFKL2Presentation = <|
  "Name" -> "OPMC bilinear BFKL current-soft joint matrix element",
  "TeX" -> "G_B",
  "Description" -> "Colour-averaged vacuum matrix element of the beam-factorized current-soft operator and its conjugate, weighted by the impact-parameter BFKL detector.",
  "Definitions" -> {
    "O=\\bar\\xi_{\\bar n} W_{\\bar n} Y_{\\bar n}^{\\dagger} Y_n",
    "G_B=\\frac{1}{N_c}\\operatorname{Tr}_c\\langle 0|\\bar T\\, O^{\\dagger}\\,\\widetilde D_B\\,T\\,O|0\\rangle"
  }
|>;

OPMCQuarkSourceBFKL2Problem[request_] := OPMCProblem[
  request, OPMCBFKL2Detector, OPMCQuarkSourceBFKL2Presentation
];

RunExample[OPMCQuarkSourceBFKL2Problem, OPMCQuarkSourceBFKL2Request,
  $InputFileName, FileNameJoin[{DirectoryName[$InputFileName], "QuarkSourceBFKL2"}], OPMCNumericalPoint];
