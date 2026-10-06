(* The single physical-to-mathematical boundary, at the end of 02. *)
ClearAll[integralTaskFromContract];
integralTaskFromContract[OnShellPhaseSpaceIR[id_,data_Association],problemID_,request_Association] :=
  MathematicalIntegral[{"MathematicalIntegral",Hash[{problemID,id},"SHA256"]},physicalCompileIntegral[data,request]];
