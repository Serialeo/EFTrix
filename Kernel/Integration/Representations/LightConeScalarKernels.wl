(* Exact scalar coordinates for a complete cut integral in a declared null
   frame. The coordinate symbols are algebra generators, not additional
   integrations. All signed boundary values remain explicit. This adapter
   does not integrate, remove a regulator, infer a color channel, or use a
   process/graph identity to select a formula. *)
ClearAll[lightConeScalarFailure, lightConeScalarKernelData,integralPrepareLightConeFrame,
  BuildLightConeScalarKernel, ValidateLightConeScalarKernelIR, lightConeScalarStructureQ,
  ValidateLoopIntegratedCutKernelIR,
  lcPlus, lcGram, lcLoopSquare, lcLoopPair, lcLoopPlus, lcLoopMinus,
  lcLoopCut, lcFourier, lcLoopPosition, lcPositionGram, lcDen];
lightConeScalarFailure[tag_, data_:<||>] := Failure[tag,data];

integralPrepareLightConeFrame[frame_Association] := Module[{basis,space,directions,gram},
  basis=phaseSpaceLightConeBasisData[frame];If[FailureQ[basis],Return[basis]];
  space=basis["MomentumSpace"];directions=Lookup[basis,{"ProjectionDirection","ConjugateDirection"}];
  gram=Table[coefficientDomainToOrdinary[ReduceAlgebraIR[IRScalarProduct[space,a,b]]],
    {a,directions},{b,directions}];
  IntegralLightConeFrame[<|"Basis"->basis,"Gram"->gram|>]
];
integralPrepareLightConeFrame[_] := lightConeScalarFailure["DeclaredLightConeFrameRequired"];
integralRegisterContextField["LightConeFrame",integralPrepareLightConeFrame];

lightConeScalarKernelData[data_Association, frame_IntegralLightConeFrame] := Catch[Module[
  {valid,basis,space,transverseSpace,n,nb,N,integ,pars,plus,transverse,cut,
   loops,positions,variables,dim,assumptions,minus,kind,scalar,dot,pair,terms,
   encode,fail,density,sourcePhase,phaseArgument,phaseCore,active,
   reconstruction,chartChecks,record,expected,grammar},
  fail[tag_,details_:<||>] := Throw[lightConeScalarFailure[tag,details],lightConeScalarTag];
  basis=frame[[1,"Basis"]];
  {space,transverseSpace,n,nb,N}=Lookup[basis,
    {"MomentumSpace","TransverseSpace","ProjectionDirection","ConjugateDirection","Normalization"}];
  N=coefficientDomainToOrdinary[N];
  grammar=frame[[1,"Gram"]];
  assumptions=data["Assumptions"];
  If[grammar=!={{0,N},{N,0}} ||
      !TrueQ[FullSimplify[Element[N,Reals]&&N>0,Assumptions->assumptions]],
    fail["PositiveNormalizedNullFrameRequired",<|"GramMatrix"->grammar,"Normalization"->N|>]];
  integ=data["Integration"];variables=integ["Variables"];
  If[integ["DeclaredSubintegrals"]=!={} || data["RegionExpansion"]=!=None,
    fail["UnsubtractedExplicitCutIntegralRequired"]];
  If[data["ResidualConstraints"]=!={},
    fail["ResolvedCutCoordinateDomainRequired"]];
  pars=Lookup[integ,"OnShellParameterization",{}];
  plus=Lookup[pars,"PlusVariable",{}];transverse=Lookup[pars,"TransverseVariable",{}];
  cut=Lookup[pars,"OriginalMomentum",{}];
  loops=Lookup[Select[variables,#["Role"]==="Integration"&],"Variable",{}];
  If[Length[pars]=!=data["CutCount"] ||
      Length[variables]=!=2Length[pars]+Length[loops] ||
      !AllTrue[variables,MemberQ[{"Plus","Transverse","Integration"},#["Role"]]&],
    fail["CompleteUnconstrainedCutChartsRequired"]];
  If[!AllTrue[Select[variables,#["Role"]==="Plus"&],#["Domain"]==="Positive"&] ||
      !AllTrue[Select[variables,#["Role"]=!="Plus"&],#["Domain"]==="Full"&] ||
      Sort[Lookup[Select[variables,#["Role"]==="Plus"&],"Variable",{}]]=!=Sort[plus] ||
      Sort[Lookup[Select[variables,#["Role"]==="Transverse"&],"Variable",{}]]=!=Sort[transverse],
    fail["FullPositiveCutDomainsRequired"]];
  If[!AllTrue[Join[cut,transverse,loops],MatchQ[#,IRMomentum[_IRDummyMomentum,space]]&] ||
      !DuplicateFreeQ[Join[cut,transverse,loops]],fail["IndependentDeclaredMomentumCoordinatesRequired"]];
  chartChecks=Table[
    record=<|"Momentum"->p["OriginalMomentum"],"Mass"->p["Mass"],"Dimension"->p["Dimension"],
      "Plus"->p["PlusVariable"],"TransverseMomentum"->p["TransverseVariable"]|>;
    expected=phaseSpaceParameterizationData[record,basis,{},{}];
    If[p["Mass"]=!=IRScalar[0] || !SameQ[expected,p],fail["MasslessFullCutChartReconstructionFailed"]];
    True,{p,pars}];
  positions=DeleteDuplicates@Cases[{data["Expression"],data["SourceMomentumRouting"]},p_IRExternalVector:>p,Infinity];
  If[!AllTrue[positions,SameQ[#[[2]],transverseSpace] &&
      Lookup[#[[3]],"GeometricRole",None]==="Position" &&
      Lookup[#[[3]],"Domain",None]===Reals && Lookup[#[[3]],"MassDimension",None]===-1&],
    fail["RealTransversePositionDeclarationsRequired"]];
  If[Lookup[transverseSpace[[2]],"ParentSpace",None]=!=space ||
      Lookup[transverseSpace[[2]],"EuclideanNormFactor",None]=!=IRScalar[-1],
    fail["MostlyMinusEmbeddedTransverseGeometryRequired"]];
  minus[i_]:=N lcGram[i,i]/(2lcPlus[i]);
  kind[v_] := Which[SameQ[v,n],{"N",0},SameQ[v,nb],{"NBar",0},
    MemberQ[cut,v],{"Cut",First@FirstPosition[cut,v]},
    MemberQ[transverse,v],{"Transverse",First@FirstPosition[transverse,v]},
    MemberQ[loops,v],{"Loop",First@FirstPosition[loops,v]},
    MemberQ[positions,v],{"Position",First@FirstPosition[positions,v]},
    True,fail["UndeclaredScalarizationVector",<|"Vector"->v|>]];
  pair[a_,b_] := Module[{ka=kind[a],kb=kind[b],i,j,t},
    If[OrderedQ[{ka,kb}],Null,Return[pair[b,a],Module]];
    {i,j}={ka[[2]],kb[[2]]};t={ka[[1]],kb[[1]]};
    Switch[t,
      {"N","N"}|{"NBar","NBar"},0,
      {"N","NBar"},N,
      {"N","Position"}|{"NBar","Position"}|{"N","Transverse"}|{"NBar","Transverse"},0,
      {"Cut","N"},lcPlus[i],{"Cut","NBar"},minus[i],
      {"Cut","Cut"},If[i===j,0,(lcPlus[i]minus[j]+minus[i]lcPlus[j])/N-lcGram@@Sort[{i,j}]],
      {"Cut","Transverse"},-lcGram@@Sort[{i,j}],
      {"Transverse","Transverse"},-lcGram@@Sort[{i,j}],
      {"Cut","Position"},-lcFourier[j,i],
      {"Position","Transverse"},-lcFourier[i,j],
      {"Position","Position"},-lcPositionGram@@Sort[{i,j}],
      {"Loop","N"},lcLoopPlus[i],{"Loop","NBar"},lcLoopMinus[i],
      {"Loop","Loop"},If[i===j,lcLoopSquare[i],lcLoopPair@@Sort[{i,j}]],
      {"Cut","Loop"},lcLoopCut[j,i],
      {"Loop","Transverse"},lcLoopCut[i,j]-(lcPlus[j]lcLoopMinus[i]+minus[j]lcLoopPlus[i])/N,
      {"Loop","Position"},lcLoopPosition[i,j],
      _,fail["UnsupportedScalarizationPair",<|"Kinds"->t|>]]
  ];
  terms[v_] := Module[{r=Catch[lorentzVectorTerms[v,space],algebraFailureTag]},
    If[FailureQ[r],fail["CutScalarVectorDecompositionFailed",<|"Cause"->r|>]];r];
  dot[a_,b_] := Total[Flatten[Table[scalar[x[[1]]]scalar[y[[1]]]pair[x[[2]],y[[2]]],
    {x,terms[a]},{y,terms[b]}]]];
  scalar[e:IRScalar[v_]] := If[!FreeQ[v,_IRMomentum|_IRExternalVector|_IRPhaseSpacePlus],
    fail["HiddenVectorOrCoordinateInScalar"],v];
  scalar[e_IRPhaseSpacePlus] := If[MemberQ[plus,e],lcPlus[First@FirstPosition[plus,e]],
    fail["UndeclaredPlusCoordinate"]];
  scalar[IRSum[x_List]] := Total[scalar/@x];
  scalar[IRProduct[x_List]] := Times@@(scalar/@x);
  scalar[IRPower[b_,p_]] := scalar[b]^scalar[p];
  scalar[IRExp[x_]] := Exp[scalar[x]];
  scalar[IRAbs[x_]] := Abs[scalar[x]];
  scalar[IRTheta[x_]] := HeavisideTheta[scalar[x]];
  scalar[IRScalarProduct[s_,a_,b_]] := If[SameQ[s,space],dot[a,b],fail["ScalarizationSpaceMismatch"]];
  scalar[IRTensor["EikonalLinearDenominator",{}, {d_,p_,IRPolePrescription[sign_]},meta_Association]] :=
    With[{v=Factor[dot[d,p]],w=Lookup[meta,"BoundaryWidthWeight",1]},
      lcDen[v,sign,w]];
  scalar[IRTensor["EikonalScalarDenominator",{}, {p_,IRPolePrescription[sign_]},meta_Association]] :=
    With[{v=Factor[scalar[p]],w=Lookup[meta,"BoundaryWidthWeight",1]},
      lcDen[v,sign,w]];
  scalar[IRPropagatorDenominator[p_,mass_,power_Integer,IRPolePrescription[sign_]]] :=
    With[{v=Factor[dot[p,p]-scalar[mass]^2]},
      lcDen[v,sign,1]^-power];
  scalar[IRScalarPropagatorDenominator[p_,power_Integer,IRPolePrescription[sign_]]] :=
    With[{v=Factor[scalar[p]]},
      lcDen[v,sign,1]^-power];
  scalar[x:(_Integer|_Rational|_Complex)] := x;
  scalar[x_] := fail["UnsupportedCutScalarNode",<|"Node"->HoldForm[x]|>];
  density=scalar[data["Expression"]];
  sourcePhase=data["SourceMomentumRouting"];
  If[!MatchQ[sourcePhase,SourceMomentumRouting["PositionSpace",_Association]],
    fail["ExplicitPositionSpaceSourceCharacterRequired"]];
  sourcePhase=scalar[sourcePhase[[2,"FourierPhase"]]];
  phaseArgument=If[sourcePhase===1,0,If[Head[sourcePhase]===Power && sourcePhase[[1]]===E,
    sourcePhase[[2]],fail["SingleExponentialSourceCharacterRequired"]]];
  (* No branch-sensitive simplification: exp(a+b)=exp(a) exp(b) is an entire
     identity. Expand separates the additive density, whose every character
     must have exactly the same argument as the authoritative source phase. *)
  active=Join[lcPlus/@Range[Length[cut]],Flatten[Table[lcGram[i,j],{i,Length[cut]},{j,i,Length[cut]}]],
    lcLoopSquare/@Range[Length[loops]],lcLoopPlus/@Range[Length[loops]],lcLoopMinus/@Range[Length[loops]],
    Flatten[Table[lcLoopPair[i,j],{i,Length[loops]},{j,i+1,Length[loops]}]],
    Flatten[Table[lcLoopPosition[i,j],{i,Length[loops]},{j,Length[positions]}]],
    Flatten[Table[lcLoopCut[i,j],{i,Length[loops]},{j,Length[cut]}]],
    Flatten[Table[lcFourier[i,j],{i,Length[positions]},{j,Length[cut]}]]];
  encode[Exp[a_]] /; !FreeQ[a,Alternatives@@active] :=
    If[Together[Expand[a-phaseArgument]]===0,1,fail["InconsistentSourceExponentialCharacter",<|"Argument"->a|>]];
  phaseCore=Expand[density]/.e:Power[E,_]/;!FreeQ[e,Alternatives@@active]:>encode[e];
  If[phaseCore=!=0 && sourcePhase=!=1 && !FreeQ[phaseCore,_lcFourier],
    fail["UnfactoredPositionDependence"]];
  phaseCore=Together[phaseCore];
  reconstruction=Expand[(density/sourcePhase-phaseCore)/.Power[E,a_]:>Exp[Expand[a]]];
  reconstruction=FullSimplify[reconstruction,Assumptions->assumptions];
  If[reconstruction=!=0,fail["CutScalarCharacterReconstructionFailed",<|"Residual"->reconstruction|>]];
  dim=coefficientDomainToOrdinary[integ["Dimension"]];
  <|"SourceBinding"->data["SourceBinding"],"CalculationTarget"->data["CalculationTarget"],
    "Assumptions"->assumptions,"AnalyticContext"->data["AnalyticContext"],
    "SupportFactors"->integ["SupportFactors"],
    "Frame"->frame,"Dimension"->dim,
    "PlusCoordinates"->(lcPlus/@Range[Length[cut]]),
    "LoopCount"->Length[loops],"CutCount"->Length[cut],"Positions"->positions,
    "Coordinates"->active,"Expression"->density,"Character"->sourcePhase,
    "CharacterArgument"->phaseArgument,"Kernel"->phaseCore|>
],lightConeScalarTag];

BuildLightConeScalarKernel[task_IntegralTaskIR,frame_Association] := Module[{valid,data,prepared},
  valid=ValidateIntegralTaskIR[task];If[FailureQ[valid],Return[valid]];
  prepared=integralPrepareLightConeFrame[frame];If[FailureQ[prepared],Return[prepared]];
  data=lightConeScalarKernelData[integralTaskMathematicalInput[task,bareEvaluationSourceBinding[task]],prepared];
  If[FailureQ[data],data,LightConeScalarKernelIR[task[[1]],data]]];
BuildLightConeScalarKernel[___] := lightConeScalarFailure["IntegralTaskAndDeclaredNullFrameRequired"];

(* A current coordinate representation has a local contract, not an ancestor
   task to recursively validate. The constructor already proved the chart. *)
lightConeScalarStructureQ[data_Association] :=
  ContainsAll[Keys[data],{"SourceBinding","CalculationTarget","Assumptions","AnalyticContext",
    "SupportFactors","Frame","Dimension","LoopCount","CutCount","Positions",
    "Coordinates","Expression","Character","CharacterArgument","Kernel"}] &&
  AssociationQ[data["SourceBinding"]] &&
  Sort[Keys[data["SourceBinding"]]]==={"ID","Signature"} && IntegerQ[data["SourceBinding"]["Signature"]] &&
  MatchQ[data["Frame"],IntegralLightConeFrame[_Association]] &&
  AssociationQ[data["CalculationTarget"]] && bareAnalyticContextQ[data["AnalyticContext"]] &&
  IntegerQ[data["CutCount"]] && data["CutCount"]>=0 &&
  IntegerQ[data["LoopCount"]] && data["LoopCount"]>=0 &&
  AllTrue[Lookup[data,{"Positions","Coordinates","SupportFactors"}],ListQ] &&
  FreeQ[data,_Failure|_Missing|$Failed|$Aborted];

ValidateLightConeScalarKernelIR[object:LightConeScalarKernelIR[id_,data_Association]] :=
  If[lightConeScalarStructureQ[data] && id===data["SourceBinding"]["ID"] &&
      ListQ[Lookup[data,"PlusCoordinates",None]] && Length[data["PlusCoordinates"]]===data["CutCount"],
    object,lightConeScalarFailure["InvalidLightConeScalarKernelIRStructure"]];
ValidateLightConeScalarKernelIR[_] := lightConeScalarFailure["InvalidLightConeScalarKernelIR"];

ValidateLoopIntegratedCutKernelIR[object:LoopIntegratedCutKernelIR[id_,data_Association]] :=
  If[lightConeScalarStructureQ[data] && id===data["SourceBinding"]["ID"] &&
      data["CutCount"]===1 && data["LoopCount"]===0 &&
      data["Expression"]===data["Kernel"] data["Character"],
    object,lightConeScalarFailure["InvalidLoopIntegratedCutKernelIRStructure"]];
ValidateLoopIntegratedCutKernelIR[_] := lightConeScalarFailure["InvalidLoopIntegratedCutKernelIR"];

integralPipelineContract[BuildLightConeScalarKernel] = {{IntegralTaskIR,Association},LightConeScalarKernelIR,1};

integralPipelineApply[BuildLightConeScalarKernel,input_Association,args_List,_Association] :=
  Module[{data,frame=integralPrepareLightConeFrame[First[args]]},
    If[FailureQ[frame],Return[frame]];data=lightConeScalarKernelData[input,frame];
    If[FailureQ[data],data,LightConeScalarKernelIR[input["SourceBinding"]["ID"],data]]];
