(* FeynCalc interchange, not an integral or expansion backend.
   Only atomic identities are renamed. Mathematical operations and scalar
   parameter dependence remain explicit. The inverse reads the supplied FC
   tree; it never returns a stored source expression. *)
ClearAll[fcBridgeFail,fcBridgeCheck,fcBridgeLoad,fcBridgeHead,fcBridgeRoot,
  fcBridgeDimension,fcBridgeIndexKind,fcBridgeCoordinateQ,fcBridgeScalarHeadQ,
  fcBridgeScalarQ,fcBridgeNCSpaces,fcBridgeProduct,fcBridgeNormal,
  fcBridgeTensorNormal,fcBridgeBoundary,fcBridgeCanonical,fcBridgeEncode,
  fcBridgeDecode,fcBridgeEquivalentQ,FeynCalcExpressionData,
  ToFeynCalcExpression,FromFeynCalcExpression,ValidateFeynCalcRoundTrip];

fcBridgeFail[tag_,data_:<||>] := Throw[Failure[tag,data],fcBridgeTag];
fcBridgeCheck[x_] := Module[{f=FirstCase[x,_Failure,None,{0,Infinity}]},
  If[FailureQ[f],Throw[f,fcBridgeTag]];
  If[!FreeQ[x,$Failed|$Aborted|Indeterminate|ComplexInfinity|_Missing],
    fcBridgeFail["IncompleteFeynCalcBridgeInput"]]; x];
fcBridgeLoad[] := Module[{loaded},
  If[Length[Names["FeynCalc`$FeynCalcVersion"]]>0 &&
      StringQ[Symbol["FeynCalc`$FeynCalcVersion"]],Return[True]];
  loaded=Block[{$ContextPath=$ContextPath,$PrePrint=$PrePrint,
      Global`$FeynCalcStartupMessages=False,FeynCalc`$FeynCalcStartupMessages=False},
    Check[Needs["FeynCalc`"],$Failed]];
  If[loaded===$Failed || !StringQ[Symbol["FeynCalc`$FeynCalcVersion"]],
    fcBridgeFail["FeynCalcUnavailable"]]; True
];
fcBridgeHead[name_String] := Symbol["FeynCalc`"<>name];

fcBridgeRoot[s_IRAlgebraSpace] := Module[{p=Lookup[s[[2]],"ParentSpace",None]},
  If[p===None,s,If[MatchQ[p,_IRAlgebraSpace],fcBridgeRoot[p],
    fcBridgeFail["InvalidEmbeddedAlgebraSpace",<|"Space"->s|>]]]];
fcBridgeRoot[x_] := fcBridgeFail["ExplicitAlgebraSpaceRequired",<|"Space"->x|>];
fcBridgeDimension[s_IRAlgebraSpace] := Module[
  {d=Lookup[s[[2]],"FeynCalcDimension",Lookup[s[[2]],"Dimension",None]]},
  If[d===None,fcBridgeFail["DeclaredFeynCalcDimensionRequired",<|"Space"->s|>]];
  Replace[d,IRScalar[x_]:>x]
];
fcBridgeIndexKind[s_IRAlgebraSpace] := Module[{m=Lookup[s[[2]],"FeynCalcIndexMap",None]},
  If[Lookup[s[[2]],"IndexConvention",None]=!="ComponentLabels",
    fcBridgeFail["FeynCalcComponentIndexConventionRequired",<|"Space"->s|>]];
  Switch[m,
    FeynCalcIndexMap[FeynCalcHead["LorentzIndex"],"IdentityAndDimension"],"LorentzIndex",
    FeynCalcIndexMap[FeynCalcHead["SUNFIndex"],"IdentityOnly"],"SUNFIndex",
    FeynCalcIndexMap[FeynCalcHead["SUNIndex"],"IdentityOnly"],"SUNIndex",
    FeynCalcIndexMap[FeynCalcHead["DiracIndex"],"IdentityOnly"],"DiracIndex",
    _,fcBridgeFail["UnsupportedFeynCalcIndexSpace",<|"Space"->s|>]]];

(* Independent coordinate atoms, not arbitrary functions frozen as constants. *)
fcBridgeCoordinateQ[_IRPhaseSpacePlus|_IRRadialCoordinate] := True;
fcBridgeCoordinateQ[x_] := MemberQ[
  {lcPlus,lcGram,lcLoopSquare,lcLoopPair,lcLoopPlus,lcLoopMinus,lcLoopCut,
   lcFourier,lcLoopPosition,lcPositionGram},Head[x]] &&
  Length[x]>0 && AllTrue[List@@x,IntegerQ];
fcBridgeScalarHeadQ[h_] := MemberQ[
    {Plus,Times,Power,Exp,Log,Abs,Re,Im,Conjugate,Gamma,Beta,PolyGamma,
     Pochhammer,Factorial,
     Sin,Cos,Tan,Cot,Sec,Csc,Sinh,Cosh,Tanh,Coth,Sech,Csch,
     ArcSin,ArcCos,ArcTan,ArcCot,ArcSec,ArcCsc,
     ArcSinh,ArcCosh,ArcTanh,ArcCoth,ArcSech,ArcCsch,
     BesselJ,BesselY,BesselI,BesselK,Hypergeometric2F1,HypergeometricPFQ,
     Hypergeometric0F1,Hypergeometric1F1,HypergeometricU,MeijerG,PolyLog,Zeta,
     HeavisideTheta,DiracDelta,Sign,Piecewise,ConditionalExpression,
     Equal,Unequal,Less,LessEqual,Greater,GreaterEqual,And,Or,Not,Element,List},h
  ] || MatchQ[Unevaluated[h],_Derivative] || MatchQ[Head[Unevaluated[h]],_Derivative];
fcBridgeScalarQ[x:(_IRScalarProduct|_IRScalarPropagatorDenominator|_IBPIntegralIR)] := True;
fcBridgeScalarQ[x_?fcBridgeCoordinateQ] := True;
fcBridgeScalarQ[x_?NumberQ] := True;
fcBridgeScalarQ[_Symbol] := True;
fcBridgeScalarQ[x_] := (fcBridgeScalarHeadQ[Head[x]] || Head[x]===IRKampeDeFeriet) &&
  AllTrue[List@@x,fcBridgeScalarQ];
fcBridgeNCSpaces[IRNCProduct[s_,_]] := {s};
fcBridgeNCSpaces[t:IRTensor[_,_,_,d_Association]] := Module[
  {role=Lookup[d,"AlgebraRole",None],space=algebraTensorSpace[t],kind},
  kind=Lookup[space[[2]],"AlgebraKind",None];
  Which[
    kind==="Clifford" && MemberQ[{"Gamma","Slash","DefinedAlgebraElement"},role],
      {space},
    kind==="LieColor" && MemberQ[{"LieGenerator","LieGeneratorChain"},role],
      {space},
    True,
      {}
  ]
];
fcBridgeNCSpaces[x_Plus] := DeleteDuplicates@Flatten[fcBridgeNCSpaces/@(List@@x),1];
fcBridgeNCSpaces[_] := {};
fcBridgeProduct[x_List] := Module[{spaces=Flatten[fcBridgeNCSpaces/@x,1],r,factors,den,rest,groups},
  If[!DuplicateFreeQ[spaces],fcBridgeFail["UnorderedNoncommutativeProduct"]];
  r=Times@@x;
  factors=If[Head[r]===Times,List@@r,{r}];
  factors=Replace[factors,Power[b_IRScalarPropagatorDenominator,e_Integer]:>
    fcBridgeBoundary[b[[1]],e b[[2]],b[[3,1]]],{1}];
  den=Cases[factors,_IRScalarPropagatorDenominator];
  rest=DeleteCases[factors,_IRScalarPropagatorDenominator];
  groups=GatherBy[den,{#[[1]],#[[3]]}&];
  Times@@Join[rest,Map[Function[g,
    fcBridgeBoundary[g[[1,1]],Total[g[[All,2]]],g[[1,3,1]]]],groups]]
];

(* Boundary widths are positive numbers fixed by the source path. The exact
   scaling d+i s w 0 = w (d/w+i s 0) retains both prescription and power. *)
fcBridgeBoundary[base_,n_Integer,sign_Integer,width_:1] := Module[{b=fcBridgeNormal[base]},
  If[!MemberQ[{-1,0,1},sign],fcBridgeFail["InvalidCausalSign"]];
  If[!TrueQ[NumberQ[width]&&width>0],
    fcBridgeFail["PositiveExplicitBoundaryWidthRequired",<|"Width"->width|>]];
  If[!fcBridgeScalarQ[b],fcBridgeFail["NonScalarPropagatorBase"]];
  If[n===0,1,If[sign===0,b^-n,width^-n IRScalarPropagatorDenominator[b/width,n,IRPolePrescription[sign]]]]
];

(* A backend-local canonical grammar. It expands definitions/bilinearity,
   not regulator series, integrals, or renormalization. No cache is used. *)
fcBridgeNormal[IRScalar[x_]] := Module[{r=fcBridgeNormal[x]},
  If[!fcBridgeScalarQ[r],fcBridgeFail["NonScalarInsideScalarCoefficient"]];r];
fcBridgeNormal[IRSum[x_List]] := Total[fcBridgeNormal/@x];
fcBridgeNormal[IRProduct[x_List]] := fcBridgeProduct[fcBridgeNormal/@x];
fcBridgeNormal[x_Plus] := Total[fcBridgeNormal/@(List@@x)];
fcBridgeNormal[x_Times] := fcBridgeProduct[fcBridgeNormal/@(List@@x)];
ClearAll[fcBridgePower,fcBridgeVectorNormal];
fcBridgePower[b_Times,e_Integer] := Times@@(fcBridgePower[#,e]&/@(List@@b));
fcBridgePower[b_,e_] := Which[
  !fcBridgeScalarQ[e],fcBridgeFail["NonScalarExponent"],
  MatchQ[b,_IRScalarPropagatorDenominator] && IntegerQ[e],
    fcBridgeBoundary[b[[1]],e b[[2]],b[[3,1]]],
  True,b^e];
fcBridgeVectorNormal[v_,s_] := Module[{rows},
  rows=fcBridgeCheck[Catch[lorentzVectorTerms[v,fcBridgeRoot[s]],algebraFailureTag]];
  canonicalizeIRSum[(canonicalizeIRProduct[{IRScalar[fcBridgeNormal[#[[1]]]],#[[2]]}]&)/@rows]];
fcBridgeNormal[IRPower[b_,e_]] := fcBridgePower[fcBridgeNormal[b],fcBridgeNormal[e]];
fcBridgeNormal[x_Power] := fcBridgePower[fcBridgeNormal[x[[1]]],fcBridgeNormal[x[[2]]]];
fcBridgeNormal[IRExp[x_]] := Exp[fcBridgeNormal[x]];
fcBridgeNormal[IRLog[x_]] := Log[fcBridgeNormal[x]];
fcBridgeNormal[IRAbs[x_]] := Abs[fcBridgeNormal[x]];
fcBridgeNormal[IRTheta[x_]] := HeavisideTheta[fcBridgeNormal[x]];
fcBridgeNormal[IRDelta[x_]] := DiracDelta[fcBridgeNormal[x]];
fcBridgeNormal[IRGamma[x_]] := Gamma[fcBridgeNormal[x]];
fcBridgeNormal[IRBesselJ[n_,x_]] := BesselJ[fcBridgeNormal[n],fcBridgeNormal[x]];
fcBridgeNormal[IRBesselK[n_,x_]] := BesselK[fcBridgeNormal[n],fcBridgeNormal[x]];
fcBridgeNormal[p_IRScalarParameter] := fcBridgeNormal[fcBridgeCheck[IRScalarParameterExpression[p]]];
fcBridgeNormal[i:IRIndex[_,s_IRAlgebraSpace,_,_]] :=
  (fcBridgeIndexKind[s];i);
fcBridgeNormal[v:(_IRMomentum|_IRExternalVector)] := v;
fcBridgeNormal[IRPositionDifference[a_,b_]] :=
  IRSum[{fcBridgeNormal[a],IRProduct[{IRScalar[-1],fcBridgeNormal[b]}]}];
fcBridgeNormal[IRScalarProduct[s_IRAlgebraSpace,a_,b_]] := Module[{root,r,factor},
  root=fcBridgeRoot[s];
  If[fcBridgeIndexKind[root]=!="LorentzIndex",fcBridgeFail["LorentzianPairSpaceRequired"]];
  r=Catch[lorentzScalarProduct[root,a,b],algebraFailureTag];fcBridgeCheck[r];
  factor=If[
    SameQ[root,s],
    1,
    Replace[Lookup[s[[2]],"EuclideanNormFactor",None],IRScalar[x_]:>x]
  ];
  If[!MemberQ[{-1,1},factor],
    fcBridgeFail["DeclaredEmbeddedMetricConventionRequired",<|"Space"->s|>]];
  r=If[MatchQ[r,IRScalarProduct[_,_,_]],r,fcBridgeNormal[r]];
  If[factor===1,r,fcBridgeNormal[IRProduct[{IRScalar[factor],r}]]]
];
fcBridgeNormal[IRTransverseRadius[v_,s_IRAlgebraSpace]] := Module[{factor},
  factor=Replace[Lookup[s[[2]],"EuclideanNormFactor",None],IRScalar[x_]:>x];
  If[!MemberQ[{-1,1},factor],fcBridgeFail["DeclaredTransverseNormConventionRequired"]];
  Sqrt[fcBridgeNormal[IRScalarProduct[s,v,v]]]
];
fcBridgeNormal[IRScalarPropagatorDenominator[b_,n_Integer,IRPolePrescription[s_Integer]]] :=
  fcBridgeBoundary[b,n,s];
fcBridgeNormal[lcDen[b_,s_Integer,w_]] := fcBridgeBoundary[b,-1,s,w];
fcBridgeNormal[t_IRTensor] := fcBridgeTensorNormal[t];
fcBridgeNormal[IRMatrixElement[s_,ii_List,b_]] :=
  IRMatrixElement[s,fcBridgeNormal/@ii,fcBridgeNormal[b]];
fcBridgeNormal[IRTrace[s_,b_]] := IRTrace[s,fcBridgeNormal[b]];
fcBridgeNormal[IRNCProduct[s_,xx_List]] := Module[{x=fcBridgeNormal/@xx},
  Which[x==={},1,Length[x]===1,First[x],True,IRNCProduct[s,x]]];
fcBridgeNormal[x_IBPIntegralIR] := fcBridgeCheck[ValidateIBPIntegralIR[x]];
fcBridgeNormal[x_IRKampeDeFeriet] := Module[{a=List@@x},
  If[Length[a]=!=8||!AllTrue[Take[a,6],ListQ],fcBridgeFail["InvalidKampeDeFerietSignature"]];
  a=fcBridgeNormal/@a;
  If[!AllTrue[a,fcBridgeScalarQ],fcBridgeFail["NonScalarSpecialFunctionArgument"]];
  IRKampeDeFeriet@@a];
fcBridgeNormal[x_?fcBridgeCoordinateQ] := x;
fcBridgeNormal[x_?NumberQ] := x;
fcBridgeNormal[x_Symbol] := (fcBridgeCheck[x];x);
fcBridgeNormal[x_] /; fcBridgeScalarHeadQ[Head[x]] := Module[{parts=fcBridgeNormal/@(List@@x)},
  If[Head[x]=!=List && !AllTrue[parts,fcBridgeScalarQ],fcBridgeFail["NonScalarSpecialFunctionArgument"]];
  Head[x]@@parts];
fcBridgeNormal[x_] := fcBridgeFail["UnsupportedFeynCalcExpressionNode",<|"Node"->HoldForm[x]|>];

fcBridgeTensorNormal[t:IRTensor[_,ii_List,args_List,d_Association]] := Module[
  {role=Lookup[d,"AlgebraRole",None],s=algebraTensorSpace[t],i,a,g,ends,b,terms},
  i=fcBridgeNormal/@ii;
  Switch[role,
    "Metric",If[Length[i]=!=2,fcBridgeFail["MetricArity"]];
      algebraMetricTensor[s,Sequence@@Sort[i]],
    "VectorComponent",If[Length[i]=!=1||Length[args]=!=1,fcBridgeFail["VectorComponentArity"]];
      algebraVectorTensor[s,fcBridgeVectorNormal[First[args],s],First[i]],
    "IdentityTensor",If[Length[i]=!=2,fcBridgeFail["IdentityArity"]];
      algebraIdentityTensor[s,Sequence@@If[Lookup[s[[2]],"Representation",None]==="Adjoint",Sort[i],i]],
    "LieGenerator",g=Catch[colorGeneratorData[t],algebraFailureTag];fcBridgeCheck[g];
      colorGeneratorTensor[g["Space"],g["AdjointSpace"],fcBridgeNormal[g["Adjoint"]],
        fcBridgeNormal[g["Left"]],fcBridgeNormal[g["Right"]]],
    "LieGeneratorChain",fcBridgeNormal[fcBridgeCheck[Catch[colorExpandGeneratorChain[t],algebraFailureTag]]],
    "StructureConstant",If[Length[i]=!=3,fcBridgeFail["StructureConstantArity"]];
      If[!DuplicateFreeQ[i],0,Signature[Ordering[i]] IRTensor["StructureConstant",Sort[i],{},
        <|"AlgebraRole"->"StructureConstant","AlgebraSpace"->s,"AlternatingSlots"->{1,2,3}|>]],
    "Slash"|"Gamma"|"DefinedAlgebraElement",
      fcBridgeCheck[Catch[cliffordSpaceData[s],algebraFailureTag]];
      ends=fcBridgeCheck[Catch[diracMatrixEndpoints[t,s],algebraFailureTag]];
      b=Switch[role,
        "Slash",a=Lookup[d,"VectorArgument",None];
          If[!IntegerQ[a]||!TrueQ[1<=a<=Length[args]],fcBridgeFail["SlashSlot"]];cliffordSlash[s,fcBridgeVectorNormal[args[[a]],s[[2,"VectorSpace"]]]],
        "Gamma",a=Lookup[d,"VectorIndexSlot",None];
          If[!IntegerQ[a]||!TrueQ[1<=a<=Length[i]],fcBridgeFail["GammaSlot"]];cliffordGamma[s,i[[a]]],
        "DefinedAlgebraElement",fcBridgeNormal[fcBridgeCheck[
          Catch[diracPrepareExpression[t[[4,"Definition"]],{t}],algebraFailureTag]]]];
      If[ends==={},b,IRMatrixElement[s,fcBridgeNormal/@ends,b]],
    "LinearDenominator",If[Length[args]=!=3||!MatchQ[Last[args],_IRPolePrescription],fcBridgeFail["LinearDenominatorArity"]];
      fcBridgeBoundary[IRScalarProduct[Lookup[d,"TensorSpace",Lookup[d,"Space",None]],args[[1]],args[[2]]],
        -1,args[[3,1]],Lookup[d,"BoundaryWidthWeight",1]],
    "ScalarDenominator",If[Length[args]=!=2||!MatchQ[Last[args],_IRPolePrescription],fcBridgeFail["ScalarDenominatorArity"]];
      fcBridgeBoundary[First[args],-1,args[[2,1]],Lookup[d,"BoundaryWidthWeight",1]],
    "PolarizationProjector",
      g=fcBridgeCheck[Catch[lorentzPolarizationProjectorData[t],algebraFailureTag]];
      terms=Catch[lorentzPolarizationProjectorTerms[g],algebraFailureTag];fcBridgeCheck[terms];
      Total[Map[Function[row,
        fcBridgeNormal[IRProduct[{
          row["Coefficient"],
          If[row["Kind"]==="Metric",
            algebraMetricTensor[s,Sequence@@ii],
            IRProduct[{
              algebraVectorTensor[s,row["Left"],ii[[1]]],
              algebraVectorTensor[s,row["Right"],ii[[2]]]
            }]
          ]
        }]]
      ],terms]],
    _,fcBridgeFail["UnsupportedFeynCalcTensorRole",<|"Role"->role,"Tensor"->HoldForm[t]|>]]
];

ClearAll[fcBridgeVectorRoot];
fcBridgeVectorRoot[x_] := Module[{walk,spaces={},roots},
  walk[v:(_IRMomentum|_IRExternalVector)] := AppendTo[spaces,v[[2]]];
  walk[IRSum[a_List]] := Scan[walk,a];
  walk[IRProduct[a_List]] := Scan[walk,Select[a,lorentzVectorQ]];
  walk[IRPositionDifference[a_,b_]] := (walk[a];walk[b]);
  walk[_] := Null; walk[x];roots=DeleteDuplicates[fcBridgeRoot/@spaces];
  If[Length[roots]=!=1,fcBridgeFail["UniqueVectorSpaceRequired",<|"Vector"->HoldForm[x]|>]];First[roots]];
fcBridgeNormal[IRPropagatorDenominator[p_,m_,n_Integer,IRPolePrescription[s_Integer]]] :=
  fcBridgeBoundary[IRSum[{IRScalarProduct[fcBridgeVectorRoot[p],p,p],
    IRProduct[{IRScalar[-1],IRPower[m,2]}]}],n,s];

fcBridgeCanonical[x_] := fcBridgeCheck[fcBridgeNormal[x]];

fcBridgeEncode[source_] := Module[{enc,vec,idx,pair,word,bindings={},spaces={},
    atomic=<||>,intern,register,body,fc,prefix},
  prefix=IntegerString[Abs[Hash[HoldComplete[source],"SHA256"]],36];
  intern[value_,kind_] := Module[{key={kind,value},symbol,count},
    If[KeyExistsQ[atomic,key],Return[atomic[key]]];
    count=Count[bindings,{_,kind,_}]+1;
    symbol=Symbol[
      "EFTrix`FeynCalcSymbols`"<>kind<>"$"<>prefix<>"$"<>ToString[count]
    ];
    AssociateTo[atomic,key->symbol];AppendTo[bindings,{symbol,kind,value}];symbol];
  register[s_] := (If[!MemberQ[spaces,s],AppendTo[spaces,s]];s);
  idx[i_IRIndex] := Module[{s=i[[2]],kind,label},
    register[s];kind=fcBridgeIndexKind[s];
    If[kind==="LorentzIndex" && fcBridgeRoot[s]=!=s,
      fcBridgeFail["EmbeddedTensorNeedsExplicitProjector",<|"Space"->s|>]];
    label=intern[i,"index"];
    If[kind==="LorentzIndex",fcBridgeHead[kind][label,fcBridgeDimension[s]],fcBridgeHead[kind][label]]];
  vec[x_,s_] := Module[{ts,label,root=fcBridgeRoot[s]},
    register[root]; ts=fcBridgeCheck[Catch[lorentzVectorTerms[x,root],algebraFailureTag]];
    fcBridgeHead["Momentum"][Total[Map[Function[row,label=intern[row[[2]],"vector"];
      enc[fcBridgeNormal[row[[1]]]] label],ts]],fcBridgeDimension[root]]];
  pair[s_,a_,b_] := fcBridgeHead["Pair"][vec[a,s],vec[b,s]];
  word[s_,xs_List] := Module[{out=enc/@xs},register[s];
    If[out==={},1,If[Length[out]===1,First[out],Dot@@out]]];
  enc[x_?NumberQ] := x;
  enc[x_Symbol] := x;
  enc[i_IRIndex] := idx[i];
  enc[v:(_IRMomentum|_IRExternalVector)] := vec[v,v[[2]]];
  enc[IRScalarProduct[s_,a_,b_]] := pair[s,a,b];
  enc[IRMatrixElement[s_,ii_List,b_]] := (register[s];
    If[Length[ii]=!=2,fcBridgeFail["DiracMatrixEndpointArity"]];
    fcBridgeHead["DiracChain"][enc[b],Sequence@@(idx/@ii)]);
  enc[IRNCProduct[s_,xs_List]] := word[s,xs];
  enc[IRTrace[s_,b_]] := (register[s];Switch[Lookup[s[[2]],"AlgebraKind",None],
    "Clifford",fcBridgeHead["DiracTrace"][enc[b]],
    "LieColor",fcBridgeHead["SUNTrace"][enc[b]],_,fcBridgeFail["UnsupportedTraceSpace"]]);
  enc[t:IRTensor[_,ii_List,args_List,d_Association]] := Module[{s=algebraTensorSpace[t],role=algebraTensorRole[t],g},
    register[s];Switch[role,
      "Metric",fcBridgeHead["Pair"]@@(idx/@ii),
      "VectorComponent",fcBridgeHead["Pair"][idx[First[ii]],vec[First[args],s]],
      "IdentityTensor",Switch[fcBridgeIndexKind[s],
        "SUNFIndex",fcBridgeHead["SUNFDelta"]@@(idx/@ii),
        "SUNIndex",fcBridgeHead["SUNDelta"]@@(idx/@ii),
        "DiracIndex",fcBridgeHead["DiracChain"][1,Sequence@@(idx/@ii)],
        _,fcBridgeFail["UnsupportedIdentitySpace"]],
      "LieGenerator",g=colorGeneratorData[t];
        fcBridgeHead["SUNTF"][{idx[g["Adjoint"]]},idx[g["Left"]],idx[g["Right"]]],
      "StructureConstant",fcBridgeHead["SUNF"]@@(idx/@ii),
      "Slash",fcBridgeHead["DiracGamma"][vec[First[args],s[[2,"VectorSpace"]]],
        fcBridgeDimension[s[[2,"VectorSpace"]]]],
      "Gamma",fcBridgeHead["DiracGamma"][idx[First[ii]],fcBridgeDimension[s[[2,"VectorSpace"]]]],
      _,fcBridgeFail["UnsupportedCanonicalTensor"]]];
  enc[IRScalarPropagatorDenominator[b_,n_,IRPolePrescription[s_]]] :=
    fcBridgeHead["FeynAmpDenominator"][fcBridgeHead["GenericPropagatorDenominator"][enc[b],{n,s}]];
  enc[x_IBPIntegralIR] := fcBridgeHead["GLI"][x[[1]],x[[2]]];
  enc[x_?fcBridgeCoordinateQ] := intern[x,"coordinate"];
  enc[x_IRKampeDeFeriet] := IRKampeDeFeriet@@(enc/@(List@@x));
  enc[x_] /; fcBridgeScalarHeadQ[Head[x]] := Head[x]@@(enc/@(List@@x));
  enc[x_] := fcBridgeFail["UnsupportedCanonicalFeynCalcNode",<|"Node"->HoldForm[x]|>];
  body=enc[source];fcBridgeCheck[body];
  fc=Check[fcBridgeHead["FCI"][body],$Failed];fcBridgeCheck[fc];
  <|"Expression"->fc,"Bindings"->bindings,"Spaces"->spaces,
    "FeynCalcVersion"->Symbol["FeynCalc`$FeynCalcVersion"]|>
];

(* Reverse parsing uses only atomic bindings and algebra-space declarations.
   Changed coefficients, signs, parameters and words change the returned IR. *)
fcBridgeDecode[expr_,data_Association] := Module[{dec,atom,vec,idx,spaceFor,cliffordFor,
    bindings,spaces,labels,map,native,ir},
  If[!ContainsAll[Keys[data],{"Bindings","Spaces","FeynCalcVersion"}],fcBridgeFail["IncompleteFeynCalcEnvironment"]];
  If[data["FeynCalcVersion"]=!=Symbol["FeynCalc`$FeynCalcVersion"],fcBridgeFail["FeynCalcEnvironmentVersionMismatch"]];
  bindings=data["Bindings"];spaces=data["Spaces"];
  If[!ListQ[bindings]||!AllTrue[bindings,MatchQ[#,{_Symbol,_String,_}]&]||
      !ListQ[spaces]||!AllTrue[spaces,MatchQ[#,_IRAlgebraSpace]&],fcBridgeFail["InvalidFeynCalcEnvironment"]];
  labels=If[bindings==={},{},bindings[[All,1]]];
  If[!DuplicateFreeQ[labels]||!DuplicateFreeQ[Rest/@bindings],fcBridgeFail["ConflictingFeynCalcAtomicBindings"]];
  Scan[Function[row,If[!Switch[row[[2]],
      "vector",MatchQ[row[[3]],_IRMomentum|_IRExternalVector],
      "index",MatchQ[row[[3]],_IRIndex],
      "coordinate",fcBridgeCoordinateQ[row[[3]]],_,False],
    fcBridgeFail["InvalidFeynCalcAtomicBinding",<|"Kind"->row[[2]]|>]]],bindings];
  map=Association[(#[[1]]->{#[[2]],#[[3]]}&)/@bindings];
  atom[x_,kind_] := If[KeyExistsQ[map,x]&&map[x][[1]]===kind,map[x][[2]],
    fcBridgeFail["UnboundFeynCalcAtom",<|"Atom"->x,"Kind"->kind|>]];
  spaceFor[dimension_] := Module[{ss=Select[spaces,
      Lookup[#[[2]],"AlgebraKind",None]==="Bilinear" &&
      fcBridgeDimension[#]===dimension && fcBridgeRoot[#]===#&]},
    If[Length[ss]=!=1,fcBridgeFail["AmbiguousFeynCalcLorentzSpace",<|"Dimension"->dimension|>]];First[ss]];
  cliffordFor[dimension_] := Module[{ss=Select[spaces,
      Lookup[#[[2]],"AlgebraKind",None]==="Clifford" &&
      fcBridgeDimension[#[[2,"VectorSpace"]]]===dimension&]},
    If[Length[ss]=!=1,fcBridgeFail["AmbiguousFeynCalcCliffordSpace"]];First[ss]];
  vec[x_,dimension_] := Module[{linear,terms},
    linear[y_Symbol] := atom[y,"vector"];
    linear[y_Plus] := IRSum[linear/@(List@@y)];
    linear[y_Times] := Module[{vv=Select[List@@y,KeyExistsQ[map,#]&&map[#][[1]]==="vector"&]},
      If[Length[vv]=!=1,fcBridgeFail["NonlinearFeynCalcMomentum"]];
      IRProduct[{IRScalar[dec[y/First[vv]]],atom[First[vv],"vector"]}]];
    linear[0] := IRScalar[0];
    linear[y_] := fcBridgeFail["UnsupportedFeynCalcMomentum",<|"Momentum"->y|>];
    terms=linear[x];
    fcBridgeCheck[Catch[lorentzVectorTerms[terms,spaceFor[dimension]],algebraFailureTag]];terms];
  idx[x_,kind_,dimension_:None] := Module[{i=atom[x,"index"]},
    If[fcBridgeIndexKind[i[[2]]]=!=kind || (dimension=!=None&&fcBridgeDimension[i[[2]]]=!=dimension),
      fcBridgeFail["FeynCalcIndexDimensionChanged"]];i];
  dec[x_?NumberQ] := x;
  dec[x_Symbol] := If[KeyExistsQ[map,x],If[map[x][[1]]==="coordinate",map[x][[2]],
      fcBridgeFail["FeynCalcAtomUsedAsScalar"]],x];
  dec[x_] /; Head[x]===fcBridgeHead["Momentum"] := vec[x[[1]],If[Length[x]===1,4,x[[2]]]];
  dec[x_] /; MemberQ[fcBridgeHead/@{"LorentzIndex","SUNIndex","SUNFIndex","DiracIndex"},Head[x]] :=
    idx[x[[1]],SymbolName[Head[x]],If[Head[x]===fcBridgeHead["LorentzIndex"],If[Length[x]===1,4,x[[2]]],None]];
  dec[x_] /; Head[x]===fcBridgeHead["Pair"] := Module[{a=dec[x[[1]]],b=dec[x[[2]]],d,s},
    d=If[Length[x[[1]]]===1,4,x[[1,2]]];
    If[d=!=If[Length[x[[2]]]===1,4,x[[2,2]]],fcBridgeFail["MixedFeynCalcPairDimensions"]];
    s=spaceFor[d];Which[
      MatchQ[a,_IRIndex]&&MatchQ[b,_IRIndex],algebraMetricTensor[s,a,b],
      MatchQ[a,_IRIndex],algebraVectorTensor[s,b,a],
      MatchQ[b,_IRIndex],algebraVectorTensor[s,a,b],True,IRScalarProduct[s,a,b]]];
  dec[x_] /; Head[x]===fcBridgeHead["DiracGamma"] := Module[{a=dec[x[[1]]],s},
    s=cliffordFor[If[Length[x]===1,4,x[[2]]]];
    If[MatchQ[a,_IRIndex],cliffordGamma[s,a],cliffordSlash[s,a]]];
  dec[x_Dot] := Module[{parts=dec/@(List@@x),ss},
    ss=DeleteDuplicates@Flatten[fcBridgeNCSpaces/@parts,1];
    If[Length[ss]=!=1,fcBridgeFail["AmbiguousFeynCalcOrderedWord"]];IRNCProduct[First[ss],parts]];
  dec[x_] /; Head[x]===fcBridgeHead["DiracChain"] := Module[{a=dec[x[[2]]],b=dec[x[[3]]]},
    If[a[[2]]=!=b[[2]],fcBridgeFail["MixedDiracChainSpaces"]];
    IRMatrixElement[a[[2]],{a,b},dec[x[[1]]]]];
  dec[x_] /; Head[x]===fcBridgeHead["DiracTrace"] := Module[{b=dec[First[x]],ss},
    ss=Select[spaces,Lookup[#[[2]],"AlgebraKind",None]==="Clifford"&];
    If[Length[ss]=!=1,fcBridgeFail["AmbiguousFeynCalcTraceSpace"]];IRTrace[First[ss],b]];
  dec[x_] /; MemberQ[fcBridgeHead/@{"SUNDelta","SUNFDelta"},Head[x]] := Module[{ii=dec/@(List@@x)},
    If[ii[[1,2]]=!=ii[[2,2]],fcBridgeFail["MixedColorIdentitySpaces"]];
    algebraIdentityTensor[ii[[1,2]],Sequence@@ii]];
  dec[x_] /; Head[x]===fcBridgeHead["SUNF"] := Module[{ii=dec/@(List@@x)},
    IRTensor["StructureConstant",ii,{},<|"AlgebraRole"->"StructureConstant",
      "AlgebraSpace"->ii[[1,2]],"AlternatingSlots"->{1,2,3}|>]];
  dec[x_] /; Head[x]===fcBridgeHead["SUNTF"] := Module[{aa=dec/@x[[1]],l=dec[x[[2]]],r=dec[x[[3]]]},
    If[aa==={},algebraIdentityTensor[l[[2]],l,r],
      If[Length[aa]===1,colorGeneratorTensor[l[[2]],aa[[1,2]],First[aa],l,r],
        IRTensor["GeneratorChain",{l,r},{aa},<|"AlgebraRole"->"LieGeneratorChain",
          "AlgebraSpace"->l[[2]],"AdjointSpace"->aa[[1,2]],"MatrixSlots"->{1,2},
          "GeneratorIndicesArgument"->1|>]]]];
  dec[x_] /; Head[x]===fcBridgeHead["FeynAmpDenominator"] := Times@@(dec/@(List@@x));
  dec[x_] /; Head[x]===fcBridgeHead["GenericPropagatorDenominator"] :=
    IRScalarPropagatorDenominator[dec[x[[1]]],x[[2,1]],IRPolePrescription[x[[2,2]]]];
  dec[x_] /; Head[x]===fcBridgeHead["GLI"] := fcBridgeCheck[ValidateIBPIntegralIR[IBPIntegralIR@@(List@@x)]];
  dec[x_IRKampeDeFeriet] := IRKampeDeFeriet@@(dec/@(List@@x));
  dec[x_] /; fcBridgeScalarHeadQ[Head[x]] := Head[x]@@(dec/@(List@@x));
  dec[x_] := fcBridgeFail["UnsupportedFeynCalcInputNode",<|"Node"->HoldForm[x]|>];
  native=Check[fcBridgeHead["FCI"][expr],$Failed];fcBridgeCheck[native];
  ir=dec[native];fcBridgeCanonical[ir]
];

fcBridgeEquivalentQ[a_,b_] := Module[{x=fcBridgeCanonical[a],y=fcBridgeCanonical[b]},
  If[SameQ[x,y],True,
    (* Distributivity only. Prescribed denominators and special functions
       remain intact atoms: no rational cancellation of their bases. *)
    TrueQ[Expand[x-y]===0]]];
FeynCalcExpressionData[input_] := Catch[Module[{source,prepared},
  fcBridgeLoad[];source=fcBridgeCheck[MathematicalExpressionView[input]];
  prepared=fcBridgeCheck[Catch[resolveAlgebraIRBindings[source],algebraFailureTag]];
  fcBridgeCheck[Catch[algebraIndexSignature[prepared],algebraFailureTag]];
  fcBridgeEncode[fcBridgeCanonical[prepared]]],fcBridgeTag];
ToFeynCalcExpression[input_] := Module[{d=FeynCalcExpressionData[input]},
  If[FailureQ[d],d,d["Expression"]]];
FromFeynCalcExpression[expr_,data_Association] := Catch[
  fcBridgeLoad[];fcBridgeDecode[expr,data],fcBridgeTag];
FromFeynCalcExpression[_,_] := Failure["FeynCalcAtomicEnvironmentRequired",<||>];
ValidateFeynCalcRoundTrip[input_] := Catch[Module[{source,data,back},
  source=fcBridgeCheck[MathematicalExpressionView[input]];
  data=fcBridgeCheck[FeynCalcExpressionData[source]];
  back=fcBridgeCheck[FromFeynCalcExpression[data["Expression"],data]];
  If[!fcBridgeEquivalentQ[resolveAlgebraIRBindings[source],back],
    fcBridgeFail["FeynCalcRoundTripMismatch",<|"DecodedExpression"->back|>]];
  <|"Status"->"Valid","FeynCalcVersion"->data["FeynCalcVersion"],
    "Expression"->data["Expression"],"BindingCount"->Length[data["Bindings"]]|>
],fcBridgeTag];
