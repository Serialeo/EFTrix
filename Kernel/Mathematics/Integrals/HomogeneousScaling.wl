(* Exact scalar homogeneity under specified linear actions. This file knows
   neither a process, a graph label nor a perturbative order. All expressions
   are checked recursively; sums must have a common grade. A positive real
   scaling preserves the sign/side of every retained Feynman boundary value.
   Unknown active scalar/vector structures fail rather than acquiring weight 0. *)
ClearAll[homogeneousScalingFailure, homogeneousIRGradeData, homogeneousInvariantBoundaryWidth];
homogeneousScalingFailure[tag_, data_:<||>] := Failure[tag, data];

homogeneousIRGradeData[expression_, context_Association] := Module[
  {kind, loops, plus, transverse, basis, space, transverseSpace, n, nb,
   assumptions, cache=<||>, poles={}, gram={}, zeroGrade, fail, sameGrade,
   sumGrades, productGrades, scalarPowerGrade, grade, compute,
   vectorTerms, vectorKind, vectorDilationGrade, vectorPairGrade, scalarPairGrade,
   registerPole, eikonalScalar, eikonalGrade, result, active, exponent, g,
   vectorWeight, fixedDirection, invariantBoundaries={}},
  kind=context["Kind"]; loops=context["VirtualMomenta"];
  plus=context["PlusCoordinates"]; transverse=context["TransverseMomenta"];
  basis=Lookup[context,"Basis",None]; assumptions=And@@Lookup[context,"Assumptions",{}];
  If[MemberQ[{"NullPlaneBoost","NullAnisotropicScaling"},kind],
    {space,transverseSpace,n,nb}=Lookup[basis,
      {"MomentumSpace","TransverseSpace","ProjectionDirection","ConjugateDirection"}]];
  fixedDirection=Lookup[context,"FixedDirection",None];
  vectorWeight=Switch[kind,"Dilation",1,"NullPlaneBoost",0,"NullAnisotropicScaling",1];
  active=Join[loops,plus,transverse];
  fail[tag_,data_:<||>] := Throw[homogeneousScalingFailure[tag,data],homogeneousScalingTag];
  sameGrade[a_,b_] := TrueQ[Cancel[Together[a-b]]===0];
  sumGrades[values_List] := Module[{nonzero=DeleteCases[values,zeroGrade]},
    If[nonzero==={},Return[zeroGrade]];
    If[! AllTrue[Rest[nonzero],sameGrade[#,First[nonzero]]&],
      fail["InhomogeneousScalarSum",<|"Grades"->DeleteDuplicates[nonzero]|>]];
    Expand[First[nonzero]]];
  productGrades[values_List] := If[MemberQ[values,zeroGrade],zeroGrade,Expand[Total[values]]];
  scalarPowerGrade[base_,power_] := Module[{w=grade[base],e=coefficientDomainToOrdinary[power]},
    If[MissingQ[e] || ! FreeQ[e,Alternatives@@active],
      fail["ScalingExponentMustBeCoordinateIndependent",<|"Exponent"->power|>]];
    If[e===0,Return[0]];
    If[w===zeroGrade,
      If[TrueQ[FullSimplify[e>0,Assumptions->assumptions]],Return[zeroGrade],
        fail["UndefinedPowerOfIdenticallyZeroScalingBase",<|"Exponent"->e|>]]];
    If[! IntegerQ[e] && ! TrueQ[FullSimplify[Element[w,Reals],Assumptions->assumptions]],
      fail["PositiveRealScalingOfPowerBaseRequired",<|"BaseGrade"->w,"Exponent"->e|>]];
    Expand[e w]];
  vectorTerms[v_,s_] := Module[{r=Catch[lorentzVectorTerms[v,s],algebraFailureTag]},
    If[FailureQ[r],fail["ScalingLinearVectorDecompositionFailed",<|"Cause"->r|>]];r];
  vectorDilationGrade[v_] := Which[
    MemberQ[loops,v],1,
    MatchQ[v,IRMomentum[_IRDummyMomentum,_]],fail["UndeclaredScalingMomentum",<|"Momentum"->v|>],
    MatchQ[v,_IRMomentum|_IRExternalVector],0,
    True,fail["UnsupportedScalingVector",<|"Vector"->v|>]];
  vectorKind[v_] := Which[
    SameQ[v,n],"N",SameQ[v,nb],"NBar",MemberQ[loops,v],"Full",
    MemberQ[transverse,v],"Transverse",
    MatchQ[v,IRExternalVector[_,s_IRAlgebraSpace,_Association] /;
      SameQ[s,transverseSpace]],"Transverse",
    MatchQ[v,IRMomentum[_IRDummyMomentum,_]],fail["UndeclaredScalingMomentum",<|"Momentum"->v|>],
    MatchQ[v,_IRMomentum|_IRExternalVector],"Fixed",
    True,fail["UnsupportedScalingVector",<|"Vector"->v|>]];
  vectorPairGrade[s_,left_,right_] := Module[{a,b,w},
    If[kind==="Dilation",Return[vectorDilationGrade[left]+vectorDilationGrade[right]]];
    If[! MemberQ[{space,transverseSpace},s],fail["ScalingScalarProductSpaceMismatch",<|"Space"->s|>]];
    a=vectorKind[left];b=vectorKind[right];
    If[MemberQ[{a,b},"Fixed"],
      If[a==="Fixed"&&b==="Fixed",Return[0],
        fail["UntransformedExternalVectorInBoost",<|"Vectors"->{left,right}|>]]];
    w=Which[
      s===transverseSpace && (MemberQ[{"N","NBar"},a]||MemberQ[{"N","NBar"},b]),zeroGrade,
      MemberQ[{{"N","N"},{"NBar","NBar"},{"N","Transverse"},{"Transverse","N"},
        {"NBar","Transverse"},{"Transverse","NBar"}},{a,b}],zeroGrade,
      MemberQ[{{"N","Full"},{"Full","N"}},{a,b}],
        If[kind==="NullPlaneBoost",1,If[SameQ[fixedDirection,n],0,2]],
      MemberQ[{{"NBar","Full"},{"Full","NBar"}},{a,b}],
        If[kind==="NullPlaneBoost",-1,If[SameQ[fixedDirection,nb],0,2]],
      MemberQ[{"Full","Transverse"},a]&&MemberQ[{"Full","Transverse"},b],
        If[a==="Full"&&b==="Full",2 vectorWeight,
          If[a==="Full"||b==="Full",vectorWeight,0]],
      True,0];
    AppendTo[gram,<|"Space"->s,"Vectors"->{left,right},
      "Grade"->If[w===zeroGrade,"ZeroByNullOrTransverseOrthogonality",w]|>];w];
  scalarPairGrade[s_,left_,right_] := Module[{ll,rr,grades},
    ll=vectorTerms[left,s];rr=vectorTerms[right,s];
    grades=Flatten[Table[
      productGrades[{grade[l[[1]]],grade[r[[1]]],vectorPairGrade[s,l[[2]],r[[2]]]}],
      {l,ll},{r,rr}],1];
    sumGrades[grades]];
  eikonalScalar[t_IRTensor] := Switch[t[[1]],
    "EikonalLinearDenominator",
      IRScalarProduct[Lookup[t[[4]],"TensorSpace",Lookup[t[[4]],"Space",None]],t[[3,1]],t[[3,2]]],
    "EikonalScalarDenominator",t[[3,1]],
    _,fail["UnsupportedScalingPrescribedTensor",<|"Head"->t[[1]]|>]];
  eikonalGrade[t_IRTensor,power_] := Module[{s=eikonalScalar[t],w,invariant=False,widthWeight,finite,finiteGrade},
    w=grade[s];
    If[t[[1]]==="EikonalLinearDenominator" && kind==="NullAnisotropicScaling",
      invariant=SameQ[t[[3,1]],fixedDirection]];
    If[invariant,
      (* Retain every boundary width in this invariant linear family at a
         strictly positive value. Both a nonzero denominator and 0+i delta
         are then unchanged by the same linear map. The integral is proved
         zero for all such finite widths; only afterwards may they approach
         zero, including the cumulative weights of path-ordered emissions. *)
      If[!MemberQ[{0,zeroGrade},w],fail["InvariantEikonalFamilyGradeMismatch"]];
      If[!MemberQ[{-1,1},Last[t[[3]]][[1]]],
        fail["FiniteBoundaryRequiresSignedPrescription"]];
      widthWeight=Lookup[t[[4]],"BoundaryWidthWeight",None];
      If[!IntegerQ[widthWeight] || widthWeight<1,
        fail["DeclaredPositiveEikonalBoundaryWeightRequired",<|"Tensor"->t|>]];
      finite=IRSum[{s,IRScalar[I Last[t[[3]]][[1]] widthWeight homogeneousInvariantBoundaryWidth]}];
      finiteGrade=grade[finite];
      If[finiteGrade=!=0,fail["FiniteBoundaryHomogeneityReconstructionFailed"]];
      AppendTo[invariantBoundaries,<|"Tensor"->t,"Power"->power,
        "BoundaryWidthDomain"->(homogeneousInvariantBoundaryWidth>0),
        "BoundaryWidthWeight"->widthWeight,"FiniteDenominator"->finite,
        "FiniteReciprocalKernel"->IRPower[finite,-power],"FiniteKernelGrade"->finiteGrade,
        "Deformation"->"Keep the declared signed imaginary width finite; the full linear denominator is invariant under the declared map.",
        "BoundaryValueOrder"->"After the integrated homogeneous identity at generic dimensional regulator"|>];
      Return[0]];
    registerPole[s,Last[t[[3]]],power]
  ];
  registerPole[scalar_,pole_IRPolePrescription,power_] := Module[{w=grade[scalar]},
    If[w===zeroGrade,fail["IdenticallyZeroPrescribedDenominator",<|"Scalar"->scalar|>]];
    If[! MemberQ[{-1,0,1},pole[[1]]] || ! IntegerQ[power] || power<1,
      fail["IntegerPrescribedPowerRequired"]];
    If[! TrueQ[FullSimplify[Element[w,Reals],Assumptions->assumptions]],
      fail["PositivePrescribedDenominatorScalingRequired",<|"Grade"->w|>]];
    AppendTo[poles,<|"Scalar"->scalar,"Prescription"->pole,"Power"->power,
      "Grade"->w,"VirtualDependence"->(loops=!={}&&!FreeQ[scalar,Alternatives@@loops])|>];
    -power w];
  grade[e_] := Module[{v},
    If[KeyExistsQ[cache,e],Return[cache[e]]];
    v=Catch[compute[e],homogeneousScalingTag,Function[{failure,tag},
      Throw[If[FailureQ[failure] && !KeyExistsQ[failure[[2]],"Node"],
        Failure[failure[[1]],Append[failure[[2]],"Node"->e]],failure],tag]]];
    AssociateTo[cache,e->v];v];
  compute[e_] := Which[
    SameQ[e,0]||SameQ[e,IRScalar[0]],zeroGrade,
    MemberQ[plus,e],If[kind==="NullPlaneBoost",1,fail["PhaseSpaceDilationNotDeclared"]],
    MatchQ[e,_IRPhaseSpacePlus],fail["UndeclaredScalingScalarCoordinate",<|"Coordinate"->e|>],
    MatchQ[e,IRScalar[_]],grade[e[[1]]],
    Head[e]===IRSum,sumGrades[grade/@e[[1]]],
    Head[e]===IRProduct,productGrades[grade/@e[[1]]],
    Head[e]===Plus,sumGrades[grade/@(List@@e)],
    Head[e]===Times,productGrades[grade/@(List@@e)],
    MatchQ[e,IRPower[t:IRTensor["EikonalLinearDenominator"|"EikonalScalarDenominator",{},_List,_Association],_]],
      exponent=coefficientDomainToOrdinary[e[[2]]];
      If[! IntegerQ[exponent],fail["IntegerEikonalPowerRequired"]];
      If[exponent<0,eikonalGrade[e[[1]],-exponent],
        scalarPowerGrade[eikonalScalar[e[[1]]],exponent]],
    Head[e]===IRPower||Head[e]===Power,scalarPowerGrade[e[[1]],e[[2]]],
    MatchQ[e,IRScalarProduct[_IRAlgebraSpace,_,_]],scalarPairGrade[e[[1]],e[[2]],e[[3]]],
    MatchQ[e,IRPropagatorDenominator[_,_,_Integer,_IRPolePrescription]],
      registerPole[IRSum[{IRScalarProduct[context["MomentumSpace"],e[[1]],e[[1]]],
        IRProduct[{IRScalar[-1],IRPower[e[[2]],2]}]}],e[[4]],e[[3]]],
    MatchQ[e,IRScalarPropagatorDenominator[_,_Integer,_IRPolePrescription]],
      registerPole[e[[1]],e[[3]],e[[2]]],
    MatchQ[e,IRTensor["EikonalLinearDenominator"|"EikonalScalarDenominator",{},_List,_Association]],
      grade[eikonalScalar[e]],
    Head[e]===IRAbs||Head[e]===Abs,grade[e[[1]]],
    Head[e]===IRTheta,
      g=grade[e[[1]]];If[g===zeroGrade,fail["UndefinedThetaOnIdenticallyZeroArgument"]];0,
    Head[e]===IRExp||Head[e]===Exp,
      g=grade[e[[1]]];If[! MemberQ[{0,zeroGrade},g],
        fail["NoninvariantFourierOrExponentialWeight",<|"ArgumentGrade"->g|>]];0,
    MatchQ[e,IRTensor[_,{},_List,_Association]],
      If[KeyExistsQ[e[[4]],"Definition"],fail["ExpandTensorDefinitionBeforeScaling"]];
      If[! AllTrue[grade/@e[[3]],MemberQ[{0,zeroGrade},#]&],fail["NoninvariantScalarTensor"]];0,
    MatchQ[e,_IRMomentum|_IRExternalVector],fail["VectorInScalarScalingKernel"],
    Head[e]===IRTransverseRadius,
      If[! FreeQ[e,Alternatives@@active],fail["ActiveRadiusScalingNotDeclared"]];0,
    AtomQ[e],0,
    MemberQ[{Gamma,Log,Sqrt,BesselJ,BesselK,IRGamma,IRLog,IRBesselJ,IRBesselK},Head[e]],
      If[! AllTrue[grade/@(List@@e),MemberQ[{0,zeroGrade},#]&],
        fail["NoninvariantScalarSpecialFunction",<|"Function"->Head[e]|>]];0,
    True,fail["UnsupportedScalarScalingNode",<|"Head"->Head[e],"Node"->e|>]
  ];
  result=Catch[
    If[! MemberQ[{"Dilation","NullPlaneBoost","NullAnisotropicScaling"},kind],fail["UnknownLinearScalingAction"]];
    If[algebraIndices[expression]=!={},fail["ScalarContractedKernelRequiredForScaling"]];
    g=grade[expression];
    <|"IdenticallyZero"->(g===zeroGrade),"Grade"->If[g===zeroGrade,0,g],
      "PrescribedFactors"->DeleteDuplicates[poles],"InvariantFiniteBoundaries"->DeleteDuplicates[invariantBoundaries],
      "ScalarProductActions"->DeleteDuplicates[gram],
      "Construction"->"ExhaustiveScalarAlgebraHomogeneityWithPositiveBoundaryValueRescaling"|>,
    homogeneousScalingTag];
  result
];

(* Check actual simultaneous products, not the union of poles from different
   additive terms. Coincident opposite boundary values depending on a virtual
   integration coordinate are not distributions without an extra prescription.
   They are rejected, even when a scaling character is nonzero. Distinct causal
   propagators retain their original Feynman boundary values. Pure cut-endpoint
   poles are handled by the declared dimensional/endpoint continuation, not by
   this virtual-pinch check. *)
ClearAll[homogeneousVirtualPoleCompatibility];
homogeneousVirtualPoleCompatibility[expression_, context_Association] := Module[
  {loops=context["VirtualMomenta"], plus=context["PlusCoordinates"],
   transverse=context["TransverseMomenta"], space=context["MomentumSpace"],
   basis=Lookup[context,"Basis",None], assumptions, atoms={}, atom, scalar,
   pairScalar, terms, memo=<||>, pairMemo=<||>, records={}, walk,
   collect, pole, compare, product, fail, result, comparisons=0},
  assumptions=And@@Join[Lookup[context,"Assumptions",{}], (#>0&)/@plus];
  fail[tag_,data_:<||>] := Throw[homogeneousScalingFailure[tag,data],homogeneousPoleTag];
  atom[e_] := Module[{p=FirstPosition[atoms,e,Missing["NotFound"],{1}]},
    If[MissingQ[p],AppendTo[atoms,e];homogeneousPoleCoordinate[Length[atoms]],
      homogeneousPoleCoordinate[First[p]]]];
  pairScalar[s_,a_,b_] := Module[{r},
    If[AssociationQ[basis] &&
        ((MemberQ[transverse,a] && MemberQ[Lookup[basis,{"ProjectionDirection","ConjugateDirection"}],b]) ||
         (MemberQ[transverse,b] && MemberQ[Lookup[basis,{"ProjectionDirection","ConjugateDirection"}],a])),Return[0]];
    r=Catch[lorentzBasisProduct[s,a,b],algebraFailureTag];
    If[FailureQ[r],fail["ScalingPoleBilinearNormalizationFailed",<|"Cause"->r|>]];
    If[MatchQ[r,_IRScalar],r[[1]],atom[r]]];
  scalar[e_] := Which[
    MatchQ[e,IRScalar[_]],e[[1]],
    Head[e]===IRSum,Total[scalar/@e[[1]]],
    Head[e]===IRProduct,Times@@(scalar/@e[[1]]),
    Head[e]===IRPower,With[{power=coefficientDomainToOrdinary[e[[2]]]},
      If[!IntegerQ[power],fail["RationalScalingPoleRequired"]];scalar[e[[1]]]^power],
    MatchQ[e,IRScalarProduct[_IRAlgebraSpace,_,_]],
      Module[{localTerms},
        localTerms=Catch[{lorentzVectorTerms[e[[2]],e[[1]]],lorentzVectorTerms[e[[3]],e[[1]]]},algebraFailureTag];
        If[FailureQ[localTerms],fail["ScalingPoleVectorNormalizationFailed"]];
        Total[Flatten[Table[scalar[a[[1]]] scalar[b[[1]]] pairScalar[e[[1]],a[[2]],b[[2]]],
          {a,localTerms[[1]]},{b,localTerms[[2]]}]]]],
    MatchQ[e,_IRPhaseSpacePlus],atom[e],
    AtomQ[e],e,
    True,fail["UnsupportedScalingPoleScalar",<|"Node"->e|>]];
  pole[e_,sign_] := Module[{d,p,key},
    If[loops==={} || FreeQ[e,Alternatives@@loops],Return[{}]];
    If[sign===0,fail["VirtualBoundaryPrescriptionRequired",<|"Scalar"->e|>]];
    p=Cancel[Together[scalar[e]]];
    If[p===0,fail["IdenticallyZeroVirtualPole"]];
    d=<|"Scalar"->e,"Polynomial"->p,"Prescription"->sign|>;
    key=FirstPosition[records,d,Missing["NotFound"],{1}];
    If[MissingQ[key],AppendTo[records,d];{Length[records]},{First[key]}]];
  compare[i_,j_] := Module[{key=Sort[{i,j}],ratio,sgn,a,b,used,decodedRatio},
    If[i===j || KeyExistsQ[pairMemo,key],Return[True]];
    a=records[[i]];b=records[[j]];ratio=Cancel[Together[a["Polynomial"]/b["Polynomial"]]];
    used=DeleteDuplicates[Cases[ratio,homogeneousPoleCoordinate[index_Integer]:>index,{0,Infinity}]];
    If[AllTrue[used,FreeQ[atoms[[#]],Alternatives@@loops]&],
      decodedRatio=ratio/.homogeneousPoleCoordinate[index_Integer]:>atoms[[index]];
      sgn=FullSimplify[Sign[decodedRatio],Assumptions->assumptions];
      If[!MemberQ[{-1,1},sgn] || a["Prescription"] sgn =!= b["Prescription"],
        fail["CoincidentOppositeVirtualBoundaryValues",<|"Factors"->{a,b},"Ratio"->ratio|>]]];
    comparisons++;AssociateTo[pairMemo,key->True];True];
  product[sets_List] := Module[{seen={},current},
    Do[current=set;Do[compare[a,b],{a,seen},{b,current}];seen=Union[seen,current],{set,sets}];seen];
  walk[e_] := Module[{r},If[KeyExistsQ[memo,e],Return[memo[e]]];r=collect[e];AssociateTo[memo,e->r];r];
  collect[e_] := Which[
    MatchQ[e,IRPower[IRTensor["EikonalLinearDenominator",{},_List,_Association],_]],
      With[{t=e[[1]],power=coefficientDomainToOrdinary[e[[2]]]},
        If[!IntegerQ[power],fail["IntegerScalingPolePowerRequired"]];
        If[context["Kind"]==="NullAnisotropicScaling" &&
            SameQ[t[[3,1]],context["FixedDirection"]],{},
          If[power<0,pole[IRScalarProduct[space,t[[3,1]],t[[3,2]]],Last[t[[3]]][[1]]],{}]]],
    MatchQ[e,IRPower[IRTensor["EikonalScalarDenominator",{},_List,_Association],_]],
      With[{t=e[[1]],power=coefficientDomainToOrdinary[e[[2]]]},
        If[!IntegerQ[power],fail["IntegerScalingPolePowerRequired"]];
        If[power<0,pole[t[[3,1]],Last[t[[3]]][[1]]],{}]],
    MatchQ[e,IRPropagatorDenominator[_,_,_Integer,_IRPolePrescription]],
      pole[IRSum[{IRScalarProduct[space,e[[1]],e[[1]]],IRProduct[{IRScalar[-1],IRPower[e[[2]],2]}]}],e[[4,1]]],
    MatchQ[e,IRScalarPropagatorDenominator[_,_Integer,_IRPolePrescription]],pole[e[[1]],e[[3,1]]],
    Head[e]===IRSum,Union@@(walk/@e[[1]]),
    Head[e]===IRProduct,product[walk/@e[[1]]],
    Head[e]===IRPower,
      With[{set=walk[e[[1]]],power=coefficientDomainToOrdinary[e[[2]]]},
        If[set==={}, {},
          If[!IntegerQ[power] || power<0,fail["PrescribedAdditivePowerRequiresBoundaryAnalysis"]];
          If[power===0,{},If[power>1,product[{set,set}],set]]]],
    True,{}
  ];
  result=Catch[walk[expression];
    <|"VirtualPoleRecords"->records,"ScalarCoordinates"->atoms,
      "SimultaneousPairComparisons"->comparisons,
      "Criterion"->"No coincident oppositely prescribed virtual denominators occur in any multiplicative branch among boundary values already taken. The explicitly invariant eikonal families keep positive finite widths and are separately reconstructed before their limits. Additive alternatives are not multiplied together.",
      "Scope"->"This check excludes identical-pole virtual pinches. Other Landau/infrared singularities retain the original causal and dimensionally continued cut-integral definition."|>,homogeneousPoleTag];
  result
];

(* Split one outer scalar additive factor. Other sums, prescribed denominators,
   Fourier functions and vector arguments remain opaque. The independent
   polynomial reconstruction opens only the selected sum, so the proof itself
   cannot expand the remaining product of sums. Input scalarity is checked at
   the source boundary, before this internal operation is reachable. *)
ClearAll[homogeneousScalarAdditiveParts];
homogeneousScalarAdditiveParts[expression_,failures_List] := Module[
  {positions,walk,tag,nodes,position,target,parts,encode,atom,atoms=<||>,counter=0,residual},
  If[Head[expression]===IRSum,Return[expression[[1]]]];
  If[Head[expression]=!=IRProduct,Return[None]];
  walk[e_,path_] := Which[
    Head[e]===IRSum,Sow[path,tag],
    Head[e]===IRProduct,MapIndexed[walk[#1,Join[path,{1,First[#2]}]]&,e[[1]]],
    True,Null];
  positions=Reap[walk[expression,{}],tag][[2]];
  If[positions==={},Return[None]];positions=First[positions];
  nodes=DeleteCases[Lookup[#[[2]],"Node",None]&/@failures,None];
  (* An obstructing opaque factor outside every additive factor survives every
     possible distribution. If every available action has such an obstruction,
     splitting cannot change admissibility. *)
  If[failures=!={} && Length[nodes]===Length[failures] &&
      AllTrue[nodes,Function[node,AllTrue[positions,Function[path,
        FreeQ[Extract[expression,path],value_/;SameQ[value,node]]]]]],Return[None]];
  position=SelectFirst[positions,Function[path,
    AnyTrue[nodes,Function[node,!FreeQ[Extract[expression,path],value_/;SameQ[value,node]]]]],First[positions]];
  target=Extract[expression,position];
  parts=ReplacePart[expression,position->#]&/@target[[1]];
  atom[e_] := If[KeyExistsQ[atoms,e],atoms[e],
    counter++;AssociateTo[atoms,e->homogeneousLinearityAtom[counter]];homogeneousLinearityAtom[counter]];
  encode[e_,path_] := Which[
    path===position,If[SameQ[e,target],Total[atom/@target[[1]]],atom[e]],
    Length[path]<Length[position] && Take[position,Length[path]]===path && Head[e]===IRProduct,
      Times@@MapIndexed[encode[#1,Join[path,{1,First[#2]}]]&,e[[1]]],
    True,atom[e]];
  residual=Expand[encode[expression,{}]-Total[encode[#,{}]&/@parts]];
  If[residual=!=0,Return[homogeneousScalingFailure["ScalingLinearityPolynomialIdentityFailed"]]];
  parts
];
