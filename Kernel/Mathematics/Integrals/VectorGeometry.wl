(* Explicit bilinear vector geometry and affine constraint coordinates with their Jacobians. *)

(* Vector geometry *)
(* Finite-dimensional bilinear algebra with a symbolic dimension. All facts
   are supplied in the mathematical integral; there is no model registry. *)
ClearAll[vectorIntegralScope,vectorIntegralDot,vectorIntegralDotValue,vectorIntegralCached,vectorIntegralPrimitiveDot,
  vectorIntegralTerms,vectorIntegralVectorData,vectorIntegralNormalize,vectorIntegralContainsQ,
  vectorIntegralDimension,vectorIntegralEnergy,vectorIntegralInvariantConditions];
(* Products and projection Grams depend only on the geometry; each is
   computed once per geometry scope. *)
SetAttributes[vectorIntegralScope,HoldRest];
vectorIntegralScope[input_Association,body_] := Block[
  {$vectorGeometry=input["Geometry"],$vectorParameters=input["Parameters"],$vectorGeometryCache=<||>},body];
SetAttributes[vectorIntegralCached,HoldRest];
vectorIntegralCached[key_,value_] := Which[
  !AssociationQ[$vectorGeometryCache],value,
  KeyExistsQ[$vectorGeometryCache,key],$vectorGeometryCache[key],
  True,With[{result=value},AssociateTo[$vectorGeometryCache,key->result];result]];
vectorIntegralVectorData[Conjugate[v_]] := vectorIntegralVectorData[v];
vectorIntegralVectorData[v_] := $vectorGeometry["Vectors"][v];
vectorIntegralTerms[vector_] := Module[{variables=Keys[$vectorGeometry["Vectors"]],rules,expanded,real},
  real=Select[variables,Lookup[vectorIntegralVectorData[#],"Domain",None]===Reals&];
  expanded=vector//.{Conjugate[x_Plus]:>Total[Conjugate/@(List@@x)],
    Conjugate[x_Times]:>Times@@(Conjugate/@(List@@x))};
  expanded=expanded/.Thread[(Conjugate/@real)->real];
  variables=Join[variables,Conjugate/@Complement[variables,real]];
  rules=CoefficientRules[Expand[expanded],variables];
  ({Last[#],variables[[First@FirstPosition[First[#],1]]]}&)/@
    Select[rules,Total[First[#]]===1&]
];
vectorIntegralContainsQ[expression_,variables_List] := !FreeQ[expression,Alternatives@@variables];
vectorIntegralPrimitiveDot[g_,a_,b_] := Module[{metric=$vectorGeometry["Metrics"][g],rule,va,vb,subspaces},
  rule=SelectFirst[metric["GramRules"],MemberQ[{Dot[a,g,b],Dot[b,g,a]},First[#]]&,None];
  If[rule=!=None,Return[Last[rule]]];
  va=vectorIntegralVectorData[a];vb=vectorIntegralVectorData[b];
  subspaces=Select[{va["Metric"],vb["Metric"]},Lookup[$vectorGeometry["Metrics"][#],"ParentSpace",None]===g&];
  If[AnyTrue[subspaces,Function[s,With[{orthogonal=$vectorGeometry["Metrics"][s]["OrthogonalTo"]},
      (va["Metric"]===s&&MemberQ[orthogonal,b])||(vb["Metric"]===s&&MemberQ[orthogonal,a])]]],Return[0]];
  With[{pair=Sort[{a,b}]},Dot[pair[[1]],g,pair[[2]]]]
];
vectorIntegralDot[g_,left_,right_] := vectorIntegralCached[{"Dot",g,left,right},vectorIntegralDotValue[g,left,right]];
vectorIntegralDotValue[g_,left_,right_] := Module[{metric=$vectorGeometry["Metrics"][g],a,b,parent,basis,inverse},
  If[left===0||right===0,Return[0]];
  If[KeyExistsQ[metric,"ParentSpace"],
    parent=metric["ParentSpace"];basis=metric["OrthogonalTo"];
    inverse=vectorIntegralCached[{"InverseGram",g},
      Inverse[Table[vectorIntegralDot[parent,a,b],{a,basis},{b,basis}]]];
    Return[(vectorIntegralDot[parent,left,right]-
      (vectorIntegralDot[parent,left,#]&/@basis).inverse.
      (vectorIntegralDot[parent,#,right]&/@basis))/metric["EuclideanNormFactor"]]];
  a=vectorIntegralTerms[left];b=vectorIntegralTerms[right];
  Total@Flatten[Table[x[[1]] y[[1]] vectorIntegralPrimitiveDot[g,x[[2]],y[[2]]],{x,a},{y,b}]]
];
vectorIntegralNormalize[expression_] := Module[{dots},
  dots=DeleteDuplicates@Cases[expression,dot:Dot[_,g_,_]/;
    KeyExistsQ[$vectorGeometry["Metrics"],g]:>dot,{0,Infinity}];
  integralRenameBound[expression,(#->vectorIntegralDot[#[[2]],#[[1]],#[[3]]])&/@dots]
];
vectorIntegralEnergy[vector_] := Module[{future=$vectorGeometry["FutureDirections"],g,time,norm,terms},
  If[future==={},Return[Indexed[vector,1]]];
  g=$vectorGeometry["Vectors"][First[future]]["Metric"];time=Total[future];
  norm=vectorIntegralDot[g,time,time];
  If[TrueQ[norm>0],Return[vectorIntegralDot[g,time,vector]/Sqrt[norm]]];
  terms=vectorIntegralTerms[vector];Total[#[[1]]Indexed[#[[2]],1]&/@terms]
];
vectorIntegralDimension[expression_] := Which[
  NumericQ[expression],0,
  KeyExistsQ[$vectorParameters,expression],$vectorParameters[expression]["MassDimension"],
  KeyExistsQ[$vectorGeometry["Vectors"],expression],$vectorGeometry["Vectors"][expression]["MassDimension"],
  Head[expression]===Conjugate,vectorIntegralDimension[First[expression]],
  Head[expression]===Times,Total[vectorIntegralDimension/@(List@@expression)],
  Head[expression]===Plus,vectorIntegralDimension[First[expression]],
  Head[expression]===Power&&NumberQ[Last[expression]],Last[expression]vectorIntegralDimension[First[expression]],
  MatchQ[expression,Dot[_,_,_]],vectorIntegralDimension[expression[[1]]]+vectorIntegralDimension[expression[[3]]],
  True,$vectorParameters[expression]["MassDimension"]];
vectorIntegralInvariantConditions[dot:Dot[a_,g_,b_]] := Module[{v,w,m,sign},
  v=vectorIntegralVectorData[a];w=vectorIntegralVectorData[b];
  If[Lookup[v,"Domain",None]=!=Reals||Lookup[w,"Domain",None]=!=Reals,Return[True]];
  If[a=!=b||v["Metric"]=!=w["Metric"],Return[Element[dot,Reals]]];
  m=$vectorGeometry["Metrics"][v["Metric"]];
  sign=Which[Lookup[m,"ParentSpace",None]===g,Lookup[m,"EuclideanNormFactor",None],
    v["Metric"]===g&&KeyExistsQ[m,"EuclideanNormFactor"],1,True,None];
  Element[dot,Reals]&&If[sign===None,True,sign dot>=0]
];

(* Affine vector constraints *)
(* Exact coordinates for a declared linear functional and an orthogonal
   projection with a two-dimensional null kernel. The delta Jacobian follows
   from that kernel's Gram matrix, with no model or perturbative-order input. *)
ClearAll[vectorIntegralConstraintChart,vectorIntegralConstraintRepresentation];

vectorIntegralConstraintChart[input_Association] := Module[
  {constraints=input["Constraints"],remaining=Lookup[input["Integration"]["Variables"],"Variable",{}],
   rules={},removed={},binding=None,jacobian=1,linear,transverse,n,basis,gram,other,normalization,x,target,solution,part,
   conditions=input["Assumptions"],parameters=input["Parameters"],held,body},
  held=Select[remaining,!FreeQ[constraints,#]&];
  Do[
    linear=Select[constraints,#["Variables"]==={q}&&#["Projection"]["Kind"]==="LinearFunctional"&];
    transverse=Select[constraints,#["Variables"]==={q}&&#["Projection"]["Kind"]==="OrthogonalProjection"&&#["Target"]===0&];
    If[Length[linear]=!=1||Length[transverse]=!=1,Continue[]];
    n=First[linear]["Projection"]["Vector"];basis=First[transverse]["Projection"]["KernelBasis"];
    gram=First[transverse]["Projection"]["KernelGram"];
    If[Length[basis]=!=2||!MemberQ[basis,n]||Diagonal[gram]=!={0,0},Continue[]];
    other=First@DeleteCases[basis,n];normalization=gram[[1,2]];target=First[linear]["Target"];
    If[!TrueQ[Refine[Element[{target,normalization},Reals]&&normalization!=0,conditions]],Continue[]];
    x=executionSymbol["outerCoordinate"];solution=(target other+x n)/normalization;
    AppendTo[rules,q->solution];removed=Join[removed,Lookup[Join[linear,transverse],"Distribution"]];
    jacobian/=Abs[normalization];
    part=<|"Variables"->{x},"Domains"->{{-Infinity,Infinity}},"Properties"-><|"ConvergenceConditions"->{}|>|>;
    binding=scalarMergeBindings[binding,part];remaining=DeleteCases[remaining,q];
    AssociateTo[parameters,x-><|"Domain"->Reals,
      "MassDimension"->vectorIntegralScope[input,vectorIntegralDimension[Dot[other,First[linear]["Projection"]["Metric"],q]]],
      "Assumptions"->{}|>];
    conditions=conditions&&Element[x,Reals],{q,held}];
  body=integralRenameBound[input["Expression"],Thread[removed->1]];
  body=If[Head[body]===Plus,Total[jacobian*(List@@body)],jacobian body];
  <|"Input"->Join[input,<|"Expression"->body,
    "Geometry"->Append[input["Geometry"],"VectorDefinitions"->Join[
      Lookup[input["Geometry"],"VectorDefinitions",{}],rules]],
    "Integration"->Append[input["Integration"],"Variables"->
      Select[input["Integration"]["Variables"],MemberQ[remaining,#["Variable"]]&]],
    "Constraints"->Select[constraints,!MemberQ[removed,#["Distribution"]]&],
    "Assumptions"->conditions,"Parameters"->parameters|>],"Binding"->binding|>
];

(* With every vector coordinate eliminated, no family or master remains.
   Deliver the scalar integral explicitly; its outer integration is pending.
   Partial charts remain owned by the IBP projection that uses them. *)
vectorIntegralConstraintRepresentation[source_Association] := Module[{chart,input,binding,body,components},
  If[source["Integration"]["Variables"]==={}||source["Constraints"]==={},Return[None]];
  chart=vectorIntegralConstraintChart[source];input=chart["Input"];binding=chart["Binding"];
  If[binding===None||input["Integration"]["Variables"]=!={}||input["Constraints"]=!={},Return[None]];
  body=integralRenameBound[input["Expression"],input["Geometry"]["VectorDefinitions"]];
  components=DeleteDuplicates@Cases[body,Indexed[_,1|{1}],{0,Infinity}];
  body=vectorIntegralScope[input,
    Refine[vectorIntegralNormalize[integralRenameBound[body,
      (#->vectorIntegralEnergy[First[#]])&/@components]],input["Assumptions"]]];
  IntegralReductionRemainder[Join[input,<|
    "Expression"->ScalarIntegral[binding["Variables"],binding["Domains"],body,binding["Properties"]],
    "AnalyticDomain"->{}|>]]
];
