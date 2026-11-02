(* Explicit bilinear vector geometry and affine constraint coordinates with their Jacobians. *)

(* Vector geometry *)
(* Finite-dimensional bilinear algebra with a symbolic dimension. All facts
   are supplied in the mathematical integral; there is no model registry. *)
ClearAll[vectorIntegralScope,vectorIntegralDot,vectorIntegralDotValue,vectorIntegralCached,vectorIntegralPrimitiveDot,
  vectorIntegralTerms,vectorIntegralNormalize,vectorIntegralContainsQ,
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
vectorIntegralTerms[vector_] := Module[{expanded=Expand[vector],terms,factors,positions,result={}},
  If[expanded===0,Return[{}]];
  terms=If[Head[expanded]===Plus,List@@expanded,{expanded}];
  Do[
    factors=If[Head[term]===Times,List@@term,{term}];
    positions=Select[Range[Length[factors]],KeyExistsQ[$vectorGeometry["Vectors"],factors[[#]]]&];
    If[Length[positions]=!=1,Return[None,Module]];
    AppendTo[result,{Times@@Delete[factors,First[positions]],factors[[First[positions]]]}],{term,terms}];
  result
];
vectorIntegralContainsQ[expression_,variables_List] := !FreeQ[expression,Alternatives@@variables];
vectorIntegralPrimitiveDot[g_,a_,b_] := Module[{metric=$vectorGeometry["Metrics"][g],rule,va,vb,subspaces},
  rule=SelectFirst[metric["GramRules"],MemberQ[{Dot[a,g,b],Dot[b,g,a]},First[#]]&,None];
  If[rule=!=None,Return[Last[rule]]];
  va=$vectorGeometry["Vectors"][a];vb=$vectorGeometry["Vectors"][b];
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
  If[a===None||b===None,Return[Dot[left,g,right]]];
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
  terms=vectorIntegralTerms[vector];If[terms===None,Indexed[vector,1],Total[#[[1]]Indexed[#[[2]],1]&/@terms]]
];
vectorIntegralDimension[expression_] := Which[
  NumericQ[expression],0,
  KeyExistsQ[$vectorParameters,expression],$vectorParameters[expression]["MassDimension"],
  KeyExistsQ[$vectorGeometry["Vectors"],expression],$vectorGeometry["Vectors"][expression]["MassDimension"],
  Head[expression]===Times,Total[vectorIntegralDimension/@(List@@expression)],
  Head[expression]===Plus,vectorIntegralDimension[First[expression]],
  Head[expression]===Power&&NumberQ[Last[expression]],Last[expression]vectorIntegralDimension[First[expression]],
  MatchQ[expression,Dot[_,_,_]],vectorIntegralDimension[expression[[1]]]+vectorIntegralDimension[expression[[3]]],
  True,$vectorParameters[expression]["MassDimension"]];
vectorIntegralInvariantConditions[dot:Dot[a_,g_,b_]] := Module[{v,w,m,sign},
  v=$vectorGeometry["Vectors"][a];w=$vectorGeometry["Vectors"][b];
  If[Lookup[v,"Domain",None]=!=Reals||Lookup[w,"Domain",None]=!=Reals,Return[True]];
  If[a=!=b||v["Metric"]=!=w["Metric"],Return[Element[dot,Reals]]];
  m=$vectorGeometry["Metrics"][v["Metric"]];
  sign=Which[Lookup[m,"ParentSpace",None]===g,Lookup[m,"EuclideanNormFactor",None],
    v["Metric"]===g&&KeyExistsQ[m,"EuclideanNormFactor"],1,True,None];
  Element[dot,Reals]&&If[sign===None,True,sign dot>=0]
];

(* Affine vector constraints *)
(* Full vector deltas eliminate a vector directly. An orthogonal projection
   fixes its image coordinates and leaves coordinates u_i=b_i.q in the
   declared kernel. Their measure is du/Sqrt[Abs[Det[Gram]]]. Scalar linear
   deltas then eliminate these coordinates with their own Jacobians. *)
ClearAll[vectorConstraintKernel,vectorConstraintArgument,vectorConstraintRefresh,
  vectorConstraintRemove,vectorConstraintPivot,vectorIntegralConstraintChart,
  vectorIntegralConstraintRepresentation];

vectorConstraintKernel[projection_,v_] := With[
  {basis=projection["KernelBasis"],inverse=Inverse[projection["KernelGram"]],g=projection["Metric"]},
  Expand@Sum[basis[[i]] inverse[[i,j]] vectorIntegralDot[g,basis[[j]],v],
    {i,Length[basis]},{j,Length[basis]}]];

vectorConstraintArgument[constraint_] := Module[
  {projection=constraint["Projection"],v=constraint["MomentumArgument"],target=constraint["Target"],projected},
  projected=Switch[projection["Kind"],
    "Identity",v,
    "LinearFunctional",vectorIntegralDot[projection["Metric"],projection["Vector"],v],
    "OrthogonalProjection",v-vectorConstraintKernel[projection,v]];
  Expand[If[target===0,projected,target-projected]]
];

vectorConstraintRefresh[constraint_,bound_List] := Module[{argument,distribution},
  argument=vectorConstraintArgument[constraint];
  distribution=If[constraint["Projection"]["Kind"]==="LinearFunctional",DiracDelta[argument],
    Inactive[DiracDelta][<|"Vector"->argument,"Dimension"->constraint["Projection"]["Dimension"]|>]];
  Append[constraint,{"Distribution"->distribution,
    "Variables"->Select[bound,!FreeQ[argument,#]&]}]
];

(* Remove one multiplicative delta, including from each term of a sum.
   None means this distribution is not a common factor of the density. *)
vectorConstraintRemove[body_,distribution_] := Module[{factors,part,parts},
  Which[
    body===distribution,1,
    MatchQ[body,Power[distribution,n_Integer/;n>0]],distribution^(Last[body]-1),
    Head[body]===Times,
      factors=List@@body;
      (* A Jacobian can multiply a sum whose terms share the delta. Find
         that common factor recursively without expanding the density. *)
      Do[part=vectorConstraintRemove[factors[[i]],distribution];
        If[part=!=None,Return[Times@@ReplacePart[factors,i->part],Module]],{i,Length[factors]}];None,
    Head[body]===Plus,
      parts=vectorConstraintRemove[#,distribution]&/@(List@@body);
      If[MemberQ[parts,None],None,Total[parts]],
    True,None]
];

(* A nonsingular affine pivot, independent of all bound coordinates. The
   real, nonzero coefficient is needed for the delta change of variables. *)
vectorConstraintPivot[argument_,q_,bound_List,conditions_] := Module[{p=Expand[argument],c},
  If[!PolynomialQ[p,q]||Exponent[p,q]=!=1,Return[None]];
  c=Coefficient[p,q];
  If[!FreeQ[c,Alternatives@@bound]||!TrueQ[Refine[Element[c,Reals]&&c!=0,conditions]],Return[None]];
  {c,Expand[p-c q]}
];

vectorIntegralConstraintChart[input_Association] := vectorIntegralScope[input,Module[
  {constraints=input["Constraints"],remaining=Lookup[input["Integration"]["Variables"],"Variable",{}],
   coordinates={},rules={},binding=None,body=input["Expression"],conditions=input["Assumptions"],
   parameters=input["Parameters"],refresh,substitute,found,record,projection,pivot,stripped,
   q,argument,solution,jacobian,basis,gram,target,u,dimension,scalarRules={},protected,markers,emptyDeltas},
  refresh[] := Module[{updated=vectorConstraintRefresh[#,Join[remaining,coordinates]]&/@constraints},
    body=integralRenameBound[body,Thread[Lookup[constraints,"Distribution",{}]->Lookup[updated,"Distribution",{}]]];
    constraints=Select[updated,#["Variables"]=!={}&]];
  substitute[rule_] := (
    body=integralRenameBound[body,{rule}];
    constraints=integralRenameBound[constraints,{rule}];
    conditions=integralRenameBound[conditions,{rule}];
    rules=(First[#]->integralRenameBound[Last[#],{rule}])&/@rules;
    scalarRules=(First[#]->integralRenameBound[Last[#],{rule}])&/@scalarRules;
    refresh[]);
  refresh[];
  While[True,
    found=None;
    Do[
      record=constraints[[i]];projection=record["Projection"];
      If[!MemberQ[{"Identity","OrthogonalProjection"},projection["Kind"]],Continue[]];
      stripped=vectorConstraintRemove[body,record["Distribution"]];If[stripped===None,Continue[]];
      If[projection["Kind"]==="OrthogonalProjection",
        basis=projection["KernelBasis"];gram=projection["KernelGram"];target=record["Target"];
        If[!TrueQ[Refine[Det[gram]!=0,conditions]]||
            !AllTrue[basis,TrueQ[Refine[vectorIntegralDot[projection["Metric"],#,target]==0,conditions]]&],Continue[]]];
      argument=If[projection["Kind"]==="Identity",record["MomentumArgument"]-record["Target"],record["MomentumArgument"]];
      Do[
        If[!FreeQ[record["Target"],candidate],Continue[]];
        pivot=vectorConstraintPivot[argument,candidate,Join[remaining,coordinates],conditions];
        If[pivot=!=None,found={i,candidate,pivot,stripped};Break[]],{candidate,remaining}];
      If[found=!=None,Break[]],
      {i,Ordering[Lookup[Lookup[constraints,"Projection",{}],"Kind",{}]]}];
    If[found===None,Break[]];
    {q,pivot,stripped}=found[[2;;4]];record=constraints[[found[[1]]]];projection=record["Projection"];
    dimension=projection["Dimension"];
    If[projection["Kind"]==="Identity",
      solution=-pivot[[2]]/pivot[[1]];jacobian=Abs[pivot[[1]]]^(-dimension),
      basis=projection["KernelBasis"];gram=projection["KernelGram"];
      u=Table[executionSymbol["outerCoordinate"],Length[basis]];
      solution=(record["Target"]-pivot[[2]]+vectorConstraintKernel[projection,pivot[[2]]])/pivot[[1]]+
        Sum[basis[[i]] Inverse[gram][[i,j]] u[[j]],{i,Length[basis]},{j,Length[basis]}];
      jacobian=Abs[pivot[[1]]]^(-dimension)/Sqrt[Abs[Det[gram]]];
      coordinates=Join[coordinates,u];
      Do[AssociateTo[parameters,u[[i]]-><|"Domain"->Reals,
        "MassDimension"->vectorIntegralDimension[Dot[basis[[i]],projection["Metric"],q]],"Assumptions"->{}|>],{i,Length[u]}];
      $vectorParameters=parameters;conditions=conditions&&Element[u,Reals]];
    body=jacobian stripped;constraints=Delete[constraints,found[[1]]];remaining=DeleteCases[remaining,q];
    substitute[q->Expand[solution]];AppendTo[rules,q->Expand[solution]]];
  (* All light-cone constraints are treated together, including two that fix
     a full transfer and constraints coupling several integration vectors. *)
  While[True,
    found=None;
    Do[
      record=constraints[[i]];If[record["Projection"]["Kind"]=!="LinearFunctional",Continue[]];
      stripped=vectorConstraintRemove[body,record["Distribution"]];If[stripped===None,Continue[]];
      argument=vectorConstraintArgument[record];
      Do[pivot=vectorConstraintPivot[argument,candidate,Join[remaining,coordinates],conditions];
        If[pivot=!=None,found={i,candidate,pivot,stripped};Break[]],{candidate,coordinates}];
      If[found=!=None,Break[]],{i,Length[constraints]}];
    If[found===None,Break[]];
    {q,pivot,stripped}=found[[2;;4]];solution=-pivot[[2]]/pivot[[1]];
    body=stripped/Abs[pivot[[1]]];constraints=Delete[constraints,found[[1]]];coordinates=DeleteCases[coordinates,q];
    substitute[q->solution];AppendTo[scalarRules,q->solution];
    parameters=KeyDrop[parameters,q];$vectorParameters=parameters];
  (* Preserve the vector products in shells, prescribed poles and analytic
     powers until their consumers use the energy sheet and causal signs.
     Expanding an analytic power's positive affine product into a sum here
     also hides the dependent regulator bases from the scalar projection. *)
  protected=DeleteDuplicates@Cases[body,
    factor:(DiracDelta[Dot[p_,_,p_]]|_BoundaryValuePower|Power[_,Except[_Integer]])/;
      vectorIntegralContainsQ[factor,remaining]:>factor,{0,Infinity}];
  markers=Table[executionSymbol["branchFactor"],Length[protected]];
  body=vectorIntegralNormalize[body/.Thread[protected->markers]]/.Thread[markers->protected];
  (* An external delta whose argument cannot vanish on the declared domain
     has empty support. Possible parameter endpoints remain distributions. *)
  emptyDeltas=Select[DeleteDuplicates@Cases[body,DiracDelta[_],{0,Infinity}],
    FreeQ[First[#],Alternatives@@Join[remaining,coordinates]]&&
      TrueQ[Refine[First[#]!=0,conditions]]&];
  body=body/.Thread[emptyDeltas->0];
  If[coordinates=!={},binding=<|"Variables"->coordinates,"Domains"->Table[{-Infinity,Infinity},Length[coordinates]],
    "Properties"-><|"ConvergenceConditions"->{}|>|>];
  <|"Input"->Join[input,<|"Expression"->body,
    "Geometry"->Append[input["Geometry"],"VectorDefinitions"->Join[
      (First[#]->integralRenameBound[Last[#],Join[rules,scalarRules]])&/@Lookup[input["Geometry"],"VectorDefinitions",{}],rules]],
    "Integration"->Append[input["Integration"],"Variables"->
      Select[input["Integration"]["Variables"],MemberQ[remaining,#["Variable"]]&]],
    "Constraints"->constraints,"Assumptions"->conditions,"Parameters"->parameters|>],"Binding"->binding|>
]];

(* With every vector coordinate eliminated, deliver the resulting expression
   or scalar integral. Existing subintegrals and unresolved boundary limits
   remain pending. Partial charts are owned by the IBP projection. *)
vectorIntegralConstraintRepresentation[source_Association] := Module[{chart,input,binding,body,components},
  If[source["Integration"]["Variables"]==={}||source["Constraints"]==={},Return[None]];
  chart=vectorIntegralConstraintChart[source];input=chart["Input"];binding=chart["Binding"];
  If[input["Expression"]===0,Return[IntegralReductionValue[0]]];
  If[input["Integration"]["Variables"]=!={}||input["Constraints"]=!={},Return[None]];
  body=integralRenameBound[input["Expression"],input["Geometry"]["VectorDefinitions"]];
  components=DeleteDuplicates@Cases[body,Indexed[_,1|{1}],{0,Infinity}];
  body=vectorIntegralScope[input,
    Refine[vectorIntegralNormalize[integralRenameBound[body,
      (#->vectorIntegralEnergy[First[#]])&/@components]],input["Assumptions"]]];
  If[binding=!=None,body=ScalarIntegral[binding["Variables"],binding["Domains"],body,binding["Properties"]]];
  If[completedFamilyIntegralExpressionQ[body],IntegralReductionValue[body],
    IntegralReductionRemainder[Join[input,<|"Expression"->body,"AnalyticDomain"->{}|>]]]
];
