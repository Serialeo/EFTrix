(* Ordered limits of an exact value. A declared sequence of steps acts on an
   expansion tree whose leaves are exact expressions:

   Laurent  <|"Parameter"->p,"Coordinate"->c,"Relation"->r,"Point"->c0,"Order"->n|>
     p -> r(c) (p itself when no coordinate is declared), then the Laurent
     series in c about c0 up to (c-c0)^n, all other parameters fixed and
     generic. A leaf becomes a node of its exact coefficients.
   PrincipalParts  <|"Parameter"->p,"Point"->P|>
     the poles of a leaf in p that coincide with P when every later Laurent
     coordinate is at its point; at each such pole p_j the principal part
     sum_m r_m (p-p_j)^-m is taken with the other parameters fixed. The leaf
     becomes the list of these parts and the remainder.
   Limit  <|"Parameter"->p,"Point"->P|>
     p -> P on the remainder of the principal parts in p (the parts keep p).
     Under a Laurent node in a coordinate on which P depends, the coefficients
     are substituted and the series is expanded again to the same order.

   Poles in p are found in Gamma and PolyGamma arguments and in denominators;
   an expression whose dependence on p is of another form has undetermined
   poles, which is an error of this step. Nodes are associations with an
   "Operation" key; everything else is a leaf. *)
ClearAll[orderedLimitSubstitutions,orderedLimitLaurent,orderedLimitPoles,orderedLimitPrincipal,
  orderedLimitApply,orderedLimitExpansion];

(* The values the later Laurent steps give their parameters at their points. *)
orderedLimitSubstitutions[steps_List] := Map[Function[step,
  step["Parameter"]->(Lookup[step,"Relation",step["Parameter"]]/.Lookup[step,"Coordinate",step["Parameter"]]->step["Point"])],
  Select[steps,#["Operation"]==="Laurent"&]];

orderedLimitLaurent[e_,step_Association] := Module[{c=Lookup[step,"Coordinate",step["Parameter"]],value,series,lowest},
  value=If[KeyExistsQ[step,"Relation"],e/.step["Parameter"]->step["Relation"],e];
  series=Series[value,{c,step["Point"],step["Order"]}];
  If[Head[series]=!=SeriesData,
    Return[If[FreeQ[series,_SeriesData],<|"Operation"->"Laurent","Variable"->c,"Point"->step["Point"],
      "Order"->step["Order"],"Coefficients"-><|0->series|>|>,Failure["OrderedLimitLaurentUndetermined",<|"Step"->step|>]]]];
  If[series[[6]]=!=1,Return[Failure["OrderedLimitFractionalLaurent",<|"Step"->step|>]]];
  lowest=series[[4]];
  <|"Operation"->"Laurent","Variable"->c,"Point"->step["Point"],"Order"->step["Order"],
    "Coefficients"->Association@DeleteCases[MapIndexed[(lowest+First[#2]-1)->#1&,series[[3]]],_->0]|>
];

(* Pole locations of e in p coinciding with point when the substitutions hold. *)
orderedLimitPoles[e_,p_Symbol,point_,later_List] := Module[{target=point/.later,arguments,linear,locations={},
    offending,denominators},
  offending=Cases[e,f_[args__]/;!FreeQ[{args},p] && !MemberQ[{Plus,Times,Power,Gamma,PolyGamma,Log,Exp},f]:>f,{0,Infinity}];
  If[offending=!={},Return[Failure["OrderedLimitPolesUndetermined",<|"Functions"->DeleteDuplicates[offending]|>]]];
  If[!FreeQ[e,Power[b_,k_]/;!FreeQ[b,p] && !IntegerQ[k]],
    Return[Failure["OrderedLimitPolesUndetermined",<|"BranchPoint"->p|>]]];
  (* Each distinct argument and denominator is solved once. *)
  arguments=DeleteDuplicates@Join[Cases[e,Gamma[a_]/;!FreeQ[a,p]:>a,{0,Infinity}],
    Cases[e,PolyGamma[_,a_]/;!FreeQ[a,p]:>a,{0,Infinity}]];
  Do[If[!PolynomialQ[a,p] || Exponent[a,p]=!=1,Return[Failure["OrderedLimitPolesUndetermined",<|"Argument"->a|>],Module]];
    linear=Together[(a/.p->target)/.later];
    If[IntegerQ[linear] && linear<=0,AppendTo[locations,Together[(linear-(a/.p->0))/Coefficient[a,p]]]],{a,arguments}];
  denominators=DeleteDuplicates@Cases[e,Power[b_,k_Integer?Negative]/;!FreeQ[b,p]:>b,{0,Infinity}];
  Do[If[!PolynomialQ[b,p],Return[Failure["OrderedLimitPolesUndetermined",<|"Denominator"->b|>],Module]];
    Do[If[Together[(r/.later)-target]===0,AppendTo[locations,Together[r]]],{r,p/.Solve[b==0,p]}],{b,denominators}];
  DeleteDuplicatesBy[locations,Together]
];

orderedLimitPrincipal[e_,step_Association,later_List] := Module[{p=step["Parameter"],poles,t,parts,principal},
  poles=orderedLimitPoles[e,p,step["Point"],later];
  If[FailureQ[poles],Return[poles]];
  parts=Map[Function[location,Module[{series},
    series=Series[e/.p->location+t,{t,0,-1}];
    If[Head[series]=!=SeriesData,Return[{},Module]];
    MapIndexed[<|"Location"->location,"Order"->-(series[[4]]+First[#2]-1),"Residue"->#1|>&,series[[3]]]]],poles];
  parts=Select[Flatten[parts,1],#["Residue"]=!=0 && #["Order"]>0&];
  principal=Total[(#["Residue"] (p-#["Location"])^-#["Order"])&/@parts];
  <|"Operation"->"PrincipalParts","Parameter"->p,"Point"->step["Point"],"Poles"->parts,"Remainder"->e-principal|>
];

(* One step on a node; later steps give the coincidence points. *)
orderedLimitApply[node_,step_Association,later_List] := Which[
  !AssociationQ[node] || !KeyExistsQ[node,"Operation"],
    Switch[step["Operation"],
      "Laurent",orderedLimitLaurent[node,step],
      "PrincipalParts",orderedLimitPrincipal[node,step,later],
      "Limit",node/.step["Parameter"]->step["Point"]],
  node["Operation"]==="Laurent" && step["Operation"]==="Limit" && !FreeQ[step["Point"],node["Variable"]],
    Module[{c=node["Variable"],total},
      total=Total[KeyValueMap[(c-node["Point"])^#1 (#2/.step["Parameter"]->step["Point"])&,node["Coefficients"]]];
      orderedLimitLaurent[total,<|"Parameter"->c,"Point"->node["Point"],"Order"->node["Order"]|>]],
  node["Operation"]==="Laurent",
    Module[{children=Map[orderedLimitApply[#,step,later]&,node["Coefficients"]]},
      If[AnyTrue[children,FailureQ],SelectFirst[Values[children],FailureQ],Append[node,"Coefficients"->children]]],
  node["Operation"]==="PrincipalParts",
    Module[{poles,remainder},
      poles=If[step["Operation"]==="Limit" && step["Parameter"]===node["Parameter"],node["Poles"],
        Map[Append[#,"Residue"->orderedLimitApply[#["Residue"],step,later]]&,node["Poles"]]];
      remainder=orderedLimitApply[node["Remainder"],step,later];
      Which[AnyTrue[poles,FailureQ[#["Residue"]]&],SelectFirst[Lookup[poles,"Residue"],FailureQ],
        FailureQ[remainder],remainder,
        True,Join[node,<|"Poles"->poles,"Remainder"->remainder|>]]],
  True,node
];

(* The tree of a value under its declared ordered limits. A Laurent step's
   relation also rewrites the points of the steps after it. *)
orderedLimitExpansion[value_,steps_List] := Module[{tree=value,list=steps,current},
  Do[current=list[[i]];
    tree=orderedLimitApply[tree,current,orderedLimitSubstitutions[Drop[list,i]]];
    If[FailureQ[tree],Return[tree,Module]];
    If[current["Operation"]==="Laurent" && KeyExistsQ[current,"Relation"],
      Do[list[[j]]=Append[list[[j]],"Point"->(list[[j]]["Point"]/.current["Parameter"]->current["Relation"])],
        {j,i+1,Length[list]}]],{i,Length[list]}];
  tree
];
