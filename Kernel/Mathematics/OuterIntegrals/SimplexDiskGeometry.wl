(* The homogeneous disk chambers of three weighted points. Each key is a
   conjunction of signed polynomial inequalities, modulo factors positive
   on the open simplex. The value is the jump of a subset indicator. This
   is a mathematical normal form of an input measure, including its beam
   and pair comparisons; a missing or changed cell changes its projection. *)
diskCellKey[e_,positive_,vars_,facts_] := Module[{strip},
 strip[q_]:=Which[NumberQ[q],Sign[q],MemberQ[positive,q],1,MemberQ[positive,Expand[-q]],-1,
   Head[q]===Power&&IntegerQ[q[[2]]],strip[q[[1]]]^q[[2]],
   FreeQ[q,Alternatives@@vars]&&TrueQ[Simplify[q>0,facts]],1,True,q];
 With[{f=Factor[e]},Times@@(strip/@If[Head[f]===Times,List@@f,{f}])]];

diskPartitionCells[x_,h_,t_,canon_] := Module[
 {edges=Subsets[Range[3],{2}],all=Range[3],distance,append,base,b,sectors,pair,i,j,l,axis,
  partition,first,rest,action,inside},
 distance=AssociationThread[edges,MapThread[#1/(Times@@x[[#2]])&,{h,edges}]];
 partition[p_]:={Sort[p],Complement[all,p]};
 append[sets_,k_,sign_]:=Scan[Sow[{#,Sort[k]}->sign]&,sets];
 Merge[Last[Reap[Do[
   sectors=canon/@(Most[x[[order]]]-Rest[x[[order]]]);
   first=First[order];rest=Sort[Rest[order]];
   b=Join[{1/x[[first]]^2},Table[t distance[edge]/x[[First@Select[order,MemberQ[edge,#]&]]]^2,{edge,edges}]];
   Do[base=Join[sectors,canon/@(Delete[b,action]-b[[action]])];
     If[action===1,
       append[{{first}},base,1];append[List/@rest,base,1];
       inside=Append[base,canon[1-t distance[rest]]];
       append[{rest},inside,1];append[List/@rest,inside,-1],
       pair=edges[[action-1]];{i,j}=pair;l=First@Complement[all,pair];
       axis=(x[[i]]distance[Sort[{i,l}]]+x[[j]]distance[Sort[{j,l}]] )/Total[x[[pair]]]-
            x[[i]]x[[j]]distance[pair]/Total[x[[pair]]]^2;
       inside=Append[base,canon[1-t axis]];
       append[partition[pair],base,1];append[{all},inside,1];append[partition[pair],inside,-1]],
     {action,Length[b]}],{order,Permutations[all]}]]][[1]],Total]];

(* Resolve only complete slices. The prefactors outside their bodies must
   be independent of the integration coordinates and the measured fraction. *)
diskSliceRows[expr_,dim_,x_,h_] := Catch[Module[{terms,rows,z=None,f,cells,vars,dom,body,delta,flag,part,
  atoms,coef,pieces,tag,s,external},
 terms=If[Head[expr]===Plus,List@@expr,{expr}];
 rows=Flatten[Table[
   atoms=Cases[If[Head[term]===Times,List@@term,{term}],_ScalarIntegral];
   If[Length[atoms]=!=1,Throw[None,diskSliceRows]];
   {vars,dom,body,flag}=List@@First[atoms];external=term/.First[atoms]->1;
   If[flag=!=<||>||!MemberQ[{3,4},Length[vars]]||dom=!=Append[ConstantArray[{0,1},Length[vars]-1],{-1,1}],Throw[None,diskSliceRows]];
   pieces=orderedLimitLinearSummands[body];
   Flatten[Table[
     atoms=Cases[If[Head[piece]===Times,List@@piece,{piece}],_RadialSliceDensity];
     If[Length[atoms]=!=1,Throw[None,diskSliceRows]];s=First[atoms];{tag,f,part,flag,cells}=List@@s;
     If[z===None,z=f];If[f=!=z||part=!=vars||flag=!=dim||((Length[vars]==4)=!=(Length[tag]==3))||
       !MemberQ[Subsets[Range[3],{1,3}],tag]||Head[cells]=!=Function,Throw[None,diskSliceRows]];
     delta=If[Length[tag]===3,DiracDelta[1-z],1];
     coef=Cancel[external (piece/.s->1)/delta];
     If[!FreeQ[coef,Alternatives@@Join[vars,{z,_DiracDelta,_RadialSliceDensity}]],Throw[None,diskSliceRows]];
     Map[Function[row,If[row[[1]]=!=dim-4,Throw[None,diskSliceRows]];{tag,coef row[[2]],row[[3]]}],
       cells@@Join[Take[x,2],h]],{piece,pieces}],1],{term,terms}],1];
 {z,rows}],diskSliceRows];

(* Extract the actual common homogeneous density from the singleton
   cells. Compare the polynomial coefficients on every other cell before
   using the disk integral identity. A common external normalization is
   unrestricted. The intersecting simple poles admit any bounded rational
   simplex density whose denominator consists of sums of fractions. *)
simplexDiskData[expr_,dim_,facts_] := Module[{a,b,h12,h13,h23,t,x,h,positive,raw,z,rows,ratio,
  trans,scale2,factors,canon,reference,actual,byTag,tagWeights,base,degree,power,
  edges,poles,origin,ordered,rat,smooth,constant,k,fn,s,vars,full=Range[3],density,groups,active,mask,spectatorPower},
 If[FreeQ[expr,_RadialSliceDensity],Return[None]];
 x={a,b,1-a-b};h={h12,h13,h23};vars=Join[{a,b,t},h];
 raw=diskSliceRows[expr,dim,x,h];If[raw===None,Return[None,Module]];{z,rows}=raw;
 trans=SelectFirst[Flatten[rows[[All,3]],1],First[#]=!=0 && Last[#]=!=0&,None];If[trans===None,Return[None,Module]];
 ratio=Factor[First[trans]/Last[trans]];factors=If[Head[ratio]===Times,List@@ratio,{ratio}];
 scale2=Times@@Select[factors,FreeQ[#,Alternatives@@vars]&&!NumberQ[#]&];
 If[!FreeQ[scale2,dim|z] || !TrueQ[Simplify[scale2>0,facts]],Return[None,Module]];
 positive=Join[{t},Expand[Total[x[[#]]]]&/@Subsets[full,{1,3}]];
 WithCleanup[
 canon[e_]:=canon[e]=diskCellKey[e,positive,vars,facts];
 reference=Select[diskPartitionCells[x,h,t,canon],#=!=0&];
 actual=Merge[Map[Function[row,With[{e=Total[x[[row[[1]]]]]},
    {row[[1]],Sort[canon[First[#]+Last[#] t scale2/e^2]&/@row[[3]]]}->row[[2]]]],rows],Factor[Total[#]]&],
 Clear[canon]];
 actual=Select[actual,#=!=0&];
 active=Union@Flatten[Cases[Keys[actual],{{i_Integer},_}:>i]];
 If[active==={},Return[None]];
 (* A missing singleton may have zero weight. Every chamber of every
    support containing a weighted point must still be present. *)
 reference=KeySelect[reference,IntersectingQ[First[#],active]&];
 If[Sort[Keys[actual]]=!=Sort[Keys[reference]],Return[None,Module]];
 groups=GroupBy[Keys[reference],First];
 byTag=Map[Function[keys,DeleteDuplicates[Factor[actual[#]/reference[#]]&/@keys]],groups];
 If[!AllTrue[Values[byTag],Length[#]===1&],Return[None,Module]];
 tagWeights=Map[First,byTag];base=tagWeights[{First[active]}];
 If[!AllTrue[List/@active,Factor[tagWeights[#]/base]===1&],Return[None,Module]];
 rat=Factor[tagWeights[full]/base];If[!PolynomialQ[rat,{a,b}],Return[None,Module]];
 (* The leading homogeneous term can cancel at odd powers. *)
 degree=Max[Total/@Keys[CoefficientRules[rat,{a,b}]]];
 power=SelectFirst[{degree,degree+1},Function[p,p>=2 && AllTrue[Keys[tagWeights],
   Function[tag,Factor[tagWeights[tag]/base-Total[(x[[Intersection[tag,active]]]/Total[x[[tag]]])^p]]===0]]],None];
 If[power===None,Return[None,Module]];
 edges=Subsets[full,{2}];poles=Exponent[Denominator[Factor[base]],#]&/@h;
 If[!MemberQ[{{0,1,1},{1,1,0},{1,0,1},{2,0,0},{0,2,0},{0,0,2}},poles]||
    !FreeQ[Factor[base Times@@(h^poles)],Alternatives@@h],Return[None,Module]];
 ordered=If[Max[poles]===2,With[{p=First@Pick[edges,poles,2]},Join[p,Complement[full,p]]],
   origin=First[Intersection@@Pick[edges,poles,1]];Prepend[Complement[full,{origin}],origin]];
 (* Simultaneous replacement of the original independent fractions in
    terms of the reordered simplex, including its dependent fraction. *)
 density=Factor[(Times@@x)(base/.Thread[h->((Times@@x[[#]])&/@edges)])/.Thread[{a,b}->Take[x[[Ordering[ordered]]],2]]];
 factors=If[Head[density]===Times,List@@density,{density}];
 constant=Times@@Select[factors,FreeQ[#,a|b]&];smooth=Factor[density/constant];
 If[!FreeQ[smooth,dim|z],Return[None]];
 If[Max[poles]===2,
   (* k = (x1+x2)/x3. A factor x3^(-d) is (1+k)^d, analytic
      at the soft end. For d<3 the large-k measure remains integrable. *)
   k=Factor[smooth ((a+b)/(1-a-b))^2];
   spectatorPower=Exponent[Denominator[k],a]-Exponent[Numerator[k],a];
   If[!IntegerQ[spectatorPower] || spectatorPower>=3,Return[None]];
   k=Factor[k Last[x]^spectatorPower];
   If[!FreeQ[k,a|b],Return[None]];constant*=k;
   mask=Boole[MemberQ[active,#]]&/@ordered;
   fn=If[mask==={1,1,1} && spectatorPower===0,1,{mask,spectatorPower}],
   If[active=!=full,Return[None]];
   (* Bound the absolute value on the closed simplex, allowing removable
      corner ratios. Rational real-algebraic quantifier elimination. *)
   If[!TrueQ[Resolve[Exists[s,ForAll[{a,b},Implies[a>0&&b>0&&a+b<1,-s<=smooth<=s]]],Reals]],Return[None,Module]];
   fn=Function@@{smooth/.{a->Slot[1],b->Slot[2]}}];
 <|"Fraction"->z,"Scale"->Refine[Sqrt[scale2],facts],"Moment"->power,
   "Poles"->Max[poles],"Density"->fn,"Factor"->constant Sqrt[Pi] Gamma[(dim-3)/2]/Gamma[(dim-2)/2]|>];
