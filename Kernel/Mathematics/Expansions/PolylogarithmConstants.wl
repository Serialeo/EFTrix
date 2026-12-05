(* Constants G(w; 1) with rational letters, a letter a on the path being
   a - I 0, written in the f alphabet of their motivic versions (F. Brown,
   On the decomposition of motivic multiple zeta values; the coaction is
   Goncharov's). With G(a_1..a_n; 1) = I(0; a_n..a_1; 1), b_0 = 0,
   b_(n+1) = 1, the infinitesimal coaction cuts one block of r consecutive
   letters,
     D_r I(b_0; b_1..b_n; b_(n+1))
       = Sum_p I(b_0; b_1..b_p, b_(p+r+1)..b_n; b_(n+1)) (x) I(b_p; b_(p+1)..b_(p+r); b_(p+r+1)),
   the right factor taken modulo products and I Pi. The f alphabet has a
   letter mplFLetter[u] of weight 1 for each prime u, Log[u] (and for the
   golden ratio, which enters only through explicit logarithms), and a
   letter mplFZeta[r] of weight r for each odd r >= 3, Zeta[r]. A form is
   an association word -> coefficient; I Pi is central and stays in the
   coefficients as mplIPi. The decomposition phi is a comodule map onto
   words with deconcatenation, so for a word of weight n
     phi = Sum_(r odd < n) Sum_p phi(left_p) [right_p] + c0 (I Pi)^n + cn f_n,
   [right] the weight-1 letters of the logarithm of a right factor of
   weight 1, or its f_r coefficient times f_r for odd r >= 3. Everything
   except c0 and cn (n odd) is exact. These two lie in the kernel of every
   D_r and are rational numbers fixed by the value of the constant: with
   rho the realization of words (a shuffle homomorphism, a letter its
   constant), G - rho(phi - c0 (I Pi)^n - cn f_n) = c0 (I Pi)^n + cn Zeta[n].
   rho of a Lyndon word of two or more letters is fixed once in its weight
   by constants of that weight whose c0 and cn are zero by definition; the
   choice is the non-canonical part of phi and is shared by every constant.
   A word with leading letters 1 is regularized by the shuffle with
   G(1; 1) = 0, trailing zeros by G(0; t) = Log[t] (tangent vectors 1 at 0,
   -1 at 1); a right factor with a divergent end takes Log[0] -> 0, the
   same tangent vectors. *)
ClearAll[mplFLetter,mplFZeta,mplIPi,mplLogPi,mplFUnknown,mplFBasis,mplFLetterKey,mplFLess,mplFLyndonQ,mplFLyndonFactors,
  mplFShuffleWords,mplFWeight,mplFClean,mplFPlus,mplFScale,mplFProduct,mplFAppend,mplFLogForm,mplFWeight1,mplFConvergent,mplFCuts,
  mplFRightWord,mplFClosure,mplFWordRealization,mplFDecomposition,mplFStages,mplFPrimes,mplFSUnits,mplFRealizers,mplFExpression,mplFStandard,mplFPrepare,mplFFailure];

(* Order of letters: weight first, then the logarithm. *)
mplFLetterKey[mplFLetter[u_]] := mplFLetterKey[mplFLetter[u]] = {1,N[u]};
mplFLetterKey[mplFZeta[r_]] := {r,0};
mplFWeight[w_List] := Total[If[Head[#]===mplFZeta,First[#],1]&/@w];
mplFLess[u_List,v_List] := Module[{i},
  Do[If[u[[i]]=!=v[[i]],Return[OrderedQ[{mplFLetterKey[u[[i]]],mplFLetterKey[v[[i]]]}],Module]],{i,Min[Length[u],Length[v]]}];
  Length[u]<Length[v]];
mplFLyndonQ[w_List] := mplFLyndonQ[w] = AllTrue[Range[2,Length[w]],mplFLess[w,w[[#;;]]]&];
(* Lyndon factors in non-increasing order: the last is the least suffix *)
mplFLyndonFactors[{}] := {};
mplFLyndonFactors[w_List] := mplFLyndonFactors[w] = With[{last=First[Sort[Table[w[[i;;]],{i,Length[w]}],mplFLess[#1,#2] || #1===#2&]]},
  Append[mplFLyndonFactors[Drop[w,-Length[last]]],last]];
(* the shuffle product of words as word -> multiplicity *)
mplFShuffleWords[words_List] := mplFShuffleWords[words] = Fold[Function[{counts,u},
  Merge[KeyValueMap[Function[{v,m},m Counts[mplShuffle[v,u]]],counts],Total]],<|{}->1|>,words];

mplFClean[f_Association] := Select[Map[Expand,f],#=!=0&];
mplFPlus[forms___] := mplFClean[Merge[{forms},Total]];
mplFScale[c_,f_Association] := mplFClean[c #&/@f];
mplFProduct[f_Association,g_Association] := mplFClean[Merge[Flatten[KeyValueMap[Function[{u,cu},
  KeyValueMap[Function[{v,cv},(#->cu cv)&/@mplShuffle[u,v]],g]],f]],Total]];
mplFAppend[f_Association,letter_] := KeyMap[Append[#,letter]&,f];

(* phi of Log[x] on the principal branch, x real: a rational number, or a
   number of Q(Sqrt[5]) that is a power of the golden ratio times a
   rational one. *)
mplFLogForm[x_] := Module[{k,r},
  Which[
    x<0,mplFPlus[<|{}->mplIPi|>,mplFLogForm[-x]],
    x===1,<||>,
    Head[x]===Integer || Head[x]===Rational,
      mplFClean[Merge[Join[Map[<|{mplFLetter[#[[1]]]}->#[[2]]|>&,If[Numerator[x]===1,{},FactorInteger[Numerator[x]]]],
        Map[<|{mplFLetter[#[[1]]]}->-#[[2]]|>&,If[Denominator[x]===1,{},FactorInteger[Denominator[x]]]]],Total]],
    (* x = r g^k, g the golden ratio of norm -1: |N(x)| = r^2 *)
    True,r=Sqrt[Abs[RootReduce[x (x/.Sqrt[5]->-Sqrt[5])]]];
      k=If[MatchQ[r,_Integer|_Rational],Round[N[Log[x/r]/Log[GoldenRatio],30]],None];
      If[k===None || RootReduce[x/(r ((1+Sqrt[5])/2)^k)]=!=1,
        Throw[Failure["LogarithmOutsideAlphabet",<|"Argument"->x|>],mplFFailure]];
      mplFPlus[If[k===0,<||>,<|{mplFLetter[GoldenRatio]}->k|>],mplFLogForm[r]]]];

(* G(a; 1) = Log[1 - 1/a], -I Pi for a in (0, 1) *)
mplFWeight1[a_] := Which[a===0 || a===1,<||>,
  True,mplFPlus[mplFLogForm[Abs[1-1/a]],If[0<a<1,<|{}->-mplIPi|>,<||>]]];

(* A word as convergent words -> coefficient: leading letters 1 are moved
   out by the shuffle with {1}, G(1; 1) = 0; a word of zeros is 0. *)
mplFConvergent[w_List] := mplFConvergent[w] = Which[
  w==={},<|{}->1|>,
  DeleteDuplicates[w]==={0},<||>,
  First[w]===1,With[{m=LengthWhile[w,#===1&]},
    mplFScale[-1/m,mplFPlus@@(mplFConvergent/@DeleteCases[mplShuffle[{1},Rest[w]],w])]],
  True,<|w->1|>];

(* The cuts of D_r: {left word, {x, letters, z}} *)
mplFCuts[w_List,r_Integer] := With[{n=Length[w],b=Join[{0},Reverse[w],{1}]},
  Table[{Reverse[Join[b[[2;;p+1]],b[[p+r+2;;n+1]]]],{b[[p+1]],b[[p+2;;p+r+1]],b[[p+r+2]]}},{p,0,n-r}]];
(* a right factor I(x; y_1..y_r; z) as convergent words at 1 *)
mplFRightWord[{x_,ys_List,z_}] := If[x===z,<||>,mplFConvergent[Reverse[(ys-x)/(z-x)]]];

(* The words reached by the cuts: the left words, and the right words of
   every length, whose motivic versions realize the Lyndon words that the
   decompositions of the others contain. *)
mplFClosure[words_List] := Module[{seen=<||>,stack=words,w},
  While[stack=!={},
    w=Last[stack];stack=Most[stack];
    If[Length[w]<2 || KeyExistsQ[seen,w],Continue[]];
    seen[w]=True;
    Do[Do[stack=Join[stack,Keys[mplFConvergent[cut[[1]]]]];
        If[r>=2,stack=Join[stack,Keys[mplFRightWord[cut[[2]]]]]],
      {cut,mplFCuts[w,r]}],{r,Length[w]-1}]];
  Keys[seen]];

(* rho of a word: a letter its constant, a Lyndon word of two or more
   letters lyndon[w], any other word from the shuffle of its Lyndon factors,
   which is (multiplicity) w plus smaller words *)
mplFWordRealization[letter_,lyndon_][w_List] := Module[{factors,product},
  Which[
    w==={},1,
    Length[w]===1,letter[First[w]],
    mplFLyndonQ[w],lyndon[w],
    True,factors=mplFLyndonFactors[w];product=mplFShuffleWords[factors];
      (Times@@(mplFWordRealization[letter,lyndon]/@factors)-
        Total[KeyValueMap[If[#1===w,0,#2 mplFWordRealization[letter,lyndon][#1]]&,product]])/product[w]]];

(* S-units: x = +-Prod p^e over the primes, |e| <= k, with 1 - x one too *)
mplFPrimes[x_] := DeleteCases[Union[FactorInteger[Abs[Numerator[x]]][[All,1]],FactorInteger[Denominator[x]][[All,1]]],1];
mplFSUnits[primes_List,k_Integer] := Select[Union[Flatten[Table[sign Times@@(primes^e),{sign,{1,-1}},{e,Tuples[Range[-k,k],Length[primes]]}]]],
  #=!=1 && SubsetQ[primes,mplFPrimes[1-#]]&];
(* Words that realize a Lyndon word of weight m when the constants do not:
   the classical polylogarithms G(0^(m-1), a; 1) = -Li_m(1/a), then
   G(0^(m-2), b, a; 1), letters among the S-units of the primes. *)
mplFRealizers[primes_List,m_Integer,depth_Integer] := With[{a=mplFSUnits[primes,3]},
  If[depth===1,Append[ConstantArray[0,m-1],#]&/@a,
    Flatten[Table[If[x=!=y && SubsetQ[primes,mplFPrimes[x-y]],{Join[ConstantArray[0,m-2],{y,x}]},{}],{x,a},{y,mplFSUnits[primes,1]}],2]]];

(* phi of the convergent words reached from words, by increasing weight.
   values[list of words, digits] gives their numerical values (GiNaC);
   a top coefficient is a rational within tau = 10^(25 - digits) of the
   scale of the constant, of denominator q with q^2 tau <= 10^-10, so that
   no other rational of such a denominator is that close. A Lyndon word
   needed by a higher weight that the constants of its weight do not fix
   brings the realizers of its weight and primes (mplFRealizers, depth 1
   then 2) and the stages are taken again. Returns <|"Forms" -> word ->
   phi, "Lyndon" -> Lyndon word -> rho (0 for a word that the constants of
   its weight leave free, and that no higher weight needs), "Picks" ->
   Lyndon word -> the constants fixing it, "Realizers" -> words added,
   "Recognition" -> worst residual and denominator|>, or a Failure. *)
mplFDecomposition[words_List,values_,digits_Integer:80] := Module[{base,all,numeric=<||>,extra={},tried=<||>,result,word,m,primes,new},
  base=Union@@(Keys[mplFConvergent[#]]&/@words);
  While[True,
    all=mplFClosure[Union[base,extra]];
    new=Complement[all,Keys[numeric]];
    If[new=!={},numeric=Join[numeric,AssociationThread[new->values[new,digits]]]];
    If[!AllTrue[numeric/@all,NumberQ],Return[Failure["ConstantValuesUnavailable",<|"Words"->Select[all,!NumberQ[numeric[#]]&]|>],Module]];
    result=mplFStages[all,numeric,digits];
    If[!(FailureQ[result] && result[[1]]==="LyndonWordNotRealized"),Return[If[FailureQ[result],result,Append[result,"Realizers"->extra]],Module]];
    word=result[[2]]["Word"];m=mplFWeight[word];
    primes=Union[Cases[word,mplFLetter[p_Integer]:>p],{2,3,5}];
    tried[{m,primes}]=Lookup[tried,Key[{m,primes}],0]+1;
    If[tried[{m,primes}]>2,Return[result,Module]];
    extra=Union[extra,mplFRealizers[primes,m,tried[{m,primes}]]]]];

mplFStages[all_List,numeric_Association,digits_Integer] := Catch[Module[
  {forms=<||>,lyndon=<||>,free=<||>,picks=<||>,letterValue,phiWord,top,partial,rho,rhoCache,weight,maxWeight,stats=<|"Residual"->0,"Denominator"->1|>,
   recognize,tolerance=10^(-digits+25)},
  letterValue[mplFLetter[u_]] := N[Log[u],digits+10];
  letterValue[mplFZeta[r_]] := N[Zeta[r],digits+10];
  phiWord[w_] := Which[Length[w]===0,<|{}->1|>,Length[w]===1,mplFWeight1[First[w]],True,forms[w]];
  (* the f_r coefficient of a convergent combination of weight r *)
  top[c_Association,r_] := Total[KeyValueMap[#2 Lookup[forms[#1],Key[{mplFZeta[r]}],0]&,c]];
  partial[w_] := mplFPlus@@Flatten[Table[Map[Function[cut,With[{left=mplFPlus@@KeyValueMap[mplFScale[#2,phiWord[#1]]&,mplFConvergent[cut[[1]]]]},
      If[r===1,With[{x=cut[[2,1]],y=cut[[2,2,1]],z=cut[[2,3]]},
          mplFPlus@@KeyValueMap[mplFScale[#2,mplFAppend[left,First[#1]]]&,
            mplFPlus[If[z===y,<||>,mplFLogForm[Abs[z-y]]],If[x===y,<||>,mplFScale[-1,mplFLogForm[Abs[x-y]]]]]]],
        mplFScale[top[mplFRightWord[cut[[2]]],r],mplFAppend[left,mplFZeta[r]]]]]],mplFCuts[w,r]],
    {r,Select[Range[Length[w]-1],OddQ]}]];
  recognize[x_,scale_,w_] := With[{q=Rationalize[x,tolerance scale]},
    If[!MatchQ[q,_Integer|_Rational] || Abs[x-q]>tolerance scale || Denominator[q]^2 tolerance>10^-10,
      Throw[Failure["TopCoefficientNotRational",<|"Word"->w,"Value"->x,"Scale"->scale|>],mplFFailure]];
    stats["Residual"]=Max[stats["Residual"],Abs[x-q]/scale];stats["Denominator"]=Max[stats["Denominator"],Denominator[q]];q];
  maxWeight=Max[Length/@all,1];
  (* rho with the Lyndon words of the current weight n unknown; one of lower
     weight that no constant fixed has no value *)
  rhoCache=<||>;
  rho[w_] := If[KeyExistsQ[rhoCache,w],rhoCache[w],rhoCache[w]=Module[{factors,product},Which[
    w==={},1,
    Length[w]===1,letterValue[First[w]],
    mplFLyndonQ[w],Which[KeyExistsQ[lyndon,w],lyndon[w],mplFWeight[w]===weight,mplFUnknown[w],
      True,Throw[Failure["LyndonWordNotRealized",<|"Word"->w|>],mplFFailure]],
    True,factors=mplFLyndonFactors[w];product=mplFShuffleWords[factors];
      Expand[(Times@@(rho/@factors)-Total[KeyValueMap[If[#1===w,0,#2 rho[#1]]&,product]])/product[w]]]]];
  Do[Module[{ws=Select[all,Length[#]===n&],parts,lin,unknowns,a,known,pickRows={},solution={},ipi=N[(I Pi)^n,digits+10]},
    weight=n;
    parts=AssociationMap[partial,ws];
    lin=AssociationMap[Expand[numeric[#]-Total[KeyValueMap[(#2/.mplIPi->N[I Pi,digits+10]) rho[#1]&,parts[#]]]]&,ws];
    unknowns=Union[Cases[Values[lin],_mplFUnknown,Infinity]];
    a=Map[Function[e,-Coefficient[e,#]&/@unknowns],lin];
    If[!AllTrue[Flatten[Values[a]],MatchQ[#,_Integer|_Rational]&],
      Throw[Failure["LyndonCoefficientsNotRational",<|"Weight"->n,"Example"->First[Select[Flatten[KeyValueMap[Function[{w,v},
        MapThread[{w,#1,#2}&,{unknowns,v}]],a],1],!MatchQ[#[[3]],_Integer|_Rational]&]]|>],mplFFailure]];
    known=Map[#/.Thread[unknowns->0]&,lin];
    If[unknowns=!={},
      pickRows=ws[[Flatten[Position[#,1,1,1]&/@Select[RowReduce[Transpose[Values[a]]],AnyTrue[#,#=!=0&]&]]]];
      (* the picks: Re known = a . rho with their c0 (n even) and cn zero; a
         Lyndon word they leave free is not fixed, and is 0 for this weight *)
      solution=Module[{m=a/@pickRows,cols},
        cols=Flatten[Position[#,1,1,1]&/@Select[RowReduce[m],AnyTrue[#,#=!=0&]&]];
        Thread[unknowns[[cols]]->LinearSolve[m[[All,cols]],Re[known/@pickRows]]]];
      Scan[(lyndon[First[#[[1]]]]=#[[2]];picks[First[#[[1]]]]=pickRows)&,solution];
      Scan[(free[First[#]]=0)&,Complement[unknowns,Keys[solution]]]];
    (* realizations of this weight with a Lyndon word left free are dropped *)
    rhoCache=Select[Expand[rhoCache/.solution],FreeQ[#,_mplFUnknown]&];
    Do[Module[{rest=Expand[known[w]-a[w] . (unknowns/.solution/._mplFUnknown->0)],c0=0,cn=0,
        scale=Max[Abs[numeric[w]],1]},
      If[EvenQ[n],
        If[!MemberQ[pickRows,w],c0=recognize[Re[rest]/Re[ipi],scale,w]];
        If[Abs[Im[rest]]>tolerance scale,Throw[Failure["ImaginaryPartLeft",<|"Word"->w,"Value"->Im[rest]|>],mplFFailure]],
        c0=recognize[Im[rest]/Im[ipi],scale,w];
        If[!MemberQ[pickRows,w],cn=recognize[Re[rest]/N[Zeta[n],digits+10],scale,w]]];
      forms[w]=mplFPlus[parts[w],If[c0===0,<||>,<|{}->c0 mplIPi^n|>],If[cn===0,<||>,<|{mplFZeta[n]}->cn|>]]],{w,ws}]],
    {n,2,maxWeight}];
  <|"Forms"->forms,"Lyndon"->Join[free,lyndon],"Picks"->picks,"Recognition"->stats|>],mplFFailure];

(* An expression in the constants of the decomposition, Log of rationals
   and powers of the golden ratio, Zeta, PolyGamma at integers, PolyLog at
   rationals, Pi, Log[Pi] and EulerGamma, other symbols as coefficients:
   prepared (mplFPrepare) so that G(w; 1), Log, odd Zeta and I Pi remain,
   then phi by the shuffle product. Log[Pi] (mplLogPi) and EulerGamma stay
   as coefficients. *)
mplFPrepare[e_] := Module[{f=e},
  f=f/.PolyGamma[k_,m_?NumericQ]:>FunctionExpand[PolyGamma[k,m]];
  f=f/.PolyLog[n_Integer,x_?NumericQ]:>-mplG[Append[ConstantArray[0,n-1],1/x],1];
  f=f/.Log[x_]/;!FreeQ[x,Pi]:>With[{k=Exponent[x,Pi]},Log[x/Pi^k]+k mplLogPi];
  f/.Pi->-I mplIPi];
mplFExpression[e_,decomposition_Association] := Module[{forms=decomposition["Forms"],phi,atom},
  atom=_mplG|_Log|_Zeta;
  phi[x_] := Which[
    FreeQ[x,atom],If[x===0,<||>,<|{}->x|>],
    Head[x]===Plus,mplFPlus@@(phi/@List@@x),
    Head[x]===Times,With[{s=Select[List@@x,FreeQ[#,atom]&],t=Select[List@@x,!FreeQ[#,atom]&]},
      mplFScale[Times@@s,Fold[mplFProduct,<|{}->1|>,phi/@t]]],
    MatchQ[x,Power[_,_Integer?Positive]],Fold[mplFProduct,<|{}->1|>,ConstantArray[phi[x[[1]]],x[[2]]]],
    MatchQ[x,mplG[_List,1]],mplFPlus@@KeyValueMap[mplFScale[#2,Which[Length[#1]===0,<|{}->1|>,Length[#1]===1,mplFWeight1[First[#1]],
      True,With[{v=Lookup[forms,Key[#1],Missing[]]},If[MissingQ[v],
        Throw[Failure["ConstantOutsideDecomposition",<|"Word"->#1|>],mplFFailure],v]]]]&,mplFConvergent[x[[1]]]],
    MatchQ[x,Log[_?NumericQ]],mplFLogForm[x[[1]]],
    MatchQ[x,Zeta[_?OddQ]],<|{mplFZeta[x[[1]]]}->1|>,
    True,Throw[Failure["UnsupportedConstant",<|"Expression"->x|>],mplFFailure]];
  Catch[phi[mplFPrepare[e]],mplFFailure]];

(* A form as an expression: words through their Lyndon factors, a letter
   its constant, a Lyndon word of two or more letters mplFBasis[word]
   (whose value is decomposition["Lyndon"]); I Pi back to Pi. *)
mplFStandard[f_Association] := Module[{letter},
  letter[mplFLetter[u_]] := Log[u];letter[mplFZeta[r_]] := Zeta[r];
  Expand[Total[KeyValueMap[#2 mplFWordRealization[letter,mplFBasis][#1]&,f]]/.mplIPi->I Pi]];

(* Expose the mathematical heads by identity so stored expressions, rules,
   and f-alphabet associations use the same symbols as current results. *)
ClearAll[MPLG,MPLFBasis,MPLFLogPi,MPLFLogLetter,MPLFZetaLetter,MPLFImaginaryPi,
  MPLFPrepare,MPLFDecomposition,MPLFExpression,MPLFStandard,MPLFPlus,MPLFScale,MPLFProduct,MPLFWeight];
MPLG::usage = "MPLG[word, z] represents the Goncharov multiple polylogarithm G(word; z). Use With[{g = MPLG}, HoldPattern[g[word_, z_]]] to capture its head in a held pattern.";
MPLFBasis::usage = "MPLFBasis[word] is the basis constant for a Lyndon f-word of two or more letters. Its numerical realization is in decomposition[\"Lyndon\"][word].";
MPLFLogPi::usage = "MPLFLogPi represents Log[Pi] as a scalar coefficient in the f alphabet.";
MPLFLogLetter::usage = "MPLFLogLetter[u] is the weight-one f letter realized by Log[u].";
MPLFZetaLetter::usage = "MPLFZetaLetter[r] is the weight-r f letter realized by Zeta[r] for odd r >= 3.";
MPLFImaginaryPi::usage = "MPLFImaginaryPi represents I Pi as a central coefficient in an f-alphabet form.";
MPLFPrepare::usage = "MPLFPrepare[expr] rewrites polygamma and polylogarithm constants into the constants used in f-alphabet decomposition.";
MPLFDecomposition::usage = "MPLFDecomposition[words, values, digits:80] constructs the f-alphabet decomposition for G(word; 1) with rational letters. values[words, digits] supplies their numerical values in input order.";
MPLFExpression::usage = "MPLFExpression[expr, decomposition] converts expr to an association from f-words to exact coefficients.";
MPLFStandard::usage = "MPLFStandard[form] expresses an f-alphabet association using logarithms, zeta values and MPLFBasis constants.";
MPLFPlus::usage = "MPLFPlus[form1, form2, ...] adds f-alphabet forms.";
MPLFScale::usage = "MPLFScale[c, form] multiplies an f-alphabet form by a scalar coefficient c.";
MPLFProduct::usage = "MPLFProduct[form1, form2] multiplies f-alphabet forms by shuffling their words.";
MPLFWeight::usage = "MPLFWeight[word] gives the sum of the weights of the letters of an f-word.";
MPLG=mplG;
MPLFBasis=mplFBasis;
MPLFLogPi=mplLogPi;
MPLFLogLetter=mplFLetter;
MPLFZetaLetter=mplFZeta;
MPLFImaginaryPi=mplIPi;
MPLFPrepare[expr_] := mplFPrepare[expr];
MPLFDecomposition[words_List,values_,digits_Integer:80] := mplFDecomposition[words,values,digits];
MPLFExpression[expr_,decomposition_Association] := mplFExpression[expr,decomposition];
MPLFStandard[form_Association] := mplFStandard[form];
MPLFPlus[forms___Association] := mplFPlus[forms];
MPLFScale[c_,form_Association] := mplFScale[c,form];
MPLFProduct[a_Association,b_Association] := mplFProduct[a,b];
MPLFWeight[word_List] := mplFWeight[word];
