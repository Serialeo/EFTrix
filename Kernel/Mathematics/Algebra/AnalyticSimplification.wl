(* Exact simplification of a completed analytic value. Every step is an
   identity on the stated assumptions; no numerical evaluation, series or
   parameter specialization is used.

   Gamma functions whose arguments differ by integers are written through
   one base, Gamma[b+n]=Gamma[b] (b)_n, so they cancel as one atom.
   Abs, Sign and HeavisideTheta of parameters are refined, and a power of a
   product is split only when every factor is provably positive.
   Each distinct special function, with its parameters and arguments put in
   rational normal form, is one kernel; the value is collected over these
   kernels with factored coefficients, and vanishing coefficients drop.
   Conditions keep only clauses that the assumptions do not imply. *)
ClearAll[analyticValueSimplify,analyticGammaBases,analyticPositivePowers,
  analyticKernelQ,analyticCollectKernels,analyticSimplifyCondition];

analyticGammaBases[expression_] := Module[{arguments,parameters,groups,rules={},base,offset},
  arguments=DeleteDuplicates@Cases[expression,Gamma[a_]:>a,{0,Infinity}];
  parameters=analyticExpressionScalarSymbols[arguments];
  groups=GatherBy[arguments,Function[a,{Coefficient[a,#]&/@parameters,
    With[{c=a/.Thread[parameters->0]},If[MatchQ[c,_Integer|_Rational],Mod[c,1],c]]}]];
  Do[base=First@SortBy[group,(#/.Thread[parameters->0])&];
    Do[offset=Together[a-base];
      If[IntegerQ[offset]&&offset>0,
        AppendTo[rules,Gamma[a]->Gamma[base] Product[base+j,{j,0,offset-1}]]],{a,group}],
    {group,groups}];
  expression/.rules
];

analyticPositivePowers[expression_,assumptions_] := expression/.
  Power[base_,exponent_]/;!IntegerQ[exponent] && Head[Factor[base]]===Times :>
    With[{factors=FactorList[base]},
      If[AllTrue[factors,TrueQ[Refine[First[#]>0,assumptions]]&],
        Times@@(Power[First[#],Last[#] exponent]&/@factors),Power[base,exponent]]];

(* Kernels are the non-arithmetic functions other than Gamma and the
   elementary powers; a kernel never contains another value term. *)
analyticKernelQ[value_] := With[{head=Head[value]},
  Head[head]===Symbol && !MemberQ[{Plus,Times,Power,Gamma,Rational,Complex},head] &&
    (Context[head]=!="System`" || MemberQ[Attributes[head],NumericFunction])];

analyticCollectKernels[expression_] := Module[{table=<||>,tag,tagged},
  tag[kernel_] := If[KeyExistsQ[table,kernel],table[kernel],
    AssociateTo[table,kernel->executionSymbol["valueKernel"]];table[kernel]];
  tagged=expression/.kernel_?analyticKernelQ:>
    With[{t=tag[kernel/.sum_Plus:>Together[sum]]},t/;True];
  Collect[tagged,Values[table],Factor[Together[#]]&]/.Reverse/@Normal[table]
];

analyticSimplifyCondition[condition_,assumptions_] := And@@Select[
  analyticConditionList[condition],!TrueQ[Refine[#,assumptions]]&];

analyticValueSimplify[ConditionalExpression[value_,condition_],assumptions_] :=
  With[{kept=analyticSimplifyCondition[condition,assumptions]},
    ConditionalExpression[analyticValueSimplify[value,assumptions&&kept],kept]];
analyticValueSimplify[HoldPattern[Piecewise[pieces_List,default_]],assumptions_] :=
  Piecewise[Map[{analyticValueSimplify[First[#],assumptions&&Last[#]],
      analyticSimplifyCondition[Last[#],assumptions]}&,pieces],
    analyticValueSimplify[default,assumptions]];
analyticValueSimplify[value_,assumptions_] := Module[{expression},
  expression=value/.f:(Abs|Sign|HeavisideTheta)[_]:>Refine[f,assumptions];
  expression=analyticPositivePowers[analyticGammaBases[expression],assumptions];
  analyticCollectKernels[expression]
];
