(* Structural helpers for exact linear combinations of family integrals with
   rational scalar coefficients. Backend adapters own parsing; their parsed
   reduction rules are used as returned. *)
ClearAll[
  ibpManifestRationalFunctionQ,
  ibpAffineMasterDecomposition
];

(* Exact rational functions are closed under addition, multiplication and
   integer powers. Recognize that manifest structure without first combining
   a large numerator and denominator. *)
ibpManifestRationalFunctionQ[_Integer | _Rational, _List] := True;
ibpManifestRationalFunctionQ[symbol_Symbol, parameters_List] :=
  MemberQ[parameters, symbol];
ibpManifestRationalFunctionQ[sum_Plus, parameters_List] :=
  AllTrue[List @@ sum, ibpManifestRationalFunctionQ[#, parameters] &];
ibpManifestRationalFunctionQ[product_Times, parameters_List] :=
  AllTrue[List @@ product, ibpManifestRationalFunctionQ[#, parameters] &];
ibpManifestRationalFunctionQ[
  Power[base_, exponent_Integer], parameters_List
] := ibpManifestRationalFunctionQ[base, parameters] &&
  (exponent >= 0 || ! TrueQ[PossibleZeroQ[base]]);
ibpManifestRationalFunctionQ[_, _List] := False;

(* Decompose an expression as constant + Sum[coefficient_i master_i] without
   distributing scalar parameter expressions. A product is affine only when
   at most one factor depends on the master variables; all remaining factors
   stay together as its scalar coefficient. *)
ibpAffineMasterDecomposition[expression_, variables_List] := Module[
  {count, zero, variablePattern, walk},
  count = Length[variables];
  zero = ConstantArray[0, count];
  variablePattern = Alternatives @@ variables;
  walk[value_] := Module[
    {position, parts, factors, dependent, scalar, part},
    position = FirstPosition[variables, value, Missing["NotFound"], {1}];
    If[! MissingQ[position],
      Return[{0, UnitVector[count, First[position]]}, Module]
    ];
    If[FreeQ[value, variablePattern], Return[{value, zero}, Module]];
    Switch[Head[value],
      Plus,
        parts = walk /@ (List @@ value);
        If[MemberQ[parts, $Failed], Return[$Failed, Module]];
        {
          Total[parts[[All, 1]]],
          Total /@ Transpose[parts[[All, 2]]]
        },
      Times,
        factors = List @@ value;
        dependent = Select[factors, ! FreeQ[#, variablePattern] &];
        If[Length[dependent] =!= 1, Return[$Failed, Module]];
        scalar = Times @@ Select[factors, FreeQ[#, variablePattern] &];
        part = walk[First[dependent]];
        If[part === $Failed, Return[$Failed, Module]];
        {scalar part[[1]], scalar # & /@ part[[2]]},
      Power,
        If[value[[2]] =!= 1, Return[$Failed, Module]];
        walk[value[[1]]],
      _,
        $Failed
    ]
  ];
  walk[expression]
];
