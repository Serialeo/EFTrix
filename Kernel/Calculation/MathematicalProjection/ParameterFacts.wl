(* Physical parameter declarations and assumptions are prepared before the
   mathematical input of a source task. *)
ClearAll[physicalParameterDeclarations,physicalParameterAssumptions];

physicalParameterDeclarations[source_Association] := DeleteDuplicates@Cases[
  source["Parameters"],
  parameter_IRScalarParameter :> parameter,
  Infinity
];

physicalParameterAssumptions[source_Association] := Module[
  {declarations, assumptions, explicitAssumptions, binding,
   bindingAssumptions = {}},
  declarations = physicalParameterDeclarations[source];
  assumptions = Flatten@Map[
    Function[parameter,
      With[{data = parameter[[2]], scalar = parameter[[2, "Expression", 1]]},
        Join[
          Lookup[data, "Assumptions", {}],
          If[SameQ[Lookup[data, "Domain", Missing["NotSpecified"]], Reals],
            {Element[scalar, Reals]},
            {}
          ]
        ]
      ]
    ],
    declarations
  ];
  explicitAssumptions = Lookup[source, "Assumptions", True];
  If[explicitAssumptions =!= True,
    assumptions = Join[
      assumptions,
      If[ListQ[explicitAssumptions], explicitAssumptions, {explicitAssumptions}]
    ]
  ];
  binding = Lookup[Lookup[source, "Regulators", <||>], "Binding", None];
  If[MatchQ[binding, RapidityRegulatorBinding[_, _Association]],
    bindingAssumptions = Join[
      {Element[binding[[2, "Scale"]], binding[[2, "ScaleDomain"]]]},
      binding[[2, "ScaleAssumptions"]]
    ]
  ];
  assumptions = Join[assumptions, bindingAssumptions];
  assumptions = FixedPoint[
    Flatten[Replace[#, condition_And :> List @@ condition, {1}], 1] &,
    assumptions
  ];
  assumptions = DeleteDuplicates[assumptions];
  If[assumptions === {}, True, And @@ assumptions]
];
