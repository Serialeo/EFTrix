(* Multigraph topology from explicit incidence data, including isolated
   vertices, parallel edges, self loops and disconnected components. *)
ClearAll[graphTopologyFromIncidence];
graphTopologyFromIncidence[vertices_List, endpoints_List] := Module[{components, loops},
  components = ConnectedComponents[Graph[vertices, UndirectedEdge @@@ endpoints]];
  loops = Length[endpoints] - Length[vertices] + Length[components];
  <|"ConnectedComponentCount" -> Length[components], "LoopNumber" -> loops|>
];
