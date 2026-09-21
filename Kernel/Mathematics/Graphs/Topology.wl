(* Multigraph topology from explicit incidence data, including isolated
   vertices, parallel edges, self loops and disconnected components. *)
ClearAll[GraphTopologyData];
GraphTopologyData[vertices_List, endpoints_List] := Module[{components, loops},
  If[! DuplicateFreeQ[vertices] ||
      ! AllTrue[endpoints, MatchQ[#, {_, _}] && ContainsAll[vertices, #] &],
    Return[Failure["InvalidGraphIncidenceData", <|"Vertices" -> vertices, "Endpoints" -> endpoints|>]]];
  components = ConnectedComponents[Graph[vertices, UndirectedEdge @@@ endpoints]];
  loops = Length[endpoints] - Length[vertices] + Length[components];
  If[! IntegerQ[loops] || loops < 0, Return[Failure["InvalidGraphCycleRank", <||>]]];
  <|"VertexCount" -> Length[vertices], "EdgeCount" -> Length[endpoints],
    "ConnectedComponentCount" -> Length[components], "LoopOrder" -> loops,
    "Components" -> components|>
];
GraphTopologyData[___] := Failure["ExplicitGraphIncidenceDataRequired", <||>];
