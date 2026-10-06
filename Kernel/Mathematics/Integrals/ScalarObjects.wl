(* Scalar mathematics has ordinary Wolfram arithmetic. An integral records
   its bound coordinates, domains and mathematical measure/continuation data;
   a boundary power denotes lim_(epsilon -> 0+) (base+i sign width epsilon)^power.
   Neither object contains a model declaration or a physical expression tree. *)
ClearAll[ScalarIntegral,BoundaryValuePower,scalarIntegralData,
  scalarRemoveFactorOnce,scalarMergeBindings,scalarSubstituteCoordinates];

BoundaryValuePower[base_,power_,0,_] := base^power;
BoundaryValuePower[base_,power_,_,0] := base^power;
BoundaryValuePower /: Power[BoundaryValuePower[base_,power_,sign_,width_],n_Integer] :=
  BoundaryValuePower[base,n power,sign,width];

scalarRemoveFactorOnce[factors_List,factor_] := Module[{position=FirstPosition[factors,factor,None,{1}]},
  If[position===None,factors,Delete[factors,position]]];
(* The product of two ordered Lebesgue integrations: binders and domains are
   concatenated and convergence conditions are joined; the merged integral is
   continued meromorphically from that joint domain. *)
scalarMergeBindings[None,binding_] := binding;
scalarMergeBindings[binding_,None] := binding;
scalarMergeBindings[left_Association,right_Association] := <|
  "Variables"->Join[left["Variables"],right["Variables"]],
  "Domains"->Join[left["Domains"],right["Domains"]],
  "Properties"-><|"ConvergenceConditions"->DeleteDuplicates@Join[
    Lookup[left["Properties"],"ConvergenceConditions",{}],
    Lookup[right["Properties"],"ConvergenceConditions",{}]]|>|>;

(* Indexed is an ordinary vector component. A supplied linear functional
   acts on formal vector polynomials before scalar invariant substitutions. *)
scalarSubstituteCoordinates[expression_,rules_List] := Module[{components,body},
  components=Cases[rules,Rule[Indexed[v_Symbol,{1}],value_]:>(v->value)];
  body=If[components==={},expression,expression/.Indexed[v_,{1}]:>Expand[v/.components]];
  integralRenameBound[body,DeleteCases[rules,Rule[_Indexed,_]]]
];

(* Algebraic algorithms use scalar indeterminates for constant vector
   contractions/components. This is coefficient substitution, with an exact
   inverse; it neither interprets nor reconstructs a physical expression. *)
scalarIntegralData[expression_,variables_List,conditions_,domains_List:{}] := Module[
  {constants,symbols,rules},
  constants=DeleteDuplicates@Cases[{expression,conditions,domains},
    x:(_Dot|_Indexed)/;FreeQ[x,Alternatives@@variables]:>x,{0,Infinity}];
  symbols=Table[executionSymbol["scalarCoefficient"],Length[constants]];
  rules=Thread[constants->symbols];
  <|"Expression"->(expression/.rules),"Conditions"->(conditions/.rules),
    "Domains"->(domains/.rules),"RestoreRules"->Thread[symbols->constants]|>
];

MathematicalIntegral::usage = "MathematicalIntegral[id,data] is a fully defined mathematical integral delivered by stage 02. Expression uses ordinary Wolfram arithmetic; Integration, Geometry, Parameters, Constraints and Assumptions define its mathematical problem. Origin is separate provenance and is omitted before solver dispatch.";
ScalarIntegral::usage = "ScalarIntegral[variables,domains,expression,<|\"ConvergenceConditions\"->conditions|>] specifies ordered scalar Lebesgue integrations. Its value is the meromorphic continuation from the domain where the conditions hold. Its integrand is an ordinary Wolfram expression. Stage files store it as Inactive[Integrate][expression,{variable,lower,upper},...,Assumptions->conditions].";
BoundaryValuePower::usage = "BoundaryValuePower[base,power,sign,width] denotes (base + I sign width epsilon)^power at epsilon -> 0 from above. Width and sign remain explicit until the enclosing distributional integral admits the boundary limit. Stage files store (base + I sign width epsilon)^power inside Inactive[Limit][expression,epsilon->0,Direction->\"FromAbove\"] around the enclosing integrals.";
VectorDelta::usage = "VectorDelta[projectedVector,dimension] is the delta distribution on the explicitly supplied projected subspace, with its Euclidean Lebesgue measure. The corresponding mathematical constraint provides the projector and metric.";
