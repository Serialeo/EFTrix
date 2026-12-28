(* Exact scalar arithmetic with shared, explicitly declared functions.
   The dynamic table belongs to one calculation. A function has no installed
   DownValues: substitution changes its arguments, while mathematical
   consumers visit its definition once at the argument values they need.
   Definitions use ordinary Function and arithmetic and are exported with
   the result's reachable dependency closure. *)
ClearAll[$scalarFunctions,$scalarFunctionLocalTable,$scalarFunctionLocalCount,
  scalarFunctionQ,scalarFunctionBody,scalarFunctionDefine,
  scalarFunctionEvaluate,scalarFunctionHeadQ,
  scalarFunctionCollect,scalarFunctionDefinitions,scalarFunctionShare];
$scalarFunctionLocalTable=None;
$scalarFunctionLocalCount=0;

ClearAll[WithScalarFunctions];
WithScalarFunctions::usage = "WithScalarFunctions[<|head -> Function[...], ...|>, body] evaluates body with the supplied exact scalar function definitions, then restores the enclosing scope.";
SetAttributes[WithScalarFunctions,HoldRest];
WithScalarFunctions[functions_Association,body_] := Block[{$scalarFunctions=functions},body];

scalarFunctionQ[e_] := AssociationQ[$scalarFunctions] && KeyExistsQ[$scalarFunctions,Head[e]];
scalarFunctionBody[e_] := $scalarFunctions[Head[e]]@@(List@@e);
scalarFunctionHeadQ[h_] := MemberQ[{Plus,Times,Power},h] ||
  (Head[h]===Symbol && Context[h]==="System`" && MemberQ[Attributes[h],NumericFunction]);

(* Name arithmetic only when two uses exceed its calls and declaration.
   Products and powers retain their factorization in the definition. The content name is
   independent of the process and of the names of its scalar arguments.
   Within a worker-local expansion whose scalar functions are eliminated before
   returning ($scalarFunctionLocalTable bound to an association), deduplicate
   definitions by exact table lookup instead of computing SHA-256 hashes. *)
scalarFunctionDefine[e_] := Module[{variables,arguments,definition,name},
  If[!AssociationQ[$scalarFunctions] || !MemberQ[{Plus,Times,Power},Head[e]],Return[e]];
  If[LeafCount[e]<=10,Return[e]];
  (* Scalar arithmetic and special functions keep their exact definitions
     and branches. Integral binders, regular factors and distributions stay
     visible to the item planner; they are never named inside a sum. *)
  If[!FreeQ[e,q_/;!AtomQ[q] && !scalarFunctionHeadQ[Head[q]] && !scalarFunctionQ[q]],Return[e]];
  variables=DeleteDuplicates@Cases[Level[e,{-1},Heads->False],
    s_Symbol/;Context[s]=!="System`"];
  If[LeafCount[e]<=3 Length[variables]+7,Return[e]];
  arguments=Table[Symbol["EFTrix`FunctionArguments`a"<>ToString[i]],{i,Length[variables]}];
  definition=Function@@{arguments,e/.Dispatch[Thread[variables->arguments]]};
  If[AssociationQ[$scalarFunctionLocalTable],
    name=Lookup[$scalarFunctionLocalTable,Key[definition],None];
    If[name===None,
      name=Symbol["EFTrix`ScalarFunctions`tmp$"<>ToString[++$scalarFunctionLocalCount]];
      With[{symbol=name},SetAttributes[symbol,Temporary]];
      $scalarFunctionLocalTable[definition]=name;
      $scalarFunctions[name]=definition],
    name=Symbol["EFTrix`ScalarFunctions`f"<>IntegerString[Hash[definition,"SHA256"],36]];
    With[{symbol=name},SetAttributes[symbol,Temporary]];
    $scalarFunctions[name]=definition];
  name@@variables
];

(* Common-subexpression elimination on a completed mathematical object.
   Count incoming uses of distinct nodes, rather than walking every copy
   of a shared subtree. A named node contributes its body once; unnamed
   parents pass their multiplicity to their children. Only repeated arithmetic
   are candidates, and the definition constructor retains power branches.
   Postorder construction ensures every dependency is already declared. *)
scalarFunctionShare[e_] := Module[{ids=<||>,nodes=<||>,arithmetic=<||>,next=0,build,root,uses=<||>,shared=<||>,values=<||>,q,children,n,v},
 If[!AssociationQ[$scalarFunctions],Return[e]];
 WithCleanup[
  build[t_] := Lookup[ids,Key[t],Module[{parts,id},
    parts=If[AtomQ[t],{},build/@(List@@t)];id=++next;
    ids[t]=id;nodes[id]={t,parts};
    arithmetic[id]=AtomQ[t] || ((scalarFunctionHeadQ[Head[t]] || scalarFunctionQ[t]) && And@@(arithmetic/@parts));id]];
  root=build[e];uses[root]=1;
  Do[{q,children}=nodes[i];n=Lookup[uses,i,0];
    shared[i]=n>1 && MemberQ[{Plus,Times,Power},Head[q]] && arithmetic[i];
    Do[uses[c]=Min[2,Lookup[uses,c,0]+If[shared[i],1,n]],{c,children}],{i,next,1,-1}];
  Do[{q,children}=nodes[i];v=If[AtomQ[q],q,Head[q]@@(values/@children)];
    values[i]=If[shared[i],scalarFunctionDefine[v],v],{i,next}];
  values[root],Clear[build,ids,nodes,arithmetic,uses,shared,values]]
];

(* Evaluate at the supplied point before substituting definitions. In
   particular, exact numerical zero certificates never treat a defined
   function as an independent indeterminate. Each instantiated node is
   evaluated once. The optional operation acts on the evaluated arithmetic
   nodes, e.g. a rational normal form for a requested integration coefficient. *)
scalarFunctionEvaluate[e_,rules_List:{},operation_:Identity] := Module[{go,memo=<||>},
 WithCleanup[
  go[q_] := Lookup[memo,Key[q],memo[q]=Which[
    scalarFunctionQ[q],go[scalarFunctionBody[q]],
    AtomQ[q],q,
    Head[q]===Function,operation[Function@@(go/@(List@@q))],
    True,operation[Map[go,q]]]];
  go[e/.rules],Clear[go,memo]]
];

(* Visit a dependency graph without reproducing its expression tree. *)
scalarFunctionCollect[e_,pattern_] := Module[{go,match,seen=<||>,found={}},
 WithCleanup[
  (* Bind the pattern before defining the visitor: its pattern variables
     must not be captured by the visitor's argument pattern. *)
  match=MatchQ[#,pattern]&;
  go[q_] := If[!KeyExistsQ[seen,q],seen[q]=True;
    If[match[q],AppendTo[found,q]];
    If[scalarFunctionQ[q],go[scalarFunctionBody[q]],If[!AtomQ[q],Scan[go,List@@q]]]];
  go[e];found,Clear[go,match,seen]]
];
