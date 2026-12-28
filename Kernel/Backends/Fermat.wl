(* Exact normal forms of rational expressions by Fermat. Each expression is
   written as the graph of its distinct sums, products and integer powers;
   every other subexpression, symbols included, is a variable adjoined to
   the rationals, so that the normal form is an identity for any values of
   them. Fermat returns each expression as numerator/denominator, their
   greatest common divisor cancelled; it is read back with the variables
   replaced by their subexpressions. The process runs in its own workspace
   under the job directory of the configured backend (FermatExecutable,
   JobDirectory). Fermat adjoins at most $fermatVariableLimit variables:
   expressions are sent in batches within that bound, and an expression
   that alone exceeds it is not of this form (None). The program reaches
   Fermat through a pipe: after an error Fermat rereads an input file from
   its start, endlessly, while from a pipe it continues to the final &q.
   Disable the fast probabilistic exact-division test: Fermat 7.9b can
   raise an internal poly_mult error in that test for rational inputs. *)
ClearAll[fermatProgram,fermatAtoms,fermatBatchForms,fermatNormalForms,$fermatVariableLimit];
$fermatVariableLimit=150;

(* The subexpressions an expression adjoins as variables. *)
fermatAtoms[q_] := Which[
  MatchQ[q,_Integer|_Rational],{},
  Head[q]===Plus || Head[q]===Times,Union@@(fermatAtoms/@List@@q),
  Head[q]===Power && IntegerQ[q[[2]]],fermatAtoms[q[[1]]],
  True,{q}];

(* {program, subexpressions of the adjoined variables fm1, fm2, ..} *)
fermatProgram[expressions_List] := Module[
  {variables=<||>,nodes=<||>,variable,go,lines,results,uses,release,program},
  variable[q_] := Lookup[variables,Key[q],variables[q]="fm"<>ToString[Length[variables]+1]];
  go[q_Integer] := If[q<0,"("<>ToString[q]<>")",ToString[q]];
  go[q_Rational] := "("<>ToString[Numerator[q]]<>"/"<>ToString[Denominator[q]]<>")";
  go[q_] := If[Head[q]===Plus || Head[q]===Times || (Head[q]===Power && IntegerQ[q[[2]]]),
    Lookup[nodes,Key[q],Module[{rhs,args},
      args=If[Head[q]===Power,{go[q[[1]]]},go/@List@@q];
      rhs=Switch[Head[q],
        Plus,"("<>StringRiffle[args,"+"]<>")",
        Times,"("<>StringRiffle[args,"*"]<>")",
        Power,With[{base=First[args],k=q[[2]]},If[k<0,"(1/("<>base<>"^"<>ToString[-k]<>"))","("<>base<>"^"<>ToString[k]<>")"]]];
      nodes[q]="v"<>ToString[Length[nodes]+1];
      Sow[{nodes[q],rhs,Select[args,StringStartsQ[#,"v"]&]}];nodes[q]]],
    variable[q]];
  {results,lines}=Reap[go/@expressions];
  lines=If[lines==={},{},First[lines]];
  (* Retain a shared intermediate only through its last use. The final
     expressions count as uses too, so they survive until printed. Keeping
     the entire polynomial graph alive can dwarf the final normal forms. *)
  uses=Counts[Join[Flatten[If[lines==={},{},lines[[All,3]]]],Select[results,StringStartsQ[#,"v"]&]]];
  release[name_] := If[KeyExistsQ[uses,name],
    uses[name]=uses[name]-1;If[uses[name]===0,{name<>":=0"},{}],{}];
  program=Join@@Map[Join[{#[[1]]<>":="<>#[[2]]},Join@@(release/@#[[3]])]&,lines];
  {StringRiffle[Join[{"&_t","&(d=0)","&(t=0)","&U","&(_s=0)"},("&(J="<>#<>")"&/@Values[variables]),{"&N"},
      program,
      Join@@MapIndexed[Join[{"!('FM"<>ToString[First[#2]]<>"BEGIN',"<>#1<>",'FM"<>ToString[First[#2]]<>"END')"},release[#1]]&,results],
      {"&q",""}],"\n"],
    Keys[variables]}
];

(* The normal forms of the expressions, None for an expression with more
   variables than Fermat adjoins, or the failure of a process. *)
fermatNormalForms[{},_Association] := {};
fermatNormalForms[expressions_List,backend_Association] := Module[
  {atoms=fermatAtoms/@expressions,fits,batches={},current={},union={},forms,results},
  fits=Select[Range[Length[expressions]],Length[atoms[[#]]]<=$fermatVariableLimit&];
  Do[With[{next=Union[union,atoms[[i]]]},
      If[Length[next]>$fermatVariableLimit,AppendTo[batches,current];current={i};union=atoms[[i]],
        AppendTo[current,i];union=next]],{i,fits}];
  If[current=!={},AppendTo[batches,current]];
  results=ConstantArray[None,Length[expressions]];
  Do[forms=fermatBatchForms[expressions[[batch]],backend];
    If[FailureQ[forms],Return[forms,Module]];
    results[[batch]]=forms,{batch,batches}];
  results
];

fermatBatchForms[expressions_List,backend_Association] := Module[{program,subexpressions,response,output,names,texts,
    executable=ExpandFileName[backend["FermatExecutable"]]},
  {program,subexpressions}=fermatProgram[expressions];
  response=executionWithOwnedWorkspace[backend["JobDirectory"],"fermat",Function[{workspace,write,run},
    With[{path=write["input.txt",program]},executionCaptureProcess[run,
      {"/bin/sh","-c","cat \"$2\" | \"$1\"","eftrix-fermat",executable,path}]]]];
  If[FailureQ[response],Return[response]];
  If[response["ExitCode"]=!=0 || StringContainsQ[response["StandardOutput"],"***"],
    Return[Failure["FermatProcessFailed",<|"ExitCode"->response["ExitCode"],
      "StandardOutput"->response["StandardOutput"],"StandardError"->response["StandardError"]|>]]];
  output=response["StandardOutput"];
  names=Table[Symbol["EFTrix`Private`Fermat`fm"<>ToString[i]],{i,Length[subexpressions]}];
  (* Extract all tagged normal forms in one linear scan over output instead of
     repeatedly searching from the start of a multi-megabyte buffer. *)
  texts=StringCases[output,
    "FM"~~DigitCharacter..~~"BEGIN"~~body:Shortest[___]~~"FM"~~DigitCharacter..~~"END":>
      StringDelete[body,{"`","\n","\r"}]];
  If[Length[texts]=!=Length[expressions],
    Return[Failure["FermatOutputIncomplete",<|"Expected"->Length[expressions],"Parsed"->Length[texts]|>]]];
  With[{rules=Dispatch[Thread[names->subexpressions]]},
    Block[{$Context="EFTrix`Private`Fermat`",$ContextPath={"System`"}},
      Map[ToExpression[#,InputForm]&,texts]/.rules]]
];
