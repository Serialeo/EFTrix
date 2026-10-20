(* Exact normal forms of rational expressions by Fermat. Each expression is
   written as the graph of its distinct sums, products and integer powers;
   every other subexpression, symbols included, is a variable adjoined to
   the rationals, so that the normal form is an identity for any values of
   them. Fermat returns each expression as numerator/denominator, their
   greatest common divisor cancelled; it is read back with the variables
   replaced by their subexpressions. The process runs in its own workspace
   under the job directory of the configured backend (FermatExecutable,
   JobDirectory). *)
ClearAll[fermatProgram,fermatNormalForms];

(* {program, subexpressions of the adjoined variables fm1, fm2, ..} *)
fermatProgram[expressions_List] := Module[{variables=<||>,nodes=<||>,variable,go,lines,results},
  variable[q_] := Lookup[variables,Key[q],variables[q]="fm"<>ToString[Length[variables]+1]];
  go[q_Integer] := If[q<0,"("<>ToString[q]<>")",ToString[q]];
  go[q_Rational] := "("<>ToString[Numerator[q]]<>"/"<>ToString[Denominator[q]]<>")";
  go[q_] := If[Head[q]===Plus || Head[q]===Times || (Head[q]===Power && IntegerQ[q[[2]]]),
    Lookup[nodes,Key[q],Module[{rhs},
      rhs=Switch[Head[q],
        Plus,"("<>StringRiffle[go/@List@@q,"+"]<>")",
        Times,"("<>StringRiffle[go/@List@@q,"*"]<>")",
        Power,With[{base=go[q[[1]]],k=q[[2]]},If[k<0,"(1/("<>base<>"^"<>ToString[-k]<>"))","("<>base<>"^"<>ToString[k]<>")"]]];
      nodes[q]="v"<>ToString[Length[nodes]+1];
      Sow[nodes[q]<>":="<>rhs];nodes[q]]],
    variable[q]];
  {results,lines}=Reap[go/@expressions];
  {StringRiffle[Join[{"&(d=0)","&(t=0)","&U","&(_s=0)"},("&(J="<>#<>")"&/@Values[variables]),{"&N"},
      If[lines==={},{},First[lines]],
      MapIndexed["!('FM"<>ToString[First[#2]]<>"BEGIN',"<>#1<>",'FM"<>ToString[First[#2]]<>"END')"&,results],{"&q",""}],"\n"],
    Keys[variables]}
];

(* The normal forms of the expressions, or the failure of the process. *)
fermatNormalForms[{},_Association] := {};
fermatNormalForms[expressions_List,backend_Association] := Module[{program,subexpressions,response,output,names,
    executable=ExpandFileName[backend["FermatExecutable"]]},
  {program,subexpressions}=fermatProgram[expressions];
  response=executionWithOwnedWorkspace[backend["JobDirectory"],"fermat",Function[{workspace,write,run},
    With[{path=write["input.txt",program]},executionCaptureProcess[run,
      {"/bin/sh","-c","exec \"$1\" < \"$2\"","eftrix-fermat",executable,path}]]]];
  If[FailureQ[response],Return[response]];
  If[response["ExitCode"]=!=0 || StringContainsQ[response["StandardOutput"],"***"],
    Return[Failure["FermatProcessFailed",<|"ExitCode"->response["ExitCode"],
      "StandardOutput"->StringTake[response["StandardOutput"],UpTo[2000]],"StandardError"->response["StandardError"]|>]]];
  output=response["StandardOutput"];
  names=Table[Symbol["EFTrix`Private`Fermat`fm"<>ToString[i]],{i,Length[subexpressions]}];
  With[{rules=Dispatch[Thread[names->subexpressions]]},
    Table[With[{text=StringDelete[StringTake[output,{
          StringPosition[output,"FM"<>ToString[i]<>"BEGIN",1][[1,2]]+1,
          StringPosition[output,"FM"<>ToString[i]<>"END",1][[1,1]]-1}],{"`","\n","\r"}]},
        Block[{$Context="EFTrix`Private`Fermat`",$ContextPath={"System`"}},ToExpression[text,InputForm]]/.rules],
      {i,Length[expressions]}]]
];
