(* A finite interval is the Riemann--Liouville integral at its upper end.
   The configured Wolfram package evaluates that operator. This adapter
   changes coordinates and separates its endpoint weight; it contains no
   antiderivatives or special-function evaluation formulas. *)
fractionalDomainQ[required_, conditions_] := Module[
  {symbols, realDomain, realParts, parts, rules, assumption, conclusion},
  If[conditions === False, Return[False]];
  If[TrueQ[Simplify[required, Assumptions -> conditions]], Return[True]];
  realParts = DeleteDuplicates@Cases[{required, conditions}, _Re | _Im, Infinity];
  parts = Table[Unique["realPart$",{Temporary}], Length[realParts]];
  rules = Thread[realParts -> parts];
  assumption = (conditions /. rules) && Element[parts, Reals];
  conclusion = required /. rules;
  symbols = DeleteDuplicates@Cases[{conclusion, assumption},
    symbol_Symbol /; Context[symbol] =!= "System`", Infinity];
  (* Simplify need not discharge polynomial implications, even when it can
     reduce both sides. Establish reality before using real quantifier
     elimination; never silently assume complex parameters to be real. *)
  If[! TrueQ[Reduce[assumption && Not[Element[symbols, Reals]],
      symbols, Complexes] === False], Return[False]];
  realDomain = Reduce[assumption, symbols, Reals];
  If[realDomain === False, Return[False]];
  TrueQ[Reduce[realDomain && Not[conclusion], symbols, Reals] === False]
];

fractionalIntegrate[expression_, variable_Symbol, {lower_, upper_}, conditions_, evaluate_] := Module[
  {x, width, kernel, factors, endpoint, order, body, value, path, domain,
   bases, powers, coefficients, upperCoefficients, multiplicities, positive, symbols,
   polynomial, condition, initial, activated, exponentials, exponential, exponentialOffset, fourierVariable,frequency,density},
  If[!FreeQ[{lower,upper},variable|Infinity|-Infinity],Return[None]];
  width = upper - lower;
  If[! TrueQ[Simplify[Element[{lower, upper}, Reals] && width > 0,
      Assumptions -> conditions]], Return[None]];
  x = Unique["fractionalCoordinate$",{Temporary}];
  kernel = expression /. variable -> lower + width x;
  (* Collect only polynomial bases, without expanding or cancelling their
     principal powers. Cancel of the whole integrand can split a symbolic
     exponent into integer and noninteger parts and defeat the package. *)
  kernel = kernel /. HoldPattern[Power[base_, power_]] /;
      ! FreeQ[base, x] && PolynomialQ[base, x] :> Collect[base, x, Factor]^power;
  factors = If[Head[kernel] === Times, List @@ kernel, {kernel}];
  (* An exponential of an affine polynomial is bounded on this compact
     interval, including for complex coefficients. It changes no endpoint
     convergence power and belongs to the native fractional-derivative
     engine, not the external package's incorrect Meijer conversion. *)
  exponentials=Select[factors,MatchQ[#,HoldPattern[Power[E,arg_]] /;
    PolynomialQ[arg,x] && Exponent[arg,x]<=1]&];
  factors=Select[factors,!MemberQ[exponentials,#]&];
  bases = If[Head[#] === Power, First[#], #] & /@ factors;
  powers = If[Head[#] === Power, Last[#], 1] & /@ factors;
  If[! FreeQ[powers, x] || ! AllTrue[bases, PolynomialQ[#, x] &], Return[None]];
  (* Establish the ordinary integral before using its meromorphic expression.
     Resolve positivity with abstract polynomial coefficients, then restore
     their exact values. This avoids eliminating external kinematics along
     with the single integration coordinate. Endpoint multiplicities give
     the complete local convergence powers. *)
  domain = True; multiplicities = {};
  Do[
    polynomial = bases[[i]];
    coefficients = Factor /@ CoefficientList[polynomial, x];
    upperCoefficients = Factor /@ CoefficientList[polynomial /. x -> 1 - x, x];
    If[AllTrue[coefficients, # === 0 &], Return[None]];
    AppendTo[multiplicities, {
      First[FirstPosition[(# =!= 0 &) /@ coefficients, True]] - 1,
      First[FirstPosition[(# =!= 0 &) /@ upperCoefficients, True]] - 1}];
    symbols = Table[Unique["polynomialCoefficient$",{Temporary}], Length[coefficients]];
    positive = Resolve[ForAll[x, 0 < x < 1,
      Sum[symbols[[j]] x^(j - 1), {j, Length[symbols]}] > 0], Reals];
    condition = positive /. Thread[symbols -> coefficients];
    domain = domain && Element[coefficients, Reals] && condition &&
      coefficients[[multiplicities[[-1, 1]] + 1]] != 0 &&
      upperCoefficients[[multiplicities[[-1, 2]] + 1]] != 0,
    {i, Length[bases]}];
  initial = domain && And @@ Thread[Re[powers].multiplicities > {-1, -1}];
  If[! fractionalDomainQ[initial, conditions], Return[None]];
  (* A base without zeros on the closed interval is the product of its affine
     factors over its roots. Each factor 1-x/r starts at 1 and never vanishes
     there, and a conjugate pair runs along conjugate segments, so their
     principal arguments cancel. Hence P^p=P(0)^p Product[(1-x/r)^p] exactly
     on the interval, and the package receives affine powers. *)
  factors = Flatten@MapThread[Function[{factor, base, power, multiplicity},
    Module[{roots},
      If[multiplicity =!= {0, 0} || Exponent[base, x] < 2, Return[factor, Module]];
      roots = x /. Quiet@Solve[base == 0, x];
      If[! FreeQ[roots, Root] || Length[roots] =!= Exponent[base, x], factor,
        {(base /. x -> 0)^power, (1 - x/#)^power & /@ roots}]]],
    {factors, bases, powers, multiplicities}];
  bases = If[Head[#] === Power, First[#], #] & /@ factors;
  powers = If[Head[#] === Power, Last[#], 1] & /@ factors;
  endpoint = Flatten@Position[bases, 1 - x, {1}, Heads -> False];
  order = 1 + Total[powers[[endpoint]]];
  If[! TrueQ[Simplify[Re[order] > 0, Assumptions -> conditions]], Return[None]];
  body = Times @@ Delete[factors, List /@ endpoint];
  If[exponentials=!={},
    (* Exp[c + k x] = Exp[c] Exp[k x] has no branch qualification.
       Keep the constant outside FractionalD so its affine-exponential
       input is not hidden behind an unevaluated coordinate translation. *)
    exponential=Total[Last/@exponentials];
    exponentialOffset=exponential/.x->0;
    exponential=Expand[exponential-exponentialOffset];
    If[TrueQ[Simplify[Element[-I Coefficient[exponential,x],Reals],Assumptions->conditions]],
      (* Center a compact oscillatory Euler density before its native Fourier
         transform. This keeps symmetric weights in the 0F1/Bessel class,
         whose Mellin moments are consumed by the outer transform backend. *)
      fourierVariable=Unique["fourierCoordinate$",{Temporary}];
      frequency=Unique["fourierFrequency$",{Temporary}];
      density=FullSimplify[(body (1-x)^(order-1)/2)/.x->(1+fourierVariable)/2,
        Assumptions->conditions&&-1<fourierVariable<1];
      value=executionLogSpan["CompactFourierIntegral",<||>,
        FourierTransform[density HeavisideTheta[1-fourierVariable^2],fourierVariable,frequency,
          FourierParameters->{1,1},Assumptions->conditions&&Element[frequency,Reals],
          GenerateConditions->True]];
      If[FailureQ[value],Return[value]];
      If[MemberQ[{$Failed,$Aborted},value],Return[Failure["CompactFourierTransformFailed",<||>]]];
      If[completeQ[value] && FreeQ[value,_FourierTransform|fourierVariable],
        Return[width Exp[exponentialOffset+Coefficient[exponential,x]/2] *
          (value/.frequency->-I Coefficient[exponential,x]/2)]]];
    value=executionLogSpan["FractionalExponentialIntegral",<|"Order"->ToString[order,InputForm]|>,
      Block[{$Assumptions=conditions&&0<x<1},FractionalD[body Exp[exponential],{x,-order}]]];
    If[FailureQ[value],Return[value]];
    If[MemberQ[{$Failed,$Aborted},value],Return[Failure["FractionalDerivativeFailed",<||>]]];
    If[!completeQ[value] || !FreeQ[value,_FractionalD],Return[None]];
    value=width Gamma[order] Exp[exponentialOffset](value/.x->1);
    Return[If[completeQ[value] && FreeQ[value,x],value,None]]];
  If[!KeyExistsQ[request["Packages"],"SpecialFunctions"],Return[None]];
  path = request["Packages"]["SpecialFunctions"];
  If[DownValues[WolframAlphaMath`SpecialFunctionsAndCalculus`FractionalOrderD] === {},
    Block[{$Context = "Global`", $ContextPath = {"Global`", "System`"}}, Get[path]]];
  If[DownValues[WolframAlphaMath`SpecialFunctionsAndCalculus`FractionalOrderD] === {},
    Return[Failure["SpecialFunctionsPackageLoadFailed", <||>]]];
  value = WolframAlphaMath`SpecialFunctionsAndCalculus`FractionalOrderD[body, {x, -order}];
  (* This package version converts its internal MeijerM convention to the
     System MeijerG convention incorrectly for some inputs. For example its
     order -1 result for (1-x^2)^(-1/2) differentiates to (1+x)^(-1/2).
     Do not activate or accept that representation; native integration still
     receives the original problem. *)
  If[! FreeQ[value, MeijerG | FoxH], Return[None]];
  (* Only activate actual System special functions. Pending integrals, sums,
     limits or package calls remain unresolved and cannot become a value. *)
  activated = Activate[value, AppellF1 | Hypergeometric2F1 | HypergeometricPFQ |
    Hypergeometric2F1Regularized | HypergeometricPFQRegularized];
  (* The package may provide exact native sums or integrals rather than
     an already evaluated special function. Consume those actual operations
     with the same scoped evaluator before specializing the upper endpoint.
     No package-private call or the known incorrect Meijer conversion is used. *)
  activated=evaluate[activated,conditions&&0<x<1];
  If[FailureQ[activated],Return[activated]];
  If[!completeQ[activated] ||
      !FreeQ[activated,head_[___] /; Head[head]===Symbol && Context[head]=!="System`"],Return[None]];
  value=If[FreeQ[activated,ConditionalExpression[_,condition_] /; !FreeQ[condition,x]],
    activated/.x->1,
    Limit[activated,x->1,Direction->"FromBelow",Assumptions->conditions]];
  If[FailureQ[value],Return[value]];
  value=width Gamma[order] value;
  If[completeQ[value] && FreeQ[value,x|_Limit],value,None]
];
