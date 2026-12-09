"""Patch pySecDec's write_integrand.frm template for batch call handling.

Upstream write_integrand.frm labels calls, tests single-term inlining, and
resolves call dependencies one call per FORM .sort module, sorting large
expressions repeatedly. It also scans dead calIDerivatives and compiled
numerators across all argument depths and wraps/unwraps calls through
SecDecInternalfDUMMYContainer.

This module replaces those loops with:
- Once-per-sector classification of non-calI, insertable, and multi-term
  functions (skipping dead calIDerivatives and compiled numerators).
- Fast-skip for identically zero orders when contour deformation is absent.
- Batched call collection with per-depth occurs guards, narrow wrapper-only
  Argument descent (contourDeformation == 0), batched expansion, and direct
  substitution without SecDecInternalfDUMMYContainer.
- Batched single-term call inlining with expression/toOptimize hidden.
- Batched symbol collection with per-function knownCalls and direct argument
  accumulation.
- Streaming dependency scan (shrinking toOptimize to unique (label, call)
  pairs), streaming parseNext construction, single-.sort batched output
  extraction, and batched label/dependency cleanup.
"""


def _replace_once(text: str, old: str, new: str) -> str:
    count = text.count(old)
    if count != 1:
        raise ValueError(f"Expected 1 occurrence of template block, found {count}: {old[:80]!r}")
    return text.replace(old, new, 1)


def _replace_span(text: str, start_marker: str, end_marker: str, new: str, *, include_end: bool = True) -> str:
    start = text.index(start_marker)
    end = text.index(end_marker, start)
    if include_end:
        end += len(end_marker)
    return text[:start] + new + text[end:]


def patch_write_integrand(template: str) -> str:
    """Return an optimized version of pySecDec's write_integrand.frm."""
    # 1. Fast-skip nullify when no known-zero functions exist, and add a
    #    wrapper-only Argument descent helper for contourDeformation == 0.
    template = _replace_once(
        template,
        """#redefine knownZeroFunctions ""
#procedure nullify
  #Do depth = 0, `insertionDepth'
    #call beginArgumentDepth(`depth')
      #Do zeroFunction = {`knownZeroFunctions',}
        #If x`zeroFunction' != x
          Id `zeroFunction'(?args) = 0;
        #EndIf
      #EndDo
    #call endArgumentDepth(`depth')
  #EndDo
#endProcedure""",
        """#redefine knownZeroFunctions ""
#redefine hasKnownZeroFunctions "0"
#procedure nullify
  #If `hasKnownZeroFunctions'
    #Do depth = 0, `insertionDepth'
      #call beginArgumentDepth(`depth')
        #Do zeroFunction = {`knownZeroFunctions',}
          #If x`zeroFunction' != x
            Id `zeroFunction'(?args) = 0;
          #EndIf
        #EndDo
      #call endArgumentDepth(`depth')
    #EndDo
  #EndIf
#endProcedure
#procedure beginWrapDepth(d)
  #If `contourDeformation'
    #call beginArgumentDepth(`d')
  #Else
    #Do recursiveDepth = 1, `d'
      Argument log, exp, sqrt, SecDecInternalPow, SecDecInternalDenominator, SecDecInternalLogSum;
    #EndDo
  #EndIf
#endProcedure""",
    )

    # 2. Classify functions once per sector during zeroCheck: exclude dead
    #    calIDerivatives (eliminated by insertCalI), detect functions not
    #    defined in insertOther (such as compiled numerators and LogSum), and
    #    separate single-term definitions from multi-term insertable ones.
    template = _replace_span(
        template,
        "* Find functions that are equal to zero regardless of their arguments\n",
        "drop zeroCheck;\n",
        r"""* Find functions that are equal to zero regardless of their arguments,
* and classify functions by whether their insertProcedure actually defines
* them or produces multiple terms.
#Do calIFunc = {`calIDerivatives',}
  #If x`calIFunc' != x
    #define isCalIDeriv`calIFunc' "1"
  #EndIf
#EndDo
#redefine zeros ""
#Do regulator = {`regulators'}
  #redefine zeros "`zeros',0"
#EndDo
#redefine nonCalIFunctions ""
#redefine hasNonCalIFunctions "0"
#redefine definedOther ""
#redefine hasDefinedOther "0"
#redefine insertableOther ""
#redefine hasInsertableOther "0"
#redefine insertableDecomposed ""
#redefine hasInsertableDecomposed "0"
#redefine hasInsertableDeformed "0"
#redefine groupOfFunctionsToConsider "decomposedPolynomialDerivatives,functions"
#If `contourDeformation'
  #redefine groupOfFunctionsToConsider "`groupOfFunctionsToConsider',deformedIntegrationVariableDerivativeFunctions"
#EndIf
#Do functionsToConsider = {`groupOfFunctionsToConsider'}
  #If `functionsToConsider' == decomposedPolynomialDerivatives
    #redefine insertProcedure "insertDecomposed"
  #ElseIf `functionsToConsider' == functions
    #redefine insertProcedure "insertOther"
  #Else
    #redefine insertProcedure "insertDeformedIntegrationVariables"
  #EndIf

  #$counter = 0;
  #Do function = {``functionsToConsider'',}
    #If x`function' != x
      #redefine skipZeroCheck "0"
      #If `functionsToConsider' == functions
        #IfDef `isCalIDeriv`function''
          #redefine skipZeroCheck "1"
        #EndIf
      #EndIf
      #If `skipZeroCheck' == 0
        Local zeroCheck = `function'(`integrationVariables'`zeros');
        #call `insertProcedure'
        multiply replace_(I,i_);
        #redefine stillOccurs "0"
        if ( occurs(`function') ) redefine stillOccurs "1";
        .sort

        #If termsin(zeroCheck)
          #$counter = $counter + 1;
          #If `$counter' == 1
            #redefine knownNonzeroFunctionsThisGroup "`function'"
          #Else
            #redefine knownNonzeroFunctionsThisGroup "`knownNonzeroFunctionsThisGroup',`function'"
          #EndIf
          #If `functionsToConsider' == decomposedPolynomialDerivatives
            #If (termsin(zeroCheck) > 1) || (`contourDeformation' == 1)
              #If `hasInsertableDecomposed'
                #redefine insertableDecomposed "`insertableDecomposed',`function'"
              #Else
                #redefine insertableDecomposed "`function'"
                #redefine hasInsertableDecomposed "1"
              #EndIf
            #EndIf
          #ElseIf `functionsToConsider' == functions
            #If `hasNonCalIFunctions'
              #redefine nonCalIFunctions "`nonCalIFunctions',`function'"
            #Else
              #redefine nonCalIFunctions "`function'"
              #redefine hasNonCalIFunctions "1"
            #EndIf
            #If `stillOccurs' == 0
              #If `hasDefinedOther'
                #redefine definedOther "`definedOther',`function'"
              #Else
                #redefine definedOther "`function'"
                #redefine hasDefinedOther "1"
              #EndIf
              #If (termsin(zeroCheck) > 1) || (`contourDeformation' == 1)
                #If `hasInsertableOther'
                  #redefine insertableOther "`insertableOther',`function'"
                #Else
                  #redefine insertableOther "`function'"
                  #redefine hasInsertableOther "1"
                #EndIf
              #EndIf
            #EndIf
          #Else
            #redefine hasInsertableDeformed "1"
          #EndIf
        #Else
          #redefine knownZeroFunctions "`knownZeroFunctions',`function'"
          #redefine hasKnownZeroFunctions "1"
        #EndIf
      #EndIf
    #EndIf
  #EndDo
* ensure at least two functions (nasty edge cases for #Do loops otherwise)
  #If `$counter' == 0
    #redefine `functionsToConsider' "SecDecInternalfDUMMYNONEXISTENT1,SecDecInternalfDUMMYNONEXISTENT2"
  #ElseIf `$counter' == 1
    #redefine `functionsToConsider' "`knownNonzeroFunctionsThisGroup',SecDecInternalfDUMMYNONEXISTENT"
  #Else
    #redefine `functionsToConsider' "`knownNonzeroFunctionsThisGroup'"
  #EndIf
#EndDo
drop zeroCheck;
""",
    )

    # 3. Fast-skip identically zero orders (when contourDeformation == 0) and
    #    initialize largestLabel for all active non-calI/decomposed functions.
    template = _replace_once(
        template,
        "  Local expression = expansion[$currentOrder];\n",
        r"""  Local expression = expansion[$currentOrder];
  .sort
  #If (termsin(expression) == 0) && (`contourDeformation' == 0)
    Format rational;
    Format 255;
    #write <sector`sectorID'.info> "@order`shiftedOrderIndex'_integrationVariables="
    #write <sector`sectorID'.info> "@order`shiftedOrderIndex'_deformationParameters="
    #write <sector`sectorID'.info> "@order`shiftedOrderIndex'_integrandBody="
    #write <sector`sectorID'.info> "return( 0);"
    #write <sector`sectorID'.info> "@end"
  #Else
    #Do function = {`decomposedPolynomialDerivatives',`nonCalIFunctions',}
      #If x`function' != x
        #redefine largestLabel`function' "0"
      #EndIf
    #EndDo
""",
    )
    template = _replace_once(
        template,
        """* write the contour deformation optimize functions if required
  #If `contourDeformation'
    #include write_contour_deformation.frm
  #EndIf

#EndDo""",
        """* write the contour deformation optimize functions if required
  #If `contourDeformation'
    #include write_contour_deformation.frm
  #EndIf

  #EndIf
#EndDo""",
    )

    # 4. Batched call collection & insertion without SecDecInternalfDUMMYContainer.
    start = template.index("    #If `insertProcedure' == insertOther\n")
    mid = template.index(
        "    #Do depth = 0, `insertionDepth'\n      #call beginArgumentDepth(`depth')\n        #call `insertProcedure'\n",
        start,
    )
    end = template.index("    .sort\n", mid) + len("    .sort\n")
    new_insert = r"""    #If `insertProcedure' == insertOther
      #redefine functionsToReplace "`insertableOther'"
      #redefine hasInsertable "`hasInsertableOther'"
      #redefine hasDefinedThisPass "`hasDefinedOther'"
      #redefine definedThisPass "`definedOther'"
    #ElseIf `insertProcedure' == insertDeformedIntegrationVariables
      #redefine functionsToReplace "`deformedIntegrationVariableDerivativeFunctions'"
      #redefine hasInsertable "`hasInsertableDeformed'"
      #redefine hasDefinedThisPass "`hasInsertableDeformed'"
      #redefine definedThisPass "`deformedIntegrationVariableDerivativeFunctions'"
    #Else
      #redefine functionsToReplace "`insertableDecomposed'"
      #redefine hasInsertable "`hasInsertableDecomposed'"
      #redefine hasDefinedThisPass "1"
      #redefine definedThisPass "`decomposedPolynomialDerivatives'"
    #EndIf

*   Make sure all labels exist.
    #If `hasInsertable'
    #Do function = {`functionsToReplace',}
      #If x`function' != x
        #IfNDef `largestLabel`function''
          #redefine largestLabel`function' "0"
        #EndIf
      #EndIf
    #EndDo

*   Every distinct call once: collect multi-term calls in one module, batch-
*   expand them while large expressions are hidden, and substitute back
*   directly without SecDecInternalfDUMMYContainer.
    #$calls = 0;
    #$functionCounter = 0;
    #Do function = {`functionsToReplace',}
      #If x`function' != x
        #$functionCounter = $functionCounter + 1;
        #redefine functionNumber`$functionCounter' "`function'"
        #redefine replacements`$functionCounter' ""
        #redefine hasRepl`$functionCounter' "0"
      #EndIf
    #EndDo
    #Do depth = 0, `insertionDepth'
      if ( occurs(`functionsToReplace') );
        #call beginWrapDepth(`depth')
          if ( occurs(`functionsToReplace') );
            #$functionCounter = 0;
            #Do function = {`functionsToReplace',}
              #If x`function' != x
                #$functionCounter = $functionCounter + 1;
                if ( occurs(`function') );
                  repeat;
                    if ( match(once `function'(?SecDecInternalsDUMMY$args)) );
                      $calls = $calls + SecDecInternalfDUMMYwrappedFunctionWithArgs(`$functionCounter', `function'($args));
                      Id once `function'(?SecDecInternalsDUMMY) = SecDecInternalfDUMMYCollected(`$functionCounter', ?SecDecInternalsDUMMY);
                    endif;
                  endrepeat;
                endif;
              #EndIf
            #EndDo
          endif;
        #call endArgumentDepth(`depth')
      endif;
    #EndDo
    ModuleOption,sum,$calls;
    ModuleOption,local,$args;
    .sort:collect;
    hide;
    .sort:hide;
    Local SecDecInternalCalls = $calls;
*   a call gathered n times has the coefficient n
    Multiply 1/coeff_;
    .sort:calls;
    #$newLabels = 0;
    #redefine hasAnyRepl "0"
    #If termsin(SecDecInternalCalls) > 0
      skip; nskip SecDecInternalValues;
      Local SecDecInternalValues = SecDecInternalCalls;
      Id SecDecInternalfDUMMYwrappedFunctionWithArgs(SecDecInternalsDUMMYnumber?, SecDecInternalfDUMMY?(?args)) =
        SecDecInternalfDUMMYwrappedFunctionWithArgs(SecDecInternalsDUMMYnumber, SecDecInternalfDUMMY(?args)) * SecDecInternalfDUMMY(?args);
      #call `insertProcedure'
      Bracket SecDecInternalfDUMMYwrappedFunctionWithArgs;
      .sort:values;
      hide SecDecInternalValues;
      .sort:hideValues;
      #Do call = SecDecInternalCalls
        skip; nskip toUnwrap;
        Local toUnwrap = `call';
        Id,once SecDecInternalfDUMMYwrappedFunctionWithArgs(SecDecInternalsDUMMYnumber?$number, SecDecInternalfDUMMY?(?args$args)) = 1;
        Multiply SecDecInternalValues[`call'];
        #call nullify
        .sort:unwrap;
        drop toUnwrap;
        #redefine calledFunction "`functionNumber`$number''"
        #redefine hasAnyRepl "1"
        #redefine hasRepl`$number' "1"
        #If termsin(toUnwrap) == 0
          #redefine replacements`$number' "`replacements`$number'' Id SecDecInternalfDUMMYCollected(`$number',`$args') = 0;"
        #ElseIf termsin(toUnwrap) == 1
          #redefine replacements`$number' "`replacements`$number'' Id SecDecInternalfDUMMYCollected(`$number',`$args') = `calledFunction'(`$args');"
        #Else
          #$labelCounter = `largestLabel`calledFunction'' + 1;
          #redefine largestLabel`calledFunction' "`$labelCounter'"
*         no arguments after "insertDeformedIntegrationVariables"
          #redefine numberOfArgs`calledFunction'Label`$labelCounter' "0"
          #$newLabels = $newLabels + SecDecInternalLabel`calledFunction'Call`$labelCounter'Arg * `calledFunction'(`$args');
          #redefine replacements`$number' "`replacements`$number'' Id SecDecInternalfDUMMYCollected(`$number',`$args') = SecDecInternal`calledFunction'Call`$labelCounter';"
        #EndIf
      #EndDo
      drop SecDecInternalValues;
    #EndIf
    .sort:labels;
    unhide;
    .sort:unhide;
    drop SecDecInternalCalls;
    Local toOptimize = toOptimize + $newLabels;
    .sort:merge;
    #If `hasAnyRepl'
      #Do depth = `insertionDepth', 0, -1
        if ( occurs(SecDecInternalfDUMMYCollected) );
          #call beginWrapDepth(`depth')
            if ( occurs(SecDecInternalfDUMMYCollected) );
              #Do k = 1, `$functionCounter'
                #If `hasRepl`k''
                  if ( match(SecDecInternalfDUMMYCollected(`k', ?SecDecInternalsDUMMY)) );
                    `replacements`k''
                  endif;
                #EndIf
              #EndDo
            endif;
          #call endArgumentDepth(`depth')
        endif;
      #EndDo
    #EndIf
    if ( occurs(SecDecInternalfDUMMYCollected) );
      exit "write_integrand: a call was not labeled";
    endif;
    .sort:backsubs;
    #EndIf

*   }

    #If `hasDefinedThisPass'
      #Do depth = 0, `insertionDepth'
        if ( occurs(`definedThisPass') );
          #call beginWrapDepth(`depth')
            if ( occurs(`definedThisPass') );
              #call `insertProcedure'
            endif;
          #call endArgumentDepth(`depth')
        endif;
      #EndDo
    #EndIf
    #call nullify
    .sort
"""
    template = template[:start] + new_insert + template[end:]

    # 5. Batched single-term call inlining (brackets toOptimize once and hides
    #    expression/toOptimize instead of sorting them on every call).
    start = template.index("* Explicitly insert calls with only one term since these do not lead\n")
    end = template.index("* }\n\n  #call simplify", start) + len("* }\n")
    new_inline = r"""* Explicitly insert calls with only one term since these do not lead
* to an undesired expansion of expressions.
* {
  #If `contourDeformation'
  #redefine inlineFunctions "`decomposedPolynomialDerivatives',`deformedIntegrationVariableDerivativeFunctions',`decomposedPolynomialDerivatives',`nonCalIFunctions'"
  #redefine inlineBracketFunctions "`decomposedPolynomialDerivatives',`deformedIntegrationVariableDerivativeFunctions',`nonCalIFunctions'"
  #Else
  #redefine inlineFunctions "`decomposedPolynomialDerivatives',`nonCalIFunctions'"
  #redefine inlineBracketFunctions "`decomposedPolynomialDerivatives',`nonCalIFunctions'"
  #EndIf

  #redefine inlineLabelArgs ""
  #redefine hasInlineLabels "0"
  #Do function = {`inlineBracketFunctions',}
    #If x`function' != x
      #IfDef `largestLabel`function''
        #Do callIndex = 1, `largestLabel`function''
          #redefine inlineLabelArgs "`inlineLabelArgs',SecDecInternalLabel`function'Call`callIndex'Arg"
          #redefine hasInlineLabels "1"
        #EndDo
      #EndIf
    #EndIf
  #EndDo

  #If `hasInlineLabels'
    Format normal;
    Format rational;
    Format 255;
    skip; nskip toOptimize;
    Bracket SecDecInternalsDUMMYnoLabel`inlineLabelArgs';
    .sort:inlineBracket;
    hide expression, toOptimize;
    #If `contourDeformation'
      hide signCheck;
    #EndIf
    .sort:inlineHide;
    #redefine inlineReplace ""
    #redefine hasInlineReplace "0"
    #Do function = {`inlineFunctions',}
      #If x`function' != x
        #IfDef `largestLabel`function''
          #Do callIndex = 1, `largestLabel`function''
            skip; nskip thisCall;
            L thisCall = toOptimize[SecDecInternalLabel`function'Call`callIndex'Arg];
            #If `hasInlineReplace'
              multiply replace_(`inlineReplace');
            #EndIf
            #call simplify
            .sort:inlineCheck;
            drop thisCall;
            #If termsin(thisCall) <= 1
              #$thisVal = thisCall;
              #If `hasInlineReplace'
                #redefine inlineReplace "`inlineReplace',SecDecInternal`function'Call`callIndex',`$thisVal'"
              #Else
                #redefine inlineReplace "SecDecInternal`function'Call`callIndex',`$thisVal'"
                #redefine hasInlineReplace "1"
              #EndIf
            #EndIf
          #EndDo
        #EndIf
      #EndIf
    #EndDo
    unhide expression, toOptimize;
    #If `contourDeformation'
      unhide signCheck;
    #EndIf
    #If `hasInlineReplace'
      multiply replace_(`inlineReplace');
    #EndIf
    .sort:inlineApply;
  #EndIf

* }
"""
    template = template[:start] + new_inline + template[end:]

    # 6. Batched symbol replacement (excludes dead calIDerivatives, buckets
    #    knownCalls/symRepl per function, accumulates arguments directly).
    template = _replace_once(
        template,
        '  #redefine functionsToReplace "`functions\',log,exp,SecDecInternalPow,SecDecInternalDenominator,sqrt"',
        '  #redefine functionsToReplace "`nonCalIFunctions\',log,exp,SecDecInternalPow,SecDecInternalDenominator,sqrt"',
    )
    template = _replace_once(
        template,
        """  #Do function = {`functionsToReplace'}
    #IfNDef `largestLabel`function''
      #redefine largestLabel`function' "0"
    #EndIf
  #EndDo""",
        """  #Do function = {`functionsToReplace',}
    #If x`function' != x
      #IfNDef `largestLabel`function''
        #redefine largestLabel`function' "0"
      #EndIf
    #EndIf
  #EndDo""",
    )
    start = template.index(
        "  #Do i = 1,1\n",
        template.index("* Replace all function calls by symbols for simultaneous optimization."),
    )
    end = template.index("\n  #EndDo\n\n  drop expression;", start) + len("\n  #EndDo\n")
    new_sym = r"""* In rounds: top-level calls are gathered in one module, numbered on a small
* expression while large ones are hidden, and replaced in one module.
  #$functionCounter = 0;
  #redefine activeSymFunctions ""
  #Do function = {`functionsToReplace',}
    #If x`function' != x
      #$functionCounter = $functionCounter + 1;
      #redefine symbolFunctionNumber`$functionCounter' "`function'"
      #redefine knownCalls`$functionCounter' ""
      #redefine hasKnownCalls`$functionCounter' "0"
      #If `$functionCounter' == 1
        #redefine activeSymFunctions "`function'"
      #Else
        #redefine activeSymFunctions "`activeSymFunctions',`function'"
      #EndIf
    #EndIf
  #EndDo
  #redefine hasKnownCalls "0"
  #Do round = 1,1
    #$calls = 0;
    #If `hasKnownCalls'
      #Do depth = 0, `insertionDepth'
        if ( occurs(`activeSymFunctions') );
          #call beginWrapDepth(`depth')
            if ( occurs(`activeSymFunctions') );
              #Do k = 1, `$functionCounter'
                #If `hasKnownCalls`k''
                  if ( occurs(`symbolFunctionNumber`k'') );
                    `knownCalls`k''
                  endif;
                #EndIf
              #EndDo
            endif;
          #call endArgumentDepth(`depth')
        endif;
      #EndDo
    #EndIf
    if ( occurs(`activeSymFunctions') );
      #$functionCounter = 0;
      #Do function = {`functionsToReplace',}
        #If x`function' != x
          #$functionCounter = $functionCounter + 1;
          if ( occurs(`function') );
            repeat;
              if ( match(once `function'(?SecDecInternalsDUMMY$args)) );
                $calls = $calls + SecDecInternalfDUMMYwrappedFunctionWithArgs(`$functionCounter', $args);
                Id once `function'(?SecDecInternalsDUMMY) = SecDecInternalfDUMMYCollected(`$functionCounter', ?SecDecInternalsDUMMY);
              endif;
            endrepeat;
          endif;
        #EndIf
      #EndDo
    endif;
    ModuleOption,sum,$calls;
    ModuleOption,local,$args;
    .sort:symbolCollect;
    hide;
    .sort:symbolHide;
    Local SecDecInternalCalls = $calls;
*   a call gathered n times has the coefficient n
    Multiply 1/coeff_;
    .sort:symbolCalls;
    #Do k = 1, `$functionCounter'
      #redefine symRepl`k' ""
      #redefine hasSymRepl`k' "0"
    #EndDo
    #$newSymArgs = 0;
    #If termsin(SecDecInternalCalls) > 0
      #redefine round "0"
      #Do call = SecDecInternalCalls
        skip; nskip thisCall;
        Local thisCall = `call';
        Id,once SecDecInternalfDUMMYwrappedFunctionWithArgs(SecDecInternalsDUMMYnumber?$number, ?args$args) = SecDecInternalfDUMMYcount(?args);
        repeat Id SecDecInternalfDUMMYcount(SecDecInternalsDUMMY?, ?otherArgs) = SecDecInternalsDUMMYcounter * SecDecInternalfDUMMYcount(?otherArgs);
        Id SecDecInternalfDUMMYcount * SecDecInternalsDUMMYcounter ^ SecDecInternalsDUMMYexponent?$argCounter = 0;
        .sort:symbolCall;
        drop thisCall;
        #redefine calledFunction "`symbolFunctionNumber`$number''"
        #$labelCounter = `largestLabel`calledFunction'' + 1;
        #redefine largestLabel`calledFunction' "`$labelCounter'"
        #redefine numberOfArgs`calledFunction'Label`$labelCounter' "`$argCounter'"
        #redefine hasSymRepl`$number' "1"
        #redefine symRepl`$number' "`symRepl`$number'' Id SecDecInternalfDUMMYCollected(`$number',`$args') = SecDecInternal`calledFunction'Call`$labelCounter';"
        #redefine hasKnownCalls "1"
        #redefine hasKnownCalls`$number' "1"
        #redefine knownCalls`$number' "`knownCalls`$number'' Id `calledFunction'(`$args') = SecDecInternal`calledFunction'Call`$labelCounter';"
        #$newSymArgs = $newSymArgs + SecDecInternalfDUMMYlabeledArguments(SecDecInternalLabel`calledFunction'Call`$labelCounter'Arg,`$args');
      #EndDo
      skip; nskip SecDecInternalNewArgs;
      Local SecDecInternalNewArgs = $newSymArgs;
      repeat Id SecDecInternalfDUMMYlabeledArguments(SecDecInternalsDUMMYlabel?, SecDecInternalsDUMMY?, ?otherArgs) =
        SecDecInternalsDUMMYlabel * (SecDecInternalsDUMMY + SecDecInternalfDUMMYlabeledArguments(SecDecInternalsDUMMYlabel, ?otherArgs));
      Id SecDecInternalfDUMMYlabeledArguments(SecDecInternalsDUMMYlabel?) = 0;
      .sort:symbolArguments;
    #Else
      skip; nskip SecDecInternalNewArgs;
      Local SecDecInternalNewArgs = 0;
      .sort:symbolArguments;
    #EndIf
    unhide;
    .sort:symbolUnhide;
    drop SecDecInternalCalls, SecDecInternalNewArgs;
    Local toOptimize = toOptimize + SecDecInternalNewArgs;
    if ( occurs(SecDecInternalfDUMMYCollected) );
      #Do k = 1, `$functionCounter'
        #If `hasSymRepl`k''
          if ( match(SecDecInternalfDUMMYCollected(`k', ?SecDecInternalsDUMMY)) );
            `symRepl`k''
          endif;
        #EndIf
      #EndDo
    endif;
    if ( occurs(SecDecInternalfDUMMYCollected) );
      exit "write_integrand: a call was not made a symbol";
    endif;
    .sort:symbolReplace;
  #EndDo
"""
    template = template[:start] + new_sym + template[end:]

    # 7. Batched topological ordering and output extraction for labeled calls.
    start = template.index(
        '  #redefine functionsToReplace "`functions\',`decomposedPolynomialDerivatives\',log,exp,SecDecInternalPow,SecDecInternalDenominator,sqrt"\n'
    )
    end_marker = "* undefine largestLabel`...' after parsing\n"
    mid = template.index(end_marker, start)
    end = template.index("  #EndDo\n", mid) + len("  #EndDo\n")
    new_unparsed = r"""  #redefine functionsToReplace "`nonCalIFunctions',`decomposedPolynomialDerivatives',log,exp,SecDecInternalPow,SecDecInternalDenominator,sqrt"
  #If `contourDeformation'
    #redefine functionsToReplace "SecDecInternalRealPart,`contourdefJacobianFunctions',`deformedIntegrationVariableDerivativeFunctions',`functionsToReplace'"
  #EndIf

* Enumerate all labeled calls once. Each pass shrinks toOptimize to unique
* (label, call) pairs to determine blocked/used calls, streams ready calls
* directly into parseNext, extracts all outputs for the pass in one .sort,
* and clears resolved labels/dependencies in one module.
  #$totalCalls = 0;
  #Do function = {`functionsToReplace',}
    #If x`function' != x
      #IfDef `largestLabel`function''
        #Do callIndex = 1, `largestLabel`function''
          #$totalCalls = $totalCalls + 1;
          #redefine callFunc`$totalCalls' "`function'"
          #redefine callIdx`$totalCalls' "`callIndex'"
          #redefine callDone`$totalCalls' "0"
        #EndDo
      #EndIf
    #EndIf
  #EndDo

  #redefine scanOnes "SecDecInternalsDUMMYhaveUnparsedDependencies,1,i_,1"
  #Do symbol = {`integrationVariables',`realParameters',`complexParameters'}
    #If x`symbol' != x
      #redefine scanOnes "`scanOnes',`symbol',1"
    #EndIf
  #EndDo
  #If `contourDeformation'
    #Do symbol = {`deformationParameters',}
      #If x`symbol' != x
        #redefine scanOnes "`scanOnes',`symbol',1"
      #EndIf
    #EndDo
  #EndIf

  #If `$totalCalls' > 0
    #Do k = 1, `$totalCalls'
      Id SecDecInternal`callFunc`k''Call`callIdx`k'' = SecDecInternal`callFunc`k''Call`callIdx`k'' * SecDecInternalsDUMMYhaveUnparsedDependencies;
    #EndDo
    .sort:markDeps;
  #EndIf

  #$globalLabelCounter = 1;
  #$globalIDCounter = 1;
  #redefine numberOfSecondAbbreviations "0"
  #redefine dropLabels ""
  #redefine hasDropLabels "0"
  #redefine depDivs ""
  #redefine hasDepDivs "0"

  #If `$totalCalls' > 0
  #Do i = 1,1
    #If (`hasDropLabels') || (`hasDepDivs')
      skip; nskip toOptimize;
      #If `hasDropLabels'
        multiply replace_(`dropLabels');
        #redefine dropLabels ""
        #redefine hasDropLabels "0"
      #EndIf
      #If `hasDepDivs'
        if ( occurs(SecDecInternalsDUMMYhaveUnparsedDependencies) ); `depDivs' endif;
        #redefine depDivs ""
        #redefine hasDepDivs "0"
      #EndIf
      .sort:passApply;
    #EndIf

    skip; nskip SecDecInternalScan;
    Local SecDecInternalScan = toOptimize;
    if ( occurs(SecDecInternalsDUMMYhaveUnparsedDependencies) == 0 ) discard;
    Id SecDecInternalfDUMMY?(?SecDecInternalsDUMMY) = 1;
    multiply replace_(`scanOnes');
    Multiply 1/coeff_;
    .sort:passScanShrink;

    skip; nskip SecDecInternalScan;
    #Do k = 1, `$totalCalls'
      #If `callDone`k'' == 0
        #redefine callBlocked`k' "0"
        #redefine callUsed`k' "0"
        if ( occurs(SecDecInternalLabel`callFunc`k''Call`callIdx`k''Arg) ) redefine callBlocked`k' "1";
        if ( occurs(SecDecInternal`callFunc`k''Call`callIdx`k'') ) redefine callUsed`k' "1";
      #EndIf
    #EndDo
    discard;
    .sort:passScan;
    drop SecDecInternalScan;

    #redefine parseNextGlobalIDMin "`$globalIDCounter'"
    #redefine parseNextGlobalIDMax "0"
    #redefine parseNextSlotMin "`$globalLabelCounter'"
    #Do k = 1, `$totalCalls'
      #If `callDone`k'' == 0
        #If `callBlocked`k''
          #redefine i "0"
        #ElseIf `callUsed`k''
          #redefine callDone`k' "1"
          #redefine parseNextGlobalIDMax "`$globalIDCounter'"
          #redefine parseNextFunction`$globalIDCounter' "`callFunc`k''"
          #redefine parseNextCallIndex`$globalIDCounter' "`callIdx`k''"
          #$globalIDCounter = $globalIDCounter + 1;
          #redefine SecDecInternalLabel`callFunc`k''Call`callIdx`k''GlobalIDMin "`$globalLabelCounter'"
          #If `numberOfArgs`callFunc`k''Label`callIdx`k''' == 0
            #$globalLabelCounter = $globalLabelCounter + 1;
          #Else
            #$globalLabelCounter = $globalLabelCounter + `numberOfArgs`callFunc`k''Label`callIdx`k''';
          #EndIf
        #Else
          #redefine callDone`k' "1"
          #If `hasDropLabels'
            #redefine dropLabels "`dropLabels',SecDecInternalLabel`callFunc`k''Call`callIdx`k''Arg,0"
          #Else
            #redefine dropLabels "SecDecInternalLabel`callFunc`k''Call`callIdx`k''Arg,0"
            #redefine hasDropLabels "1"
          #EndIf
          #redefine scanOnes "`scanOnes',SecDecInternal`callFunc`k''Call`callIdx`k'',1"
        #EndIf
      #EndIf
    #EndDo

    #If `parseNextGlobalIDMax' >= `parseNextGlobalIDMin'
      Format normal;
      Format 255;
      skip; nskip parseNext;
      Local parseNext = toOptimize;
      #Do globalID = `parseNextGlobalIDMin', `parseNextGlobalIDMax'
        #redefine function "`parseNextFunction`globalID''"
        #redefine callIndex "`parseNextCallIndex`globalID''"
        #If `numberOfArgs`function'Label`callIndex'' == 0
          if ( occurs(SecDecInternalLabelSecDecInternalGeneral) == 0 ) Id SecDecInternalLabel`function'Call`callIndex'Arg = SecDecInternalLabelSecDecInternalGeneral ^ `SecDecInternalLabel`function'Call`callIndex'GlobalIDMin';
        #Else
          if ( occurs(SecDecInternalLabelSecDecInternalGeneral) == 0 ) Id SecDecInternalLabel`function'Call`callIndex'Arg ^ SecDecInternalsDUMMYn?pos_ = SecDecInternalLabelSecDecInternalGeneral ^ (`SecDecInternalLabel`function'Call`callIndex'GlobalIDMin' - 1 + SecDecInternalsDUMMYn);
        #EndIf
      #EndDo
      if ( occurs(SecDecInternalLabelSecDecInternalGeneral) == 0 ) discard;
      Format rational;
      Format C;
      Format O`optimizationLevel';
      Format 255;
      Bracket SecDecInternalLabelSecDecInternalGeneral;
      .sort:parseNextBuild;
      ExtraSymbols,array,SecDecInternalSecondAbbreviation;
      skip toOptimize;
      #optimize parseNext
      intohide parseNext;
      Bracket SecDecInternalLabelSecDecInternalGeneral;
      .sort:parseNextOpt;

      #If `optimmaxvar_' > `numberOfSecondAbbreviations'
        #redefine numberOfSecondAbbreviations "`optimmaxvar_'"
      #EndIf

      #write <sector`sectorID'.info> "%O"

      skip;
      #Do globalID = `parseNextGlobalIDMin', `parseNextGlobalIDMax'
        #redefine function "`parseNextFunction`globalID''"
        #redefine callIndex "`parseNextCallIndex`globalID''"
        #If `numberOfArgs`function'Label`callIndex'' == 0
          Local out`SecDecInternalLabel`function'Call`callIndex'GlobalIDMin' = parseNext[SecDecInternalLabelSecDecInternalGeneral ^ `SecDecInternalLabel`function'Call`callIndex'GlobalIDMin'];
        #ElseIf `function' == SecDecInternalPow
          #redefine expInt`globalID' "0"
          #$s0 = `SecDecInternalLabel`function'Call`callIndex'GlobalIDMin';
          #$s1 = $s0 + 1;
          Local out`$s0' = parseNext[SecDecInternalLabelSecDecInternalGeneral ^ `$s0'];
          Local out`$s1' = SecDecInternalfDUMMYPowExp(`globalID', parseNext[SecDecInternalLabelSecDecInternalGeneral ^ `$s1']);
        #Else
          #Do argIndex = 1, `numberOfArgs`function'Label`callIndex''
            #$slot = `SecDecInternalLabel`function'Call`callIndex'GlobalIDMin' + `argIndex' - 1;
            Local out`$slot' = parseNext[SecDecInternalLabelSecDecInternalGeneral ^ `$slot'];
          #EndDo
        #EndIf
      #EndDo
      if ( occurs(SecDecInternalfDUMMYPowExp) );
        #Do globalID = `parseNextGlobalIDMin', `parseNextGlobalIDMax'
          #If `parseNextFunction`globalID'' == SecDecInternalPow
            if ( match(once SecDecInternalfDUMMYPowExp(`globalID', SecDecInternalsDUMMY?int_)) ) redefine expInt`globalID' "1";
          #EndIf
        #EndDo
        Id SecDecInternalfDUMMYPowExp(SecDecInternalsDUMMY?, SecDecInternalsDUMMY2?) = SecDecInternalsDUMMY2;
      endif;
      .sort:parseNextExtract;

      #Do globalID = `parseNextGlobalIDMin', `parseNextGlobalIDMax'
        #redefine function "`parseNextFunction`globalID''"
        #redefine callIndex "`parseNextCallIndex`globalID''"
        #write <sector`sectorID'.info> "SecDecInternal`function'Call`callIndex' = "
        #If `numberOfArgs`function'Label`callIndex'' == 0
          #write <sector`sectorID'.info> "%E;" out`SecDecInternalLabel`function'Call`callIndex'GlobalIDMin'(#@FAIL@#)
        #ElseIf `function' == SecDecInternalPow
          #$s0 = `SecDecInternalLabel`function'Call`callIndex'GlobalIDMin';
          #$s1 = $s0 + 1;
          #write <sector`sectorID'.info> "pow(%E," out`$s0'(#@FAIL@#)
          #If `expInt`globalID''
            Format rational;
            Format 255;
          #EndIf
          #write <sector`sectorID'.info> "%E);" out`$s1'(#@FAIL@#)
          Format C;
          Format rational;
          Format 255;
        #Else
          #write <sector`sectorID'.info> "`function'("
          #Do argIndex = 1, `numberOfArgs`function'Label`callIndex''
            #$slot = `SecDecInternalLabel`function'Call`callIndex'GlobalIDMin' + `argIndex' - 1;
            #write <sector`sectorID'.info> "%E" out`$slot'(#@FAIL@#)
            #If `argIndex' != `numberOfArgs`function'Label`callIndex''
              #write <sector`sectorID'.info> ","
            #EndIf
          #EndDo
          #write <sector`sectorID'.info> ");"
        #EndIf
        #If `hasDropLabels'
          #redefine dropLabels "`dropLabels',SecDecInternalLabel`function'Call`callIndex'Arg,0"
        #Else
          #redefine dropLabels "SecDecInternalLabel`function'Call`callIndex'Arg,0"
          #redefine hasDropLabels "1"
        #EndIf
        #redefine hasDepDivs "1"
        #redefine depDivs "`depDivs' Id SecDecInternal`function'Call`callIndex' = SecDecInternal`function'Call`callIndex' / SecDecInternalsDUMMYhaveUnparsedDependencies;"
        #redefine scanOnes "`scanOnes',SecDecInternal`function'Call`callIndex',1"
      #EndDo

      #$lastSlot = $globalLabelCounter - 1;
      drop out`parseNextSlotMin',...,out`$lastSlot';
      #clearoptimize
      unhide parseNext;
      drop parseNext;
      #If (`hasDropLabels') || (`hasDepDivs')
        skip; nskip toOptimize;
        #If `hasDropLabels'
          multiply replace_(`dropLabels');
          #redefine dropLabels ""
          #redefine hasDropLabels "0"
        #EndIf
        #If `hasDepDivs'
          if ( occurs(SecDecInternalsDUMMYhaveUnparsedDependencies) ); `depDivs' endif;
          #redefine depDivs ""
          #redefine hasDepDivs "0"
        #EndIf
      #EndIf
      .sort:passEnd;
    #EndIf
  #EndDo

  #If (`hasDropLabels') || (`hasDepDivs')
    skip; nskip toOptimize;
    #If `hasDropLabels'
      multiply replace_(`dropLabels');
    #EndIf
    #If `hasDepDivs'
      if ( occurs(SecDecInternalsDUMMYhaveUnparsedDependencies) ); `depDivs' endif;
    #EndIf
    .sort
  #EndIf
  #EndIf

* undefine largestLabel`...' after parsing
  #Do function = {`functionsToReplace',}
    #If x`function' != x
      #IfDef `largestLabel`function''
        #undefine largestLabel`function'
      #EndIf
    #EndIf
  #EndDo
"""
    template = template[:start] + new_unparsed + template[end:]
    return template
