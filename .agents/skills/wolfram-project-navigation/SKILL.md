---
name: wolfram-project-navigation
description: Navigate, diagnose, review, or modify a multi-file Wolfram Language codebase using symbol-aware LSP navigation followed by runtime definition checks. Use for projects involving .wl, .wls, .m, .wlt, or .nb files, especially definition lookup, reference tracing, diagnostics, and targeted verification.
---

# Wolfram Project Navigation

Treat LSP as the code map and the Wolfram kernel as the runtime source of truth.

## Explore

1. Start with the `WolframLSP` tools that match the question:
   - `document_symbols` to outline a relevant file.
   - `find_definition` and `find_references` to trace symbols.
   - `hover_info` for local signatures and documentation.
   - `list_project_files` when the owning file is unknown.
   - `read_source_file` for the smallest useful source range.
2. Use exact `rg` searches when the symbol name is incomplete, generated, or not resolved by LSP.
3. Avoid reading a whole large file when symbol navigation or a bounded source range can answer the question.

## Check runtime semantics

Use the official `Wolfram` MCP after locating the source:

- Load the project's declared package entry point when runtime definitions are needed and the package is not already loaded. Discover it from the paclet metadata or project structure; do not guess a package name.
- Use `SymbolDefinition` for readable definitions instead of manually evaluating `Definition`, `DownValues`, `UpValues`, or `SubValues`.
- Use `WolframLanguageEvaluator` for focused symbolic or numerical checks.
- Use `WolframLanguageContext` for public Wolfram documentation, not for project-private symbol lookup.

## Change and verify

After an edit, use `get_diagnostics` or `CodeInspector` on the changed Wolfram files. Run `TestReport` only when relevant `.wlt` files exist. Use a focused kernel smoke check when no matching `.wlt` test exists.

Report source locations, runtime findings, edits, and verification separately. Never treat an unevaluated result or a missing definition as zero or as successful verification.
