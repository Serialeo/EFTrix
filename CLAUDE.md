@AGENTS.md

<!-- mathematica-mcp:start -->
# Mathematica MCP Usage

Primary execution tool: `evaluate()`

**IMPORTANT**: ALWAYS use the Mathematica MCP tools for ALL Mathematica work.
NEVER use `wolframscript` CLI, shell commands, `mkdir`, or manual `.nb` file creation.
The MCP tools talk directly to the running Mathematica instance — just call them.

## Execution Styles
Use the `target` parameter or these keywords to control where results appear:
- **"calculate", "compute", "solve", "evaluate"** -> `evaluate(code)` — kernel, result in chat
- **"plot", "show", "in notebook"** -> `evaluate(code, target="notebook")` — in the live notebook
- **"new notebook"** -> `notebooks(action="create", title=...)` then `evaluate(code, target="notebook")`
- **"verify", "check derivation"** -> `verify_derivation(steps)`
Default when ambiguous: `evaluate(code)` (kernel)

## Notebook Files
- For `.nb` files on disk, prefer `read_notebook_file(path)`.
- Use `notebooks(action="open"|"save"|"export")` only when the user explicitly wants a live window or disk output.
<!-- mathematica-mcp:end -->
