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

# 本项目的 MCP 限制

- MCP 适合一分钟内的短计算。超过一分钟的 EFTrix 作业写成一次性 `.wl`，用 `Runtime/eftrix-kernel -script` 按 AGENTS.md 第六节的运行控制在后台执行；重计算曾使 MCP 挂起 30 分钟，超时参数无效，重启内核会丢失状态。
- `evaluate` 只返回第一条语句的结果，整段代码要包在括号里：`( ...; result )`。
- 代码字符串里的符号在解析时就进入上下文，调用内修改 `$ContextPath` 来不及生效。访问 `EFTrix`Private`` 时写全名，或放进文件后 `Get`。
