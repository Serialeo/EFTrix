# EFTrix — AI 协作与开发原则

适用于 EFTrix（EFT Matrix Element Calculation）的设计、实现、审查、Example 与交付，操作前先读。

## 项目定位

EFTrix 是有效场论矩阵元的计算框架；

模型声明自由度、power counting、相互作用、算符、处方与测量，数学层只负责计算给定的数学对象。同一数学问题在不同 EFT 中使用同一实现。

- Power counting 是模型接入的第一性接口，与 loop order 互不推导。
- R／V、RR／RV／VV 指相对于同一通道显式 Born 参照的完整 cut 贡献，只用于报告与元数据，不决定算法或结果。

## 一、算到底，不做物理特判，没有黑箱

- 物理定义是显式输入；计算只按数学结构执行通用算法，不按 Example、图号、进程、圈阶或已知答案分支。
- 结果是解析对象，数值计算只作独立校验。未完成的部分如实报告，不置零、不填入预知答案。

## 二、一次声明，封装与缺省

- 每条物理事实只有一个权威来源，由模型级构造器复用；缺省值来自明确约定且可展开查看，有歧义时不猜。
- 用户声明问题、测量、regulator 与目标，不选择算法。
- 约化能力写成自包含的单文件数学模块；封装可以简化调用，但计算核心处理的是实际数学对象。

## 三、正常运行，中间结果不作参考，诊断bug时，要保留中间结果，避免浪费时间重新运行

- 诊断bug时，寻找留下中间结果，精准修复，修复完成后清理中间产物
- 计算只使用内存中的当前数据；不自动保存或读取缓存、快照和旧输出。
- 阶段产物只在用户要求时、按指定位置保存和读取，它是待计算数据，不是正确性基准；已完成的结果不因读取或保存而重算。下游阶段无条件信任上游产物，不做源码哈希绑定，也不在读取或消费时重新校验上游。
- 内存阶段落盘为本程序生成的 WXF 后，读取时直接消费其内容；不做读回比较、内容结构复校或来源绑定校验。文件系统与导入导出的真实失败仍传播。
- 调度、落盘、出错与断点续跑的最小单位是单个项，不是整轮，也不是阶段的 WXF 文件或 HTML 报告。每项完成即落盘；一项变慢或出错，不阻塞也不销毁其他项，它保留原输入，错误照常报告；续跑从已落盘的项继续。
- 外部程序使用本次独占的临时目录并清理；Example 的运行输出不写回源码文件。
- Example 重跑的标准阶段产物（各阶段 WXF、HTML report、约化阶段的 `-summary.json` 与 `index.html` 总览；未完成轮次的 `-items/`、项失败 `failures/` 与项日志 `log/`）写在该 Example 目录下的 `Stages/Order<阶>/`，不放在临时目录；每次运行覆盖上一份阶段产物与日志，同一圈阶只保留一份本地结果，产物不纳入 Git。续跑输入须先读入内存，再重建输出目录。

## 四、Example 只放问题与计算

- Example 只含问题定义和计算调用，目标是得到完整的解析积分表示；不设计结果的后验物理恒等式、独立性或交叉路径检验。
- 05 在主积分求值后按数学结构线性分组外层积分，Goal 为 OuterIntegrals 时交付止于此。Goal 为 OrderedExpansion 时交付止于 06：各组按线性拆成外层标量积分（每个最外层积分的每个项类一个），每个为一项；走 Euler 路线时，其每个立方体，以及立方体中每个有序 Mellin 节点或每一维扇区叶的积分，也各为一项，父项先命名尚未求得的子积分，待子项完成后带着子项结果重新求值；按数学结构积分：能精确积分的部分，值为从所述收敛域出发的亚纯延拓；其余部分（如带迭代主积分的项）在声明的有序极限下计算，端点指数及由此产生的极点精确保留，余项展开后再积分，截断写入分支约定；完整值再按请求声明的有序极限展开。WXF 使用标准数学表达式，集中声明自由参数、几何与定义、积分域与条件、regulator、整体归一化和分支处方；接手者无需 EFTrix 或物理模型即可解释并继续计算。
- 程序检查（计数、类型、接口状态、新旧输出比较）在内存或一次性命令中完成后删除，不建永久测试套件。
- 每项保留的运行时校验都须有不可替代的原因：外部输入边界、数学形式路由、结果是否真正完成的判定，或真实错误传播。重复执行同一计算以证明其自身正确不构成理由。
- 运行时只校验外部来源的数据：用户声明与输入、非本程序产出的外部文件（本程序的阶段文件属于上游产物，按上文无条件信任）；这类校验与真实错误的传播属于算法本身，保留。第三方程序的输出解析后直接使用，不做正确性校验，包括结构重校、回代与重算比对；进程失败与中止作为真实错误传播。程序内部生成的中间对象与结果不做运行时自检，包括结构重校、重算比对、分解后回乘或回代验证；内部正确性由开发时的一次性程序检查保证，发现错误就修改代码。已生成的结果在后续阶段、拼装、保存、读取与报告中不再校验。数学模块判断“输入是否属于本模块形式”并据此返回 `None` 的判定是路由，不属于自检。

## 五、不保留兼容与旧产物

只维护当前接口与路径。接口变更时同步全部调用者、Example 与文档，删除旧入口、别名、兼容分支和旧格式；历史由 Git 承载。
数据或入口的生产源删除后，专属的下游校验、错误分支和状态字段一并删除，不保留用于拒绝旧机制的逻辑。
只声明并实现当前能力；不为未实现能力预写接口、拒绝分支或“不支持”状态。清理这类代码时删除对应逻辑，不以更换错误名称代替。外部声明的语法、必需数据与真实执行错误仍在各自边界处理。

## Wolfram Language 项目

- 每项涉及查阅 `.wl`、`.wls`、`.m` 源码的任务开始时，先发现并加载 `WolframLSP` 的 `list_project_files`、`document_symbols`、`read_source_file`，再实际使用 LSP 查阅源码。需要位置查询时，一并发现并加载 `hover_info`、`find_definition`、`find_references`。若当前环境提供 `ToolSearch` / `tool_search`，先通过该入口加载；若采用 `functions.exec` 的延迟工具目录，则先从 `ALL_TOOLS` 按服务名和工具名找到准确接口并读取其说明；工具已直接暴露或已加载时直接调用，不重复加载。不要因当前环境没有名为 `ToolSearch` 的工具就跳过 LSP。
- 先实际调用 `list_project_files` 定位相关文件，再用 `document_symbols` 定位符号；已知精确文件时可直接从 `document_symbols` 开始。随后用 `read_source_file` 读取所需行段，按需用 `hover_info`、`find_definition`、`find_references` 查询位置。只看到工具名单或确认 MCP 已连接，不算完成源码导航。
- 不要跳过 LSP，直接把 `Bash`、`Read`、`rg`、`grep`、`cat` 或整文件读取作为默认的首次源码查阅方式。只有已确认当前会话未暴露所需 LSP 工具、实际调用失败、返回空结果，或所需查询确实不受支持时，才对相应查询改用精确文件/符号搜索，并简要说明回退原因；不要根据未调用就推断 LSP 不可用。
- `find_definition`、`find_references` 的行列从 0 开始。跨文件定位可能返回空结果；此时对项目源码做精确符号搜索，不据此断言符号未定义或无引用。`.wlt` 测试文件和 `.nb` notebook 可用精确文件搜索定位。

<!-- mathematica-mcp:start -->
# Mathematica MCP — Agent Instructions

This project has a Mathematica MCP server connected. It gives you direct
control of a running Mathematica instance through MCP tools.

A "notebook" here means a LIVE WINDOW inside the Mathematica frontend, not a `.nb` file on disk. This lean profile exposes 12 consolidated tools.

## Rules

1. **ALWAYS use MCP tools** for Mathematica work.
2. **NEVER** use `wolframscript` CLI, shell commands, `mkdir`, or manual `.nb` file creation.

## Style keywords

| User says | What to do |
|-----------|------------|
| "calculate", "compute", "solve", "evaluate" | `evaluate(code)` — kernel, result in chat |
| "plot", "show", "in notebook" | `evaluate(code, target="notebook")` — in the live notebook |
| "new notebook" | `notebooks(action="create", title=...)` then `evaluate(code, target="notebook")` |
| "verify", "check derivation" | `verify_derivation(steps)` |
Default when ambiguous: `evaluate(code)` (kernel)

## Typical workflow

```
# User: "integrate x^2 in new notebook and plot it"
1. notebooks(action="create", title="Integration")   # opens live notebook window
2. evaluate("Integrate[x^2, x]", target="notebook")   # writes + evaluates there
3. evaluate("Plot[x^3/3, {x, -2, 2}]", target="notebook")
```

That's it. No mkdir, no export, no file search.
<!-- mathematica-mcp:end -->
