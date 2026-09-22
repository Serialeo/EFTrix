# EFTrix

**EFT Matrix Element Calculation · 开发版本 0.2.0**

EFTrix 是用 Wolfram Language 实现的 EFT 矩阵元计算框架。当前交付一个有明确范围的 SCET-II 模型，以及从物理声明、图生成、cut、裸积分、相空间表示到受限解析约化/积分的计算链。面向其他 EFT 和更一般高圈问题是框架设计方向，不表示已实现任意模型、任意运动学或任意高圈最终物理量的一键求值。

## 当前开发基线

EFTrix 节点上的 **`/workspace/EFTrix` 是当前唯一权威源码 checkout**。开发、Git 提交、Linux/Wolfram 验证都从这里进行；其他节点只消费已提交的当前源码用于交互或测试，不拥有另一套源码定义。

当前仓库只保存当前源码、Example 和项目文档：

```text
/workspace/EFTrix/
├── Examples/{EEC,OPMC}/
├── Kernel/
│   ├── EFTrix.wl
│   ├── EFTrix/Physics/SCETII.wl
│   ├── IR/
│   ├── Execution/
│   ├── Calculation/{Rules,Graphs,Integrands,Contributions,Bare}/
│   ├── Integration/{Tasks,Representations,Evaluators,IBP}/
│   ├── Mathematics/{Algebra,Graphs,Kinematics,Integrals,IBP,Distributions,Asymptotics}/
│   ├── Backends/{FORM,IBP}/
│   ├── Physics/{SCETII,Measurements}/
│   ├── Diagnostics/
│   └── Presentation/
├── Runtime/
├── AGENTS.md
├── ARCHITECTURE.md
├── PLAN.md
├── PacletInfo.wl
└── README.md
```

上图列出当前源码的主要模块；完整文件归属见 ARCHITECTURE。第三方软件、任务 scratch 和用户数据均位于源码仓库之外；具体可执行文件必须由当前运行环境或后端对象显式提供，算法不推断机器路径。

Runtime 入口只解析 source/kernel 启动配置和显式提供的可选工具路径；不推断仓库下的安装布局，不自动加载未选择的 backend 依赖。所选 backend 继续检查自己的路径与版本要求；当前配置调整的原生工具验收见 [PLAN.md](PLAN.md)。

## 计算与积分的分层

`Calculation` 连接模型、请求、图和贡献；当前职责拆分候选由 `Calculation/Bare/Requests.wl` 编排共享请求队列，`Sources.wl` 生产物理源，`Evaluation.wl` 管理 collection 求值与终态装配。`Integration` 负责积分任务、表示、具体求值器及 IBP 族处理；`Mathematics` 提供共用数学内核；`Execution` 只管理通用任务和资源；`Backends` 适配第三方协议；`Diagnostics` 与 `Presentation` 消费已生成的数据。

通用物理声明使用 `EFTModel`、`EFTField`、`EFTSourceOperator` 和 `SourceContract`；`CompileMatrixElementProblem` 产生 `CompiledMatrixElementProblem`。SCET-II 的物理定义仍在独立模型包。当前仍只有该模型和明确受限的 source/cut、Leading Power 与坐标能力；目录和命名整理是待验收候选，未扩大数学适用范围。

用户声明物理问题、measurement、regulator、几何参数和计算目标后调用计算入口，不需要选择积分算法或编写操作计划。Integration 从当前被积函数、积分域和处方建立内部步骤。当前工作树候选把所有已定义的特殊约化模块集中在 `Kernel/Integration/Reductions/`，其中只放模块 `.wl` 文件。作者声明数学准备／求值或受检条件规则，返回解析值或实际剩余积分；共同求和只需声明数学域键。框架负责来源追踪、结果装配、完整成员收集及共享上下文传递，无须作者编写流水线协议。内建与新增模块遵循同一缺省值、返回协议和符号所有权；公共数学能力由 Mathematics 提供，模块不修改中央索引或执行状态。编写方法见 [INTEGRAL_REDUCTIONS.md](INTEGRAL_REDUCTIONS.md)。加载器检查每文件一个声明，模块自动加载并纳入 worker 源码身份；`DescribeIntegralReduction` 查看声明，`ExplainIntegralReduction` 对当前积分说明准入原因，声明存在不代表会被选中。路由按数学表示、目标和结构键索引方法，复用一次排序的方法元数据；请求几何和源／作用上下文在各自边界准备，入口拒绝嵌套错误，worker 与后继数学步骤复用已准备对象，逐项接口只消费准备结果，齐次性优先在因式形式证明；各方法拥有自己的准入、操作契约与必要的完整求和条件。只有数学上不适用才检查下一候选，真实错误立即传播；已生成的中间表示可继续选择适用方法，双实端点选择复用本次完整组的角积分结果，Fourier／radial／scalar-endpoint 同样在已生成的表示上选择方法。分组采用精确键索引并复核来源与域，避免逐源扫描全部组。该机制不扩大已有解析算法范围，也不保证同一结构下任意多重叠方法或高圈符号表达式的求解成本；IBP projection 尚未接入自动 reduction/master 闭合。真实输入与并发的剩余验收见 [PLAN.md](PLAN.md)。`RunIntegralPipeline` 是供数学开发使用的显式组合接口，消费各操作模块声明的契约。

当前工作树的最终 Bare 契约包含 `AnalyticContext`，保留参数定义、有效条件与分支约定；不保存来源树，也不因读取结果重新积分。该契约及执行层候选的剩余验收见 [PLAN.md](PLAN.md)。

## 计算阶段交接与报告

当前工作树提供生图、积分组装、特殊约化和 Bare 装配四个独立阶段，各自交付机器数据与英文 HTML 报告，只在明确指定路径时写入。单请求总报告组织各阶段的显式链接；后继计算显式读取上一环节的实际产物。接口仍有待验收范围，更广真实输入的剩余验收见 [PLAN.md](PLAN.md)。

```wl
(* declaration 与 bornDeclaration 显式声明同一物理通道；qgraf 是 QGRAFBackend。 *)
bornGraphs = GenerateMatrixElementGraphs[bornDeclaration, qgraf];
graphs = GenerateMatrixElementGraphs[declaration, qgraf, "BornReference" -> bornGraphs];
WriteGraphGenerationResult[graphDataPath, graphs];
WriteGraphGenerationReport[graphReportPath, graphs];

(* 新内核加载当前 EFTrix，显式读取；无需重载 Example 或运行 QGRAF。 *)
graphs = ReadGraphGenerationResult[graphDataPath];
(* context 是后续所需的明确几何、参数声明；无需额外定义时显式传 <||>。 *)
assembly = BuildBareIntegralSources[graphs, context, "ParallelWorkers" -> 1];
WriteBareIntegralAssemblyResult[integralDataPath, assembly];
WriteBareIntegralAssemblyReport[integralReportPath, assembly, "InputReport" -> graphReportLink];

(* 再一个新内核：读取已组装积分，执行适用的数学约化。 *)
assembly = ReadBareIntegralAssemblyResult[integralDataPath];
reduction = ReduceBareIntegralCollection[assembly, "ParallelWorkers" -> 1];
WriteBareIntegralReductionResult[reductionDataPath, reduction];
WriteBareIntegralReductionReport[reductionReportPath, reduction, "InputReport" -> integralReportLink];

(* 后继内核显式读取约化产物。 *)
reduction = ReadBareIntegralReductionResult[reductionDataPath];
(* reduction 必须已经是完整 Value；装配只做一次求和。 *)
bare = AssembleBareMatrixElementResult[reduction];
WriteBareMatrixElementResult[bareDataPath, bare];
WriteBareMatrixElementReport[bareReportPath, bare,
  "InputReport" -> reductionReportLink, "OverviewReport" -> summaryLink];
WriteCalculationReport[summaryPath, bare,
  "StageReports" -> {
    <|"Title" -> "Diagram generation", "URL" -> graphReportLink|>,
    <|"Title" -> "Integral assembly", "URL" -> integralReportLink|>,
    <|"Title" -> "Integral reduction", "URL" -> reductionReportLink|>,
    <|"Title" -> "Bare matrix element", "URL" -> bareReportLink|>
  }];
(* BareMatrixElementValue[bare] 读取数学核心；MathematicalExpressionView[bare] 读取表达式。 *)
```

组装产物携带完整积分集合、实际图／cut、Born-relative `Classification`、图／cut 与积分的对应关系、紧凑拓扑及明确的 `context`。生图阶段已经构造物理 cuts；`BuildBareIntegralSources` 只消费这些 cuts，不重新构造。报告显示实际图／cut、分类和完整数学公式，物理 Name/TeX 从模型或 Example 的 `Presentation` 声明读取；公式由固定 MathJax 3.2.2 CDN 渲染。当前 EEC 的后续数学上下文含 `LightConeFrame` 和带定义域／假设的 `SquaredDistance` 标量参数；参数须保持未赋值，不能依赖前一会话的活动定义。

`ReduceBareIntegralCollection` 在所选数学模块交付解析值或实际余项时结束当前阶段；必须共同求和的积分仍等待完整数学组。产物保留来源内容绑定、原积分编号、解析上下文和余项所需的核／域／测度／处方，不保存图／cut 分类、原任务树、执行计划或 worker 状态。无适用方法的合法积分作为实际余项保留，真实错误继续返回失败。再次显式调用 `ReduceBareIntegralCollection[reduction]` 可推进余项的下一次约化；`EvaluateBareIntegralCollection[reduction]` 则继续到完整 integrated Bare 数学核心，并复用已得值。约化报告只展示输入积分及其结果；共同约化组按积分之和展示。

完整 Value 交给 `AssembleBareMatrixElementResult[reduction]` 后只求和一次，返回 `BareMatrixElementResult`。其 `data` 恰有 `SourceSignature`、`MatrixElement`（原四字段 `BareMatrixElementIR`）和 `ReportContext`；后者保存 `LoopOrder`、`EFTPower`、声明处的 `Presentation`、`IntegralCount` 和按最小原编号排序的 `IntegralGroups`。不保留任务、Outcomes、来源 ID 或求值树。`BareMatrixElementValue` 取得数学核心，`MathematicalExpressionView` 取得其中的表达式；显式 `WriteBareMatrixElementResult`／`ReadBareMatrixElementResult` 使用相同的当前源码文件契约。

四个阶段的报告都可接受显式 `OverviewReport` 返回总报告。Bare 报告输出精确公式和组成关系，并从 `SourceContract` 的 `Presentation.TeX` 取得物理量基础符号，按明确 `LoopOrder` 附加 `(L)` 上标。`WriteCalculationReport` 可从单个生图、组装、约化或 Bare 阶段对象生成入口；提供 Bare 阶段时显示完整本阶公式，其余阶段只展示题目和已有导航。`StageReports` 显式给出链接标题与 URL；总报告不读取链接文件、不混算其他请求，也不提供多阶汇总或物理检验结果接口。公共定义与框架 BranchConventions 说明段落不在后继报告重复输出，解析语义完整保留在机器对象中。

各阶段的 `*DataPath` 是调用者选择的机器文件，`*ReportPath` 是独立 HTML 报告；`graphReportLink`、`integralReportLink` 是调用者明确给出的上游报告链接（例如同目录的相对 HTML 路径），不会由文件名推断。父目录必须已存在，已有文件不会被覆盖。读写核对文件内容与当前加载源码身份，没有默认输出目录、文件发现、隐式恢复或旧格式兼容。生图读取不重编译／重跑 QGRAF；积分组装读取不重新构造 cut 或被积函数；约化读取不重复已完成的数学操作。保存、读取和报告不会执行积分，阶段产物不作为物理正确性基准。

生图报告展示条件、拓扑和粒子连线；组装报告展示逐图／逐 cut 的积分公式、坐标与积分域、参数假设、测量、测度与极点处方。测度等说明不再次乘入表达式。公式用 LaTeX 表达，由固定 MathJax 3.2.2 CDN 脚本排版；公共参数与几何约定只列一次。没有人类数学记号的表达式会明确拒绝写报告，不回退显示内部函数或 IR 数据树。无 cut 的图仍列入覆盖表；空组装集合不构成矩阵元为零的结论，完整 Bare 入口仍要求非空源集合。

组装可另传 `"CliffordBackend"`；`"RetainCutGraphs" -> True` 为后续逐图积分 ledger 额外保留完整 cuts，可从 `assembly[[1,"CutGraphs"]]` 读取，普通组装报告无需此选项。工具路径与临时目录不进入普通阶段产物。`CalculateBareMatrixElement` 仍可从物理声明执行整条请求，内部共用生图与组装算法。

## 当前能做到哪里

当前工作树的表示瘦身仍为待验收候选：积分表示直接交付当前核、域和参数语义，不保留祖先对象与重复推导树；普通 Bare 装配只保留覆盖所需的轻量来源绑定，完整源数据供显式 ledger 消费。请求与快度上下文共享准备，getter 只读 payload，IBP 只保留后续所需的 family/重构数据；不以配额限制内存。局部检查不代表完整多图请求或物理验收，剩余条件见 [PLAN.md](PLAN.md)。

当前生产链可以解析请求、编译模型与源、通过 QGRAF 生成图、构造物理 cut、路由动量、编译测量、等式运动学约束与显式 phase-space support，并逐个 realization 组装 `BareIntegrandIR`。`CutStatePhaseSpaceSupport` 将选定 cut 粒子的 light-cone 投影按 `"Sum"` 或 `"Each"` 聚合后施加显式上界，并物化成 `IRTheta`；它只改变积分域，不选择或修改 rapidity regulator。随后统一经过 `ApplyCutPhaseSpaceRegulator` 构造独立的 `CutPhaseSpaceIntegrandIR`：有 active prescription 时实际物化 cut-local rapidity 因子，没有 binding 时也显式记录空因子与 `None` prescription；不存在靠缺字段识别阶段的路径。只有这个物化对象可以进入 `ReduceCutPhaseSpace` 生成 `OnShellPhaseSpaceIR`，再在算法适用时构造 overlap/zero-bin 项及 inclusion-exclusion 系数。

对 full-virtual 任务，当前可以在明确条件下把一个或多个 full-dimensional virtual loops 的 `IntegralTaskIR` 精确投影成一个或多个 IBP subfamilies；当前已接入 FORM、Blade、Kira 与 NeatIBP→Kira 等受限后端接口。IBP family、后端 reduction、master identity、normalization 和解析 master 求值是不同阶段，任一阶段成功都不自动表示原物理贡献已经积分完成。 当前 Euler 返回 `FamilyIntegralEvaluationIR`，由 master 回装匹配族身份和测度；完整 Bare contribution 使用 `BareIntegralEvaluationIR`，两者不互相冒充。

对当前支持的 real-emission 路径，已实现正光锥紧致化、单 transverse vector 的 Fourier/Bessel 角积分、`t=r^2` 径向有理/Hankel 求值、单 scalar support 标准化以及受限 scalar analytic moments。Bare 计算的终点是所有积分完成后的 exact regulator-dependent **闭式解析表达式**；Gamma／Beta／超几何函数、调节参数相关幂以及它们的亚纯奇点都原样保留。regulator limit、Laurent 展开、principal-part 提取、counterterm 和 renormalization 都不属于 Bare 边界。

EFTrix 的用户可见解析终点是紧凑的完整 `BareMatrixElementIR`。控制端输入与 evaluation 内容关联在队列执行和 Bare 终端装配中用于覆盖与一致性检查，成功后不再保存在最终对象中；最终 Bare 只保留 exact `Expression`、`AnalyticContext`、regulator-retained 状态与 `CalculationTarget`。`ValidateBareMatrixElementIR` 和 `MathematicalExpressionView` 只检查／读取这个终态对象，不重新构造 sources、不调用 evaluator、不重新计算。框架不再提供对该对象自动做 regulator／Laurent／渐近展开的模块；调用者可通过 `MathematicalExpressionView` 取得完整数学表达式，并在 EFTrix 之外按自己的变量、中心、阶数与分支约定做展开。展开结果不属于 Bare 完整性证明，也不会回写成 `BareMatrixElementIR`。

`ParallelWorkers` 为独立 cut、realization 和积分工作单元设置并发上限；`BuildIBPFamilyInventoryReport` 使用同一个 scheduler 构造分块 inventory 并返回资源报告；它不执行 native IBP reduction，其预算仅约束并发、分块大小和执行时间，不声明 CPU 线程总预算；实际并发为 1 时在 controller 本地执行。`WithExecutionSession[settings, expression]` 创建本次请求独占 kernels，源构造和积分复用它们；源码启动时加载一次，各阶段共享上下文在阶段结束释放，source、准入与积分分别发送各自阶段的输入；准入接收在派发前投影的数学输入，保留必要的 measure、measurement 因子、参数、regulator 和变换依据；纯积分工作不捕获源构造的物理上下文。消费式队列只保留未派发和未确认项，Map 才收集结果列表。`ControllerThreads`／`WorkerThreads` 可显式配置，默认保留运行时设置。失败后停止提交、取消本次在途工作并报告清理问题；用户已有 kernels 不参与本次调度。FORM Clifford 的调用各有独占通信子目录，允许与外层并行一起使用，TFORM 原生线程仍由 backend 单独声明。当前动态队列使独立 realization 连续完成组装与相空间约化，双实重型准入与其他积分共享调度；完整数学组仍在成员全部准入后才求和。EEC 通过 `CalculateBareMatrixElement` 使用同一 source／准入／积分队列，execution 直接接收统一的 `ParallelWorkers` 和 `CliffordBackend`，可选 `ThreadPolicy` 提供上述线程配置。`EvaluateBareIntegralCollection` 和 ledger 入口也使用同一逐源准入／后继消费状态机。独立积分及 Fourier／radial／endpoint 成员准备就绪即运行；组求和同时等待完整 source 准入关闭成员集合和本组全部准备完成。以上是待验收候选，高负载与真实多图验收范围见 [PLAN.md](PLAN.md)。

为排查逐图错误，`EvaluateBareIntegralCollectionWithLedger[tasks,cuts,bornCuts,context]` 在同次计算中返回 `<|"BareMatrixElement"->bare,"ContributionLedger"->ledger|>`。`ledger["Contributions"]` 保存逐图／逐 cut 的拓扑、Born-relative R/V 分类、real mode/sector、uncut propagator、独立虚圈代表线，以及完整被积函数与积分域；图号从本次 cut/forward graph 取得，不进入数学 worker 输入。`ledger["IntegralGroups"]` 按本次实际求值的分组保存 `IntegralResult`、`AnalyticContext` 及所覆盖的 contribution/task 序号。结果只保存一次，逐图记录用 `IntegralGroupNumbers` 关联；序号是可读表行引用，不是随机内部 ID。

ledger 不改变数学分组、不重新积分。一个积分组可覆盖多张图；选定 contribution 求和时，`SumBareContributionResults[ledger, numbers]` 要求包含所触及积分组的全部成员，每组只累加一次。单图尚无独立结果时，查询拓扑和被积函数仍然有效，但不能把整组结果分给单图。

ledger 可直接使用原生 Wolfram 筛选。例如：

```wl
ledger = result["ContributionLedger"];
records = ledger["Contributions"];

doubleSoftRR = Select[
  records,
  #["LoopOrder"] === 2 &&
    #["ContributionClass"] === "RR" &&
    Lookup[#["AdditionalRealEmissions"], "Mode"] === {"Soft", "Soft"} &
];

Dataset[doubleSoftRR][
  All,
  {"ContributionNumber", "DiagramNumber", "DiagramCutIndex", "IntegralGroupNumbers"}
]

SumBareContributionResults[ledger, Lookup[doubleSoftRR, "ContributionNumber"]]
```

整图类别本身可以直接筛选：

```wl
realOnly = Select[
  records,
  #["ContributionClass"] === "R" &
];

virtualOnly = Select[
  records,
  #["ContributionClass"] === "V" &
];
```

pure soft virtual 可以同时要求整图是虚修正、且所有独立 virtual loop-basis edge 都属于 Soft sector：

```wl
pureSoftVirtual = Select[
  records,
  #["ContributionClass"] === "V" &&
    Union[Lookup[#["VirtualLoopBasisLines"], "Sector"]] === {"Soft"} &
];
```

如果只要求“至少有一个独立 virtual loop-basis edge 属于 Soft sector”，而允许同一 contribution 还有其他 virtual sector，可筛：

```wl
withSoftVirtual = Select[
  records,
  MemberQ[Lookup[#["VirtualLoopBasisLines"], "Sector"], "Soft"] &
];
```

RV 也可以同时约束 real 与 virtual 内容：

```wl
softRealSoftVirtualRV = Select[
  records,
  #["ContributionClass"] === "RV" &&
    Count[Lookup[#["AdditionalRealEmissions"], "Sector"], "Soft"] === 1 &&
    Union[Lookup[#["VirtualLoopBasisLines"], "Sector"]] === {"Soft"} &
];
```

双 `NCollinear` 实发射只需将 real-mode 条件改成 `{"NCollinear","NCollinear"}`；zero-bin 可用 `<|"SubtractionRegion"->"ZeroBin"|>` 筛选。实粒子的 `Mode`/`Sector`、全部未切线的 `UncutLines` 拓扑、以及独立虚圈的 `VirtualLoopBasisLines` field/sector 是三套独立字段，不把虚 sector 冒充 cut-particle mode，也不把 Born/tree uncut line 冒充虚圈。没有显式 Born cut 时，ledger 仍保留图号、拓扑、integrand、uncut topology、virtual loop-basis field/sector、region tag 和积分结果，但 `ContributionClass` 与 Born-relative real 字段保持 `Missing`，不会猜测。当前 ledger 只在内存／返回结果中产生，磁盘显式保存接口另行定义。**该 ledger 是当前工作树中的候选接口：包加载和合成记录查询已检查，但尚未在真实多图请求上验收；不会为此重跑已经完成的计算，剩余验收见 PLAN。**

EFTrix 仅保留独立数学操作 `PrincipalPart[expression,variable]`：它只从**已经存在的有限 Laurent 表达式**提取负整数幂，不调用 `Series`、不取极限、不执行 subtraction，不推断 counterterm、operator basis 或 mixing。标准 FeynCalc 的向量、Dirac 链和颜色张量只要不依赖当前标量变量，就作为系数保留。用户决定如何得到 Laurent 表达式以及如何解释和使用所得 principal part。

当前还提供独立的 EFTrix↔FeynCalc 数学表达式互操作层。`MathematicalExpressionView` 只从 task/reduction/evaluation 对象读取当前 payload，不隐式递归验证来源；`FeynCalcExpressionData`／`ToFeynCalcExpression` 将 Lorentz、color、Dirac、ordered products、causal denominators、IBP GLI 和 scalar special functions转换为 当前运行环境中的 FeynCalc 可接收的 internal form，`FromFeynCalcExpression` 独立解析 native tree，`ValidateFeynCalcRoundTrip` 验证数学内容往返一致。FeynCalc 按需加载，不参与图生成、积分选择，也不执行 regulator／Laurent expression expansion；它不是第二份权威表达式。表示互操作的既有数学范围不因本轮对象精简扩大；改造后的有限支撑积分链、多向量表示和完整请求的剩余验收见 PLAN。

当前 OPMC 的 `PhaseSpaceSupport` 默认声明为所有 Soft cut 粒子的总 `n·p` 满足 `Σ_s n·p_s<Q`；一圈为 `0<k_s^+<Q`。该有限域在 zero-bin 中继承，不能被 homogeneous expansion 消掉。现有一圈算法包含同域 realization 的积分前精确聚合、带减除符号的坐标身份保持、仿射 soft 坐标作用、Fourier 对偶缩放和有限 Bessel 端点处理。共享 Wick/AntiT、Wilson 路径与 QGRAF 投影变化之后，当前源码已 fresh 验收 OPMC 的 0/1/2 圈完整 cut/source-choice 结构：所有 realization 的有序 Wick 奇偶性通过独立 permutation 检查，全部 bulk rules 的 branch-adjoint 往返闭合；0/1 圈 tree-cut 完整密度在两个全局 gluon polarization reference 的同一精确 on-shell 点逐通道相等。该范围不等于完整一圈积分已重新验收，也不等于二圈符号收缩或积分完成；这些请求级工作仍按 PLAN 推进。纯 `Bare` 与含 zero-bin 的 region-subtracted 集合仍由显式接口区分，不自动混用。

**有限支撑 OPMC 的完整二圈积分结果尚未完成。** 当前主线是剩余 RV／RR 的合法数学表示、第三方后端求值、源域/分布条件和逐源 exact-bare 终端结果对应；regulator expansion 不作为 Bare 完成条件。随后其他请求阶段实际要求的 integrated overlap、反项与重整化另行处理。详细未完成项只在 [PLAN.md](PLAN.md) 维护。

## 无纵向截断的 outgoing-dipole soft 问题

`Examples/EEC/BackToBackSoftProblem.wl` 声明 `W_v=P exp[-i g0 Integral_0^Infinity ds v.A]` 与 `O=W_n W_nbar^dagger`，在 `iD=iPartial-g0 A` 约定下取消共同有限端点的规范变换。该问题只测量总横向 recoil，不继承 OPMC 的 `theta(Q-sum kplus)`。

EEC 问题通过 Physics 层的 `SCETIIWithExponentialRapidity[SCETIIReferenceModel]` 明确移除 reference model 的 Becher–Bell cut-local rapidity prescription，并由源几何 `y=b_perp+i tau (n+nbar)`、`tau=Exp[-EulerGamma]/nu>0` 产生 `Exp[-tau Sum[kplus+kminus]]`。随后 `SCETIIWithCutPolarizationReference` 只重建同一模型的物理 gluon cut projector；reference/OPMC 的默认模型本身不被改写。没有物理纵向 cutoff。当前 EEC 默认极化参考为 `n`，对全部图固定，内部传播子保持 Feynman gauge。Bare 积分始终保留有限正 `tau` 与一般 `D`；小 `tau` 或 `D->4` 的展开不属于 Bare 计算。

数学路径由完整被积核决定：纯虚或已证明代数为零的完整任务可使用 `EvaluateDomainScalingIntegral`；非零指数权重破坏共同 boost 齐次性，真实贡献不因此置零。`BuildLightConeScalarKernel` 保留原域和处方；`IntegrateNullEikonalLoop` 对明确的单虚 loop/null-transfer 子积分使用 Euler–Schwinger 定理；`EvaluateSingleCutLaplaceIntegral` 在有限 regulator 下完成带正指数权重的单 cut Fourier/Laplace 积分。`EvaluateTwoCutUnitEndpointLaplaceIntegral` 对当前受限的两个 massless cuts/unit-transverse-endpoint family 同样在一般 regulator 下完成全部积分：可分离端点部分给出两个一体精确矩的乘积，相关部分在两体角积分后给出普通 `HypergeometricPFQ` 与标准 Kampé de Fériet 双超几何函数。整个路径不取 regulator 极限或 Laurent 展开。

当前指数正则化 EEC 在 `b_perp^2>0`、leading power、一个无质量 reference quark flavor 的声明范围内，零/一/二圈当前 source 集合已经闭合到一般 regulator 下的完整 `BareMatrixElementIR`：纯虚 scaleless 项按纯 DR 亚纯恒等式为零；一实发射、实-虚和当前双实 family 的积分全部完成；Gamma、普通超几何和 Kampé de Fériet 中的维数/快度 regulator 依赖及亚纯 poles 原样保留。可执行入口仍是 `Examples/EEC/BackToBackSoftCalculation.wl` 中的 `EECBackToBackSoftCalculation`。调用者只提供 `QGRAFBackend` 和 `SquaredDistance`；Bare 路径不依赖 HypExp 或 dimensional-expansion convention，也不做 regulator limit、Laurent expansion、counterterm 或 renormalization。

当前 reference 模型只有一个无质量 quark flavor（`T_F=1/2`），不冒充任意 `n_f` 的运行时求和。旧单侧解析处方下的无尺度零不是当前指数正则化 EEC 的答案。新增路径不表示一般多圈积分完备，也不完成有限支撑 OPMC 的 RV/RR；OPMC 受共享语义变化影响的 source/Wick/adjoint 与低阶精确点规范参考检查已经 fresh 执行，完整积分和请求级物理闭合仍按 PLAN 推进。光锥基的正归一化来自输入；null-Euler 方法显式变换到标准化坐标并检查逆变换，不拒绝其他合法归一化。EEC 计算入口成功时直接返回最终 `BareMatrixElementIR`；graph/cut/source/evaluation 内部对象不随最终结果返回。

## 请求与模型范围

当前 SCET-II 模型覆盖 massless soft/n-collinear/nbar-collinear modes、projected collinear quarks、显式 physical-polarization gluon cuts、三个 sector 的 ghost/antighost 以及单 active reference flavor。模型不包含 Glauber，不提供任意 `n_f` 的运行时求和，也不宣称覆盖所有 SCET-II 过程。

`CalculationRequest` 明确携带 `LoopOrder`、`TargetStage`、`Parameters`、`Regulators`、`Renormalization` 与 `AnalyticTarget`。Bare 的正则化声明只包含参数、定义域、假设和质量维数；声明列表的顺序不表示极限顺序，额外的展开字段被拒绝。`Regulators` 只声明定义 bare 问题所需的标量 regulator 参数，不包含极限、极限顺序或展开阶数。`LoopOrder`、EFT power counting 与模型派生的 perturbative coupling order 是不同概念；当前 EFT 内容限定为模型声明的 Leading Power。

## 从当前源码加载

在 EFTrix 节点的新 Wolfram kernel 中显式加载当前 checkout：

```wl
projectRoot = "/workspace/EFTrix";
Get[FileNameJoin[{projectRoot, "Kernel", "EFTrix.wl"}]];
Get[FileNameJoin[{
  projectRoot, "Kernel", "EFTrix", "Physics", "SCETII.wl"
}]];
```

框架 context 是 ``EFTrix` ``，模型 context 是 ``EFTrix`Physics`SCETII` ``。核对当前源码时使用显式 `Get`；不要仅凭既有会话中的 `Needs` 成功判断加载了当前工作树。

OPMC 当前问题声明位于 [Examples/OPMC/QuarkDGLAPProblem.wl](Examples/OPMC/QuarkDGLAPProblem.wl)，detector 参数位于 [Examples/OPMC/QuarkDGLAPDetector.wl](Examples/OPMC/QuarkDGLAPDetector.wl)。`OPMCQuarkDGLAPProblem` 的唯一新增物理选项是 `PhaseSpaceSupport`；默认值为 `OPMCQuarkDGLAPPhaseSpaceSupport`，即 Soft cut 总 plus 动量小于 `Q`。调用者可以显式传入另一组 `CutStatePhaseSpaceSupport` 声明（空列表表示不额外施加 support），但这不会改变 SCET-II 当前唯一使用的 Becher–Bell rapidity prescription。Example 只声明物理输入与物理检验，不拥有另一套计算算法。

## 执行边界

`AssembleBareIntegrand` 成功时返回逐 realization 的对象列表；失败不是空贡献。rapidity、phase-space、reduction 与 backend 阶段必须保留 contribution identity 和失败传播，不能过滤失败后继续宣称完整。

QGRAF、FORM、Blade、Kira、NeatIBP 等外部工具都要求调用者显式提供当前 executable/package root、独占 job directory 和必要资源设置。工具通信文件只属于本次作业生命周期，成功、失败或中止后按对应 backend 契约清理。

Notebook/终端摘要只用于显示现有对象，不触发隐式求值、后端执行或文件恢复。`InputForm`/`FullForm` 和对象数据用于审查真实结构。

## 文档导航

| 文档 | 唯一职责 |
| --- | --- |
| [AGENTS.md](AGENTS.md) | 项目原则、执行边界、资源与数据生命周期。 |
| [ARCHITECTURE.md](ARCHITECTURE.md) | 当前代码结构、接口、数据契约、算法能力与验证边界。 |
| [PLAN.md](PLAN.md) | 只记录当前仍未完成的实现、物理验收和资源工作。 |

文档只描述当前源码和仍有效的下一步；版本历史由 Git 承载。
