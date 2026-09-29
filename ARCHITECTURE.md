# EFTrix 架构

EFTrix 从有效场论的物理声明出发，自动得到积分后的裸矩阵元（Bare）。本文说明计算对象、主流程、各层职责、积分层的组织方式、外部工具与阶段交付。项目原则见 [AGENTS.md](AGENTS.md)，模块内部算法见各源文件的注释。

## 1. 计算目标

物理模型声明自由度、相互作用、算符及其 EFT 缩放；计算请求声明圈阶、测量、参数与正则化。对圈阶 \(L\) 和 EFT 阶 \(p\)，双插入的裸矩阵元是全部物理 cut 贡献的积分后总和：

\[
\mathcal B^{(L,p)}[\mathcal M;\boldsymbol\rho]
 =\sum_{c\in\mathcal C_{L,p}}\sum_{a\in\mathcal A_c}
   \int_{\Omega_c}\mathrm d\mu_c\;
   \mathcal I_{c,a}(\ell,k)\,
   \mathcal M_c(k)\,
   \mathcal R_c(\ell,k;\boldsymbol\rho).
\]

\(c\) 是前向图及其物理 cut，\(a\) 是同一 cut 上源项、顶点规则与 Wilson 线附着的一次组装选择；\(\ell\)、\(k\) 是虚圈动量与 cut 动量。\(\mathcal I\) 含耦合、传播子、指标收缩、统计符号与对称因子，\(\mathcal M\) 是测量权重，\(\mathcal R\) 是实际的正则化因子；\(\Omega_c\) 与 \(\mathrm d\mu_c\) 含在壳条件、正能支撑、运动学约束与归一化。

Bare 是这个和式按请求 `"RegulatorExpansion"` 声明的有序展开序列（每项引用一个已声明的 regulator，可带仿射代换如 \(D=4-2\epsilon\)，并给出目标阶）展开并截断后的解析表达式，连同定义域、条件与分支一起交付；列表可为空或含任意多项，先展开第一项。所有完成值（master、来源、外层积分）都是同一截断 Laurent 形式并记录精确到的阶，由 [RegulatorExpansion](Kernel/Mathematics/Asymptotics/RegulatorExpansion.wl) 的截断代数传递。区域减除与重整化是 Bare 之后的独立操作。

## 2. 核心对象

| 对象 | 含义 | 与相邻层的关系 |
| --- | --- | --- |
| 物理 cut（`CutGraphIR`） | 前向图在 T／AntiT 两支之间的切分，确定共同在壳中间态与 cut 身份 | 一个前向图有多个 cut；一个 cut 的贡献通常需要多个积分 |
| 完整 cut 贡献 \(\mathcal C_c\) | 同一 cut 的全部组装项与积分完成后的精确和 | 每个 cut 恰有一个；它是物理报告中的"该 cut 的结果" |
| realization | 固定 cut 后源规则、相互作用规则与 Wilson 线附着的一次相容选择，产生一个瞬态被积式成员 | 同一积分上下文的成员精确相加后形成源积分任务 |
| 源积分任务（`IntegralTaskIR`） | 同一 cut 中积分变量、域、测度、支撑、处方与外层结构相同的成员之和 | 通过 `CutGraphSignature` 归属其 cut；投影后可为零、属于一个族或分解为多个族问题 |
| 族投影分量（`IBPFamilyProjectionIR.Components`） | 外部因子 × IBP 标量积分的有限多项式，可带精确参数积分绑定 | 连通 loop block 内为线性组合，独立 block 为积分乘积 |
| 单源结果（`IntegralReductionOutcome`） | 路由给出的 `Value`（零或解析值）或 `Remainder`（没有模块接收的积分） | 共享集合之外的每个来源恰有一个 |
| IBP 标量积分（`IBPIntegralIR`） | 积分族 \(f\) 中整数指标 \(\boldsymbol\nu\) 的格点积分 \(I_{f\boldsymbol\nu}\) | 同一积分可从多个 cut 获得不同系数 |
| IBP 族问题（`IBPReductionProblemIR`） | loop／external 动量、分母、cut mask、处方、测度与目标积分集合 | 等价族映射到同一代表族，目标并集只约化一次 |
| 约化结果（`IBPReductionResultIR`） | 目标积分到 master 的精确线性关系及 master 列表 | 由 IBP 后端输出直接构成 |
| master 值（`FamilyIntegralEvaluationIR`） | master 的解析表达式、归一化、运动学条件、收敛域与解析延拓 | 代回各来源的 master 系数 |
| 裸矩阵元（`BareMatrixElementIR`） | 全部 cut 贡献积分后的总表达式、参数、条件与计算目标 | 由 `BareMatrixElementResult` 交付 |

各层的线性关系是

\[
  \mathcal K_c=\sum_{r\in\mathcal R_c}\mathcal K_{cr},
  \qquad
  \mathcal C_c=\sum_{t\in\mathcal T_c}\mathcal E_{ct}
   =\sum_{f,\boldsymbol\nu}A_{cf\boldsymbol\nu}\,I_{f\boldsymbol\nu},
  \qquad
  \mathcal B=\sum_c\mathcal C_c ,
\]

\(\mathcal R_c\)、\(\mathcal T_c\) 是 cut \(c\) 的 realization 与 task 集合，它们在精确聚合与回装后消失。独立 loop block 的项写作 \(A_{c\alpha}\prod_{b}I_{f_b\boldsymbol\nu_b}\)，各因子分别约化后按乘积回装。

物理报告使用请求、前向图、物理 cut、完整 cut 贡献与 Bare；标量积分、族、master 等数学中间对象在显式请求的阶段数据中查看。

## 3. 主流程与阶段

```mermaid
flowchart TD
    Model["EFT 模型<br/>场、相互作用、算符、power counting"] --> Resolve["编译本阶物理规则"]
    Request["计算请求<br/>圈阶、测量、参数、regulator"] --> Resolve
    Resolve --> Graphs["生成前向图，枚举物理 cut"]
    Graphs --> Sources["组装被积式<br/>物化测度、支撑与 regulator<br/>形成源积分任务"]
    Sources --> Route["按数学结构路由<br/>单源求值或进入共享集合"]
    Route --> Families["投影到公共积分族<br/>合并目标"]
    Families --> IBP["IBP 约化"]
    IBP --> Masters["master 解析求值"]
    Masters --> Outer["代回来源系数<br/>完成外层积分"]
    Outer --> Bare["装配 Bare"]
```

完整请求由 `CalculateBareMatrixElement` 在一个有界队列中执行：组装、投影与系数累加流水进行，IBP 在目标并集确定后执行。同一链条也可以按阶段执行和保存：

| 阶段入口 | 产物 | 科学内容 |
| --- | --- | --- |
| `GenerateMatrixElementGraphs` | `GraphGenerationResult` | 编译后的问题、有物理 cut 的前向图、可选的 Born 分类 |
| `BuildBareIntegralSources` | `BareIntegralAssemblyResult` | 全部源积分任务、积分上下文与来源编号 |
| `ProjectBareIntegralFamilies` | `BareIntegralFamilyInventoryResult` | 单源结果，以及已分类的共享集合（公共族、合并目标、成员映射） |
| `ReduceBareIntegralCollection` | `BareIntegralReductionResult` | master 线性组合、已得解析值、剩余积分与来源映射；可对余项再次调用 |
| `AssembleBareMatrixElementResult` | `BareMatrixElementResult` | 全部值完成后的 Bare 与报告上下文 |

`EvaluateBareIntegralCollection` 从组装产物一次完成全部积分。每个阶段产物有 `Write…Result`／`Read…Result` 与 `Write…Report`。`CalculateBareMatrixElement` 给定 `"StageDirectory"` 时逐阶段计算并写出各阶段 WXF、HTML 报告与 `index.html`。阶段数据中的后端以 `IntegralRuntimeCapability[name]` 引用，由接续调用的上下文绑定；`ProjectBareIntegralFamilies`、`ReduceBareIntegralCollection` 与 `EvaluateBareIntegralCollection` 可用 `"Execution" -> <|"IBPBackend" -> …, "AnalyticBackend" -> …|>` 指定本次的后端。

`CalculateBareMatrixElement[reduction, execution]` 接受显式读取的 `BareIntegralReductionResult`，保留其已完成值，只接续余项。第二个参数仅绑定本次 IBP 与解析后端。给定新的阶段目录时，输入保存为 `04-reduction-0`，后续约化轮次和 Bare 自动写出。OPMC 正式脚本用 `--resume reduction.wxf [workers] [stageDirectory]` 调用同一入口，默认新建阶段目录。

实现：[请求解析](Kernel/Calculation/SpecificationResolution.wl)、[问题编译](Kernel/Calculation/MatrixElementCompilation.wl)、[请求编排](Kernel/Calculation/Bare/Requests.wl)、[阶段执行](Kernel/Calculation/Bare/Stages.wl)。

## 4. 物理层：从声明到源积分

### 4.1 物理输入

| 输入 | 内容 | 在流水线中的作用 |
| --- | --- | --- |
| 模型与源算符 | 场、相互作用、源、EFT 缩放、cut 方案与区域声明 | 生成本阶规则、源发射、共轭与 cut 规则 |
| 测量与 cut 态运动学 | 中间态求和、测量的动量组合、约束 | 生成测量权重、delta 约束与正能支撑 |
| 请求、参数与正则化 | 圈阶、目标阶段、参数域、regulator | 确定微扰预算、参数假设与实际 regulator 核 |

参数的质量维数、定义域与假设在声明处给出；编译展开缺省约定，并由模型的耦合阶规则得到本阶预算。当前接入的模型是 [SCET-II](Kernel/Physics/SCETII)。

### 4.2 前向图与物理 cut

QGRAF 按本阶规则生成组合拓扑；解析器按语法读取输出，把别名映射回规则对象，框架再还原为前向图并枚举物理 cut。cut 将前向图分为 T 与 AntiT 两支：同一支内的未切线是虚传播子，跨支的 cut 线是在壳中间态粒子。

cut 方案由模型声明。`AmputatedCutLegs` 表示 cut 粒子为截断外态，此时与 cut 边串联的外腿传播子所在的 cut 不构成贡献；`VanishingSourceSubgraphs` 表示只经单个源顶点相连的无尺度纯虚子图为零。SCET-II 由 `SCETIICutScheme` 同时声明二者。

`GraphGenerationResult` 保存有物理 cut 的前向图，cut ID 的首项是前向图 ID，前向图 ID 的末项是 QGRAF 图号。R／V、RR／RV／VV 是相对显式 Born 通道的整 cut 分类，只写入报告与贡献元数据。

实现：[生图](Kernel/Calculation/Graphs/Generation.wl)、[QGRAF 投影](Kernel/Calculation/Graphs/QGRAFProjection.wl)、[物理 cut](Kernel/Calculation/Graphs/Cuts.wl)、[Born 分类](Kernel/Calculation/Contributions/BornClassification.wl)、[动量路由](Kernel/Mathematics/Graphs/MomentumRouting.wl)。

### 4.3 被积式、测度与支撑

组装器按本阶耦合预算逐个物化 realization，把传播子、顶点、测量与 cut 测度装配成被积式。Grassmann 配对给出费米统计符号；AntiT 的伴随同时作用于指标与非交换乘积顺序；Wilson 线方向决定发射次序、耦合符号与极点处方。颜色、Dirac 与 Lorentz 代数由共同数学层执行，闭合 Clifford 网络可交给 FORM。

正则化声明物化为被积式或测度中的实际因子，例如快度处方给出 cut 动量的解析幂。相空间保留协变在壳测度、守恒 delta 与正能支撑；由测量与 regulator 表达式确定的动量组合通过 delta 恒等式分离为外层变量，其余虚动量与 cut 动量留在内层族积分中。约束消元与坐标替换同步变换核、测度、Jacobian 与支撑。

区域展开是独立的显式操作：按模型声明的缩放同时展开核、测度与支撑，overlap 组合系数由容斥关系确定。Bare 主链消费原始源积分。

实现：[被积式组装](Kernel/Calculation/Integrands/BareAssembly.wl)、[源生产](Kernel/Calculation/Bare/Sources.wl)、[regulator 物化](Kernel/Calculation/Integrands/CutPhaseSpaceRegulators.wl)、[相空间](Kernel/Calculation/Integrands/CutPhaseSpace.wl)、[区域展开](Kernel/Calculation/Contributions/RegionExpansion.wl)、[区域组合](Kernel/Calculation/Contributions/RegionSubtractions.wl)。

## 5. 积分层

积分层的输入是"表达式＋变量与域＋假设＋支撑＋处方"，按数学结构选择方法。

### 5.1 结构路由

每个约化模块是 [Reductions](Kernel/Integration/Reductions) 中的一个文件，用 `DefineIntegralReduction[name, spec]` 声明一次：

| 字段 | 含义 |
| --- | --- |
| `Input`、`Target` | 接收的输入 head 与产出的目标 head |
| `Structure` | 接收的积分结构键，如坐标种类 `CoordinateKinds` |
| `Priority` | 同一结构上多个模块的次序，数值小者先 |
| `Context` | 从请求上下文取用的能力，如 `IBPBackend` |
| `Prepare`／`Prepared`／`Evaluate` 或 `Rule`／`When` | 单个输入的准备与求值；准备返回 `None` 表示输入不属于本模块形式 |
| `Collection` | 共享集合的 `Prepare`、`Evaluate`、`AssemblyData`、`Assemble`：先收集全部来源，统一执行独立条目，再逐源装配 |

[ReductionModules](Kernel/Integration/ReductionModules.wl) 在加载时发现这些声明并编译结构索引；[Admission](Kernel/Integration/Admission.wl) 按结构键取候选，交给第一个接收输入的模块；[Pipeline](Kernel/Integration/Pipeline.wl) 执行其运算链。所有待积表达式先尝试 IBP 的表示变换、族投影与显式后端适用范围，不能因 `Outer` 标签跳过。当前表示或后端不能承接时返回 `None`，再尝试其他方法；内部构造错误与后端进程错误仍传播。模块返回解析值或剩余积分，剩余积分回到同一路由，重新先尝试 IBP。当前模块按 `Priority` 为：

| 模块 | 接收的结构 |
| --- | --- |
| `IBPReduction` | 优先承接全维动量积分，含 reverse-unitarity cut、可引入标量投影约束的测量权重与原先标为 Outer 的动量（共享集合） |
| `ZeroIntegrand` | 恒为零的被积式 |
| `ZeroVariable` | 没有剩余积分变量与分布的显式标量核 |
| `FullyConstrainedMasslessPhaseSpace` | 被纵向与横向 delta 完全固定的无质量正能动量 |
| `LinearMomentumConstraints` | 消去全维动量的固定光锥投影与零横向约束，将剩余实坐标连同原支撑写入标量积分 |
| `SymbolicIntegration` | 来源回装后的完整动量核与显式标量参数积分 |
| `IBPSourceMasterEvaluation` | 已约化来源的净 master 系数（共享集合） |

### 5.2 公共积分族

族投影在每个连通 loop block 内建立独立标量积坐标（\(L\) 条圈动量、\(E\) 条外动量时共 \(L(L+1)/2+LE\) 个），把分母、分子与归一化写成 `IBPIntegralIR` 的精确线性组合；不依赖族动量的 delta、theta 与测量因子留在 `ExternalFactor`。cut 用 reverse unitarity 表示为带 cut 标记的分母；符号非整数幂优先拆为族数据中的基准幂 `SymbolicIBP` 与整数指标。相关的符号幂分母在初始收敛域用 Euler／Feynman 参数合并，参数积分作为 `IRDeclaredIntegral` 随分量保存。若该表示或配置的后端不能接收，继续尝试下述标量投影表示；这些 IBP 表示都不能接收时，才路由到其他积分模块。

依赖族动量的非有理权重（包括测量函数和非整数幂）通过恒等式 \(F(f(k))=\int ds\,F(s)\delta(s-f(k))\) 转成标量投影积分与线性 cut。只在原有在壳方程模下选独立的实标量积坐标；相关投影在权重中代数替换，避免丢掉辅助参数间的 delta 分布。参数域、权重和归一化保留在现有 `ParameterIntegral`／`IRDeclaredIntegral` 中，权重在绑定内。线性 cut 的多项式不重归一化，也不附加正能 theta；物理 cut 继续保留其正能动量。仍被外层约束固定的动量先作为族的外参。实现：[标量投影分布](Kernel/Mathematics/Integrals/ScalarProductDistributions.wl)。

族规范化固定外动量身份，在带符号置换下识别等价族，映射到代表族并保留逆映射。在每个 cut 内先得到系数矩阵

\[
 A_{cf\boldsymbol\nu}(q)=\sum_{t\in\mathcal T_c}A_{ctf\boldsymbol\nu}(q),
 \qquad
 \mathcal C_c=\sum_f\int_{\Omega_{cf}}\mathrm d\mu_{cf}(q)\sum_{\boldsymbol\nu}A_{cf\boldsymbol\nu}(q)\,I_{f\boldsymbol\nu}(q),
\]

\(q\) 是外层变量。每个代表族的非零目标并集提交一次 IBP，逐 cut 系数分别作用在约化关系上。

实现：[数学输入](Kernel/Integration/Tasks/MathematicalInput.wl)、[族投影](Kernel/Integration/IBP/FamilyProjection.wl)、[族集合](Kernel/Integration/IBP/FamilyInventory.wl)、[动量标量化](Kernel/Mathematics/Integrals/LoopScalarization.wl)、[族坐标](Kernel/Mathematics/IBP/FamilyCoordinates.wl)、[族等价](Kernel/Mathematics/IBP/FamilyEquivalence.wl)。

### 5.3 IBP 约化

IBP 给出

\[
 I_{f\boldsymbol\nu}=\sum_a r_{f\boldsymbol\nu a}M_{fa},
 \qquad
 C_{cfa}(q)=\sum_{\boldsymbol\nu}A_{cf\boldsymbol\nu}(q)\,r_{f\boldsymbol\nu a}(q),
\]

\(r\) 是精确约化系数，\(C_{cfa}\) 是 cut \(c\) 在 master 基上的系数。`IBPReduction` 使用请求显式提供的 Kira、Blade 或 NeatIBP 能力，按族的表示兼容性选择（符号基准幂由 Kira 的 `symbolic_ibp` 承载），并在请求内统一 `ExternalKinematics` 定义的标量积与外向量符号。代表族彼此独立并行，约化结果按原来源目标裁剪并逆映射。

### 5.4 master 解析求值

`EvaluateIBPMasters[problem, reduction, requirements, execution]` 为整组 master 选择求值方法；`requirements` 给出归一化与运动学条件，`execution` 给出 `IBPBackend` 与 `AnalyticBackend`。共享来源入口先从族定义构造正尺度变换，在成立的运动学域内分离一个尺度与无量纲比值；分母、标量积、约化系数、已知值和条件同步变换。所有候选共用单位尺度问题，尺度变换不再作为独立的 `Homogeneity` 求值候选。原输入及逆变换只在本次求值中保留：回装时仅对新完成的 master 恢复尺度幂、比值和外向量，已有完成值原样返回，source 继续使用原始约化系数。带绝对尺度限制、无法使用该图景的输入沿用原问题，不阻断其他候选。随后对全体任务构造所有候选的数学表示与直接求值输入，跨族规范化并合并相同积分。[MasterEvaluators](Kernel/Integration/MasterEvaluators) 中整组与直接候选统一按 `Priority`、方法名排序；每轮只执行当前余项上尚未尝试的最高优先级方法，同后端的直接输入按批执行。

`Plan` 或输入匹配不占有 master。每轮只移除实际完成的积分，并立即把完成值逆映射到所有等价来源，作为后续整族方法的已知值；正常返回的空结果或未求值成员继续路由，`Failure` 直接传播。去重键包含数学输入、方法、实际表示、条件与后端配置，局部生成坐标按 alpha 重命名；已知值改变时，先更新所有受影响的整族表示，包括先前 `Plan` 返回 `None` 的方法，再选择下一轮，直接积分输入继续复用。全部候选耗尽后才构造最终 master 余项。外层 source 路由仅在此时记住自身已耗尽的操作，避免原样重入；该记录不阻断 master 方法。

collection 的可选 `Continue[context, results]` 在控制器收齐一轮结果后返回下一轮 `Inputs`、`Context` 和作用域内的工作键；独立任务仍由同一有界队列并行执行。没有下一轮时才调用 `AssemblyData` 和各 source 的回装；暂停后恢复沿用已构造的候选输入。

| 候选 | 方法 |
| --- | --- |
| `Differential` | 当前自动入口在正能二体 cut 图景中，对运动学参数构造精确微分方程；导数目标经同一 IBP 入口约化，边界由原积分在常数化锚点处构造，整组交给 `DSolveValue` |
| `LightCone` | 正能 cut 的光锥分区、横向高斯积分与 Euler／MB 表示；独立 Barnes 块至多二维时交给解析后端 |
| `Symbolic` | 把每个 master 构造成完整积分输入，交给 Wolfram 隔离后端；FeynCalc 参数化，Euler 型输入经 MBConicHulls 留数与 FeynGKZ 闭式求和 |

微分方程由 [DifferentialSystems](Kernel/Mathematics/IBP/DifferentialSystems.wl) 增量构造；这层可处理多个不变量，追加缺失目标、经 IBP 闭合并输运已有基，不含一圈限制。当前自动求值入口经 [PositiveCuts](Kernel/Mathematics/IBP/PositiveCuts.wl) 构造边界图景，要求族内一个积分动量、两个正能 cut；[DifferentialEvaluation](Kernel/Integration/IBP/DifferentialEvaluation.wl) 还要求所选参数不进入 cut、Gram 与相关幂，活跃分母沿该参数仿射变化，并存在同号、无零点的常数化边界。这些是自动边界入口的限制，不是微分方程构造层或 EFTrix 整体的圈数限制；物理微扰圈阶也不等于族内积分动量数。[FamilyIntegration](Kernel/Integration/IBP/FamilyIntegration.wl) 另有一般实 Gram 表示的回退。已知函数的实际条件进入方程域；代数闭包逐次保留可显式确定的成员及其参数条件，最后一个成员确定后继续求解剩余代数关系。尚未解出的独立成员不会使已确定的值丢失或再次进入边界积分。方程在 [ExactDifferentialEquations](Kernel/Backends/ExactDifferentialEquations.wl) 中求解。只有求解需要 Fuchsian／epsilon 形式时才经 [Libra](Kernel/Backends/Libra.wl) 变换。

完成的 master 值是 `FamilyIntegralEvaluationIR`，未求出的 master 构成余项，由 `EvaluateIBPMasters[remainder, execution]` 接续。完成表达式不含未执行积分、IBP 标签、待定常数或绑定动量；它是按要求 `ExpansionOrders` 截断的 Laurent 展开，`"Expansion"` 记录精确到的阶。所需阶由来源系数的极点阶推导（`ibpMasterExpansionOrders`），来源回装按截断代数得到自身的阶，低于目标阶时以更深的阶重新请求同一组 master。值条件以 `ConditionalExpression` 传回，由 [AnalyticDomains](Kernel/Mathematics/Integrals/AnalyticDomains.wl) 合并。

[LightConeCuts](Kernel/Mathematics/IBP/LightConeCuts.wl) 保留完整维数下的动量变换 Jacobian、cut Jacobian、正能支撑与分区条件；没有横向外部方向时，相关收缩为零。当前光锥表示要求有效 cut 幂均为 1，并且选定独立 cut 动量后至多有一个依赖的二次 cut。[EulerMellinBarnes](Kernel/Mathematics/Integrals/EulerMellinBarnes.wl) 在内存中构造 Gamma 型表示，合并 Schwinger 幂、径向积分与 MB 轮廓的初始收敛条件；轮廓消元保留外部参数的实部，不把维数或 regulator 限为实数。Euler→MB→FeynGKZ 路径当前只接收至多二维的留数求和；LightCone→MB 按耦合块判断，最大块至多二维，MB 变量总数可以更大。独立一维块经 Meijer G 求值；原 MB 标度在所带条件下严格为正时，未被 `FunctionExpand` 进一步化简的 `MeijerG` 也作为解析结果保留。不完整的展开保留原 G 函数，不把未定义端点改成零。二维块由 MBConicHulls 取留数后交给 FeynGKZ 求闭式；适配器只映射包返回的特殊函数并保留绝对收敛域，不自行从级数系数拼接答案。没有附加条件的解析值与 `ConditionalExpression` 使用同一 sector 回装路径。

### 5.5 来源回装与外层积分

[SourceCoefficients](Kernel/Integration/IBP/SourceCoefficients.wl) 把同一来源、同一外层域与绑定的分量合并成净 master 多项式，[IBPSourceMasterEvaluation](Kernel/Integration/Reductions/IBPSourceMasterEvaluation.wl) 对等价族与相同要求只提交一次整组求值，[SourceBackMap](Kernel/Integration/IBP/SourceBackMap.wl) 与 [SourceEvaluation](Kernel/Integration/IBP/SourceEvaluation.wl) 按逆映射把 master 值代回各来源。随后外层计算

\[
 \mathcal B=\sum_c\sum_f\int_{\Omega_{cf}}\mathrm d\mu_{cf}(q)\sum_a C_{cfa}(q)\,M_{fa}(q),
\]

外层测度保留测量约束、正能量与剩余支撑。剩余的动量核与参数积分回到 IBP 优先的路由；当前 IBP 表示不能承接时，再由约束消元或 `SymbolicIntegration` 等模块处理。各步保留 Jacobian、归一化、参数条件与解析分支。全部来源完成后由 [Bare 装配](Kernel/Calculation/Bare/Assembly.wl) 合并解析上下文，得到 `BareMatrixElementIR`。

实 Gram 坐标按当前 master 的非零有效幂与全部 cut 构造，只保留这些分母及 cut 能量所需的外部方向；其余角方向并入横向 Gram 测度。局部几何按活跃分母索引复用，变换后的分母仍由原族索引寻址。类时参考向量可来自外部方向或其两两和、差，并保留实坐标条件与正能方向。当参考动量是未来向因果 cut 动量之和时，返回其正能与未来光锥支撑。普通 Lebesgue 密度的条件在积分域与显式支撑的交集内处理；只有非退化多项式 theta 边界可以按零测集取开放支撑，含 delta 或其导数时保留闭域。自由参数条件与收敛条件继续随解析值传递。标量记号转换不改写不变量内部的空间、向量等声明。

标量后端可用外部正实尺度归一化积分变量，并把实支撑写成按原变量顺序排列的柱状区间。数值函数的有理参数在有限端点有一次极点时，使用该坐标的一维射影变换转到正半轴，保留正 Jacobian、其余变量与积分顺序。master、DE 边界与外层积分共用 [MellinBarnesIntegration](Kernel/Backends/WolframAnalytic/MellinBarnesIntegration.wl)：有限直积区间或正半轴先转单位立方体，正的端点因子保留其主支，剩余多项式幂转为 Gamma 型 MB 输入；MBConicHulls 计算原点 Taylor 留数族，FeynGKZ 求和并映射到标准超几何函数或已有的 `KampeDeFeriet`。绝对收敛域随值返回；不采用任意候选级数或截断数值和。当前闭式求和接收至多二重规范求和，其余保留真实余项。

实二次支撑由 [QuadraticDomains](Kernel/Mathematics/Integrals/QuadraticDomains.wl) 检查数学形式：当两坐标仅出现在同一二次多项式幂与其 theta 支撑中，且系数为实、负 Hessian 正定时，完成平方并转为径向和角向区间。精确 Jacobian、外层 theta 与收敛条件保留；内层积分继续经过同一第三方求值链。

单坐标只出现在一个负二次多项式幂及其正支撑中时，同一模块通过完成平方把支撑区间转为单位区间，保留高度的外层 theta 与正实 Jacobian。参数区间路由检查不同坐标；改变积分次序前，在显式区间上证明密度具有固定相位。相同支撑的区间构造在当前批次内复用。全参数柱状分解不作未识别域的兜底，无法构造显式区间的部分保留原有隐式区域；因果边界极限只作用于已完成的 cut 积分值，含未完成积分余项的 cut master 直接判定未完成，不与待定积分交换次序。

固定相位的二维实密度若含正的齐次线性支撑，[RealDomains](Kernel/Mathematics/Integrals/RealDomains.wl) 可转为总量与比例坐标；Tonelli 条件排除依赖抵消的换序。支撑因子按其余支撑逐项化简，柱状分解确定比例区间，简化产生的全部外层 theta 显式保留。带其他坐标依赖因子的单坐标二次支撑也可作同一精确区间变换；此时只变换原来最内层的坐标，不因 Fourier 相位而交换积分次序。有限 Euler 密度中的振荡仿射指数因子先通过精确平移与缩放交给原生 `FourierTransform`，保留适合后续 Mellin 求值的 0F1／Bessel 表示；一般仿射指数使用原生 `FractionalD`，端点收敛仍由完整的多项式权重确定；指数的常数项在调用前精确提出，不使用外部包已知有误的 Meijer 转换。

一维仿射支撑按斜率正、负、零及端点重合自动分区；局部系数符号只用于规范化包输入，解析结果恢复原系数。每个非空分区均完成后才返回 `Piecewise`。Euler 参数化保留端点因子，必要时反射一维区间以选择收敛的级数表示；整数幂的符号及端点相等条件在构造 MB 输入前规范化。

cut 导数后的标量核使用因式分解与给定条件下的 `Refine`，不逐个 master 做全表达式 `Simplify` 搜索。提取区间后，再根据区间内部的正性分解多项式幂，避免等价的乘积幂表示阻碍后续 Euler／MB 输入构造。master 集合日志同时记录族／条件任务数、各任务的 master 数与总条目数。

内置 `Integrate` 只接收一个坐标、分子与分母次数均不超过二次的有理辅助积分。复杂定积分、不定积分及隐式区域不进入该回退；未求值操作以惰性表达式保留，同一请求不重复提交。专用包在调用者独占的临时目录内运行，MBConicHulls 各调用显式关闭并行；toolchain 副本禁止加载时自动启动子核，并修正 FeynGKZ 的闭式返回值与无前端目录行为。

原生请求在内层求值和外系数提取后共享相同的积分核；普通逐层求积遇到未求出的内层操作时，保留该嵌套余项。标量积分后端返回已完成部分与实际剩余定积分，适配器把后者写回现有 `IRDeclaredIntegral`，连同条件进入下一轮路由。仅改换绑定变量名不构成新的求值进展。已构造的显式最内层区间不因其积分尚未求值而退回隐式区域；该嵌套余项连同条件继续进入外层求解。回装原生区间时先规范化其条件，有限实坐标的无穷端点约束不会作为无穷标量值进入 IR。

单个 `MeijerG` 乘 Mellin 单项式、其参数与积分变量无关且自变量是正系数实幂时，[MellinIntegration](Kernel/Backends/WolframAnalytic/MellinIntegration.wl) 把正半轴积分交给原生 `MellinTransform` 的 `MeijerG` 方法，并显式保留收敛条件。该入口由 master、边界与外层积分共同消费，不新增复杂 `Integrate` 回退；其他域与函数结构仍由已有方法处理或保留真实余项。

连续两层正半轴积分若可表示为乘积或比值尺度的卷积，[MellinIntegration](Kernel/Backends/WolframAnalytic/MellinIntegration.wl) 用原生平方 Mellin 矩构造共同的绝对收敛域，再交给 Wolfram 的卷积与 Mellin 变换求值。平方矩在目标实部两侧的正间距存在时，由 Cauchy–Schwarz 保证加权绝对可积；间距被消去，条件随最终值返回。因子、辅助坐标和平方矩只在求值过程中使用，不新增阶段对象或保存契约。外层权重可在内层绑定重命名后精确移入卷积核，避免捕获同名自由参数；内层携带的坐标条件必须在实际迭代区间上消去，不能当成额外积分域假设。对数值函数参数中代数幂包裹的有理端点极点，同样可使用正 Jacobian 的射影坐标。自动合并的指数和按变量依赖拆分后再构造卷积，平方矩的绝对收敛要求保持不变。

## 6. 分层与目录

| 层 | 职责 | 源码 |
| --- | --- | --- |
| 物理声明 | 场、相互作用、源算符、power counting、cut、测量、正则化与区域 | [Physics](Kernel/Physics)、[Examples](Examples) |
| 计算编排 | 把物理声明变成图与源积分，组织阶段与 Bare 装配 | [Calculation](Kernel/Calculation) |
| 积分 | 结构路由、族表示、IBP、master 求值与外层积分 | [Integration](Kernel/Integration) |
| 通用数学 | 代数、图论、运动学、积分坐标与域、族关系、渐近展开 | [Mathematics](Kernel/Mathematics) |
| 对象 | 物理与数学数据对象及其构造器 | [IR](Kernel/IR) |
| 工具适配 | 数学任务到外部协议的翻译与输出解析 | [Backends](Kernel/Backends) |
| 执行 | 调度器、worker、外部进程与独占工作区 | [Execution](Kernel/Execution)、[Runtime](Runtime) |
| 交付 | 阶段读写、报告与逐贡献 ledger | [IO](Kernel/IO)、[Presentation](Kernel/Presentation)、[Diagnostics](Kernel/Diagnostics) |

主包 [EFTrix.wl](Kernel/EFTrix.wl) 以显式加载表组织框架实现，物理模型有独立入口。积分模块目录按文件发现声明，串行与并行使用同一份源码。

## 7. 外部工具

| 工具 | 后端对象 | 职责 | 适配器 |
| --- | --- | --- | --- |
| QGRAF | `QGRAFBackend` | 组合拓扑生成 | [QGRAF.wl](Kernel/Backends/QGRAF.wl) |
| FORM／TFORM | `FORMBackend` | 显式 Clifford 与代数任务 | [FORM](Kernel/Backends/FORM) |
| Kira（FireFly／Fermat） | `KiraBackend` | IBP 约化，含 cut、线性分母与符号基准幂 | [Kira.wl](Kernel/Backends/IBP/Kira.wl) |
| NeatIBP→Kira | `NeatIBPBackend` | IBP 约化 | [NeatIBP.wl](Kernel/Backends/IBP/NeatIBP.wl) |
| Blade＋FiniteFlow | `BladeBackend` | IBP 约化 | [Blade.wl](Kernel/Backends/IBP/Blade.wl) |
| Libra | `LibraBackend` | 微分方程在所声明展开变量下的 epsilon 形式变换 | [Libra.wl](Kernel/Backends/Libra.wl) |
| Wolfram 隔离内核 | `WolframAnalyticBackend` | 解析积分、微分方程求解；可配置 FeynCalc、HYPERDIRE、SpecialFunctions、FeynGKZ、MBConicHulls 包 | [WolframAnalytic](Kernel/Backends/WolframAnalytic) |

第三方工具安装在仓库外，经 `Config/local.env` 引入；调用时显式传入可执行文件、包路径、作业根目录与资源配置。IBP 后端的输入范围由 [IBP 输入边界](Kernel/Backends/IBP/Input.wl) 与各适配器定义，重叠能力按请求中的显式顺序选择。

每次外部任务在本次独占的临时目录中通过文件通信，读取退出状态与输出后释放进程句柄与标准流，并在成功、失败与中止时清理子进程和目录。输出解析后直接使用：约化规则与 master 列表组成 `IBPReductionResultIR`，Libra 变换与解析后端的值交给后续计算。进程失败、输出缺失或无法解析是真实错误。解析后端按批执行：同一批的输入共用一个进程，公共字段只传一次，`TimeConstraint` 缺省为 `Infinity`。

`WolframAnalyticBackend` 的可选 `"LogDirectory"` 指向调用者创建的日志目录。[Progress](Kernel/Execution/Progress.wl) 为每个进程写入 `progress-<PID>.jsonl`，每条写完即关闭文件以便实时读取。master 层记录共享族任务数、problem/family 身份、master 列表、已完成数量与方法尝试；解析进程记录批次成员、边界成员和积分、求和、支撑域分解等实际操作的开始、返回、中止与耗时。`Span`/`ParentSpan` 关联同一进程内的嵌套调用，`RequestDirectory` 与调用方 PID 关联外部批次。日志只消费当前计算数据，不保存解析值或参与求解；原生操作未返回时不推测其内部完成百分比。

## 8. 调度与资源

[Scheduler](Kernel/Execution/Scheduler.wl) 按真实依赖调度独立的数学任务：请求级共享数据每个 worker 安装一次，cut 上下文由 worker 就地准备并在用完后释放，并发数限制在途任务。结果、错误与取消沿依赖传播；错误携带所在 cut 与原始积分，由 `BareCalculationFailureSummary` 展示，发生错误时停止续派并清理本任务的资源。同一请求内的未解工作以精确的问题、约化、已完成成员、条件与能力为键共享，请求结束时释放。

## 9. 阶段读写与报告

阶段文件只在调用者指定的位置读写当前格式；下游阶段直接使用读取到的上游产物。报告消费阶段对象，使用模型与 Example 声明的标题、符号与 LaTeX，以英文和标准记号展示本阶段的输入输出，并通过稳定积分编号链接上游。拓扑以顶点、腿与传播子端点编号表示，对称因子记为 \(S\)；费曼图绘制由调用者提供。最终报告展示 Bare 的总解析表达式。

结果消费侧另有 FeynCalc 表达式桥接（`ToFeynCalcExpression`、`FromFeynCalcExpression`）与 `PrincipalPart`（从有限 Laurent 表达式提取负幂部分）。

报告的特殊函数记号覆盖普通及正则化超几何函数与三参数 `MeijerG`。正则化函数使用带波浪号的 F，表示相应超几何函数除以下参数的 Gamma 因子；不在渲染时求值该归一化。Meijer G 的 p、q、m、n 及参数顺序由其原始参数列表直接显示，不为报告再次展开函数或启动解析后端。
