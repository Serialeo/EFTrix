# EFTrix — 当前架构、接口与能力边界

本文只描述当前本地仓库工作树中实际存在的实现、接口与能力边界。项目原则以 [AGENTS.md](AGENTS.md) 为唯一入口；仍未完成的实现、物理验收与按需扩展统一见 [PLAN.md](PLAN.md)。文档更新本身不等于重新运行程序或物理检验。

## 1. 定位与术语

EFTrix 面向 EFT 矩阵元计算。当前实现的物理模型只有 SCET-II；通用声明使用 `EFTModel`、`EFTField`、`EFTSourceOperator` 和 `SourceContract`，编译入口 `CompileMatrixElementProblem` 返回 `CompiledMatrixElementProblem`。多模型复用是职责设计方向；当前 compiler 仍限于 T／AntiT 两插入、Leading Power 和明确的 source/cut 语义，部分坐标路径要求 light-cone basis。通用命名不代表已实现其他 EFT 模型、任意 source 结构或任意高圈完整求值。当前目录与接口整理属于待验收候选，真实请求验收见 PLAN。

Power counting 是模型对 EFT 小参数、动量分量、场及物理结构的缩放声明。`EFTPower` 表示这一低能展开的 Power；`LoopOrder` 表示请求的量子修正圈数；`PerturbativeOrder` 是模型定义的内部 coupling 次数。三者不能互相混用。当前 `CalculationRequest` 严格要求 `LoopOrder`、`TargetStage`、`Parameters`、`Regulators`、`Renormalization` 与 `AnalyticTarget` 六类信息；`Regulators` 只声明 bare 问题的 regulator 参数，不携带 limit、limit order 或 series order；EFT 内容仍限定为模型声明的 Leading Power。`TargetStage` 当前支持 `Bare`／`Subtracted`／`Renormalized`；一般参数、regulator 参数和重整化 scale 均由带显式 `Domain`／`Assumptions`／`MassDimension` 的 `IRScalarParameter` 表示。`Regulators` 是一组去重的 `IRScalarParameter` 声明；它们只定义 bare 被积式和解析结果中的 regulator 变量、定义域、假设与质量维数。`Renormalized` 目标必须提供非空 scheme 与质量维数 1 的 scale；其他阶段可显式写 `None`。当前 `AnalyticTarget` 支持 `MatrixElement`，表示空间支持 `MomentumSpace`、`ImpactParameterSpace` 与 `PositionSpace`。`ResolveCalculation` 在读取模型的 perturbative/power-counting 声明前先拒绝缺字段、未知键、冲突参数或非法值；`CompileMatrixElementProblem` 会重新验证 resolved request，并从 Physics binding/prescription 物化实际 regulator kernel，但不会读取或验证任何未来的 regulator limit/order。

[SpecificationResolution.wl](Kernel/Calculation/SpecificationResolution.wl) 根据显式的 `PerturbativeOrderNames` 和 `PerturbativeOrderPerLoop` 派生内部目标。当前 SCET-II 声明 `StrongCoupling` 每 loop 增加 2，因此内部目标为 `2 LoopOrder`；这个关系不是通用层对所有 EFT 的猜测。模型若不能提供有效声明，解析失败，不要求用户补填内部 coupling order。Leading Power 的验证也不等于已经实现从任意作用量推导全部复合算符 scaling。

本文对后续数学阶段使用以下固定术语，避免把不同动作混为一谈：**scalarization** 只表示在有证明的代数关系下把含向量的 denominator 改写为标量 denominator，既不删除 `IRPolePrescription`，也不执行径向积分；**reverse unitarity** 只表示把 cut 的正能量 on-shell 分布及只依赖已声明测量动量组合的测量因子改写为 cut propagator／外动量后交给 IBP 的精确表示变换，不单独执行积分；端点发散不设专门路由，见 §6.20。文中 `Qualified`／validator 成功只证明对应对象满足该入口的当前契约和 proof scope，不表示整个贡献、整个请求或物理量已经闭合。

## 2. 当前源码根与加载入口

EFTrix 在本地运行，当前仓库工作树是唯一权威源码 checkout。版本由 [PacletInfo.wl](PacletInfo.wl) 和 [Kernel/EFTrix.wl](Kernel/EFTrix.wl) 声明为 `0.2.0`。框架 context 是 ``EFTrix` ``，模型 context 是 ``EFTrix`Physics`SCETII` ``。主包不自动选择 SCET-II 模型；模型入口依赖框架入口。

当前源码只保留现行目录所有权：

```text
EFTrix/
├── Examples/{EEC,OPMC}/          # 物理声明与物理检验
├── Kernel/
│   ├── EFTrix.wl                # 公共符号与显式加载表
│   ├── EFTrix/Physics/SCETII.wl  # 可选模型入口
│   ├── IR/                      # 基础对象和终态结构契约
│   ├── Execution/               # 通用队列与外部进程生命周期
│   ├── Calculation/
│   │   ├── SpecificationResolution.wl
│   │   ├── MatrixElementCompilation.wl
│   │   ├── Rules/               # 规则与源算符物化
│   │   ├── Graphs/              # 图和 cut 构造
│   │   ├── Integrands/          # 裸积分组装与相空间约化
│   │   ├── Contributions/       # 结构元数据、Born 分类、区域减除
│   │   └── Bare/                # 完整源构造、求值编排与最终装配
│   ├── Integration/
│   │   ├── Admission.wl         # 按数学表示／结构索引的三态准入协议
│   │   ├── CollectionExecution.wl # 准入、准备与完整组求和的就绪状态
│   │   ├── Tasks/               # 积分任务与变换证据
│   │   ├── Representations/     # 请求级几何上下文（light-cone frame、平方距离）
│   │   ├── Evaluators/          # 各有明确适用范围的数学求值器
│   │   ├── IBP/                 # 族投影、归类、回映射与源结果装配
│   │   └── Pipeline.wl          # 显式带类型的步骤组合
│   ├── Mathematics/
│   │   └── {Algebra,Graphs,Kinematics,Integrals,IBP,Asymptotics}/
│   ├── Backends/
│   │   ├── FORM/                # 配置、准入、协议、解析、代数与 Clifford
│   │   ├── IBP/                 # Blade、Kira、NeatIBP 及其准入
│   │   ├── QGRAF.wl
│   │   └── FeynCalc.wl
│   ├── Physics/{SCETII,Measurements}/
│   ├── Diagnostics/             # 同次计算的逐贡献 ledger
│   └── Presentation/            # 只读表达式视图与格式化
├── Runtime/                     # 当前环境入口，不含科研缓存
├── AGENTS.md
├── ARCHITECTURE.md
├── PLAN.md
├── PacletInfo.wl
└── README.md
```

当前 Runtime 配置候选仅要求 `EFTRIX_SOURCE_ROOT` 与可执行的 `EFTRIX_WOLFRAM_KERNEL`（未显式设置 kernel 时通过 PATH 查找）；可选工具和 package root 只收录明确配置的路径。环境入口不从 `Toolchain`、软件根或具体版本目录猜测安装位置，不自动加载可选 Wolfram 包，也不合成全局 native library 路径；已有显式路径和 loader 设置保留。所选 backend 在自己的构造／编译边界检查实际依赖与版本要求；原生依赖接续验收见 PLAN。

SCET-II 模型入口只加载模型规则、rapidity binding/application 与区域定义；不提供积分端点的专门处理。

实现由 `Kernel/EFTrix.wl` 和模型入口的显式加载表接入，不靠目录扫描。核对当前源码时从新的 Wolfram kernel 显式加载：

```wl
projectRoot = (* 本地仓库根目录 *);
Get[FileNameJoin[{projectRoot, "Kernel", "EFTrix.wl"}]];
Get[FileNameJoin[{projectRoot, "Kernel", "EFTrix", "Physics", "SCETII.wl"}]];
```

主包中仍有部分名称只是惰性结构符号，例如 `IRPlusDistribution` 以及后端映射用的结构 head。**符号已声明不等于对应积分、分布或后端算法已实现。** 当前没有把任意请求自动闭合到最终物理结果的通用求值模块。EFTrix↔FeynCalc 的数学表达式互操作层已经作为独立表示/一致性能力实现，职责与验收边界见 §6.23；它不是积分或展开后端。已经接入的其他特定后端接口及其适用边界以 §6 为准。

## 3. 模块职责与计算数据流

| 层 | 当前职责 | 不应解释成 |
| --- | --- | --- |
| `Physics/SCETII/` | 场、表示、模型规则、规范与共轭、cut、power counting、overlap 和 rapidity 处方的显式定义。 | 案例答案、一般 EFT 默认物理或所有 SCET-II 过程的完备证明。 |
| `Physics/Measurements/` | 可复用 geometry、单粒子 light-ray 与有序二粒子 current-pair detector 定义。 | 替用户选择模型、源或归一化。 |
| `IR/` | 惰性数学对象、图结构和当前裸积分契约。 | 文件缓存格式、不可伪造的合法性证书。 |
| `Mathematics/` | 已支持 IR 上的代数、共轭、图组合、动量路由、量纲、状态和、相空间约束与齐次展开，以及本文明确限定的 Euler、齐次缩放等解析数学变换。 | 任意数学结构都可求解，或可按过程名称返回答案。 |
| `Calculation/` | 物理请求到图、源、integrand、相空间及区域贡献；`Bare/` 负责完整源集合的编排、覆盖与最终装配。 | 把具体积分方法当作完整框架，或按物理标签选答案。 |
| `Integration/` | 积分任务、参数化表示、具体 evaluator、IBP 族处理，以及显式步骤组合。变换对象的算法条件由其所属模块负责。 | 完整物理请求编排、按图号分派答案或失败后擅自换路线。 |
| `Execution/` | 有界任务队列、串并行执行边界，以及调用所拥有的外部进程与通信目录生命周期。 | 识别 Euler、Laplace、物理通道或决定积分数学。 |
| `Diagnostics/` | 消费同次输入和已得到的结果，构造逐贡献诊断。 | 重新积分、选择积分分组或产生独立科研结果。 |
| `Backends/QGRAF.wl` | QGRAF 4 协议渲染、执行、结构解析和通信资源处理。 | 模型选择、贡献物理完备性或最终计算成功判定。 |
| `Presentation/` | 已物化数学表达式的只读视图和公开对象摘要显示。 | 校验整棵来源树、求值或保存另一套结果。 |
| `Examples/OPMC/` | current-soft 物理问题及 detector 参数声明。 | 通用算法实现、永久程序测试或运行结果存档。 |

命名按输出对象和实际动作对齐：`Compile*` 物化声明，`Build*` 构造表示，`Reduce*` 执行明确变换，`Evaluate*`／`Integrate*` 执行其名称限定的数学求值，`Assemble*` 组合当前已有对象，`RunIntegralPipeline` 只执行调用者显式声明的步骤。普通读取与报表不使用求值动词。Euler、Laplace、Fourier、IBP 等名称留在对应算法、族处理及后端中，完整 Bare 编排以目标命名。

`IR/BareIntegralEvaluations.wl`、`IR/BareMatrixElements.wl` 与 `IR/IBPSourceEvaluations.wl` 拥有紧凑终态的结构验证；装配器分别位于 `Calculation/Bare/Assembly.wl` 与 `Integration/IBP/SourceEvaluation.wl`。参数化及变换对象的数学 validator 与构造算法同属对应 Integration 模块；这些 validator 不因搬入目录就变成只读结构检查。FORM 的通用配置、过程协议、增量算术解析和两个数学适配入口分文件管理，FORM 准入规则不再置于通用系数域模块中。

### 3.1 代数约简的因子化与选择性分配

[Expressions.wl](Kernel/Mathematics/Algebra/Expressions.wl) 的普通乘法规范化保持 scalar coefficient 的乘法因子化；不会仅为了得到统一树形就对 `IRScalar` 乘积无条件执行 distributive `Expand`。真正把同一 tensor／IR body 的多个加法项收集为一个 coefficient 时，`canonicalizeIRSum` 仍对该有限 coefficient sum 做 exact expansion，因此诸如 `x (a+b)-xa-xb` 的消项仍可在加法边界精确识别；只有一个成员的收集组不是加法操作，其 coefficient 保持因子化，不能在此重新引入已避免的全展开。需要对 `IRSum`／`IRProduct` 显式分配的数学算法仍可调用 `algebraExpandProducts`；合并进入 `IRScalar` 的普通系数仍可保持因子化，若下游需要普通多项式展开须在其明确系数域内另行执行。该结构分配函数不再是 Color／Dirac／Lorentz reducer 的默认前置步骤。

三个代数子系统使用同一个 `algebraProductTermsSelective` 机制，只对可能参与当前收缩的 `IRSum` 做 distributive expansion：Color 根据 Lie-color wire／声明的 color tensor role，Lorentz 根据 bilinear wire／metric/vector role，Dirac 根据 Clifford 对象及可与 gamma 收缩的 vector component 判断。这个依赖判断只读取显式代数空间、role 和 index 结构，不读取 EFT 名、场名、图号或圈数。与当前子系统无关的加法因子原样保留，直到真正需要它的后续数学步骤，从而避免多个独立和式提前形成 Cartesian product；一旦一个和式包含当前代数结构，仍完整枚举其数学项，不以性能为由删项。

Lorentz 的 monomial 入口在每次 wire 检查前重新消解尚存的相关 indexed sum，并在收缩后展开新暴露的乘积层；不能假设一次外层分配已经产生真正 monomial。`v_mu (a (p_mu+q_mu)+b r_mu)` 中不同加数的 `mu` 是备选 occurrence，不是三重或四重同时收缩。相关和式递归分配后，各个 monomial 仍接受原有多重性／方差校验；真实三重 wire 仍失败，scalar spectator 的独立和式不因此被全展开。此修正不改变最终固定点迭代、物理处方或任何贡献权重。

`Color.wl` 对两个 totally antisymmetric `StructureConstant` 若且仅若共享恰好两个无歧义 adjoint wires，按共享指标的实际排列符号使用 `f^{abc} f^{abd}=C_A delta^{cd}` 做精确收缩；`C_A` 来自声明的 Lie-color algebra space `QuadraticCasimir`，不从 `SU(N)` 名称、场名或图身份猜测。variance 约定必须满足当前 `algebraIndexPairQ`，共享 wire 在整个 monomial 中必须各恰好出现两次；多重使用、variance 不匹配或其他未证明张量网络不会被这个规则强行标量化。产生的 identity tensor 继续进入现有 wire contraction，因此颜色闭合与后续 loop/scalar factorization 使用同一显式指标语义。

颜色内核还按真实矩阵端点处理 `f T T`、有序 `T^a T^b T^a` 与闭合双 generator trace。令表示显式声明 `[T^a,T^b]=kappa f^{abc}T^c`，公式分别为 `kappa C_A T^c/2`、`(C_R+kappa^2 C_A/2)T^b` 和 `T_R delta^{ab}`；`GeneratorCommutatorCoefficient`、`QuadraticCasimir`、`GeneratorTraceNormalization` 均从声明读取。SCET-II 的 fundamental/adjoint 表示明确给出 `kappa=I` 及相应 trace normalization；通用层不按表示名称猜值。共享 wire 的方差与出现次数、相邻矩阵端点和闭链条件必须通过，不能把开放链当作迹或任意交换矩阵顺序。缺少必要声明直接失败。

[Equivalence.wl](Kernel/Mathematics/Algebra/Equivalence.wl) 的 `AlgebraEquivalentQ` 先分别检查输入中的失败、解开合法 binding、完成代数固定点约简和整作用域 canonicalization，保留乘法因子化并核对 free-index signature；只有经过这些检查的相同规范形才直接构成相等证明。若不相同，先规范化完整差式并消去相同项，仅在残差仍未证明为零时调用 `algebraExpandProducts`，再约简证明该残差为零。因此恒等因子化输入不再先展开左右两式，但需要分配律的证明路径仍完整保留。该流程不除去分布或条件因子、不使用数值抽样，也不因原始输入 `SameQ` 而跳过 binding／指标错误；`IRTheta` 只在声明假设证明严格正或严格负时消去，零点保持显式。一般未决残差仍可能需要大规模展开，不能据结构快路径宣称一般多项式复杂度。

### 3.2 收缩优先的 Clifford 迹与指标连通分块

`algebraProductIndexComponents` 根据实际出现的 `(index label, algebra space, owner)` 建立普通 `IRProduct` 的因子—指标关联图。共享指标的因子必须留在同一连通块；不共享收缩指标的块分开处理。`Dirac.wl` 的 `diracReduceProductComponents` 只在活动块内做分配、矩阵链求迹和新生成的 Lorentz 收缩，完成后才重新乘回分母、测度和其他独立因子，避免这些大对象在每个迹配对项中重复复制。此分块不重排 `IRNCProduct` 内的非交换顺序，也不合并不同 realization 的身份或权重。

求迹先做无歧义的 metric／vector—gamma 收缩，再连接矩阵端点。`cliffordTraceEvaluateWord` 在一般配对递推之前消去重复 slash 和恰好出现两次、且不与外部系数／旁观因子共享的 dummy 指标。该步来自一般维数的反对易关系：

```text
gamma_mu A1 ... Ak gamma^mu
  = (-1)^k D A1 ... Ak
    + 2 Sum_j (-1)^(j-1) A1 ... omit(Aj) ... Ak Aj.
```

`D` 从声明的 vector space 取得，不固定为四维。只有闭合迹可以循环旋转，算法用重复位置之间较短的一段减少递推分支；开放链仍走声明的矩阵端点和 PBW 规则。trace 内的线性向量和保持为 slash 参数，到 scalar product 边界才使用双线性，而不是提前枚举所有向量和组合。每条递推边降低 word 长度；相同子问题仅在本次 reducer 调用的缓存内共享，缓存键含完整代数空间、word 和外部指标约束，不跨运行保存。

指标的方差检查仍保留。metric／identity 收缩使剩余指标继承另一条 tensor leg 的方差；这与只识别 wire、保持原 occurrence 方差的 binding alias 不同。`ReduceAlgebraIR` 仍迭代到固定点，不能用未经证明的固定单遍 DAG 假设代替跨子系统的收敛检查。

上述原生方法减少可消去的配对与旁观因子复制，不保证任意开放链、任意不可约迹、多个耦合迹或一般张量网络都是多项式时间。`"CliffordBackend" -> None` 保留原生精确路径；外部路径须由调用者显式选择，不能因原生慢或失败而静默切换后端。完整请求范围与独立物理验收以 PLAN 为准。

#### 3.2a 显式 FORM 闭合 Clifford 网络

[Backends/FORM/Clifford.wl](Kernel/Backends/FORM/Clifford.wl) 接收 `"CliffordBackend" -> FORMBackend[...]` 所选的闭合 Clifford／对称 bilinear 连通网络。该选项经 `PrepareBareIntegrandAssembly`、裸积分组装和 `ReduceAlgebraIR` 传到 `ReduceDiracAlgebraIR`；未显式选择时不启动 FORM。先按实际矩阵端点连接闭链，保留 `IRNCProduct` 顺序及有理系数的因子化，不在 Wolfram 中先形成长 word 的 PBW／迹配对项集合；闭合 word 的展开、一般维数迹、张量收缩和多项式有理系数收集交给 FORM。`PolyRatFun` 在 Clifford／Lorentz 收缩完成后才启用，不把有理函数 GCD 工作放进迹展开的每个中间项。无关分母、测度和独立指标块不随迹配对项复制。

准入要求各迹使用显式声明的 Clifford space，且共享同一个已声明对称性和维数的 bilinear vector space；trace normalization 来自各空间的 `TraceIdentity`。适配器使用 `tracen` 与声明的 `Dimension`，不固定四维，不对开放矩阵链使用迹循环性质。显式 `IRMatrixElement` 与由 tensor 编译出的矩阵元素遵守同一双端点／同空间契约，在访问端点槽位前即检查；整个因子化表达式的指标类型在分块前检查，不能用各个 trace 分别合法掩盖和式的自由指标类型不一致。未闭合矩阵网络、非交换顺序不明、索引多重性／方差错误、不同向量空间及未支持 tensor role 均明确失败，不回退到另一条路线或返回零。

当前预迹约简只对源 bilinear 规则精确给出 `v.v = 0` 的向量，使用有序 Clifford 恒等式 `vv = 0`、`vwv = 2(v.w)v`，包括中间单个带指标 gamma。FORM 内建 gamma 子串匹配保留前后字序；每次非零改写缩短两项，迭代到收敛，不使用迹循环或固定次数。标量积映射在同一模块内消去已知零系数，迹后的精确 Gram／自由张量映射也先于排序。有限独立迹公式与实际生产入口已核验一般维数、不同迹归一化、双迹、自由及收缩指标、projector、非零及未知范数、处方与极点保留。短子串之外仍由一般维数 `tracen` 处理，不保证长网络的多项式复杂度；当前物理请求的全部符号收缩、积分结果及资源边界以 [PLAN.md](PLAN.md) 为准，不从其他源定义或旧运行推定已验收。

当前分段渲染按源 `IRNCProduct` 的子节点到父节点顺序生成 FORM `Local`，局部展开并执行上述零范数规则后 `Hide`，供父节点以原非交换顺序重新引用。每个 occurrence 独立实例化，保留其 trace line 与指标名称；不跨 trace 共享、不提前求迹，也不使用循环重排。完整源的指标作用域检查先于分段执行，拒绝乘积子域间的 bound-bound／bound-free 冲突；合法的共享 free 指标留到父节点收缩，和式备选项内合法的 dummy 复用不改名。`PolyRatFun` 仍只在完整网络收缩后启用。有限独立公式核验覆盖非交换次序、跨节点收缩、合法／非法作用域、一般维数与迹归一化、projector 和处方保留；真实源与请求级资源范围以 [PLAN.md](PLAN.md) 的当前任务为准。这减少嵌套和式从根节点反复展开的成本，不保证任意网络的中间项数有多项式上界。

向量线性展开和 scalar products 只使用当前空间声明，别名绑定完整 IR 对象而非名称。输出仅接受受限的精确算术语法和本次已声明别名，不执行 FORM 输出中的 Wolfram 代码；未知符号、非精确数、非法分母及尾随文本会失败。只按这些精确算术结构和完整别名映射回装，并重新核对自由指标类型。`FORMBackend` 的当前 schema 由 `Flavor` 决定：`"FORM"` 只包含共同字段和可选资源字段，不定义 `Workers`；`"TFORM"` 的 schema 额外要求正整数 `Workers`。后续执行参数、结果 provenance 与 assembly provenance 只读取当前 flavor schema 实际存在的字段。两个 FORM 入口共同执行可选 `TimeConstraint`，不设置数学输出字节上限。`Execution/ExternalProcesses.wl` 从首次创建资源起统一管理本次唯一通信子目录、流和子进程，成功、失败与中止均清理本次资源；清理失败与原始失败一起返回。当前共享执行与解析实现为待验收候选，真实后端验收见 [PLAN.md](PLAN.md)。

当前解析器在每层算术语法完整读入后批量构造交换的加法／乘法，避免反复规范化不断增长的前缀；括号与有理系数使用独立收集作用域。每个操作数仍被解析，每个除数仍检查，即使前面出现零也不跳过后续非法输入。有理系数的多项式资格只检查分子和分母实际出现的别名，并要求它们全部属于本次声明的标量集合；闭合语法不引入其他符号，因此缺席变量不影响该判定。张量别名、零分母和非法幂仍拒绝。`Factor` 作为该精确形式有理函数域的受信算术原语保留紧凑因子，供下游因子分离使用；不再用 `Together[value-Factor[value]]` 重复同域算术。该差式既不读取原始源 IR，也不验证回装或原分母定义域，不能当作这些独立证据。回装的结构白名单与完整指标检查保持；一般精确因式分解仍可能主导耗时。

当前实现支持显式 `PolarizationProjector` role：复用公共 projector data／terms 的完整定义与奇异参考检查，直接将 metric／outer-product 分解渲染给 FORM，不先在 Wolfram 中展开张量网络。它保留一般参考向量、符号维数、迹归一化和原始处方，不假设动量已在壳上。有限独立公式核验覆盖两／四 gamma 迹、复合参考、同／不同参考的双 projector、自由指标与方差、off-shell 项以及非法输入。共享 Wick、AntiT 和 source-path 定义变更后，旧 OPMC 组装运行不是当前源的验收依据。当前精确点的完整实发射密度检查在张量收缩前声明合法 Gram 数据，并对相同粒子的图规范动量标签作等权置换；这与任意运动学下的全符号收缩、积分及请求级资源验收明确区分，后者的未完成范围见 PLAN。

FORM 执行器通过 live reader 向现有非执行式算术解析器交付 stdout；分帧层只保留可能跨块的 marker 后缀，已消费数学文本及时释放，不先积累完整 payload。解析失败后仍完成分帧和 stdout／stderr 排空，结果须经过真实退出码、完整且唯一的帧检查。长十进制整数只在合法的反斜杠换行及缩进位置续接；别名续行和其他反斜杠仍拒绝。解析树与最终数学表达式仍占用内存，不设置输出字节配额；有限输入验收不证明任意大结果的峰值受控。诊断仅留在当前调用内存。

`FORMBackend` 的资源配置允许调用者显式给出整数 `MaxTermSize >= 200`，单位为 FORM native words；两个执行入口均在独占作业输入首部写入同一配置，不修改全局 `form.set`，也不根据图号或失败自动调整。省略时使用 FORM 原生配置。提高该值可能连带扩大排序缓冲，不能把单项容量视为整个进程的内存上限。两个入口复用同一个增量精确算术解析器；当前共享执行路径的真实后端核验仍见 PLAN。

### 3.3 紧凑 physical-polarization 收缩与单次调用内复用

SCET-II 的 massless physical-gluon completeness 物理定义仍是

```text
P^{mu nu}(k,r) = -g^{mu nu}
  + (k^mu r^nu + r^mu k^nu)/(k.r)
  - r^2 k^mu k^nu/(k.r)^2,
```

其中 reference vector 由模型显式声明，定义域要求 `k.r != 0`；通用代数层不得根据场名、图号或 sector 猜测该 projector。若在 cut kernel 构造时立即把每个 projector 展成 metric 与 rank-one 外积项，独立 cut-gluon projector 会在后续 Dirac/Lorentz selective distribution 中过早形成有限和式的 Cartesian product。应先按真实 Lorentz wires 完成收缩，再形成必要的标量和式，不能通过删项、改变 gauge 或把另一条 cut 当 spectator 来优化。

**本实现已进入当前提交基线，并通过下述有限范围验收；不代表完整请求或任意张量网络验收。** [Physics/SCETII/Cuts.wl](Kernel/Physics/SCETII/Cuts.wl) 将 completeness 保存成 `AlgebraRole -> "PolarizationProjector"`、`ProjectorKind -> "MasslessPhysical"` 的 rank-two `IRTensor`，显式携带 momentum、reference 和两条 Lorentz wires；[Lorentz.wl](Kernel/Mathematics/Algebra/Lorentz.wl) 提供两个 vector components 的 sandwich、两个 projector 的完全收缩、外接向量的双 projector chain、自身 trace，以及先经 metric rewiring 后的精确收缩。pair／chain 使用有限 scalar rank-one decomposition，不先生成带指标的张量和式。实现按 tensor metadata 与显式声明的 symmetric bilinear space 工作，不读取 SCET-II 名称来选公式；复合 reference 通过逐项 vector-space 检查，未覆盖的开放网络不会被这些规则强行消费。

projector 入口拒绝未声明对称性的空间，并在 projector 的 trace／向量收缩公式化简之前检查已知的 `k.r = 0`，以 `SingularPolarizationReference` 失败；否则无定义的有理 tensor 可能被错误化成有限 trace。未知的标量积仍保持符号依赖，该检查不是任意运动学下 `k.r != 0` 的证明；调用者仍须保留相应定义域。variance、wire identity 和多重性沿用公共 Lorentz 校验，不用公式化简绕过索引约束。

`lorentzScalarProductValue` 是显式输入的纯双线性求值；`ReduceLorentzAlgebraIR` 在单次调用的 `Block` 内按完整 `(space, left, right)` 精确复用结果。键包含完整空间声明，而不只是空间名称；不同 basis products 不得共享值。调用在正常返回、`Failure` 或 abort 后恢复未缓存定义，不留下跨调用 memo table，也不持久化科学对象。该优化减少重复双线性计算，不改变约简结果、realization 身份、权重或迭代到固定点的语义，也不保证减小最终表达式或一般请求的峰值内存。

当前局部数学验收涵盖 vector sandwich、pair、trace、metric-rewire、chain 与复合 reference：先完整分配独立显式 completeness 对照，再将剩余 `IRScalarProduct` 作为共享的独立代数生成元，递归转换到 ordinary-scalar 环后核对精确差为零。`AlgebraEquivalentQ` 对不同有理因子化形式仍可能未能证明相等，其 Bool 不能替代有明确分母定义域的独立恒等式检查。单次复用还核对了不同空间声明的隔离以及成功／Failure／主动中止后的状态恢复，不将此结论外推为外部 worker 或进程故障验收。

本节 compact projector 的真实输入范围包含三粒子 cut、同一分支的两条嵌套普通传播子及对侧源双 gluon 发射。当前源码从原始 request／QGRAF 重建该 cut 的全部 indexed realizations，完成 Bare、rapidity、on-shell constraint reduction 和 `IntegralTaskIR` 构造；Bare 表达式中没有残留 compact projector。同一冻结请求其余 RV／RR 的完整组装来源覆盖见 §3.2a。on-shell 后仍有两个独立 Full transverse vectors，尚未实现它们的耦合解析积分；一般 projector 网络、新输入资源规模与完整物理闭合仍以 PLAN 为准。

已实现的典型调用关系如下；每条箭头均要求上一阶段成功，不能过滤失败后继续宣称贡献完整。

```text
model + source contract + CalculationRequest
    → CompileMatrixElementProblem（内部单次解析）→ CompiledMatrixElementProblem
    → CompileQGRAF4Job → RunQGRAF4 → ParseQGRAF4Output
    → BuildForwardGraphIRFromQGRAF
    → BuildCutGraphRecords
    → RouteCutGraphMomenta
    → CompileMeasurement + CompileCutStateKinematics
    → AssembleBareIntegrand → {BareIntegrandIR, ...}
对每个对象：
    → ApplyCutPhaseSpaceRegulator → CutPhaseSpaceIntegrandIR
    → ReduceCutPhaseSpace → OnShellPhaseSpaceIR
    → AssembleRegionSubtractions（有明确区域声明且算法适用时）
    → {原贡献, 带系数的 overlap/zero-bin 贡献, ...}
对每个待积分的 OnShell 贡献：
    → BuildIntegralTaskIR[contribution, compiledProblem] → IntegralTaskIR
任务比较／复用时：
    → CompareIntegralTasks[leftTask, rightTask] → IntegralEquivalenceResult
后续数学变换／后端准入前：
    → BuildIntegralTaskTransformEvidence[task] → {TransformEvidenceIR, ...}
    → ClassifyIntegralTaskCoefficientDomain[task] → CoefficientDomainIR
    → QualifyFiniteFieldInput[coefficient, requirements] → BackendInputQualificationIR
对满足当前 full-virtual 多圈多项式条件的任务：
    → BuildIBPFamilyProjection[task] → IBPFamilyProjectionIR
    → IBPFamilyProjectionProblems[projection] → {IBPReductionProblemIR, ...}
    → 对每个 problem 分别 QualifyNeatIBPIBPInput[problem, requirements]
    → 分别 CompileNeatIBPReductionJob → RunNeatIBPReduction → IBPReductionResultIR
含 cut 粒子的任务当前没有积分路径；逐源相空间积分链已删除，reverse unitarity＋IBP 的替代实现见 §6.20 与 PLAN。
对满足 Euler 参数多项式条件的明确 family integral：
    → EvaluateOneLoopEulerIntegral[problem, integral, requirements]
    → FamilyIntegralEvaluationIR
对 projection 的全部 subfamily problems 已分别完成 exact reduction，且所有实际 masters 都有精确解析对象，或各 reduction 本身 master-free：
    → AssembleIBPSourceEvaluation[projection, reductionResults, evaluations]
    → IBPSourceEvaluationIR
```

这里没有表示整个物理请求已经解析闭合的箭头。通用 `ExpandRegion[expression, region]` 与对整个相空间对象的 `ExpandPhaseSpaceRegion[source, region]` 也不是同一个入口：前者操作显式数学表达式，后者同步相空间相关字段。 系数规范化产生消息或失败时，`ExpandRegion` 在本次调用边界返回带原因的 `Rejected`，不退回原式继续判零或选择 leading power；精确有理 valuation 的适用条件与固定点保留。

## 4. Resolve、Compile 与规则数据所有权

### 4.1 当前请求的解析边界

`CompileMatrixElementProblem[model, sourceContract, request]` 与 `CompileRuleDatabase[model, request]` 直接接收当前 `CalculationRequest`，经同一私有 `resolveCalculationContext` 解析，在本次调用内共享请求契约、power counting、coupling bookkeeping 与派生 specification。编译器不接受另一份独立 specification 作为并行输入。

`ResolveCalculation[model, request]` 是显式检查入口，返回 `ResolvedCalculationSpecification` 视图。编译结果中的 `CalculationSpecification` 也是视图，不是编译器接受的第二份输入。改变 model、source 或 request 后重新编译；源码改变后必须从新的 Wolfram kernel 加载当前工作树，不能沿用先前内核中的定义。

`BuildIntegralTaskIR` 是另一公开 IR 边界：它从传入的 compiled problem 重建请求，并用同一个 resolver 核对其 specification 视图。这项保护保留，不能只因对象具有 compiled head 就信任手工改写的派生字段。

`CalculationParameter[request, id]` 验证参数列表并返回唯一参数声明；缺失参数、重复 ID 和非法声明返回 Failure。Example 不再自写参数查询与重复项检查。

### 4.2 声明与有限实例分开

[BulkRules.wl](Kernel/Calculation/Rules/BulkRules.wl) 根据已声明的 `BulkVertexFamily` 和当前 coupling budget 生成有限重数的规则；`SourceOperators.wl` 与 `WilsonLines.wl` 从源/发射声明生成 source kernel terms 和 `SourceVertexCatalog`。这里的 catalog 是当前调用中的内存对象，不是磁盘 catalog，也不作为下次运行的参考答案。

`RuleDatabase` 中三类编译数据以索引保存：

| 索引 | 内容 |
| --- | --- |
| `BulkRuleIndex` | 当前编译的 bulk propagator/vertex 实例，包括有限 family 实例。 |
| `BulkBranchOverrideIndex` | 具体 rule/AntiT branch 的显式 override kernel。 |
| `RapidityPrescriptionIndex` | 唯一 ID 对应的完整 rapidity prescription 声明。 |

编译先检查重复 ID、source rule 冲突、override 的唯一性及引用，再建 Association，避免键覆盖掩盖冲突。需要 bulk 列表视图时从索引投影，不在数据库中独立维护另一份实例列表。公开查询包括 `BulkKernelForBranch[database, ruleID, branch]`、`RapidityPrescriptionIDs[database]` 和 `RapidityPrescriptionFor[database, id]`；内部列表 getter 不作为额外公共 API。

`CompiledMatrixElementProblem` 当前仍携带 `Model`、`RuleDatabase`、`CalculationSpecification`、`SourceContract`、`SourceVertexCatalog`、`RapidityRegulatorContext` 及区域元数据。模型保留物理声明，数据库保存编译实例；不能将 finite family 实例再当作 family 声明编译。区域元数据也在 compiled problem 中供当前消费者读取，因此不能笼统宣称“整个 problem 已无任何重复元数据”或“Model 已从对象删除”。这些关联结构由编译器一并构造，不支持调用者独立改写副本后仍将它们视为一致。

### 4.3 Scalar/vector 与 detector 量纲

[IR/ExternalData.wl](Kernel/IR/ExternalData.wl) 的 `IRScalarParameter`、`IRExternalVector` 保持惰性。公开 validator 与 `IRScalarParameterExpression` 处理声明结构；读取表达式不代表完成了任意定义域、假设或物理一致性的证明。

[Dimensions.wl](Kernel/Mathematics/Algebra/Dimensions.wl) 通过私有的局部环境收集当前 scalar/vector 声明，包括根节点声明，再遍历支持的数学结构。完整 detector 构造中 geometry 与 light-ray 权重共享环境；重新进入公开构造器会重新处理输入。合法 numeric scalar 无额外单位，零具有多态量纲；未知符号或结构不会默认为无量纲。

Geometry 的 LorentzSpin 接收完整 `IRScalarParameter`，由通用 geometry 解析统一验证，Domain／Assumptions 不在 Example 中丢弃。权重计算内部读取其表达式。HardScale 质量维数为 1、Position 为 -1，Dimension、LorentzSpin 和 light-cone direction 为 0。当前量纲检查器是内部实现，尚无面向任意 Bare 子对象的统一总维数证明 API，也不能把仅有结构 head 当成空间或数学域的完整合法性保证。

### 4.4 结构计数与整图 Born 相对 R/V 分类

[Calculation/Contributions/Metadata.wl](Kernel/Calculation/Contributions/Metadata.wl) 的 `ContributionMetadata` 明确为 `MetadataScope -> "CutGraphStructure"`，记录整张 cut 图的结构，**不自动给出物理 R/V 类别**。`CutParticleMultiplicity` 是所有 cut 粒子的总数；`BranchLoopOrders -> <|"T" -> ..., "AntiT" -> ...|>` 是两个完整分支的圈数；`TotalBranchLoopOrder` 是它们的和，不是虚传播子条数。`ForwardGraphLoopOrder` 与 `PerturbativeOrder` 各保留其原有含义，不能混成 EFT power counting。

`StructureTag` 的格式明确为 `CutParticles=...;BranchLoops(T=...,AntiT=...)`；`Tags` 只含该结构标签、`HasCutParticles`／`HasBranchLoops` 和 region 标签。`SelectContributions` 仍支持结构 association 查询或上述标签；把 `Born`／R/V 字符串或 `WholeContributionClass` 查询误交给它会返回明确失败，不会返回一个看似合法的空列表。Bare 与 IntegralTask validator 按当前元数据构造器重建检查字段、总数和标签的一致性，而不只检查它是不是 Association。

[Calculation/Contributions/BornClassification.wl](Kernel/Calculation/Contributions/BornClassification.wl) 提供 `ClassifyCutContributions[cuts, bornCuts]`，返回与输入逐一对应的分类记录，**不修改 cut 图，也不写入积分路由**。两个参数都必须是完整 `CutGraphIR` 列表；调用方从当前同一物理通道完整生成 Born 列表，函数不代替 Born 生成、物理通道匹配或全集完备性证明。当前适用范围是两侧连通、Born 两侧均为树图、Born 参照具有一致 multiplicity／forward loop order／coupling bookkeeping 的原始贡献。函数从 retained forward graph 和原始 cut partition 重建 canonical marking，核对全部顶点、cross edges、cut particles、分支圈数及元数据，并检查目标与 Born 的 problem／cut scheme／momentum-space context 一致。空 Born、混合不相容参照、loop-induced Born、重复身份、分区或计数篡改、非原始 region contribution 均明确失败；这些情况不能靠标签猜测处理。

令 `m` 为完整 cut 粒子数，`mBorn` 为显式 Born 参照的 cut 粒子数，则本范围中 `r = m - mBorn`、`v = L_T + L_AntiT`；还必须满足 `L_forward - L_Born - C_forward + C_Born = r + v`，其中 `C` 是物理 forward graph 的连通分量数，`L=E-V+C`。这允许零粒子、两个孤立源的 vacuum Born，但不允许缺少 Born 参照。`CorrectionOrder` 记录的正是这个相对拓扑圈阶差，不重新定义耦合微扰阶数。输出 `ClassificationScope -> "WholeCutContributionRelativeToBorn"`、`WholeContributionClass`、`AdditionalFinalStateMultiplicity`、`VirtualCorrectionLoopOrder`、`BranchLoopOrders` 与 `BornReference`；标签用 r 个 R 和 v 个 V 构造，零阶为 Born，不用圈数或案例名称硬编码一张类别表。结构元数据和分类记录是两个层次。

在当前单 quark Born 的 OPMC 通道，整图 VV 包括分支圈数 `(2,0)`、`(1,1)`、`(0,2)`；RV 包括 `(1,0)`、`(0,1)` 且比 Born 多一个末态粒子；RR 的两个分支均为树图且比 Born 多两个末态粒子。因此该通道的三粒子 cut 属于整图 RR，不称作三次真实发射。不同 Born multiplicity 不能套用这个具体对应关系。

当前工作树对 vacuum Born、断开的物理 forward graph 与实际连通分量数作显式处理。分类与独立图关联矩阵秩检查、结构选择、非法输入拒绝及 Bare → OnShell → IntegralTask 元数据传播属于程序性验证，不是积分求值。分类覆盖、realization 数量统计、少量 realization 的组装与完整请求解析求值是不同验收范围，不能互相替代。分类记录仅组织验收报告；后端仍只依据完整积分对象、积分域、处方、系数域和受检映射决定准入。

## 5. BareIntegrandIR：逐 realization 的裸动量积分

组装的当前工作单元先显式准备 cut 级公共上下文：

```wl
context = PrepareBareIntegrandAssembly[
  compiledProblem, cutGraph, routing,
  compiledMeasurement, compiledKinematics
];
count = BareIntegrandRealizationCount[context];
one = AssembleBareIntegrandRealization[baseIntegrandID, context, realizationIndex];
```

`PrepareBareIntegrandAssembly` 只构造并校验 source／bulk／virtual 的局部 choice groups、cut measure、测量、运动学和其他共享数据，不物化 choice groups 的 Cartesian product；上下文只在本次内存计算中使用，不是磁盘 cache 或可复用科研中间结果。mixed-radix 空间大小在 context 构造时由各 choice group 基数算出；`BareIntegrandRealizationCount` 只校验并读取该 count，不重验整个 context；`AssembleBareIntegrandRealization` 由索引直接解码一个组合，再走唯一的 realization 组装实现。这个计数只陈述有限选择空间的基数；某个具体 realization 后续若违反 attachment、代数或 IR 一致性，仍必须以 `Failure` 失败，不能由计数推定成功。

需要一次得到完整列表时，公开便利入口仍是：

```wl
AssembleBareIntegrand[
  baseIntegrandID, compiledProblem, cutGraph, routing,
  compiledMeasurement, compiledKinematics
]
```

它内部使用上述同一个 prepared context 和 indexed implementation，公共准备只做一次，成功结果始终是 `BareIntegrandIR` 列表。每个 realization 固定 source term、ray/attachment、bulk rule/slot 与 virtual propagator/slot 的选择。内在的模型 Bose sum 或代数加法不等于不同 realization 可以合并。即使两个结果表达式相同或都为零，仍保留其身份、来源和权重。

[BareAssembly.wl](Kernel/Calculation/Integrands/BareAssembly.wl) 在 choice-group 构造处检查组件身份和 choice key 唯一性，在每个 Bare 对象构造处执行完整 IR validator。批量入口对已准备上下文使用同一个内部 indexed 实现，不逐项重新扫描全部 choice groups；`"ParallelWorkers"` 是独立 realization 的显式最大 in-flight 数，默认 1。控制 kernel 上 workers>1 时按 mixed-radix index 提交 realization，一个完成就立即续派下一个，并按原 index 恢复结果顺序；若该入口本身运行在 parallel subkernel 中则顺序执行，避免 cut-level 与 realization-level 嵌套过度并发。任何 realization 的 `Failure` 都使本次组装失败；发现失败后停止提交，并由共享 scheduler 取消本次在途工作、限时收集清理回包；失败、未确认范围和清理问题一起返回。集合形成处按 mixed-radix 索引逐项重建轻量 expected key，与输出的 realization key 精确对应，并检查对象 ID 和 key 的数量及唯一性；不为 coverage 再保存完整 expected-realization records。FORM Clifford 的每次调用在声明的 `JobDirectory` 下创建唯一子目录并拥有自己的进程，允许多个 realization 使用同一个 backend 声明；`ParallelWorkers` 限制外层在途工作，TFORM 的 `Workers` 仍是每个进程的线程声明，二者预算须共同考虑。高负载下的工作集缩减与线程组合验收仍见 PLAN。source-ray 枚举在生成时满足字段约束，字段多重集合的比较不依赖首次出现顺序；cut 分支枚举先传播同色连通分量的 anchors，只枚举未确定分量，保留连通性检查、冲突约束及失败传播。

公共 matrix element 的复用只在展开后的测量及外部测度／运动学因子为无指标的中心标量时成立；仅仅不含 `IRCutStateOperator` 不足以作此判断。`MatrixElementReusableQ` 在准备阶段从实际结构计算，`ReductionProvenance.MatrixElementReuse` 记录所用数学分解。带状态算符、指标或非交换结构的输入仍独立约简完整测量表达式。测量是否应用状态算符的构造和 validator 都检查展开后的测量定义，避免隐藏在定义中的状态算符漏检。

### 5.0 显式 Wick 配对、伴随及 Wilson 路径

`Mathematics/Graphs/Statistics.wl` 从已经排序的 Grassmann occurrences 计算所有 Wick 配对的交叉奇偶性，并加上相对于每条二点核声明次序的反转次数。虚传播子用 `WickContractionOrder` 指定 slot 次序；正能量 Wightman cut 用该字段指定分支次序。模型提供核的定义次序，Calculation 将选定 slot/ray 映射为实际端点，Mathematics 只计算排列奇偶性。闭合虚费米圈的负号由该计算得出，不再对跨越 cut 的环统一额外乘 `ClosedCycleFactor`。该旧字段和旧符号算法已移除。`StatisticsConvention` 的当前字段为 `BranchOrder`、`ExternalSourceOrder`、`PairingCrossingFactor`；当前真空矩阵元的场序列采用 AntiT 在左、T 在右。

`bulkRuleDataForBranch` 在取伴随时同时反转场 slot 次序、重排 slot permutations 与有序二点核声明；只转置矩阵而保留原 Grassmann 次序是不合法的。source 的伴随继续从原算符生成，不能另抄一份 AntiT 顶点。

`BuildFundamentalWilsonEmissionKernel` 的 `GeneratorOrdering -> Forward|Reverse` 控制有序生成元而不改变路径积分的累计动量。`SCETIISemiInfiniteWilsonEmissionRule` 从显式 Future/Past 支撑与 adjoint 布尔值推导耦合符号、pole 和生成元次序。累计 j 次发射的分母保留 `BoundaryWidthWeight=j`；这是每次路径插入带 `exp(-delta s)` 后正路径间隔换元的结果。遇到累计动量零时，不能把该字段丢掉再用 `1/(0+i0)` 作普通标量运算。

以上是当前工作树的接口。已有源的后续重新验收按 PLAN 执行，不把先前实现的检查结论当作当前物理结果。

每个 realization 的表达式、cut measure、cut 粒子、动量基与映射及测量作为同一个耦合作用域一起 alpha-rename。哑动量按首次出现编号，作用域中先放 cut／T／AntiT 动量基、edge 与 source 映射，再放表达式，因此编号由该 cut 的动量路由决定，同一 cut 的全部 realization 共享，与代数约简（Wolfram 或 FORM）返回的表达式形式无关；相同积分因而得到相同标签并在精确键分组时合并。pole prescription 列表（`All`、`T`、`AntiT`）是集合，以排序后的规范形式保存。

### 5.1 当前计算字段

当前待验收瘦身候选只构造 measured `Expression`；当因子化条件成立时，在局部复用其确实需要的 matrix 约简，不独立生成或传播无消费者的 `MatrixElementExpression`。source builder 一次解析请求和快度上下文，worker 共享当前准备数据，逐 realization 不重建 resolver。真实多图与工作集剩余验收见 PLAN。

完整必需键和结构要求以 [IR/Integrands.wl](Kernel/IR/Integrands.wl) 中的 `bareIntegrandRequiredKeys`、`bareIntegrandValidation` 为准，不在文档复制一份可独立漂移的 schema。重要职责如下：

| 数学事实 | 当前存放位置/含义 |
| --- | --- |
| 当前表达式与积分域 | `Expression` 只保存当前规范化 integrand；`IntegrationDomainExpression` 只保存零分子时仍需保留的 canonical on-shell/support 因子。归约前和代数归约后的完整表达式树不进入 `BareIntegrandIR`。 |
| 实际选用的规则与统计选择 | `ActualRuleProvenance`、`SelectedSlotData` 与 `RealizationKey`；候选是否可选在作出选择的边界检查。 |
| 逐粒子 cut measure | `CutMeasureData` 的各记录保存 `ParticleID`、`CutRuleID`、当前 `Measure`；总 cut measure 从这些记录推导。 |
| 积分域与路由 | `IntegrationMomenta`、cut/T/AntiT momentum bases、路由及运动学数据。virtual loop 域与其归一化有独立职责，不能重复乘入 cut measure。 |
| 未积分的其他物理数据 | 测量、参数、权重、cut particles、open indices、规约依据和问题/来源标识。 |

Bare 顶层只接受当前 schema。当前构造器直接产生完整的必需字段；内部消费者不维护已删除字段的黑名单，也不为历史对象执行迁移或兼容检查。`CutRule` 声明中的 `PhaseSpaceFactors` 仍是模型 cut 授权的一部分。

`CutMeasurePhaseSpaceFactors[records]` 从记录中的当前测度提取 `IRCutPhaseSpaceFactor` 声明；合法空列表返回空列表，非法记录/异常数学值返回失败。原始 cut 因子在规范和式的每个非零加法项中须完整出现，单个乘积不得重复计入；不能对整棵和式树累计次数后误拒绝合法的分配律展开。

约束消费以当前 `ResidualConstraints`、积分变量与支持域为依据。LightCone scalarization 与 domain scaling 不按约束约化的历史状态名称准入。`BareIntegrandIR` 只表示尚含 cut-local regulator 声明的裸动量阶段；`ReduceCutPhaseSpace` 不再接受 Bare，只有显式物化得到的 `CutPhaseSpaceIntegrandIR` 可以进入 on-shell 坐标化。有 cut 而缺少光锥基底时在该边界失败，无 cut 的 full-momentum 积分不需要 on-shell chart。

### 5.2 允许的数学处理与零

组装可进行指标绑定、branch conjugation、color/Dirac/Lorentz 代数、state sum、已声明的基底关系、数值系数整理与 dummy alpha-renaming。它不选择相空间坐标、不做 region expansion、不执行积分，也不依据积分 scaleless 的结论提前删除图。

`Expression` 中实际归约得到的 `IRScalar[0]` 可以保留为零贡献，但对象不再独立存一份 `ProvenZero` 状态或重复的 zero witness。用户手写零或 provenance 不能充当“已执行过归约”的证书。必要积分域由紧凑的 `IntegrationDomainExpression` 独立携带，因此零分子不会迫使对象保留完整 pre-reduction 数学树；一个贡献为零更不证明总物理量已经求值。

`ValidateBareIntegrandIR` 检查当前裸动量表示，不适用于已坐标化对象；`IRPhaseSpacePlus` 等坐标不能混入 Bare 契约。

## 6. SCET-II rapidity 因子与相空间阶段

### 6.1 Cut phase-space prescription

[RapidityRegulator.wl](Kernel/Physics/SCETII/RapidityRegulator.wl) 提供 Becher–Bell prescription 与 binding；[Cuts.wl](Kernel/Physics/SCETII/Cuts.wl) 声明适用 cut 因子。Compile 解析唯一活跃 prescription，绑定 scale/exponent，保存带 `IRCutMomentum` 占位符的 kernel/template；完整 prescription 在 `RuleDatabase` 索引中拥有唯一的编译存放位置。

`ApplyCutPhaseSpaceRegulator[bare, compiledProblem]` 位于 [CutPhaseSpaceRegulators.wl](Kernel/Calculation/Integrands/CutPhaseSpaceRegulators.wl)，其输出是独立的 **`CutPhaseSpaceIntegrandIR`**，不再返回另一种 `BareIntegrandIR`。它只消费 Physics/Compile 已声明并编译好的 prescription、binding 与 cut-local placeholder；公开入口对调用者提供的 Bare 和 compiled context 做当前边界检查，然后物化 `Expression`、`IntegrationDomainExpression` 与 `CutMeasureData`，并从下游 cut-particle metadata 删除已经消费的 `PhaseSpaceFactors` 声明。Calculation 不根据模型名、field/source sector 或图标签推断 regulator，也不在每个因子内重新解析整套数据库。

有 active binding 时，新对象显式保存当前 `RapidityFactors`、binding 和 prescription，且整个对象中不再含 `IRCutPhaseSpaceFactor`。没有 active binding 时也必须经过同一个构造边界，显式得到 `RapidityFactors -> {}`、`RapidityRegulatorBinding -> None`、`RapidityRegulatorPrescription -> None`；下游不根据缺字段猜测“未使用 regulator”。无 binding 却仍有 cut declaration 时直接失败。不同 head 已经定义阶段边界，因此没有“已物化 Bare 再次应用”或旧字段兼容分支。

完整请求的内部 realization 链与公开可编辑对象边界分开：`assemblyBareIntegrandAt` 在构造 `BareIntegrandIR` 时完成一次完整 Bare validator；同一 worker 随后直接消费这个已构造对象和请求级已解析 rapidity context，物化并进入 phase-space，不再重复执行完整 `ValidateBareIntegrandIR`。独立调用公开 `ApplyCutPhaseSpaceRegulator` 时仍需验证调用者传入的 Bare。问题标识与 context 关联检查不是跨任意编辑模型的完整一致性证明。

### 6.2 Bare 到 OnShellPhaseSpaceIR

`ReduceCutPhaseSpace[materialized]` 使用 `CutPhaseSpaceIntegrandIR` 中的 `LightConeBasis`；`ReduceCutPhaseSpace[materialized, basis]` 使用显式 basis。公开入口只校验当前 materialized-stage 契约，不重建或重新验证祖先 Bare，然后从已经物化的 `CutMeasureData` 构造总 cut measure，调用通用相空间数学并返回 **`OnShellPhaseSpaceIR`**。`ReduceCutPhaseSpace[bare]` 现在是无效输入；调用者必须先完成显式物化阶段。

[IR/CutPhaseSpaceIntegrands.wl](Kernel/IR/CutPhaseSpaceIntegrands.wl) 定义物化阶段的紧凑字段和局部 validator；[Calculation/Integrands/CutPhaseSpace.wl](Kernel/Calculation/Integrands/CutPhaseSpace.wl) 负责阶段连接；[Mathematics/Kinematics/PhaseSpace.wl](Kernel/Mathematics/Kinematics/PhaseSpace.wl) 负责支持的 on-shell 参数化、线性约束消元、Jacobian 和支持条件。物化对象只保留 phase-space/OnShell 真正使用的数学、cut、routing、参数和最小来源字段，不携带 Bare-only 的规则选择、图权重、极化和归约 provenance。缺少所需基底或约束尚未化简时，结果可保留 `Unreduced` 与诊断；约束状态由 `ConstraintReduction` 携带。无 cut／无约束时由数学生产者显式构造 `NotRequired` reduction；已有 cut basis 却找不到 cut record 不作为空问题通过。

`CutStateKinematics` 只声明等式约束：`CutStateMomentumConstraint` 在当前 cut/routing 上生成 delta 型等式，编译后的 provenance 保留约束 mode、数量和实际选中动量。框架不提供额外的相空间上界声明：soft 与 zero-bin 都在齐次区域的全空间积分，能量守恒只在 `k^+ ~ Q`（n̄-collinear 标度）起作用，不是领头幂约束。

相空间坐标化会把显式 `IRTheta` 与线性约束生成的 theta 一并保存在 `SupportFactors`，并对零 numerator 从 raw witness 恢复 support，避免代数零项擦除积分域。

当前相空间实现在同一次约化中从完整原始表达式、积分动量、参数和运动学规则提取一次已占用坐标名，保序去重后供各加法项及完整 cut records 的碰撞检查使用。复用范围仅限这次调用的固定源数据；改变输入后重新提取，不跨调用缓存。各项的 cut、支撑、约束和 Jacobian 判定仍分别执行，不能因共享名称集合而合并不同积分域。

当前阶段连接实现还共享一次原始表达式的 typed denominator occurrence 提取，再分别按 T／AntiT 的实际 momentum basis 判定依赖。三类分母的原类别顺序、类内顺序、嵌套 occurrence、eikonal 内部处方及最终去重保持；两侧 basis 都为空时不构造该列表。`All` 仍独立扫描原始表达式与测度，不能用某一分支的子集替代完整处方来源。

OnShell 对象的 `Expression`、物化 `Measure`、积分变量、参数化、约束、支持条件及 measurement/rapidity 因子描述当前表示；同时保留构造完整积分任务所需的逐粒子 `CutMeasureData`、cut/T/AntiT momentum bases、从归约前当前表达式提取的 `PolePrescriptions`、`SourceMomentumMap` 与 `ProblemID`。来源位于一个 `Provenance` 区域，包括必要的 realization 来源；先前表示或来源数据不能冒充当前坐标表达式。相空间参数化仍没有求出剩余积分。

`calculationPhaseSpaceSourceData` 从 `CutPhaseSpaceIntegrandIR` 的完整 `IntegrationMomenta` 构造 full integration variables；它不再检查 Bare 或根据 regulator 字段是否存在推断阶段。纯虚贡献以及代数零的贡献也必须保留积分域。`IntegralTaskIR` validator 核对虚 loop basis 是否被顶层 full variables 或显式子积分变量覆盖，不能以没有 real cut 为由漏掉虚积分。每条 on-shell chart 记录完整 `LightConeBasis` 以便后续 source reconstruction。

### 6.3 Region 与减除项

模型在 `PowerCounting.wl`、`Regions.wl` 中声明 scaling、binding kind 和 overlap 关系。[Calculation/Contributions/RegionExpansion.wl](Kernel/Calculation/Contributions/RegionExpansion.wl) 从当前 cut/routing/OnShell 数据解析适用目标，生成所需非空目标子集的 region limits；[Mathematics/Asymptotics/RegionExpansion.wl](Kernel/Mathematics/Asymptotics/RegionExpansion.wl) 只按显式 scaling 操作数学表达式。

`BuildZeroBinContributions[problem, source]` 生成 overlap 项，不赋最终 inclusion-exclusion 系数；`AssembleRegionSubtractions[problem, source]` 由 [RegionSubtractions.wl](Kernel/Calculation/Contributions/RegionSubtractions.wl) 对子集阶数赋予 `(-1)^|S|`，并将原贡献放在返回列表中。它不是积分器，不保证未解决的约束变成已解决，也不证明 integrated zero-bin、regulator cancellation 或重整化完成。

`SupportFactors` 是当前积分域的一部分，不与被积核一起做 leading-term 替换。区域作用先对表达式、measure 与 measurement／rapidity witnesses 做同一个精确坐标正规化；从表达式和 measure 中剥离可证明共有的 support，展开核，再按区域声明的 `SupportExpansion` 变换 support 后恢复，最后执行约束换元。当前唯一接受的声明是 `"LeadingHomogeneousTerm"`（由 Physics 的 overlap 声明给出，交集区域要求各成员一致，缺失或其他值明确失败）：`theta(a)` 变为 `theta` 作用于 `a` 的领头齐次项，因为展开参数的正幂不改变符号；不含积分变量且在当前假设下可证为正的领头项给出 1，可证为负的是空积分域，明确失败，其余保留为齐次的 theta。这是 method of regions 的积分域：zero-bin 中由 collinear 约束留下的 `theta(Q-n.k)` 在 soft 标度下成为 1，与 soft 贡献在同一无界齐次区域上积分。`RegionExpansion` 记录 `SupportTreatment`、`SourceSupportFactors` 与 `ExpandedSupportFactors`。不能凭 numerator 为零丢弃域的声明。子集符号只用不改变变量身份的标量正规化；只对表达式调用会 alpha-rename 哑动量的 `CanonicalizeAlgebraIR` 是不合法的，除非同时转换变量、measure 和全部 witness。

Math 的区域作用支持明确声明的单坐标仿射缩放：若 `c+a x` 的幂为 `p`，完整作用为 `x(lambda)=(lambda^p(c+a x)-c)/a`，不是把 `x` 错当作小量。正负有理倍数的向量共享同一缩放；冲突声明被拒绝。首项相消后只在完整形式缩放能重构成精确有理函数时，按分子分母最低幂求下一项；仅有 `LeadingRules` 而无精确余项信息时不使用这一证明。耦合仿射坐标、非不变中心和未证明非零的中心仍明确拒绝。

Fourier 对偶坐标的幂由 Physics 的 `DualCoordinateScalings` 显式声明，并在 Calculation 绑定当前几何对象。SCET-II 从其 transverse momentum power 推导相反的 position power，保持对偶配对；Math 不再因一个 `IRExp` 含 position 对象就猜测或跳过指数的缩放。依照声明仍出现 essential exponential 的输入继续失败，不擅自把测量换成一。


### 6.4 IntegralTaskIR：完整待求值积分任务

[IR/IntegralTasks.wl](Kernel/IR/IntegralTasks.wl) 定义 `IntegralTaskIR` 与 `IRDeclaredIntegral` 的当前契约；[Integration/Tasks/Construction.wl](Kernel/Integration/Tasks/Construction.wl) 的 `BuildIntegralTaskIR[onShell, compiledProblem]` 从当前 `OnShellPhaseSpaceIR` 和经重新校验的 calculation request 合成完整待求值任务。OnShell 提供当前表达式、坐标化测度／支持、cut 信息、分支 momentum basis、pole、regulator/measurement 数据和 source Fourier 路由；request 提供一般参数与 regulator 的声明、Domain／Assumptions，以及目标阶段／最终解析对象；Bare 不携带 regulator limit 或展开阶。两者的 problem identity 不一致时直接失败。

任务把积分语义按 integration、parameters、cut、poles、regulators、transforms、region expansion、calculation target 和最小 contribution identity 分组；完整字段约束以 `ValidateIntegralTaskIR` 的当前实现为准。`ContributionIdentity` 只保留 `ProblemSignature`、`CutGraphSignature` 与当前 contribution metadata，用于请求覆盖和同次 ledger 关联；OnShell 的完整构造 provenance、realization 记录和顶层 diagnostics 不进入数学 task。`Expression` 是当前真正待积分的完整表达式，现有 `Measure`、support factors、rapidity factors 和 measurement/Fourier weights 是可审查的语义 witness，这些因子已包含在表达式中，task 不再保存恒定的 `IncludedInExpression` 标记；后端不得再次相乘。这样保留显式测度和支持信息，又不会把 witness 当成第二份数学因子。

`IRDeclaredIntegral[variables, domains, integrand, properties]` 只表示表达式中显式声明、尚未求值的子积分；其 validator 要求变量、积分域、每个变量的维数和 measure 语义完整。它**不表示** IBP 选出的 master basis。当前公共 IR 中也不再保留 `IRIntegralMaster`／`IRRadialIntegralMaster` 这类会与未来 master-basis 语义冲突的声明积分名称；未来若引入 IBP master，应使用独立且可验证的表示，而不是复用 `IRDeclaredIntegral`。

`BuildIntegralTaskIR` 不执行积分、不因 `Expression == IRScalar[0]` 推断 integrated scaleless zero。区域展开后的 `OnShellPhaseSpaceIR` 可以作为任务来源；当前 region 数学语义由 `RegionExpansion` 本身保留，不再复制整份上游 provenance 到 task。积分任务之间是否具有当前已证明的数学等价性由下一节的独立比较器判断。

`BuildIntegralTaskIR` 只接受单个 OnShell 对象。source 流水线为每个当前对象建立一次显式求和描述，包含实际坐标、域、测度、cut、regulator、measurement、参数与 region 语义，然后按描述严格分组并逐项累积紧凑数学载荷，覆盖闭合后使用与 `AggregateOnShellPhaseSpaceContributions` 相同的求和实现，最后逐个构造 task。公共聚合入口逐项检查该描述；内部已分组的闭合操作直接消费现有描述，不重建投影或再次调用公共入口。约束描述比较当前约束、坐标替换和 Jacobian；`Systems` 作为对应共同变换的一份证明记录保留，诊断、term history 和 region 的上游 source identity 不参与求和分组，也不进入聚合结果。未知顶层字段拒绝，不能默默忽略新数学语义。不同数学语义不合并；重复 source identity 被拒绝。聚合只保留共同的当前 provenance 与组合后的 realization key，并重新从和式提取 pole 数据；原 realization 的 rule/slot/reduction 记录和顶层 diagnostics 在该边界释放，不再随 task 常驻。该入口把同一合法 cut 的规范相关项在 Fourier／radial 变换前组合；不同 cut 尚无可证明的公共坐标时继续作为不同 task，不按物理过程名称强行合并。


### 6.5 IntegralEquivalenceResult：非 Bool 的完整积分等价性

[Mathematics/Integrals/TaskEquivalence.wl](Kernel/Mathematics/Integrals/TaskEquivalence.wl) 提供 `CompareIntegralTasks[left, right]`。输入先分别通过 `ValidateIntegralTaskIR`；非法对象返回 `Failure`。合法比较返回 `IntegralEquivalenceResult[status, data]`，其中 `status` 是 `"ProvenEquivalent"`、`"ProvenDifferent"` 或 `"Undetermined"`。因此一般“没有证明为零／没有证明相同”不会通过 Bool `False` 被提升为“已证明不同”。底层 [Equivalence.wl](Kernel/Mathematics/Algebra/Equivalence.wl) 的 `AlgebraEquivalentQ` 仍只是代数正向证明工具；其非成功结果在积分层默认保持未定，除非存在独立的直接语义冲突或显式标量不等证据。

比较分两层。第一层只把积分变量按当前位置 alpha-normalize 后比较变量数、cut 粒子数、声明子积分数和分母族；这只是 topology／denominator **candidate** 过滤，匹配本身不构成等价证明，候选不匹配当前也返回 `Undetermined`。第二层才比较完整任务：积分变量的 role/domain/dimension、measure/support、参数 Domain／Assumptions、声明子积分、cut／正能量相关数据、T／AntiT pole、regulator 声明及其因子/绑定/处方、source Fourier／measurement 权重、请求目标和 region 分支，再证明完整 `Expression` 相容。

当前比较器可证明的非平凡变量变换只有**按变量记录顺序的一一 dummy 重命名**：源和目标变量不得发生捕获／置换碰撞，role/domain/dimension 必须相同，证据显式记录 substitution、`Jacobian -> IRScalar[1]`、domain/dimension/orientation preserved。一般变量置换、momentum rerouting、constraint rewrite 或其他 Jacobian／边界问题没有当前证明时返回 `"Undetermined"`；需要扩展时按 [PLAN.md](PLAN.md) 的真实任务缺口实施。

`ContributionIdentity` 用于追踪最小来源关系，不要求两个数学相同的任务拥有同一 ID；上游 graph/rule provenance 和顶层 diagnostics 不属于积分等价性输入。`ProvenEquivalent` 的结果同时携带左右 identity 与所用 transformation evidence，因而后续可以在不丢失原贡献映射的前提下复用同一数学任务。直接的参数域／变量维数、cut 物理语义、pole、regulator factor／binding／prescription、transform kind、requested target 或 region 分支冲突会给出 `"ProvenDifferent"` witness；需要尚未支持的变换证明则给出 `"Undetermined"` reason。

### 6.6 TransformEvidenceIR 与后端输入资格

[IR/TransformEvidence.wl](Kernel/IR/TransformEvidence.wl) 定义 `TransformEvidenceIR`、`CoefficientDomainIR` 和 `BackendInputQualificationIR` 的当前验证契约；[Integration/Tasks/TransformEvidence.wl](Kernel/Integration/Tasks/TransformEvidence.wl) 从 `IntegralTaskIR` 中提取本次运行真实发生的变换证据。`TransformEvidenceIR` 必须显式携带 source／target representation、substitution、Jacobian、domain、orientation、branch conditions、boundary-term 状态、provenance 和 diagnostics。只有这些证明义务均不处于 `Unproven`／缺失状态时才允许 `Status -> "Qualified"`；`Unqualified` 必须说明原因，不能携带一个貌似已完成的目标表达式来绕过证明。

当前可从任务中提取的 qualified evidence 及其数学范围如下。相空间的 exact linear constraint elimination 直接复用其 coordinate rules、pivot determinant、Jacobian factors 和正能量 theta；positive-energy on-shell light-cone parameterization 复用 momentum rule、`PlusDomain -> "Positive"`、`TransverseDomain -> "Full"` 与 `1/(2 p^+)` Jacobian；canonical momentum routing 只证明**当前 canonical construction** 的 basis／routing 来源，不等价于任意两个积分之间的 momentum rerouting，证据不再复制 graph/routing ID；position-space source 的 `FourierWeightDeclaration` 只证明权重已经进入当前表达式并保留实际 Fourier phase；`BuildIBPFamilyProjection` 在下述 full-virtual general-polynomial scope 内当场检查精确因子化、完整 scalar-product 坐标、分母正规化 branch 和 boundary；其结果不再保存 TransformEvidence 来源树。

`TransformClassQualification` 明确区分能力边界：当前 constraint/on-shell/routing/weight declaration 与本文限定的 IBP 投影可以 qualified；一般 `MomentumRerouting`、`ReverseUnitarity`、测量／regulator 到 cut-propagator 的转换不因对象 head 存在而自动获得证明。各变换的 `Implementation` 指向当前负责源任务检查与证据组装的入口；具体计算内核位于 `Mathematics`。

[Mathematics/Algebra/CoefficientDomains.wl](Kernel/Mathematics/Algebra/CoefficientDomains.wl) 提供系数分类与 `QualifyFiniteFieldInput`。`RationalFunction` 当前明确表示**声明变量／参数上的有理函数，且分子、分母多项式的数值系数只允许 Integer/Rational**；`Pi`、`E` 等精确超越常数不会被当作有理系数，精确非实复常数进入 algebraic-extension 类而不直接取得有限域资格。常数分母（例如 `1/2` 的分母 `2`）只涉及坏素数采样策略，不标记特殊运动学退化；只有依赖声明变量／参数的分母才产生 `SpecialKinematicDegeneracyRisk` 和相应排除条件。有限域策略中的 `IndependentExactSamples` 仍只是请求的检查数量，不是已经执行独立验证的证明。

`CoefficientDomainIR` 与 `BackendInputQualificationIR` 这类**资格对象本身**只回答“当前数学数据是否满足某类后端的输入前提”，不执行 reverse unitarity、IBP、FiniteFlow、Fourier/Bessel 或 MB，也不缓存任何积分答案。`TransformEvidenceIR` 可以作为显式查询接口返回本次已经发生的变换说明，但不要求每个生产阶段把这些说明复制到下一阶段。§6.13 的角向 Fourier/Bessel 构造仍执行实际数学证明，完成后只保留当前积分及其解析语义。后端接入须核对其实际数学输入契约；不能把资格标签、`Undetermined` equivalence、candidate denominator match 或版本探针升级成数学许可。

### 6.7 FORM／TFORM exact-algebra 后端

[Backends/FORM/Qualification.wl](Kernel/Backends/FORM/Qualification.wl) 的 `QualifyFORMExactAlgebraInput[expression, requirements]` 为 FORM 建立独立的 `BackendInputQualificationIR["FORMExactAlgebra", ...]`。当前 scope **只接受 exact Laurent polynomial**：变量与参数必须显式声明为标量 symbol，完整表达式须属于 `RationalFunction`。当前工作树候选递归检查整数／有理数、已声明 symbol、加乘与非负整数幂；负整数幂只允许作用于已声明 symbol。资格检查和渲染直接消费该结构，不在 Wolfram 端重复 `Expand`，实际展开交给 FORM。一般多项式分母、分布、特殊函数、一般幂／指数、浮点数、未声明 symbol 或显式零分母均在资格阶段给出 `Ineligible`，不能等到 renderer 再丢结构。`QualifyFORMIntegralTaskInput[task]` 先验证 `IntegralTaskIR` 并构造当前 transform evidence，再对任务的**完整 Expression**做相同资格检查；它不会从一个 distributional/cut 积分中抽取“看起来像系数”的局部因子来绕过任务语义。

[Backends/FORM/ExactAlgebra.wl](Kernel/Backends/FORM/ExactAlgebra.wl) 提供 `CompileFORMExactAlgebraJob[workID, expression, requirements, backend]` 与 `RunFORMExactAlgebra[job]`；requirements 包含 Variables 和 Parameters。Compile 在当前调用中一次完成 backend schema、数学资格、alias 与 FORM script 渲染，作业直接保存 `Backend`、`Qualification`、`AliasData` 和 `Script` 这份实际执行上下文；原始 expression/requirements 不再作为第二份 job payload 重复保留。Run 只做编译产物的当前结构检查并直接执行，不重新调用 qualification、alias 或 renderer。执行时在本次唯一子目录写入 `input.frm`，严格解析机器输出，成功／失败／中止均清理。结果只含数学结果及消费者所需执行元数据，不回传编译期 Qualification。FORM/TFORM worker、独占目录和显式可执行文件的约束不变；该入口不执行 IBP 或积分求值。

当前 FORM exact-algebra 接口按 FORM v5.0.1 的输出协议编写；本地安装的是 Homebrew 的 FORM／TFORM 5.0.2，其协议兼容性尚未经真实输入验收；当前执行与解析改造后的 FORM／TFORM 真实验收仍见 PLAN。adapter 不依赖固定安装目录，实际 executable 由当前 backend 配置显式提供。完整 OPMC distributional 任务不会仅因 FORM 可用就获得该后端资格。

所有 native backend 执行都必须与当前仓库的源码身份一致；外部二进制存在本身不允许加载其他源码根或跳过当前资格检查。

### 6.8 IBP family、C2 投影与 Blade＋FiniteFlow

[IR/IBPReduction.wl](Kernel/IR/IBPReduction.wl) 定义后端中性的 `IBPIntegralIR`、`IBPReductionProblemIR`、`IBPReductionResultIR` 与 `IBPFamilyProjectionIR`。`IBPReductionProblemIR` 保存一个一般多项式 scalar-product family 的维数、propagators、loop/external momenta、运动学、sector、cut/prescription、targets、parameters、boundary、transform 和来源语义；具体后端再收紧自身可接受的 family。一个 当前待验收候选的 `IBPFamilyProjectionIR` 只保存 `Problems`、`ExternalFactor`、全局 `IntegralCombination` 与 `FamilyMeasure`。同一 source 可有多个独立 subfamily；仅在保留 prescribed denominator 为独立形式生成元时，完整 scalar kernel 已精确为零才允许 `Problems -> {}`、`IntegralCombination -> 0`。因子化、处方、坐标逆变换、denominator reconstruction、partial fractions 与 Laurent reconstruction 都在构造算法内验证，失败当场终止；原 task、loop integrand、坐标报表和来源证明树不进入结果。公共 validator 检查当前问题与组合 targets；getter 只读问题列表，不重算来源。族积分采用裸 Minkowski `d^D l`，task 的 measure/support/regulator/measurement 本来已在表达式中，后续不得重复乘入。真实接续与工作集验收见 PLAN。

[Integration/IBP/FamilyProjection.wl](Kernel/Integration/IBP/FamilyProjection.wl) 的 `BuildIBPFamilyProjection[task]` 现在处理**一个或多个 full-dimensional virtual loops**、无剩余 phase-space integration coordinate 的任务。所有 integration variable 都必须是同一声明维数中的 `Domain -> "Full"` virtual momentum，且不能留下 declared subintegral；cut/support/regulator/measurement/source-routing witness 必须同时对全部 loops 独立。入口先证明完整表达式精确因子化为 loop-independent `ExternalFactor` 与完整 `LoopIntegrand`，再构造 `L(L+1)/2+LE` 个独立 scalar-product coordinates：全部 `l_i·l_j` 与 `l_i·p_a` 都有显式 `CoordinateBindings`，`E=0` 的 vacuum family 也属于同一表示。二次传播子、scalar denominator 和 eikonal/linear denominator 被转成这些坐标上的 affine 多项式；denominator 搜索包括完整 loop kernel 的 level 0，因此单个传播子自身也能作为完整 kernel 被识别。正式 Laurent 分解前仍执行 exact `Cancel`，只消去可证明的普通代数公因子，不改变 denominator prescription。

完整因子化先比较受检规范形；未能直接证明时，只在外层可交换 scalar-component 环中重构加法／乘法恒等式，其他完整 IR 节点作为共享且不可拆的生成元。不同 pole、矩阵链、非整数幂和语义对象不会因展示相似而等同。有理公因子消去只恢复 `Prescription -> 0` 分母的实际多项式，按精确可整除性执行并重构残差；`+i0`／`-i0` 分母保持独立形式变量，不能通过普通 `Cancel` 删除处方。源分母记录与非零定义域条件仍保留。

零投影也有完整来源。inventory 的成功源集合取自 `SourceRecords`，而不是仅由非空 problems 反推；每个 source 必须独立覆盖，源投影精确为零时仍保留其贡献身份并在回装时得到零。空 Laurent terms、空 family/master/result 列表采用显式逐项映射，避免把空列表误解释为 association 查询。非零源缺失 problem、重叠/缺失来源和未闭合 reduction 均失败。

denominator 整体正规化仍分两类。`Prescription -> 0` 允许按 loop-independent 非零整体因子正规化，并把该因子按传播子幂精确回收到 `IntegralCombination` 系数；但若原 scalar-product coordinate 已经是声明变量／参数上的 exact polynomial，则保持 normalization factor 为 `1`，不会为了得到更“漂亮”的系数额外引入符号分母。只有需要清除参数分母才能进入 polynomial family 时，才从实际 affine coefficients 中选择能精确完成该转换的非零整体因子，并把由此需要的非零条件写入 branch evidence。对 `IRPolePrescription[±1]` 则只有当当前 `IntegralTaskIR` 的参数 Domain／Assumptions **能够证明正规化因子严格为正实数**时才允许同样的 rescaling，此时 `±i0` 的符号保持不变，并把正性证明假设写入 branch evidence。若尺度只知道非零或实、不能证明正，则不做 prescribed-denominator normalization，后端若因此看见非多项式 propagator 仍应结构化拒绝。完整 kernel 中以一般 `IRPower[base,-n]` 表示的负整数 denominator 只有在 `base` 能通过同一批已验证 denominator records 精确匹配时才映射到 family coordinate；匹配失败返回结构化错误，不把任意负幂表达式猜成传播子。

对正规化后的 active affine denominators `d_i(u)=A_i.u+b_i`，`Mathematics/IBP/FamilyCoordinates.wl` 先由 `polynomialAffineDependencyData` 求 exact dependency。若 active set 独立，则直接补齐 auxiliary coordinates；若相关，则只允许使用同时满足 `Sum[c_i A_i]=0`、`C=Sum[c_i b_i] != 0` 与 `Sum[c_i s_i]=0` 的 relation，其中 `s_i` 是该 canonical denominator 的 `Prescription` sign。归一化 `a_i=c_i/C` 后得到在同一有限 prescription 参数下成立的 `Sum[a_i d_i]=1`；算法以此递归降低一个 denominator 的负整数幂，直到每个 term 的 active denominator set 独立，再把可以共同闭合坐标的 terms 合并成 subfamily。`C` 或 relation 系数引入的符号分母成为显式非零 branch condition。只有齐次 `C=0` relation 时返回 `IBPProjectionHomogeneousDependentDenominatorRelationUnsupported`；普通非零 relation 存在但不能同时满足 prescription residual 为零时返回 `IBPProjectionPrescriptionUnsafeDenominatorRelation`，不会把普通有理恒等式当作 `±i0` 分布恒等式。

每个 subfamily 都独立调用同一 `ibpFamilyCompleteCoordinates` 与 `polynomialLaurentDecomposition`，得到自己的 family、coordinate map、targets 和 integral combination；一个原 source projection 的全局 `IntegralCombination` 是这些 subfamily combinations 的精确和。若物理 denominators 尚未张成完整 scalar-product 空间，auxiliary closure 从 `l_i^2`、`(l_i-l_j)^2` 与 `(l_i-p_a)^2` 中按 exact rank 增长选择最少所需坐标，因此 loop-loop 交叉项和全部 loop-external 方向都可闭合；多项式 numerator 通过同一坐标映射进入负 propagator index，而不是按语法枚举“允许的 numerator”。当前统一使用 projection 内的 `eftrix_ibp_1`、`eftrix_ibp_2` 等局部 family 名，单／多 subfamily 的 problem ID 均为 `{taskID,"IBPFamilyProjection",index}`。family 名只区分同一 projection 的积分基底；跨问题的归约对应由完整问题证据检查保证。partial-fraction relation residual、prescription residual、coordinate-map 正反恒等式、每个 Laurent decomposition residual 与 source/subfamily reconstruction 都由这些构造算法在产生对应记录之前精确验证；projection validator 只检查当前问题、组合与 target 的契约，不保存或读取恒定 `Verification` 镜像。当前各 IBP backend 仍以**一个 `IBPReductionProblemIR` 为一个作业**；多 family projection 由调用者枚举 `IBPFamilyProjectionProblems` 分别 qualification/compile/run，不自动选 route、合并后端任务或 fallback。

#### 6.8a exact family equivalence 与批量 inventory

[Mathematics/IBP/FamilyEquivalence.wl](Kernel/Mathematics/IBP/FamilyEquivalence.wl) 只证明当前明确支持的 reduction-family 等价：dummy loop momentum 重命名、dummy external momentum 重命名和 propagator 重排。构造 canonical data 时通过通用字典序 successor 完整遍历允许的 loop/external permutations，对完整 family core 生成 exact canonical signature；搜索中只保留当前候选和当前最小候选，不物化阶乘规模的排列／候选表。这降低候选存储，但不改变最坏情况下的阶乘搜索时间或允许的变换集合。当前索引直接复用搜索已经生成的完整 `CanonicalString`，不再对每个置换候选生成摘要；是否同族仍由完整 signature 的精确重构与显式映射决定。一般 loop shift、GL(L) 或 affine basis transform 仍未测试，不能因相似 denominator 集合而合并，未证明时保持 `Undetermined`。

canonicalization 的搜索结果同时保存 `LoopSourceToCanonical`、`ExternalSourceToCanonical` 与 `PropagatorSourceToCanonical` witness。后续同一计算中的 member-to-representative 比较直接使用两个已生成 witness，避免再次枚举全部 permutations；需要检查保存的 witness 时，validator 根据记录的 source-to-canonical map 重建**该一个明确候选**并要求 exact equality。因而一个被手工改写成其他合法但非最小候选的 witness 最多会阻止本可进行的去重；只有两个 family 都能由受支持的显式置换精确映射到同一 signature 时才会进入同一 proven class，不会只凭索引命中或状态标签合并。`MapIBPIntegralThroughFamilyEquivalence` 是数学变换而不是字段读取，入口仍执行上述显式 witness 验证并检查整数积分幂次；它不能仅凭 `ProvenEquivalent` 标签接受调用者手工构造或改写的映射。

[Integration/IBP/FamilyInventory.wl](Kernel/Integration/IBP/FamilyInventory.wl) 提供 `BeginIBPFamilyInventory`、`AppendIBPFamilyInventory`、`FinalizeIBPFamilyInventory` 与 `BuildIBPFamilyInventory`。每个成功 problem 在进入 inventory 时只做一次 canonical search；class 保存一个完整 representative problem 及其 canonical witness，member 保存 compact reduction core、自己的 witness、到 representative 的 exact map 及映射后的 targets/preferred integrals。builder 在内存中维护并核对 `RepresentativeCanonical["CanonicalString"] -> class index` 的派生索引，因此增量 append 不再每批从全部 classes 重建该索引；最终 representative 把同一 proven class 的 targets 做精确并集，使后端作业数随已证明的 family classes 而不是图数增长。`IBPFamilyInventoryRepresentatives` 和 `IBPFamilyInventoryFailures` 是已经构造对象的结构化读取接口，不因 getter 再次触发全量 family 搜索；`ValidateIBPFamilyInventoryIR` 则检查记录的 witness、member mapping、merged targets 和问题记账。失败与未分类记录保留原始 `Failure` 及其 cause，而不是只保留 tag；validator 核对成功输入与失败输入恰好覆盖本次输入索引、每个输入的 problem index 完整且唯一，再检查总数，不能用相同计数掩盖遗漏或重复。这里证明的是**后端 reduction family 的等价关系**，不自动证明源 `IntegralTaskIR`、图贡献或物理矩阵元相等。member 的 compact core 与 index map 不替代源贡献。当前待验收候选中，inventory 的 `SourceRecords` 仅保留 `InputIndex`、`InputID`、`IntegralCombination`、`ExternalFactor` 与 `FamilyMeasure`；source task、完整 projection、坐标映射和构造证明树在各自消费者结束后释放。源记录校验检查当前索引覆盖、输入关联与 source combination/target 对应，不递归读取原任务。真实多图接续与资源验收仍见 [PLAN.md](PLAN.md)。

`BeginIBPFamilyInventory[inputOffset]` 与 `BuildIBPFamilyInventory[items, inputOffset]` 的非负零基 `inputOffset` 默认为零，分块时必须传原请求中该块的绝对偏移。`MergeIBPFamilyInventories[inventories, expectedInputCount]` 先验证所有块，再按 `InputOffset` 排序，要求非空块的区间恰好覆盖 `1..expectedInputCount`；重叠、重复、首尾或中间缺块均拒绝，空请求使用 `MergeIBPFamilyInventories[{}, 0]`。合并不再根据到达顺序改写源索引，而是保留源身份、原始失败与完整证据，再证明跨块 family 映射并重建 targets 并集。单参数的到达顺序合并接口不再保留。这些独立构建／合并接口本身不启动 worker 或证明后端已完成；由调用者独立组织的块仍须证明来自同一当前请求及源码。下述 `BuildIBPFamilyInventoryReport` 在它拥有的本地执行范围内负责当前输入列表、源码与 worker 身份绑定。

[Integration/IBP/SourceReconstruction.wl](Kernel/Integration/IBP/SourceReconstruction.wl) 的 `ReconstructIBPFamilySources[inventory, reductionResults]` 消费最终 inventory，返回按原输入索引排列的逐源 reduction 记录。有原始失败或未分类 problem 时拒绝整体完成。共享的 `ibpSourceEvaluationReductionRecord` 检查当前完整问题的内容签名、ID、targets 完整覆盖、规则与 masters 的 family/幂次和 RHS master closure；随后按已验证置换的逆映射将代表规则及 masters 映回 source family，只对该源的组合替换并乘其外部因子。返回记录只保留来源索引/ID、测度、`SourceReducedExpression` 与显式 `RemainingMasters`，不保存映射过程、源 projection 或重复的原组合。非空 masters 不代表解析积分完成。内容签名只绑定本次输入，不能替代资格、映射与精确闭合检查；真实 backend 接续的剩余验收见 PLAN。

当前真实 OPMC 一圈 virtual 任务仍可生成 `{l^2, l^2+l·e_2, l·e_1}` 这类 general-polynomial family，也可在 `Q>0` 已由请求证明时把 `(e·l)/Q±i0` 正规化为 polynomial coordinate 并将对应 `Q` 幂精确移回积分系数；若 fresh 输入出现相关／过完备 affine denominators，则在上述受检条件满足时拆为独立 subfamilies。含 `Plus`／`Transverse` phase-space 坐标的任务被结构化拒绝；full-virtual 投影不执行 reverse unitarity。

[Backends/IBP/Qualification.wl](Kernel/Backends/IBP/Qualification.wl) 对当前明确的 polynomial family、完整边界条件、cut、处方与后端系数域检查准入。Dimension、每条 ScalarProducts 和 NumericRules 分量分别分类，不能依靠跨字段代数抵消隐藏奇点。真实任务先显式经 `BuildIBPFamilyProjection` 完成因子化与族构造，再将实际 family 交给 `QualifyBladeIBPInput` 或 `QualifyKiraIBPInput`；不存在 task 准入 wrapper 隐藏投影或固定返回无资格。

[Backends/IBP/Blade.wl](Kernel/Backends/IBP/Blade.wl) 提供 `CompileBladeReductionJob[workID, problem, finiteFieldRequirements, backend]` 和 `RunBladeReduction[job]`。Compile 一次完成问题资格、alias 和 Blade script 生成；alias 只服务于编译，不进入最终 job。作业直接保存 `Backend`、包含当前完整 Problem 的 `Qualification` 与已经生成的 `Script`。Run 对这份编译产物做结构检查后直接写脚本并执行，不再从 Problem 重新 qualification 或 render。Run 使用显式 PackageRoot、WolframKernel、JobDirectory 和 NThreads，强制 `ReadCacheQ -> False`。子进程只加载 Blade，以独立通信 head 表示积分与参数；控制端恢复当前 IR 并严格检查结果。无需 EFTrix 源码根或在子进程加载框架。脚本、结果和本次 cache 均位于执行器独占的子目录，并在同一生命周期内清理；主积分仍未求值。当前通信改造未经过真实 Blade 验收，见 PLAN。

Blade/FiniteFlow 的已验证版本基线使用 **FiniteFlow 2.0** commit `bd359ef5f844c8aca97c0d320a566b71bf117eb5` 与 Blade commit `acf7c6a537a3c2bf70cae0e2e976f539e11faf8a`。具体依赖与 executable/package root 由运行环境显式提供，不写入通用算法；adapter 不修改全局 `init.m`、shell profile 或系统库路径。

当前 adapter 的独立数学验收应覆盖 FiniteFlow 的精确有理函数与符号矩阵运算，以及 Blade 一圈 massless bubble 的直接 family reduction 与独立 IBP 恒等式对照；当前通信实现的完整待验收范围见 PLAN，已有版本基线不代表本轮改造已验收。

当前源码身份由本地仓库的 Git 工作树统一确定；backend adapter 的运行核验必须加载同一源码根。

IBP 投影的数学部分现在分属 `Mathematics/Integrals/LoopScalarization.wl`、`FamilyCoordinates.wl` 与 `PolynomialCoordinates.wl`。projection 使用 `loopScalarFullVirtualFamilyContext`：要求非空 virtual integration-variable 列表，所有变量均为 `Domain -> "Full"`、与任务总维数一致，未留下 declared subintegral，且 measure／support／cut／regulator／measurement／source routing 同时对全部 loops 独立；只有完整因子化恒等式也成立才继续。`OneLoopNullScale.wl` 仍通过严格的 `loopScalarFullVirtualContext` 单圈包装进入自身定理，因此多圈 family 支持不会把一圈 null-scale 结论外推到多圈。不能仅由 momentum head 推断全空间边界条件，也不能把另一个 loop 无条件视作 spectator。

多项式坐标内核不依赖圈数：它证明 `z = A.u + c` 的 affine 性、正反代入恒等式，并将 `Det[A] != 0` 及原系数分母非零条件加入 projection evidence。source scalarization 的坐标顺序由显式 loop-loop pair 与 loop-external binding 决定，维数固定为 `L(L+1)/2+LE`；family completion 只按 exact affine rank 选择 auxiliary denominator，并继续复用受检相关-denominator partial fraction/subfamily 分解。族表达式先整体 `Together`／`Cancel`，再要求分母为单个坐标 monomial，以 `CoefficientRules` 提取指数向量；每一项 `c z^m` 对应 `c IBPIntegralIR[family,-m]`，最后精确重构差必须为零。多项式 numerator 的次数及坐标数不由语法分支枚举。该算法不消去或推断 `i0`；pole 的辨认、正尺度正规化及同族资格仍由外层受检 scalarization 负责。当前 full-virtual scope 不覆盖 mixed virtual／phase-space integration，也不把 declared subintegral 自动提升为 spectator。

`Mathematics/IBP/ReductionResults.wl` 的 `ibpReductionExpressionQ` 与 `ibpValidateReductionRules` 统一检查精确有理系数、master 线性结构、完整 targets 和已声明 masters 的闭合；Blade、Kira、NeatIBP 只在各自协议边界解析并适配到规则列表。当前未验收候选修正了循环内失败被末尾成功覆盖的问题。Kira 在传播子归一化恢复前后分别检查对应输入，不能合并这两次校验。真实后端接续验收见 PLAN。

#### 6.8b 分块 inventory 构造与资源报告

[Integration/IBP/InventoryConstruction.wl](Kernel/Integration/IBP/InventoryConstruction.wl) 的 `BuildIBPFamilyInventoryReport[items, budget]` 对当前内存中的 `IntegralTaskIR`／`IBPFamilyProjectionIR` 列表执行受并发、块大小和时间约束的本地分块投影与 family classification；传入的原始失败仍按 inventory 规则保留。返回 Association，其中 `Inventory` 是合并后的 `IBPFamilyInventoryIR`，其余字段记录构造状态、输入覆盖、时间和资源诊断。块内执行 Begin、累积与 finalize，controller 核对回包后合并各块；`Inventoried` 仅表示构造完成。`BuildIBPFamilyInventory` 是不调度 worker 的本体构造入口；原生 reduction 由明确编译的 job 交给 `RunBladeReduction`、`RunKiraReduction` 或 `RunNeatIBPReduction` 执行，解析 master 求值另有数学入口。此资源包装不接受任意 worker 回调，不执行原生 reduction，也不从磁盘读取科研缓存。`items` 必须是已解析的显式数学数据；若其中仍依赖核心包之外符号的已定义计算规则，入口返回 `IBPInventoryConstructionUnresolvedExternalDefinitions`，不广播 Notebook 定义。计算期间主控与 worker 均使用 `$Assumptions = True`，所需假设必须存在于任务 IR；任务结束恢复调用者的全局设置。

`budget` 必须恰好包含以下字段，不接受额外键、缺失键或隐含自动扩张：

| 字段 | 当前含义 |
|---|---|
| `Workers`、`ChunkSize` | 正整数，分别是本次最大 in-flight chunk 数和每块最多输入数。实际并发为 `Min[Workers, Max[1, 块数]]`；等于 1 时在 controller 本地执行，不启动 worker kernel。大于 1 时使用本次执行会话拥有的 kernels。 |
| `ChunkTimeSeconds`、`RunTimeSeconds` | 有限正数，分别用于块内数学工作和本次主控执行的协作式 `TimeConstrained`。 |

`budget` 不声明或施加 CPU 线程总预算，不根据 `$ProcessorCount` 推断 controller／worker 的线程数。需要显式线程配置时，将调用置于 `WithExecutionSession` 中，使用 `ControllerThreads`／`WorkerThreads`；本地单 worker 路径使用 controller 的线程设置。未提供显式设置时沿用 runtime 默认值。

控制入口必须运行在 controller kernel。`Kernel/Execution/Scheduler.wl` 为 inventory、Bare collection、cut 与 realization 提供同一个有界 scheduler。`WithExecutionSession[settings, expression]` 在请求范围拥有 kernels；源码只在启动时加载并核对一次，各阶段安装自己的 worker function／共享上下文，阶段结束清空，源构造与积分复用同一批 kernels。独立并行队列调用自动创建并释放自己的 session；不会使用或关闭用户已有 kernels，也不消费用户的 `ParallelSubmit` 队列。cut context 在每个消费 worker 首次使用时安装，cut 完成后于下一包释放，阶段结束统一清空全部剩余 context；realization 传输的固定上下文 registry 使用相同生命周期。session 不跨请求保留。

settings 的 `ParallelWorkers` 指定并发容量；`ControllerThreads`、`WorkerThreads` 可显式指定正整数，默认 `Automatic` 保留运行时线程配置，不再无条件设为 1。请求期间关闭 worker 自动重启与恢复，结束恢复 controller 原设置。嵌套计算不会递归扩张 pool；TFORM、Kira 等原生线程仍由各 backend 独立声明。控制 kernel 启动前须保留实际 CPU 容量可见性；不得用环境线程值将 `$ProcessorCount` 错误压成 1，也不改写该系统变量。

调度器只保持最多 `Workers` 个任务在途；通过定向 `Send` 与非阻塞 `ReceiveIfReady` 回收完成包，完成一个就校验一个，成功后再续派，不等待整批最慢块。只有已经收到真实完成包的工作才离开 active 集合，传输异常仍保留为待取消工作。发送前登记 `DispatchAttemptedIndices`，发送返回后才登记 `SubmittedIndices`，输出经 controller 的 accept 校验后才登记 `CompletedIndices`；发送期间中断不会被误记为从未尝试。IBP 继续负责 packet、attempted/processed 区分、原输入精确匹配与最终合并，shared scheduler 不代替这些数学覆盖约束。原输入列表、已校验块及来源证据需保留到合并，累计内存不是常数；通过只保留必要源证据、释放已消费 packet 和共享只读上下文降低占用，不设置内存用量准入或自动溢写。

任一当前任务失败、超时或中止后停止新提交，向本次 active worker 的 WSTP link 发送 abort 信号，让 backend 自己的 `CheckAbort`／`WithCleanup` 释放 owned 子进程和目录；在有限清理窗口中保留取消回包，再只关闭本次 kernels。默认清理窗口为 10 秒，信号、回收和关闭各有有限等待边界，不是 `WaitAll` 排空。原始 cause、取消回包中的失败、未确认工作、剩余 kernels 及设置恢复失败均进入失败诊断。worker 丢失或清理无回包时明确标记外部资源清理未确认，不能据关闭 kernel 宣称其外部资源已清空。

当前执行器使用 WSTP 传递当前 packet，worker 不回传输入块或来源任务树。响应带有本次输入内容签名，controller 与仍在途的原 packet 匹配，再核对 source/failure 的绝对索引、ID 和完整覆盖；已消费 packet 随即释放。签名用于传输身份检查，不是数学证明。inventory 的外层诊断 ID 为 `{"IBPFamilyInventory", InputOffset, InputCount}`；family 分类仍由完整 canonical signature 和精确 witness 决定。不设置发送包／返回对象字节上限。当前待验收紧凑表示的真实 family 接续和工作集验收见 [PLAN.md](PLAN.md)。

worker 对整块调用内部增量累积与 finalize，不逐项穿过公开 Append 的全量校验；controller 接受阶段只检查当前输入关联、覆盖及响应结构。控制器将已接受且未改写的 inventory 块直接交给私有合并实现，避免再次重建未变的 canonical candidate/witness。公有 `MergeIBPFamilyInventories` 对外来输入仍逐块验证；共享合并实现继续检查完整区间、精确 family 映射、目标并集及最终来源重建。复用只由同一次调用中的局部控制流保证，不引入可编辑的验证标志、跨调用缓存或跳过校验的公共选项。

包加载时仅在内存记录 loader 和实际 implementation 文件的 SHA-256／加载期间 source stamp，包含当前未提交文件。并行调用只在入口检查当前 controller 所加载的代码，再对新建 worker 初始化一次；逐任务、逐 chunk 和调度循环不再扫描源码或检查旧 kernel 状态。源码更新后的新请求须重新加载；运行期间不支持修改核心定义或输入依赖。输入/结果的精确 source-content matching 仍是数学覆盖检查，不随源码巡检一起删除。

正常返回包含 `Inventory`、预算、预期输入数、`DispatchAttemptedRanges`、`SubmittedRanges`、`ValidatedRanges`、`ChunkRecords` 与 `PeakInFlightChunks`。`Inventoried` 只说明当前 inventory 阶段没有原始失败或未分类问题；`InventoriedWithFailures` 仍保留原始问题，不是数学请求完成。执行失败保留原 cause、已尝试／已提交／已校验／未确认范围、未提交尾区间及已校验块。worker 的 `AttemptedInputIndices` 与 `ProcessedInputIndices` 分开记录；只有通过完整回包校验的 chunk 才进入最终合并。合并使用剩余总时间；实际失败仍返回未完成状态。

内存统计只用于诊断，不决定计算是否允许执行；controller／worker 的 WL 分配和 kernel 寿命峰值不能冒充 OS RSS。执行器不定义内存额度、载荷大小上限或内存限制器。有限时间与清理窗口不是操作系统对启动、WSTP 或外部进程的硬截止保证。当前统一调度仍是工作树中的候选实现；高负载、真实 IBP family 合并及不可响应的底层故障的剩余验收见 [PLAN.md](PLAN.md)，不得从有限程序检查推出性能或物理完成。

### 6.9 Kira direct-family 接口

`QualifyKiraIBPInput[problem, finiteFieldRequirements]` 与 `CompileKiraReductionJob[workID, problem, finiteFieldRequirements, backend]` 消费原始标量 family。Compile 一次完成资格、二次传播子正规化、alias 和 Kira 配置文本渲染，并把 `Backend`、`Qualification`、`AliasData`、`Files` 作为实际 job 数据；Problem 已在 qualification 中，不再额外保存一份原始 Problem/Requirements。Run 只消费这份编译数据，不重新 qualification、alias 或 render。

传播子先按精确二次型重建 `a (q^2 - m^2)`；资格与渲染共享同一正规形，不依赖是否写成展开多项式。当前允许的整体因子 a 是保持标准 +i0 的正有理数；结果按目标与主积分的传播子指数同时还原整体因子，不能漏乘。未能重建的结构在资格阶段明确失败。

Kira 对本身就是 master 的请求积分不输出约化规则，只把它列入 master 表；adapter 只对这类目标补上恒等规则 `t -> t`，其余缺失目标仍按 target 覆盖失败处理。当前 Kira 路径保留完整符号尺度，不输出 `symbol_to_replace_by_one`，也不从 NumericRules 猜测尺度归一化。NumericRules 不代表物理尺度替换。cut、非标准 pole、非独立外动量和 preferred masters 等当前 direct scope 限制仍明确报告；`SourceTask` 只有在存在来源匹配的 qualified `IBPFamilyProjection` 时才通过公共结构门，之后仍必须满足 Kira 自己的二次传播子等限制。当前 direct-family 原生接口保留完整符号尺度、二次型与正有理整体因子还原；执行器依据真实退出状态、当前结构化输出、target/master coverage 和精确系数接受结果，不依赖日志中的 FireFly 文案。新的共享目录与进程生命周期仍须真实 Kira 验收，见 PLAN。若原始计算／解析失败后清理也失败，返回的 `Failure` 同时保留原始失败与 `CleanupFailure`／未清理路径；general-polynomial/eikonal family 不通过扩张这个 renderer 来处理，而走下一节的 NeatIBP 方程链。

### 6.10 NeatIBP→Kira user-defined-system 接口

[Backends/IBP/NeatIBP.wl](Kernel/Backends/IBP/NeatIBP.wl) 提供 `CompileNeatIBPReductionJob` 与 `RunNeatIBPReduction`。输入必须先是合法 `IBPReductionProblemIR` 或 `IBPFamilyProjectionIR`；adapter 不读取 `IntegralTaskIR` 来猜 family。`QualifyNeatIBPIBPInput` 要求 propagator 数等于 `L(L+1)/2+LE` 的完整 scalar-product 坐标、propagators 为精确多项式、外动量已独立化、boundary 与 transform evidence 已 qualified，并把 physical `Cut -> 1` 与 NeatIBP spanning cuts 严格分开。Compile 一次完成 qualification、alias 以及 `kinematics.txt`／`targetIntegrals.txt`／`config.txt` 的渲染，job 保存 `Backend`、`Qualification`、`AliasData`、`Files`；Run 直接消费，不重新生成这些内容。NeatIBP 使用自己的形式维数 `d` 生成方程；源任务的 Dimension 不作为有限域运动学采样变量，exact reduction 解析回 EFTrix 后才把 `d` 替换回 problem Dimension。

NeatIBP 后端的已验证版本基线为 commit `ac1c6c74e64b2a104124d8c7d37f7a9afa388f63`（上游 v1.1.0.6），配合 SpaSM commit `59135cc0e65e75f6a01520681f3887b9cf6cae51`、Singular `Release-4-4-1p5` 与 Kira 3.1／external FireFly。NeatIBP 1.1.0.6 要求 `MathKernelLimit >= 2`，EFTrix backend 因此要求显式至少 2；adapter 不默认启用额外并行或 spanning-cut 策略。

adapter 在编译时渲染 `kinematics.txt`、`targetIntegrals.txt`、`config.txt`，运行时写入本次独占子目录，调用 NeatIBP 官方 Kira interface 产生 user-defined equations，再由现有 Kira 3.1／FireFly 解方程；Kira 不需要重新解析原始 linear/eikonal propagator。当前锁定的 SparseRREF LibraryLink 对 SpaSM 符号存在先加载依赖，因此 `SpaSMLibrary` 必须指向实际锁定的 `libspasm.so`，`RunNeatIBPReduction` 对主 `run.sh` 与后续独立 `CheckIBP.wl` 两个 child process 都用 `/usr/bin/env LD_PRELOAD=<SpaSMLibrary>` 做**仅该子进程**的预载；不修改调用者环境、shell profile、`init.m` 或系统库路径。运行成功后还单独调用上游 `CheckIBP.wl`，只有出现 `All targets are reduced to MIs.` 才解析结果。结果复用 `IBPReductionResultIR`，master 与 reduction coefficient 严格解析回原 family／parameter／Dimension；一次 nonzero massless bubble 验收精确复现 `I(1,2)=(-1+2 eps)/s I(1,1)`。

当前工作树中的 NeatIBP 执行路径使用 `executionWithOwnedWorkspace`；`JobDirectory` 是已存在、可供并发调用共享的父目录，每次运行分配唯一 `eftrix-neatibp-*` 子目录。输入、NeatIBP／Singular／Kira／FireFly 输出（包括 `KiraIO/results/kira.db`）都由该子目录承载；成功、失败和中止时只清理本次子目录，保留父目录。写入、关闭、启动、读取和退出状态由 Execution 统一处理；清理失败返回 `BackendResultCleanupFailed` 并保留计算结果或原始失败，中止清理失败返回 `BackendAbortCleanupFailed`。该候选尚待真实 NeatIBP reduction 与后代进程中止验收，见 PLAN。当前 Execution 不能保证脱离进程组后代的清理：有限 Linux 注入中 `setsid` 后代在超时和 consumer 失败后存活；这不是原生 NeatIBP 故障复现，也不能由直接 shell 退出推断完整清理。这条链只完成 IBP reduction，不计算 master integral，也不把 spanning cuts 解释成物理 cut。

### 6.12 一圈 Euler 型解析积分与精确边界组件

[Integration/Evaluators/OneLoopEuler.wl](Kernel/Integration/Evaluators/OneLoopEuler.wl) 的 `EvaluateOneLoopEulerIntegral[problem, integral, requirements]` 消费当前 `IBPReductionProblemIR` 与明确的 `IBPIntegralIR`；它不选择 master basis，不调用 reduction，也不按模型、图号或 family 名称选答案。公共 family/source-evidence 检查仍必须通过；目前只处理一个完整 virtual loop、一个或两个正整数指标的二次传播子、无 numerator、无 physical cut、统一 `+i0` 且外动量已独立化的情况。二次型正规化复用现有 IBP parser，完整保留正有理整体因子及 loop 系数所导致的质量／shift 变化。

算法从正规化分母构造 Feynman 参数多项式。对显式 `a((l+q)^2-m^2)` 先复用当前 rank-one 二次型重建；若 family 来自 `IBPFamilyProjection`、外动量 scalar products 已经代入一般多项式坐标，则按 `l^2` 与 `l.e_i` 的精确系数、问题中的 `ScalarProducts` 规则和正有理整体因子重新恢复 shift 与质量，并验证重建残差严格为零。单分母要求正质量平方；双分母要求精确分解为 `F(x)=C x^u (1-x)^v`，其中 `C>0`，质量平方非负。非此形状、未决分支、eikonal、混合 pole 或 cut 返回明确失败。令 `A=a+b`、`lambda=D/2-A`，则 Schwinger 积分提供 `Gamma[-lambda]`，参数积分提供 `Beta[a+u lambda,b+v lambda]`；指数与分母正规化因子共同给出完整系数。Euler 恒等式及最初收敛条件依据 NIST DLMF §5.12.1，结果同时携带 `Re[D]>0`、`Re[-lambda]>0` 及两个 Euler 参数实部为正的域，再说明维数的亚纯延拓与正尺度主支。这里的直接规则只是解析边界组件，不代替更广主积分算法。

`requirements` 必须且只包含 `Normalization` 和 `KinematicAssumptions`。前者明确选择 `MinkowskiDMeasure`（`d^D l`）或 `MinkowskiIPiNormalized`（`d^D l/(i Pi^(D/2))`）；采用 `q^2-m^2+i0` 的 Minkowski 约定，不暗含 `(2 Pi)^(-D)`。后者只声明运动学条件，不能用维数特例消除 regulator。`NumericRules` 不被用作物理尺度替换。

当前 `FamilyIntegralEvaluationIR` 保留 `ProblemID`、本次问题的内容签名、`Integral`、精确 `Expression`、`Normalization`、运动学条件、收敛域与分支/延拓。Euler 的尺度幂和系数由实际积分得到，构造使用的参数多项式与推导树不进入完成结果。`ValidateFamilyIntegralEvaluationIR` 只检查当前解析结果契约，不重新求值。此类型不带 Bare 完成标签；§6.14 才按实际 master 身份、问题内容与 `FamilyMeasure` 代回源组合。

[Integration/Evaluators/OneLoopNullScale.wl](Kernel/Integration/Evaluators/OneLoopNullScale.wl) 另提供 `EvaluateOneLoopNullScaleIntegral[task]`，它消费**原 `IntegralTaskIR`** 而不是制造一个 IBP family。当前窄 scope 要求恰有一个 full-dimensional virtual loop、没有剩余 phase-space coordinate，且完整 loop kernel 可精确因子化为一个 unit-power massless quadratic propagator `(l^2±i0)^(-1)` 乘只依赖**单个** null 外方向 scalar product `e·l` 的有理函数；cut/support/regulator/measurement/source-routing 语义都必须对 loop 独立。算法先用当前 scalar-product parser 重建这一结构并证明 `e^2=0`，再用两个连续恒等式：Lorentz boost 可以重标度唯一的 null 外方向而不改变积分，因此积分后的 null-scale 导数为零；full-dimensional loop dilation IBP 则给出 `(D-2) I` 加同一个 null-scale 导数。于是 `(D-2)I=0`，并由 dimensional regularization 的亚纯延拓得到 `I=0`。成功结果仍是 `BareIntegralEvaluationIR`；其 Sources 只记录当前输入 ID 与内容签名，最终 assembly 与控制端源对象核对覆盖，validator 不重新执行 null-scale 求值。这个入口不是 `IBPFamilyProjection`、不选 master，也不能外推到两个独立外方向、非 null 外向量、非 unit massless quadratic propagator、剩余 cut/phase-space 或未证明 boundary 的一般 eikonal 积分。

### 6.12a 显式零平面上的齐次缩放约化

`EvaluateNullPlaneScalingIntegral[task]` 位于 `Integration/Evaluators/NullPlaneScaling.wl`，并进入显式 `RunIntegralPipeline` 类型契约。它是完整 source task 的缩放恒等式约化，不制造 IBP family，也不是按 VV 标签断言无尺度。返回 `BareIntegralEvaluationIR`；source 对应关系在本次装配中核对，结果 validator 不重新执行求值。

已提交 scope 要求任意正数目的 full-dimensional virtual loops，所有 support／regulator／measurement 语义对这些 loops 独立，无残留 phase-space 或 declared subintegral，并且全部外投影落在两条显式、实、非退化且各自为 null 的 `IRLightConeDirection` 上。维数必须是未固定的符号。对全部 scalar polynomials 的每个单项式建立线性齐次约束，解共同 dilation/boost 生成元 `(a,b)`，要求 `a != 0` 并正规化为 1；不是预选方向或套用特定积分公式。`l_i.l_j` 权重为 `2a`，两个外投影为 `a+b`、`a-b`，每个 loop 的测度权重为 `D a`。全部 denominator 和完整 numerator 的 Euler 残差都必须精确为零。

当前 `IntegralScaling.wl` 的受检 spectator 扩展使用独立的 `nullPlaneScalingSourceContext`，允许剩余 `Positive`、一维 `Plus` 坐标及 `Full`、`D-2` 维 `Transverse` 坐标，但必须从原 task 证明表达式精确因子化，且完整 virtual kernel 不含任何这些 spectator variables。所有 virtual variables 仍须为同一 `D` 维全空间动量；declared subintegrals 和未声明 dummy momentum 仍被拒绝。原 measure、support、cut、regulator、measurement、source routing，以及 spectator 域、on-shell chart、constraint、参数、展开和 region 数学语义都必须对 virtual loops 独立。坐标编码后的 scalar kernel 和 denominator polynomials 必须完全不含原 active loop momenta；隐藏在 `IRScalar` 等系数节点中的残留动量返回 `IncompleteNullPlaneScalingCoordinates`，不能被 Euler 算法当成零权重常数。这些条件由 evaluator 在构造当场证明；最终 evaluation 只带当前输入的内容关联和解析结果，结构 validator 不重建来源树或重跑缩放证明。该扩展已在此严格分离范围内通过数学拒绝条件、有限处方重构和真实 RV 输入验证；`loopScalarFullVirtualFamilyContext`、IBP projection 和严格单圈 null-scale 的输入范围保持不变。

正缩放保持整个积分域和每个 boundary-value pole 的符号。处方分母不会进入普通有理约分；相反处方的重合 proportional poles 被拒绝，不用缩放规则给 pinch 赋值。若核的权重为 `w`，则完整原积分满足 `(L D+w) I=0`；generic dimensional regularization 下无尺度积分的亚纯零延拓给出结果，不在 `L D+w=0` 的整数维数先做除法。有 phase-space spectators 时只变换 virtual loops，保持 spectator 坐标和域不动；没有先求值 spectator 积分、交换积分次序或把两个分别发散的积分相乘。这个论证不是普通绝对收敛积分，也不是先删 `i0` 的部分分式。数学依据为 R. N. Lee, *LiteRed 1.4*, arXiv:1310.1145 §3 的线性 loop 变换与无尺度判据；这里对源声明的 null plane 直接生成并重构证书，没有调用 LiteRed 或复制其归约引擎。

不能建立非平凡生成元、存在质量/外部尺度破坏齐次性、核不在当前有理 scope、virtual kernel 耦合 spectator 或源语义依赖 loop 时明确失败。该能力不会放宽 `IBPProjectionPrescriptionUnsafeDenominatorRelation` 检查；适合既有 IBP family 的任务继续交给第三方后端。full-virtual 和上述受检 spectator 扩展均已进入本地基线；有限尺度证明不表示全部 RV 为零，也不表示 RR／RV 或完整请求解析闭合，剩余工作以 PLAN 为准。

### 6.14 reduction masters、解析边界与源归一化的合法衔接

[Integration/IBP/SourceEvaluation.wl](Kernel/Integration/IBP/SourceEvaluation.wl) 提供 `AssembleIBPSourceEvaluation[projection, reductionResults, evaluations]`。projection 的每个问题必须恰好有一个 reduction，ID 与完整问题的内容签名必须匹配；无 master 的结果同样检查。所有 targets 必须由规则覆盖或本身为已声明 master，规则 RHS 只能含该结果的 masters。每个实际 master 恰好对应一个 `FamilyIntegralEvaluationIR`，并匹配问题内容、积分幂次与 `FamilyMeasure`，防止同 ID 的不同被积核混用。结果仅保存 `SourceIntegratedExpression` 与去重后的 `AnalyticDomain`；尺度系数报表、归一化镜像和来源树不保留。缺失、重复、处方/内容不匹配、错误测度或未闭合 RHS 均返回 Failure。当前待验收表示的真实多图验收见 PLAN。

当前 family integral convention 固定为裸 `MinkowskiDMeasure`。projection 已把源任务 `Measure` 作为完整表达式的一部分精确吸收到外部因子／积分系数，因此 master 解析值只替换对应 family integral，`AssembleIBPSourceEvaluation` 明确禁止再次乘 `SourceMeasureWitness`。入口先将各 problem 的 reduction rules 一起作用于 projection 的全局 `IntegralCombination`，再代入全部 master 解析值；成功结果 `IBPSourceEvaluationIR` 只保存乘回 projection `ExternalFactor` 的 `SourceIntegratedExpression` 与去重后的 `AnalyticDomain`；完整 reduction 和 master 输入在当场匹配与闭合证明后消费。若所有 reductions 都 `Masters -> {}`，则只允许空 evaluations；只要所有 subfamily targets 精确闭合且 substitution 后没有任何 `IBPIntegralIR`，同一入口可形成 master-free 的解析闭合，而不会伪造不存在的 boundary constant。完整 substitution 与 closure 只在 `AssembleIBPSourceEvaluation` 构造时执行；`ValidateIBPSourceEvaluationIR` 后续只检查当前两个字段、解析域条目结构与无残留积分，不再次调用 assembler 或重建已经完成的 substitution。

### 6.18 显式约化流水线与数学内核所有权

[Integration/Pipeline.wl](Kernel/Integration/Pipeline.wl) 提供数学开发接口 `RunIntegralPipeline[input, steps, context]`，第三参数是可省略的原始请求上下文，在入口准备一次；每一步声明为 `IntegralPipelineStep[operation, arguments]`，`arguments` 不包含上一阶段对象。入口先检查**整条**输入／输出 head 与参数数量，再按顺序执行。操作覆盖正相空间参数化、耦合横向表示、Fourier、radial、scalar-support、IBP、零变量／齐次零求值，以及当前支持的光锥标量化、虚圈积分和实发射积分。用户的物理计算入口不要求编写这些步骤；生产路径由 Integration 从数学输入建立内部步骤并复用同一执行契约。这些操作不包含正则化参数的极限或展开。

```wl
projection = RunIntegralPipeline[task, {
  IntegralPipelineStep[BuildIBPFamilyProjection, {}]
}];
```

成功直接返回实际的最终 IR，不添加“积分全部完成”包装。首次运行失败返回 `IntegralPipelineStageFailed`，保留 `Cause`、`StepIndex`、`Operation`、`LastValidResult`、`ExecutedOperations`；类型／数量不匹配在执行前失败。不会过滤失败项、调用任意 callback、尝试替代路线、运行后端或写入缓存。IBP projection 之后的后端 qualification／执行和 master 求值／回装仍显式使用 §6.8–6.14 的各自契约。

数学内核有固定所有权：`Integrals/PolynomialCoordinates.wl` 与 `IBP/FamilyCoordinates.wl` 处理精确坐标代数；`Integrals/HomogeneousScaling.wl` 处理完整积分域上的齐次缩放；`Integrals/LoopScalarization.wl` 处理虚圈核的标量化。对应 Reduction 文件负责源、正则化定义、变量、测度和证据回装。正则化参数展开不属于这些数学任务。

为避免把当前一圈成功链误写成未来的 route registry，现有约化按**实际数学对象与证明义务**分类如下。类别不是互斥的物理过程标签：同一个 contribution 可以连续使用多类能力；某一类失败只说明该数学前提未证明，不授权按图号、圈数或 Example 名切换预存路线。

| 类别 | 当前数学所有者 | 已实现前提／操作 | 二圈复用边界 |
| --- | --- | --- | --- |
| A. 精确坐标代数 | `Integrals/PolynomialCoordinates.wl`、`FamilyCoordinates.wl` | exact affine reconstruction、线性依赖、可逆坐标映射、有限 Laurent monomial decomposition；full-virtual source scalarization 对 `L>=1` 构造完整 `L(L+1)/2+LE` loop-loop／loop-external 空间，以 `l_i^2`、`(l_i-l_j)^2`、`(l_i-p_a)^2` 做 exact-rank auxiliary closure；对相关 denominator 还可在显式 prescription signs 下证明非零常数 relation、递归做 exact partial fraction 并拆成独立 subfamilies。纯多项式层不自行解释积分域；处方分解只有 signed prescription residual 精确为零才成立。 | 可直接复用于多个 full-dimensional virtual loops，包括 `E=0` vacuum；mixed virtual／phase-space、declared subintegral spectator 化及请求级真实多圈来源覆盖仍需各自证明。 |
| B. Source integral 的解析零 | `Integrals/OneLoopNullScale.wl` | full-dimensional scaleless volume，或一个 massless quadratic propagator × 单 null external scalar-product rational kernel 的 Lorentz-null-rescaling＋loop-dilation 恒等式。 | 该定理本身是一圈结构；在二圈中只能把另一个 loop 当 spectator 后重新证明出同一完整子积分条件时使用，不能把一圈零直接外推为二圈零。 |
| C. 一圈 Euler 子积分 | `Integrals/OneLoopEuler.wl` | 一个 loop、一个或两个正指标 quadratic denominators、无 numerator/cut、统一 `+i0`，由 Gaussian/Schwinger 与 Euler 参数积分得到精确边界。 | 可作为重新满足条件的受检一圈子积分／master 定理；不是一般二圈 master 求值器，也不替代 IBP family 与 normalization 衔接。 |

`IR/IntegralEvaluations.wl` 定义不依赖物理目标的完整解析表达式检查和 `FamilyIntegralEvaluationIR` 契约。`IR/BareIntegralEvaluations.wl` 定义完整源贡献的 `BareIntegralEvaluationIR` 契约：检查 evaluation kind、exact expression、Bare regulator-retained 状态、`CalculationTarget` 以及非空且唯一的 `Sources` 关联。每条关联只含原 task 的 ID 与 SHA-256 内容签名，assembly 与当前输入逐一匹配并核对 target，不回传完整 task/identity 树；签名不代替数学证明。family 积分结果不能直接进入 Bare 装配；所有类型均在构造阶段完成数学准入和求值，后续结构 validator 不调用 evaluator，也不重建已经完成的科学计算。

### 6.19 完整积分域上的齐次缩放

新增数学所有者 `Mathematics/Integrals/HomogeneousScaling.wl` 和 source adapter `Integration/Reductions/DomainScaling.wl`。公开入口为 `EvaluateDomainScalingIntegral[task, action]`，action 必须明确指定下述一种线性变换：

- `Kind -> Dilation`：所有 full virtual momenta 同时缩放，Jacobian 为 `rho^(L D)`；只接受完整纯虚积分域。
- `Kind -> NullPlaneBoost, Basis -> basis`：全部真实 cut 的正 plus 坐标和全部 full virtual momenta 同时作同一 null-plane boost，横向坐标保持不变；虚积分 Jacobian 为 1，正 plus 坐标 Jacobian 由变量表计算。
- `Kind -> NullAnisotropicScaling, Basis -> basis, FixedDirection -> direction`：纯虚动量沿指定 null 方向的投影不变，共轭投影乘 `rho^2`，横向乘 `rho`。该作用是正 dilation 与 proper Lorentz boost 的组合，每个 full vector 的 Jacobian 为 `rho^D`。

当前工作树候选将原始任务边界与项级数学判定分开，真实请求的剩余验收见 [PLAN.md](PLAN.md)。`domainScalingPrepareSource` 按源准备变量、维数、假设与 regulator；每个唯一 action 构造一次 `DomainScalingActionContext`，同一基的 null Gram 资格证明共享，chart 覆盖与 support 不在逐项循环中重建。`domainScalingTermAdmission` 只接受已准备的 action context，没有原始 source/action 重建入口；逐项仍检查完整处方相容性、齐次阶及 regulator 对 scaling character 的非平凡仿射依赖；成功的逐项证明只累计是否需要移除不变边界，不保留随项数增长的权重、参数或 character 记录。

数学层先在因式形式上递归证明整个核的齐次性。只有尚未获准的外层可交换加法分支才作一次局部分配；分母、Fourier 函数及向量参数保持不透明。独立多项式重构按选定的一个位置编码，其余加法因子（包括与被选因子完全相同的其他 occurrence）作为不透明共同因子，证明本身不触发全乘积展开。不同 action 可证明不同加法分支，但所有分支都必须成功；未解决的分支或真实错误立即传播。高度混合且不能共享齐次作用的输入仍可能需要组合数量的分支，该方法不承诺任意核的多项式复杂度。

单个 action 与 action 列表使用同一源级路径，结果为 `LinearityOfDomainScaling`。源完成准入后只保留唯一 scaling characters、来源绑定、目标和一次合并的解析上下文；公共 Mellin 原函数与分界点独立性证明每个源执行一次，最终 Bare 对象也只装配一次。后续结构检查不重新执行缩放求值。

只有当前请求中已有 regulator 对缩放特征提供非零仿射依赖时，才使用完整 scaling orbit 的 Mellin 端点局部亚纯延拓。正半轴在任意正分界点分成两段，分别从各自收敛半平面求原函数、延拓并求和；程序验证原函数导数和分界点独立性。不声称两个端点有共同普通收敛域，不形成 `0 × 未求值主积分`，也不通过给有限区间补一个无穷尾部来强行齐次化。该 convention 与已有 scalar-moment endpoint-local 延拓一致。

普通 virtual pole 检查按实际可同时相乘的因子判断，不把不同加法项的 poles 当成乘积。重合、相反处方的虚分母失败，包括相差正 spectator 因子的情形。原有因果边界值定义仍是输入前提；本检查不是一般 Landau singularity 求解器。

若 anisotropic action 保持一个完整 eikonal 方向不变，则可把该方向每个分母的已声明 signed boundary width 保持为严格正有限值。`BoundaryWidthWeight`、有限分母和倒数均显式重构并重新验证 weight。先在这些有限宽度下证明积分恒等式，再执行宽度趋零的极限；不能对零累计动量单独赋值，也不能以删除 i0 的普通有理运算替代该步骤。

本方法保持 bare source 的归一化、测度、rapidity、recoil 和 graph weights 各出现一次。对于 Bare 目标，积分完成后直接保留一般 regulator 下的亚纯表达式，不执行 regulator limit 或 Laurent 展开。它不能外推为非齐次测量、不同 rapidity scheme 或未声明 `n_f` 的结果，也不能代替独立 Ward、规范不变性或正定性检验。

Physics 的公共半无限 Wilson 线入口要求同时声明路径 `Future`/`Past` 和是否取伴随，再由统一构造器生成所有重数的 coupling、i0 和 generator 顺序。仅给出 pole/coupling 符号而省略字序的入口不再公开；内部 emission helper 也不猜默认字序。OPMC 的 DIS soft 组合按先入射 n、后出射 nbar 的 transporter 构造，在共同有限端点的规范变换相消；collinear `bar[xi]` 对应相反端点方向。这个源定义修正不应被解释成图级负号补丁，也不授权复用早先源定义的积分结论。

### 6.20 cut 贡献：指数快度正则化与 reverse unitarity

指数快度处方由 Physics 中 `SCETIIExponentialRapidityShift` 和源的复时空位移声明。`n.nbar` 的归一化从 light-cone basis 读取；在 EEC 例子中，`y=b_perp+i tau(n+nbar)` 产生 `exp[-tau sum(kplus+kminus)]`。它不改变 cut support，不给 purely virtual edge 添加真实能量权重，也不与 Becher–Bell 因子同时使用。Bare 计算始终把有限正 `tau` 当作正则化参数保留到所有积分完成；小 `tau` 操作属于 Bare 之后的表达式展开阶段。

**当前状态：已确认未实现。** 含 cut 粒子的任务没有积分路径；此前的逐源链（正光锥 chart、单横向 Fourier／Bessel、`t=r^2` 径向 Hankel、单标量 endpoint 标准化与端点收敛证书、scalar moments、单实／双实 Laplace、两体角积分与 unit-endpoint 分解、null-eikonal 虚圈 Euler）连同其 IR、公开入口与报告格式已删除。这类任务在准入时明确返回 `IntegrationMethodUnavailable`，不置零。

端点发散不设专门路由。替代方案是通用的 reverse unitarity＋IBP：测量只经已声明的 cut 动量线性组合（EEC 为总 cut 动量 `K`）进入时插入 `delta^D(K-sum k)`，`delta^+(k^2)` 改为 Kira cut propagator、eikonal 分母改为线性 propagator；全部源先映射到公共 family 并精确合并同类项，再交给 Kira；逐源的伪端点发散成为合并后系数中的有理极点并在代数上抵消。master 的 `x` 微分方程由 Kira 导出、交 Libra 求解，外层 `K` 积分按 master 而不是按源执行一次。数学契约、准入条件与实施顺序只维护在 [PLAN.md](PLAN.md)，实现并验收前不在本文描述为当前能力。

Bare 计算路径本身只负责当前积分及其证明；正则化参数的极限、Laurent／渐近展开不重新进入 Bare 请求、积分任务或完整性判据。EFTrix 的生产链在完整 `BareMatrixElementIR` 处结束；之后的 regulator／Laurent／渐近 expression expansion 由调用者自行处理，不再由框架维护展开请求、展开 IR 或 Series 调度。另有一个完全独立的 `PrincipalPart[expression,variable]` 数学 primitive，只对已经得到的有限 Laurent expression 做负幂投影；它不属于 Bare、operator-mixing 或 renormalization 流水线。一般 Laurent／Taylor／asymptotic／transseries 展开均由调用者侧工具负责，不在当前 EFTrix 生产接口内。

### 生图阶段的独立交付

当前待验收候选由 `Calculation/Graphs/Generation.wl` 的 `GenerateMatrixElementGraphs[declaration,qgraf,"BornReference"->bornGraphResult]` 负责物理声明编译、QGRAF 执行／解析、前向图和物理 CutGraph 物化。需要分类时，调用者先为同一物理通道显式生成 Born 图阶段结果，再传入当前请求；不从圈阶、图数或 cut 粒子数推断 Born，零粒子 Born 合法。整 cut 的 Born-relative R/V、RR/RV/VV 分类在图阶段完成，写入 `Classification` 并传给组装。`IR/GraphGenerationResults.wl` 定义 `GraphGenerationResult`，包含 compiled problem、measurement、cut-state kinematics、cut scheme、前向图、物理 cut 图、分类及当前加载框架源码内容签名。problem 内的规则、源算符、请求与快度定义是后继的权威输入；不额外保存 declaration、QGRAF records、job、backend 路径或调度状态。已有图自身的领域定义与 provenance 保留，报告只显示实际图／cut 的物理内容。

`IO/StageResults.wl` 负责两个阶段共用的文件机制；`IO/GraphGenerationResults.wl` 提供 `WriteGraphGenerationResult[path,result]` 和 `ReadGraphGenerationResult[path]`。保存格式为含 payload 字节与内容摘要的 WXF envelope；读取先保持表达式，核对容器／内容和源码身份，拒绝带外部活动符号定义的输入，释放后还检查数学数据未改变。该格式仅供显式选定的本框架阶段产物交接，不是通用代码加载接口。写入使用目标目录下本次独占临时文件后改名，拒绝覆盖已有文件，失败与中止清理本次临时文件。没有默认文件名、隐式恢复、旧格式分支或科学缓存。读取与结构校验不重新编译、生图或组装。

`Presentation/GraphGenerationReports.wl` 的 `WriteGraphGenerationReport[path,result]` 只消费已有产物，输出独立 HTML，内含生成条件、逐图 cut 分类和编号拓扑表。场符号与名称从模型声明读取，在报告前部集中列出一次。顶点表展示局部顶点号、插入／相互作用类型及带编号的各条腿；传播子表以 `(vertex, leg)` 指定两个端点，并链接到对应腿。两端的场分别读取原边的显式 SourceField／TargetField，核对其与顶点场多重集一致，保证自环、ghost／antighost 和重边的端点可区分。编号仅用于已有拓扑的展示，不执行源发射分配。当前报告不绘图，不包含布局、传播线生成或 SVG 实现。独立绘图工具及其产物交接接口尚未实现，见 PLAN；报告只应展示该工具环节实际提供的图像。对称因子简写为 S；拓扑 cycle rank 不进入报告。报告仅投影物理标签与可读表行编号，不输出内部函数、IR 头、source IDs、job、模型配置后缀、对称性／EFT 缩放为零的行、原始后端文本或程序树；字符串经 HTML 转义。普通生图对象显示同样只给可读阶段摘要。报告与机器产物分别请求，不因显示生成任何文件。

当前待验收的组装交接候选由 `IR/BareIntegralAssemblyResults.wl` 定义 `BareIntegralAssemblyResult`，由 `Calculation/Bare/AssemblyResults.wl` 在完整 source 队列成功关闭后构造。它保存一份 `IntegralTasks`、原样明确的 `IntegrationContext`、请求摘要、逐图紧凑拓扑、逐 cut 的积分编号对应及紧凑 `Classification`；普通对象不保存 compiled problem、规则库、source/phase-space 中间树或调度状态。`BuildBareIntegralSources` 使用生图结果中已有的 cuts 组装被积函数，并复制必要的 `Presentation` 声明。它不重新生图或构造 cut。所有生成图均列入摘要，没有 cut 的图不被隐去。每个已构造 cut 必须有完整 task 列表，任务身份不重复，problem/cut binding 与 metadata 在生产交接当场核对；读取验证结构与对应关系，不重建物理图。源码签名与内部 cut 对应签名只用于机器校验，报告不显示它们。显式 `RetainCutGraphs` 仍可为已有积分 ledger 保留 cuts，不是报告的必要条件。

`BuildBareIntegralSources[graphs,context,options]` 返回该阶段对象；`context` 显式携带后继需要的几何和参数定义，可以是无需附加定义时的空 Association，不是算法选择。`WriteBareIntegralAssemblyResult[path,result]`／`ReadBareIntegralAssemblyResult[path]` 使用共享文件契约。`BareIntegralAssemblyTasks[result]` 只读当前任务集合，供数学开发接口使用；`EvaluateBareIntegralCollection[result]` 消费现有 tasks/context，由数学准入与集合执行继续到完整 integrated Bare，不重编译、生图或组装。请求数学上下文在下一次求值边界准备一次，报告／读写不调用准备或求值器。空组装集合可以记录“没有形成待积分贡献”，不推导物理零；完整 Bare 仍要求非空来源。

当前待验收的独立约化候选由 `IR/BareIntegralReductionResults.wl` 定义 `BareIntegralReductionResult`，`Calculation/Bare/ReductionResults.wl` 提供 `ReduceBareIntegralCollection[assemblyOrReduction]`。同一数学模块索引和集合调度器接受明确的结果目标：完整求值继续到 `BareIntegralEvaluationIR`，独立阶段在模块实际返回解析值或余项时构造 `IntegralReductionOutcome`。表示适配器仍完成所需的数学表示转换；共同求和仍在来源枚举、全部准入和本组准备均关闭后执行。准备阶段已完成的转换也可交付实际余项；其后所需的共同求和在下一次显式请求中重新根据实际表示准入。不适用可留下合法原积分，实际证明／执行错误不会被改成余项或零。

约化产物保存 `SourceSignature`、`ProblemSignature`、`Request`、`SourceBindings`、`CalculationTarget`、`IntegrationContext`、`Presentation` 和 `Outcomes`。每个 outcome 携带来源绑定、目标、解析上下文，以及完整值或真实余项；不保存图／cut、原任务树、执行计划或 worker 状态。`BareIntegralReductionOutcomes` 只读已有结果；再次 `ReduceBareIntegralCollection` 仅推进余项，`EvaluateBareIntegralCollection[reduction]` 继续余项到完整 Bare 数学核心。

`Calculation/Bare/MatrixElementResults.wl` 的 `AssembleBareMatrixElementResult[reduction]` 仅接受全 Value，在当前覆盖与目标检查后求和一次。它从同一产物提取展示上下文，返回 `BareMatrixElementResult`，不接受任意数学结果与任意题目的外部拼装。包装 `data` 恰有 `SourceSignature`、`MatrixElement`（原四字段 `BareMatrixElementIR`）和 `ReportContext`。后者保存 `LoopOrder`、`EFTPower`、Model/Source/Parameters/Symbols `Presentation`、`IntegralCount` 及按最小原积分编号排序的 `IntegralGroups`；组编号必须精确覆盖 `Range[IntegralCount]`。包装不保留任务、Outcomes、来源 ID、各组表达式副本或求值树。`IR/BareMatrixElementResults.wl` 只校验当前源码、数学核心结构和报告上下文；`IO/BareMatrixElementResults.wl` 实现相同显式文件契约。`BareMatrixElementValue` 读取数学核心，`MathematicalExpressionView` 读取其中的表达式，均不重新求和。

`WriteBareIntegralReductionResult`／`ReadBareIntegralReductionResult` 使用相同显式路径和当前源码文件契约；校验只读结构、来源覆盖与解析语义。`WriteBareIntegralReductionReport` 只输出英文输入积分及其解析值／真实余项；`InputReport` 显式指定上游报告，积分编号链接到对应锚点；多来源结果按积分之和展示，不把共同相消写成逐项为零。图、cut 和 Born-relative 分类留在上游阶段，公共物理定义与框架 BranchConventions 说明段落不重复输出，解析语义保留在机器对象中。四个阶段的 `Write*Report` 都接受 `OverviewReport` 链接总报告。`WriteBareMatrixElementReport[path,result,"InputReport"->reductionLink,"OverviewReport"->summaryLink]` 输出精确公式和组成关系，SourceContract 的 `Presentation.TeX` 提供物理量基础符号，通用报告按明确 `LoopOrder` 添加 `(L)` 上标。`WriteCalculationReport[path,stageObject,"StageReports"->{<|"Title"->...,"URL"->...|>,...}]` 从任一已完成阶段生成单请求入口，只有 Bare 阶段展示最终公式；其余阶段展示题目和显式导航。它不读取链接文件、不混算其他请求、不提供多阶汇总或物理检验结果接口。报告不显示内部模块名，不调用准入或 evaluator。更广真实输入、多 worker 与高阶数学表示的剩余验收见 PLAN。

`Presentation/MathematicalNotation.wl` 收集模型、源算符、参数／向量与空间的 `Presentation`，并提供公共 TeX 语法；标量参数／向量的展示声明含 `TeX` 与 `Name`，空间可通过 `Symbols` 中的 `Expression`／`TeX`／`Name` 记录声明维数、色因子和基向量记号。字段声明归物理模型所有；可选的 LineStyle 声明支持 Solid、Dashed、Dotted、Wavy、Curly；ArrowAtField 声明箭头进入该场端点（Into）、离开该场端点（OutOf）或无箭头（None）。这些是模型展示元数据，当前报告不据此绘图；未来独立绘图工具的适配应使用边的显式 SourceField／TargetField 对应关系。具体例子的标题、物理问题介绍与专有定义由 Example 的声明提供，图／积分的局部动量记号由报告分配。通用报告只排版这些声明，并从已有对象投影阶段数据和公共约定，不额外拼接案例说明或无信息量的模板文字；英文标题、标签和独立表项统一使用句首大写。组装产物保存紧凑展示声明，不携带整套模型。公共参数、假设与几何约定集中显示一次；TeX 仅采用明确定义的数学语义，传播子和线性分母的幂及边界宽度保持原意。

`Presentation/IntegralAssemblyReports.wl` 的 `WriteBareIntegralAssemblyReport[path,result]` 只消费该对象，输出本地可打开的 HTML，由固定 MathJax 3.2.2 CDN 渲染 LaTeX：逐图与 cut 拓扑表、Born-relative 分类、完整待积分公式、坐标域、参数域／假设、测度、支撑、测量与 regulator 因子、极点及几何约定。每项公式的局部动量记号按实际对象分配，不暴露内部身份；已声明的 Name/TeX 从模型和 Example 的 `Presentation` 读取，通用报告不维护过程专用替换表。场名称在前部符号表中集中声明，逐项只显示场符号；传播子和顶点采用与生图报告一致的局部编号，以顶点对表示连接，不用 From/To 暗示流向。数学表达式已经包含测度／support／regulator／measurement；说明表不再次相乘。渲染仅转换已定义的数学语法，未知张量角色、嵌套测度或表达式语义明确失败且不写报告，不把原始程序表达式作为后备。真实模型与更广数学记号的待验收范围见 PLAN。

本边界的实现和程序验证不等于物理检验；真实更广输入、并行和后继阶段产物的剩余范围以 PLAN 为准。多积分内部续跑不属于这一契约。

### 6.21 完整 integrated bare matrix element 边界

`Integration/Reductions/ZeroVariable.wl` 提供 `EvaluateZeroVariableIntegral`；`Calculation/Bare/Assembly.wl` 单独负责 `AssembleBareMatrixElement[tasks,evaluations]` 与最终 Bare 边界。前者只处理没有积分变量、未解分布、support 或 cut 的明确标量任务，并原样返回 exact scalar bare contribution，不执行任何 regulator expansion。后者消费明确的完整 source-task 列表和对应解析结果。终端收集调用 `bareSourceCollectionData` 校验输入并建立内容绑定，再由 `bareEvaluationValidationData` 校验当前解析结果，供 matrix assembly 与可选 ledger 复用。task 构造、积分流水线和队列仍各自执行必要的边界检查，终端再检查 Bare 来源去重、覆盖、共同目标与内容签名；不得称为全链仅校验一次。独立约化阶段的全 Value 可通过上一节的 `AssembleBareMatrixElementResult` 进入同一数学装配。终端边界要求 identity 不重不漏、完整源内容完全一致、全部积分已完成、所有结果都明确保留 regulator 依赖，并要求属于同一源物理问题、同一微扰阶，且共同 `CalculationTarget` 为 `Bare`、`Renormalization -> None`。区域减除后的 source、未求值积分、截断级数、未执行极限或浮点生产系数不能通过该边界；数学核心始终为紧凑 `BareMatrixElementIR`。

这个边界不负责选择积分算法或猜测缺失图；它在终端 assembly 路径中检查所给任务集合与解析结果的完整对应。source task 与紧凑来源绑定只服务于本次调用，成功后不进入最终 Bare；evaluation 不保存 source chain 或推导 witness。终端 coverage/content matching 作为当前控制流中的检查，不形成额外 verification token；它按 source identity 排序比较输入内容签名与结果来源绑定，不为每个 source 线性搜索 evaluation 列表。该局部比较方式不消除上游队列自己的来源检查。当前工作树候选的 `BareMatrixElementIR["IntegratedBareMatrixElement",data]` 保留 `Expression`、`AnalyticContext`、`BareRegulatorStatus` 和 `CalculationTarget`。`AnalyticContext` 保存去重后的参数声明、参数定义、仍然适用的条件与分支约定；Laplace 路径保留横向平方距离的定义、正实距离分支和特殊函数延拓约定，初始收敛带不冒充延拓后的物理参数域。assembly 合并同次已得的解析上下文，冲突的同名参数定义返回失败；不恢复 source tree。`ValidateBareMatrixElementIR` 仅检查当前终态结构和表达式中没有残留积分／级数／极限，不调用 assembly 或 evaluator。不同积分路径的真实输入交接验收仍见 [PLAN.md](PLAN.md)。

`Calculation/Bare/Requests.wl` 定义 `BuildBareIntegralSources[graphs,context]` 和 `CalculateBareMatrixElement[declaration,qgraf,context]`，负责请求选项、共享队列、源与数学工作的交接及终态返回。`graphs` 是已完成的 `GraphGenerationResult`，可来自本次生图或显式读取；`Sources.wl` 的 `barePrepareSourceRequest` 直接使用产物中的物理定义构造 cuts 与源上下文，不重编译模型、不运行 QGRAF；`bareSourceWork` 只执行 Prepare／Realization／Aggregate。数学准入及积分由 Integration 消费紧凑输入。`BuildBareIntegralSources` 请求完整未积分 source collection；完整 `CalculateBareMatrixElement` 先调用同一生图入口，再交给 source／integration 队列。当前工作树候选在图／cut 枚举后使用同一动态 scheduler：每个 cut 准备一次 routing、measurement、kinematics 与组装 context；完成后按游标生成最多一轮 worker 容量的 realization 描述，接收一个再生成下一个；可消费并释放中间对象的后继优先于未准备 cut，执行组装→regulator→phase-space 连续工作单元，及时释放 Bare 表示。单个 cut 的多个 realization 可以使用空闲 worker，不再由 cut 大小锁定一名 worker，也不嵌套启动 pool。当前未验收的传输收缩候选在 worker 内消费完整 OnShell，回传表达式、身份与必要来源信息；每个 worker/cut 在当前 source 驻留段首次发送固定上下文，后续用该 worker/cut 内的局部编号引用。worker 函数不捕获请求 shared；派发层按 Prepare／Realization／Aggregate 安装该阶段需要的上下文，相同阶段复用。进入 Admission／Integral 时释放物理 shared、cut 和 aggregation context，controller 同步清除该 worker 的局部编号映射；若随后恢复 source 工作，再按需安装。该交错生命周期和传输代价仍待真实多图请求验收，见 PLAN。controller 和 worker 对首次收到的显式数学描述使用完整表达式键索引，不逐个扫描既有上下文，也不把哈希碰撞当作数学相等；每个相容组只保存一份固定数据、约束变换证明及共同 provenance，逐项保留表达式及覆盖身份，不保存完整 OnShell 列表。不同 worker 的局部编号不充当数学相容性证明。完整 cut 的 realization 全部接收并逐索引核对后，才发送紧凑分组执行最终精确求和、重新提取和式 poles 并构造 IntegralTaskIR；组及成员按原 realization 索引恢复确定顺序。部分组只是内部累积状态，不能成为积分任务。该候选的真实请求与峰值工作集验收见 PLAN。源上下文在需要的 worker 阶段按需安装，cut 完成后由下一 packet 携带释放指令移除，或在队列 cleanup 时清空。

组装返回上述 `BareIntegralAssemblyResult`，保留独立交接所需的任务、上下文与可读来源摘要。`"RetainCutGraphs"->True` 才额外保存 `CutGraphs`，不影响数学分组。QGRAF records、独立 forward graphs、组装与 phase-space 临时表示在消费后释放。失败诊断区分已枚举、已调度 realization 数、实际接收数、完成 cut 与未准备 cut，并提供 scheduler work index 到 cut/realization 的轻量对应；未确认工作不计作成功。`ParallelWorkers` 声明外层并发，`CliffordBackend` 仍显式选择，TFORM 线程由 backend 独立配置。该入口不选择积分路线或特定快度方案；模型处方来自 Physics。当前调度与生命周期已作有限 EEC 多图请求检查；其他输入、物理检验和高负载的剩余条件见 [PLAN.md](PLAN.md)。

`CalculateBareMatrixElement[declaration,qgraf,context]` 是当前未验收的完整请求入口候选：图／cut 枚举后，source 组装、数学准入与积分使用同一有界队列。每个完成 cut 的 task 立即登记共同 Bare target、problem、perturbative order 与一次计算的内容绑定，随后进入准入；独立积分准入成功即求值，不等待其余 cut。controller 的登记状态不保存 task 本体；派发前将 task 投影为数学输入，Admission packet 只携带该输入和必要数学上下文，消费后进入后续表示。终端复用登记绑定和同次解析结果进行完整 coverage/content matching 与装配，不重新构造 task、签名或求值。终端覆盖检查的 source 顺序由 cut 顺序恢复，内部调度索引只用于本次覆盖。此入口暂不提供 ledger；显式 task/ledger 工作仍由 collection 接口消费同次对象。

求和类必须先有完整成员信息。当前尚未生成／准入的 source 仍可能属于任一共同域，因此统一入口在全部 cut 已生成且全部 source 已准入后才封闭数学成员集合；这是真实的信息依赖，未用拓扑标签或暂时无新返回猜测组已完整。成员准入后立即派发其独立准备，不等待后续 source 枚举或准入；组内 `MembershipClosed` 与未完成准备数 `Remaining` 分别表达两个条件。只有成员集合封闭且全部成员准备成功，才发出一次完整组求和。准入时已产生完整 `SummationKey` 的空步骤输入直接登记为已准备成员；准备返回时核对来源绑定、成员身份和实际键；集合封闭后，某一组准备完即可求和，不等待其他组。新增数学链若不能在准备前证明组键，明确返回未准入，不能猜测分组。真实多组及串并行验收条件见 PLAN。

`Calculation/Bare/Evaluation.wl` 的 `EvaluateBareIntegralCollection[tasks,context]` 只管理 Bare 目标、当前输入校验、来源完整覆盖、结果装配和可选诊断。`context` 提供几何及参数定义，用户不提供算法名称、计划或路由回调。当前待验收候选由 `Integration/CollectionExecution.wl` 将紧凑数学输入逐项登记为 Admission 工作，与统一请求入口共用 `integralExecutionSourcePackets`、`integralExecutionAccept`、`integralExecutionSealSources` 状态转换和同一 worker 实现；`Integration/Admission.wl` 的 `integralAdmitSource` 在工作项内执行实际准入，返回本次待消费的表示和带类型的操作定义。collection 不在 controller 串行形成整批 prepared 对象；准入回包立即释放其输入并发出就绪的 Map／Prepare，后继进入同一消费式队列。ledger 入口共用此计算链，只在结果装配后消费同次来源和 evaluation。零变量准入保存已经转换并检查的 scalar 表达式，执行阶段直接装配；缩放检查完整核、域不变性和处方。坐标数只约束各操作的数学 arity。

自动规划明确区分“数学方法不适用”和“本次构造失败”。`Integration/Admission.wl` 的私有 `IntegralAdmissionNotApplicable` 只表示当前数学结构不在该方法已声明的适用域；只有这种结果可以继续检查下一种通用数学方法。参数不一致、声明／坐标重构失败、内部不变量破坏以及任何未知或新增 `Failure` 都立即传播，不得借换 evaluator 掩盖。缩放准入的逐项／逐动作选择同样在真实错误处立即停止；声明校验失败、假设矛盾与换元恒等式失败均原样返回。当前 DomainScaling 的适用域判据只引用数学结构、坐标、域、处方与 character，不读取 measurement、process、图号或案例名称；cut／loop 数只约束相应数学操作的 arity。

当前工作树的模块目录和作者接口仍有真实输入待验收范围，见 [PLAN.md](PLAN.md)。`Kernel/Integration/Reductions/` 只放已定义的数学模块 `.wl` 文件，每个文件包含该模块的数学实现和一个 `DefineIntegralReduction` 声明。声明／执行机制以及已有的框架适配器在目录外；全部模块使用简介、ClearAll、单个声明、数学实现的文件布局；公开独立入口位于 `Evaluators/DirectIntegrals.wl`，来源与结果装配位于 `ReductionExecution.wl`，共享表示 validator 位于 `Representations/`。作者说明见 [INTEGRAL_REDUCTIONS.md](INTEGRAL_REDUCTIONS.md)。加载器自动排序并加载该目录，把模块纳入 controller 与 worker 的完整源码身份；逐文件要求恰有一个声明，拒绝文件外及嵌套加载文件中的声明。声明失败即使被屏蔽消息或丢弃返回值也会保留；加载失败停止后续加载并撤销该文件收集的声明。全部数学定义及表示字段加载后再统一编译声明，编译失败回滚索引和上下文字段；加载未确认或编译失败时准入与求值均拒绝继续。文件顶层只定义自身拥有的数学符号与能力，不执行积分或修改其他模块、全局假设和调度状态；修改模块后启动新 kernel，不允许加载结束后追加仅 controller 可见的声明。这是可信源码的声明边界，不回滚任意 Wolfram 副作用。公共数学依赖归 Mathematics；模块不依赖 evaluator 私有实现。

普通模块声明数学适用域 `Domain` 和 `Prepare`／`Evaluate`，或受检的 `Rule`／`When`。`Input` 默认是完整源数学 `Association`，`Target` 默认是 `BareIntegralEvaluationIR`；内建与扩展模块省略使用缺省值的字段，由同一声明入口展开。已有数学表示可显式指定 `Input`，表示变换可指定其数学输出 `Target`。`Prepared` 是可选的准备结果 head 检查，作者也可以直接返回包含计算所需数学量的关联表。`Prepare[input,preparedContext]` 根据实际核、变量、域、假设、支撑与处方证明适用条件；合法不匹配返回 `IntegralReductionNotApplicable`，实际错误返回 `Failure`。`Evaluate[prepared]` 只执行该定理的解析计算，返回 `IntegralReductionValue[expression,analyticContextAdditions]` 或 `IntegralReductionRemainder[remainingIntegral,analyticContextAdditions]`。可选的解析语义增量只含 `Parameters`、`Definitions`、`Conditions`、`BranchConventions`；它与原解析上下文合并并检查冲突，不能覆盖来源或计算目标。值还必须通过最终解析表达式校验，返回裸数或 Completed 标签无效。框架自动装配来源绑定、目标与 Bare 状态，作者不填写这些记录。现有零变量与缩放模块均使用数学值接口。 对非 Bare 的表示目标，同一 `IntegralReductionValue` 的首参数是数学字段关联表；框架以单来源构造 `target[sourceID,data]` 并加入来源、目标与解析上下文，拒绝作者覆盖这些字段。模块均不维护来源。完整当前输入在方法选择前做包含关联键的递归错误检查，避免 Prepare 裁剪字段掩盖实际错误。

```wl
DefineIntegralReduction["MyMathematicalReduction", <|
  "Domain" -> "写明该恒等式成立的积分域、参数与处方条件",
  "Prepare" -> prepareMyReduction,
  "Evaluate" -> evaluateMyReduction
|>];
```

简单恒等式的 `Rule` 左端匹配 `{当前积分,已准备的请求上下文}`，右端直到选中后的执行阶段才求值。可选 `When -> predicate` 返回 `True`／`False`／`Failure`；非布尔值也是错误。规则内的 `/;` 和左端 `?` 被拒绝，避免 Wolfram 匹配器吞掉证明错误。持有的右端是尚未执行的代码，不把其中未选中的失败分支当作实际失败；求值后检查实际结果。需要中间证明或正规形时使用 `Prepare`，避免在谓词和右端重复计算。

`Structure` 可省略；它只声明廉价、必要的数学结构条件，不能代替 `Prepare`／`When`。关联表或关联表列表分别表示一组条件或若干备选组。坐标种类自动按集合正规化，角色列表按多重集正规化，作者不需要知道索引排列。当前表示所有者提供以下事实；`Input` 必须是计算当前实际产生的表示，声明不会创造从其他表示到这里的变换。

| 输入数学表示 | 可声明的结构事实 |
| --- | --- |
| 源数学 `Association` | `CoordinateKinds`、`CoordinateRoles`、`CutCount`、`LoopCount` |

`DescribeIntegralReduction[]`／`DescribeIntegralReduction[name]` 只读取当前声明。`ExplainIntegralReduction[task,context]` 或 `[integral,target,context]` 对当前未完成积分显式执行准入检查，报告实际结构、结构排除、已经尝试的模块及其原因、因前项已准入或失败而未到达的候选；它不执行选中的求值链，也不接受最终 Bare 对象来重跑计算。候选与已尝试模块使用关联索引判断成员资格，保持原有解释顺序，不对每个声明扫描候选列表。这个诊断会准备上下文、证明适用条件，不是零成本 accessor，也不是积分完成证明。

`Integration/ReductionModules.wl` 从声明生成必要条件索引和执行契约；`Integration/Admission.wl` 只负责查找、三态选择和执行。索引仅保存代码定义，按实际表示、目标和数学结构键寻址，既不保存科研输入，也不读取 process、measurement 名称或 R/V 标签。每种已声明结构组合的候选排序与去重只生成一次；新增声明在加载期使元数据失效，不匹配的输入键不进入缓存。总方法数为 M、命中候选数为 K 时，选择不扫描其余 M−K 个声明；结构键的提取成本取决于表示所有者的有限字段和已声明字段组合。可选整数 `Priority` 只排列重叠候选（默认 100，同值按模块名确定顺序），不会绕过适用条件。大量同桶方法仍需逐个证明，任意高圈表达式的数学成本不由索引消除。


标准请求上下文字段由数学所有者声明；扩展模块可在同一声明的 `Context` 关联中提供字段名到构造函数的映射，同名字段必须使用同一构造器。声明不会自动补入缺失字段；只有调用者实际提供的字段才在请求入口以其原始值调用一次构造器，返回对象由各源与后继共享。通用 Bare／collection 入口只调用 `integralPrepareContext`，没有具体几何字段白名单。入口先检查所有原始字段，再逐个构造并立即检查结果；字段值、嵌套结构及关联键中的 `Failure`、`$Failed`、`$Aborted` 都终止准备，错误保留字段名、输入或构造阶段、字段内部位置及原始原因；诊断路径中的 `Keys` 表示检查关联键。原始字段有错时不调用构造器，构造结果有错时不继续后续字段或模块准入。完整检查只在请求边界执行，不下沉到逐项循环。`LightConeFrame` 构造一次不可变的基与 Gram 数据，`SquaredDistance` 校验并转换一次参数声明，再传给本请求的各源；依赖源假设的正性和相容性仍在该源边界证明。两者由 `Integration/Representations/RequestGeometry.wl` 定义。

`Integration/ReductionExecution.wl` 自动封装紧凑来源记录、执行契约、结果装配与剩余积分接续。模块工作记录只保留当前 prepared 数学量、来源与数学组键，不复制原始任务或请求上下文。`IntegralReductionRemainder` 依据实际产生的数学对象继续选择，继承原来源并合并新增解析语义；新增的模块局部表示无须另写来源 accessor。框架的单来源表示适配器先将继承来源、目标和完整当前解析上下文补入输入，余项新增的条件不会在适配器边界丢失。准入与求值分别用动态局部路径检查精确重复状态，发现循环时返回 `IntegralReductionCycle`；路径只在当前调用栈存活，不保留到后续请求，也不证明任意符号变换链必然终止。`Prepare` 返回剩余表示时直接传递其后继准入结果，包括必要的完整求和要求；`Evaluate` 返回剩余表示时继续当前独立积分或已经闭合的组。执行后才出现新的跨源求和要求仍需额外的集合接续机制，当前返回 `CompleteIntegralCollectionRequired`，不把现有成员前缀当作完整组。模块应在准入时声明可证明的共同域。公开 `DefineIntegralReduction` 不接收 `Plan`；现有框架表示适配器使用内部声明和显式有限操作链，操作所有者提供契约，`Pipeline.wl` 只校验和执行。底层数学拒绝由方法解释，真实错误停止；不做全局路径搜索或失败后的试算回退。

`integralSelectMethod` 同时服务源准入和已生成的中间数学表示；`integralEvaluateMethod` 在中间表示上选中方法、验证其链确实到达请求的目标 head 后执行。它不进行全局路径搜索，也不在执行失败后回退。执行器显式传递同一份已准备请求上下文，继续选择的步骤只保存目标 head，后继模块使用原请求字段，不重新调用字段构造器。新方法注册在相应数学表示边界，真实执行失败仍终止。没有适用方法时 `IntegrationMethodUnavailable` 保留当前表示的准入原因；IBP projection 仍缺自动 reduction/master-to-Bare 接续，方法索引的存在不意味着这些积分已完成。

需要共同求和的作者只声明 `Summation -> mathematicalKey`，该函数对当前 prepared 数学量计算共同域键；框架在每源准入时计算一次并保留它，`Evaluate` 最终接收完整 prepared 列表。相同 prepared 类型要求、键函数、实际键与求值函数构成共同求和契约；不同准备函数可汇入同组。框架生成 `PreparedHead`、键读取、来源读取及集合步骤，controller 继续用精确关联索引分组并复核来源与域。所有源枚举及准入结束后才封闭成员，成员准备完整后才执行一次集合求值。作者不维护来源 getter、worker 状态或流水线步骤。


`Integration/Tasks/MathematicalInput.wl` 从本次已校验 task 提取表达式、Integration 子字段、cut 数、约束约化和动量基、已物化 measurement 因子、完整 `Parameters`／`Regulators` 字段、source routing、region、target、来源绑定、假设及 `AnalyticContext`。它不嵌入完整 task，但仍传递上述嵌套记录；删除祖先对象头不代表已逐字段最小化。统一请求在 producer 完整验证 task 后，controller 只提取一次 binding 并检查共同 Bare 边界，在 Admission packet 入队前投影为数学输入，不重新验证或哈希完整 task。公开 collection 仍验证外部传入的 task。collection 和统一请求路径将登记时建立的来源绑定传给该提取函数；独立公共数学入口可另行建立绑定，不能把局部复用概括为所有入口都不再计算签名。`Integration/CollectionExecution.wl` 组织独立求值、表示准备和完整组求和；worker 的共享函数捕获一次已准备的请求上下文，由已有阶段安装／释放机制管理；不捕获完整调度规格，每包只携带当前数学输入、操作／参数及执行契约，上下文不随逐项 packet 重传。source 成员清单、组编号和覆盖状态留在 controller，scheduler 的工作索引用于回包对应。共同求和组的成员在准入后各自准备，准备与后续准入交错；全部 source 枚举完成且准入完毕才封闭成员集合，各组只等待自己尚未完成的准备；完整组求和随后进入通用 Execution 队列，不能按图号或 ledger key 拆组。该调度候选尚需新的真实请求验收，不能沿用改造前的 EEC 运行结论；同次逐图 ledger 及高负载工作集验收见 PLAN。

数学 worker 返回解析结果和紧凑 `Sources` 内容关联，控制端用同一份输入检查重复、遗漏、target 与内容匹配；ledger 只消费这些同次对象。普通入口直接返回紧凑 `BareMatrixElementIR`；仅报表入口保留构造 ledger 所需的临时数据。当前 failure 停止续派并触发共享清理，失败诊断保留未完成工作索引到 source indices 的轻量对应和已完成范围。collection 不生成图、不读取过程名或 R/V 标签、不操作 regulator 极限/展开，框架 API 不以具体积分算法命名。真实请求覆盖、并发与工作集验收见 [PLAN.md](PLAN.md)。`Examples/EEC/BackToBackSoftCalculation.wl` 直接调用 `CalculateBareMatrixElement`。execution 对象的 `ParallelWorkers` 是 source／准入／积分共队列的统一并发上限（默认 1），`CliffordBackend` 显式配置 Clifford 后端；请求由一个 `WithExecutionSession` 包围，可选 `ThreadPolicy` 只设置 `ControllerThreads`／`WorkerThreads`。

当前待验收候选按源域索取积分上下文：零变量任务接受空 context；纯虚 dilation 不要求 frame 或横向距离，显式提供 frame 时才准备相应 null-scaling 候选；积分步骤检查各自需要的 frame/距离。collection 使用消费式队列，将待处理表示逐项移交 worker 并清除 controller 队列项；scheduler 只持有未派发队列和未确认工作，成功进度用计数表示；仅失败时物化完整索引诊断。普通消费队列不保留 Results 或历史空槽，只有 Map 收集保序结果。source 和 integration controller 在成功消费后删除对应 work binding；必要源对象保留到 coverage/同次诊断消费。剩余真实输入与资源验收见 PLAN。

这些对象的来源去重解决的是已确认的重复副本，不声称任意高圈下的峰值内存已受控。独立的 Abelian、fermion、规范与 RG 检验不能由 source coverage 替代；OPMC 的积分范围及待验证内容仍见 PLAN。

#### 6.21a 逐图 Bare 诊断 ledger

最终 `BareMatrixElementIR` 不保存流水线证据树。`Diagnostics/BareContributionLedger.wl` 的 `BuildBareContributionLedger[tasks,evaluations,cuts,bornCuts]` 仅消费本次已经产生的对象，返回 `<|"Contributions"->records,"IntegralGroups"->groups|>`。两张表都是 `List[Association]`，支持原生 `Dataset`、`Select` 与 `GroupBy`。

一条 contribution 对应一个 diagram/cut/subtraction region，保存 `ContributionNumber`、可读 Feynman/cut 拓扑、`TaskIntegrals` 及 `IntegralGroupNumbers`。图号从同次 `CutGraphIR` 的 forward graph provenance 读取；积分任务只提供 cut 关联，不重复携带图号。Born-relative R/V 分类来自显式 Born cuts；额外实粒子的 mode/sector 是与 Born 的多重集差。`UncutLines` 保存全部未切线，`VirtualLoopBasisLines` 保存独立 T/AntiT loop-basis edge，两者不能混淆。realization 间只比较分支／代表边集合，不比较张量规范化可以合法置换的哑动量名字。没有 Born 参照时相关分类保持 Missing。subtraction region 独立于数学积分分组。

一个 `IntegralGroups` 条目对应一个实际完成的 analytic evaluation。`SourceContributions` 用 `ContributionNumber` 和该行内的 `TaskIndices` 明确列出成员；`IntegralResult` 与 `AnalyticContext` 各保存一次。表行序号用于可读关联，不保留随机 source ID、source tree、evaluation witness 或祖先表示。跨图求值本身合法，不因无法逐图分拆就丢掉所有诊断；逐图表也不复制或分摊组结果。

`SumBareContributionResults[ledger, contributionNumbers]` 只对已得解析表达式作精确求和，每个积分组累加一次。选择必须包含触及分组的全部 contribution；缺成员时返回 `ContributionSelectionSplitsIntegratedGroup` 并列出需要的行号。省略 selection 时求整个 ledger 的和；这个操作不执行积分、不补做单图求值。

`EvaluateBareIntegralCollectionWithLedger` 与普通 Bare 入口使用相同数学分组，返回 `BareMatrixElement` 和 `ContributionLedger`。source/evaluation 的 coverage/content matching 在同次装配时完成，ledger 复用已经准备的数据；独立 builder 入口做一次当前对象校验。瞬时索引在构造后释放，不是跨请求缓存。真正的诊断构造失败保留为 `ContributionLedger` Failure，已完成 Bare 仍可返回。当前仅在内存构造；磁盘保存仍需明确请求。更广输入、region 分离与独立物理验收范围见 PLAN。

### 6.22 `PrincipalPart`：用户侧展开之后的 Laurent 小操作

EFTrix 不负责从完整 `BareMatrixElementIR` 自动生成 Laurent/Taylor/asymptotic series。用户如需展开，可先通过 `MathematicalExpressionView` 取得验证后的完整数学 expression，再在框架外自行选择变量、中心、阶数、分支和展开工具。展开结果不属于 Bare 对象，也不进入 Bare 的 source coverage 或完成判据。

框架只保留一个与物理解释解耦的 primitive：

`PrincipalPart[expression, variable]`.

它的输入可以是普通 Mathematica expression；标准 FeynCalc internal form 也是自然用例。`variable` 必须是 commuting scalar symbol，普通 expression 必须已经是关于该 symbol 的**有限整数幂 Laurent expression**。用户直接传入 Wolfram `Series` 已经计算出的 `SeriesData` 也可以，但只接受以 0 为中心、整数幂且显式范围至少到 `O(1)` 的对象，因此全部负幂已经实际存在；此时 `Normal` 只是去掉 SeriesData 包装，不重新计算展开。普通 expression 仅做 `Expand[expression,variable]`，它保留不含当前变量的大系数块，只拆开混合不同变量幂次的代数组合；随后每项只检查 `Exponent` 是整数且除掉该幂后 coefficient 不再含当前变量。其他 regulator、Lorentz／Dirac／color／vector 结构因此都作为 opaque coefficient 原样保留。

`PrincipalPart` 不调用 `Series`、不取 `Limit`、不做 subtraction，不推断 counterterm、operator basis、mixing 或 renormalization。若变量仍出现在 `Gamma[variable]`、`1/(1+variable)`、非整数幂或其他尚未成为有限 Laurent representation 的结构中，函数返回 Failure，而不是替用户决定如何展开。

因此这个工具只负责从**用户已经得到的 Laurent 表达式**中准确取出负整数幂项。是否相减、取极限、解释为 counterterm、比较 operator structure 或改变处理顺序，均由用户控制。

### 6.23 FeynCalc 数学表达式互操作层

[Presentation/MathematicalExpressions.wl](Kernel/Presentation/MathematicalExpressions.wl) 与 [Backends/FeynCalc.wl](Kernel/Backends/FeynCalc.wl) 已实现独立的 EFTrix↔FeynCalc 数学表达式互操作。它只处理**数学 expression payload**，不生成图、不选贡献、不改变积分域/support/处方/provenance、不执行积分，也不包含 Series、Limit、Laurent 或 asymptotic 操作；因此它不会自动展开完整 Bare；调用者可将取得的 expression payload 交给自己的展开流程。

`MathematicalExpressionView[object]` 对当前可验证的 integral/reduction/evaluation containers 给出唯一数学 payload：`BareIntegrandIR`／`IntegralTaskIR` 给出完整表达式；analytic evaluation、IBP projection/master evaluation 与完整 `BareMatrixElementIR` 分别给出其当前权威数学表达式。view 只检查提取路径所需的局部结构并读取 payload，缺字段返回 Failure；不会调用阶段 validator 或沿来源链递归审计。需要的域与分支留在相应数学对象中，view 不重复乘任何因子。

公共互操作入口是 `FeynCalcExpressionData`、`ToFeynCalcExpression`、`FromFeynCalcExpression` 与 `ValidateFeynCalcRoundTrip`。forward conversion 先解析 EFTrix algebra bindings 与 index signature，再把 Lorentz scalar products/linear momenta、indices、metrics、Dirac gamma/slash/chains/traces、fundamental/adjoint color tensors、ordered products、IBP `GLI` 和带 causal sign/power 的 generic denominators 转为 当前运行环境中的 FeynCalc 的 native internal heads。复合 momentum 保持线性分解；`+/-i0` 的 sign 和 denominator power 不被丢弃。未知 production algebra role 明确失败，不能作为 opaque scalar 混过去。

inverse conversion 不保存或返回 source expression 的副本。`FeynCalcExpressionData` 只记录 atomic vector/index/coordinate identities、参与的 algebra spaces 与 FeynCalc version；`FromFeynCalcExpression` 从调用方实际提供的 native FeynCalc tree 重新解析加法、乘法、momentum linearity、Pair、Dirac/color words、GLI 与 generic denominators。修改 FeynCalc 侧的系数、denominator power 或 causal sign 会得到相应修改后的 EFTrix 数学表达式，因此 round trip 是实际的双向解析检查，而不是成功标签。

嵌入的 transverse 几何读取 algebra-space 声明：例如当前 SCET-II transverse space 的 `EuclideanNormFactor -> -1` 使其 scalar product 映为 parent Lorentz `Pair` 的负号，`IRTransverseRadius` 映为 `Sqrt[-Pair[...]]`；这一规则来自空间 metadata，不由过程名决定。bridge 优先使用 `FeynCalcDimension`，没有时才回退到通用 dimension 声明。

普通 Wolfram scalar analytic heads（Gamma/Beta、trigonometric、Bessel、ordinary hypergeometric、Meijer-G 等）作为 scalar coefficient 原样进入 FeynCalc。bridge 没有“未知 head 自动冻结成 scalar”的回退。

`ValidateFeynCalcRoundTrip` 的一致性条件是：数学 payload 本身先通过当前 object validator；forward expression 能由 FCI 接受；reverse parser 能从 native tree 重建；最后 canonical mathematical content 与原 payload 精确一致，或只差显式分配律。证明不会对 causal denominator base 做 Together/Cancel，也不会执行 regulator expansion。EFTrix IR 始终是权威表示；后续框架 reduction 继续消费 canonical EFTrix expression，用户侧展开也应从这个受检数学 payload 出发，而不是把 FeynCalc 改写后的副本当成第二份权威来源。

表达式互操作覆盖的对象包括 multi-subfamily IBP projection 与完整 Bare 表达式；当前紧凑契约变更后的完整互操作复核仍见 PLAN。表示一致性不等于 OPMC 物理积分已经闭合。用户侧后续展开不属于 EFTrix 的互操作验收对象；框架只负责当前权威 Bare／reduction／evaluation 数学 payload 的受检转换。

## 7. QGRAF：协议、执行与资源生命周期

[QGRAFProjection.wl](Kernel/Calculation/Graphs/QGRAFProjection.wl) 将 compiled 规则/source topology 投影为后端数据；[Backends/QGRAF.wl](Kernel/Backends/QGRAF.wl) 只负责该明确任务的渲染、执行和解析。用户请求的圈数、内部 coupling 目标与投影后图拓扑的圈数应按各自字段解释，不能用后端正常退出证明请求的物理贡献已经完备。

当前投影对两个带标签的源加入一条明确的非物理 self-conjugate auxiliary bridge，使没有物理发射的源也具有后端允许的顶点度数，并包含物理上不连通的真空项。逆投影验证该唯一 bridge 的数目、端点、增广连通性及 cycle rank 后才剥离它；它不产生物理传播子、cut 或积分变量。物理 multigraph 的拓扑由 `GraphTopologyData` 按 `E-V+C` 重建。该辅助构造保持带标签源的图自同构权重。

增广 loop 数从完整有限顶点集的 valence/coupling 线性恒等式推导：bulk 使用 degree-2，source 使用物理 degree；coupling budget 与源数须给出唯一非负整数。线性关系不存在或预算未消去解的歧义时拒绝。它不是把用户 LoopOrder 当成 QGRAF topology loops，也不由 Born 的最小粒子数猜测。当前 scope 仍为两个标签源，不宣称任意多算符插入。

公开接口为 `CompileQGRAF4Job[workID, compiledProblem, backend]`、`RunQGRAF4[job]`、`ParseQGRAF4Output[job]`。`backend` 使用 `QGRAFBackend["4.0", <|"Executable" -> executable, "JobDirectory" -> directory|>]`；路径由调用者提供，本机配置见 AGENT，不写入通用算法。

当前对接 QGRAF 4.0.6（第 4 版输入规范）。控制文件 `qgraf4.dat` 作为命令行参数传入（QGRAF 4 没有默认控制文件名）；model 文件先声明 vertex function（`v`、`r` 为一般函数，进入 `vsum` 的微扰阶别名为 integer 函数），不声明未使用的常量；入射与出射外腿使用互不相同的动量标识（`q`／`qaux` 与 `qo`／`qauxo`），这些标识只进入 provenance，动量路由由 EFTrix 重新构造；超过 120 字符的语句只在分隔符后以反斜杠续行。QGRAF 4 在输入错误时也以退出码 0 结束，因此是否成功以输出文件存在及机器协议头尾完整为准。

每个 job 使用固定文件名 `qgraf4.dat`、`qgraf4.model`、`qgraf4.sty`、`qgraf4.out`。目录必须是本次获授权、已建立的独占通信目录，不能拿用户既有目录或另一个正在运行的 job 来测试清理。

| 操作 | 当前行为与调用者职责 |
| --- | --- |
| 编译 job | 生成文本和 projection，不代表已经执行 QGRAF。 |
| 执行前 | 先验证文件布局，再检查目录和输入；已有任何固定通信文件均报冲突，不覆盖、删除或复用陈旧输出。 |
| `RunQGRAF4` 成功 | 返回进程结果，输入/输出暂留给随后的解析；调用者必须继续 Parse，不能把此返回值当成图记录或最终结果。 |
| 执行失败/中止 | 写入失败不得启动后端；部分写入、启动/退出错误及中止路径尝试清理本次文件，清理失败须报告。不能终止其他任务。 |
| `ParseQGRAF4Output` | 完整验证后返回图记录列表，随后清理固定通信文件；正常失败及解析中止也执行清理。该入口消费的是当前 job 的通信文件，不能用来反复读取先前作业结果。 |
| 目录清理 | 程序不递归删除调用者目录。调用者在文件清理结束后，只删除本任务自行建立且已空的目录；系统强制终止造成的残留须核实后报告。 |

机器协议头尾是 `EFTrixQGRAF4|4.0` 与 `ENDEFTrixQGRAF4`。解析逐记录执行，保留空记录以便拒绝非法空白；检查数字完整性、有理数分母、字段数、别名、block 闭合、引用和重复 diagram ID。尾后内容、截断或垃圾不能成为成功的空列表/前缀列表。

合法零图输出只有在头尾和结构均有效时才返回 `{}`；这只表示该后端任务生成零图，不证明整个计算为零。不可读文件或解析失败返回失败，清理失败不能被成功结果覆盖。

## 8. 显示、失败和完成的含义

[Presentation/Formatting.wl](Kernel/Presentation/Formatting.wl) 在主包实现末尾加载。支持对象的 `StandardForm` 在 Notebook 中使用可展开且可解释回原对象的摘要；无前端的 box 表示仍保留 `InterpretationBox`。`OutputForm` 使用短文本，`InputForm`/`FullForm` 保留完整结构。

显示只读取现有摘要字段，不触发 Compile、validator、后端、文件读写或完整数据库遍历。缺失/失败表达式、未完成相空间约束及尚未积分状态在相应摘要中可见。合法特殊函数表示本身不是失败。摘要不是完整合法性检查器，更不是通过补标签获得成功的接口。

当前若干公开输入边界使用 `Failure` 的 `MessageTemplate` 和详情给出具体要求；不修改系统 `Failure` 的全局显示。调用者仍须检查真实返回值、失败详情与未完成条件，不能仅凭摘要长度或 head 决定继续计算。

| 状态或动作 | 只说明 | 不说明 |
| --- | --- | --- |
| Resolve/Compile 成功 | 当前输入关系被解析，规则/源定义被编译。 | 物理量已计算。 |
| Bare 构造/验证成功 | 当前 realization 的裸动量对象符合受检契约。 | 物理模型一般完备、积分完成或编辑后的对象仍正确。 |
| constraint `Accepted` | 相空间约束约化算法完成其阶段任务。 | 全部积分、极限和减除闭合。 |
| `Unreduced` / `Rejected` / `Failure` | 有未完成条件或失败，需要按实际返回内容处理。 | 可以置零或删贡献。 |
| `NotRequired` | 在当前明确输入下该步骤不需要。 | 缺少算法可以伪装成不需要。 |
| 程序检查通过 | 被执行的程序路径和反例通过检查。 | Ward/RG 恒等式或最终物理量正确。 |

`ConstraintReduction` 中的 `Accepted`、`NotRequired` 与 `Unreduced` 由约束约化步骤显式写入；聚合比较约束语义，region 检查约束状态，IntegralTask 保留残余约束并检查其数学结构。transform-evidence 的约化状态缺失时失败或保留 unqualified evidence，不将缺失状态解释为约束已解决。

## 9. 当前程序性验证范围与尚未完成项

本节只说明**哪些当前接口／validator 路径已经有程序性覆盖，以及这些覆盖的边界**。它不是物理验收档案，也不以图号、运行时长、检查项数量、某次输出值或保存对象作为永久基线。源码改变后，实际使用仍按受影响范围重新验证；这里记录的“覆盖”不授权跳过当前输入的 validator。

当前程序性覆盖可分为三类：

1. **生产对象构造与契约**：代表性 OPMC 输入从 request resolve／compile、QGRAF、forward graph、physical cut、momentum routing、measurement／kinematics、`BareIntegrandIR`、rapidity materialization、`OnShellPhaseSpaceIR` 到 `IntegralTaskIR`；同时覆盖相关量纲／索引／measure 约束、QGRAF parser、失败传播和通信资源生命周期。`CompareIntegralTasks`、transform evidence 及 coefficient/backend-input qualification 的程序边界也在当前覆盖中。
2. **full-virtual polynomial-family 路径**：满足 §6.8 的 full-dimensional 条件时，可从含一个或多个 virtual loops 的当前 `IntegralTaskIR` 构造 `IBPFamilyProjectionIR`；完整 scalar-product 空间按 `L(L+1)/2+LE` 构造，缺失方向由 exact-rank auxiliary closure 补齐，独立 denominator 保持单 family，相关／过完备 affine denominator 只有在非零常数 relation 与 prescription residual 都被精确证明时才拆成多个独立 subfamilies。projection validator 会从 source task 重算 loop context、coordinate bindings、denominator records、relation、coordinate map、Laurent decomposition 和全局组合；程序性覆盖包含多 loop-loop／loop-external coordinates、不可约 numerator、`E=0` vacuum 与拒绝 unresolved subintegral。该链已从当前真实 OPMC 二圈 request/source 构造合法 full-virtual family，并在当前源码身份下通过 NeatIBP→Kira exact reduction；当前已验收的 VV family 为 master-free。各 `IBPReductionProblemIR` 仍分别进入 direct Kira 或 NeatIBP→Kira scope，§6.14 要求全部 reduction results 完整覆盖后才能统一回装 masters。满足 §6.12 单 massless quadratic × 单 null scalar-product 条件的 source task 仍只在严格单圈入口下由 `EvaluateOneLoopNullScaleIntegral` 返回零 `BareIntegralEvaluationIR`。Euler 解析、null-scale zero 与 master／normalization 衔接各有独立构造条件，彼此不外推。只有 `Plus`／`Transverse` phase-space coordinates 的 real-emission 任务不会因此自动取得 IBP projection 或 null-scale 资格，当前也不执行 reverse unitarity。
3. **cut 贡献**：逐源相空间解析链已删除，当前没有积分路径；reverse unitarity＋IBP 替代方案尚未实施，见 §6.20 与 PLAN。

独立物理检验与上述程序性范围严格分开。一般运动学、颜色、重数与多圈规范恒等式、integrated overlap、跨贡献 regulator cancellation 以及最终物理量验证按 [PLAN.md](PLAN.md) 的未完成范围推进；程序 validator、后端 reduction 或文档更新均不能替代这些物理检验。

仍未交付的能力包括：全部含 cut 粒子任务的积分（reverse unitarity 表示、跨源合并同类项、cut／linear propagator 的 Kira reduction、master 微分方程与 Libra 求解、外层测量积分）；§6.12a 严格分离缩放范围之外的 mixed virtual／phase-space 与 declared subintegral；真实多圈请求中其余 full-virtual contributions 的完整 family 覆盖、可证明去重与逐 family 后端 reduction；非空 master 所需的解析求值与更广函数空间；请求级完整贡献的 integrated overlap/zero-bin、反项、归一化和重整化；任意 `n_f`、Glauber 或其他 EFT 模型；任意 multiplicity／运动学的一般物理证明。NeatIBP→Kira 本身仍只负责 reduction；只有额外通过 §6.14 的 master identity、解析值和归一化检查后，才可形成相应积分后的源投影表达式。

当前存在完整任务、有限等价判定、变换证据、`L>=1` full-virtual IBP 投影（包括完整 loop-loop／loop-external scalar-product closure、不可约 numerator、`E=0` vacuum 与受检相关 affine denominator 到独立 subfamilies 的 exact decomposition）、坐标代数、Euler／严格单圈 null-scale 解析对象以及多 subfamily master 回装入口；§6.18 另提供显式、失败即停止的步骤组合。它们各有本文声明的输入边界。真实 OPMC 二圈 source 已证明这条 full-virtual adapter 与 native NeatIBP→Kira 可在至少一个实际 family 上闭环；其余真实多圈 family 覆盖、cut 贡献、mixed virtual／phase-space、declared-subintegral spectator 证明以及请求级物理闭合仍未由这一代表性 family 得到保证。

源码变化时更新本文相应章节，不追加并行的目录、字段或施工状态；物理定义变化时按影响范围重新计算和验收。权限、无答案路由、资源与临时验证清理规则仍统一遵守 AGENT。
