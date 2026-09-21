# EFTrix — 当前架构、接口与能力边界

本文只描述 `/workspace/EFTrix` 当前工作树中实际存在的实现、接口与能力边界。项目原则以 [AGENT.md](AGENT.md) 为唯一入口；仍未完成的实现、物理验收与按需扩展统一见 [PLAN.md](PLAN.md)。文档更新本身不等于重新运行程序或物理检验。

## 1. 定位与术语

EFTrix 面向 EFT 矩阵元计算。当前实现的模型只有 SCET-II，公共编译接口仍使用 `SCETModel`、`SCETSourceContract`、`CompiledSCETProblem` 等名字。多模型复用是职责设计方向，不能据此宣称已交付其他 EFT 模型或任意高圈完整求值。

Power counting 是模型对 EFT 小参数、动量分量、场及物理结构的缩放声明。`EFTPower` 表示这一低能展开的 Power；`LoopOrder` 表示请求的量子修正圈数；`PerturbativeOrder` 是模型定义的内部 coupling 次数。三者不能互相混用。当前 `CalculationRequest` 严格要求 `LoopOrder`、`TargetStage`、`Parameters`、`Regulators`、`Renormalization` 与 `AnalyticTarget` 六类信息；`Regulators` 只声明 bare 问题的 regulator 参数，不携带 limit、limit order 或 series order；EFT 内容仍限定为模型声明的 Leading Power。`TargetStage` 当前支持 `Bare`／`Subtracted`／`Renormalized`；一般参数、regulator 参数和重整化 scale 均由带显式 `Domain`／`Assumptions`／`MassDimension` 的 `IRScalarParameter` 表示。`Regulators` 是一组去重的 `IRScalarParameter` 声明；它们只定义 bare 被积式和解析结果中的 regulator 变量、定义域、假设与质量维数。`Renormalized` 目标必须提供非空 scheme 与质量维数 1 的 scale；其他阶段可显式写 `None`。当前 `AnalyticTarget` 支持 `MatrixElement`，表示空间支持 `MomentumSpace`、`ImpactParameterSpace` 与 `PositionSpace`。`ResolveCalculation` 在读取模型的 perturbative/power-counting 声明前先拒绝缺字段、未知键、冲突参数或非法值；`CompileSCETProblem` 会重新验证 resolved request，并从 Physics binding/prescription 物化实际 regulator kernel，但不会读取或验证任何未来的 regulator limit/order。

[Resolve.wl](Kernel/Calculation/Resolve.wl) 根据显式的 `PerturbativeOrderNames` 和 `PerturbativeOrderPerLoop` 派生内部目标。当前 SCET-II 声明 `StrongCoupling` 每 loop 增加 2，因此内部目标为 `2 LoopOrder`；这个关系不是通用层对所有 EFT 的猜测。模型若不能提供有效声明，解析失败，不要求用户补填内部 coupling order。Leading Power 的验证也不等于已经实现从任意作用量推导全部复合算符 scaling。

本文对后续数学阶段使用以下固定术语，避免把不同动作混为一谈：**scalarization** 只表示在有证明的代数关系下把含向量的 denominator 改写为标量 denominator，既不删除 `IRPolePrescription`，也不执行径向积分；**radial rational/Hankel scope** 专指 §6.15 对 prescription-free 偶径向有理核的 `t=r^2` 正规化以及随后受检的 contact/Hankel/Bessel 求值，不是“一切只含 radial variable 的表达式”；**endpoint convergence scope** 专指 §6.17 对 `ScalarEndpointParameterizationIR` 的局部幂次、Bessel 分支、余项和初始普通收敛域证明，不执行 regulator expansion，也不由上游 `RadialBesselReductionIR` head 自动获得。文中 `Qualified`／validator 成功只证明对应对象满足该入口的当前契约和 proof scope，不表示整个贡献、整个请求或物理量已经闭合。

## 2. 当前源码根与加载入口

EFTrix 节点上的 `/workspace/EFTrix` 是唯一权威源码 checkout。版本由 [PacletInfo.wl](PacletInfo.wl) 和 [Kernel/EFTrix.wl](Kernel/EFTrix.wl) 声明为 `0.2.0`。框架 context 是 ``EFTrix` ``，模型 context 是 ``EFTrix`Physics`SCETII` ``。主包不自动选择 SCET-II 模型；模型入口依赖框架入口。

当前源码只保留现行目录所有权：

```text
/workspace/EFTrix/
├── Examples/
│   └── OPMC/
├── Kernel/
│   ├── Backends/       # QGRAF、FORM/Clifford、Blade、Kira、NeatIBP adapters
│   ├── Calculation/    # 请求到图/cut/Bare/phase-space/region contribution
│   ├── EFTrix/         # 模型公开加载入口
│   ├── IR/             # 图、integrand、integral task、IBP/evidence 对象
│   ├── Mathematics/    # 通用代数、运动学、积分与分布数学
│   ├── Physics/        # 当前 SCET-II 与可复用 measurement 声明
│   ├── Reduction/      # 变换、积分任务、IBP/endpoint/master 回装流水线
│   ├── EFTrix.wl
│   └── Presentation.wl
├── AGENT.md
├── ARCHITECTURE.md
├── PLAN.md
├── PacletInfo.wl
└── README.md
```

SCET-II 模型入口只加载模型规则、rapidity binding/application 与区域定义；一般参数下的积分端点收敛分析由框架层 `Mathematics/Distributions/EndpointAsymptotics.wl` 和 `Reduction/ScalarIntegrals.wl` 负责。

实现由 `Kernel/EFTrix.wl` 和模型入口的显式加载表接入，不靠目录扫描。核对当前源码时从新的 Wolfram kernel 显式加载：

```wl
projectRoot = "/workspace/EFTrix";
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
| `Mathematics/` | 已支持 IR 上的代数、共轭、图组合、动量路由、量纲、状态和、相空间约束与齐次展开，以及本文明确限定的 Euler、Fourier／Hankel 等解析数学变换。 | 任意数学结构都可求解，或可按过程名称返回答案。 |
| `Calculation/` | 将模型、源和请求连接为规则实例、图/cut、测量、裸积分、相空间及区域贡献；输出待积分的贡献。 | 数学内核、IBP 族坐标算法或最终求值器。 |
| `Reduction/` | 从当前贡献构造完整积分任务；按显式步骤连接数学变换、源对象重建、适用条件、witness／normalization 与 master 结果回装。 | 按图号或过程分派答案、失败后换路线继续、自动执行任意后端。 |
| `Backends/QGRAF.wl` | QGRAF 3.6 协议渲染、执行、结构解析和通信资源处理。 | 模型选择、贡献物理完备性或最终计算成功判定。 |
| `Presentation.wl` | 现有公开对象的只读摘要显示。 | 校验、求值或另一套结果数据。 |
| `Examples/OPMC/` | current-soft 物理问题及 detector 参数声明。 | 通用算法实现、永久程序测试或运行结果存档。 |

### 3.1 代数约简的因子化与选择性分配

[Algebra.wl](Kernel/Mathematics/Algebra.wl) 的普通乘法规范化保持 scalar coefficient 的乘法因子化；不会仅为了得到统一树形就对 `IRScalar` 乘积无条件执行 distributive `Expand`。真正把同一 tensor／IR body 的多个加法项收集为一个 coefficient 时，`canonicalizeIRSum` 仍对该有限 coefficient sum 做 exact expansion，因此诸如 `x (a+b)-xa-xb` 的消项仍可在加法边界精确识别；只有一个成员的收集组不是加法操作，其 coefficient 保持因子化，不能在此重新引入已避免的全展开。需要对 `IRSum`／`IRProduct` 显式分配的数学算法仍可调用 `algebraExpandProducts`；合并进入 `IRScalar` 的普通系数仍可保持因子化，若下游需要普通多项式展开须在其明确系数域内另行执行。该结构分配函数不再是 Color／Dirac／Lorentz reducer 的默认前置步骤。

三个代数子系统使用同一个 `algebraProductTermsSelective` 机制，只对可能参与当前收缩的 `IRSum` 做 distributive expansion：Color 根据 Lie-color wire／声明的 color tensor role，Lorentz 根据 bilinear wire／metric/vector role，Dirac 根据 Clifford 对象及可与 gamma 收缩的 vector component 判断。这个依赖判断只读取显式代数空间、role 和 index 结构，不读取 EFT 名、场名、图号或圈数。与当前子系统无关的加法因子原样保留，直到真正需要它的后续数学步骤，从而避免多个独立和式提前形成 Cartesian product；一旦一个和式包含当前代数结构，仍完整枚举其数学项，不以性能为由删项。

Lorentz 的 monomial 入口在每次 wire 检查前重新消解尚存的相关 indexed sum，并在收缩后展开新暴露的乘积层；不能假设一次外层分配已经产生真正 monomial。`v_mu (a (p_mu+q_mu)+b r_mu)` 中不同加数的 `mu` 是备选 occurrence，不是三重或四重同时收缩。相关和式递归分配后，各个 monomial 仍接受原有多重性／方差校验；真实三重 wire 仍失败，scalar spectator 的独立和式不因此被全展开。此修正不改变最终固定点迭代、物理处方或任何贡献权重。

`Color.wl` 对两个 totally antisymmetric `StructureConstant` 若且仅若共享恰好两个无歧义 adjoint wires，按共享指标的实际排列符号使用 `f^{abc} f^{abd}=C_A delta^{cd}` 做精确收缩；`C_A` 来自声明的 Lie-color algebra space `QuadraticCasimir`，不从 `SU(N)` 名称、场名或图身份猜测。variance 约定必须满足当前 `algebraIndexPairQ`，共享 wire 在整个 monomial 中必须各恰好出现两次；多重使用、variance 不匹配或其他未证明张量网络不会被这个规则强行标量化。产生的 identity tensor 继续进入现有 wire contraction，因此颜色闭合与后续 loop/scalar factorization 使用同一显式指标语义。

颜色内核还按真实矩阵端点处理 `f T T`、有序 `T^a T^b T^a` 与闭合双 generator trace。令表示显式声明 `[T^a,T^b]=kappa f^{abc}T^c`，公式分别为 `kappa C_A T^c/2`、`(C_R+kappa^2 C_A/2)T^b` 和 `T_R delta^{ab}`；`GeneratorCommutatorCoefficient`、`QuadraticCasimir`、`GeneratorTraceNormalization` 均从声明读取。SCET-II 的 fundamental/adjoint 表示明确给出 `kappa=I` 及相应 trace normalization；通用层不按表示名称猜值。共享 wire 的方差与出现次数、相邻矩阵端点和闭链条件必须通过，不能把开放链当作迹或任意交换矩阵顺序。缺少必要声明直接失败。

[Equivalence.wl](Kernel/Mathematics/Equivalence.wl) 的 `AlgebraEquivalentQ` 先分别检查输入中的失败、解开合法 binding、完成代数固定点约简和整作用域 canonicalization，保留乘法因子化并核对 free-index signature；只有经过这些检查的相同规范形才直接构成相等证明。若不相同，先规范化完整差式并消去相同项，仅在残差仍未证明为零时调用 `algebraExpandProducts`，再约简证明该残差为零。因此恒等因子化输入不再先展开左右两式，但需要分配律的证明路径仍完整保留。该流程不除去分布或条件因子、不使用数值抽样，也不因原始输入 `SameQ` 而跳过 binding／指标错误；`IRTheta` 只在声明假设证明严格正或严格负时消去，零点保持显式。一般未决残差仍可能需要大规模展开，不能据结构快路径宣称一般多项式复杂度。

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

[Backends/FORMClifford.wl](Kernel/Backends/FORMClifford.wl) 接收 `"CliffordBackend" -> FORMBackend[...]` 所选的闭合 Clifford／对称 bilinear 连通网络。该选项经 `PrepareBareIntegrandAssembly`、裸积分组装和 `ReduceAlgebraIR` 传到 `ReduceDiracAlgebraIR`；未显式选择时不启动 FORM。先按实际矩阵端点连接闭链，保留 `IRNCProduct` 顺序及有理系数的因子化，不在 Wolfram 中先形成长 word 的 PBW／迹配对项集合；闭合 word 的展开、一般维数迹、张量收缩和多项式有理系数收集交给 FORM。`PolyRatFun` 在 Clifford／Lorentz 收缩完成后才启用，不把有理函数 GCD 工作放进迹展开的每个中间项。无关分母、测度和独立指标块不随迹配对项复制。

准入要求各迹使用显式声明的 Clifford space，且共享同一个已声明对称性和维数的 bilinear vector space；trace normalization 来自各空间的 `TraceIdentity`。适配器使用 `tracen` 与声明的 `Dimension`，不固定四维，不对开放矩阵链使用迹循环性质。显式 `IRMatrixElement` 与由 tensor 编译出的矩阵元素遵守同一双端点／同空间契约，在访问端点槽位前即检查；整个因子化表达式的指标类型在分块前检查，不能用各个 trace 分别合法掩盖和式的自由指标类型不一致。未闭合矩阵网络、非交换顺序不明、索引多重性／方差错误、不同向量空间及未支持 tensor role 均明确失败，不回退到另一条路线或返回零。

当前预迹约简只对源 bilinear 规则精确给出 `v.v = 0` 的向量，使用有序 Clifford 恒等式 `vv = 0`、`vwv = 2(v.w)v`，包括中间单个带指标 gamma。FORM 内建 gamma 子串匹配保留前后字序；每次非零改写缩短两项，迭代到收敛，不使用迹循环或固定次数。标量积映射在同一模块内消去已知零系数，迹后的精确 Gram／自由张量映射也先于排序。有限独立迹公式与实际生产入口已核验一般维数、不同迹归一化、双迹、自由及收缩指标、projector、非零及未知范数、处方与极点保留。短子串之外仍由一般维数 `tracen` 处理，不保证长网络的多项式复杂度；当前物理请求的全部符号收缩、积分结果及资源边界以 [PLAN.md](PLAN.md) 为准，不从其他源定义或旧运行推定已验收。

当前分段渲染按源 `IRNCProduct` 的子节点到父节点顺序生成 FORM `Local`，局部展开并执行上述零范数规则后 `Hide`，供父节点以原非交换顺序重新引用。每个 occurrence 独立实例化，保留其 trace line 与指标名称；不跨 trace 共享、不提前求迹，也不使用循环重排。完整源的指标作用域检查先于分段执行，拒绝乘积子域间的 bound-bound／bound-free 冲突；合法的共享 free 指标留到父节点收缩，和式备选项内合法的 dummy 复用不改名。`PolyRatFun` 仍只在完整网络收缩后启用。有限独立公式核验覆盖非交换次序、跨节点收缩、合法／非法作用域、一般维数与迹归一化、projector 和处方保留；真实源与请求级资源范围以 [PLAN.md](PLAN.md) 的当前任务为准。这减少嵌套和式从根节点反复展开的成本，不保证任意网络的中间项数有多项式上界。

向量线性展开和 scalar products 只使用当前空间声明，别名绑定完整 IR 对象而非名称。输出仅接受受限的精确算术语法和本次已声明别名，不执行 FORM 输出中的 Wolfram 代码；未知符号、非精确数、非法分母及尾随文本会失败。只按这些精确算术结构和完整别名映射回装，并重新核对自由指标类型。`FORMBackend` 的可执行文件、`Flavor`、`Workers`、`JobDirectory`、`TimeConstraint`、`MaxOutputBytes` 均由调用者声明；适配器只管理本次唯一通信子目录及子进程。预算触发返回明确 Failure，不能把预算失败解释成积分零，也不能写入跨调用科学结果缓存。

当前解析器在每层算术语法完整读入后批量构造交换的加法／乘法，避免反复规范化不断增长的前缀；括号与有理系数使用独立收集作用域。每个操作数仍被解析，每个除数仍检查，即使前面出现零也不跳过后续非法输入。有理系数的多项式资格只检查分子和分母实际出现的别名，并要求它们全部属于本次声明的标量集合；闭合语法不引入其他符号，因此缺席变量不影响该判定。张量别名、零分母和非法幂仍拒绝。`Factor` 作为该精确形式有理函数域的受信算术原语保留紧凑因子，供下游因子分离使用；不再用 `Together[value-Factor[value]]` 重复同域算术。该差式既不读取原始源 IR，也不验证回装或原分母定义域，不能当作这些独立证据。回装的结构白名单与完整指标检查保持；一般精确因式分解仍可能主导耗时。

当前实现支持显式 `PolarizationProjector` role：复用公共 projector data／terms 的完整定义与奇异参考检查，直接将 metric／outer-product 分解渲染给 FORM，不先在 Wolfram 中展开张量网络。它保留一般参考向量、符号维数、迹归一化和原始处方，不假设动量已在壳上。有限独立公式核验覆盖两／四 gamma 迹、复合参考、同／不同参考的双 projector、自由指标与方差、off-shell 项以及非法输入。共享 Wick、AntiT 和 source-path 定义变更后，旧 OPMC 组装运行不是当前源的验收依据。当前精确点的完整实发射密度检查在张量收缩前声明合法 Gram 数据，并对相同粒子的图规范动量标签作等权置换；这与任意运动学下的全符号收缩、积分及请求级资源验收明确区分，后者的未完成范围见 PLAN。

执行器在进程退出后继续逐块读取 stdout／stderr 至 EOF，每块仍计入输出预算；不会把单次缓冲读取误当完整结果。FORM Mathematica 格式的长十进制整数只在合法的反斜杠换行及缩进位置拼接，别名续行和其他反斜杠仍拒绝。真实 FORM 多块输出、精确回装、输出预算边界及通信清理已有限核验；失败携带本次有界通信诊断，仅留在当前调用内存中，不构成日志保存或跨运行参考。

`FORMBackend` 的资源配置允许调用者显式给出整数 `MaxTermSize >= 200`，单位为 FORM native words；两个执行入口均在独占作业输入首部写入同一配置，不修改全局 `form.set`，也不根据图号或失败自动调整。省略时使用 FORM 原生配置。提高该值可能连带扩大排序缓冲，不能把单项容量视为整个进程的内存上限。有限实测已核对两个入口的容量生效、超限失败、精确结果和清理；普通 exact-algebra 输出的换行先折叠为空格，保持词元边界，再通过既有语法和标识符检查回装。

### 3.3 紧凑 physical-polarization 收缩与单次调用内复用

SCET-II 的 massless physical-gluon completeness 物理定义仍是

```text
P^{mu nu}(k,r) = -g^{mu nu}
  + (k^mu r^nu + r^mu k^nu)/(k.r)
  - r^2 k^mu k^nu/(k.r)^2,
```

其中 reference vector 由模型显式声明，定义域要求 `k.r != 0`；通用代数层不得根据场名、图号或 sector 猜测该 projector。若在 cut kernel 构造时立即把每个 projector 展成 metric 与 rank-one 外积项，独立 cut-gluon projector 会在后续 Dirac/Lorentz selective distribution 中过早形成有限和式的 Cartesian product。应先按真实 Lorentz wires 完成收缩，再形成必要的标量和式，不能通过删项、改变 gauge 或把另一条 cut 当 spectator 来优化。

**本实现已进入当前提交基线，并通过下述有限范围验收；不代表完整请求或任意张量网络验收。** [Physics/SCETII/Cuts.wl](Kernel/Physics/SCETII/Cuts.wl) 将 completeness 保存成 `AlgebraRole -> "PolarizationProjector"`、`ProjectorKind -> "MasslessPhysical"` 的 rank-two `IRTensor`，显式携带 momentum、reference 和两条 Lorentz wires；[Lorentz.wl](Kernel/Mathematics/Lorentz.wl) 提供两个 vector components 的 sandwich、两个 projector 的完全收缩、外接向量的双 projector chain、自身 trace，以及先经 metric rewiring 后的精确收缩。pair／chain 使用有限 scalar rank-one decomposition，不先生成带指标的张量和式。实现按 tensor metadata 与显式声明的 symmetric bilinear space 工作，不读取 SCET-II 名称来选公式；复合 reference 通过逐项 vector-space 检查，未覆盖的开放网络不会被这些规则强行消费。

projector 入口拒绝未声明对称性的空间，并在 projector 的 trace／向量收缩公式化简之前检查已知的 `k.r = 0`，以 `SingularPolarizationReference` 失败；否则无定义的有理 tensor 可能被错误化成有限 trace。未知的标量积仍保持符号依赖，该检查不是任意运动学下 `k.r != 0` 的证明；调用者仍须保留相应定义域。variance、wire identity 和多重性沿用公共 Lorentz 校验，不用公式化简绕过索引约束。

`lorentzScalarProductValue` 是显式输入的纯双线性求值；`ReduceLorentzAlgebraIR` 在单次调用的 `Block` 内按完整 `(space, left, right)` 精确复用结果。键包含完整空间声明，而不只是空间名称；不同 basis products 不得共享值。调用在正常返回、`Failure` 或 abort 后恢复未缓存定义，不留下跨调用 memo table，也不持久化科学对象。该优化减少重复双线性计算，不改变约简结果、realization 身份、权重或迭代到固定点的语义，也不保证减小最终表达式或一般请求的峰值内存。

当前局部数学验收涵盖 vector sandwich、pair、trace、metric-rewire、chain 与复合 reference：先完整分配独立显式 completeness 对照，再将剩余 `IRScalarProduct` 作为共享的独立代数生成元，递归转换到 ordinary-scalar 环后核对精确差为零。`AlgebraEquivalentQ` 对不同有理因子化形式仍可能未能证明相等，其 Bool 不能替代有明确分母定义域的独立恒等式检查。单次复用还核对了不同空间声明的隔离以及成功／Failure／主动中止后的状态恢复，不将此结论外推为外部 worker 或进程故障验收。

本节 compact projector 的真实输入范围包含三粒子 cut、同一分支的两条嵌套普通传播子及对侧源双 gluon 发射。当前源码从原始 request／QGRAF 重建该 cut 的全部 indexed realizations，完成 Bare、rapidity、on-shell constraint reduction 和 `IntegralTaskIR` 构造；Bare 表达式中没有残留 compact projector。同一冻结请求其余 RV／RR 的完整组装来源覆盖见 §3.2a。on-shell 后仍有两个独立 Full transverse vectors，尚未实现它们的耦合解析积分；一般 projector 网络、新输入资源规模与完整物理闭合仍以 PLAN 为准。

已实现的典型调用关系如下；每条箭头均要求上一阶段成功，不能过滤失败后继续宣称贡献完整。

```text
model + source contract + CalculationRequest
    → CompileSCETProblem（内部单次解析）→ CompiledSCETProblem
    → CompileQGRAF36Job → RunQGRAF36 → ParseQGRAF36Output
    → BuildForwardGraphIRFromQGRAF
    → BuildCutGraphRecords
    → RouteCutGraphMomenta
    → CompileMeasurement + CompileCutStateKinematics
    → AssembleBareIntegrand → {BareIntegrandIR, ...}
对每个对象：
    → ApplyCutPhaseSpaceRegulator（仅适用模型）
    → ReduceCutPhaseSpace → OnShellPhaseSpaceIR
    → AssembleRegionSubtractions（有明确区域声明且算法适用时）
    → {原贡献, 带系数的 overlap/zero-bin 贡献, ...}
对每个待积分的 OnShell 贡献：
    → BuildIntegralTaskIR[contribution, compiledProblem] → IntegralTaskIR
对满足 §6.13a 的纯 on-shell 多横向任务（只变换表示，不执行积分）：
    → BuildCoupledTransverseRepresentation[task] → CoupledTransverseRepresentationIR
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
对满足正光锥坐标条件的纯相空间任务：
    → BuildPhaseSpaceParameterization[task, charts] → PhaseSpaceParameterizationIR
对只含一个 full transverse vector、实线性 position-space Fourier phase，且其余 transverse dependence 能由 §6.13 的局部 normalizer 证明为 scalar/radial 的参数表示（输入中的 longitudinal eikonal／ordinary propagator 可以在该证明过程中保真 scalarize，不要求预先已经是 scalar denominator）：
    → ReduceTransverseFourier[parameterization] → TransverseFourierReductionIR
对满足 §6.15 radial rational/Hankel scope 的 Fourier 结果（每个顶层项恰有一个匹配的 BesselJ 角核，剩余 prescription-free 径向依赖可精确映射为 `t=r^2` 一元有理函数，且任何非零 prescription pole 通过该节独立证明层）：
    → ReduceRadialBessel[fourierReduction] → RadialBesselReductionIR
若随后只剩一个 scalar parameter 且 theta support 可证明为单一有限开区间：
    → BuildScalarEndpointParameterization[radialReduction, x]
    → ScalarEndpointParameterizationIR
若该 scalar endpoint 集合满足一般 regulator 下的 endpoint convergence 与 exact scalar-moment 条件：
    → EvaluateScalarEndpointIntegrals[sources, requirements]
    → AnalyticIntegralEvaluationIR
积分端点的收敛证明保留一般正则化参数；对应数学范围见 §6.17。正则化参数展开不属于当前 bare route。
对满足 Euler 参数多项式条件的明确 family integral：
    → EvaluateOneLoopEulerIntegral[problem, integral, requirements]
    → AnalyticIntegralEvaluationIR
对 projection 的全部 subfamily problems 已分别完成 exact reduction，且所有实际 masters 都有精确解析对象，或各 reduction 本身 master-free：
    → BuildIBPMasterEvaluation[projection, reductionResults, evaluations]
    → IBPMasterEvaluationIR
```

这里没有表示整个物理请求已经解析闭合的箭头。通用 `ExpandRegion[expression, region]` 与对整个相空间对象的 `ExpandPhaseSpaceRegion[source, region]` 也不是同一个入口：前者操作显式数学表达式，后者同步相空间相关字段。

## 4. Resolve、Compile 与规则数据所有权

### 4.1 当前请求的解析边界

`CompileSCETProblem[model, sourceContract, request]` 与 `CompileRuleDatabase[model, request]` 直接接收当前 `CalculationRequest`，经同一私有 `resolveCalculationContext` 解析，在本次调用内共享请求契约、power counting、coupling bookkeeping 与派生 specification。编译器不接受另一份独立 specification 作为并行输入。

`ResolveCalculation[model, request]` 是显式检查入口，返回 `ResolvedCalculationSpecification` 视图。编译结果中的 `CalculationSpecification` 也是视图，不是编译器接受的第二份输入。改变 model、source 或 request 后重新编译；源码改变后必须从新的 Wolfram kernel 加载当前工作树，不能沿用先前内核中的定义。

`BuildIntegralTaskIR` 是另一公开 IR 边界：它从传入的 compiled problem 重建请求，并用同一个 resolver 核对其 specification 视图。这项保护保留，不能只因对象具有 compiled head 就信任手工改写的派生字段。

`CalculationParameter[request, id]` 验证参数列表并返回唯一参数声明；缺失参数、重复 ID 和非法声明返回 Failure。Example 不再自写参数查询与重复项检查。

### 4.2 声明与有限实例分开

[BulkRules.wl](Kernel/Calculation/BulkRules.wl) 根据已声明的 `BulkVertexFamily` 和当前 coupling budget 生成有限重数的规则；`SourceOperators.wl` 与 `WilsonLines.wl` 从源/发射声明生成 source kernel terms 和 `SourceVertexCatalog`。这里的 catalog 是当前调用中的内存对象，不是磁盘 catalog，也不作为下次运行的参考答案。

`RuleDatabase` 中三类编译数据以索引保存：

| 索引 | 内容 |
| --- | --- |
| `BulkRuleIndex` | 当前编译的 bulk propagator/vertex 实例，包括有限 family 实例。 |
| `BulkBranchOverrideIndex` | 具体 rule/AntiT branch 的显式 override kernel。 |
| `RapidityPrescriptionIndex` | 唯一 ID 对应的完整 rapidity prescription 声明。 |

编译先检查重复 ID、source rule 冲突、override 的唯一性及引用，再建 Association，避免键覆盖掩盖冲突。需要 bulk 列表视图时从索引投影，不在数据库中独立维护另一份实例列表。公开查询包括 `BulkKernelForBranch[database, ruleID, branch]`、`RapidityPrescriptionIDs[database]` 和 `RapidityPrescriptionFor[database, id]`；内部列表 getter 不作为额外公共 API。

`CompiledSCETProblem` 当前仍携带 `Model`、`RuleDatabase`、`CalculationSpecification`、`SourceContract`、`SourceVertexCatalog`、`RapidityRegulatorContext` 及区域元数据。模型保留物理声明，数据库保存编译实例；不能将 finite family 实例再当作 family 声明编译。区域元数据也在 compiled problem 中供当前消费者读取，因此不能笼统宣称“整个 problem 已无任何重复元数据”或“Model 已从对象删除”。这些关联结构由编译器一并构造，不支持调用者独立改写副本后仍将它们视为一致。

### 4.3 Scalar/vector 与 detector 量纲

[IR/Core.wl](Kernel/IR/Core.wl) 的 `IRScalarParameter`、`IRExternalVector` 保持惰性。公开 validator 与 `IRScalarParameterExpression` 处理声明结构；读取表达式不代表完成了任意定义域、假设或物理一致性的证明。

[Dimensions.wl](Kernel/Mathematics/Dimensions.wl) 通过私有的局部环境收集当前 scalar/vector 声明，包括根节点声明，再遍历支持的数学结构。完整 detector 构造中 geometry 与 light-ray 权重共享环境；重新进入公开构造器会重新处理输入。合法 numeric scalar 无额外单位，零具有多态量纲；未知符号或结构不会默认为无量纲。

Geometry 的 LorentzSpin 接收完整 `IRScalarParameter`，由通用 geometry 解析统一验证，Domain／Assumptions 不在 Example 中丢弃。权重计算内部读取其表达式。HardScale 质量维数为 1、Position 为 -1，Dimension、LorentzSpin 和 light-cone direction 为 0。当前量纲检查器是内部实现，尚无面向任意 Bare 子对象的统一总维数证明 API，也不能把仅有结构 head 当成空间或数学域的完整合法性保证。

### 4.4 结构计数与整图 Born 相对 R/V 分类

[Calculation/Contributions.wl](Kernel/Calculation/Contributions.wl) 的 `ContributionMetadata` 明确为 `MetadataScope -> "CutGraphStructure"`，记录整张 cut 图的结构，**不自动给出物理 R/V 类别**。`CutParticleMultiplicity` 是所有 cut 粒子的总数；`BranchLoopOrders -> <|"T" -> ..., "AntiT" -> ...|>` 是两个完整分支的圈数；`TotalBranchLoopOrder` 是它们的和，不是虚传播子条数。`ForwardGraphLoopOrder` 与 `PerturbativeOrder` 各保留其原有含义，不能混成 EFT power counting。

`StructureTag` 的格式明确为 `CutParticles=...;BranchLoops(T=...,AntiT=...)`；`Tags` 只含该结构标签、`HasCutParticles`／`HasBranchLoops` 和 region 标签。`SelectContributions` 仍支持结构 association 查询或上述标签；把 `Born`／R/V 字符串或 `WholeContributionClass` 查询误交给它会返回明确失败，不会返回一个看似合法的空列表。Bare 与 IntegralTask validator 按当前元数据构造器重建检查字段、总数和标签的一致性，而不只检查它是不是 Association。

[Calculation/ContributionClassification.wl](Kernel/Calculation/ContributionClassification.wl) 提供 `ClassifyCutContributions[cuts, bornCuts]`，返回与输入逐一对应的分类记录，**不修改 cut 图，也不写入积分路由**。两个参数都必须是完整 `CutGraphIR` 列表；调用方从当前同一物理通道完整生成 Born 列表，函数不代替 Born 生成、物理通道匹配或全集完备性证明。当前适用范围是两侧连通、Born 两侧均为树图、Born 参照具有一致 multiplicity／forward loop order／coupling bookkeeping 的原始贡献。函数从 retained forward graph 和原始 cut partition 重建 canonical marking，核对全部顶点、cross edges、cut particles、分支圈数及元数据，并检查目标与 Born 的 problem／cut scheme／momentum-space context 一致。空 Born、混合不相容参照、loop-induced Born、重复身份、分区或计数篡改、非原始 region contribution 均明确失败；这些情况不能靠标签猜测处理。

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

`PrepareBareIntegrandAssembly` 只构造并校验 source／bulk／virtual 的局部 choice groups、cut measure、测量、运动学和其他共享数据，不物化 choice groups 的 Cartesian product；上下文只在本次内存计算中使用，不是磁盘 cache 或可复用科研中间结果。`BareIntegrandRealizationCount` 从各 choice group 的基数精确计算 mixed-radix 空间大小；`AssembleBareIntegrandRealization` 由索引直接解码一个组合，再走唯一的 realization 组装实现。这个计数只陈述有限选择空间的基数；某个具体 realization 后续若违反 attachment、代数或 IR 一致性，仍必须以 `Failure` 失败，不能由计数推定成功。

需要一次得到完整列表时，公开便利入口仍是：

```wl
AssembleBareIntegrand[
  baseIntegrandID, compiledProblem, cutGraph, routing,
  compiledMeasurement, compiledKinematics
]
```

它内部使用上述同一个 prepared context 和 indexed implementation，公共准备只做一次，成功结果始终是 `BareIntegrandIR` 列表。每个 realization 固定 source term、ray/attachment、bulk rule/slot 与 virtual propagator/slot 的选择。内在的模型 Bose sum 或代数加法不等于不同 realization 可以合并。即使两个结果表达式相同或都为零，仍保留其身份、来源和权重。

[Assemble.wl](Kernel/Calculation/Assemble.wl) 在 choice-group 构造处检查组件身份和 choice key 唯一性，在每个 Bare 对象构造处执行完整 IR validator。批量入口对已准备上下文使用同一个内部 indexed 实现，不逐项重新扫描全部 choice groups；首次组装失败即停止并返回原始 `Failure`，不是删去失败项后的成功列表。集合形成处按 mixed-radix 索引逐项重建轻量 expected key，与输出的 realization key 精确对应，并检查对象 ID 和 key 的数量及唯一性；不为 coverage 再保存完整 expected-realization records。source-ray 枚举在生成时满足字段约束，字段多重集合的比较不依赖首次出现顺序；cut 分支枚举先传播同色连通分量的 anchors，只枚举未确定分量，保留连通性检查、冲突约束及失败传播。

公共 matrix element 的复用只在展开后的测量及外部测度／运动学因子为无指标的中心标量时成立；仅仅不含 `IRCutStateOperator` 不足以作此判断。`MatrixElementReusableQ` 在准备阶段从实际结构计算，`ReductionProvenance.MatrixElementReuse` 记录所用数学分解。带状态算符、指标或非交换结构的输入仍独立约简完整测量表达式。测量是否应用状态算符的构造和 validator 都检查展开后的测量定义，避免隐藏在定义中的状态算符漏检。

### 5.0 显式 Wick 配对、伴随及 Wilson 路径

`Mathematics/Statistics.wl` 从已经排序的 Grassmann occurrences 计算所有 Wick 配对的交叉奇偶性，并加上相对于每条二点核声明次序的反转次数。虚传播子用 `WickContractionOrder` 指定 slot 次序；正能量 Wightman cut 用该字段指定分支次序。模型提供核的定义次序，Calculation 将选定 slot/ray 映射为实际端点，Mathematics 只计算排列奇偶性。闭合虚费米圈的负号由该计算得出，不再对跨越 cut 的环统一额外乘 `ClosedCycleFactor`。该旧字段和旧符号算法已移除。`StatisticsConvention` 的当前字段为 `BranchOrder`、`ExternalSourceOrder`、`PairingCrossingFactor`；当前真空矩阵元的场序列采用 AntiT 在左、T 在右。

`bulkRuleDataForBranch` 在取伴随时同时反转场 slot 次序、重排 slot permutations 与有序二点核声明；只转置矩阵而保留原 Grassmann 次序是不合法的。source 的伴随继续从原算符生成，不能另抄一份 AntiT 顶点。

`BuildFundamentalWilsonEmissionKernel` 的 `GeneratorOrdering -> Forward|Reverse` 控制有序生成元而不改变路径积分的累计动量。`SCETIISemiInfiniteWilsonEmissionRule` 从显式 Future/Past 支撑与 adjoint 布尔值推导耦合符号、pole 和生成元次序。累计 j 次发射的分母保留 `BoundaryWidthWeight=j`；这是每次路径插入带 `exp(-delta s)` 后正路径间隔换元的结果。遇到累计动量零时，不能把该字段丢掉再用 `1/(0+i0)` 作普通标量运算。

以上是当前未提交工作树的接口。已有源的后续重新验收按 PLAN 执行，不把先前实现的检查结论当作当前物理结果。

### 5.1 当前计算字段

完整必需键和结构要求以 [IR/Integrands.wl](Kernel/IR/Integrands.wl) 中的 `bareIntegrandRequiredKeys`、`bareIntegrandValidation` 为准，不在文档复制一份可独立漂移的 schema。重要职责如下：

| 数学事实 | 当前存放位置/含义 |
| --- | --- |
| 归约前、代数归约后、当前表达式 | `RawExpression`、`AlgebraReducedExpression`、`Expression`；对应不同变换阶段，不可互相替代。matrix-element 对应字段同理。 |
| 实际选用的规则与统计选择 | `ActualRuleProvenance`、`SelectedSlotData` 与 `RealizationKey`；候选是否可选在作出选择的边界检查。 |
| 逐粒子 cut measure | `CutMeasureData` 的各记录保存 `ParticleID`、`CutRuleID`、当前 `Measure`；总 cut measure 从这些记录推导。 |
| 积分域与路由 | `IntegrationMomenta`、cut/T/AntiT momentum bases、路由及运动学数据。virtual loop 域与其归一化有独立职责，不能重复乘入 cut measure。 |
| 未积分的其他物理数据 | 测量、参数、权重、cut particles、open indices、规约依据和问题/来源标识。 |

Bare 顶层只接受当前 schema；`Status`、`Measure`、`CutPhaseSpaceFactors`、`RuleProvenance`、`ZeroJustification`、`SelectedRealizationFactors` 都不是合法顶层字段。调用者必须使用当前结构。`CutRule` 声明中的 `PhaseSpaceFactors` 仍是模型 cut 授权的一部分。

`CutMeasurePhaseSpaceFactors[records]` 从记录中的当前测度提取 `IRCutPhaseSpaceFactor` 声明；合法空列表返回空列表，非法记录/异常数学值返回失败。原始 cut 因子在规范和式的每个非零加法项中须完整出现，单个乘积不得重复计入；不能对整棵和式树累计次数后误拒绝合法的分配律展开。

### 5.2 允许的数学处理与零

组装可进行指标绑定、branch conjugation、color/Dirac/Lorentz 代数、state sum、已声明的基底关系、数值系数整理与 dummy alpha-renaming。它不选择相空间坐标、不做 region expansion、不执行积分，也不依据积分 scaleless 的结论提前删除图。

`Expression` 中实际归约得到的 `IRScalar[0]` 可以保留为零贡献，但对象不再独立存一份 `ProvenZero` 状态或重复的 zero witness。用户手写零或 provenance 不能充当“已执行过归约”的证书。Raw 数学表示和必要积分域仍有意义；一个贡献为零更不证明总物理量已经求值。

`ValidateBareIntegrandIR` 检查当前裸动量表示，不适用于已坐标化对象；`IRPhaseSpacePlus` 等坐标不能混入 Bare 契约。

## 6. SCET-II rapidity 因子与相空间阶段

### 6.1 Cut 授权，不是 source attachment 授权

[RapidityRegulator.wl](Kernel/Physics/SCETII/RapidityRegulator.wl) 提供 Becher–Bell prescription 与 binding；[Cuts.wl](Kernel/Physics/SCETII/Cuts.wl) 声明适用 cut 因子。Compile 解析唯一活跃 prescription，绑定 scale/exponent，保存带 `IRCutMomentum` 占位符的 kernel/template；完整 prescription 在 `RuleDatabase` 索引中拥有唯一的编译存放位置。

`ApplyCutPhaseSpaceRegulator[bare, compiledProblem]` 位于 [CutPhaseSpaceRegulators.wl](Kernel/Calculation/CutPhaseSpaceRegulators.wl)。它只消费 Physics/Compile 已声明并编译好的 prescription、binding 与 cut-local placeholder：重新核验 Bare 契约、问题标识以及 compiled context 与 `RuleDatabase` 中权威 prescription 的关联，再对当前 cut declarations 建立替换规则，同步更新 `Expression` 与 `CutMeasureData`。Calculation 不根据模型名、field/source sector 或图标签推断 regulator，也不在每个因子内重新解析整套数据库。

此入口拒绝把已物化对象再次施加 regulator，包括已经写入空 `RapidityFactors` 的无操作结果；它不是幂等函数。无活跃 binding 但仍有 cut declarations 时失败，source attachment 不能越权授予 Becher–Bell 因子。纯 virtual edge 不附加 real-cut regulator；mixed real–virtual 图中的真实 cut 不因此被跳过。

问题标识与 context 关联检查不是跨任意编辑模型的完整一致性证明。调用者须传入生成该 Bare 的同一当前计算问题，而不是把同名对象视为可互换。

### 6.2 Bare 到 OnShellPhaseSpaceIR

`ReduceCutPhaseSpace[bare]` 使用对象中的 `LightConeBasis`；`ReduceCutPhaseSpace[bare, basis]` 使用显式 basis。公开 Bare 入口先校验输入，再从 `CutMeasureData` 构造总 cut measure，调用通用相空间数学，最终返回 **`OnShellPhaseSpaceIR`**，不返回携带相空间坐标的 Bare。

[Calculation/PhaseSpace.wl](Kernel/Calculation/PhaseSpace.wl) 负责阶段连接；[Mathematics/PhaseSpace.wl](Kernel/Mathematics/PhaseSpace.wl) 负责支持的 on-shell 参数化、线性约束消元、Jacobian 和支持条件。缺少所需基底或约束尚未化简时，结果可保留 `Unreduced` 与诊断，不能据 `OnShellPhaseSpaceIR` head 或顶层 `Normalized` 判定约束已解决。

`CutStateKinematics` 现在把等式约束与 phase-space support 分开声明。`CutStateMomentumConstraint` 仍生成 delta 型等式；`CutStatePhaseSpaceSupport[mode,data]` 只接受 light-cone projection，`data` 明确给出 `Selection`、`Aggregation -> "Sum"|"Each"` 与 `UpperBound`，并在当前 cut/routing 上物化为 `IRTheta[UpperBound-projection]`。support 与 rapidity prescription 是两个独立契约：support 改变积分域，不授予、选择或修改任何 regulator。编译后的 provenance 保留 support 的 mode、聚合方式、上界、实际选中动量和 theta 表达式。

相空间坐标化会把显式 `IRTheta` 与线性约束生成的 theta 一并保存在 `SupportFactors`，并对零 numerator 从 raw witness 恢复 support，避免代数零项擦除积分域。OPMC 当前默认 `PhaseSpaceSupport` 是 Soft cut 粒子总 `n·p` 的上界 `Q`；一圈 soft cut 因此得到 `theta(Q-k_s^+)`，经 `q=Qt/(1-t)` 紧致化后精确化为 `0<t<1/2`。

当前相空间实现在同一次约化中从完整原始表达式、积分动量、参数和运动学规则提取一次已占用坐标名，保序去重后供各加法项及完整 cut records 的碰撞检查使用。复用范围仅限这次调用的固定源数据；改变输入后重新提取，不跨调用缓存。各项的 cut、支撑、约束和 Jacobian 判定仍分别执行，不能因共享名称集合而合并不同积分域。

当前阶段连接实现还共享一次原始表达式的 typed denominator occurrence 提取，再分别按 T／AntiT 的实际 momentum basis 判定依赖。三类分母的原类别顺序、类内顺序、嵌套 occurrence、eikonal 内部处方及最终去重保持；两侧 basis 都为空时不构造该列表。`All` 仍独立扫描原始表达式与测度，不能用某一分支的子集替代完整处方来源。

`NormalizeOnShellPhaseSpace[bare]` 调用上述变换。对已经是 `OnShellPhaseSpaceIR` 的输入，`NormalizeOnShellPhaseSpace` 和单参数 `ReduceCutPhaseSpace` 直接返回对象；这些 identity 分支不重新计算，也不提供对任意手工编辑 OnShell 对象的全量验证。

OnShell 对象的 `Expression`、物化 `Measure`、积分变量、参数化、约束、支持条件及 measurement/rapidity 因子描述当前表示；同时保留构造完整积分任务所需的逐粒子 `CutMeasureData`、cut/T/AntiT momentum bases、从归约前当前表达式提取的 `PolePrescriptions`、`SourceMomentumMap` 与 `ProblemID`。来源位于一个 `Provenance` 区域，包括必要的 realization 来源；先前表示或来源数据不能冒充当前坐标表达式。相空间参数化仍没有求出剩余积分。

`calculationPhaseSpaceSourceData` 在 cut 坐标化之前就从完整 `IntegrationMomenta` 构造 full integration variables。纯虚贡献以及代数零的贡献也必须保留积分域。`IntegralTaskIR` validator 核对虚 loop basis 是否被顶层 full variables 或显式子积分变量覆盖，不能以没有 real cut 为由漏掉虚积分。每条 on-shell chart 记录完整 `LightConeBasis` 以便后续 source reconstruction。

### 6.3 Region 与减除项

模型在 `PowerCounting.wl`、`Regions.wl` 中声明 scaling、binding kind 和 overlap 关系。[Calculation/Regions.wl](Kernel/Calculation/Regions.wl) 从当前 cut/routing/OnShell 数据解析适用目标，生成所需非空目标子集的 region limits；[Mathematics/Expansions.wl](Kernel/Mathematics/Expansions.wl) 只按显式 scaling 操作数学表达式。

`BuildZeroBinContributions[problem, source]` 生成 overlap 项，不赋最终 inclusion-exclusion 系数；`AssembleRegionSubtractions[problem, source]` 由 [RegionSubtractions.wl](Kernel/Calculation/RegionSubtractions.wl) 对子集阶数赋予 `(-1)^|S|`，并将原贡献放在返回列表中。它不是积分器，不保证未解决的约束变成已解决，也不证明 integrated zero-bin、regulator cancellation 或重整化完成。

`SupportFactors` 是当前积分域的一部分，不参与被积核的 homogeneous leading-term 替换。区域作用先对表达式、measure 与 measurement／rapidity witnesses 做同一个精确坐标正规化；从表达式和 measure 中剥离可证明共有的 support，再展开核并恢复 support，最后执行约束换元。`RegionExpansion["SupportTreatment"]` 为 `"InheritedSourceDomain"`。不能把 `theta(Q-k)` 换成 `theta(Q)`，也不能凭 numerator 为零丢弃域的声明。子集符号只用不改变变量身份的标量正规化；只对表达式调用会 alpha-rename 哑动量的 `CanonicalizeAlgebraIR` 是不合法的，除非同时转换变量、measure 和全部 witness。

Math 的区域作用支持明确声明的单坐标仿射缩放：若 `c+a x` 的幂为 `p`，完整作用为 `x(lambda)=(lambda^p(c+a x)-c)/a`，不是把 `x` 错当作小量。正负有理倍数的向量共享同一缩放；冲突声明被拒绝。首项相消后只在完整形式缩放能重构成精确有理函数时，按分子分母最低幂求下一项；仅有 `LeadingRules` 而无精确余项信息时不使用这一证明。耦合仿射坐标、非不变中心和未证明非零的中心仍明确拒绝。

Fourier 对偶坐标的幂由 Physics 的 `DualCoordinateScalings` 显式声明，并在 Calculation 绑定当前几何对象。SCET-II 从其 transverse momentum power 推导相反的 position power，保持对偶配对；Math 不再因一个 `IRExp` 含 position 对象就猜测或跳过指数的缩放。依照声明仍出现 essential exponential 的输入继续失败，不擅自把测量换成一。


### 6.4 IntegralTaskIR：完整待求值积分任务

[IR/IntegralTasks.wl](Kernel/IR/IntegralTasks.wl) 定义 `IntegralTaskIR` 与 `IRDeclaredIntegral` 的当前契约；[Reduction/IntegralTasks.wl](Kernel/Reduction/IntegralTasks.wl) 的 `BuildIntegralTaskIR[onShell, compiledProblem]` 从当前 `OnShellPhaseSpaceIR` 和经重新校验的 calculation request 合成完整待求值任务。OnShell 提供当前表达式、坐标化测度／支持、cut 信息、分支 momentum basis、pole、regulator/measurement 数据、source Fourier 路由和 realization provenance；request 补回一般参数的 Domain／Assumptions、regulator 的有序极限与展开阶以及目标阶段／最终解析对象。两者的 problem identity 不一致时直接失败。

任务把积分语义按 integration、parameters、cut、poles、regulators、transforms、expansion targets、calculation target、contribution identity 和 provenance 分组；完整字段约束以 `ValidateIntegralTaskIR` 的当前实现为准。`Expression` 是当前真正待积分的完整表达式，现有 `Measure`、support factors、rapidity factors 和 measurement/Fourier weights 是可审查的语义 witness，任务分别标记它们 **`IncludedInExpression`**；后端不得再次相乘。这样保留显式测度和支持信息，又不会把 witness 当成第二份数学因子。

`IRDeclaredIntegral[variables, domains, integrand, properties]` 只表示表达式中显式声明、尚未求值的子积分；其 validator 要求变量、积分域、每个变量的维数和 measure 语义完整。它**不表示** IBP 选出的 master basis。当前公共 IR 中也不再保留 `IRIntegralMaster`／`IRRadialIntegralMaster` 这类会与未来 master-basis 语义冲突的声明积分名称；未来若引入 IBP master，应使用独立且可验证的表示，而不是复用 `IRDeclaredIntegral`。

`BuildIntegralTaskIR` 不执行积分、不因 `Expression == IRScalar[0]` 推断 integrated scaleless zero。区域展开后的 `OnShellPhaseSpaceIR` 可以作为任务来源，区域和减除 provenance 会随任务保留；积分任务之间是否具有当前已证明的数学等价性由下一节的独立比较器判断。

`BuildIntegralTaskIR[onShellList, compiledProblem]` 是批量入口：先按实际域、测度、cut、regulator、measurement、参数与 region 语义严格分组，再经 `AggregateOnShellPhaseSpaceContributions` 精确求和。不同数学语义不合并；重复 source identity 被拒绝。聚合保留所有原 realization 的 source records，重新从和式提取 pole 数据，不把 `SourceCount` 或 gauge-complete 标签当作证明。该入口把同一合法 cut 的规范相关项在 Fourier／radial 变换前组合；不同 cut 尚无可证明的公共坐标时继续作为不同 task，不按物理过程名称强行合并。

从此进入纯相空间 chart 时，`BuildPhaseSpaceParameterization` 核对 Expression／measure／support／rapidity／measurement 中的每个哑动量和 plus 坐标均由当前 integration variables 绑定。`UnboundPhaseSpaceCoordinates` 是失败，不是 scaleless zero。`Bare` 的原 contribution 集合与 `AssembleRegionSubtractions` 得到的含减除集合仍是不同对象，调用者必须明确选择。

### 6.5 IntegralEquivalenceResult：非 Bool 的完整积分等价性

[Mathematics/IntegralEquivalence.wl](Kernel/Mathematics/IntegralEquivalence.wl) 提供 `CompareIntegralTasks[left, right]`。输入先分别通过 `ValidateIntegralTaskIR`；非法对象返回 `Failure`。合法比较返回 `IntegralEquivalenceResult[status, data]`，其中 `status` 是 `"ProvenEquivalent"`、`"ProvenDifferent"` 或 `"Undetermined"`。因此一般“没有证明为零／没有证明相同”不会通过 Bool `False` 被提升为“已证明不同”。底层 [Equivalence.wl](Kernel/Mathematics/Equivalence.wl) 的 `AlgebraEquivalentQ` 仍只是代数正向证明工具；其非成功结果在积分层默认保持未定，除非存在独立的直接语义冲突或显式标量不等证据。

比较分两层。第一层只把积分变量按当前位置 alpha-normalize 后比较变量数、cut 粒子数、声明子积分数和分母族；这只是 topology／denominator **candidate** 过滤，匹配本身不构成等价证明，候选不匹配当前也返回 `Undetermined`。第二层才比较完整任务：积分变量的 role/domain/dimension、measure/support 及 `IncludedInExpression` 语义、参数 Domain／Assumptions、声明子积分、cut／正能量相关数据、T／AntiT pole、regulator 与有序展开、source Fourier／measurement 权重、请求目标和 region 分支，再证明完整 `Expression` 相容。

当前比较器可证明的非平凡变量变换只有**按变量记录顺序的一一 dummy 重命名**：源和目标变量不得发生捕获／置换碰撞，role/domain/dimension 必须相同，证据显式记录 substitution、`Jacobian -> IRScalar[1]`、domain/dimension/orientation preserved。一般变量置换、momentum rerouting、constraint rewrite 或其他 Jacobian／边界问题没有当前证明时返回 `"Undetermined"`；需要扩展时按 [PLAN.md](PLAN.md) 的真实任务缺口实施。

`ContributionIdentity`、provenance 和 diagnostics 用于追踪来源，不要求两个数学相同的任务拥有同一 ID。`ProvenEquivalent` 的结果同时携带左右 identity 与所用 transformation evidence，因而后续可以在不丢失原贡献映射的前提下复用同一数学任务。直接的参数域／变量维数、cut 物理语义、pole、regulator factor／binding／prescription、transform kind、requested target 或 region 分支冲突会给出 `"ProvenDifferent"` witness；需要尚未支持的变换证明则给出 `"Undetermined"` reason。

### 6.6 TransformEvidenceIR 与后端输入资格

[IR/TransformEvidence.wl](Kernel/IR/TransformEvidence.wl) 定义 `TransformEvidenceIR`、`CoefficientDomainIR` 和 `BackendInputQualificationIR` 的当前验证契约；[Reduction/TransformEvidence.wl](Kernel/Reduction/TransformEvidence.wl) 从 `IntegralTaskIR` 中提取本次运行真实发生的变换证据。`TransformEvidenceIR` 必须显式携带 source／target representation、substitution、Jacobian、domain、orientation、branch conditions、boundary-term 状态、provenance 和 diagnostics。只有这些证明义务均不处于 `Unproven`／缺失状态时才允许 `Status -> "Qualified"`；`Unqualified` 必须说明原因，不能携带一个貌似已完成的目标表达式来绕过证明。

当前可从任务中提取或由显式转换构造的 qualified evidence 如下；正光锥紧致化与横向 Fourier/Bessel 的独立证据分别见 §6.11、§6.13。相空间的 exact linear constraint elimination 直接复用其 coordinate rules、pivot determinant、Jacobian factors 和正能量 theta；positive-energy on-shell light-cone parameterization 复用 momentum rule、`PlusDomain -> "Positive"`、`TransverseDomain -> "Full"` 与 `1/(2 p^+)` Jacobian；canonical momentum routing 只证明**当前 canonical construction** 的 basis／routing 来源，不等价于任意两个积分之间的 momentum rerouting；position-space source 的 `FourierWeightDeclaration` 仍只证明权重已经进入当前表达式，而 `FourierBesselTransform` 只有在 §6.13 的单 transverse 标量径向 scope 中才真正执行角积分；`IBPFamilyProjection` 则只在下述 full-virtual general-polynomial scope 内证明完整任务到后端中性 IBP family 的精确因子化、全部 loop-loop／loop-external scalar-product bindings、Jacobian、分母正规化 branch、boundary 和来源映射。

`TransformClassQualification` 明确区分能力边界：当前 constraint/on-shell/routing/weight declaration 与本文限定的 IBP、坐标、Fourier、radial、scalar-support 及 ordered endpoint 变换可以 qualified；一般 `MomentumRerouting`、`ReverseUnitarity`、测量／regulator 到 cut-propagator 的转换不因对象 head 存在而自动获得证明。各变换的 `Implementation` 指向当前负责源任务检查与证据组装的入口；具体计算内核位于 `Mathematics`。尤其 radial 结果不保证含 `IRBesselK`，endpoint 资格须按 §6.17 重新检查，不可从上游成功状态推断。

[Mathematics/CoefficientDomains.wl](Kernel/Mathematics/CoefficientDomains.wl) 提供系数分类与 `QualifyFiniteFieldInput`。`RationalFunction` 当前明确表示**声明变量／参数上的有理函数，且分子、分母多项式的数值系数只允许 Integer/Rational**；`Pi`、`E` 等精确超越常数不会被当作有理系数，精确非实复常数进入 algebraic-extension 类而不直接取得有限域资格。常数分母（例如 `1/2` 的分母 `2`）只涉及坏素数采样策略，不标记特殊运动学退化；只有依赖声明变量／参数的分母才产生 `SpecialKinematicDegeneracyRisk` 和相应排除条件。有限域策略中的 `IndependentExactSamples` 仍只是请求的检查数量，不是已经执行独立验证的证明。

`CoefficientDomainIR` 与 `BackendInputQualificationIR` 这类**资格对象本身**只回答“当前数学数据是否满足某类后端的输入前提”，不执行 reverse unitarity、IBP、FiniteFlow、Fourier/Bessel 或 MB，也不缓存任何积分答案。`TransformEvidenceIR` 则可以由已经实际执行的数学变换产生；例如 §6.13 的 `ReduceTransverseFourier` 执行角向 Fourier/Bessel 后返回 qualified `FourierBesselTransform` evidence。两者不能混淆：资格标签不产生数学变换，而实际变换也必须在完成后再由 evidence 记录并验证。后端接入必须从真实完成的 `Qualified` transform evidence 与 `Eligible` coefficient input 继续，不能把 `Undetermined` equivalence、candidate denominator match 或版本探针升级成数学许可。

### 6.7 FORM／TFORM exact-algebra 后端

[Mathematics/CoefficientDomains.wl](Kernel/Mathematics/CoefficientDomains.wl) 的 `QualifyFORMExactAlgebraInput[expression, requirements]` 为 FORM 建立独立的 `BackendInputQualificationIR["FORMExactAlgebra", ...]`。当前 scope **只接受 exact Laurent polynomial**：变量与参数必须显式声明为标量 symbol，完整表达式须属于 `RationalFunction`，展开后只含整数／有理数、已声明 symbol、加乘与 symbol 的整数次幂。一般多项式分母、分布、特殊函数、一般幂／指数、浮点数、未声明 symbol 或显式零分母均在资格阶段给出 `Ineligible`，不能等到 renderer 再丢结构。`QualifyFORMIntegralTaskInput[task]` 先验证 `IntegralTaskIR` 并构造当前 transform evidence，再对任务的**完整 Expression**做相同资格检查；它不会从一个 distributional/cut 积分中抽取“看起来像系数”的局部因子来绕过任务语义。

[Backends/FORM.wl](Kernel/Backends/FORM.wl) 提供 `CompileFORMExactAlgebraJob[workID, expression, requirements, backend]` 与 `RunFORMExactAlgebra[job]`；requirements 包含 Variables 和 Parameters。Compile 从原表达式生成本次局部资格与渲染数据，返回只含 Expression、Requirements、Backend 的作业。Run 重新从这些权威输入派生本次上下文，不读取外部提供的 Status、OrdinaryExpression、AliasData 或 Script；未知作业字段被拒绝。固定通信文件仍为 `eftrix-form.frm`，严格解析机器输出，成功／失败／中止时清理通信文件。FORM/TFORM worker、独占目录和显式可执行文件的约束不变；该入口不执行 IBP 或积分求值。

当前 FORM exact-algebra 接口以官方 **FORM v5.0.1**（release commit `7913cfb4559660cefedf1f8b04a06e8677f3477c`）作为已验证版本基线；真实验收覆盖 FORM 与 TFORM 的 exact Laurent 展开和结果解析。adapter 不依赖固定安装目录，实际 executable 由当前 backend 配置显式提供。完整 OPMC distributional 任务不会仅因 FORM 可用就获得该后端资格。

所有 native backend 执行都必须与当前 `/workspace/EFTrix` 源码身份一致；外部二进制存在本身不允许加载其他源码根或跳过当前资格检查。

### 6.8 IBP family、C2 投影与 Blade＋FiniteFlow

[IR/IBPReduction.wl](Kernel/IR/IBPReduction.wl) 定义后端中性的 `IBPIntegralIR`、`IBPReductionProblemIR`、`IBPReductionResultIR` 与 `IBPFamilyProjectionIR`。`IBPReductionProblemIR` 保存一个一般多项式 scalar-product family 的维数、propagators、loop/external momenta、运动学、sector、cut/prescription、targets、parameters、boundary、transform 和来源语义；具体后端再收紧自身可接受的 family。一个 `IBPFamilyProjectionIR` 保存 `Problems` 列表，因为同一个完整 source kernel 经受检部分分式后可以对应多个独立 subfamily；仅在保留 prescribed denominator 为独立形式生成元时，完整 scalar kernel 已精确等于零的情况下，才允许 `Problems -> {}`、`IntegralCombination -> 0`，不制造零积分的假 family；同时仍保存原 `IntegralTaskIR`、外部因子、完整 loop integrand、跨所有 subfamilies 的 `IntegralCombination`、loop/external/scalar-product 映射、transform evidence、verification、provenance 和 `IntegralNormalization`。`BuildIBPFamilyProjection` 在构造完成时调用一次完整 `ValidateIBPFamilyProjectionIR`；显式 validator 仍会从 `SourceTask` 和保存的数学证据重新做完整重构检查。已经持有 projection 对象时，`IBPFamilyProjectionProblems[projection]` 对非空 problem-list 检查结构并提取全部问题；对空列表则必须重建完整零投影证明，不能把缺失 family 当零。非空列表的字段读取不重复整套 projection reconstruction；需要验证不受信任或可能被手工改写的 projection 时必须显式调用 `ValidateIBPFamilyProjectionIR`。`IBPFamilyProjectionProblem[projection]` 只在列表恰有一个问题时返回该问题，多 family 时以 `UniqueIBPFamilyProjectionProblemRequired` 拒绝。当前 family integral 明确采用裸 Minkowski `d^D l` 约定；源任务 `Measure` 作为 `IncludedInExpression` 已由精确投影因子化吸收到 `ExternalFactor`／`IntegralCombination`，后续解析 master 不得再次乘源 measure。

[Reduction/IBPProjection.wl](Kernel/Reduction/IBPProjection.wl) 的 `BuildIBPFamilyProjection[task]` 现在处理**一个或多个 full-dimensional virtual loops**、无剩余 phase-space integration coordinate 的任务。所有 integration variable 都必须是同一声明维数中的 `Domain -> "Full"` virtual momentum，且不能留下 declared subintegral；cut/support/regulator/measurement/source-routing witness 必须同时对全部 loops 独立。入口先证明完整表达式精确因子化为 loop-independent `ExternalFactor` 与完整 `LoopIntegrand`，再构造 `L(L+1)/2+LE` 个独立 scalar-product coordinates：全部 `l_i·l_j` 与 `l_i·p_a` 都有显式 `CoordinateBindings`，`E=0` 的 vacuum family 也属于同一表示。二次传播子、scalar denominator 和 eikonal/linear denominator 被转成这些坐标上的 affine 多项式；denominator 搜索包括完整 loop kernel 的 level 0，因此单个传播子自身也能作为完整 kernel 被识别。正式 Laurent 分解前仍执行 exact `Cancel`，只消去可证明的普通代数公因子，不改变 denominator prescription。

完整因子化先比较受检规范形；未能直接证明时，只在外层可交换 scalar-component 环中重构加法／乘法恒等式，其他完整 IR 节点作为共享且不可拆的生成元。不同 pole、矩阵链、非整数幂和语义对象不会因展示相似而等同。有理公因子消去只恢复 `Prescription -> 0` 分母的实际多项式，按精确可整除性执行并重构残差；`+i0`／`-i0` 分母保持独立形式变量，不能通过普通 `Cancel` 删除处方。源分母记录与非零定义域条件仍保留。

零投影也有完整来源。inventory 的成功源集合取自 `SourceRecords`，而不是仅由非空 problems 反推；每个 source 必须独立覆盖，源投影精确为零时仍保留其贡献身份并在回装时得到零。空 Laurent terms、空 family/master/result 列表采用显式逐项映射，避免把空列表误解释为 association 查询。非零源缺失 problem、重叠/缺失来源和未闭合 reduction 均失败。

denominator 整体正规化仍分两类。`Prescription -> 0` 允许按 loop-independent 非零整体因子正规化，并把该因子按传播子幂精确回收到 `IntegralCombination` 系数；但若原 scalar-product coordinate 已经是声明变量／参数上的 exact polynomial，则保持 normalization factor 为 `1`，不会为了得到更“漂亮”的系数额外引入符号分母。只有需要清除参数分母才能进入 polynomial family 时，才从实际 affine coefficients 中选择能精确完成该转换的非零整体因子，并把由此需要的非零条件写入 branch evidence。对 `IRPolePrescription[±1]` 则只有当当前 `IntegralTaskIR` 的参数 Domain／Assumptions **能够证明正规化因子严格为正实数**时才允许同样的 rescaling，此时 `±i0` 的符号保持不变，并把正性证明假设写入 branch evidence。若尺度只知道非零或实、不能证明正，则不做 prescribed-denominator normalization，后端若因此看见非多项式 propagator 仍应结构化拒绝。完整 kernel 中以一般 `IRPower[base,-n]` 表示的负整数 denominator 只有在 `base` 能通过同一批已验证 denominator records 精确匹配时才映射到 family coordinate；匹配失败返回结构化错误，不把任意负幂表达式猜成传播子。

对正规化后的 active affine denominators `d_i(u)=A_i.u+b_i`，`Mathematics/Integrals/FamilyCoordinates.wl` 先由 `polynomialAffineDependencyData` 求 exact dependency。若 active set 独立，则直接补齐 auxiliary coordinates；若相关，则只允许使用同时满足 `Sum[c_i A_i]=0`、`C=Sum[c_i b_i] != 0` 与 `Sum[c_i s_i]=0` 的 relation，其中 `s_i` 是该 canonical denominator 的 `Prescription` sign。归一化 `a_i=c_i/C` 后得到在同一有限 prescription 参数下成立的 `Sum[a_i d_i]=1`；算法以此递归降低一个 denominator 的负整数幂，直到每个 term 的 active denominator set 独立，再把可以共同闭合坐标的 terms 合并成 subfamily。`C` 或 relation 系数引入的符号分母成为显式非零 branch condition。只有齐次 `C=0` relation 时返回 `IBPProjectionHomogeneousDependentDenominatorRelationUnsupported`；普通非零 relation 存在但不能同时满足 prescription residual 为零时返回 `IBPProjectionPrescriptionUnsafeDenominatorRelation`，不会把普通有理恒等式当作 `±i0` 分布恒等式。

每个 subfamily 都独立调用同一 `ibpFamilyCompleteCoordinates` 与 `polynomialLaurentDecomposition`，得到自己的 family、coordinate map、targets 和 integral combination；一个原 source projection 的全局 `IntegralCombination` 是这些 subfamily combinations 的精确和。若物理 denominators 尚未张成完整 scalar-product 空间，auxiliary closure 从 `l_i^2`、`(l_i-l_j)^2` 与 `(l_i-p_a)^2` 中按 exact rank 增长选择最少所需坐标，因此 loop-loop 交叉项和全部 loop-external 方向都可闭合；多项式 numerator 通过同一坐标映射进入负 propagator index，而不是按语法枚举“允许的 numerator”。当前统一使用 projection 内的 `eftrix_ibp_1`、`eftrix_ibp_2` 等局部 family 名，单／多 subfamily 的 problem ID 均为 `{taskID,"IBPFamilyProjection",index}`。family 名只区分同一 projection 的积分基底；跨问题的归约对应由完整问题证据检查保证。projection validator 不接受仅设置 `Verification -> True`：它先从保存的 `SourceTask` 重新证明 full-virtual loop 集合、精确 factorization 与外部 scalarization，重新构造 `L(L+1)/2+LE` 坐标及其 loop-loop／loop-external bindings 和 canonical denominator records，再重建 source scalar-coordinate kernel；随后检查每个保存 relation 的未正规化/正规化 affine 恒等式与 prescription residual，重建每个 coordinate map 和 Laurent decomposition，并验证全部 subfamily scalar kernels 及 integral combinations 分别精确重构 source scalar kernel 与全局 combination。当前各 IBP backend 仍以**一个 `IBPReductionProblemIR` 为一个作业**；多 family projection 由调用者枚举 `IBPFamilyProjectionProblems` 分别 qualification/compile/run，不自动选 route、合并后端任务或 fallback。

#### 6.8a exact family equivalence 与批量 inventory

[Mathematics/IBPFamilyEquivalence.wl](Kernel/Mathematics/IBPFamilyEquivalence.wl) 只证明当前明确支持的 reduction-family 等价：dummy loop momentum 重命名、dummy external momentum 重命名和 propagator 重排。构造 canonical data 时通过通用字典序 successor 完整遍历允许的 loop/external permutations，对完整 family core 生成 exact canonical signature；搜索中只保留当前候选和当前最小候选，不物化阶乘规模的排列／候选表。这降低候选存储，但不改变最坏情况下的阶乘搜索时间或允许的变换集合。当前索引直接复用搜索已经生成的完整 `CanonicalString`，不再对每个置换候选生成摘要；是否同族仍由完整 signature 的精确重构与显式映射决定。一般 loop shift、GL(L) 或 affine basis transform 仍未测试，不能因相似 denominator 集合而合并，未证明时保持 `Undetermined`。

canonicalization 的搜索结果同时保存 `LoopSourceToCanonical`、`ExternalSourceToCanonical` 与 `PropagatorSourceToCanonical` witness。后续同一计算中的 member-to-representative 比较直接使用两个已生成 witness，避免再次枚举全部 permutations；需要检查保存的 witness 时，validator 根据记录的 source-to-canonical map 重建**该一个明确候选**并要求 exact equality。因而一个被手工改写成其他合法但非最小候选的 witness 最多会阻止本可进行的去重；只有两个 family 都能由受支持的显式置换精确映射到同一 signature 时才会进入同一 proven class，不会只凭索引命中或状态标签合并。`MapIBPIntegralThroughFamilyEquivalence` 是数学变换而不是字段读取，入口仍执行上述显式 witness 验证并检查整数积分幂次；它不能仅凭 `ProvenEquivalent` 标签接受调用者手工构造或改写的映射。

[Reduction/IBPFamilyInventory.wl](Kernel/Reduction/IBPFamilyInventory.wl) 提供 `BeginIBPFamilyInventory`、`AppendIBPFamilyInventory`、`FinalizeIBPFamilyInventory` 与 `BuildIBPFamilyInventory`。每个成功 problem 在进入 inventory 时只做一次 canonical search；class 保存一个完整 representative problem 及其 canonical witness，member 保存 compact reduction core、自己的 witness、到 representative 的 exact map 及映射后的 targets/preferred integrals。builder 在内存中维护并核对 `RepresentativeCanonical["CanonicalString"] -> class index` 的派生索引，因此增量 append 不再每批从全部 classes 重建该索引；最终 representative 把同一 proven class 的 targets 做精确并集，使后端作业数随已证明的 family classes 而不是图数增长。`IBPFamilyInventoryRepresentatives` 和 `IBPFamilyInventoryFailures` 是已经构造对象的结构化读取接口，不因 getter 再次触发全量 family 搜索；`ValidateIBPFamilyInventoryIR` 则检查记录的 witness、member mapping、merged targets 和问题记账。失败与未分类记录保留原始 `Failure` 及其 cause，而不是只保留 tag；validator 核对成功输入与失败输入恰好覆盖本次输入索引、每个输入的 problem index 完整且唯一，再检查总数，不能用相同计数掩盖遗漏或重复。这里证明的是**后端 reduction family 的等价关系**，不自动证明源 `IntegralTaskIR`、图贡献或物理矩阵元相等。member 的 compact core 与 index map 不替代源贡献。inventory 的 `SourceRecords` 按绝对输入索引保存每个成功来源的完整 `Projection`、`InputID` 与 `InputIndex`；最终 validator 对保存的 projection 重新执行源因子化、各 subfamily 和 normalization 的完整重构，并把每个 member 的 source/problem 身份与 core 对回该 projection，不能只凭计数或 `Verification` 标签接受改写。这里尚未实现紧凑源证据的无损投影压缩，不能据 inventory 存在就宣布已经释放大型 projections。

`BeginIBPFamilyInventory[inputOffset]` 与 `BuildIBPFamilyInventory[items, inputOffset]` 的非负零基 `inputOffset` 默认为零，分块时必须传原请求中该块的绝对偏移。`MergeIBPFamilyInventories[inventories, expectedInputCount]` 先验证所有块，再按 `InputOffset` 排序，要求非空块的区间恰好覆盖 `1..expectedInputCount`；重叠、重复、首尾或中间缺块均拒绝，空请求使用 `MergeIBPFamilyInventories[{}, 0]`。合并不再根据到达顺序改写源索引，而是保留源身份、原始失败与完整证据，再证明跨块 family 映射并重建 targets 并集。单参数的到达顺序合并接口不再保留。这些独立构建／合并接口本身不启动 worker 或证明后端已完成；由调用者独立组织的块仍须证明来自同一当前请求及源码。下述 `RunIBPFamilyInventory` 在它拥有的本地执行范围内负责当前输入列表、源码与 worker 身份绑定。

[Reduction/IBPFamilySources.wl](Kernel/Reduction/IBPFamilySources.wl) 的 `ReconstructIBPFamilySources[inventory, reductionResults]` 消费最终 inventory，返回按原输入索引排列的逐源 reduction 记录。有原始失败或未分类 problem 时拒绝整体完成；所有代表问题必须各有且仅有一个结果，结果的 eligible qualification 中 `Requirements` 必须保存并匹配当前完整 `MergedProblem` 及其 ID，资格中的 targets 必须与当前问题完整匹配。函数与 master 解析回装共用 `masterEvaluationReductionRecord`，先精确匹配资格中的完整问题及其 ID，再检查 targets 完整覆盖、规则与 masters 的 family/幂次数量和 master closure，拒绝浮点或失败占位结果；随后按已验证置换的逆映射把代表规则、其系数中的 momentum labels 与 masters 映回每个 source family，只对该源自己的 `IntegralCombination` 做替换，并只乘该源自己的 `ExternalFactor`。原组合、完整源 projection、transform evidence、normalization、逐 subfamily 映射／结果和剩余 masters 都保留在返回记录中；`SourceMeasureWitness` 不被再次乘入。返回的是 reduction-level `SourceReducedExpression`，不是 master 解析求值或请求级物理完成，非空 `RemainingMasters` 不能被置零。该入口检查结果契约与回装闭合，不替代 native reduction 的独立数学验收；解析 master 接续、紧凑证据流式释放、从 realization 生成贯通投影的有界编排，以及原生后端与组装的统一资源调度仍属于 PLAN 的未完成工作。

当前真实 OPMC 一圈 virtual 任务仍可生成 `{l^2, l^2+l·e_2, l·e_1}` 这类 general-polynomial family，也可在 `Q>0` 已由请求证明时把 `(e·l)/Q±i0` 正规化为 polynomial coordinate 并将对应 `Q` 幂精确移回积分系数；若 fresh 输入出现相关／过完备 affine denominators，则在上述受检条件满足时拆为独立 subfamilies。双实任务只含 `Plus`／`Transverse` phase-space 坐标时仍会结构化拒绝，不执行 reverse unitarity。

[Mathematics/IBPQualification.wl](Kernel/Mathematics/IBPQualification.wl) 的公共结构检查要求 `SourceTask` 若非 `None`，必须存在来源完全匹配的 qualified `IBPFamilyProjection` evidence；因此手工写状态字符串不能把真实任务接入 IBP。`QualifyBladeIBPInput[problem, finiteFieldRequirements]` 仍按 Blade 当前 scope 检查 polynomial family、boundary、cut 与有限域字段，Dimension、每条 ScalarProducts 和 NumericRules 分量分别分类，不能依靠跨字段代数抵消隐藏奇点。`QualifyBladeIntegralTaskInput` 不自行制造 family；真实任务应先通过 `BuildIBPFamilyProjection`。

[Backends/Blade.wl](Kernel/Backends/Blade.wl) 提供 `CompileBladeReductionJob[workID, problem, finiteFieldRequirements, backend]` 和 `RunBladeReduction[job]`。作业仅保存 Problem、Requirements、Backend；Compile 与 Run 的每个公开边界从原问题生成各自的局部资格、alias 和脚本，不接受外部资格标签或独立可改脚本。Run 使用显式 EFTrixSourceRoot／PackageRoot，强制 `ReadCacheQ -> False`，按 NThreads 设置 Blade，并严格检查结果结构。通信脚本、结果和本次 cache 按现有生命周期清理；主积分仍未求值。

Blade/FiniteFlow 的已验证版本基线使用 **FiniteFlow 2.0** commit `bd359ef5f844c8aca97c0d320a566b71bf117eb5` 与 Blade commit `acf7c6a537a3c2bf70cae0e2e976f539e11faf8a`。具体依赖与 executable/package root 由运行环境显式提供，不写入通用算法；adapter 不修改全局 `init.m`、shell profile 或系统库路径。

真实最小数学验收包含两层：FiniteFlow 2.0 的 Wolfram interface 对 rational expression 做 exact `FFTogether`，并精确重建 2×2 符号矩阵逆；Blade 对一圈 massless bubble 直接 family 真正生成并求解 IBP，得到 `IBPIntegralIR["bubble",{1,2}] -> (-1+2 eps) IBPIntegralIR["bubble",{1,1}]`，与独立 IBP 恒等式在 `D=4-2 eps, p^2=1` 下完全一致。EFTrix 的 `RunBladeReduction` 对同一问题复现该 rule、返回唯一 master，并验证通信资源清理。

当前源码身份由 `/workspace/EFTrix` 的 Git 工作树统一确定；backend adapter 的运行核验必须加载同一源码根。

IBP 投影的数学部分现在分属 `Mathematics/Integrals/LoopScalarization.wl`、`FamilyCoordinates.wl` 与 `PolynomialCoordinates.wl`。projection 使用 `loopScalarFullVirtualFamilyContext`：要求非空 virtual integration-variable 列表，所有变量均为 `Domain -> "Full"`、与任务总维数一致，未留下 declared subintegral，且 measure／support／cut／regulator／measurement／source routing 同时对全部 loops 独立；只有完整因子化恒等式也成立才继续。`OneLoopNullScale.wl` 仍通过严格的 `loopScalarFullVirtualContext` 单圈包装进入自身定理，因此多圈 family 支持不会把一圈 null-scale 结论外推到多圈。不能仅由 momentum head 推断全空间边界条件，也不能把另一个 loop 无条件视作 spectator。

多项式坐标内核不依赖圈数：它证明 `z = A.u + c` 的 affine 性、正反代入恒等式，并将 `Det[A] != 0` 及原系数分母非零条件加入 projection evidence。source scalarization 的坐标顺序由显式 loop-loop pair 与 loop-external binding 决定，维数固定为 `L(L+1)/2+LE`；family completion 只按 exact affine rank 选择 auxiliary denominator，并继续复用受检相关-denominator partial fraction/subfamily 分解。族表达式先整体 `Together`／`Cancel`，再要求分母为单个坐标 monomial，以 `CoefficientRules` 提取指数向量；每一项 `c z^m` 对应 `c IBPIntegralIR[family,-m]`，最后精确重构差必须为零。多项式 numerator 的次数及坐标数不由语法分支枚举。该算法不消去或推断 `i0`；pole 的辨认、正尺度正规化及同族资格仍由外层受检 scalarization 负责。当前 full-virtual scope 不覆盖 mixed virtual／phase-space integration，也不把 declared subintegral 自动提升为 spectator。

#### 6.8b 本地有界 inventory 执行

[Reduction/IBPFamilyExecution.wl](Kernel/Reduction/IBPFamilyExecution.wl) 的 `RunIBPFamilyInventory[items, budget]` 对当前内存中的 `IntegralTaskIR`／`IBPFamilyProjectionIR` 列表执行受预算约束的本地分块投影与 family classification；传入的原始失败仍按 inventory 规则保留。它调用现有数学入口，不接受任意 worker 回调，不执行原生 reduction，也不从磁盘读取科研缓存。`items` 必须是已解析的显式数学数据；若其中仍依赖核心包之外符号的已定义计算规则，入口返回 `IBPExecutionUnresolvedExternalDefinitions`，不广播 Notebook 定义。计算期间主控与 worker 均使用 `$Assumptions = True`，所需假设必须存在于任务 IR；任务结束恢复调用者的全局设置。

`budget` 必须恰好包含以下字段，不接受额外键、缺失键或隐含自动扩张：

| 字段 | 当前含义 |
|---|---|
| `Workers`、`ChunkSize` | 正整数，本次新建本地 worker 数和每块最多输入数。 |
| `CPUThreadBudget` | 正整数，要求 `Workers + 1 <= CPUThreadBudget <= $ProcessorCount`，其中主控保留一个计算线程。 |
| `WorkerMemoryBytes`、`ControllerMemoryBytes` | 正整数，各 worker／主控的 Wolfram 内存分配量上限；执行前按 `MemoryInUse[]` 扣除已有分配，把剩余量交给 `MemoryConstrained`。 |
| `TotalMemoryBytes` | 声明的总预留；要求至少为 `ControllerMemoryBytes + Workers WorkerMemoryBytes + 2 Workers MaxPayloadBytes`。 |
| `MaxPayloadBytes` | 正整数，单块发送包／返回对象的 `ByteCount` 上限，且 `2 MaxPayloadBytes < WorkerMemoryBytes`；该值不是序列化后网络字节数。 |
| `ChunkTimeSeconds`、`RunTimeSeconds` | 有限正数，分别用于块内数学工作和本次主控执行的协作式 `TimeConstrained`。 |

控制 kernel 必须尚无 parallel pool，且自身不能是子内核；否则拒绝启动，不接管或关闭用户已有作业。本次按指定 `Workers` 创建新的本地 kernels，显式设置并回读 `MKLThreadNumber -> 1`、`ParallelThreadNumber -> 1`、`RelaunchFailedKernels -> False` 与 `RecoveryMode -> "Abandon"`。不自动重试失败 kernel 或把其工作转回主控；线程设置由本次执行临时管理，主控设置在结束后恢复。这里没有启动外部工具，不能据这些 WL 设置宣称已限制 TFORM、Kira、NeatIBP 或其他程序的线程。

服务器启动控制 kernel 时须保留实际 CPU 容量的可见性：当前 Wolfram runtime 若在启动前继承 `OMP_NUM_THREADS=1`，会把 `$ProcessorCount` 缓存为 1，正常多 worker 预算因此被拒绝。应先在实际分配范围内启动控制 kernel，再设置调用期间的单线程环境与 WL 线程选项，随后创建 workers；不得改写 `$ProcessorCount` 或绕过预算检查。

每个波次最多创建 `Workers` 个块，每个 worker 仅收到自己对应的输入片段，不接收全输入或其他 worker 的块；当前波次全部返回并校验后才发送下一波。不预先建立全请求 futures 队列。最终不足一个块或波次的尾部仍完整处理，空输入不启动 kernel。该设计限制在途对象数量，但存在最慢块屏障；它不是动态负载均衡，也没有把 realization 枚举改成流式生成。原输入列表、已校验块以及完整 `SourceRecords` 仍需保留到最终合并，累计内存不是常数；超过预算应失败，不能未经授权溢写。

当前执行器直接使用既有 WSTP 数据传输和完整 `InputWitness` 精确比较，不对整批 `Items` 生成摘要或序列化副本。inventory 的外层诊断 ID 为 `{"IBPFamilyInventory", InputOffset, InputCount}`；该 ID 不承担内容唯一性或数学等价判断，实际 class 查找复用已有完整 `CanonicalString` 并验证精确 witness。`ByteCount` 仍用于当前保守的载荷准入，其非共享树估计不能冒充 OS RSS 或实际传输字节数；完整资源边界待办见 [PLAN.md](PLAN.md) §4。

控制器将本次响应检查已接受且未改写的 inventory 块直接交给私有合并实现，避免在公有合并入口再次完整验证同一块。公有 `MergeIBPFamilyInventories` 对外来输入仍逐块验证；共享合并实现继续检查完整区间、精确 family 映射、目标并集及最终来源重建。复用只由同一次调用中的局部控制流保证，不引入可编辑的验证标志、跨调用缓存或跳过校验的公共选项。

包加载时仅在内存记录 loader 和所有实际加载 implementation 文件的 SHA-256 摘要，包含未提交／未跟踪的当前源码。执行前核对主控加载身份，所有 worker 从同一显式源码根重新加载，检查源码身份、WL 版本和 `$SystemID`；逐波及块前后检查文件是否改变。源变化要求重新加载／重新开始，不能拼接旧结果。本次调用独占新建 worker 池，每个 worker 同时只处理一个同步发送的块，池结束即关闭，不保留跨调用队列或重试。块携带绝对输入区间，返回时核对源身份、区间、所分配 kernel/process ID，以及完整有序的已求值 `InputWitness`，无需额外请求 UUID。主控用 `SameQ` 将成功 projection／`SourceTask` 对回原始输入，并执行正常 projection、family witness 与覆盖校验；失败输入的原始内容同样精确核对。传输内容变化会在回包核验时拒绝，worker 开算前保留类型、长度和数学准入检查。跨内核自动生成的 dummy 名可能不同，应使用明确的精确置换证明数学等价，而不要求两个独立计算的原始对象逐字相同。本机制不证明任意载入后内存重定义与磁盘一致；运行期间不支持修改核心定义或输入依赖。

正常返回包含 `Inventory`、源码身份、预算、预期输入数、`SubmittedRanges`、`ValidatedRanges`、`ChunkRecords` 与 `PeakInFlightChunks`。`Inventoried` 表示本阶段没有留下原始失败或未分类问题；`InventoriedWithFailures` 表示来源已记账但仍有失败，绝不是数学请求完成。worker 分别记录 `AttemptedInputIndices` 与 `ProcessedInputIndices`，后者只表示该条输入已经纳入 builder，仍须块级最终验证；主控确认的区间只按实际返回且通过校验的块记录。基础执行失败返回 `IBPFamilyInventoryExecutionIncomplete`，保留原始 cause、已提交／已校验／未确认区间、未提交尾区间及已校验块，不把已提交但无返回的工作算作已完成。所有结果明确 `PhysicalCompletionAsserted -> False`。

资源统计区分主控／worker 的前后 `MemoryInUse[]` 和 `KernelLifetimePeakBytes`；后者是该 worker 整个寿命的 `MaxMemoryUsed[]`，不能当成每块新增内存或 OS RSS 峰值。WL 内存限制及通信预留不是操作系统硬内存配额，初始化、原生 WSTP 分配和清理仍有额外边界；新建内核的所有权登记由 `AbortProtect` 保护，`WithCleanup` 只关闭本次 owned kernels，并恢复主控设置。因此时间参数也不是进程启动／关闭的硬截止保证。超时、内存耗尽、丢失 worker、外部中止及相应资源回收的完整验收，以及真实多图工作集测量仍列于 PLAN，不能从小型并行执行推断已通过压力或物理验收。

### 6.9 Kira direct-family 接口

`QualifyKiraIBPInput[problem, finiteFieldRequirements]` 与 `CompileKiraReductionJob[workID, problem, finiteFieldRequirements, backend]` 消费原始标量 family；`RunKiraReduction[job]` 重新派生本次执行上下文。作业仅保留 Problem、Requirements、Backend，不用可编辑的资格报告、配置文本或 alias 作为独立输入。

传播子先按精确二次型重建 `a (q^2 - m^2)`；资格与渲染共享同一正规形，不依赖是否写成展开多项式。当前允许的整体因子 a 是保持标准 +i0 的正有理数；结果按目标与主积分的传播子指数同时还原整体因子，不能漏乘。未能重建的结构在资格阶段明确失败。

当前 Kira 路径保留完整符号尺度，不输出 `symbol_to_replace_by_one`，也不从 NumericRules 猜测尺度归一化。NumericRules 不代表物理尺度替换。cut、非标准 pole、非独立外动量和 preferred masters 等当前 direct scope 限制仍明确报告；`SourceTask` 只有在存在来源匹配的 qualified `IBPFamilyProjection` 时才通过公共结构门，之后仍必须满足 Kira 自己的二次传播子等限制。当前 direct-family 原生接口已覆盖完整符号尺度、展开／未展开二次型等价、正有理整体因子还原、结构化拒绝，以及成功、外部执行失败、输出解析失败、中止和清理生命周期。若原始计算／解析失败后清理也失败，返回的 `Failure` 同时保留原始失败与 `CleanupFailure`／未清理路径；general-polynomial/eikonal family 不通过扩张这个 renderer 来处理，而走下一节的 NeatIBP 方程链。

### 6.10 NeatIBP→Kira user-defined-system 接口

[Backends/NeatIBP.wl](Kernel/Backends/NeatIBP.wl) 提供 `CompileNeatIBPReductionJob` 与 `RunNeatIBPReduction`。输入必须先是合法 `IBPReductionProblemIR` 或 `IBPFamilyProjectionIR`；adapter 不读取 `IntegralTaskIR` 来猜 family。`QualifyNeatIBPIBPInput` 要求 propagator 数等于 `L(L+1)/2+LE` 的完整 scalar-product 坐标、propagators 为精确多项式、外动量已独立化、boundary 与 transform evidence 已 qualified，并把 physical `Cut -> 1` 与 NeatIBP spanning cuts 严格分开。NeatIBP 使用自己的形式维数 `d` 生成方程；源任务的 Dimension 不作为有限域运动学采样变量，exact reduction 解析回 EFTrix 后才把 `d` 替换回 problem Dimension。

NeatIBP 后端的已验证版本基线为 commit `ac1c6c74e64b2a104124d8c7d37f7a9afa388f63`（上游 v1.1.0.6），配合 SpaSM commit `59135cc0e65e75f6a01520681f3887b9cf6cae51`、Singular `Release-4-4-1p5` 与 Kira 3.1／external FireFly。NeatIBP 1.1.0.6 要求 `MathKernelLimit >= 2`，EFTrix backend 因此要求显式至少 2；adapter 不默认启用额外并行或 spanning-cut 策略。

adapter 渲染 `kinematics.txt`、`targetIntegrals.txt`、`config.txt` 到本次授权 job root，调用 NeatIBP 官方 Kira interface 产生 user-defined equations，再由现有 Kira 3.1／FireFly 解方程；Kira 不需要重新解析原始 linear/eikonal propagator。当前锁定的 SparseRREF LibraryLink 对 SpaSM 符号存在先加载依赖，因此 `SpaSMLibrary` 必须指向实际锁定的 `libspasm.so`，`RunNeatIBPReduction` 对主 `run.sh` 与后续独立 `CheckIBP.wl` 两个 child process 都用 `/usr/bin/env LD_PRELOAD=<SpaSMLibrary>` 做**仅该子进程**的预载；不修改调用者环境、shell profile、`init.m` 或系统库路径。运行成功后还单独调用上游 `CheckIBP.wl`，只有出现 `All targets are reduced to MIs.` 才解析结果。结果复用 `IBPReductionResultIR`，master 与 reduction coefficient 严格解析回原 family／parameter／Dimension；一次 nonzero massless bubble 验收精确复现 `I(1,2)=(-1+2 eps)/s I(1,1)`。

所有 NeatIBP、Singular、Kira 和 FireFly 的本次输出都在同一 job root 下；EFTrix 成功、失败和中止路径删除整个 root，而不是依赖上游局部删除。这样连上游可能残留的 `KiraIO/results/kira.db` 也被纳入清理。执行失败与结果解析失败会保留主 Failure 并清理；若主失败后清理也失败，返回 `NeatIBPFailureAndCleanupFailed`，同时保留 `PrimaryFailure`、`CleanupFailure` 和 `UncleanedPaths`。这条链只完成 IBP reduction，不计算 master integral，也不把 spanning cuts 解释成物理 cut。

### 6.11 正光锥相空间坐标的保真参数表示

[Reduction/PhaseSpaceParameters.wl](Kernel/Reduction/PhaseSpaceParameters.wl) 提供 `BuildPhaseSpaceParameterization[task, charts]` 与 `ValidatePhaseSpaceParameterizationIR`。每个 chart 明确给出 `Variable`、未被源任务占用的无量纲符号 `Parameter`，以及质量维数为一、实且严格为正的 `IRScalarParameter` 型 `Scale`。入口要求覆盖全部剩余 `Plus` 坐标且每个只出现一次；当前只接收纯 `Plus`／`Transverse` 相空间任务，不接收混合 virtual loop、嵌套积分或尚未定义换元作用的端点分布。

变换为 `q = S t/(1-t)`，逆变换 `t = q/(S+q)`，Jacobian 为 `S/(1-t)^2`；`q>0` 对应开区间 `0<t<1`，横向变量继续保留原 full domain 与维数。返回的 `PhaseSpaceParameterizationIR` 包含真正的目标 `IRDeclaredIntegral`、原任务、charts、目标变量、完整 witness 与 `PositivePhaseSpaceCompactification` 证据。完整核进行同一替换并只乘一次 Jacobian；measure、support、regulator 和 measurement 继续标为 `IncludedInExpression`，不能再次相乘。一般指数和 Fourier 核不作拆幂或积分，贡献身份、请求阶段、regulator factors/binding/prescription 与参数声明保持不变。

证据逐 chart 核对双向恒等式、Jacobian 与尺度正性。`BoundaryTerms -> NotApplicable` 只表示这是匹配截断开域上的换元，没有做 IBP、端点求值、极限交换或收敛性断言；不是把物理端点贡献判为零。validator 从原任务和 charts 重新构造整个对象，目标核、Jacobian 或 witness 被独立修改时拒绝。此入口不生成 IBP family、不执行 reverse unitarity，也不扩张 `CompareIntegralTasks` 的证明范围。

### 6.12 一圈 Euler 型解析积分与精确边界组件

[Mathematics/Integrals/OneLoopEuler.wl](Kernel/Mathematics/Integrals/OneLoopEuler.wl) 的 `EvaluateOneLoopEulerIntegral[problem, integral, requirements]` 消费当前 `IBPReductionProblemIR` 与明确的 `IBPIntegralIR`；它不选择 master basis，不调用 reduction，也不按模型、图号或 family 名称选答案。公共 family/source-evidence 检查仍必须通过；目前只处理一个完整 virtual loop、一个或两个正整数指标的二次传播子、无 numerator、无 physical cut、统一 `+i0` 且外动量已独立化的情况。二次型正规化复用现有 IBP parser，完整保留正有理整体因子及 loop 系数所导致的质量／shift 变化。

算法从正规化分母构造 Feynman 参数多项式。对显式 `a((l+q)^2-m^2)` 先复用当前 rank-one 二次型重建；若 family 来自 `IBPFamilyProjection`、外动量 scalar products 已经代入一般多项式坐标，则按 `l^2` 与 `l.e_i` 的精确系数、问题中的 `ScalarProducts` 规则和正有理整体因子重新恢复 shift 与质量，并验证重建残差严格为零。单分母要求正质量平方；双分母要求精确分解为 `F(x)=C x^u (1-x)^v`，其中 `C>0`，质量平方非负。非此形状、未决分支、eikonal、混合 pole 或 cut 返回明确失败。令 `A=a+b`、`lambda=D/2-A`，则 Schwinger 积分提供 `Gamma[-lambda]`，参数积分提供 `Beta[a+u lambda,b+v lambda]`；指数与分母正规化因子共同给出完整系数。Euler 恒等式及最初收敛条件依据 NIST DLMF §5.12.1，结果同时携带 `Re[D]>0`、`Re[-lambda]>0` 及两个 Euler 参数实部为正的域，再说明维数的亚纯延拓与正尺度主支。这里的直接规则只是解析边界组件，不代替更广主积分算法。

`requirements` 必须且只包含 `Normalization` 和 `KinematicAssumptions`。前者明确选择 `MinkowskiDMeasure`（`d^D l`）或 `MinkowskiIPiNormalized`（`d^D l/(i Pi^(D/2))`）；采用 `q^2-m^2+i0` 的 Minkowski 约定，不暗含 `(2 Pi)^(-D)`。后者只声明运动学条件，不能用维数特例消除 regulator。`NumericRules` 不被用作物理尺度替换。

结果 `AnalyticIntegralEvaluationIR` 包含精确 `Expression`、`ScaleSquared`、`ScalePower`、`BoundaryCoefficient`、收敛域、分支／延拓和参数多项式推导信息。`BoundaryCoefficient` 是积分导出的尺度幂系数，不是浮点初值，也不是把物理尺度设成一。通用重建入口 `ValidateAnalyticIntegralEvaluationIR` 由 `Reduction/AnalyticEvaluations.wl` 所有；对 Euler 对象它仍从原 family、指标与 requirements 调回本节 evaluator 完整重算，篡改边界或表达式会被拒绝。此对象自身的 `SourceMeasureMatching` 仍明确为未执行；只有 §6.14 的 reduction/master 衔接在验证实际 master 身份和 `IntegralNormalization` 后才允许代回源投影。当前 Euler 接口既不证明传入的积分已经被某次归约选为 master，也不求解一般 eikonal／general-polynomial family 的全部 masters。

[Mathematics/Integrals/OneLoopNullScale.wl](Kernel/Mathematics/Integrals/OneLoopNullScale.wl) 另提供 `EvaluateOneLoopNullScaleIntegral[task]`，它消费**原 `IntegralTaskIR`** 而不是制造一个 IBP family。当前窄 scope 要求恰有一个 full-dimensional virtual loop、没有剩余 phase-space coordinate，且完整 loop kernel 可精确因子化为一个 unit-power massless quadratic propagator `(l^2±i0)^(-1)` 乘只依赖**单个** null 外方向 scalar product `e·l` 的有理函数；cut/support/regulator/measurement/source-routing 语义都必须对 loop 独立。算法先用当前 scalar-product parser 重建这一结构并证明 `e^2=0`，再用两个连续恒等式：Lorentz boost 可以重标度唯一的 null 外方向而不改变积分，因此积分后的 null-scale 导数为零；full-dimensional loop dilation IBP 则给出 `(D-2) I` 加同一个 null-scale 导数。于是 `(D-2)I=0`，并由 dimensional regularization 的亚纯延拓得到 `I=0`。成功结果仍是 `AnalyticIntegralEvaluationIR`，保存原 source task、canonical proof coordinates、零表达式和推导 witness；`ValidateAnalyticIntegralEvaluationIR` 从原 task 完整重建。这个入口不是 `IBPFamilyProjection`、不选 master，也不能外推到两个独立外方向、非 null 外向量、非 unit massless quadratic propagator、剩余 cut/phase-space 或未证明 boundary 的一般 eikonal 积分。

### 6.12a 显式零平面上的齐次缩放约化

`EvaluateNullPlaneScalingIntegral[task]` 位于 `Mathematics/Integrals/IntegralScaling.wl`，并进入显式 `RunIntegralReduction` 类型契约。它是完整 source task 的缩放恒等式约化，不制造 IBP family，也不是按 VV 标签断言无尺度。返回的 `AnalyticIntegralEvaluationIR` 由通用 validator 从唯一 `SourceTask` 全量重建。

已提交 scope 要求任意正数目的 full-dimensional virtual loops，所有 support／regulator／measurement 语义对这些 loops 独立，无残留 phase-space 或 declared subintegral，并且全部外投影落在两条显式、实、非退化且各自为 null 的 `IRLightConeDirection` 上。维数必须是未固定的符号。对全部 scalar polynomials 的每个单项式建立线性齐次约束，解共同 dilation/boost 生成元 `(a,b)`，要求 `a != 0` 并正规化为 1；不是预选方向或套用特定积分公式。`l_i.l_j` 权重为 `2a`，两个外投影为 `a+b`、`a-b`，每个 loop 的测度权重为 `D a`。全部 denominator 和完整 numerator 的 Euler 残差都必须精确为零。

当前 `IntegralScaling.wl` 的受检 spectator 扩展使用独立的 `nullPlaneScalingSourceContext`，允许剩余 `Positive`、一维 `Plus` 坐标及 `Full`、`D-2` 维 `Transverse` 坐标，但必须从原 task 证明表达式精确因子化，且完整 virtual kernel 不含任何这些 spectator variables。所有 virtual variables 仍须为同一 `D` 维全空间动量；declared subintegrals 和未声明 dummy momentum 仍被拒绝。原 measure、support、cut、regulator、measurement、source routing，以及 spectator 域、on-shell chart、constraint、参数、展开和 region 数学语义都必须对 virtual loops 独立。坐标编码后的 scalar kernel 和 denominator polynomials 必须完全不含原 active loop momenta；隐藏在 `IRScalar` 等系数节点中的残留动量返回 `IncompleteNullPlaneScalingCoordinates`，不能被 Euler 算法当成零权重常数。`Derivation["SourceDomainWitness"]` 保存原变量记录、virtual／spectator 分组、零 spectator 权重、精确因子化和逐项语义独立性；通用 analytic validator 从完整原 `SourceTask` 重建这些证据并拒绝篡改。该扩展已在此严格分离范围内通过数学拒绝条件、有限处方重构和真实 RV 输入验证；`loopScalarFullVirtualFamilyContext`、IBP projection 和严格单圈 null-scale 的输入范围保持不变。

正缩放保持整个积分域和每个 boundary-value pole 的符号。处方分母不会进入普通有理约分；相反处方的重合 proportional poles 被拒绝，不用缩放规则给 pinch 赋值。若核的权重为 `w`，则完整原积分满足 `(L D+w) I=0`；generic dimensional regularization 下无尺度积分的亚纯零延拓给出结果，不在 `L D+w=0` 的整数维数先做除法。有 phase-space spectators 时只变换 virtual loops，保持 spectator 坐标和域不动；没有先求值 spectator 积分、交换积分次序或把两个分别发散的积分相乘。这个论证不是普通绝对收敛积分，也不是先删 `i0` 的部分分式。数学依据为 R. N. Lee, *LiteRed 1.4*, arXiv:1310.1145 §3 的线性 loop 变换与无尺度判据；这里对源声明的 null plane 直接生成并重构证书，没有调用 LiteRed 或复制其归约引擎。

不能建立非平凡生成元、存在质量/外部尺度破坏齐次性、核不在当前有理 scope、virtual kernel 耦合 spectator 或源语义依赖 loop 时明确失败。该能力不会放宽 `IBPProjectionPrescriptionUnsafeDenominatorRelation` 检查；适合既有 IBP family 的任务继续交给第三方后端。full-virtual 和上述受检 spectator 扩展均已进入本地基线；有限尺度证明不表示全部 RV 为零，也不表示 RR／RV 或完整请求解析闭合，剩余工作以 PLAN 为准。

### 6.13 单横向向量的精确 Fourier／Bessel 角积分

[Reduction/TransverseFourier.wl](Kernel/Reduction/TransverseFourier.wl) 提供 `ReduceTransverseFourier[parameterization]` 与 `ValidateTransverseFourierReductionIR`。输入必须先是合法 `PhaseSpaceParameterizationIR`，并且只剩**一个** `Role -> "Transverse"`、`Domain -> "Full"` 的向量积分。实现不从变量名、sector 或 EFT 名称猜 transverse 几何：它从源任务的 `OnShellParameterization` 取出该向量与两条 light-cone direction 的正交关系，再从 transverse algebra space 的 `EuclideanNormFactor` 读取欧氏范数与母 Lorentz scalar product 的符号约定。SCET-II 当前 transverse space 明确声明该因子为 `-1`。若存在两个或更多 full transverse variables，入口返回 `SingleFullTransverseIntegrationRequired`；这不是让调用者顺序重复单向量公式的提示。特别地，只要 ordinary propagator、scalar product 或其他核同时依赖多个 transverse momenta，就保留了相对角自由度，两个独立 Bessel 角积分一般并不等价；这类 coupled multi-transverse 表示必须先建立新的精确坐标／角积分或其他有证明的转换，当前接口不会把另一个 transverse vector 默认为 spectator。

完整核先经过 [Mathematics/Integrals/TransverseScalarization.wl](Kernel/Mathematics/Integrals/TransverseScalarization.wl) 的共享 `transverseScalarNormalize`；单向量入口显式传入只含一个向量的列表。它对有限表达式树做 bottom-up 递归，不把整个父表达式反复送入 Lorentz reducer，也不全局展开横向无关因子。Lorentz 代数只作用于局部 scalar product、eikonal projection 或 propagator square。相同局部问题在单次调用内复用：表达式作键，完整正交规则固定在该调用的封闭作用域中，不必在每次查找时重复携带同一大规则表；正常返回、失败和中止均恢复未缓存定义。正交规则只作用于声明的 parent space，不按相同向量标签消掉其他双线性空间中的乘积。denominator rewrite 只有 vector-dependent 到 scalar 的方向；未允许的方向依赖明确失败。本节的 singleton 列表仍只承认 self scalar product，多个向量的交叉项仅由 §6.13a 的新表示保留，不扩大单 Bessel 公式的适用范围。

这里的 **scalarization 只是表示转换，不是积分求值**。含 transverse momentum 的 `EikonalLinearDenominator` 只有在 eikonal direction 正是源 on-shell parameterization 给出的两条 light-cone direction 之一，且投影化简后的 transverse 依赖至多通过该向量的自 scalar product 出现时，才变为 `EikonalScalarDenominator`；普通 `IRPropagatorDenominator[q,m,power,pole]` 也只有在 `q^2-m^2` 被同一局部规则证明为 radial 时才变为 `IRScalarPropagatorDenominator`。两种转换都保留原 `IRPolePrescription`，普通 propagator 还原样保留 `power`；这里**不会**因为后续某个积分公式方便而删除 `±i0`、改变 power 或宣称该 scalar denominator 已满足 §6.15。特别地，scalarized propagator 即使只依赖 `r`，若其 power、常数项或其他 radial 结构不符合 §6.15，`ReduceRadialBessel` 仍会拒绝。

完成局部 normalization 后才按加法项处理 Fourier phase：每项必须恰有一个 transverse-dependent `IRExp`，相位对 transverse 向量严格线性、另一参数为实 `GeometricRole -> "Position"` 的 `IRExternalVector`；去掉该相位并把 transverse self scalar product 用同一个 Euclidean norm convention 映射成 `r^2` 后，剩余核不得再含方向信息。这样不会把同一和式中不同的 Fourier scale 错抽成全局因子，也不需要为完成角积分先展开与 transverse 无关的巨大系数。

对 transverse 维数 `n`、欧氏 Fourier 模长 `p` 和径向变量 `r`，角积分精确写成 `(2 Pi)^(n/2) (p r)^(1-n/2) J_(n/2-1)(p r)`，并保留径向 Jacobian `r^(n-1)`。每个 term 同时记录 `p r -> 0` 时的连续延拓值 `2 Pi^(n/2)/Gamma[n/2]`，因此 `b=0`／零 Fourier scale 不是靠形式上的 `0^a BesselJ[...]` 猜值。`p` 由相位线性系数、声明的 Euclidean norm convention 和 position-space radius 构造；系数的实性必须由参数域、chart 区间和当前 support witness 证明。`IRTheta` 的 support 只在其内部用于这个局部实性证明，support 端点不被删除。目标 `TransverseFourierReductionIR` 把原 transverse vector 替成 `Role -> "Radial"`、`Domain -> "NonNegative"` 的 `IRRadialCoordinate`，并产生 qualified `FourierBesselTransform` evidence。该对象本身不执行径向积分、regulator 极限或端点展开；符合额外窄条件时，径向积分可继续交给 §6.15。

角积分先用精确分配律展开需要分项的标量和式，再合并顶层可交换的 Fourier characters；重复指数及其整数幂保留重数，不能通过 `DeleteDuplicates` 把 `exp(A)^2` 当作 `exp(A)`。当前 transverse 坐标可能属于硬粒子，而其 recoil 出现在已消元粒子的记录中；共同 light-cone frame 因而从共享此坐标／`TransverseSolution` 的完整参数记录恢复，而不是依赖哪个 cut 粒子恰好被选成自由坐标。没有合法 Fourier 核时拒绝，不在这一角积分边界凭缺失变量宣称 DR 的无尺度零。

### 6.13a 多横向向量的精确有理／耦合二次型表示

**单个乘法 Fourier phase 的实现已进入当前提交基线，并在下述范围验收；它不是积分后的解析结果。** `BuildCoupledTransverseRepresentation[task]` 消费原 `IntegralTaskIR`，返回 `CoupledTransverseRepresentationIR`；`ValidateCoupledTransverseRepresentationIR` 从唯一的 `SourceTask` 重建完整对象，拒绝单独改写的表达式、measure、变量、条件或证据。该入口也已进入 `RunIntegralReduction` 的显式类型契约，不作为按图号选择的自动路径。

[Reduction/CoupledTransverse.wl](Kernel/Reduction/CoupledTransverse.wl) 负责源契约、witness 与 evidence。当前 admission 要求至少两个 `Role -> "Transverse"`、`Domain -> "Full"` 的同维数向量，变量 role 仅为 Plus／Transverse，无 declared subintegral；向量共享显式 symmetric bilinear parent space，各有唯一 on-shell parameterization，位置向量声明为实 Position 且共享相容的 Euclidean norm convention。共享 scalarizer 保留所有 pairwise Gram products，不把另一向量假设为 spectator；eikonal／ordinary denominator 的 power、pole 和元数据保持不变。

[Mathematics/Integrals/CoupledTransverse.wl](Kernel/Mathematics/Integrals/CoupledTransverse.wl) 只对无指标、无非交换链的 transverse-dependent scalar block 做精确有理正规化。横向无关的完整因子块原样保留，包括尚未求值的颜色张量；活动块无共享收缩指标，因此不会借标量化重排矩阵链。已提交 scope 要求一个乘法位置上的线性 Fourier phase，prescribed denominators 必须作为乘法因子独立存在；它们不进入 `Together`／`Cancel`，不被当作可消去的普通多项式生成元。非乘法处方、非线性相位、带指标的活动因子及不支持的横向非整数幂明确失败。

上述两个 `CoupledTransverse.wl` 文件提供**已在有限数学与真实输入范围验收的多 phase 扩展**：只合并活动块中直接相乘的 `IRExp` 因子，将其指数相加，并在 `FourierPhase` 中保存 `SourceFactors` 和 `CombinationIdentity`，同一 phase witness 进入 transform evidence。恒等式只作用于每个原指数均为有定义的有限复标量的共同域；`SourceDomainObligations` 为每个原 phase 保存该义务，并进入 `BranchConditions`，不因指数中的奇异性合并消去而自动扩大原定义域。合并后仍要求非平凡线性 Fourier phase；嵌套指数、非线性相位或相位完全消去均不由此扩展接受。当前真实输入验证覆盖不同源／测量 Fourier 因子共同出现时的表示构造、域证据和完整重建 validator；完整 RR／RV 的后端解析求值仍按 [PLAN.md](PLAN.md) §1–§3 推进。

其余有理核用暂时的 Euclidean Gram 生成元表示全部 self／mixed scalar products；生成元只用于代数，返回前全部映回 IR，不改变积分变量。正规化后按逆映射重构原有理核，残差必须精确为零。每个原 reference negative-power base 继续作为非零定义域义务保留，即使有理消去减少了显示分母，也不把原奇异集合重新纳入定义域。每个 reference／prescribed scalar denominator 必须对 Gram 生成元 affine，才能提取对称二次型矩阵与常数；mixed coefficient 的一半放入矩阵的两个非对角元，再逐项重构并验证。这不要求不同分母同时对角化，也不预设 numerator 是低阶标量常数。线性 Fourier products、系数、常数相位及有理分子的 Gram degree 都从实际完整输入导出。

输出的 `IRDeclaredIntegral` 保留原 Full vector variables、域和维数，`Jacobian -> IRScalar[1]` 只表示这里没有换积分坐标；绝不是以 Gram 变量替代向量积分时的测度。measure／support 不重复乘入，原 poles、regulator factors／binding／prescription、regulator 参数声明、contribution identity 和目标阶段保留。`CoupledTransverseScalarization` evidence 的 Qualified 只证明这次局部代数转换；没有角积分、Schwinger 参数化、pole limit、endpoint discard 或分布延拓。

当前独立验收包括不调用生产 Lorentz reducer 的 light-cone＋形式 Euclidean Gram 重构，并保持有限符号处方参数后检验原完整核与目标核差为零；程序验收覆盖多向量交叉项、非法输入、调用内复用的规则隔离及失败／中止恢复、篡改拒绝。当前真实三粒子 cut 已在独立无头内核中从当前 request／QGRAF 重建其全部 realizations 并通过此表示及 validator。目标表达式缩小不表示完整源证据或进程内存同比缩小；一般有理核的 `Together` 复杂度仍可能很高。此表示的后续职责是作为实际第三方积分后端 adapter／qualification 的输入证据；Gaussian／Schwinger／Feynman 参数化、超对数、MB 或微分系统等重型积分算法由所选后端实现，除非某个具体后端的保真输入转换明确要求，否则 EFTrix 不继续重建同类积分器。

### 6.14 reduction masters、解析边界与源归一化的合法衔接

[Reduction/MasterIntegrals.wl](Kernel/Reduction/MasterIntegrals.wl) 提供 `BuildIBPMasterEvaluation[projection, reductionResults, evaluations]` 与 `ValidateIBPMasterEvaluationIR`。第二个参数是**完整 reduction-result 列表**：projection 的每个 `IBPReductionProblemIR` 必须恰好对应一个 `IBPReductionResultIR`，problem ID 不得遗漏、重复或混入其他 family；共用的 `masterEvaluationReductionRecord` 还要求资格 `Requirements` 中的完整 `Problem` 及 `ProblemID` 与当前问题精确相同，这一检查同样适用于没有 master 的结果，不能仅凭同名 family 或同 ID 接受其他输入的归约。每个 problem 的所有 targets 必须真的被规则覆盖或本身就是该 reduction 声明的 master，且每条 RHS 只能含同一 result 明确声明的 masters。随后把全部 subfamilies 的 masters 合并为一个精确集合，要求每个实际 master 恰好对应一个可重建的 `AnalyticIntegralEvaluationIR`，其 `Problem`、`IBPIntegralIR` 身份和 `Normalization` 必须与该 master 所属 problem 及 projection 的 `IntegralNormalization` 完全一致。缺 reduction、缺 master、额外／重复解析对象、错误归一化或未闭合 RHS 都返回不同的 `Failure`，不能靠状态字段绕过。

当前 family integral convention 固定为裸 `MinkowskiDMeasure`。projection 已把源任务 `Measure` 作为完整表达式的一部分精确吸收到外部因子／积分系数，因此 master 解析值只替换对应 family integral，`BuildIBPMasterEvaluation` 明确禁止再次乘 `SourceMeasureWitness`。入口先将各 problem 的 reduction rules 一起作用于 projection 的全局 `IntegralCombination`，再代入全部 master 解析值；成功结果 `IBPMasterEvaluationIR` 同时携带完整 `ReductionResults`、解析后的 reduction rules、求值后的全局 `IntegralCombination`、乘回 projection `ExternalFactor` 的 `SourceIntegratedExpression`、每个 master 的 exact boundary／convergence／branch 数据及归一化验证。若所有 reductions 都 `Masters -> {}`，则只允许空 evaluations；只要所有 subfamily targets 精确闭合且 substitution 后没有任何 `IBPIntegralIR`，同一入口可形成 master-free 的解析闭合，而不会伪造不存在的 boundary constant。

### 6.15 `t=r^2` 径向有理正规形与 Hankel/Bessel 求值

[Mathematics/Integrals/RadialRational.wl](Kernel/Mathematics/Integrals/RadialRational.wl) 现在单独拥有**处方无关的径向有理代数**；[Mathematics/Integrals/RadialBessel.wl](Kernel/Mathematics/Integrals/RadialBessel.wl) 只消费已经证明的正规形并处理 Hankel/Bessel 公式与 `±i0`/contact 证明；[Reduction/RadialBessel.wl](Kernel/Reduction/RadialBessel.wl) 负责源对象、witness 和 transform evidence。公开入口仍是 `ReduceRadialBessel[fourierReduction]` 与 `ValidateRadialBesselReductionIR`。输入必须先是合法 `TransverseFourierReductionIR`，且恰有一个 `Role -> "Radial"`、`Domain -> "NonNegative"` 的变量 `r`。adapter 只按顶层 `IRSum` 分开贡献项，**不再先对完整径向核做全局乘积分配展开**，因此一个多项式 numerator 与多个 denominator 作为同一个有理核进入正规化。

每个非零项仍必须恰有一个 `J_nu(p r)` 和与 Fourier 角积分匹配的 `(p r)^(-nu)`。在剥离这两个因子与显式基准径向幂后，所有 prescription-free 的径向因子连同剩余偶次幂一次性送入 `RadialRational.wl`：算法先把真实 `IRRadialCoordinate` 替换成内部普通符号，再引入 `t=r^2`，要求 numerator/denominator 在 `t` 上都是精确多项式，并把 `t -> r^2` 后的源重构残差证明为零。非偶依赖、非有理结构、浮点输入或仍含非零 `IRPolePrescription` 的因子在这一层直接失败；普通有理化不会消去 `±i0`。

对合法的一元有理函数，先 `Cancel/Together`，随后按 `t` 做 exact partial fraction。每个结果 piece 必须是三类之一：`Coefficient t^j` 的 **Polynomial**、`Coefficient/t^lambda` 的 **Homogeneous**，或 `Coefficient/(t+m^2)^lambda` 的 **Affine**；`lambda` 为正整数。不同 affine factors、重复／更高幂和任意有限多项式 numerator 都由同一算法处理，不再存在“最多一个 affine factor”或 `j<lambda` 的组合表。affine leading coefficient 被精确吸收到 piece coefficient，partial-fraction coefficient 中出现的参数分母分解成 `NonzeroRadialRationalNormalization` branch conditions；所有 pieces 的和必须精确重构进入正规化的完整 `t` 核。Affine piece 还必须在当前参数 assumptions 下证明 `m^2>0`，证明假设随 `PieceIntegrals`/transform branch data 保存。

非 contact pieces 只调用两个通用定理。Affine piece 使用
`Integral[r^(nu+1) J_nu(p r)/(r^2+m^2)^lambda,{r,0,Infinity}] = p^(lambda-1) m^(nu-lambda+1) K_(nu-lambda+1)(m p)/(2^(lambda-1) Gamma[lambda])`，初始带为 `-1 < Re[nu] < 2 lambda-1/2`。Homogeneous piece 使用一般化的
`Integral[r^(nu+1-2 lambda) J_nu(p r),{r,0,Infinity}] = 2^(nu+1-2 lambda) Gamma[nu+1-lambda] p^(-nu-2+2 lambda)/Gamma[lambda]`，初始带为 `lambda-1 < Re[nu] < 2 lambda-1/2`；`lambda=1` 精确退化成对应的 homogeneous Hankel 公式。一个 source term 若产生多个 non-contact pieces，必须存在它们以及任何处方证明要求的**共同非空初始带**，否则返回 `CommonRadialConvergenceStripRequired`，不会分别亚纯延拓后无条件相加。

Polynomial pieces 不被赋予发散的 ordinary `r` 积分值。它们对应 `t=r^2` 多项式的横向 Fourier/Hankel transform，只支撑在 zero Fourier scale；由于当前径向入口始终记录显式 `PositiveFourierScale` branch，这些 pieces 在该 branch 上以 `PositiveFourierScalePolynomialContactTermVanishing` 证书置零。`p=0` 仍不是通过公式形式极限求值：zero-scale contact 继续标为本接口未求值。因此高次数 numerator 可以正规化成若干 contact pieces 加真正的 homogeneous/affine pieces，而不是因 `j>=lambda` 被整体拒绝。

非零 prescription 的 homogeneous simple poles 完全留在 ordinary rational normal form 外。`EikonalScalarDenominator` 的 `-1` 次幂或 unit-power `IRScalarPropagatorDenominator` 只有在同一 `t=r^2` 映射下被精确证明为 `c t`，且当前 assumptions 证明 `c` 实且非零时才进入 pole layer；判定不依赖 `IRPower[r,2]` 的特定表达形状。一个 pole 时，prescription-free rational kernel 的 `t` valuation 至少为 1 才按显式零消去；valuation 为 0 时只在 `Re[nu]>0` 的完整 Bessel test weight 上证明 endpoint contact 不贡献后留下普通 `1/t` 核；valuation <0 拒绝。两个 poles 仍必须是相同 `c`、相反 `+i0/-i0`；valuation 至少 2 时由 `t^2` 消去 pair，valuation 恰为 1 时在 `Re[nu]>0` 的初始域留下普通 `1/t`，更低 valuation 拒绝。超过两个 homogeneous prescribed poles、非简单 prescribed pole 或 prescribed affine denominator 仍不属于当前范围。

每项 `TermData` 现在保存 `RadialPowerOffset`、`RationalNormalForm`、逐 piece 的 `PieceIntegrals`、`PoleResolution`、`ContactTermResolutions` 和共同 `ConvergenceStrip`。transform evidence 同时携带 normal-form 参数非零条件、affine 正质量条件与 initial-strip 条件。`ValidateRadialBesselReductionIR` 仍从 `SourceFourierReduction` 完整重跑，所以修改 piece、contact 证明或最终表达式都会产生 reconstruction mismatch。源 `IRDeclaredIntegral` 的 measure 仍已 `IncludedInExpression`；径向积分消费全部 `r` 依赖后 residual measure 为 `IRScalar[1]`。成功只证明本节径向转换，不自动完成 §6.16 support 标准化或 §6.17 端点收敛证明。

### 6.16 单标量 support 区间与 endpoint 标准化

[Reduction/ScalarEndpoints.wl](Kernel/Reduction/ScalarEndpoints.wl) 提供 `BuildScalarEndpointParameterization[radialReduction, parameter]` 与 `ValidateScalarEndpointParameterizationIR`。当前 scope 要求径向积分后恰剩一个 `Role -> "ScalarParameter"`、`Domain -> "OpenUnitInterval"` 的变量，所有残余 support 都是该变量上的 scalar `IRTheta`，并且不存在已经形成的 `IRPlusDistribution` 或 `IREndpointDelta`。求 support 时只允许使用**不含待积分变量**的外部参数假设；上游为 Fourier-scale reality 记录的变量区间／support 内部条件不能被再次当成假设，从而避免循环证明。

若 `Reduce` 在这些参数假设下把声明域与 theta support 精确化成唯一有限开区间 `(a,b)`，入口构造 fresh scalar parameter `x` 的 affine chart `t=a+(b-a)x`、逆变换和正 Jacobian `b-a`，并逐一证明双向恒等式。原 support theta 从 integrand 中移除，因为目标域 `0<x<1` 已经**完全编码同一开支撑**；两个物理边界不删除，而作为目标 `x=0,1` endpoint 保留。regulator factors 与 regulator 参数声明同步换元／保留；当前对象不携带未来极限或展开目标；本入口不做 endpoint distribution、endpoint value、IBP 或 regulator limit。当前真实 OPMC 代表性核的支撑由 `Q>0` 精确给出 `0<t<1/2`，因而目标 chart 是 `t=x/2`、Jacobian `1/2`，目标 integrand 不再含 `IRTheta`。

### 6.17 一般正则化参数下的端点收敛分析

`Mathematics/Distributions/EndpointAsymptotics.wl` 只保留积分所需的局部收敛数学：分别在物理积分端点的局部坐标中确定幂次、余项阶差、Bessel argument 的方向及其初始定义域。这里趋近端点的是**积分坐标**，不是维数或快度正则化参数。局部分析只提供可积性和因果处方边界值的证明，不用局部主项替代完整被积核，也不产生 regulator Laurent 系数。

Bessel-free 项分别分析两个端点；含单个 `IRBesselK` 的项保留完整 Bessel 函数，利用小 argument 的两个局部分支以及正实大 argument 的指数抑制证明端点收敛。另一个端点若为严格正的有限 argument，则使用该处的解析性，而不将其当作无穷远。argument 正性、幂次、余项阶差或非空初始域无法证明时返回 Failure，不丢掉该贡献。

`Reduction/ScalarIntegrals.wl` 从当前源任务的参数声明和物理假设构造这些证明，不需要预先给出正则化极限、极限顺序或展开阶数。初始普通收敛域与最终亚纯表达式的参数域分别记录；依赖积分指数的初始域不能被静默提升为最终物理限制。特殊函数中的一般参数和 poles 保持不变。

### 6.17a 完成 scalar bare 积分

`Mathematics/Integrals/ScalarMoments.wl` 提供正半轴 hyperexponential 核的对数导数／基点正规形、Euler Beta／Gauss 矩、Mellin–Bessel Gamma 矩与受支持的 Meijer-G 表示。`ScalarMomentCharts.wl` 证明有限区间到正半轴的双向 projective chart、方向和 Jacobian，并在公共 Bessel argument 下精确合并全部来源系数。系数抵消由源核重构证明，不按图号、过程或圈数指定。无公共普通收敛带的齐次幂核仅在两个端点各自的初始域中求值，分别亚纯延拓后相加，不把 regulator 设到极点。

有限 Bessel argument 的端点仍保持有限：例如 `(0,A)` 通过 `u=z/(A-z)` 变换后，核是 `K_nu(A u/(1+u))`，不能改成 `K_nu(A u)`。正 Jacobian、双向恒等式和源核重构必须同时成立。不在当前解析矩适用范围内的核保持未完成，不能改用数值生产系数。

`EvaluateScalarEndpointIntegrals[sources, <|"KinematicAssumptions" -> {...}|>]` 消费贡献身份唯一、计算目标一致的完整 scalar-endpoint 集合，返回积分完成且保留正则化参数的解析表达式。每个带 `±i0` 的负整数 eikonal power 先逐完整 additive term 通过处方证书：分母在开支撑上为实且非零；正的辅助边界宽度下，处方因子的模受 ordinary kernel 支配；完整核在两个物理端点具有非空绝对收敛域或指数抑制证据。随后才取因果处方定义所需的边界值并亚纯延拓。这不是移除维数／快度 regulator，不允许仅凭开区间非零就删除端点接触项。

积分结果可以包含普通特殊函数和 `IRTransverseRadius` 等语义 operand。`ValidateAnalyticIntegralEvaluationIR` 从当前源重建完整结果；修改最终值或证明数据会失败。结果不包含未来的 regulator 操作意图，不重复乘测度、测量、Jacobian 或图权重。源集合是否覆盖完整物理请求仍由当前图／cut／realization 枚举证明。正横向距离的适用范围不自动包含 `b=0` 接触项。含区域减除的输入不能作为未减除 bare matrix element 汇总。

### 6.18 显式约化流水线与数学内核所有权

[Reduction/Pipeline.wl](Kernel/Reduction/Pipeline.wl) 提供 `RunIntegralReduction[task, steps]`；每一步声明为 `IntegralReductionStep[operation, arguments]`，`arguments` 不包含上一阶段对象。入口先检查**整条**输入／输出 head 与参数数量，再按顺序执行。当前 bare pipeline 只暴露正相空间参数化、耦合横向表示、Fourier、radial、scalar-support、IBP 以及受支持的无尺度／齐次零 evaluator；这些步骤不包含正则化参数的极限或展开。

```wl
projection = RunIntegralReduction[task, {
  IntegralReductionStep[BuildIBPFamilyProjection, {}]
}];

(* 对满足每一步条件的纯相空间 task；charts 已显式声明，x 是新符号。 *)
endpointReady = RunIntegralReduction[task, {
  IntegralReductionStep[BuildPhaseSpaceParameterization, {charts}],
  IntegralReductionStep[ReduceTransverseFourier, {}],
  IntegralReductionStep[ReduceRadialBessel, {}],
  IntegralReductionStep[BuildScalarEndpointParameterization, {x}]
}];

(* 完整 scalar-endpoint 集合的 bare 解析积分由 EvaluateScalarEndpointIntegrals
   显式消费；它不是单对象 RunIntegralReduction step。 *)
```

这两个调用示意不同数学输入域，不表示同一个 task 必须同时适合两条序列。成功直接返回实际的最终 IR，不添加“积分全部完成”包装。首次运行失败返回 `IntegralReductionStageFailed`，保留 `Cause`、`StepIndex`、`Operation`、`LastValidResult`、`ExecutedOperations` 与 `ContributionIdentity`；类型／数量不匹配在执行前失败。不会过滤失败项、调用任意 callback、尝试替代路线、运行后端或写入缓存。IBP projection 之后的后端 qualification／执行和 master 求值／回装仍显式使用 §6.8–6.14 的各自契约。

数学内核有固定所有权：`Integrals/CoordinateCharts.wl` 处理 chart 与显式域 support；`Integrals/TransverseFourier.wl` 处理单横向 Fourier/scalarization；`Integrals/RadialRational.wl` 处理处方无关的精确有理正规形；`Integrals/RadialBessel.wl` 处理 Hankel/Bessel 定理与因果处方／接触项证明；`Distributions/EndpointAsymptotics.wl` 只处理一般参数下的积分端点收敛分析；`ScalarMoments.wl` 与 `ScalarMomentCharts.wl` 负责当前支持的完整解析积分。对应 Reduction 文件负责源、正则化定义、变量、测度和证据回装。正则化参数展开不属于这些数学任务，也没有作为主包依赖加载。

为避免把当前一圈成功链误写成未来的 route registry，现有约化按**实际数学对象与证明义务**分类如下。类别不是互斥的物理过程标签：同一个 contribution 可以连续使用多类能力；某一类失败只说明该数学前提未证明，不授权按图号、圈数或 Example 名切换预存路线。

| 类别 | 当前数学所有者 | 已实现前提／操作 | 二圈复用边界 |
| --- | --- | --- | --- |
| A. 精确坐标代数 | `Integrals/PolynomialCoordinates.wl`、`FamilyCoordinates.wl` | exact affine reconstruction、线性依赖、可逆坐标映射、有限 Laurent monomial decomposition；full-virtual source scalarization 对 `L>=1` 构造完整 `L(L+1)/2+LE` loop-loop／loop-external 空间，以 `l_i^2`、`(l_i-l_j)^2`、`(l_i-p_a)^2` 做 exact-rank auxiliary closure；对相关 denominator 还可在显式 prescription signs 下证明非零常数 relation、递归做 exact partial fraction 并拆成独立 subfamilies。纯多项式层不自行解释积分域；处方分解只有 signed prescription residual 精确为零才成立。 | 可直接复用于多个 full-dimensional virtual loops，包括 `E=0` vacuum；mixed virtual／phase-space、declared subintegral spectator 化及请求级真实多圈来源覆盖仍需各自证明。 |
| B. 显式域与一维 chart | `Integrals/CoordinateCharts.wl`，`Reduction/PhaseSpaceParameters.wl`、`ScalarEndpoints.wl` | 正尺度 Möbius chart、有限开 support 区间、正 Jacobian 与双向恒等式；support 只使用不含积分变量的外部假设。 | 可复用于重新证明为一维可分离的子积分；多变量、非连通 support 与耦合边界不是当前能力。 |
| C. 单横向向量 Fourier／scalarization | `Integrals/TransverseFourier.wl`、`Reduction/TransverseFourier.wl` | 单 full transverse vector、实线性 position-space phase；其余 transverse dependence 必须可局部证明为 radial，propagator power 与 `IRPolePrescription` 原样保留。 | 二圈中若一个横向子积分在另一个 loop 作为 spectator 时仍满足同一结构，可重新使用；存在 `k1_perp.k2_perp` 等耦合角结构时不能把本算法重复调用两次。 |
| D. 径向有理正规形／Hankel | `Integrals/RadialRational.wl`、`RadialBessel.wl`、`Reduction/RadialBessel.wl` | prescription-free 偶径向依赖先精确映射到 `t=r^2`，统一处理多 affine factors、重复／更高整数幂和多项式 numerator，再把 Polynomial/Homogeneous/Affine pieces 分别交给 contact、Hankel 或 Bessel-K 定理；非零 `±i0` homogeneous simple poles 在独立 proof layer 按 `t` valuation 处理。 | 这套一元有理代数与积分定理可用于二圈中的可分离径向子积分；耦合多径向变量、非有理 denominator、一般 prescribed affine pole 或无共同初始收敛域仍需新的数学能力。 |
| E. 处方与边界证明 | `Integrals/RadialBessel.wl`、`Reduction/ScalarIntegrals.wl` | numerator-zero cancellation、initial-strip contact-term vanishing，以及开 support 上实非零 prescribed denominator 的 finite-`delta` absolute domination。 | 证明模式可复用，但每个新子积分必须重新证明；一般有理恒等式绝不能自动提升为带 `±i0` 的 distribution 恒等式。 |
| F. 积分端点收敛分析 | `Distributions/EndpointAsymptotics.wl`、`Reduction/ScalarIntegrals.wl` | 对积分坐标作局部 power／gap／Bessel direction 分析，证明完整核的端点收敛和因果边界域；不展开 regulator。 | 同项多个 Bessel、更强奇点或多变量 corner 仍需新的明确证明范围。 |
| G. 精确 scalar moments | `Integrals/ScalarMoments.wl` | 正半轴 hyperexponential 正规形、Euler Beta／Gauss、Mellin–Bessel Gamma 与受支持 Meijer-G 解析矩。 | 特殊函数中保留一般 regulator 参数即为合法 bare 表示；更广的积分家族仍需按实际输入证明。 |
| H. 公共 chart 上的贡献合并 | `Integrals/ScalarMomentCharts.wl`、`Reduction/ScalarIntegrals.wl` | 各完整 source contribution 先证明 support 双射、方向、Jacobian 与 kernel reconstruction，再在公共 Bessel argument 下精确相加系数；不按图号预设抵消。 | 可复用于任何满足相同完整变换证据的有限贡献集；它只证明所给列表的精确求和，不证明列表已经覆盖完整 request。 |
| I. Source integral 的解析零 | `Integrals/OneLoopNullScale.wl` | full-dimensional scaleless volume，或一个 massless quadratic propagator × 单 null external scalar-product rational kernel 的 Lorentz-null-rescaling＋loop-dilation 恒等式。 | 该定理本身是一圈结构；在二圈中只能把另一个 loop 当 spectator 后重新证明出同一完整子积分条件时使用，不能把一圈零直接外推为二圈零。 |
| J. 一圈 Euler 子积分 | `Integrals/OneLoopEuler.wl` | 一个 loop、一个或两个正指标 quadratic denominators、无 numerator/cut、统一 `+i0`，由 Gaussian/Schwinger 与 Euler 参数积分得到精确边界。 | 可作为重新满足条件的受检一圈子积分／master 定理；不是一般二圈 master 求值器，也不替代 IBP family 与 normalization 衔接。 |

`Reduction/AnalyticEvaluations.wl` 单独拥有 `AnalyticIntegralEvaluationIR` 的通用**重建验证调度**：它依据对象中已经存在的 source/problem 数据调用相应当前 evaluator，并要求完整 `SameQ` 重建；它不拥有 Euler、null-scale 或 scalar-moment 的数学公式，也不根据物理案例选择求值路线。二圈扩展若增加新的解析 evaluation kind，应先定义新的数学准入与 source reconstruction，再把该对象的验证分支接入这里，而不是把新公式塞进 validator。

### 6.19 完整积分域上的齐次缩放

新增数学所有者 `Mathematics/Integrals/HomogeneousScaling.wl` 和 source adapter `Reduction/DomainScaling.wl`。公开入口为 `EvaluateDomainScalingIntegral[task, action]`，action 必须明确指定下述一种线性变换：

- `Kind -> Dilation`：所有 full virtual momenta 同时缩放，Jacobian 为 `rho^(L D)`；只接受完整纯虚积分域。
- `Kind -> NullPlaneBoost, Basis -> basis`：全部真实 cut 的正 plus 坐标和全部 full virtual momenta 同时作同一 null-plane boost，横向坐标保持不变；虚积分 Jacobian 为 1，正 plus 坐标 Jacobian 由变量表计算。
- `Kind -> NullAnisotropicScaling, Basis -> basis, FixedDirection -> direction`：纯虚动量沿指定 null 方向的投影不变，共轭投影乘 `rho^2`，横向乘 `rho`。该作用是正 dilation 与 proper Lorentz boost 的组合，每个 full vector 的 Jacobian 为 `rho^D`。

adapter 重新验证任务、chart、null Gram、变量覆盖、support 和原始因果处方。数学层逐个 scalar node 计算 weight；不同 weight 的加法、非不变 Fourier/指数权重、有限纵向截断、质量尺度、未知 active node、未解决分布或嵌套子积分均不取得本方法资格。标量 product/sum 的精确线性分解只展开外层可交换代数；其余对象整体视为不求值的原子，另用多项式恒等式重构源，绝不对带 pole 的内部和式擅自消去。

给出 action 列表时，入口在每个已经重构的加法项上依次验证显式候选变换，不按图号、物理类别、过程或圈数路由。所有候选失败则返回该项原始原因并使全体失败。成功返回 `LinearityOfDomainScaling`；单变换返回 `HomogeneousDomainScalingZero`。两个 kind 均由 `ValidateAnalyticIntegralEvaluationIR` 从 SourceTask 和 action(s) 完整重新求值并严格比较。

只有当前请求中已有 regulator 对缩放特征提供非零仿射依赖时，才使用完整 scaling orbit 的 Mellin 端点局部亚纯延拓。正半轴在任意正分界点分成两段，分别从各自收敛半平面求原函数、延拓并求和；程序验证原函数导数和分界点独立性。不声称两个端点有共同普通收敛域，不形成 `0 × 未求值主积分`，也不通过给有限区间补一个无穷尾部来强行齐次化。该 convention 与已有 scalar-moment endpoint-local 延拓一致。

普通 virtual pole 检查按实际可同时相乘的因子判断，不把不同加法项的 poles 当成乘积。重合、相反处方的虚分母失败，包括相差正 spectator 因子的情形。原有因果边界值定义仍是输入前提；本检查不是一般 Landau singularity 求解器。

若 anisotropic action 保持一个完整 eikonal 方向不变，则可把该方向每个分母的已声明 signed boundary width 保持为严格正有限值。`BoundaryWidthWeight`、有限分母和倒数均显式重构并重新验证 weight。先在这些有限宽度下证明积分恒等式，再执行宽度趋零的极限；不能对零累计动量单独赋值，也不能以删除 i0 的普通有理运算替代该步骤。

本方法保持 bare source 的归一化、测度、rapidity、recoil 和 graph weights 各出现一次。对于 Bare 目标，积分完成后直接保留一般 regulator 下的亚纯表达式，不执行 regulator limit 或 Laurent 展开。它不能外推为非齐次测量、不同 rapidity scheme 或未声明 `n_f` 的结果，也不能代替独立 Ward、规范不变性或正定性检验。

Physics 的公共半无限 Wilson 线入口要求同时声明路径 `Future`/`Past` 和是否取伴随，再由统一构造器生成所有重数的 coupling、i0 和 generator 顺序。仅给出 pole/coupling 符号而省略字序的入口不再公开；内部 emission helper 也不猜默认字序。OPMC 的 DIS soft 组合按先入射 n、后出射 nbar 的 transporter 构造，在共同有限端点的规范变换相消；collinear `bar[xi]` 对应相反端点方向。这个源定义修正不应被解释成图级负号补丁，也不授权复用早先源定义的积分结论。

### 6.20 指数权重的 exact bare cut 积分

指数快度处方由 Physics 中 `SCETIIExponentialRapidityShift` 和源的复时空位移声明。`n.nbar` 的归一化从 light-cone basis 读取；在 EEC 例子中，`y=b_perp+i tau(n+nbar)` 产生 `exp[-tau sum(kplus+kminus)]`。它不改变 cut support，不给 purely virtual edge 添加真实能量权重，也不与 Becher–Bell 因子同时使用。Bare 计算始终把有限正 `tau` 当作正则化参数保留到所有积分完成；小 `tau` 操作属于 Bare 之后的表达式展开阶段。

`Reduction/LightConeScalarKernels.wl` 的 `BuildLightConeScalarKernel[task,basis]` 从完整任务重建正光锥坐标、横向 Gram、Fourier 配对和剩余 full virtual scalar products，包括 loop-loop 和 loop-position 活跃坐标。光锥 Gram 归一化 `N=n.nbar` 必须在输入假设下为正，不在 Reduction 固定为 2。源测度已在表达式内，只计一次。它将原处方表示为带方向和宽度的标量分母，指数 character 与矩阵密度分离，并保留原任务供后续重构。该坐标化不是积分或近似，也不通过删除未知指标取得 scalar 资格。

`Mathematics/Integrals/NullEikonalEuler.wl` 与 `Reduction/NullEikonalLoops.wl` 实现 `ReduceNullEikonalLoop`：当前范围是一条 massless on-shell transfer、一个 full virtual loop、受支持的 quadratic 与 null eikonal 分母。正 Schwinger 参数、Gaussian 积分及 Euler 参数给出 Gamma 表示；T/AntiT 的因果相位由输入处方推导。平行分母部分分式、标量坐标仿射逆变换及分子 Laurent 分解分别核验精确重构。重合相反边界、未支持 numerator/family 或无法重构的动量关系失败。它不使用预存一圈 soft current，也不把一般 RV 一律视为无尺度。若 `N=n.nbar` 不等于标准化值，则显式令 `nbarCanonical=2 nbar/N`；对应 loop-minus 坐标的正缩放及其逆变换必须精确重构被积核。Lorentz 积分变量没有改变，测度 Jacobian 为 1。原任务只在 `SourceScalarKernel` 链中保留一次，后续通过源链恢复域与 frame，而不再复制 `SourceTask`。

`Mathematics/Integrals/LaplaceFourier.wl` 拥有正 rate 下的 Fourier/Laplace monomial 定理。`EvaluateSingleCutLaplaceIntegral` 在证明完整矩阵核、rate、正横向距离和测度匹配后直接返回一般 regulator 下的精确 Gamma/Gauss 表示。cut 极点只在开域上实且非零、有限宽度有支配界并实际解得非空初始维数收敛域时转为普通幂核。该 evaluator 不取小 rate 极限，也不执行维数 Laurent 展开；其输出标记为 regulator dependence retained，可直接进入完整 Bare matrix element。

`Mathematics/Integrals/TwoBodyAngles.wl` 和 `Reduction/TwoCutLaplace.wl` 对满足其**受限 unit-transverse-endpoint 范围**的两个 massless cuts 使用总动量分解并计算两体角平均；`W=2 Kplus Kminus/N`、`y=K^2/W` 的范围、Jacobian、两体 phase-space normalization 与源密度均显式重构。非一致端点的可分离 `1/(k1_perp^2 k2_perp^2)` 部分按同一角积分定理确定系数，并在有限 regulator 下作为两个精确一体矩的乘积完成。相关部分的总 transverse/ray 积分保留精确 Gauss 函数 `2F1(U,V;H;z(1-y))`，其中物理 `z<0`；和角平均产生的 `2F1` 一起做最后的 Euler `y` 积分。无角 Gauss 的项直接得到 Beta × `3F2`；含 `2F1(...;y)` 或 `2F1(...;1-y)` 的项由两个 Gauss 级数与 Beta 积分得到标准 Kampé de Fériet 双超几何级数。初始证明域取共同绝对收敛的维数 strip 与 `|z|<1`，随后在参数上亚纯延拓，并沿负实 `z` 轴延拓到任意有限正 regulator 对应的物理值；该路径不穿过 Gauss 的 `[1,infinity)` branch cut。生产表达式不含未求值积分，也不使用小-regulator 渐近。

`IRKampeDeFeriet[A,B,C,D,E,F,x,y]` 是这一标准双超几何函数的显式解析对象，定义为 `sum_{m,n>=0} prod(A)_(m+n) prod(B)_m prod(C)_n / [prod(D)_(m+n) prod(E)_m prod(F)_n] x^m y^n/(m! n!)` 及其从收敛域得到的亚纯延拓；`KampeDeFerietSeriesTerm` 公开返回任意 `(m,n)` 级数项，避免把它变成不可审查的结果标签。当前 EEC 双实相关部分只需要两个这样的函数；这不声称任意双实角结构、更多粒子或一般多变量超几何族已经实现。

Bare 计算路径本身只负责当前积分及其证明；正则化参数的极限、Laurent／渐近展开不重新进入 Bare 请求、积分任务或完整性判据。完整 `BareMatrixElementIR` 之后已经建立独立的 expression-expansion 层，当前实现 ordered `SeriesAt`、parameter catalog、affine derived coordinates、终端 `MultiChart` 分叉、stage/pole ledger 与 fresh reconstruction。它只消费完整 bare 对象，不能改变当前 source 或积分对象的定义。另有一个完全独立的 `PrincipalPart[expression,variable]` 数学 primitive，只对已经得到的有限 Laurent expression 做负幂投影；它不属于 Bare、operator-mixing 或 renormalization 流水线。通用 `AsymptoticAt`/transseries 若未来有独立数学需求再另行定义。

### 6.21 完整 integrated bare matrix element 边界

`Reduction/IntegralEvaluationCollections.wl` 提供 `EvaluateZeroVariableIntegral` 与 `AssembleBareMatrixElement`。前者只处理没有积分变量、未解分布、support 或 cut 的明确标量任务，并原样返回 exact scalar bare contribution，不执行任何 regulator expansion。后者消费明确的完整 source-task 列表和对应解析结果，核验 identity 不重不漏、完整源内容完全一致、每个结果可由当前 evaluator 重构、全部积分已完成、所有结果都明确保留 regulator 依赖，并要求属于同一源物理问题、同一微扰阶，且共同 `CalculationTarget` 为 `Bare`、`Renormalization -> None`。区域减除后的 source、未求值积分、截断级数、未执行极限或浮点生产系数不能通过该边界；修改结果也不能仅靠保留一个状态标签通过重建。通过后返回独立的 `BareMatrixElementIR`。

这个边界不负责选择积分算法或猜测缺失图；它证明所给任务集合的完整 bare 求值。完整源内容沿各求值对象的唯一源链保留，集合通过显式 source-ID 顺序重建任务列表，不在顶层再存同一 `SourceTasks` 副本。`AnalyticEvaluationSources[evaluation]` 读取单项来源，`BareMatrixElementSources[object]` 读取完整 Bare 对象的 source 顺序；二者都不等于独立物理验收。`ValidateBareMatrixElementIR` 从 retained evaluation chains 重建完整对象，不接受 hash、success label、空 regulator-limit 列表或已展开表达式替代当前 source 内容。

`Calculation/BareIntegralSources.wl` 的 `BuildBareIntegralTasks[declaration,qgraf]` 只负责当前 Bare request 的 QGRAF/cut/realization 生成、显式测量/支撑和 cut 处方物化、相空间约化与完整 `IntegralTaskIR` 构造。它使用 public assembler 的完整 choice coverage 校验，支持调用方明确提供 `CliffordBackend`，不选择积分路线、不执行 HypExp，也不要求某个 rapidity scheme。通用 `ApplyCutPhaseSpaceRegulator` 从已编译的处方和 binding 物化 cut 授权占位符；模型专有的处方定义仍在 Physics。

`Reduction/LaplaceIntegralCollections.wl` 的 `EvaluateLaplaceIntegralCollection[tasks,frame,requirements]` 消费明确的未积分 Bare source 集合，在零变量、全虚齐次、一实发射/一实发射伴随一个 null-transfer 虚圈以及当前受限双实 unit-transverse-endpoint 数学范围内完成积分。它不生成图、不读取过程名或 R/V 标签、不通过缺失贡献得到零，也不接受任何 expansion backend 或 dimensional convention。只有全部 supplied sources 已经完成积分时才调用 `AssembleBareMatrixElement`。`Examples/EEC/BackToBackSoftCalculation.wl` 只组合 source builder、exact-bare evaluator 和物理输入。

这些对象的来源去重解决的是已确认的重复副本，不声称任意高圈下的峰值内存已受控。独立的 Abelian、fermion、规范与 RG 检验不能由 source coverage 替代；有限支撑 OPMC 的积分范围及待验证内容仍见 PLAN。

### 6.22 完整 Bare 对象之后的通用表达式展开层

当前已经建立独立的 **expression-expansion** 层，只消费验证完成的 `BareMatrixElementIR`。它不生成图、不改变 source coverage、不执行积分、不加入 counterterm，也不反向决定 Bare 是否完成；任何单项 `AnalyticIntegralEvaluationIR` 都不能绕过完整 bare 边界直接进入该层。线性 pipeline 使用 `ExpressionExpansionIR`；带终端 multi-chart 分叉的请求使用 `ExpressionExpansionAtlasIR`，公共上游只保存一次、每个局部 chart 使用独立 `ExpansionChartIR`。这些对象都是完整 Bare 矩阵元的局部 Laurent coefficient representation，不能重新包装成 `BareMatrixElementIR`。

#### 6.22a “完整展开”的含义

这里“完整”首先指**被展开的是完整闭式解析对象**。真实 Bare 矩阵元通常由 Gamma/Beta、普通或多变量超几何函数、regulator-dependent powers、对数以及其他 exact meromorphic factors 组成；生产算法不能要求调用者先把它人工整理成 `1/epsilon`、`1/eta` 等 Laurent 片段，也不能只挑出看起来 singular 的因子再分别展开。`ExpandAnalyticExpression` 从完整 `MathematicalExpressionView[bare]` 出发，每个 `SeriesAt` stage 都处理前一级的完整 coefficient expression：V1 支持类优先交给 `ExactLaurentCoefficients`，否则只在原 whole-expression Wolfram `Series` 已可精确工作的范围内兼容性 fallback。因此某个 pole、mixed pole 或正幂系数必须由闭式表达式本身算出来，而不是由调用者预填。

“完整”不表示要构造数学上的无限级数。每个 `SeriesAt[coordinate,center,ThroughOrder]` 都明确给出当前请求要保留到的最高幂次；负幂、零次和请求范围内的正幂共同形成 sparse mixed-power coefficient table。`ThroughOrder` 是**系数范围**，不是误差条、收敛半径或 QCD 微扰级数收敛性的陈述。正幂在更高微扰阶可能与低阶 counterterm poles 相乘并贡献目标系数，因此后续高阶 renormalization 层必须根据自己的递推关系决定需要多深的正幂；当前 expansion 层不猜这个深度。

当前 `ExpansionStageIR` 仍保留一个 `Remainder`/`BigO` 记录，其含义仅是 Wolfram `Series` 返回的“首个未计算幂次” bookkeeping，用来证明请求级 coefficient table 的范围。这个字段不得被解释成物理 remainder、数值精度、渐近误差或收敛性结论。

#### 6.22b 参数、坐标与 ordered `SeriesAt`

展开变量的数学资格来自完整 bare source 已明确声明的 scalar parameters，而不是参数的物理标签。`ExpansionParameterCatalog` 从 retained source-task declarations 与解析 evaluator 顶层显式 `Requirements` 收集并去重 `IRScalarParameter`；它不递归扫描整个结果对象，因此内部 integration/chart 参数不会被意外暴露为用户展开坐标。catalog 记录 role、assumptions、mass dimension、source/evaluation ordinal 和最终 bare expression 中是否实际出现；这些 provenance 只用于诊断和审计，不选择展开算法。

用户通过一个 `ExpressionExpansionRequest` 一次提交 ordered `SeriesAt` pipeline。`SeriesAt[parameterID,center,throughOrder]` 自动生成 deterministic fresh local coordinate，也可显式给 `"Variable"`；`D=4-2 epsilon` 可由 `"Scale"->-2` 精确声明。`DerivedExpansionCoordinate[id,expression]` 允许由已声明 scalar parameters 构造 affine coordinate，并记录 dependency/Jacobian/rank。compiler 在任何 `Series` 开始前验证整个公共路径和所有 chart-local 路径的 coordinate、pivot、held-fixed directions、fresh local variables、affine inverse 与质量维数。

顶层 pipeline 当前支持线性 ordered `SeriesAt`，或“可选公共 `SeriesAt` 前缀 + 一个终端 `MultiChart`”。每个 `ExpansionChart` 从完全相同的公共 sparse coefficient state 独立开始；兄弟 chart 可以对同一底层参数选择不同 affine 中心。一个 chart 内不能把已经形成有限请求级 coefficient representation 的同一底层方向直接变量替换成另一个中心并冒充新的局部级数。交换线性 stage 顺序、改变 chart 内顺序或选择不同 chart 都是不同数学请求，模块不假设这些局部操作可交换。

OPMC 的 `J_L`、维数参数或 rapidity regulator 在这个数学层没有不同算法身份；只要它们是合法 scalar parameters/derived coordinates，就服从同一局部展开契约。OPMC 的 `delta_D`、`delta_cap`、`delta_B` 等相关坐标不能与它们依赖的底层参数一起被假装成互相独立变量；resolved pipeline 保存 independent basis 与 derived-coordinate relations。OPMC/EEC 在这里都只是 source/validation examples，不能成为过程名 dispatch。

#### 6.22c mixed Laurent representation 与现有结果边界

当前 stage 的总体 strategy 仍是 `WholeCoefficientSeries`，含义是每个前级完整 coefficient expression 作为一个整体求当前坐标的 coefficient data，而不是先手工拆出 pole factors。具体 coefficient backend 可为 `ExactLaurentCoefficients` 或兼容性的 `WholeCoefficientSeries` fallback：支持类优先进入前者，未覆盖但 Wolfram 原路径已有 exact series 的对象才退回后者。`OrderBudget` 保存 `CoefficientBackends`、`ExactEngineFallbackReasons`，以及与每个 `PriorPowerVectors` 一一对应的 `LocalValuations`。后者记录输入 coefficient 对**当前新坐标**的真实最低幂，即使该幂高于 `ThroughOrder`、当前 stage 没有 materialize 任何新项也不会丢失；stage 顶层 `Valuations` 则只描述当前已经保留的 sparse mixed-power representation。空 coefficient table 明确定义为精确零：后续 stage 继续得到空表，`Expression=0`，pole ledger 和 prior-power provenance 都用空列表而不是 `Missing`。Gamma/Beta/PolyGamma pole 与 regular factor 的内部补阶仍由**完整表达式一次 exact Series**负责；尚不存在拆分 factor/subexpression 后显式传播内部 budget 的 planner。

`ExpansionHistory`、`ExpansionStageExpression`、`ExpansionCoefficient`、`ExpansionPoleLedger`、`ExpansionChartIDs` 和 `ExpansionChartExpression` 都是只读访问。`ExpansionCoefficient` 在已请求范围内返回某个 mixed power coefficient；零次 coefficient 只是 coefficient table 的一个普通元素，不在本层被自动命名为“最终有限值”。pole ledger 保存所有当前 power vector 中含负次幂的项；任何 pole 都不能仅因为后续物理上“应该抵消”就在 expansion 层被删除。

`ValidateExpressionExpansionIR` 和 `ValidateExpressionExpansionAtlasIR` 都从 retained complete Bare source 与原始 request fresh 重跑并要求 exact `SameQ`。修改 coefficient、pole ledger、stage expression、分叉顺序或 chart expression 都不能靠标签伪装成成功。stage/atlas 记录只存在内存对象，不写科研缓存。

#### 6.22d `ExactLaurentCoefficients`：纯数学 exact local-series engine

`ExactLaurentCoefficients[expression,{variable,center,throughOrder}]` 是不依赖 Bare、过程名、regulator 角色或物理阶段的纯数学入口。用户只定义局部问题：哪个 commuting scalar symbol、哪个有限中心、最终保留到哪个整数幂，以及必要的 `Assumptions`。返回 association 至少包含真实局部 `LowestPower`、整数 power→exact coefficient map、逐项 `Terms`、由请求范围内系数重构的有限表达式和 backend 标记。`LowestPower` 不等于“最低保留幂”：若真实 valuation 高于 `throughOrder`，`Terms` 可以为空但 `LowestPower` 仍保留真实值；例如常数请求 through `-1` 得到空 coefficient map、`Expression=0`、`LowestPower=0`，而 `eps` 请求 through `0` 得到空 map、`LowestPower=1`。

当前 direct 支持类包括 sums/products、rational algebra、非负整数幂，以及 branch 可证明的非整数/参数幂、`Exp`、natural `Log`、Euler `Gamma[z]`、complete `Beta[a,b]` 和显式非负整数阶 `PolyGamma[n,z]`。负整数幂要求底数在中心要么明确为 0、要么 assumptions 能证明非零；非整数/参数幂要求底数在中心证明位于正实 branch，variable-dependent exponent 还必须有限。`Log` argument 必须证明为正。Gamma 与 PolyGamma 共用 nonpositive-integer pole-status 判定；complete Beta 分别判定 `a`、`b`、`a+b` 三个 Gamma factors，从而把真正的 pole/cancellation 留给完整 exact series。incomplete Gamma/Beta、多参数 arity 不在 V1；PolyGamma order 必须是显式非负整数。无 assumptions 的 `Gamma[a+eps]`、`PolyGamma[0,a+eps]` 或 `Beta[a+eps,b]` 在 pole status 未定时都明确 Failure，而不是按 generic 参数偷偷展开。

通过 qualification 后，V1 将**完整支持表达式**一次性交给 Wolfram exact `Series`，只接受整数 Laurent powers，并把 `SeriesData` 转成自己的 exact coefficient contract。这个策略故意先保证正确边界，而不是假装已经有 factorized planner。完整表达式 evaluation 会自动完成 pole-order compensation：例如 `Gamma[-eps]^2 Exp[c eps]` 只请求 through `eps^0` 时，finite coefficient 仍自动包含 regular exponential 的 `eps^2` 信息。用户不需要知道或指定这个内部深度。当前尚未实现“先拆 factors/special functions，再根据 valuations 自己传播各子任务 order budget”的独立 planner；以后增加时必须保持同一个 public coefficient contract。

held-fixed 参数的局部特殊值不能被偷偷按 generic 情况处理。例如 `1/(a+eps)` 在没有足够 assumptions 时既可能是普通 Taylor，也可能在 `a=0` 变成 Laurent pole，因此 V1 返回 `ExactLaurentNegativePowerLocalZeroUndetermined`；给出可证明的 `a!=0` 条件后才展开。类似地，branch 不充分的 `Sqrt[a+eps]` 会失败，而 `Assumptions->a>0` 后可精确展开。这种 Failure 是数学 contract，而不是数值/收敛警告。

标准 FeynCalc Lorentz、color、Dirac、vector structure 只要不含当前 local variable，就作为 coefficient 原样保留；engine 不需要理解这些 coefficient 的物理含义。非有限 coefficient（`ComplexInfinity`、`Indeterminate` 等）明确失败。`Examples/Expansion/ExactLaurentCoefficients.wl` 固定 Gamma×Exp×power、rational、Log、branch-safe power、negative `ThroughOrder`、complete Beta、regular/pole PolyGamma、Gamma 双 pole 自动补阶、unsupported arity/order 与 nonfinite coefficient cases。

`SeriesAt` 在编译好 local coordinate 后优先调用这个 engine。fallback 是显式白名单：只有 `ExactLaurentUnsupportedVariableDependentHead`、unsupported Log/Gamma/Beta/PolyGamma arity、unsupported PolyGamma order 等“V1 尚未实现”标签才可进入既有 whole-expression Wolfram `Series`；local zero/nonzero 未定、branch/pole status 未定、nonfinite、essential singularity、非整数 Laurent power 等数学资格 Failure 直接终止。这样 pipeline 不会用 generic 参数假设绕过 direct engine 的严格局部 contract。backend、fallback tag 与 local valuations 都写入 `OrderBudget`；direct 用户调用 `ExactLaurentCoefficients` 本身从不 fallback。

#### 6.22e `PrincipalPart`：与物理解释解耦的 Laurent 小操作

当前不建立自动 ordered-renormalization、counterterm 或 operator-mixing IR。理论探索中 operator basis 本身可能随圈数出现新结构，框架不能要求用户在计算前声明一个实际上尚未发现的闭合 basis，也不能从 pole expression 猜测某个结构应被解释成哪个 `Z` 或 mixing entry。

因此这里只提供一个独立 primitive：

`PrincipalPart[expression, variable]`.

它的输入是普通 Mathematica expression；标准 FeynCalc internal form 是其自然用例之一，但不是额外的所有权层。`variable` 必须是 commuting scalar symbol，而 `expression` 必须已经是关于该 symbol 的有限 Laurent expression。实现首先只做 `Expand[expression,variable]` 这种与所选变量有关的代数分配，然后逐 additive term 验证该变量只以显式整数幂出现。若一项可写成

\[
x^n C,
\qquad n\in\mathbb Z,
\qquad \partial_x C=0,
\]

则 `C` 被整体当作 opaque coefficient；`n<0` 的项进入返回结果，其余项不返回。

这个 coefficient 可以是任意不含 `x` 的结构，包括普通 scalar functions、另一个 regulator、`Pair[Momentum[b],Momentum[p]]`、Dirac `Dot`、SUN color tensors 或其他标准 FeynCalc heads。`PrincipalPart` 不需要把这些对象转换回 EFTrix IR，也不调用 FeynCalc simplification；它只依赖 Wolfram expression tree 中“是否含当前变量”与“当前变量的整数幂”这两个事实。

反过来，下面这些输入必须失败而不是自动展开：

\[
\frac{1}{x(1+x)},\qquad
\frac{\Gamma(x)}{x},\qquad
x^{-1/2}.
\]

原因是它们还不是关于 `x` 的有限 Laurent representation；决定如何展开、展开到几阶、选择哪个 branch 都属于上游数学问题，不属于 principal-part projection。

`Examples/Expansion/TwoRegulatorPrincipalPart.wl` 先用现有 expansion layer 从 closed-form Gamma/幂函数 Bare fixture 得到 mixed Laurent expression，然后调用 `PrincipalPart[...,etaLocal]`；`epsLocal` 仍完整保留在 coefficient 中。Example 后面的 subtraction 与 `Limit` 都是用户显式写出的普通 Mathematica 操作，用来说明一种可能的研究流程，而不是 `PrincipalPart` 的语义。`Examples/Expansion/PrincipalPartFeynCalc.wl` 则直接在 FeynCalc 10.2.1 的 Lorentz、Dirac 和 color expression 上验证这些 coefficient 原样保留。

因此 principal part 只是一个“algebraic microscope”：它把当前已知 Laurent expression 的 pole terms 准确拿出来；这些 terms 是否代表 counterterm、是否暴露新 operator、是否需要扩大 basis、下一步是否相减或取极限，都由用户根据理论问题决定。

### 6.23 FeynCalc 数学表达式互操作层

[Reduction/ExpressionViews.wl](Kernel/Reduction/ExpressionViews.wl) 与 [Backends/FeynCalc.wl](Kernel/Backends/FeynCalc.wl) 已实现独立的 EFTrix↔FeynCalc 数学表达式互操作。它只处理**数学 expression payload**，不生成图、不选贡献、不改变积分域/support/处方/provenance、不执行积分，也不包含 Series、Limit、Laurent 或 asymptotic 操作；因此它是 expression-expansion 层的前置表示能力，而不是 expansion backend。

`MathematicalExpressionView[object]` 对当前可验证的 integral/reduction/evaluation containers 给出唯一数学 payload：`BareIntegrandIR`／`IntegralTaskIR` 给出完整表达式；phase-space、Fourier 与 scalar-endpoint 参数化对象给出其 target `IRDeclaredIntegral` 的 integrand；radial reduction 给出径向积分后的 expression；light-cone scalar、virtual-loop integrated、analytic evaluation、IBP projection/master evaluation 与完整 `BareMatrixElementIR` 分别给出其当前权威数学表达式。变量域、support、measure witness 和 provenance 仍留在原对象中，view 不重复乘任何因子。

公共互操作入口是 `FeynCalcExpressionData`、`ToFeynCalcExpression`、`FromFeynCalcExpression` 与 `ValidateFeynCalcRoundTrip`。forward conversion 先解析 EFTrix algebra bindings 与 index signature，再把 Lorentz scalar products/linear momenta、indices、metrics、Dirac gamma/slash/chains/traces、fundamental/adjoint color tensors、ordered products、IBP `GLI` 和带 causal sign/power 的 generic denominators 转为 FeynCalc 10.2.1 的 native internal heads。复合 momentum 保持线性分解；`+/-i0` 的 sign 和 denominator power 不被丢弃。未知 production algebra role 明确失败，不能作为 opaque scalar 混过去。

inverse conversion 不保存或返回 source expression 的副本。`FeynCalcExpressionData` 只记录 atomic vector/index/coordinate identities、参与的 algebra spaces 与 FeynCalc version；`FromFeynCalcExpression` 从调用方实际提供的 native FeynCalc tree 重新解析加法、乘法、momentum linearity、Pair、Dirac/color words、GLI 与 generic denominators。修改 FeynCalc 侧的系数、denominator power 或 causal sign 会得到相应修改后的 EFTrix 数学表达式，因此 round trip 是实际的双向解析检查，而不是成功标签。

嵌入的 transverse 几何读取 algebra-space 声明：例如当前 SCET-II transverse space 的 `EuclideanNormFactor -> -1` 使其 scalar product 映为 parent Lorentz `Pair` 的负号，`IRTransverseRadius` 映为 `Sqrt[-Pair[...]]`；这一规则来自空间 metadata，不由过程名决定。bridge 优先使用 `FeynCalcDimension`，没有时才回退到通用 dimension 声明。

普通 Wolfram scalar analytic heads（Gamma/Beta、trigonometric、Bessel、ordinary hypergeometric、Meijer-G 等）作为 scalar coefficient 原样进入 FeynCalc。当前 bare 双实结果使用的 `IRKampeDeFeriet` 是唯一显式保留的 EFTrix special-function scalar head；它只允许 scalar arguments，FeynCalc 不负责其解析化简。bridge 没有“未知 head 自动冻结成 scalar”的回退。

`ValidateFeynCalcRoundTrip` 的一致性条件是：数学 payload 本身先通过当前 object validator；forward expression 能由 FCI 接受；reverse parser 能从 native tree 重建；最后 canonical mathematical content 与原 payload 精确一致，或只差显式分配律。证明不会对 causal denominator base 做 Together/Cancel，也不会执行 regulator expansion。EFTrix IR 始终是权威表示；下一 reduction/expansion stage 继续消费 canonical EFTrix expression，而不是 FeynCalc 改写后的副本。

当前 fresh 验收覆盖：OPMC 一圈当前 35 个 bare integral tasks；其中 5 条有限支撑实发射路径从 task 经 phase-space、Fourier、radial 到 scalar-endpoint 五级全部 round-trip；一个真实 multi-subfamily IBP projection；以及 EEC 当前二圈完整 `BareMatrixElementIR` 的 152 个 source、148 个解析 evaluation 和含 Kampé de Fériet 的最终裸表达式。这个互操作证明是表达式表示一致性，不把 OPMC 尚未完成的物理积分宣称为闭合。未来每个 `ExpansionStageIR` 的 coefficient tree 和可重建 stage expression 必须复用同一 round-trip 规则。

## 7. QGRAF：协议、执行与资源生命周期

[QGRAFProjection.wl](Kernel/Calculation/QGRAFProjection.wl) 将 compiled 规则/source topology 投影为后端数据；[Backends/QGRAF.wl](Kernel/Backends/QGRAF.wl) 只负责该明确任务的渲染、执行和解析。用户请求的圈数、内部 coupling 目标与投影后图拓扑的圈数应按各自字段解释，不能用后端正常退出证明请求的物理贡献已经完备。

当前投影对两个带标签的源加入一条明确的非物理 self-conjugate auxiliary bridge，使没有物理发射的源也具有后端允许的顶点度数，并包含物理上不连通的真空项。逆投影验证该唯一 bridge 的数目、端点、增广连通性及 cycle rank 后才剥离它；它不产生物理传播子、cut 或积分变量。物理 multigraph 的拓扑由 `GraphTopologyData` 按 `E-V+C` 重建。该辅助构造保持带标签源的图自同构权重。

增广 loop 数从完整有限顶点集的 valence/coupling 线性恒等式推导：bulk 使用 degree-2，source 使用物理 degree；coupling budget 与源数须给出唯一非负整数。线性关系不存在或预算未消去解的歧义时拒绝。它不是把用户 LoopOrder 当成 QGRAF topology loops，也不由 Born 的最小粒子数猜测。当前 scope 仍为两个标签源，不宣称任意多算符插入。

公开接口为 `CompileQGRAF36Job[workID, compiledProblem, backend]`、`RunQGRAF36[job]`、`ParseQGRAF36Output[job]`。`backend` 使用 `QGRAFBackend["3.6", <|"Executable" -> executable, "JobDirectory" -> directory|>]`；路径由调用者提供，本机配置见 AGENT，不写入通用算法。

每个 job 使用固定文件名 `qgraf.dat`、`qgraf36.model`、`qgraf36.sty`、`qgraf36.out`。目录必须是本次获授权、已建立的独占通信目录，不能拿用户既有目录或另一个正在运行的 job 来测试清理。

| 操作 | 当前行为与调用者职责 |
| --- | --- |
| 编译 job | 生成文本和 projection，不代表已经执行 QGRAF。 |
| 执行前 | 先验证文件布局，再检查目录和输入；已有任何固定通信文件均报冲突，不覆盖、删除或复用陈旧输出。 |
| `RunQGRAF36` 成功 | 返回进程结果，输入/输出暂留给随后的解析；调用者必须继续 Parse，不能把此返回值当成图记录或最终结果。 |
| 执行失败/中止 | 写入失败不得启动后端；部分写入、启动/退出错误及中止路径尝试清理本次文件，清理失败须报告。不能终止其他任务。 |
| `ParseQGRAF36Output` | 完整验证后返回图记录列表，随后清理固定通信文件；正常失败及解析中止也执行清理。该入口消费的是当前 job 的通信文件，不能用来反复读取先前作业结果。 |
| 目录清理 | 程序不递归删除调用者目录。调用者在文件清理结束后，只删除本任务自行建立且已空的目录；系统强制终止造成的残留须核实后报告。 |

机器协议头尾是 `EFTrixQGRAF36|3.6` 与 `ENDEFTrixQGRAF36`。解析逐记录执行，保留空记录以便拒绝非法空白；检查数字完整性、有理数分母、字段数、别名、block 闭合、引用和重复 diagram ID。尾后内容、截断或垃圾不能成为成功的空列表/前缀列表。

合法零图输出只有在头尾和结构均有效时才返回 `{}`；这只表示该后端任务生成零图，不证明整个计算为零。不可读文件或解析失败返回失败，清理失败不能被成功结果覆盖。

## 8. 显示、失败和完成的含义

[Presentation.wl](Kernel/Presentation.wl) 在主包实现末尾加载。支持对象的 `StandardForm` 在 Notebook 中使用可展开且可解释回原对象的摘要；无前端的 box 表示仍保留 `InterpretationBox`。`OutputForm` 使用短文本，`InputForm`/`FullForm` 保留完整结构。

显示只读取现有摘要字段，不触发 Compile、validator、后端、文件读写或完整数据库遍历。缺失/失败表达式、未完成相空间约束及尚未积分状态在相应摘要中可见。合法特殊函数表示本身不是失败。摘要不是完整合法性检查器，更不是通过补标签获得成功的接口。

当前若干公开输入边界使用 `Failure` 的 `MessageTemplate` 和详情给出具体要求；不修改系统 `Failure` 的全局显示。调用者仍须检查真实返回值、失败详情与未完成条件，不能仅凭摘要长度或 head 决定继续计算。

| 状态或动作 | 只说明 | 不说明 |
| --- | --- | --- |
| Resolve/Compile 成功 | 当前输入关系被解析，规则/源定义被编译。 | 物理量已计算。 |
| Bare 构造/验证成功 | 当前 realization 的裸动量对象符合受检契约。 | 物理模型一般完备、积分完成或编辑后的对象仍正确。 |
| `Normalized` / constraint `Accepted` | 相空间构造或对应支持算法完成其阶段任务。 | 全部积分、极限和减除闭合。 |
| `Unreduced` / `Rejected` / `Failure` | 有未完成条件或失败，需要按实际返回内容处理。 | 可以置零或删贡献。 |
| `NotRequired` | 在当前明确输入下该步骤不需要。 | 缺少算法可以伪装成不需要。 |
| 程序检查通过 | 被执行的程序路径和反例通过检查。 | Ward/RG 恒等式或最终物理量正确。 |

## 9. 当前程序性验证范围与尚未完成项

本节只说明**哪些当前接口／validator 路径已经有程序性覆盖，以及这些覆盖的边界**。它不是物理验收档案，也不以图号、运行时长、检查项数量、某次输出值或保存对象作为永久基线。源码改变后，实际使用仍按受影响范围重新验证；这里记录的“覆盖”不授权跳过当前输入的 validator。

当前程序性覆盖可分为三类：

1. **生产对象构造与契约**：代表性 OPMC 输入从 request resolve／compile、QGRAF、forward graph、physical cut、momentum routing、measurement／kinematics、`BareIntegrandIR`、rapidity materialization、`OnShellPhaseSpaceIR` 到 `IntegralTaskIR`；同时覆盖相关量纲／索引／measure 约束、QGRAF parser、失败传播和通信资源生命周期。`CompareIntegralTasks`、transform evidence 及 coefficient/backend-input qualification 的程序边界也在当前覆盖中。
2. **full-virtual polynomial-family 路径**：满足 §6.8 的 full-dimensional 条件时，可从含一个或多个 virtual loops 的当前 `IntegralTaskIR` 构造 `IBPFamilyProjectionIR`；完整 scalar-product 空间按 `L(L+1)/2+LE` 构造，缺失方向由 exact-rank auxiliary closure 补齐，独立 denominator 保持单 family，相关／过完备 affine denominator 只有在非零常数 relation 与 prescription residual 都被精确证明时才拆成多个独立 subfamilies。projection validator 会从 source task 重算 loop context、coordinate bindings、denominator records、relation、coordinate map、Laurent decomposition 和全局组合；程序性覆盖包含多 loop-loop／loop-external coordinates、不可约 numerator、`E=0` vacuum 与拒绝 unresolved subintegral。该链已从当前真实 OPMC 二圈 request/source 构造合法 full-virtual family，并在当前源码身份下通过 NeatIBP→Kira exact reduction；当前已验收的 VV family 为 master-free。各 `IBPReductionProblemIR` 仍分别进入 direct Kira 或 NeatIBP→Kira scope，§6.14 要求全部 reduction results 完整覆盖后才能统一回装 masters。满足 §6.12 单 massless quadratic × 单 null scalar-product 条件的 source task 仍只在严格单圈入口下由 `EvaluateOneLoopNullScaleIntegral` 返回可重建的零 `AnalyticIntegralEvaluationIR`。Euler 解析、null-scale zero 与 master／normalization 衔接各有独立重建检查，彼此不外推。只有 `Plus`／`Transverse` phase-space coordinates 的 real-emission 任务不会因此自动取得 IBP projection 或 null-scale 资格，当前也不执行 reverse unitarity。
3. **受限 real-emission 直接解析路径**：§6.11 的 positive light-cone compactification、§6.13 的单 full transverse Fourier/Bessel 角积分、局部 eikonal／propagator scalarization、§6.15 的 `t=r^2` radial rational/Hankel、§6.16 的单 scalar support 标准化、§6.17 的 endpoint convergence proof 与 §6.17a 的 exact scalar integration 都各自有重建 validator。Fourier scalarization 保留 propagator power／pole 并对未允许的方向依赖失败；radial evaluator 对 prescription-free 偶径向有理核统一做 exact normal form，覆盖多 affine factors、重复／更高整数幂和多项式 numerator，并对非偶／非有理结构、一般 prescribed denominator 或无共同初始收敛带失败。endpoint 分析只研究积分坐标在物理端点的局部幂次、Bessel argument 分支、余项阶差和初始普通收敛域；它不对维数、快度或其他 regulator 做 Laurent/series expansion。随后 `EvaluateScalarEndpointIntegrals` 在这些证明成立时对完整 kernel 做 exact analytic integration，并通过亚纯延拓保留全部 regulator 依赖。多个 Bessel 同项、当前 special-function scope 外的核或余项证明未完成时失败。因此一个上游对象验证成功不表示后续每一入口都会接受它。

独立物理检验与上述程序性范围严格分开。一般运动学、颜色、重数与多圈规范恒等式、integrated overlap、跨贡献 regulator cancellation 以及最终物理量验证按 [PLAN.md](PLAN.md) 的未完成范围推进；程序 validator、后端 reduction 或文档更新均不能替代这些物理检验。

仍未交付的能力包括：其余 real-emission／phase-space 任务的完整表示覆盖，尤其多 transverse vector、张量角结构、耦合多径向变量、非有理 radial denominator、一般 prescribed affine radial pole、§6.12a 严格分离缩放范围之外的 mixed virtual／phase-space、declared subintegral 的受检 spectator 化与确有需要时的 reverse unitarity；§6.17 scope 外的多个 Bessel 同项、需要多次 endpoint Taylor subtraction 的更强外参数奇点、更高 regulator 展开阶、一般更广 Bessel asymptotic；真实多圈请求中其余 full-virtual contributions 的完整 family 覆盖、可证明去重与逐 family 后端 reduction；当前直接解析 scope 外仍有非空 master 时所需的 loop eikonal／general-polynomial master 解析与更广函数空间；请求级完整贡献的 integrated overlap/zero-bin、反项、归一化和重整化；任意 `n_f`、Glauber 或其他 EFT 模型；任意 multiplicity／运动学的一般物理证明。NeatIBP→Kira 本身仍只负责 reduction；只有额外通过 §6.14 的 master identity、解析值和归一化检查后，才可形成相应积分后的源投影表达式。

当前存在完整任务、有限等价判定、变换证据、`L>=1` full-virtual IBP 投影（包括完整 loop-loop／loop-external scalar-product closure、不可约 numerator、`E=0` vacuum 与受检相关 affine denominator 到独立 subfamilies 的 exact decomposition）、坐标／Fourier／`t=r^2` 一元径向有理正规形与 Hankel/Bessel、scalar-support／endpoint convergence proof、exact scalar-moment 解析对象、Euler／严格单圈 null-scale 解析对象以及多 subfamily master 回装入口；§6.18 另提供显式、失败即停止的步骤组合。它们各有本文声明的输入边界。真实 OPMC 二圈 source 已证明这条 full-virtual adapter 与 native NeatIBP→Kira 可在至少一个实际 family 上闭环；其余真实多圈 family 覆盖、mixed virtual／phase-space、declared-subintegral spectator 证明、耦合／非有理或一般 prescribed 的径向结构、更广 endpoint/special-function scope 以及请求级物理闭合仍未由这一代表性 family 得到保证。

源码变化时更新本文相应章节，不追加并行的目录、字段或施工状态；物理定义变化时按影响范围重新计算和验收。权限、无答案路由、资源与临时验证清理规则仍统一遵守 AGENT。
