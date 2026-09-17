# EFTrix

**EFT Matrix Element Calculation · 开发版本 0.2.0**

EFTrix 是用 Wolfram Language 实现的 EFT 矩阵元计算框架。当前提供一个有明确范围的 SCET-II 模型，以及从物理声明到裸积分、相空间表示和区域减除项的计算接口。面向其他 EFT 和高圈计算是框架的设计方向，**不表示已实现多个模型或任意高圈的完整物理量求值**。

## 约化程序的入口与分层

`Kernel/Calculation` 负责模型／请求到待积分贡献；`Kernel/Reduction` 负责完整积分任务、变换编排、证据与 master 回装；`Kernel/Mathematics/Integrals` 和 `Kernel/Mathematics/Distributions` 分别持有积分与端点数学内核。IBP 的 affine 坐标、Laurent 分解和相关 affine denominator 的受检 exact partial fraction 使用统一多项式算法；后者只在非零常数 relation 与 prescription residual 都被精确证明时拆成独立 subfamilies，不按表达式外形或物理案例堆叠规则。当前源任务到 IBP 的物理积分域覆盖受检的一个或多个 full-dimensional virtual loops，要求没有剩余 phase-space coordinate 或未证明的 declared subintegral spectator；mixed virtual／phase-space 仍不是当前 IBP admission scope。

对已构造的 `task`，可以显式组合数学阶段，例如：

```wl
projection = RunIntegralReduction[task, {
  IntegralReductionStep[BuildIBPFamilyProjection, {}]
}];
```

纯相空间任务可显式串联正光锥参数化、Fourier、radial、scalar-support 和 ordered endpoint 阶段，完整示例见 [ARCHITECTURE.md §6.18](ARCHITECTURE.md#618-显式约化流水线与数学内核所有权)。入口先检查整条阶段契约，运行中首次失败就停止并保留原始原因与最后合法 IR；不自动换路线、不运行后端、不产生永久中间文件，也不声称扩展了各数学算法的适用范围。

## 当前能做到哪里

当前生产链可以解析请求、编译模型与源、通过 QGRAF 生成图、构造物理 cut、路由动量、编译测量与运动学约束，并逐个规则 realization 组装 `BareIntegrandIR`。随后可按显式处方物化 rapidity 因子，以显式 light-cone basis 生成 `OnShellPhaseSpaceIR`，并在已有区域算法的适用条件下构造 overlap/zero-bin 项及其 inclusion-exclusion 系数。

**裸积分组装不执行相空间坐标化；相空间坐标化和约束消元不等于积分求值；生成减除项也不等于减除后的物理量已完成。** 当前没有把任意 `CalculationRequest` 自动闭合到最终物理答案的统一求值入口。下面列出的能力都是有独立 validator／proof scope 的当前数学步骤；一个步骤成功不会自动授权下一个步骤。

对 full-virtual 任务，当前可以在明确条件下把含一个或多个完整虚圈的 `IntegralTaskIR` 精确投影成一个或多个独立 IBP subfamilies：scalar-product 空间按 `L(L+1)/2+LE` 闭合，保存显式 loop-loop／loop-external bindings，并以 exact rank 选择必要 auxiliary denominators；相关 affine denominators 只有在处方安全的非零常数 relation 已被证明并完成全局重构时才分解，多项式 numerator 通过同一坐标映射进入 family index。每个 `IBPReductionProblemIR` 再分别进入 direct Kira 或 NeatIBP→Kira reduction，全部 reduction results 由统一 master 回装入口重新组合。Euler 组件仍只解析其窄范围内的一圈二次 family integral；一圈 null-scale 定理也保持严格单圈入口。只有再通过 master identity、normalization 和 reduction 衔接检查后，某个解析 integral 才能作为相应 reduction master 的求值，不能把这些一圈解析接口本身简称为“已求出任意 master”。

对当前受支持的 real-emission 直接解析路径，正光锥坐标可以先做保真紧致化；随后 `ReduceTransverseFourier` 在**单个** full transverse vector、实线性 position-space Fourier phase，并且其他 transverse dependence 能被局部规则证明为 scalar/radial 的条件下执行角向 Fourier/Bessel 积分。输入不要求预先只含 scalar denominator：Fourier 层可以把局部证明为 radial 的 longitudinal eikonal 或普通 propagator **scalarize**，但 scalarization 只改写表示；普通 propagator 的 `power` 和 `IRPolePrescription` 原样保留，`±i0` 不在这里删除，也不表示这个 scalar denominator 已经可以做径向积分。

径向求值采用 [ARCHITECTURE.md](ARCHITECTURE.md) §6.15 的 **`t=r^2` radial rational/Hankel scope**：每个顶层 Fourier term 的 prescription-free 偶径向依赖先整体变成可重构的一元有理函数，再统一 partial-fraction 成 Polynomial／Homogeneous／Affine pieces，因此可处理多个 affine factors、重复／更高整数幂和多项式 numerator，不再按 `j`/pole 组合表枚举。Polynomial pieces 只在明确的 positive Fourier-scale branch 上作为 zero-scale contact distributions 消失；非零 `±i0` homogeneous simple poles 完全留在 ordinary 有理代数外，只在 `t` valuation 与初始收敛带证明成立时处理。成功结果可以同时含 Bessel-K、Gamma／幂函数和 contact-resolution 证书。

单 scalar support 区间可以在 ARCHITECTURE §6.16 的独立条件下标准化。endpoint distribution 会在 `x=0` 和 `x=1` 分别构造 local leading/gap；单个 `IRBesselK` 的小参数端点由 argument valuation 决定，因此 mirrored `x=1` Bessel 与一般 Bessel-free 双端点都走同一 local subtraction，而不再依赖一个特定双端点 monomial。系数 Laurent 阶数由分布核最低阶自动反推所需窗口，两个端点的共同普通收敛域若不存在则显式分别亚纯延拓。当前 source adapter 仍限定 Becher–Bell `Analytic -> Dimensional`、两个零阶请求、当前 Bessel 主支和简单 dimensional coefficient pole；ordered distribution 完成仍不等于内部 scalar coordinate 已积分。详见 §6.17。

对通过 §6.16 结构门的一组 scalar-endpoint contributions，§6.17a 还提供 `EvaluateScalarEndpointIntegrals` 与 `CompleteScalarEndpointIntegralRegulators`：前者逐完整 additive term 证明 `±i0` 分母的开支撑实非零、有限处方的绝对支配和两个端点各自的局部收敛／延拓条件，再通过公共正半轴 chart 与解析 scalar moments 求出贡献和；后者冻结 `IRTransverseRadius` 等语义对象后，按 request 声明顺序执行积分后的 regulator Laurent 展开。两类结果都由 `ValidateAnalyticIntegralEvaluationIR` 从源对象严格重建。当前 OPMC 一圈 `Bare` 的八个 real contributions 已通过这条链；正横向距离分支须显式声明，`b=0` 接触项不在该结论内。

当前冻结 OPMC 二圈 `Bare` 请求的 VV 子集已完成全部 realizations 的组装、适用尺度证明、全部合法 IBP families 的 fresh NeatIBP→Kira exact reduction 及逐源回装；实际归约结果为 master-free。该验收只覆盖同一请求的 VV 子集，不代表 RV／RR 或完整二圈 request 已解析闭合。当前本地基线以 `main` 的 `HEAD` 为准，包含 Lie `StructureConstant` 闭合、family coordinate/negative-power 映射、NeatIBP 子进程 SpaSM preload，以及 Clifford／Lorentz／inventory、整图分类和显式 representation pipeline。backend-neutral coupled scalar/quadratic 表示仍只在声明的有限范围验收；提交状态不扩大各数学步骤的准入范围。

**当前冻结 OPMC 请求已完成 Bare 二圈验收，完整积分结果尚未完成。** FORM 扩展补齐了紧凑物理极化投影张量的精确渲染、完整输出读取、大整数续行解析及调用者声明的单项容量；有序 Clifford 子节点逐段展开，源 Gram 证明的零范数子串在求迹前精确约简，迹后标量积映射先于排序。分段保留原非交换次序、trace line 与完整指标作用域检查。RR／RV 组装路径的全部 cuts 及合法 realizations 已完成 Bare → IntegralTask，完整来源集合、realization identity、cut metadata 和 request contract 核对通过，无遗漏、重复或组装失败。当前生产 inventory 复用完整输入和来源的精确比较，以输入区间标记诊断对象，以已有完整 canonical string 查找 family，并使用 projection 内的子族序号；独占 worker 池的同步响应无需额外请求 UUID。源码文件内容身份检查仍保留，跨问题归约回装核对完整问题证据。该改动不等于已完成全请求资源验收，积分解析闭合及整体性能验收仍未完成。

当前直接任务是同一冻结请求剩余 RV／RR 的合法数学表示与第三方后端 fresh 求值、源域和分布条件、ordered limits，以及终端解析结果与完整 source 集合的逐一对应。后续从当前源码 fresh 重建所需输入，不跨会话保留科学中间对象，也不把重复组装 benchmark 当主任务。mixed virtual／phase-space、declared-subintegral spectator 和其他新结构的适配只由实际输入与所选后端需求触发，不能把不满足当前准入条件的任务伪装成 full-virtual family；只有新的合法 family 实际返回非空 masters 时才进入其解析 master／boundary 求值。`Subtracted`／`Renormalized` 请求需要的 integrated overlap、反项与重整化仍由相应目标阶段处理，不能加到 `Bare` 请求。FORM、Blade、Kira／NeatIBP 只承担各自 [ARCHITECTURE.md](ARCHITECTURE.md) 声明的受限任务；任何单个后端成功都不等于任意请求已经得到最终物理结果。FeynCalc 与通用外部解析积分器尚未进入最终闭合链，不扩建自有通用参数积分器。

当前源码的模块、接口、返回类型、数据所有权及未完成边界以 [ARCHITECTURE.md](ARCHITECTURE.md) 为准；本页不另维护一套字段或阶段状态表。

## 整图分类与结构计数

R／V、RR／RV／VV 是相对于同一物理通道 Born 的**完整 cut contribution** 类别。cut 粒子总数、T／AntiT 分支圈数和两侧圈数之和是结构信息，不能直接读成真实发射次数，也不决定后端算法。当前 OPMC 的 Born cut 为单 quark；三粒子 cut 在其二圈请求中是 RR，而不是三次真实发射。

从当前源码分别生成同一通道的 `cuts` 与 `bornCuts` 后，使用 `classification = ClassifyCutContributions[cuts, bornCuts]` 得到独立分类记录。该入口重建整图分区与圈数，要求显式且相容的树级 Born 参照，不修改原图；没有参照、参照歧义或不支持的拓扑会失败。`SelectContributions` 仅用于结构字段和结构标签筛选，不能用它绕过 Born 参照直接指定 R/V。当前字段、返回值和有限验收范围见 [ARCHITECTURE.md](ARCHITECTURE.md) §4.4。

完整图分类与组装来源覆盖不能替代二圈积分和物理检验。当前 RV／RR 的剩余求值与逐源回装必须覆盖同一冻结请求的全部合法 realizations，不能用已验收的 VV 子集或代表性 RR 样本替代。已落地的通用 Lie 收缩、处方无关有理因子消去、零投影来源记账和显式 null-plane 缩放证书各有独立适用条件；它们不按 VV／RV／RR 标签或已知积分答案返回零。下一实施依赖及可重建阻塞结构见 [PLAN.md](PLAN.md) §0.1；已有合法 family 继续使用第三方 reduction，不扩建自研通用积分器。

## 当前性能状态

当前实现减少重复算术和扫描：FORM 按语法层批量构造精确算术，以实际标量别名检查多项式资格，保留 `Factor` 并删除其后的重复同域 `Together` 自证；相空间在一次调用内共享坐标名称和分母 occurrence 提取；有界 inventory 执行器合并本次已检查的块时不再重验同一输入，同时直接复用完整输入比较与已有 canonical string 索引，避免生成重复摘要。公有入口、处方、指标、逐项积分域、精确 family 映射和最终来源重建检查保持；一般因式分解与积分求值的剩余成本并未消除。

多图性能整改的当前主线是**控制符号代数的中间表达式规模**，不是继续逐图计时或先增加进程。当前组装支持每个 cut 一次准备与按需 realization；Clifford 路径按指标连通块隔离独立因子、优先消去可收缩矩阵链、在活动块内完成 Lorentz 收缩后再恢复旁观因子。等价证明先比较受检的因子化规范形，再对未决残差展开；IBP inventory 保留完整源证据，支持按原输入区间确定性合并与逐源 reduction 回装；`RunIBPFamilyInventory` 对当前内存任务／投影列表执行显式预算约束的本地有界并行波次，绑定当前源码、输入和 worker 身份，保留失败与未完成范围。该入口尚未实现 projection 压缩、realization 全链路流式生成或原生后端统一调度；资源限制与故障验收边界见 [ARCHITECTURE.md](ARCHITECTURE.md) §3.1–§3.3、§5、§6.8a–§6.8b。

当前已提交实现将 massless physical-gluon projector 保留为 compact rank-two tensor，按显式 momentum/reference/wires 精确收缩，避免提前形成独立偏振和式的 Cartesian product；Lorentz reducer 在单次调用内复用完整输入相同的双线性计算，并在任何出口释放。入口拒绝已知零 reference denominator 和未声明对称性的空间，不用化简掩盖无定义的 projector。该实现经过局部精确恒等式核验，并用于同一冻结二圈请求全部合法 realizations 的 Bare、rapidity、on-shell 和 `IntegralTaskIR` 构造与来源覆盖验收。任意张量网络的覆盖与复杂度仍有独立边界。 多向量局部 scalarization 由单向量与耦合路径共享；已提交的 `BuildCoupledTransverseRepresentation` 在单个乘法 Fourier phase 的范围内将真实 phase-space task 压成保真 backend-neutral scalar/quadratic 表示，并用重建 validator 防止篡改。它的用途是后端适配和资格证据，不是继续在 EFTrix 内实现一般横向积分算法。当前算法边界见 [ARCHITECTURE.md](ARCHITECTURE.md) §3.3／§6.13a。

当前实现还包括两处 `CoupledTransverse.wl` 的多 Fourier phase 合并和 `IntegralScaling.wl` 的受检 phase-space spectator 扩展。前者只在每个原指数都是有定义的有限复标量的共同域使用指数乘积恒等式，并保留原 phase factors 和定义域义务；相位中的奇异性即使在合并后消去，也不自动扩大原定义域。后者只对与剩余 phase-space variables 完全独立、可精确分离的 full-dimensional virtual kernel，在完整原 task 上固定 spectator 坐标和源语义后生成缩放证书，没有放宽 IBP 或严格单圈 null-scale 的准入。当前 RV 全部源行已实际调用严格 evaluator；合格 null-plane 证书通过完整重建。无外尺度单传播子还完成了保处方的条件性 dilation 恒等式核对，但公有 evaluator 尚未支持纯 dilation；两类缩放证据的 spectator 域与分布合法性仍待核验，依赖 phase-space coordinates 的核仍未完成积分。

当前 literal-zero 源已从 fresh 原始矩阵元证明 prescribed denominators 独立时恒零，并精确恢复原分母、重建完整 source task，完成原请求顺序的零阶展开。该有限数学证明使用完整有限处方家族的线性性，未新增通用终端求值接口，也不把零表达式、已接受 constraints 或空 residual 本身视为一般闭合条件；原 evaluator 失败与来源未被删除。终端证据准入及与完整请求的接续见 [PLAN.md](PLAN.md) §7.7。

Bare 二圈验收已经完成；完整二圈积分结果及其独立物理检验、整体资源性能验收仍未完成。剩余积分表示转换、源域证明、终端 ordered limits、逐源回装、请求级解析闭合和独立物理检验仍按 [PLAN.md](PLAN.md) 的依赖推进；完整组装、来源覆盖或 IR validator 不能替代该验收。

## 请求与模型范围

用户请求的阶数数据只有 `LoopOrder`，取非负整数。`PerturbativeOrder` 是按模型声明派生的内部 coupling bookkeeping，不是另一个用户输入；当前 SCET-II 模型声明每 loop 增加两个 `StrongCoupling` 次数。`EFTPower` 表示 EFT 小参数缩放，与圈数分开；当前只接受模型定义的 **Leading Power**，没有 subleading-Power 选择器。

`SCETIIReferenceModel` 的范围是 massless、soft/n-collinear/nbar-collinear modes、projected collinear quarks、内部 Feynman gauge、三个 sector 的 ghost/antighost，以及单 active reference flavor。物理 gluon cuts 使用显式 physical-polarization projector，ghost 不作为物理 cut 粒子。模型不包含 Glauber，不提供任意 `n_f` 的运行时求和，也不宣称覆盖所有 SCET-II 过程。

Collinear 多胶子 contact 来自显式 `BulkVertexFamily` 模板，按本次 coupling budget 有限实例化；Wilson 发射来自源声明与通用展开机制。当前 Becher–Bell 因子由 **cut physics 授权**，从 `CutMeasureData` 中的 `IRCutPhaseSpaceFactor` 物化，不由 source/Wilson attachment 授权，也不施加到纯 virtual edge。

模型定义入口见 [Model.wl](Kernel/Physics/SCETII/Model.wl)。未完成的实现、物理验收及按需扩展统一见 [PLAN.md](PLAN.md)；计划不保留已完成且验收的内容，程序联调通过也不能替代物理检验。

## 从当前源码加载

在新的 Wolfram 内核中先执行以下代码。`projectRoot` 是本机 checkout 位置，不是算法中的模型参数。

```wl
projectRoot = "D:/Fun/AI/Projects/EFTrix";
Get[FileNameJoin[{projectRoot, "Kernel", "EFTrix.wl"}]];
Get[FileNameJoin[{
  projectRoot, "Kernel", "EFTrix", "Physics", "SCETII.wl"
}]];
```

两个公开 context 分别是 ``EFTrix` `` 和 ``EFTrix`Physics`SCETII` ``。注册或安装 paclet 后可通过对应 context 加载；核对当前 checkout 时仍应使用上面的显式 `Get`，不能仅凭已有会话中的 `Needs` 成功判断加载了当前源码。项目尚未声明已验证的最低 Wolfram 版本，版本元数据见 [PacletInfo.wl](PacletInfo.wl)。

下面只编译 OPMC 的一个零圈、`Bare` 目标请求，不运行外部后端、不保存计算输出，也不返回已积分的 DGLAP 结果。示例显式声明 `JL` 的数学域、Becher–Bell analytic 与 dimensional regulator 的有序极限及零阶展开、无重整化目标，以及最终解析对象；这些值只属于这个结构示例，不是未来多圈请求的隐式默认值。

```wl
Get[FileNameJoin[{
  projectRoot, "Examples", "OPMC", "QuarkDGLAPProblem.wl"
}]];
jlParameter = IRScalarParameter["OPMC.JL", <|
  "Expression" -> IRScalar[JL], "Domain" -> Complexes,
  "Assumptions" -> {}, "MassDimension" -> 0|>];
analyticRegulator = IRScalarParameter["SCETII.AnalyticExponent", <|
  "Expression" -> IRScalar[SCETIIAnalyticExponent], "Domain" -> Complexes,
  "Assumptions" -> {}, "MassDimension" -> 0|>];
dimensionalRegulator = IRScalarParameter["SCETII.Dimension", <|
  "Expression" -> IRScalar[SCETIILorentzSpace[[2, "Dimension"]]],
  "Domain" -> Complexes, "Assumptions" -> {}, "MassDimension" -> 0|>];
request = CalculationRequest["OPMC.CurrentSoft", <|
  "LoopOrder" -> 0,
  "TargetStage" -> "Bare",
  "Parameters" -> {jlParameter},
  "RegulatorLimits" -> {
    <|"Name" -> "Analytic", "Parameter" -> analyticRegulator,
      "Limit" -> IRScalar[0], "ExpansionOrder" -> 0|>,
    <|"Name" -> "Dimensional", "Parameter" -> dimensionalRegulator,
      "Limit" -> IRScalar[4], "ExpansionOrder" -> 0|>
  },
  "Renormalization" -> None,
  "AnalyticTarget" -> <|
    "Kind" -> "MatrixElement", "Representation" -> "ImpactParameterSpace"|>
|>];
problem = OPMCQuarkDGLAPProblem[request];
compiled = If[
  FailureQ[problem],
  problem,
  EFTrix`CompileSCETProblem[
    problem["Model"], problem["SourceContract"], problem["Request"]
  ]
];
compiled
```

[QuarkDGLAPProblem.wl](Examples/OPMC/QuarkDGLAPProblem.wl) 声明 current-soft 源、测量、cut scheme 与运动学约束；[QuarkDGLAPDetector.wl](Examples/OPMC/QuarkDGLAPDetector.wl) 只提供该问题的 detector 参数。可复用 detector 实现在 `Kernel/Physics/Measurements/`，Example 不拥有另一套计算算法。

## 使用边界

`AssembleBareIntegrand` 成功时返回逐 realization 的对象列表，即使只有一个对象也不自动解包；失败不是空贡献。后续 rapidity 和 phase-space 接口作用于单个对象，处理列表时须保留失败和贡献身份。`SCETIIApplyRapidityRegulator` 不是可重复调用的幂等入口。

Notebook 默认显示摘要，终端 `OutputForm` 显示短文本；`InputForm[compiled]`、`FullForm[compiled]` 和对象内的数据可用于检查详情。摘要只陈述阶段，不代表对象已完成积分、物理检验或任意编辑后的全量验证。

真实 QGRAF 执行需要调用者显式提供 `Executable` 和独占的一次性 `JobDirectory`。本机指定可执行文件及授权规则只在 [AGENT.md](AGENT.md) 维护；`RunQGRAF36` 成功后仍须调用 `ParseQGRAF36Output` 完成解析和通信文件清理。完整生命周期见 [ARCHITECTURE.md](ARCHITECTURE.md) 的 QGRAF 章节。

## 文档导航

| 文档 | 唯一职责 |
| --- | --- |
| [AGENT.md](AGENT.md) | 项目原则、权限和资源边界、本机 QGRAF 配置。 |
| [ARCHITECTURE.md](ARCHITECTURE.md) | 当前代码结构、接口与数据契约、能力及验证范围。 |
| [PLAN.md](PLAN.md) | 唯一待办计划：未完成实现、待物理验收、按需扩展及其完成条件。 |

文档原位更新，只保留最新状态、当前定义和仍有效的待办；已完成的施工步骤、运行日志及历史输出不作为当前文档保留。历史由 Git 承载，文档和旧结果均不是运行时计算输入。
