# EFTrix

**EFT Matrix Element Calculation · 开发版本 0.2.0**

EFTrix 是用 Wolfram Language 实现的 EFT 矩阵元计算框架。当前交付一个有明确范围的 SCET-II 模型，以及从物理声明、图生成、cut、裸积分、相空间表示到受限解析约化/积分的计算链。面向其他 EFT 和更一般高圈问题是框架设计方向，不表示已实现任意模型、任意运动学或任意高圈最终物理量的一键求值。

## 当前开发基线

EFTrix 节点上的 **`/workspace/EFTrix` 是当前唯一权威源码 checkout**。开发、Git 提交、Linux/Wolfram 验证都从这里进行；其他节点只消费已提交的当前源码用于交互或测试，不拥有另一套源码定义。

当前仓库只保存当前源码、Example 和项目文档：

```text
/workspace/EFTrix/
├── Examples/
│   ├── OPMC/
│   └── EEC/
├── Kernel/
│   ├── Backends/
│   ├── Calculation/
│   ├── EFTrix/
│   ├── IR/
│   ├── Mathematics/
│   ├── Physics/
│   ├── Reduction/
│   ├── EFTrix.wl
│   └── Presentation.wl
├── AGENT.md
├── ARCHITECTURE.md
├── PLAN.md
├── PacletInfo.wl
└── README.md
```

源码仓库只包含上面的当前目录。第三方软件、任务 scratch 和用户数据均位于源码仓库之外；具体可执行文件必须由当前运行环境或后端对象显式提供，算法不推断机器路径。

## 约化程序的分层

`Kernel/Calculation` 负责模型／请求到待积分贡献；`Kernel/Reduction` 负责完整积分任务、变换编排、证据与 master 回装；`Kernel/Mathematics/Integrals` 和 `Kernel/Mathematics/Distributions` 分别拥有积分与端点数学内核；`Kernel/Backends` 只负责明确第三方工具的协议适配。

对已经构造的 `IntegralTaskIR`，约化步骤显式组合，例如：

```wl
projection = RunIntegralReduction[task, {
  IntegralReductionStep[BuildIBPFamilyProjection, {}]
}];
```

纯相空间任务可以在各自准入条件成立时依次进入正光锥参数化、Fourier/Bessel、径向求值、scalar-support、endpoint 收敛分析和 exact scalar analytic integration。流水线首次失败即停止，并保留原始原因与最后合法 IR；不按图号或过程名自动换路线。Bare 主线不生成 regulator-expanded endpoint distributions。

## 当前能做到哪里

当前生产链可以解析请求、编译模型与源、通过 QGRAF 生成图、构造物理 cut、路由动量、编译测量、等式运动学约束与显式 phase-space support，并逐个 realization 组装 `BareIntegrandIR`。`CutStatePhaseSpaceSupport` 将选定 cut 粒子的 light-cone 投影按 `"Sum"` 或 `"Each"` 聚合后施加显式上界，并物化成 `IRTheta`；它只改变积分域，不选择或修改 rapidity regulator。随后可按唯一活跃的模型处方物化 rapidity 因子，生成 `OnShellPhaseSpaceIR`，并在算法适用时构造 overlap/zero-bin 项及 inclusion-exclusion 系数。

对 full-virtual 任务，当前可以在明确条件下把一个或多个 full-dimensional virtual loops 的 `IntegralTaskIR` 精确投影成一个或多个 IBP subfamilies；当前已接入 FORM、Blade、Kira 与 NeatIBP→Kira 等受限后端接口。IBP family、后端 reduction、master identity、normalization 和解析 master 求值是不同阶段，任一阶段成功都不自动表示原物理贡献已经积分完成。

对当前支持的 real-emission 路径，已实现正光锥紧致化、单 transverse vector 的 Fourier/Bessel 角积分、`t=r^2` 径向有理/Hankel 求值、单 scalar support 标准化以及受限 scalar analytic moments。Bare 计算的终点是所有积分完成后的 exact regulator-dependent **闭式解析表达式**；Gamma／Beta／超几何函数、调节参数相关幂以及它们的亚纯奇点都原样保留。regulator limit、Laurent 展开、principal-part 提取、counterterm 和 renormalization 都不属于 Bare 边界。

独立的 expression-expansion 模块位于完整 `BareMatrixElementIR` 之后。这里“完整展开”指：对**完整闭式解析表达式本身**执行用户声明的 ordered `SeriesAt`，而不是先挑出某些 pole 因子或手写 Laurent 片段再展开；`ThroughOrder` 只是要求保留到哪个幂次的系数范围，不表示级数收敛性或误差估计。纯数学入口 `ExactLaurentCoefficients[expr,{x,x0,n}]` 现在支持 sums/products、rational algebra、branch-safe powers、`Exp`、natural `Log`、Euler `Gamma`、complete `Beta` 和显式非负整数阶 `PolyGamma`。它返回 exact coefficient map、重构表达式以及真实局部 `LowestPower`；即使 `LowestPower>ThroughOrder`、当前 `Terms` 为空，这个 valuation 仍保留。branch/pole status 不充分、非有限 coefficient、unsupported arity/order、essential singularity 或未知 variable-dependent head 都直接 Failure。`SeriesAt` 对支持类优先使用该 engine；只有“V1 尚未支持这个 head/arity/order”这类能力边界才允许兼容性 fallback 到原 whole-expression `Series`。branch/pole status 未定、nonfinite、essential singularity 等数学资格 Failure 不允许 fallback。`OrderBudget` 记录 backend、fallback reason，并通过 `LocalValuations` 保留每个输入 coefficient 在当前新坐标上的真实最低幂；stage `Valuations` 则只描述已经保留/materialize 的 sparse representation。Gamma/Beta/PolyGamma poles 与 regular factors 的内部补阶仍由完整表达式 exact series 自动完成，用户不手工指定 factor 内部阶数；显式 factorized budget propagation 尚未实现。

除完整 expansion IR 外，当前还提供一个独立的小型数学操作 `PrincipalPart[expression, variable]`。它只接受**已经算好的有限 Laurent expression**，把 `variable` 视为 commuting scalar coordinate，并返回其中所有负整数幂项；其他不含该变量的结构完整保留在 coefficient 中，因此标准 FeynCalc 的 `Pair`/`Momentum`、Dirac chain、color tensor、`b` 等矢量结构都可以直接作为 coefficient。`PrincipalPart` 不调用 `Series`、不取极限、不做 subtraction，也不推断 counterterm、operator basis、mixing 或 renormalization；若变量仍出现在 `Gamma[variable]`、`1/(1+variable)`、分数幂等非 Laurent 依赖中则返回 Failure。`Examples/Expansion/TwoRegulatorPrincipalPart.wl` 展示从已有 mixed series 取 principal part 后由用户自行决定减法与极限，`Examples/Expansion/PrincipalPartFeynCalc.wl` 直接验证标准 FeynCalc 张量/颜色/Dirac coefficient 原样通过。

当前还提供独立的 EFTrix↔FeynCalc 数学表达式互操作层。`MathematicalExpressionView` 从经验证的 task/reduction/evaluation 对象读取当前权威数学 payload；`FeynCalcExpressionData`／`ToFeynCalcExpression` 将 Lorentz、color、Dirac、ordered products、causal denominators、IBP GLI 和 scalar special functions转换为 FeynCalc 10.2.1 可接收的 internal form，`FromFeynCalcExpression` 独立解析 native tree，`ValidateFeynCalcRoundTrip` 验证数学内容往返一致。FeynCalc 按需加载，不参与图生成、积分选择或 expression expansion，也不是第二份权威表达式。当前 fresh 验收覆盖 OPMC 一圈全部 35 个 bare tasks、5 条有限支撑实发射的 phase-space→Fourier→radial→scalar-endpoint 链、真实 IBP projection，以及 EEC 当前二圈的全部解析贡献和完整 bare matrix element；这只证明表示互操作一致性，不改变各物理计算本身的完成状态。

当前 OPMC 的 `PhaseSpaceSupport` 默认声明为所有 Soft cut 粒子的总 `n·p` 满足 `Σ_s n·p_s<Q`；一圈为 `0<k_s^+<Q`。该有限域在 zero-bin 中继承，不能被 homogeneous expansion 消掉。现有一圈算法包含同域 realization 的积分前精确聚合、带减除符号的坐标身份保持、仿射 soft 坐标作用、Fourier 对偶缩放和有限 Bessel 端点处理。共享 Wick/AntiT、Wilson 路径与 QGRAF 投影变化之后，当前源码已 fresh 验收 OPMC 的 0/1/2 圈完整 cut/source-choice 结构：所有 realization 的有序 Wick 奇偶性通过独立 permutation 检查，全部 bulk rules 的 branch-adjoint 往返闭合；0/1 圈 tree-cut 完整密度在两个全局 gluon polarization reference 的同一精确 on-shell 点逐通道相等。该范围不等于完整一圈积分已重新验收，也不等于二圈符号收缩或积分完成；这些请求级工作仍按 PLAN 推进。纯 `Bare` 与含 zero-bin 的 region-subtracted 集合仍由显式接口区分，不自动混用。

**有限支撑 OPMC 的完整二圈积分结果尚未完成。** 当前主线是剩余 RV／RR 的合法数学表示、第三方后端求值、源域/分布条件和逐源 exact-bare 终端结果对应；regulator expansion 不作为 Bare 完成条件。随后其他请求阶段实际要求的 integrated overlap、反项与重整化另行处理。详细未完成项只在 [PLAN.md](PLAN.md) 维护。

## 无纵向截断的 outgoing-dipole soft 问题

`Examples/EEC/BackToBackSoftProblem.wl` 声明 `W_v=P exp[-i g0 Integral_0^Infinity ds v.A]` 与 `O=W_n W_nbar^dagger`，在 `iD=iPartial-g0 A` 约定下取消共同有限端点的规范变换。该问题只测量总横向 recoil，不继承 OPMC 的 `theta(Q-sum kplus)`。

EEC 问题通过 Physics 层的 `SCETIIWithExponentialRapidity[SCETIIReferenceModel]` 明确移除 reference model 的 Becher–Bell cut-local rapidity prescription，并由源几何 `y=b_perp+i tau (n+nbar)`、`tau=Exp[-EulerGamma]/nu>0` 产生 `Exp[-tau Sum[kplus+kminus]]`。随后 `SCETIIWithCutPolarizationReference` 只重建同一模型的物理 gluon cut projector；reference/OPMC 的默认模型本身不被改写。没有物理纵向 cutoff。当前 EEC 默认极化参考为 `n`，对全部图固定，内部传播子保持 Feynman gauge。Bare 积分始终保留有限正 `tau` 与一般 `D`；小 `tau` 或 `D->4` 的展开不属于 Bare 计算。

数学路径由完整被积核决定：纯虚或已证明代数为零的完整任务可使用 `EvaluateDomainScalingIntegral`；非零指数权重破坏共同 boost 齐次性，真实贡献不因此置零。`BuildLightConeScalarKernel` 保留原域和处方；`ReduceNullEikonalLoop` 对明确的单虚 loop/null-transfer 子积分使用 Euler–Schwinger 定理；`EvaluateSingleCutLaplaceIntegral` 在有限 regulator 下完成带正指数权重的单 cut Fourier/Laplace 积分。`ReduceTwoCutUnitEndpointLaplaceIntegral` 对当前受限的两个 massless cuts/unit-transverse-endpoint family 同样在一般 regulator 下完成全部积分：可分离端点部分给出两个一体精确矩的乘积，相关部分在两体角积分后给出普通 `HypergeometricPFQ` 与标准 Kampé de Fériet 双超几何函数。整个路径不取 regulator 极限或 Laurent 展开。

当前指数正则化 EEC 在 `b_perp^2>0`、leading power、一个无质量 reference quark flavor 的声明范围内，零/一/二圈当前 source 集合已经闭合到一般 regulator 下的完整 `BareMatrixElementIR`：纯虚 scaleless 项按纯 DR 亚纯恒等式为零；一实发射、实-虚和当前双实 family 的积分全部完成；Gamma、普通超几何和 Kampé de Fériet 中的维数/快度 regulator 依赖及亚纯 poles 原样保留。可执行入口仍是 `Examples/EEC/BackToBackSoftCalculation.wl` 中的 `EECBackToBackSoftCalculation`。调用者只提供 `QGRAFBackend` 和 `SquaredDistance`；Bare 路径不依赖 HypExp 或 dimensional-expansion convention，也不做 regulator limit、Laurent expansion、counterterm 或 renormalization。

当前 reference 模型只有一个无质量 quark flavor（`T_F=1/2`），不冒充任意 `n_f` 的运行时求和。旧单侧解析处方下的无尺度零不是当前指数正则化 EEC 的答案。新增路径不表示一般多圈积分完备，也不完成有限支撑 OPMC 的 RV/RR；OPMC 受共享语义变化影响的 source/Wick/adjoint 与低阶精确点规范参考检查已经 fresh 执行，完整积分和请求级物理闭合仍按 PLAN 推进。光锥基的正归一化来自输入；null-Euler 方法显式变换到标准化坐标并检查逆变换，不拒绝其他合法归一化。单项解析结果通过 `AnalyticEvaluationSources` 恢复源任务；完整 bare matrix element 通过 `BareMatrixElementSources` 恢复原 source 顺序。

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
| [AGENT.md](AGENT.md) | 项目原则、执行边界、资源与数据生命周期。 |
| [ARCHITECTURE.md](ARCHITECTURE.md) | 当前代码结构、接口、数据契约、算法能力与验证边界。 |
| [PLAN.md](PLAN.md) | 只记录当前仍未完成的实现、物理验收和资源工作。 |

文档只描述当前源码和仍有效的下一步；版本历史由 Git 承载。
