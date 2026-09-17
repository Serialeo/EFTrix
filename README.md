# EFTrix

**EFT Matrix Element Calculation · 开发版本 0.2.0**

EFTrix 是用 Wolfram Language 实现的 EFT 矩阵元计算框架。当前交付一个有明确范围的 SCET-II 模型，以及从物理声明、图生成、cut、裸积分、相空间表示到受限解析约化/积分的计算链。面向其他 EFT 和更一般高圈问题是框架设计方向，不表示已实现任意模型、任意运动学或任意高圈最终物理量的一键求值。

## 当前开发基线

EFTrix 节点上的 **`/workspace/EFTrix` 是当前唯一权威源码 checkout**。开发、Git 提交、Linux/Wolfram 验证都从这里进行；其他节点只消费已提交的当前源码用于交互或测试，不拥有另一套源码定义。

当前仓库只保存当前源码、Example 和项目文档：

```text
/workspace/EFTrix/
├── Examples/
│   └── OPMC/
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

纯相空间任务可以在各自准入条件成立时依次进入正光锥参数化、Fourier/Bessel、径向求值、scalar-support、endpoint distribution 和 scalar analytic integration。流水线首次失败即停止，并保留原始原因与最后合法 IR；不按图号或过程名自动换路线。

## 当前能做到哪里

当前生产链可以解析请求、编译模型与源、通过 QGRAF 生成图、构造物理 cut、路由动量、编译测量、等式运动学约束与显式 phase-space support，并逐个 realization 组装 `BareIntegrandIR`。`CutStatePhaseSpaceSupport` 将选定 cut 粒子的 light-cone 投影按 `"Sum"` 或 `"Each"` 聚合后施加显式上界，并物化成 `IRTheta`；它只改变积分域，不选择或修改 rapidity regulator。随后可按唯一活跃的模型处方物化 rapidity 因子，生成 `OnShellPhaseSpaceIR`，并在算法适用时构造 overlap/zero-bin 项及 inclusion-exclusion 系数。

对 full-virtual 任务，当前可以在明确条件下把一个或多个 full-dimensional virtual loops 的 `IntegralTaskIR` 精确投影成一个或多个 IBP subfamilies；当前已接入 FORM、Blade、Kira 与 NeatIBP→Kira 等受限后端接口。IBP family、后端 reduction、master identity、normalization 和解析 master 求值是不同阶段，任一阶段成功都不自动表示原物理贡献已经积分完成。

对当前支持的 real-emission 路径，已实现正光锥紧致化、单 transverse vector 的 Fourier/Bessel 角积分、`t=r^2` 径向有理/Hankel 求值、单 scalar support 标准化、双端点 ordered distribution，以及受限 scalar analytic moments 与积分后 regulator Laurent 展开。每个入口都有独立的数学准入与重建 validator；不满足条件时返回未完成/失败，而不是切换到案例答案。

当前 OPMC 的 `PhaseSpaceSupport` 默认声明为所有 Soft cut 粒子的总 `n·p` 满足 `Σ_s n·p_s<Q`；一圈为 `0<k_s^+<Q`。这一有限域在 zero-bin 中继承，不能被 homogeneous expansion 消掉。当前工作树已补齐同域 realization 的积分前精确聚合、带减除符号时的坐标身份保持、仿射 soft 坐标作用、显式 Fourier 对偶缩放和有限 Bessel 端点处理。一圈 current-collinear、bounded explicit-soft 与带符号 zero-bin 已从当前请求重新构建并完成解析积分；在同一 Becher–Bell 处方下，非零 soft 与非零 zero-bin 的完整和精确相消，region-subtracted 一圈解析式通过独立核对，并经公开入口完成 `Analytic → Dimensional` 的声明阶数展开，`RemainingLimits` 为空。这不是对各项作 scaleless-zero 判定，也不是重整化或所有 pole 相消的声明。纯 `Bare` contribution 集合与含 zero-bin 的 region-subtracted 集合仍由显式接口区分，不自动混用。full-virtual 一圈仍有各自受限的 Euler、null-scale 与 IBP 路径。二圈 RV/RR 的 source coverage、耦合积分与减除仍须按当前有限支撑重新验收；纯 virtual VV 的 IBP 数学不由 real-cut support 直接改变。

**完整二圈积分结果尚未完成。** 当前主线是剩余 RV／RR 的合法数学表示、第三方后端求值、源域/分布条件、ordered regulator limits、逐源终端结果对应，以及随后请求阶段实际要求的 integrated overlap、反项与重整化。详细未完成项只在 [PLAN.md](PLAN.md) 维护。

## 请求与模型范围

当前 SCET-II 模型覆盖 massless soft/n-collinear/nbar-collinear modes、projected collinear quarks、显式 physical-polarization gluon cuts、三个 sector 的 ghost/antighost 以及单 active reference flavor。模型不包含 Glauber，不提供任意 `n_f` 的运行时求和，也不宣称覆盖所有 SCET-II 过程。

`CalculationRequest` 明确携带 `LoopOrder`、`TargetStage`、`Parameters`、有序 `RegulatorLimits`、`Renormalization` 与 `AnalyticTarget`。`LoopOrder`、EFT power counting 与模型派生的 perturbative coupling order 是不同概念；当前 EFT 内容限定为模型声明的 Leading Power。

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
