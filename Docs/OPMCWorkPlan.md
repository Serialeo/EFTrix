# OPMC 工作计划：切割相空间 → 反幺正性 → IBP → 主积分 → DE

更新于 2026-10-08。本文件记录已确认的路线、各里程碑的状态和下一步工作。项目原则见 `AGENTS.md`。

## 1. 路线与决定

路线：切割相空间 → 反幺正性 → IBP（Kira）→ 主积分 → 微分方程（DE），最后做外层积分和请求声明的有序展开。思路参考 arXiv:1908.03831（不必全部照搬）：让 DE 承担主要的积分工作，最后只剩极少、可机械完成的外层积分。

已确认的决定：

- IBP 用 Kira。FIRE 5.9.1 与 LiteRed 1.84 已装入工具链，供需要时使用。
- 测量按文章的方式进入积分族：
  - b 的横向平面波换成转动平均 ₀F₁，b 不进入积分族；
  - 被测部分子的 ξ 和平面波宗量经反幺正性成为投影的切割参数，同时是族不变量和外层变量。
- 主积分由 DE 求解：
  - 奇点处的局部指数对 ε、η 精确，只展开正则部分；
  - 边界取奇点处的区域渐近展开（光锥分量区域）；
  - DE 确实处理不了时才回退到 Mellin–Barnes。
- 不直接用闭式积分求主积分（Euler、₂F₁、AppellF₁、整条切割积分等）。这类做法曾经出现过，已撤回。
- 逐粒子的解析正规化 (ν/n·k)^η 保持不变。RR 中线性相关的 η 因子对用"端点区域"方案处理（见 3.1），不把 z 留作外层变量。
- 交付边界（`AGENTS.md` §四）：
  - Goal 为 `OuterIntegrals` 时，止于 05；
  - Goal 为 `OrderedExpansion` 时，止于 06：外层积分精确完成，再按 `OrderedLimits` 做有序展开。

OPMC 的有序极限（`Examples/OPMC/QuarkDGLAP.wl`）：

1. 固定 ε 和一般 J_L，η → 0，做 Laurent 展开到 η⁰；
2. 固定 ε，取汇聚到 J_L = 2 − D 的 J_L 极点主部；
3. 令 D = 4 − 2ε，对 ε 做 Laurent 展开到 ε⁰；
4. 在主部之外的剩余部分里取 J_L → 2 − D。

## 2. Order0 / Order1：已完成（M1–M4）

| 里程碑 | 内容 | 主要文件 |
|---|---|---|
| M1 | 平面波转动平均；非整数权重投影成切割参数 | `Kernel/Mathematics/Integrals/TransversePlaneWave.wl`、`Kernel/Mathematics/IBP/NativeProjection.wl` |
| M2 | Kira 导数约化得到 dM/ds = A_s M，主积分基对求导闭合 | `Kernel/Mathematics/IBP/DifferentialSystems.wl` |
| M3 | 对角（阿贝尔）系统解为字母幂次之积；边界取光锥区域展开（单圈） | `Kernel/Mathematics/IBP/DifferentialBoundaries.wl` |
| M4 | 06：每个外层积分组为一项；生成积分和腔室 Mellin 积分；有序展开 | `Kernel/Mathematics/OuterIntegrals/`、`Kernel/Mathematics/Expansions/OrderedLimits.wl`、`Kernel/Integration/Reductions/OuterIntegration.wl` |

验证：

- Order0、Order1 用生产入口跑到 `06-outer.wxf`，没有失败项。
- Order1 的 06 精确值与手算形式相比，在两个参数点上相对误差约 1e-30。
- 有序展开给出 η⁻¹ε⁻¹ 系数 C_F g₀²/(4π²)，即 4a_sC_F/(ηε)。
- 不加载 EFTrix 的普通内核可以读取 06 的 WXF。
- 从 05 加已落盘的 06 项续跑，直接沿用已落盘的结果。

Order1 是退化情形：只有一个主积分，DE 是 1×1 的。

## 3. Order2 计划

外层变量的目标：RR 为 P²、ξ、κ；RV 为 ξ、κ。

### 3.1 O2-M1　03 积分族构造：已完成

- **切割支撑符号规则**：边界值幂的底如果在切割支撑上符号确定，就不再提升为外层变量。这类底是未来类光切割动量的非负组合的平方，或它与声明的未来方向的点积。整数幂、或底为正时，i0 不影响结果。
- **η 端点方案**：只有指数在第一步声明的 Laurent 点处为零的非整数幂，才是受正规化的幂。判据完全来自请求的 `OrderedLimits`，不针对物理过程。
  - 能由已投影参数表达的，直接表达。
  - 在极点线上的（整数活跃、未切割、带自身正规化幂的线）：成为 Kira `symbolic_ibp` 指数，精确。
  - 在支撑上为常数，或正比于某条线：精确处理。
  - 有伙伴的（d + d′ = c₀ 在支撑上为常数，自身不在极点线上）：取 c₀^s。(d/c₀)^s 与 1 只差 O(η)，且对所有外层变量一致成立。
  - 独立且无伙伴的：作为新的符号指数线。
  - 其余情况不属于此形式，该积分整体回退为全部投影。
- 取了 c₀^s 近似的源积分，会在解析上下文的 `BranchConventions` 里记一条 `RegulatedPowersAtTheirFirstOrderedLimit`。
- **核宗量整体投影**：₀F₁/Abs 的宗量只投影到其分子成为仿射所需的标量积（按非线性单项式中出现次数选择），然后把分子整体作为一个外层变量，与圈动量无关的公共因子留在外面。
- **DE 主积分基闭合**：导数约化引入新的主积分时，把它并入基并重新约化。
- 结果：

  | 类别 | 任务数 | 外层变量 |
  |---|---|---|
  | RR | 41 | 3 个：P²、ξ、κ |
  | RV | 14 | 2 个：ξ、κ |
  | 软夸克对 | 2 | 4 个：P²、ξ、n·K、平面波宗量 w |

  04 中 57 个源积分全部由 Kira 约化，共 102 个积分族（35 个带 η 符号指数）、205 个主积分（每族 1–3 个）。

### 3.2 O2-M2　04 的 DE：下一步

- 对 102 个积分族用 Kira 导数约化推导 DE，含基闭合和符号指数。
- 不变量换成无量纲变量（ξ、y ↔ P²、κ 等）。

### 3.3 O2-M3　05 主积分由 DE 求解

- η 先：主积分按 η 做 Laurent 展开，得到 (M₋₁, M₀) 的分块 DE。
- 用 Libra（支持多变量）化成 ε 形式，从边界点出发按 ε 逐阶解成 GPL。
- ξ = 0 处的局部指数用 Frobenius 分解，保持对 ε 精确。
- 边界取奇点处的光锥区域展开：区域枚举推广到两圈，并做剪枝；领头区域积分用现有单尺度模块。
- 先拿一个 RR 族跑通，并在一个 RR 族上数值核对 η 端点方案，再推广到全部积分族。

### 3.4 O2-M4　06 外层积分

- y（P²）：对 GPL 用 PolyLogTools 的 `GIntegrate` 积分，端点指数精确。
- κ：生成积分（已有）。
- ξ → 0：用区域展开得到 G(ξ) 的精确局部指数和系数，在固定 ε 下取 J_L 主部。余项在 J_L → 2 − D 处计算，这时测量权重 ξ^(2−J_L−D) = 1。
- ξ → 1：做软区域减除，软区域积分对 η 精确。它补上 3.1 中 c₀^s 近似在外层 1/η 极点处的 η⁰ 贡献，凡是带 `RegulatedPowersAtTheirFirstOrderedLimit` 的源积分都必须做。
- 有序展开改为作用在"精确端点部分 + 展开余项"这种表示上。

### 3.5 风险

- 字母（例如多线性多项式）是否线性可约，决定 GPL 和 `GIntegrate` 能否逐维完成。不满足时需要有理化；仍做不了的部分作为剩余如实报告。
- 两圈区域枚举有 5⁶ 种标度组合，需要剪枝。
- Libra 处理多变量系统的耗时。

## 4. 运行与检查

- 运行（bash，见工具链 `env.sh`）：

  ```
  source /path/to/EFTrix-toolchain/env.sh
  EFTRIX_WOLFRAM_KERNEL=/Applications/Wolfram.app/Contents/MacOS/WolframKernel Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl <order> <workers>
  ```

  `--resume <stageDirectory>` 从最新阶段与未完成轮次的已落盘项继续。阶段产物写在 `Examples/OPMC/Stages/Order<阶>/`，不纳入 Git。
- 每个任务树设内存上限（8 GB）并配看门狗，同一时间只开一个重内核。停止运行时要结束整棵进程树。
- 程序检查在内存或一次性命令中完成，不建永久测试（`AGENTS.md` §四）。
