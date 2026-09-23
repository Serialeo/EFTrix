# EFTrix — 当前未完成工作计划

## 0. 当前实施起点

开发基线是本地仓库的 `main`，全部计算在本地运行；已提交恢复入口为 Git `HEAD`，提交身份不代表物理验收。下述候选随源码提交，仍须按各自范围验收。新会话先检查 HEAD、未提交修改和 AGENTS/ARCHITECTURE，不从保存输出、其他 checkout 或旧运行恢复科研状态。

**已提交 `aaa7836`（已实施，仅做了加载检查）：** 删除逐源 cut 相空间积分链。删除的有：正光锥 chart、单横向 Fourier／Bessel、`t=r^2` 径向 Hankel、单标量 endpoint 标准化、端点收敛分析与证书、scalar moments 与公共 chart、单实／双实 Laplace、两体角积分、unit-endpoint 分解、`IRKampeDeFeriet`、null-eikonal 虚圈 Euler、coupled-transverse 表示，以及它们的 IR、公开入口、报告格式、FeynCalc 桥接项、变换资格类别和框架内部 `Endpoint` 上下文符号。请求级 `LightConeFrame`／`SquaredDistance` 构造器保留，移入 `Integration/Representations/RequestGeometry.wl`。fresh kernel 加载主包、SCET-II 模型和 EEC 问题声明，没有消息，源码身份校验通过；当前只剩 `DomainScaling` 与 `ZeroVariable` 两个约化模块。

**当前能力状态（已实施，未提交，未经完整物理验收）：** 约化框架为纯数学结构路由（模块返回准备量、`None` 或 `Failure`，无原因对象）。`CalculateBareMatrixElement` 对 OPMC 一圈（问题声明极化参考矢量 `n`）与 EEC 一圈（有限 `tau`，`SquaredDistance` 声明 `b_T^2`）均生成完整 `BareMatrixElementIR`：虚圈由 Kira 约化为零，零被积式为零，soft／外层无尺度项为零，实发射由 `LightConePhaseSpace` 合并各 cut 源后解析积分（OPMC 为 Fourier＋Beta，EEC 为协变在壳 Fourier＋Schwinger 参数）。已执行的物理检验：OPMC 取 `n` 与 `n̄` 的两个 Bare 精确相等。待做：二圈 RR／RV 的内层族、Kira 导出 DE、Libra 求解与外层积分（1.5／1.6）；一圈结果的极点结构与已知结果的独立物理检验（第 4 节）。

**当前待验收候选：** 从降维前的 `CutPhaseSpaceIntegrandIR` 可建立带独立 `CutIntegration` 角色的全维任务；IBP 投影从实际无质量 cut delta／正能量对构造 cut 分母，cut 位随分母记录进入 family，不再固定为零。每条 cut 线的正能量方向保存在 `CutEnergyMomenta`，Kira 的 `cut_propagators` 处理反幺正的形式幂次规则；不以自造的边界状态阻止 Kira。Kira 3.1 adapter 已能渲染 cut／线性分母并读取当前 `masters` 文件；独立双 cut 合成投影、master-only 协议及非平凡 cut 指数的原生约化已做一次性检查，工作区已清理。这只检查局部程序链，真实 OPMC RR 的测量分离、区域约束、符号快度幂、实际 cut family 和全部来源接续尚未实施／验收。不要将该候选当作稳定能力或物理结果。


**当前接口整改的待验收范围：** 后端编译直接消费问题与操作参数；IBP Compile 入口为三参数，QGRAF Run 在独占子目录中执行、解析、清理并返回 records；Born 分类接收两份 GraphGenerationResult，ledger 读取图阶段已有分类。解析结果使用表达式结构检查，不靠证书或后端成功文案判断数学完成。仍需真实工具输入的 FORM／Blade／NeatIBP 执行、QGRAF 并发及中止清理、跨 RequestID 的真实 Born／高阶通道，以及扩展解析表示的来源参数和类型覆盖验收；这些均不构成完整 Bare 或物理检验通过。其余既有候选保持各自下述验收边界。

**用户决定（2026-09-22）：** 端点发散不再做专门路由，也不打补丁，统一用下面第 1 节的 reverse unitarity＋IBP 方案。master 的微分方程由 Kira 导出，交 Libra 求解。

完整 integrated Bare 的数据边界仍是 `BareMatrixElementIR`：全部 supplied sources 一一覆盖，所有积分完成，regulator 依赖原样保留，不做 regulator limit、渐近或 Laurent 展开。

## 1. 主线：cut 贡献的 reverse unitarity＋IBP

### 1.0 数学思路

逐源积分时，单个源在积分端点的发散（包括只在求和后才抵消的伪端点发散）必须逐项分析，无法一般化。改为：先把全部源映射到公共积分族并精确合并同类项，再做 IBP，得到 master 积分及其系数。

- 逐源的端点奇异性表现为合并后系数中的有理极点（维数或运动学变量的有理函数），在代数上抵消；
- master 本身是 regulator 下定义良好的亚纯函数；
- master 求出后带回，按 master 再合并同类项，得到 Bare。

整条链不设置按端点、测量名称或图号分支的路由。

### 1.1 R1 测量分离与准入（逐源，精确表示变换）

- 从当前任务的**实际测量／regulator 表达式**确定它依赖的 cut 动量线性组合 `q_j`，不读测量名称。EEC 的源复位移 `exp[i K.y]`（`y=b_perp+i tau(n+nbar)`）只依赖总 cut 动量 `K=sum k_i`。
- 插入 `1 = Integral d^D K delta^D(K - sum k_i)`，把 `K` 变为外动量；测量因子只留在外层 `K` 积分中。
- **准入条件：** 所有非整数幂、指数、theta 及其他非有理因子只依赖 `q_j`；内层核是 cut 动量与 loop 动量的标量积多项式分母之积（整数幂）。不满足时逐条给出 `NotApplicable` 原因，不猜测、不置零。已知不满足的输入：未观测 cut 粒子上的逐粒子非整数幂，例如 OPMC 未观测 gluon 的 Becher–Bell 因子（见 1.7）。依赖单个被测粒子动量的测量按 1.7 的一粒子单举形式处理。
- 当前待验收候选选择在 `CutPhaseSpaceIntegrandIR` 降维之前建立协变任务，保留原 `d^D k delta^+(k^2)` 数据，不反演已消去的坐标。下一步须把本次 materialized 对象接入 Bare 源的 RR 聚合与区域展开，证明逐源身份和约束没有丢失；当前 `BuildIntegralTaskIR[materialized,problem]` 只是显式入口，尚未被请求级编排调用。

### 1.2 R2 reverse unitarity 族构造

- `delta^+(k_i^2)=theta(k_i^0) delta(k_i^2)` 映射为有 cut 标记的形式 propagator；`CutEnergyMomenta` 逐线保存 theta 的能量参数。Kira 处理 cut 幂次与非正幂为零的反幺正代数，后续 master 的边界值仍必须按记录的正能量支撑和原测度约定求取；当前不宣称任意 regulator 下的零动量边界项自动为零。
- `delta^D(K-sum k)` 消去一个 cut 动量，或改写为 cut 线性传播子，两者择一并记录。
- eikonal 分母 `1/(n.k +- i0)` 成为线性传播子，处方逐条保留；虚 loop 传播子原样进入族。
- 外动量 `K,n,nbar`，标量积 `n^2=nbar^2=0`、`n.nbar` 由 light-cone frame 给出；不变量 `K^2, n.K, nbar.K`。数值不设为 1，尺度保持符号。
- 当前待验收候选已使 `LoopScalarization`／`FamilyCoordinates` 从实际 cut 分母传递 cut 位，阻止 cut 分母的普通代数消去与未经证明的相关分母部分分式。仍需用真实 RR 输入验证完整重构、共同外动量插入、处方与 cut 边界条件；符号非整数分母幂尚无表示。
- `IBPReductionProblemIR` 已有 `Cut` 字段。后续直接在实际 cut 族构造与 Kira 输入处检查数学条件，并以真实 RR 输入核对接续；不为 reverse unitarity 另设资格状态。

### 1.3 R3 跨源合并同类项

- 先用 `FamilyEquivalence`（loop／外动量置换、传播子重排）把全部源的族映射到代表族，再把系数按相同族积分 `IBPIntegralIR` 精确求和。合并后的目标集合与线性组合是交给 Kira 的唯一输入。
- 映射必须保持 cut 标记、处方和 `K` 的身份。没有当前算法支持的映射时，各族分别保留，不强行合并。
- 请求级集合在全部源准入后才封闭（沿用现有共同求和协议），不把成员前缀当成完整组。

### 1.4 R4 Kira reduction（cut＋线性传播子）

当前待验收 adapter 候选已能渲染受检的 cut 二次壳和线性一般传播子，并完成双 cut 合成族的一次非平凡目标约化。继续完成：

- 在真实 OPMC RR 线性分母和 cut 族上核对 Kira 约化、归一化及 master closure；
- 外动量 `K,n,nbar` 的 kinematics、`n.nbar` 与不变量的量纲；
- 扩展正规化还原：线性传播子的整体因子与处方，以及 cut 传播子的归一化约定；
- 结果解析与现有 `ReductionResults` 的 target/master closure 检查。

接受结果只依据真实退出状态、结构化输出和精确系数。本地 toolchain 已安装 Kira 3.1 与 Fermat 7.9b。双 cut 合成族已完成 master-only 协议和一个非平凡指数的原生约化检查；这不检验 OPMC 物理量。Kira 3 的 `symbolic_ibp` 可为符号传播子指数提供候选表示，但当前 IR、job renderer、系数解析与求值契约都没有实现，须在真实符号快度幂进入 RR 族前统一设计。

### 1.5 R5 master 求值：Kira 导出微分方程，Libra 求解

- 利用量纲与 `n`、`nbar` 各自的重标度（eikonal 族的齐次性），把每个 master 写成 `prefactor(K^2,n.K,nbar.K) F_i(x)`，其中 `x = K^2 n.nbar/(2 n.K nbar.K)`，时类 `K` 上 `0<=x<=1`。
- 对 `x` 求导（以外动量导数算子表示），结果再用 Kira 约化到同一 master 基，得到 `dF/dx = A(x,D) F`。
- 用 Libra 做 epsilon-form 化与求解。边界条件在 `x->0` 或 `x->1` 取，由直接积分或区域展开的解析结果给出；其域、分支与延拓条件显式记录。
- master 结果是 `FamilyIntegralEvaluationIR`，归一化约定写入对象，由现有 `AssembleIBPSourceEvaluation` 的 master identity／归一化检查接续。
- Libra 是新的外部后端，接入前按 1.8 的五项定义其契约；它只负责 DE 的数学任务，不决定路由。数值 DE 输运不能产生生产系数（AGENTS 原则一）。

### 1.6 R6 外层测量积分与回装

- 外层积分 `Integral d^D K theta(K^0) theta(K^2) exp[i K.y] sum_i C_i M_i` 按 master 执行，不按源执行。`C_i` 是 R3 合并后的精确系数，伪极点已在此前抵消。
- 真实的快度发散在 `x->0`，由有限 `tau` 正则化；共线／软奇异性由维数正规化。两者都保留为一般参数下的亚纯表达式，不做展开。
- 该积分的解析算法（按 `x` 的 Mellin 表示或直接对 `K^2`、`K^+`、`K^-` 积分）实施前先写出数学契约与初始收敛域；它是按 master 的通用变换，不是新的端点路由。
- 回装后按 master 再次合并同类项，进入 `BareMatrixElementIR`，来源覆盖沿用现有终端装配。

### 1.7 OPMC 的测量结构与 R1 准入

依据 OPMC 问题声明、`Physics/SCETII/Cuts.wl` 与 `Mathematics/Kinematics/CutStateConstraints.wl` 核对的当前声明：

- **cut 粒子**：n̄-collinear quark／antiquark／gluon 与 soft quark／antiquark／gluon。
- **n̄-collinear 约束**：`delta(Q - sum_{nbar-coll} n.p)` 与 `delta^{D-2}(sum_{nbar-coll} p_perp)`。它们只依赖总 collinear 动量 `P_c`，固定 `n.P_c=Q`、`P_c,perp=0`，剩下 `nbar.P_c`（等价地 `P_c^2`）自由。
- **有限能量支撑（已删除，用户决定 2026-09-22）**：原声明 `theta(Q - sum_{soft} n.k)` 来自 cut 两侧能量守恒，只在 `k^+ ~ Q`（n̄-collinear 标度）起作用，不是领头幂约束。按 method of regions，领头幂结果是 C + S − O。soft 与 zero-bin 在同一积分域上计算时，θ 只在 S 与 O 之间转移贡献：两边都带 θ 时 `S_theta - O_theta = O(lambda)`；两边都不带时，在正则化下各自是无尺度积分（对 soft 动量作 null-plane boost，只有正则化因子产生 `lambda^{-eta}`）。框架不支持这种非齐次截断：`CutStatePhaseSpaceSupport`／`PhaseSpaceSupport` 及其编译、物化和 OPMC 声明均已删除，与 EEC 及其他 SCET-II 问题的流程一致。成立条件：
  1. **zero-bin 积分域同步展开（已实施，未经真实输入验收）。** collinear 约束 `delta(Q - sum n.p)` 消去 quark plus 分量后，其正性作为残余支撑 `theta(Q - n.k_g)` 留在 collinear 源的积分域中。`RegionExpansion.wl` 现按 overlap 声明的 `SupportExpansion -> "LeadingHomogeneousTerm"` 把残余支撑换成其参数领头齐次项的 theta；可证为正的常数领头项给出 1，可证为负的明确失败。SCET-II 的两个 zero-bin 声明已加入该字段。已做的只有合成区域上的一次性检查（`theta(Q-k)->1`、`theta(k)` 保留、负领头项失败、未声明失败）。仍须在真实 OPMC 一圈与二圈 zero-bin 上验收：`Q>0` 确实进入区域假设（否则 `theta(Q)` 会以符号形式残留）、展开后约束换元成立、`DomainScaling` 能证明 soft 与 zero-bin 为零。
  2. **collinear 约束保留。** `delta(Q - sum n.p)`、`delta^{D-2}(sum p_perp)` 以及 collinear 贡献中由它们产生的 `n.k_g<Q` 在 collinear 标度下是齐次的，属于领头幂运动学。
  3. **无尺度须逐积分证明。** 每个 soft 与 zero-bin 积分为零，要由实际计算它的模块在该积分上得到：外层相空间中 `(0,Infinity)` 上的纯幂次（`LightConePhaseSpace`），内层族由 Kira 的零扇区。
  - **两种方案不是有限参数下的恒等式。** 带 θ 与不带 θ 的 Bare 在一般参数下相差 `O(lambda)` 项；不带 θ 的才是纯领头幂。soft 的 `-1/alpha` 极点移到 collinear 贡献中（Becher–Bell collinear anomaly 的分工）。
  - **待做的独立检验：** 一圈解析算两种方案，核对领头幂总和相同、快度极点抵消。这是区域展开论证的验证，尚未执行。
- **探测器**：对 fermion-number ±1 的候选粒子 `r` 求和，权重为 `(n.p_r/Q)^{2-D-J_L} exp[i Q b.p_r/(n.p_r)]`，是逐粒子的非整数幂和非线性相位。
- **源位置 Fourier 因子**：AntiT 在 `b` 处，给出只依赖总 cut 动量横向分量的相位。由于 `P_c,perp=0`，它等于 `K_s,perp`。
- **Becher–Bell 因子**：`(nu/n.k)^eta` 作用于每个 cut gluon（soft 与 n̄-collinear），quark cut 没有。

对 R1 的结论：

- **满足准入**：collinear 约束和源 Fourier 因子只依赖 `P_c`、`K_s` 两个总动量，作为外动量插入即可。有限支撑删除后，soft 与 zero-bin 在条件 1 实施后由缩放证明为零，不进入 reverse unitarity 族；主要计算量在 n̄-collinear 贡献。
- **测量需要一粒子单举形式**：探测器依赖被测粒子动量 `p_r` 本身，所以 `p_r` 也必须成为外动量。插入 `d^D p_r delta^+(p_r^2)`，被测粒子不进入族积分；族在固定 `p_r` 下对其余未观测粒子积分，外层再对 `p_r` 积分。于是族的外动量为 `P_c, K_s, p_r, n, nbar`，其中 `p_r` 属于 `P_c` 或 `K_s` 之一，由 cut 的粒子归属精确确定。R1 须把"测量依赖的线性组合"推广为"总动量与单个被测粒子动量"两类，仍从实际测量表达式判定，不读测量名称。
- **阻塞项**：未观测 cut gluon 的 Becher–Bell 因子是线性传播子 `n.k_g` 的符号非整数指数 `-eta`，不满足当前 IR 的整数指数契约。Kira 3 已提供 `symbolic_ibp`，但当前 IR、job 渲染、系数解析和 master 求值尚未接入，也未实测其与当前 cut 族的组合；下一步按实际 OPMC 因子建立符号基准指数与整数偏移的表示并做本机 Kira 检查。改变快度正则化属于物理声明变更，不能由程序自行代换。完成前 OPMC cut 贡献保持未实现。
- **纯虚贡献**不需要外动量插入，继续走现有 full-virtual 族与 IBP 路径，使用同一 Kira 后端。**RV 贡献**的虚 loop 与 cut 动量在同一族中约化，不先对虚圈单独积分。

### 1.8 实施顺序与验收

1. R1＋R2：先在 EEC 一圈（单 cut）上构造族，核对协变恢复与族的精确重构（族积分线性组合 × 外层因子精确还原原任务）。
2. R3：EEC 二圈全部 cut 源的合并，核对合并前后精确一致、来源覆盖完整。
3. R4：Kira cut／线性传播子 adapter，在本地做原生 reduction，并做 target/master closure 检查。
4. R5：Libra 接入与 master 求解；边界条件单独证明。
5. R6：外层积分、回装与 Bare 装配；在 fresh 计算中执行第 4 节的物理检验。

每步只在真实代码变更并实际检查后记为已实施。程序检查用内存或一次性命令，做完删除，不建回归套件。

## 2. 执行、数据流与后端的剩余验收（沿用）

- 统一请求调度：collection／ledger 与 `CalculateBareMatrixElement` 在真实 source 请求上的准入与准备交错、后到同组成员、集合关闭早于或晚于准备完成、串并行解析一致性、高负载工作集，以及 worker 丢失和不可响应原生调用的诊断。不设内存门槛。
- 方法索引与模块作者接口：新增真实数学模块时，在不改中央加载、索引和调度的条件下完成准入、准备和求值；R1–R6 的新模块是首个真实扩展验收对象。
- 外部进程所有权：脱离进程组（`setsid`）的后代在超时和 consumer 失败后存活，须建立本任务的后代所有权与正常／失败／中止清理，不能终止其他任务进程。
- FORM／TFORM 更广外层并发与线程组合；Blade、Kira、NeatIBP 的真实 reduction 接续与创建、执行、失败、中止、清理路径；各后端原生依赖加载。

- Bare `AnalyticContext` 在零积分、缩放与新 IBP 路径上的交接、冲突参数处理与条件合并。
- 独立费曼图绘制环节尚未实现：选用现成工具，消费生图与 cut 产物及模型展示声明；报告不自行布局。
- 约化阶段报告须为新的中间表示（族、master、DE）提供只读结构契约与完整数学记号后才能展示；删除的表示已无报告格式。

## 3. OPMC 与请求级闭合

- OPMC 的完整二圈符号收缩、积分与 region-subtracted 终端闭合未完成，依赖 1.7 中 zero-bin 积分域展开和 Becher–Bell 阻塞项的决定。
- 物理目标保留：剩余 RV／RR 的合法表示与解析求值；后端 adapter、资格证明和结果回装；domain、prescription 与解析延拓的闭合；终端结果与完整 source 集合一一对应。其他请求阶段要求时再处理 integrated overlap/zero-bin、反项、归一化与重整化。
- 终端装配统一使用 `AssembleBareMatrixElement` 的逐一覆盖与 source-content matching。Bare 完成条件是当前完整 source 集合每一项都有无残留积分的 regulator-dependent 解析结果，不是"表达式看起来为零"或"后端无 master"。
- ledger 更广输入的验收：Born 多粒子通道、ZeroBin/Overlap 的 region 分离、任务到积分组的多对多关联。只得到组结果时不宣称单图值。

## 4. 独立物理验收

程序 validator、IBP reduction 和解析公式都不能替代物理验收。第 1 节闭合后，在 fresh 计算中分别执行：

- EEC 指数正则化 Bare 的 Abelian 指数化：同次零、一、二圈对象上核对 `Coefficient[S2,SCETIICF,2] == Coefficient[S1,SCETIICF,1]^2/2`，一般维数、有限正 `tau`、非零 `b` 保持不展开；
- gauge／Ward 恒等式、参考矢量独立性（一般运动学）；
- RG／极点结构一致性，real/virtual 组合后的 regulator cancellation；
- normalization 与已知低阶／极限行为；OPMC 定义对应的独立物理关系。

## 5. 按需扩展

只有真实请求需要时才实施：subleading-power EFT；其他 EFT 模型、Glauber、一般 `n_f`；更一般 multiplicity／运动学；当前算法范围外的 integral equivalence 或 momentum rerouting；支持符号指数的 IBP 后端；其他外部解析后端。接入新后端先定义：IR 到目标表示的精确变换及所需 domain／branch／prescription／boundary／normalization 条件；输入准入；精确结果解析与来源回装；失败与临时通信清理。

## 6. 完成标准

- 删除项：错误实现及其专属依赖离开代码面，公开入口、默认加载和 Example 不再引用，不要求恢复旧端到端能力。
- 新增项：目标代码真实变更，相应当前输入的数学／程序检查实际执行，所需物理验收在明确适用范围内完成。
- 仅实现未验收的条目保留剩余条件；完成且验收的条目直接删除，不另存档案。
- 交付时分别说明：实际改动；程序检查及清理；物理检验范围；仍未完成的计算。
