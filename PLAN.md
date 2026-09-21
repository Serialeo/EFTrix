# EFTrix — 当前未完成工作计划

## 0. 当前实施起点

开发基线只有 `/workspace/EFTrix` 当前 `main` 工作树。新会话先检查 HEAD、未提交修改和 AGENTS/ARCHITECTURE，不从保存输出、其他 checkout 或旧运行恢复科研状态。

当前未提交工作树使用 `BuildBareIntegralTasks` 构造未积分源，`EvaluateLaplaceIntegralCollection` 在 Reduction 中消费明确的任务集合；Calculation 不依赖积分方法或 HypExp。完整 integrated Bare 的数据边界是 `BareMatrixElementIR`：只有全部 supplied sources 一一覆盖、所有积分完成且 regulator 依赖原样保留时，`AssembleBareMatrixElement` 才能构造该对象。`CalculationRequest` 现在只以 `Regulators` 声明 bare regulator 参数；`IntegralTaskIR` 和各 bare transform 不再携带 `RegulatorLimits`、`RequestedLimits`、`ExpansionTargets` 或 `ExpansionOrder`。零变量、纯虚无尺度、一实发射、受支持的一实发射伴随虚圈，以及当前 two-massless-cut/unit-transverse-endpoint 双实 family 均直接在一般 regulator 下完成，不执行 regulator limit/asymptotic/Laurent expansion。双实相关部分的最后 Euler 积分使用普通 `3F2` 和标准 Kampé de Fériet 双超几何函数作为 exact analytic result。解析证据沿唯一源链保留，通过 `AnalyticEvaluationSources` 或 `BareMatrixElementSources` 恢复源列表，不将旧输出或 hash 当作物理证明。

EEC 的物理定义位于 `Examples/EEC/BackToBackSoftProblem.wl`，使用源复位移实现的指数快度正则化且没有物理纵向截断。OPMC 仍保持有限 soft-plus 支撑和原有 Becher–Bell 处方；DIS 源的 Wilson 线须从完整入射/出射路径与伴随声明生成，不再通过独立 pole/coupling 符号和默认 generator ordering 定义多发射算符。当前 OPMC soft 组合是 `W_nbar,Future W_n,Past`，有限插入点的规范变换相消；collinear `bar[xi]` 右侧的线为 `W_n,Future^dagger`。历史手写符号结果不能成为当前基准。

有限支撑 OPMC 的完整二圈符号矩阵收缩、积分和 region-subtracted 终端闭合仍未完成。已有 source/Wick/branch-adjoint 与低阶精确点规范检查不能代替全请求符号收缩和积分验收；后续仍须按真实张量网络结构控制中间表达式增长，并完成 mixed virtual/real、有限支撑、减除和请求级物理闭合。任何达到执行预算的部分贡献或前缀结果都不能当作全覆盖。

当前最高优先级是：

1. 有限支撑 OPMC 中剩余 RV／RR 的合法数学表示与真实解析求值；
2. 所选第三方后端需要的保真 adapter、资格证明和结果回装；
3. source domain、prescription、distribution 与 exact analytic continuation 的闭合；
4. 终端结果对当前完整 source 集合逐一对应并进入 `BareMatrixElementIR`；
5. 其他请求阶段要求时再处理 integrated overlap/zero-bin、反项、归一化与重整化，以及相应独立物理检验。

现有 exact 一圈解析算法、full-virtual IBP family 构造和积分端点收敛分析不重复建设。后续必须使用当前 `PhaseSpaceSupport`、完整 source 集合和显式 region-subtraction 语义推进二圈；不能恢复其他 checkout、保存答案或先前积分域来替代 fresh 数学构造。

## 1. RV／RR 表示与后端交接

### 1.0 共享实现变化后的物理验收

- 继续完成修正 DIS 路径下 OPMC 全请求的符号收缩与积分后物理验收，特别是 mixed virtual/real、有限支撑、减除和 RG 一致性。全部规则实例的 Wick 置换与伴随往返检查不等于这些积分已完成；精确点参考矢量独立性也不等于一般运动学 Ward 恒等式。
- 将 outgoing-dipole 的 double-real 参考矢量检验扩展为完整符号 Ward 恒等式和更广运动学/多重数的验证。单个精确非共线点的规范独立性检验与 Abelian/fermion-channel 独立恒等式不能替代一般非阿贝尔证明。
- 受限齐次 evaluator 对未知的 virtual pinch、非齐次 regulator/measurement 和有限边界保持 Failure；这些情况需要合法边界分析与实际解析积分，不扩展“零”的适用范围来通过任务。

### 1.1 真实输入暴露的表示缺口

当前有限支撑 OPMC 与已声明解析范围之外的 RV／RR 中仍有以下结构需要按真实输入逐项证明和处理：

- prescribed denominators 位于 additive block 内，不能送入普通有理消去；
- 多个来源/测量 Fourier phase 可能相加或嵌套，只有在共同定义域和完整重构成立时才能合并；
- mixed virtual／phase-space 任务只有在 virtual kernel 与全部 spectator coordinates 精确分离时才能使用现有 scaling/IBP 结论；
- 多 transverse vector、耦合二次型、张量角结构或多径向变量若超出当前接口准入，需要为实际后端新增最小保真表示，不按图号增加 route；
- literal-zero 或 null-scaling 证书必须从完整 source task 重建，不能由类别标签、空 residual 或上游 status 推断。

`CoupledTransverseRepresentationIR` 只作为当前受检 scalar/quadratic 表示；除非所选后端明确需要，不继续在 EFTrix 内重建通用 Gaussian/Schwinger/Feynman-parameter 积分器。

### 1.2 第三方后端

现有 FORM、Blade、Kira 和 NeatIBP→Kira adapter 只在 [ARCHITECTURE.md](ARCHITECTURE.md) 声明的数学 scope 内使用。新的真实 family 只有在现有准入不足时才扩展 adapter。若实际积分需要 HyperFORM、Libra/PolyLogTools、MB 系列或其他解析工具，先定义：

1. 从当前 EFTrix IR 到目标数学表示的精确变换；
2. domain、branch、prescription、boundary 与 normalization 证据；
3. 目标工具的输入资格；
4. 精确结果解析和 source reconstruction；
5. 失败与临时通信清理。

后端成功只表示完成对应数学任务，不表示整个 contribution/request 完成。

## 2. Exact bare 解析积分闭合

### 2.0 多圈有限支撑与区域坐标

在现有一圈解析链上推进二圈 RV/RR 的总 soft-plus 支撑、overlap intersections 与完整 contribution coverage。耦合仿射坐标、非连通或多变量 support、多个同时缩放的 recoil／Fourier 坐标必须先建立有证明的坐标作用和域变换，不能按单坐标公式静默外推。未消去的有限区间 Bessel 核需要独立的解析积分范围、定义域和亚纯延拓证明；不得为凑齐终态丢弃它们。OPMC 不增加其他 rapidity prescription 或选项，始终使用既有 Becher–Bell 实现。

### 2.1 scalar special functions 的 exact bare 表示

`ScalarMoments.wl` 在合法范围可以产生 regulator-dependent `MeijerG`、Gamma、Beta 与 hypergeometric 表示。只要积分已经完成、定义域/branch/analytic continuation 明确且没有残留未求值积分，这些 regulator-dependent special functions 本身就是合法的 Bare 解析结果，不要求在本阶段 Laurent 展开。完整 Bare 之后的 regulator／Laurent expression expansion 由调用者自行处理，不再由 EFTrix 维护展开模块；展开意图仍不能重新写入 Bare 请求或积分对象。

### 2.2 endpoint 与多变量奇点

现有 endpoint 数学只在确实需要定义 exact regulator-dependent distribution/meromorphic continuation 时参与 Bare 积分。新的待办只由真实任务暴露：同项多个 Bessel、更强 endpoint subtraction、多变量 corner/overlap singularities 或当前 branch 证明之外的结构。不得为了得到某个 Laurent coefficient 而把 regulator expansion 反向写进 Bare 积分算法。

### 2.3 mixed virtual／phase-space

现有 null-plane scaling 的 spectator 扩展只适用于精确分离的 virtual kernel。仍需核验：

- phase-space spectator domain 与 distribution 操作是否和缩放证明相容；
- 纯 dilation 情形是否需要公共 evaluator；
- 依赖 phase-space coordinates 的 virtual kernel 应采用何种合法后端表示；
- 是否确有需要引入 declared-subintegral spectator 或 reverse unitarity；若需要，必须先建立精确数学契约。


## 3. 请求级终端闭合

后续 Bare 请求级接续统一使用 `AssembleBareMatrixElement` 的 source 内容重构与逐一覆盖语义。Bare 完成条件不是“表达式看起来为零”、不是“后端无 master”，也不是 regulator limit 已经执行；而是当前完整 source 集合的每一项都已经得到无残留积分的 exact regulator-dependent 解析结果，并能够共同构成 `BareMatrixElementIR`。有限支撑 OPMC 与新 master 家族都必须接入这一边界。

对 `Bare` 请求，不执行 regulator expansion，不擅自增加反项或重整化；一般 `D`、rapidity regulator 及其亚纯 poles 原样保留。严格 scaleless virtual integral 在纯 DR 中仍允许按其亚纯恒等式为零。`Subtracted`／`Renormalized` 等物理阶段按用户请求另行定义；完整 Bare 之后的 regulator／Laurent expression expansion 由调用者自行处理，EFTrix 不再提供自动展开模块。

## 4. 多图性能与资源

性能整改继续以控制中间表达式规模和消除重复精确工作为主，不用扩大样本、提高并发或循环 benchmark 代替算法修正。

当前仍需完成：

- 一般 contracted-index/repeated-slash、循环迹、跨块共享指标、向量和等超出已验收网络的集中数学核验；
- inventory/representation 到后续 reduction 的更紧凑证据与流式接续，只有证明可无损重建后才允许释放大型原对象；
- `RunIBPFamilyInventory` 的超时、内存耗尽、worker 丢失、外部中止与用户已有 parallel pool 隔离/回收验收；
- 当前真实二圈积分阶段的请求级工作集、峰值内存、完成/未完成单元和原生后端线程预算核验；
- 必要时再根据真实负载不均衡证据调整并行调度，不先为更多 worker 重写编排。

未经用户授权不得用持久科研缓存、checkpoint 或落盘中间对象解决内存问题。

## 5. 独立物理验收

程序 validator、exact reconstruction、IBP reduction 和解析积分公式都不能替代物理验收。随着二圈请求闭合，需要分别执行并记录适用范围内的：

- gauge/Ward 或相关规范恒等式；
- RG/极点结构一致性；
- real/virtual/overlap 组合后的 regulator cancellation；
- normalization 与已知低阶/极限行为；
- 当前 OPMC 定义对应的独立物理关系。

这些物理检验只验证其明确对象，不把局部恒等式外推成整个框架的普遍正确性。

## 6. 按需扩展范围

以下不是当前主线，只有真实请求需要时才实施：

- subleading-power EFT；
- 其他 EFT 模型、Glauber、一般 `n_f`；
- 更一般 multiplicity/kinematics；
- 一般多圈 master/boundary 求值；
- 当前 proof scope 外的 integral equivalence、momentum rerouting 或 reverse unitarity；
- 新的外部解析后端。

扩展仍遵守同一原则：模型负责物理声明，Mathematics 负责通用数学，Reduction 负责证据化转换/回装，Backends 负责协议；不得按过程名、图号或已知答案增加特判。

## 7. 完成标准

一个计划项只有在目标代码实际实现、当前输入重建通过、相应数学/程序检查真实执行、临时产物清理，并且所需物理验收按适用范围完成后才能从本文件删除。未执行的检查不能写成通过；仅有设计、文件存在或状态标签不能折算为实现进度。
