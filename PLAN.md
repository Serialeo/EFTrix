# EFTrix — 当前未完成工作计划

## 0. 当前实施起点

开发基线只有 `/workspace/EFTrix` 当前 `main` 工作树。新会话先检查该仓库的 `HEAD`、未提交修改和当前 [AGENT.md](AGENT.md)／[ARCHITECTURE.md](ARCHITECTURE.md)，然后从当前物理声明 fresh 重建需要的数学对象。不得从其他 checkout、保存输出或缓存恢复科学状态。 当前相空间支撑、区域作用和解析求和改动位于未提交工作树；不能把已提交基线与当前实现状态混为一谈。

当前待完成的是有限支撑声明下的二圈 RV/RR request-level source coverage、积分与 region-subtracted 终端闭合。现有 full-virtual IBP／NeatIBP→Kira 算法继续作为实现起点，但不能用纯 virtual 的数学结论代替 mixed／real 输入的当前验收。**完整二圈积分结果仍未完成。**

当前最高优先级是：

1. 剩余 RV／RR 的合法数学表示与真实解析求值；
2. 所选第三方后端需要的保真 adapter、资格证明和结果回装；
3. source domain、prescription、distribution 与 ordered regulator limits 的闭合；
4. 终端结果对当前完整 source 集合逐一对应；
5. 请求阶段要求时再完成 integrated overlap/zero-bin、反项、归一化与重整化；
6. 独立物理检验与资源/故障验收。

现有一圈解析算法、full-virtual IBP family 构造和 endpoint order-0 链不重复建设。后续必须使用当前 `PhaseSpaceSupport`、完整 source 集合和显式 region-subtraction 语义推进二圈；不能恢复其他 checkout、保存答案或先前积分域来替代 fresh 数学构造。

## 1. RV／RR 表示与后端交接

### 1.1 真实输入暴露的表示缺口

当前剩余 RV／RR 中仍有以下结构需要按真实输入逐项证明和处理：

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

## 2. 解析积分与 regulator 闭合

### 2.0 多圈有限支撑与区域坐标

在现有一圈解析链上推进二圈 RV/RR 的总 soft-plus 支撑、overlap intersections 与完整 contribution coverage。耦合仿射坐标、非连通或多变量 support、多个同时缩放的 recoil／Fourier 坐标必须先建立有证明的坐标作用和域变换，不能按单坐标公式静默外推。未消去的有限区间 Bessel 核需要独立的解析积分范围及有序极限证明；不得为凑齐终态丢弃它们。OPMC 不增加其他 rapidity prescription 或选项，始终使用既有 Becher–Bell 实现。

### 2.1 scalar special functions 的 Laurent 展开

`ScalarMoments.wl` 在现有合法范围可以产生 regulator-dependent `MeijerG` 与 hypergeometric 表示。当前积分后 Laurent 转换仍不能一般处理这些依赖 regulator 的特殊函数。后续必须为实际出现的参数族提供有明确 branch/domain 的解析展开或等价变换；不得把仍依赖 regulator 的特殊函数冻结成常数系数。

### 2.2 endpoint 与多变量奇点

现有 §6.17 双端点 order-0 distribution 链保持当前能力。新的待办只由真实任务暴露：更高 regulator expansion、同项多个 Bessel、更强 Taylor subtraction、多变量 corner/overlap singularities 或当前 branch 证明之外的结构。每次扩展必须保留 local source reconstruction 和 remainder integrability 证明。

### 2.3 mixed virtual／phase-space

现有 null-plane scaling 的 spectator 扩展只适用于精确分离的 virtual kernel。仍需核验：

- phase-space spectator domain 与 distribution 操作是否和缩放证明相容；
- 纯 dilation 情形是否需要公共 evaluator；
- 依赖 phase-space coordinates 的 virtual kernel 应采用何种合法后端表示；
- 是否确有需要引入 declared-subintegral spectator 或 reverse unitarity；若需要，必须先建立精确数学契约。

## 3. 请求级终端闭合

需要一个可重建的终端接续，使每个 source contribution 的最终解析对象、RemainingLimits、剩余 masters、未解决条件和 contribution identity 都能与原 `CalculationRequest` 一一对应。完成条件不是“表达式看起来为零”或“后端无 master”，而是当前 source 集合全部进入合法终态或明确 Failure/未完成状态。

对 `Bare` 请求，不擅自增加反项或重整化。对 `Subtracted`／`Renormalized` 请求，后续必须在积分结果上完成请求实际要求的 overlap/zero-bin、regulator cancellation、counterterms、normalization 与 scheme/scale 处理，并保留各步数学依据。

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
