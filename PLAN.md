# EFTrix — 当前未完成工作计划

## 0. 当前实施起点

开发基线只有 `/workspace/EFTrix` 当前 `main` 工作树，当前已提交恢复入口为本分支 Git `HEAD`（用 `git log -1` 确认具体提交）；提交身份不代表完整物理验收。新会话先检查 HEAD、未提交修改和 AGENTS/ARCHITECTURE，不从保存输出、其他 checkout 或旧运行恢复科研状态。

当前待验收候选包括 Bare／Integration 接口重组、紧凑最终对象与逐图 ledger，以及第二份 review 对应的执行和数据流整改：共享 backend 生命周期与 FORM 分块解析、realization 连续消费和动态队列、并发坐标准入、紧凑 evaluation 内容关联、IBP 内部增量累积，以及恒定字段和错误接口删除。当前接口采用 EFT 模型声明、矩阵元编译和显式 IntegralPipeline 命名；Calculation/Bare、Integration、Execution、IR、Diagnostics、Presentation 与各 backend 按实际职责分离。当前职责与接口见 ARCHITECTURE；此前版本的调度与表示曾用于 fresh EEC 一圈及完整二圈请求，FORM／TFORM 已做有限原生检查；0.2 所列当前准入、传输收缩和统一 source→integration 队列候选仍待新的真实请求验收，既往运行结论不覆盖这些后续修改。其余真实模型、多域及 IBP 原生后端仍待验收。

**用户已恢复 EEC soft function 一圈及完整二圈实测；其他真实请求仍待安排。** 已有执行、数据流和命名／模块边界改动仍包含本轮 review 指出的结构问题，不能统称整改完成；此前 EEC 一圈及完整二圈的 Bare 路径与 CPU／内存采样已运行，此前版本的 EEC 二圈串并行 Bare 曾精确一致，ledger 已支持同次逐图记录与实际积分分组；独立物理检验和更高阶验收仍未完成。下一恢复入口是 0.2 的剩余结构整改与性能瓶颈分析，再按 0.1 扩展验收范围。有限包加载、合成数据流和执行协议检查不构成物理验收，也不能证明任意高圈输入的性能。此前局部数学证明仅在明确适用条件内有效；没有实测证据的方向不记作已排除路线。旧输出不作为当前正确性依据。

完整 integrated Bare 的数据边界仍是 `BareMatrixElementIR`：全部 supplied sources 一一覆盖、所有积分完成且 regulator 依赖原样保留。保留当前紧凑最终对象及同次结果供 ledger 消费的方向；来源对应关系只在本次构造中用于 coverage/content matching，不进入最终结果，读取不得重新执行 evaluator。`CalculationRequest` 的 Bare regulator 声明与禁止 regulator limit/asymptotic/Laurent expansion 的约束继续有效。现有零变量、纯虚、一实及受限双实解析算法不重复建设。Euler family/master 的测度匹配不替代完整源贡献与请求覆盖；双实的 `3F2`／Kampé de Fériet 解析表示和精确零分支也都只在各自数学范围内使用，真实双实贡献及完整请求的剩余验收见下文。

EEC 的物理定义位于 `Examples/EEC/BackToBackSoftProblem.wl`，使用源复位移实现的指数快度正则化且没有物理纵向截断。OPMC 仍保持有限 soft-plus 支撑和原有 Becher–Bell 处方；DIS 源的 Wilson 线须从完整入射/出射路径与伴随声明生成，不再通过独立 pole/coupling 符号和默认 generator ordering 定义多发射算符。当前 OPMC soft 组合是 `W_nbar,Future W_n,Past`，有限插入点的规范变换相消；collinear `bar[xi]` 右侧的线为 `W_n,Future^dagger`。历史手写符号结果不能成为当前基准。

有限支撑 OPMC 的完整二圈符号矩阵收缩、积分和 region-subtracted 终端闭合仍未完成。已有 source/Wick/branch-adjoint 与低阶精确点规范检查不能代替全请求符号收缩和积分验收；后续仍须按真实张量网络结构控制中间表达式增长，并完成 mixed virtual/real、有限支撑、减除和请求级物理闭合。任何达到执行预算的部分贡献或前缀结果都不能当作全覆盖。

当前契约、调度与表示候选的真实输入验收按 0.1 及后文安排。整改以当前物理定义和通用数学职责为依据，不保留旧对象兼容分支、别名或旧输出基准，不以增加 worker 或扩大逐图试跑代替根因修正。以下物理目标继续保留：

1. 有限支撑 OPMC 中剩余 RV／RR 的合法数学表示与真实解析求值；
2. 所选第三方后端需要的保真 adapter、资格证明和结果回装；
3. source domain、prescription、distribution 与 exact analytic continuation 的闭合；
4. 终端结果对当前完整 source 集合逐一对应并进入 `BareMatrixElementIR`；
5. 其他请求阶段要求时再处理 integrated overlap/zero-bin、反项、归一化与重整化，以及相应独立物理检验。

现有 exact 一圈解析算法、full-virtual IBP family 构造和积分端点收敛分析不重复建设。后续必须使用当前 `PhaseSpaceSupport`、完整 source 集合和显式 region-subtraction 语义推进二圈；不能恢复其他 checkout、保存答案或先前积分域来替代 fresh 数学构造。

### 0.1 已实施候选的剩余验收（EEC 一圈及完整二圈已实测）

- EEC 以外真实输入的串并行在同一明确 IR 假设下的数学一致性；FORM/TFORM 更广外层并发与原生线程配置的组合；FORM 当前输出协议、Blade 最小通信表示、Kira 结构化结果接受及三个实际后端的创建、写入、执行、失败、中止和清理失败路径。不得使用内存门槛。
- fresh 多图请求的 realization 完整覆盖、分组完整性、独立任务并发及工作集；多域双实的共同角积分定义域、endpoint 相减、保留 pole 的精确零分支、完整 source coverage 和同次 ledger。`ExactSourceSumZero` 仅在共同数学准入后使用；仅移除处方才发生的抵消仍需独立分布/边界证明，非零 endpoint 数学族的 `power == -2` 限制保留。
- 实际需要的 native IBP 后端、family 分块/合并、跨代表元精确映射、reduction 与 master 解析结果回装。问题内容签名仅防止同 ID 不同输入混用，不能替代处方、target coverage、master closure、精确系数与解析域检查。
- 数据瘦身后真实 source/坐标/角积分/报表对象的存活期与 WSTP 载荷；不增加 payload 字节上限、持久缓存或内存溢写。局部调用计数/schema 缩减不能证明任意高圈输入的峰值内存已受控。
- 动态队列的真实多 worker context 安装／释放、失败时 cut／realization／source group 的可解释覆盖诊断，以及高负载 WSTP 中断、不可响应原生调用、worker 丢失与外部清理回包缺失的明确诊断。cooperative 取消不等于 OS 硬截止，不关闭用户既有 kernels、不终止非本次进程。

resolver 共享、角像复用、已删除的无消费者矩阵通道、payload getter、紧凑最终 Bare 及 ledger 只消费同次结果的方向保留。原 task 的 measure/support/regulator/measurement 已包含在表达式中，不因删除恒定标记重复施加。物理检验与程序检查分开；不得为了显示或补验收重新积分已完成对象。

### 0.2 当前 review 后的实施起点

当前源码包含契约与后端修正，以及 Bare／Integration 内部编排分离、紧凑数学输入，光锥／虚圈、phase-space／Fourier／radial／endpoint 和 coupled-transverse 表示祖先链删除；用户入口只声明物理与几何，不选择内部算法。这些源码修改不是任意真实请求的验收结论。本次源码提交不包含本地 Reports 运行产物的改动；不读取其中输出作为依据。提交后新增的未提交修改须通过 git status 单独确认。以下只列仍未完成的工作：

- 当前未提交的数学准入规划已替换 cut／loop 计数选链，并拆分 scaling、single-cut Laplace、null Euler 与 Fourier 的 admission/evaluation；尚需真实有限支撑输入、RV、共同域双实及串并行来源覆盖验收，不能沿用此次改造前的一圈／二圈运行结论。新规划只做坐标构造与准入，已选积分步骤失败直接传播；单实/虚圈核在准入时分解，双实完整组的 endpoint 条件和 Fourier 后续 radial/endpoint 条件仍在实际输入产生后证明。当前自动 Fourier 链要求已声明正质量 chart 尺度、单径向/单标量坐标、径向无关 support/regulator 和单位置正距离；多位置几何、无可用正质量尺度及未获准入的径向/endpoint 数学族按真实需求扩展。IBP/coupled-transverse 的自动表示→后端→解析 master→Bare 闭合仍未接入。
- 此前版本的 EEC 完整二圈 Bare 曾在 fresh 请求中作串并行精确对照；当前修改仍须重新验收；更广 RV／非零双实输入、region 诊断与高负载工作集仍需验收。用户不传操作计划；Bare 只管理目标、来源完整性与装配，Integration 自行建立数学步骤和必要的完整求和类。更广算法只有实际数学输入需要时才扩展准入，不能引入 measurement 名称路由或失败后试算法。
- 紧凑 phase-space→Fourier→radial→endpoint 及 coupled-transverse 表示仍需真实有限支撑／多向量源、处方与解析域交接、同次 ledger 和工作集验收。当前端点直接消费参数／域／分支，普通 Bare 验证上下文不保留完整源任务；这些修改不扩大算法范围。固定特殊维数使 Fourier 幂因子消失的径向输入、Bessel argument 在两个端点都为有限正常数的端点核，仍不在当前识别范围内；按实际数学需求补充相应准入与证明。IBP 等其他路径按实际消费者需要接入紧凑数学边界，不能为旧对象增加兼容读取。
- 当前调度已按游标生成 realization、优先消费后继并复用请求范围 worker；阶段上下文及时清空，线程策略显式且默认保留 runtime 设置。有限 EEC 实测的并行收益仍小，worker 总 PSS 随并发明显增加。当前未提交的 realization 结果收缩候选在 worker 首次发送固定上下文、后续只发送逐项载荷；controller 精确归组并只保留一次共同字段，完整覆盖闭合后才交给 worker 求和。求和描述现已逐对象构造一次，约束证明与描述分开，内部闭合不重复公共入口检查；双实 key 已改用当前坐标／域、实际平方距离与假设，完整 Parameters/Regulators 的 ParameterDomain 副本已删除。当前统一 `CalculateBareMatrixElement` 候选已接通 source 完成后的逐项准入和独立积分，求和集合在全部 source 准入后按实际数学键封闭，各组独立准备／求值；worker 只接收当前操作定义，成员与覆盖清单留在 controller。仍需新入口真实 source 请求、多数学组错开完成、双实必要相消的串并行数学结果、参数／处方交接、覆盖、异常清理与峰值工作集验收；局部合成检查不证明实际内存收益。下一步分析 source 组装、必要聚合与传输的实际耗时组成；不继续以扩大并发代替算法改造，不设置内存配额。双实成员只有共同数学准入后才能分组；若实际输入允许更早确定成员，须先证明完整分组再闭合，不能拆开必要相消。
- FORM live reader 已随 stdout 推进解析，不积累完整 payload；较大有限精确多项式和真实源组装已调用当前原生 FORM。其余高增长代数族的解析树／表达式工作集与 FORM/TFORM 线程组合仍需按实际输入验收；不从有限检查推广到任意大输出。
- Bare `AnalyticContext` 在双实、RV、scalar endpoint 与零积分路径的真实输入交接、冲突参数处理和通用条件合并仍需集中验收；保持最终对象精简，不能把初始收敛带变成延拓后的限制，不能重新引入 source/witness 树。
- NeatIBP 新独占目录路径仍需实际最小 family reduction、同父目录并发与中止/后代进程清理验收；统一 Execution 的协议检查不等于原生 NeatIBP 验收。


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
- literal-zero 或 null-scaling 证明必须在求值构造时依据完整 source task 建立，不能由类别标签、空 residual 或上游 status 推断；完成后的读取和结构检查不重建该科学计算。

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

后续 Bare 请求级接续统一使用 `AssembleBareMatrixElement` 的逐一覆盖与 source-content matching 语义；终端 matrix assembly 与可选 ledger 复用本次 source validation data 和 evaluation bindings；统一入口的 source 数据按已完成 cut 登记，终端再合并。完整调用链仍有 task／流水线边界校验、队列接收及结束覆盖检查，以及 Bare 终端的 target/content matching，不能记为全链仅校验一次。后续减少重复检查须先证明各自覆盖的约束已保留，不以计数下降替代正确性。检查不生成可供后续消费的 verification token，完整 source/evaluation 链不进入 `BareMatrixElementIR`。Bare 完成条件不是“表达式看起来为零”、不是“后端无 master”，也不是 regulator limit 已经执行；而是当前完整 source 集合的每一项都已经得到无残留积分的 exact regulator-dependent 解析结果，并能够共同构成紧凑的 `BareMatrixElementIR`。有限支撑 OPMC 与新 master 家族都必须接入这一边界。

对 `Bare` 请求，不执行 regulator expansion，不擅自增加反项或重整化；一般 `D`、rapidity regulator 及其亚纯 poles 原样保留。严格 scaleless virtual integral 在纯 DR 中仍允许按其亚纯恒等式为零。`Subtracted`／`Renormalized` 等物理阶段按用户请求另行定义；完整 Bare 之后的 regulator／Laurent expression expansion 由调用者自行处理，EFTrix 不再提供自动展开模块。

ledger 的当前接口与两张表契约见 ARCHITECTURE。EEC 一圈及完整二圈已在同次内存对象上核对来源覆盖与 ledger/Bare 精确求和；更广输入仍需验收 Born 多粒子通道、ZeroBin/Overlap 的 region 分离、不同虚圈基代表边及任务到分组的多对多关联。应在新的实际请求中检查这些边界，不能为读取或显示重新积分已完成对象。只得到组结果时，逐图记录保留其积分组关联，不宣称已经得到独立单图值；单图求值若成为明确新需求，须独立建立合法数学算法，不能分摊组结果或拆掉必要相消。

## 4. 多图性能与资源

性能整改继续以控制中间表达式规模和消除重复精确工作为主，不用扩大样本、提高并发或循环 benchmark 代替算法修正。

当前仍需完成：

- 一般 contracted-index/repeated-slash、循环迹、跨块共享指标、向量和等超出已验收网络的集中数学核验；
- inventory/representation 到后续 reduction 的紧凑表示和流式接续按 0.1 验收；后续消费确需的数学数据保真传递，仅为历史链重建服务的对象不继续常驻；
- 统一 scheduler 的高负载资源边界与真实 IBP family 接续按 0.1 验收；
- 当前真实二圈积分阶段的请求级工作集缩减、完成/未完成单元和原生后端线程组合核验；
- 当前独立 cut／realization／Bare source-task／two-real group 与 IBP chunk 的进一步负载平衡须依据实际负载与峰值内存；共同参数的必要求和不能为增加并发而拆开。

未经用户授权不得用持久科研缓存、checkpoint 或落盘中间对象解决内存问题。

## 5. 独立物理验收

程序 validator、exact reconstruction、IBP reduction 和解析积分公式都不能替代物理验收。随着二圈请求闭合，需要分别执行并记录适用范围内的：

- EEC 指数正则化 Bare 的 Abelian 指数化尚未完成有效检验。模型独立保留 `SCETIICF`，不能直接以 `SCETIINc` 的负幂系数代替 Casimir 分解。在下一次明确请求的 fresh 计算中，保留同次零、一、二圈最终对象至检查结束，直接核对 `Coefficient[S2,SCETIICF,2] == Coefficient[S1,SCETIICF,1]^2/2`，并检查颜色分解完整性及系数非零；一般维数、有限正快度时间及非零横向距离保持不展开。当前已返回 Bare 对象不代表该物理关系已通过；不得为补做检查而隐式重建已经释放的计算。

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

扩展仍遵守同一原则：模型负责物理声明，Mathematics 负责通用数学，Integration 负责受检转换、求值与回装，Backends 负责协议；不得按过程名、图号或已知答案增加特判。

## 7. 完成标准

按条目职责分别验收：删除项要求错误实现及其专属依赖离开当前代码面，公开入口、默认加载和 Example 不再引用，不要求恢复旧端到端能力；新增／修改项要求目标代码真实变更、相应当前输入与数学／程序检查实际执行，所需物理验收按明确适用范围完成。仅实现而未验收的条目保留剩余条件，完成且验收的条目直接删除，不另存完成档案。

程序检查优先使用内存或一次性命令；必要临时文件遵守授权边界并在完成后清理，不建立永久回归套件、旧状态测试矩阵或科研中间态基准。review 与计划修订只作为整改依据，不替代源码实现、运行检查或物理计算。后续交付分别说明实际改动、程序检查及清理、物理检验范围和仍未完成的计算；未执行的检查不能写成通过，仅有设计、文件存在或状态标签不能折算为实现进度。
