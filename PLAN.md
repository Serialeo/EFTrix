# EFTrix — 未完成工作计划

## 0. 文件定位与执行边界

本文件是项目唯一待办计划，统一承载未完成实现、待物理验收、按需扩展，以及多圈解析求值和三机部署的实施依赖。已交付接口以 [ARCHITECTURE.md](ARCHITECTURE.md) 为准，项目原则与执行权限以 [AGENT.md](AGENT.md) 为准。本文不复制当前 schema，不保存完成历史、运行数值、样本答案或中间科研产物；完成且验收的任务从计划删除，不另建完成档案。

本文是待实施计划，不是运行时输入，也不是部署完成或物理验收证明。后续实施只能在用户当前授权范围内执行；源码、静态第三方软件和机器配置可以按明确的部署任务保留，但科研中间态、checkpoint、旧结果、catalog、dump 或跨运行缓存仍遵守 AGENT 的单独授权边界。

外部技术依据核对日期：2026-09-08。下文列出的软件系列用于确定算法与部署方向；实际安装须从作者发布源锁定具体版本或提交并核查依赖，不能把在线仓库的变化自动带入运行中的计算。

### 当前最高优先事项：二圈积分解析闭合与第三方后端交接

**当前主线是冻结的 OPMC 二圈 `Bare` 请求剩余 RV／RR 的合法数学表示、积分求值与第三方后端交接，不再继续自建 coupled-transverse 解析积分器。** EFTrix 在积分层的职责是从完整物理输入构造保真的数学对象、证明目标第三方后端的适用条件、生成其输入、解析精确结果并回装到原 contribution；HyperFORM、Libra／PolyLogTools、MBConicHulls、Kira／NeatIBP 等承担各自适用范围内的重型积分／归约算法。`CoupledTransverseRepresentationIR` 可作为后端无关的紧凑 scalar/quadratic 适配证据使用，但除非某个实际后端接口明确要求，否则不再继续实现 Gaussian／Fourier numerator moments、Schwinger／Feynman 参数积分、参数端点解析延拓等自有求值链。

- 请求级覆盖按相对于当前同一物理通道 Born 的完整 cut contribution 组织为 VV／RV／RR，分支圈数只作为各类内部的结构信息；分类契约见 ARCHITECTURE §4.4，不能把 cut 粒子数称作 R 的次数。当前 RV／RR 的完整 Bare → IntegralTask 组装与来源覆盖已核对，剩余是合法解析求值、第三方交接及终端结果与完整来源的对应。代表性 RR 结构仍可从一条 quark 与两条 gluon 的三粒子 cut、同侧嵌套普通传播子和对侧源双 gluon 发射重建；其紧凑二次型同时保留普通传播子与参考向量分母，只用作实际后端所需的表示／资格证据，不能据此假定两个横向方向独立。
- 代数的剩余风险是一般张量网络覆盖、请求级资源规模和下游表达式增长。当前闭合 Clifford 外部后端、紧凑 projector 收缩与单次 Lorentz 调用内的纯双线性计算复用契约见 ARCHITECTURE §3.2a／§3.3；它们不消除所有 scalar-product／有理和式，也不保证任意网络的多项式复杂度。`AlgebraEquivalentQ` 对一般有理标量重排仍可能未能证明相等；后续重构须按明确系数域和定义域提供独立精确证明，不能把未证明相等当成不相等或删除失败项。
- C4 只在新的合法 **IBP reduction family** 经 fresh reduction 后实际返回非空 masters 时重新进入主积分／边界解析。后续只有实际新 family 返回非空 masters 才进入更广 master／boundary 解析；master-free family 只保留精确 reduction 与来源重构，不人为制造主积分任务。
- C3 只在新的合法 IBP family 暴露需求时继续扩展，例如符号指标、spanning-cut 规模化或资源策略；不重建另一套 Kira direct-family adapter，也不重复已锁定的 NeatIBP／Singular／SpaSM 基础链。各后端下次实际执行时需要核对的运行前置统一以 §13 为准。

### 0.1 当前实施起点（新会话从这里开始）

**先检查 `main` 当前本地已提交基线和实际工作树，不要从旧全图扫描或后端安装重新开始。** 当前基线以本地 `main` 的 `HEAD` 为准，已完成冻结 OPMC 请求的 **Bare 二圈验收**，覆盖 VV／RV／RR 的全部合法 cuts、realizations、Bare → IntegralTask 组装及完整来源对应。该结论限定于 Bare 阶段，完整积分结果尚未完成；剩余工作是下述积分解析闭合、终端结果对应、独立物理检验和资源边界。当前接口与适用范围见 ARCHITECTURE §3.2a／§3.3／§4.4／§6.8–§6.14。

coupled 多 Fourier phase 表示和受检 phase-space spectator 缩放已进入本地基线，其有限数学与真实输入范围见 ARCHITECTURE §6.12a／§6.13a。后续使用仍须满足各原 Fourier 指数的共同定义域、virtual kernel 与全部 phase-space coordinates 的独立性及完整 source 重构条件；scaling 证书的 spectator 域和分布合法性仍待核验，不覆盖一般混合积分或完整 RV／RR 请求的解析闭合。

FORM、相空间复用和内部标识简化的当前契约见 ARCHITECTURE §3.2a／§3.3／§6.2／§6.8a／§6.8b。Bare 二圈范围的组装与来源覆盖不再作为待办；一般张量网络覆盖、请求级资源规模、执行器故障和下游积分表达式增长仍须按实际新增输入核验，不由本次提交扩大已验收范围。

后续资源工作集中于当前 `ByteCount` 非共享树估计的保守载荷准入、完整原对象的保留量、流式接续和执行器故障验收；只有实际传输规模证明有需要时才引入额外编码。现有完整 `InputWitness` 比较、逐源重构、原始失败核对、完整 canonical string 索引和归约问题证据检查继续保留。源码文件 SHA-256 承担载入一致性和运行期间文件变更检查；FORM 临时目录 UUID 隔离并发通信文件，代数变量由 `Module` 或逐元素 `Unique` 防止捕获。worker 内接续投影与归约仍有用，但当前 projection 自身保留完整 source，不能假定投影必然缩小对象或授权删去源证据。完整请求的合法解析求值及资源验收仍未完成，不以增加并发、重装 GMP／FLINT 或恢复未证明收益的整网预迹排序作为当前主任务。

当前可重建的 RR 剩余适配结构包括：quark 与两个 collinear gluon 的核中，prescribed denominators 位于加法块内；三 fermion cut 与含 soft quark pair 的测量含相加或嵌套的 Fourier 因子。这些输入不满足当前 coupled 表示的顶层乘法准入，应按所选后端需要证明逐项转换及完整重构，不能删去相位或把处方因子送入普通有理消去。

当前 RV 的严格缩放检查已覆盖全部源行；其中可精确分离的 virtual kernel 能生成并完整重建 `NullPlaneScalingZero` 证书。缺少两个 null 方向的实际源核已逐项核实为单个 massless prescribed propagator，动量为唯一 virtual loop 的正负号；完整 source-context 与正尺度 dilation／Euler 恒等式相容。纯 dilation 的有限处方恒等式同时变换正参数 `delta -> delta/rho^2`，只在 boundary value 中保持同号齐次，不能声称固定有限 delta 时齐次或存在普通 UV／IR 共同收敛带。公有 evaluator 尚未支持这类纯 dilation；两类缩放证据的 spectator 域与分布操作均仍待核验，不能据此宣布贡献闭合。其余依赖 phase-space coordinates 的 virtual kernel 仍需合法表示与实际积分。原始失败及其完整来源继续保留，不按类别转零。

当前 literal-zero 源的有限数学核对已从 fresh `RawMatrixElementExpression` 完成：将不同完整 prescribed denominator（含原符号与幂）作为独立可交换原子，原始矩阵元严格为零，回代精确恢复原表达式，重新组装的完整 task 与原源相同。空向量和及其有限实线性组合只在已声明的向量参数中核实，不改写原分母。完整有限 `i delta` 家族恒零，因此其分布边界、亚纯延拓及原请求 Analytic → Dimensional 零阶展开均为零；没有拆分单独的发散积分。该有限源证明未新增公有终端 evaluator，后续仍须实现可重建的源证据准入与终端接续，不能把 literal zero、已接受 constraints 或空 residual 本身当作一般积分闭合条件。

当前源约定的 Born 已从 fresh 输入完成有限归一化核验：无积分变量、无残余 constraints，`ReduceAlgebraIR` 给出 `Theta[Q]`，由原声明 `Q > 0` 得 Born 为 1，且与 `J_L`、analytic regulator 和 `D` 无关。该局部检查不再列作缺失；通用终端求值接口、ordered limits 接续及终端结果与完整请求来源的对应仍未实现（§7.7／C5），不能由当前 Born 的闭合推定一般空变量或零表达式均已合格。

新会话先核对本次任务的清理状态，再从当前源码和冻结二圈 request fresh 重建所需输入；科学对象不跨会话保留，不读取旧输出或计时记录，也不把重复组装 benchmark 当作推进目标。需要分类报告时，以同一模型、源、参数和测量的当前 Born 完整 cut 列表显式调用 `ClassifyCutContributions[cuts, bornCuts]`，不能从高阶样本最小粒子数猜 Born；其有限验收边界见 ARCHITECTURE §4.4。恢复入口的剩余依赖是实际第三方 adapter（§7.4／§7.6）、源域与分布条件、终端求值与 ordered limits，以及终端结果对完整源集合的覆盖（§7.7／C5）。full-virtual tasks 复用现有 IBP family 资格与 NeatIBP／Kira 路线；其余 phase-space tasks 只补目标后端真实需要的保真表示、变量映射、prescription/support/domain 证据并逐源回装。只有后端实际需要时才调用紧凑耦合表示；此前无端到端收益的全局代数顺序、matrix-join 延迟分配和 Dirac 单和式递归方向不恢复，也不扩建自有通用参数积分器或预建请求编排框架。

ARCHITECTURE §6.17 的双端点／mirrored-Bessel ordered expansion 已是当前可复用能力，不重新建设另一套 endpoint route；其成功仍不等于跨贡献 regulator cancellation 或请求级物理闭合。

AlmaLinux `$HOME/src/EFTrix` 是**正式部署目录**，但当前仍受 §9.1／§13 所述的文件内容差异归属阻塞，不能覆盖，也不是 staged 验收的默认输入。正式发布前，新的开发／验收任务须为本次输入创建并核对隔离 staged 源码根；控制 kernel、后端额外启动的 Wolfram kernel 以及任何需要加载 EFTrix 源码的子进程必须使用同一个本次源码根。只有该内容差异归属解决、正式发布完成并重新核对后，`$HOME/src/EFTrix` 才恢复为生产默认源码根。

剩余 C2 real-emission 表示工作与 C4 主积分／边界工作可按实际 family 依赖并行；C3 的基础 NeatIBP→Kira 路线不再列作待建前置，只在新 family 需要额外 scope 或资源策略时继续。当前 direct Kira 与 NeatIBP 路径都只能消费已经合法构造的 `IBPReductionProblemIR`／对应合法 projection，不能替代 C2 对物理 cut、support、变换和目标数学表示的证明。

Mac 的 C0/C1 是独立客户端待办，不阻塞 Windows→AlmaLinux 的 C2/C3/C4。§3.2 的 Front End Remote Machine 也是按需扩展：除非用户明确提出“Notebook 必须持续持有同一远端 kernel 状态”，否则不启动、不修改、不诊断该路径，也不新增 EFTrix Front End profile、launcher、端口转发或用户级 `init.m` 设置。

### 0.2 Kira／FireFly 静态软件边界

本小节只保留后续 NeatIBP→Kira、按需符号指标扩展或 direct-family 实际任务仍需要的静态软件锁定；当前已交付 Kira 接口与适用边界只在 [ARCHITECTURE.md](ARCHITECTURE.md) 维护，不在计划保存验收历史。每次实际执行仍须核对本次可执行文件、依赖和源码根。

| 项目 | 当前固定事实 | 后续任务解释 |
| --- | --- | --- |
| Kira | 官方 stable tag `3.1`，源码 commit `5760f42f8decd7eb5474c780db75b5e5e7b450a0`；源码 `$HOME/opt/eftrix/sources/kira-3.1`，安装 `$HOME/opt/eftrix/prefix/kira-3.1/bin/kira`。构建目标为 non-MPI、64-bit weights、external FireFly＋FLINT。 | 不重新选型或重装；只核对本次二进制实际可运行及与锁定依赖一致。 |
| FireFly | Kira 3.1 官方 wrap 使用 `kira-2` branch；锁定 commit `0e155a9d879362521e9157e8fdac10b9553fcacb`，源码声明 version `2.0.3`；安装前缀 `$HOME/opt/eftrix/prefix/firefly-kira2-0e155a9d8793`。 | 不以相同版本号替换为其他提交；运行时核对实际动态链接对象。 |
| Kira 依赖 | GMP C++、CLN、GiNaC、yaml-cpp、FLINT、MPFR 已放入当前用户前缀；FiniteFlow 的 GMP 前缀与 Kira/FireFly 专用 GMP C++ 前缀保持分离。 | 不补系统包，不改 `/usr`/`/usr/local` 或全局 `LD_LIBRARY_PATH`；只使用当前锁定前缀和 RPATH／会话环境。 |
| Fermat | 当前真实可执行程序路径为 `$HOME/temp/Wolfram/fermat/fer64`。 | 需要 Kira／相关方程链时显式设置 `FERMATPATH=$HOME/temp/Wolfram/fermat` 或把同一路径交给后端配置；不得复制到项目仓库或通过全局 profile 隐式配置。若后续迁移到固定软件根，原位更新本表，不保留双路径兼容。 |
| 剩余真实任务边界 | 当前已交付接口与数学边界只在 [ARCHITECTURE.md](ARCHITECTURE.md) 维护；这里不重复保存完成历史。 | C2 当前主线见 §0.1 的剩余积分表示、解析求值与第三方后端交接；不把自建横向积分器列为前置。full-virtual 的剩余工作是覆盖同一真实二圈 request 的其余 tasks，按可证明完整等价性去重并对不同合法 families 分别 fresh reduction；若实际输入出现 mixed virtual／phase-space、declared-subintegral spectator、张量角、更强 endpoint 或其他新结构，按 fresh 数学输入继续补齐，不按图号增加 route。 |
| 源码边界 | `$HOME/src/EFTrix` 暂不覆盖。 | 正式发布前，每次开发／验收新建并核对隔离 staged 源码根；所有本次 kernel／子进程加载同一根，源码不一致直接拒绝执行。 |

新会话继续时先读 [AGENT.md](AGENT.md)、[ARCHITECTURE.md](ARCHITECTURE.md) 与本节。不要从软件下载、版本搜索或旧 smoke 重跑开始，也不要读取旧结果作为答案。任何后端执行都从当前原始数学输入重新生成本次资格和作业；`Undetermined`、`Unqualified`、`Ineligible` 或未实现的 `IntegralTaskIR`→后端映射不能被状态标签绕过。

## 1. 不再推迟的工程决策

**目标是多圈解析计算，不是低圈直接积分器的逐步堆叠。高性能第三方包是必建生产组成部分。** EFTrix 不重新实现成熟的 Laporta 消元、有限域有理重建、稀疏线性代数、syzygy 引擎和通用超对数积分器；自身实现的是完整数学输入、保真表示转换、适用条件判定、贡献编排与解析闭合。

本专项的正常输出必须是解析表达式，包括有明确定义域的特殊函数、分布或矩阵；按请求展开时附符号余项阶。数值积分、数值微分方程运输、浮点边界值和 PSLQ 猜常数只能用于独立校验，不能进入生产答案路径。符号求值失败必须保留失败和未完成条件，不能自动转为数值成功。

有限域精确代数、整数采样后的有理函数重建属于符号计算路径；它不是数值积分。重建应恢复精确系数，并验证相关代数恒等式。任意 Gamma 函数、特殊函数或一般指数幂不能被直接当作有理函数重建。[A3]

生产闭合必须同时完成请求需要的主积分解析解、精确边界常数、必要 overlap/zero-bin、端点分布、regulator 操作、反项与归一化。归约表、微分方程、MB 轮廓积分、远程对象句柄和后端成功标签均不是最终答案。

## 多图性能的剩余工作

当前算法契约见 ARCHITECTURE §3.1–§3.3、§5、§6.8a–§6.8b。按下列依赖推进，不同时展开互不收敛的优化试验；此处只保留未完成事项，不保存运行数值或旧结果。

1. **补齐当前收缩内核的一般输入覆盖和规模验收。** compact projector 的当前有限收缩范围及目标真实结构的 Bare 首次验收不再列为待办；剩余工作是一般维数 contracted-index／repeated-slash、循环迹但非开放链、向量和、跨块共享指标、方差／多重性、显式定义及状态测量的集中数学核验，并在实际需要更长 projector chain 或其他未闭合网络时补充保真算法。复用的键必须包含完整数学输入与声明，内存生命周期限于单次算法调用；局部复用的成功／Failure／Abort 恢复不等于 inventory worker、外部进程或 OS 资源故障路径已通过。固定当前已定位瓶颈的数学输入核对时间和临时规模，不循环扩大图样本；程序夹具执行完删除。
2. **核验因子化表示进入后续算法的完整性与剩余规模。** 对相空间约束、投影 scalarization／Laurent 分解及等价证明的未决残差做定点核验，确认它们消费完整因子化表达式，展开只发生在明确数学边界；进一步削减一般残差的全展开必须有精确系数域／作用域证明。现有固定点与中心标量矩阵元复用条件仍须独立核验，不得退回固定单遍或仅检查“没有状态算符”的捷径。支撑、处方、normalization、regulator 次序和零项来源均不得因优化而改变。
3. **补齐执行器故障验收、流式接入与可释放证据的回装。** 对当前本地有界 inventory 执行器补做超时、内存预算耗尽、丢失 worker、外部中止及已有用户 pool 的隔离／回收验收，不能把正常双 worker 执行当成这些故障路径已通过。按固定当前输入测量实际进程工作集、WL 分配和传输副本；时间参数不是内核启动／关闭的硬截止，内存预留不是 OS RSS 配额。将当前列表入口接到 indexed realization 生成、相空间与投影链，证明紧凑源证据足以重构完整 projection 后才允许释放大型原始 projections；现有波次屏障与完整 `SourceRecords` 不等于全链路恒定内存。根据实际负载不均衡证据再决定是否改为动态补位，不能只为提高 worker 数重写编排。连接当前真实后端结果和解析 master 接续，确保目标集合封闭，并统一预算约束组装 workers 与后端内部并发；不得改变贡献集合、未经授权溢写或跨运行缓存。FORM／其他高性能代数后端只有通过明确 IR 转换、精确结果解析和适用条件校验后才能接入，不按图号启用。
4. **完成积分阶段的请求级与资源验收。** 在已完成 Bare 二圈验收的同一冻结请求上，将全部合法 cuts／realizations 对应到后续积分结果，逐阶段核对完成身份、原始失败、耗时及内核／进程内存口径；超时区分 attempted 与 completed，不拼接部分累计数冒充完整。独立物理恒等式、最终解析闭合和资源性能分别验收，不重复把已完成的 Bare 组装列作缺失，也不以局部加速或程序检查宣布性能问题解决。

## 约化通用化的剩余工作

当前代码所有权、显式流水线与已实现多项式内核见 ARCHITECTURE §6.18；这里仅列未完成数学能力。不要为每个新图、过程名或失败表达式再加路线。

1. **真实多圈 source 的结构缺口。** 当前 full-virtual family 的已实现数学边界只在 ARCHITECTURE §6.8–§6.10 维护，不再作为本计划的施工项。剩余工作只由 RV／RR 或后续真实请求暴露的新结构触发：若需要把 declared subintegral 作为 spectator、处理 §6.12a 受检分离缩放范围之外的 mixed virtual／phase-space、非当前完整标量积闭合、退化外动量、额外 cut／prescription 语义或其他不满足现有 admission 的 family，必须先新增对应的精确表示与资格证明，再按已证明的完整积分等价性／projection 恒等式去重并送入 fresh reduction；不能把未覆盖结构伪装成当前 full-virtual scope。
2. **解析特殊函数与积分后 ordered Laurent 的衔接。** `Mathematics/Integrals/ScalarMoments.wl` 在当前合法矩范围内可以产生 regulator-dependent `MeijerG` 与 Gauss hypergeometric 表示；后者源码构造为 `Hypergeometric2F1Regularized`，Wolfram 求值后也可能表现为带 Gamma prefactor 的 `Hypergeometric2F1`。`Reduction/ScalarIntegrals.wl` 的 `scalarEndpointLaurentConvert` 当前不遍历这些特殊函数头，因此这类已解析积分在请求 regulator 展开阶段会以 `ScalarEndpointUnsupportedLaurentScalarNode` 明确失败。后续实现必须为受支持的特殊函数参数展开给出显式数学范围，或先做有证明的精确函数变换到现有可展开表示，并保留 branch／参数条件与 Laurent 阶数需求；不得把仍依赖当前 regulator 的特殊函数冻结成常数系数，也不得把“积分已解析”冒充“请求的 regulator 展开已完成”。

高阶 endpoint regulator expansion 仍是 §6.17 当前 source-adapter scope 之外的后续需求，但一般双 endpoint、mirrored Bessel、共同／分离收敛域与零阶 coefficient-window 推导已是当前能力，不再作为独立待建路线。积分后特殊函数参数展开是上列独立接口缺口，不与 endpoint-local distribution 的已交付零阶能力混为一项。

所有验收都从当时当前源码构造输入，核查精确重构、prescription、完整积分域、端点／regulator 次序与失败传播；一次性程序验证只用于当次修改，不在仓库留下测试文件、快照或历史答案。代表性数学输入通过不替代完整图集、全部贡献及请求级物理闭合。

## 2. 三台机器的分工与待核对事实

### 2.1 用户已经明确的硬件布局

| 设备 | 已明确事实 | 本计划分工 |
| --- | --- | --- |
| Windows 工作站 | Wolfram 15.0.0，`Windows-x86-64`；当前项目位于 `D:\Fun\AI\Projects\EFTrix`。 | Notebook 编辑、交互显示、本地轻量解析计算；通过 SSH 使用服务器求值。 |
| Mac 工作站 | 使用 Mathematica；具体版本、`$SystemID` 与当前源码位置仍待在该设备可访问时核验。 | 与 Windows 对等的交互端；可选择本地计算或相同的服务器侧算法。 |
| AlmaLinux 高性能计算服务器 | AlmaLinux 9.8 `x86_64`；16 vCPU（AMD Ryzen 9 9950X3D）、46 GiB RAM；Wolfram Engine 15.0.0，`Linux-x86-64`；SSH alias `AlmaLinux` 已实测可登录。 | 重型 Wolfram Language 包、原生符号程序、精确重建和解析主积分求解的唯一默认重型执行端。 |

服务器当前无 Slurm／PBS／LSF 等调度器，按单机资源预算执行；`/home` 为 XFS，当前可用空间约 249 GiB。Wolfram runtime 的安全许可字段显示 `Professional`、非 network license，`$MaxLicenseProcesses` 与 `$MaxLicenseSubprocesses` 均为 `Infinity`；已实际启动并清理 2 个并行 subkernel。以上运行事实仍不代替远程 Front End 使用方式的实际连接验证，也不把 Windows 的绝对路径或平台假设套给 Mac／服务器。

### 2.2 默认部署拓扑

```text
Windows Mathematica Front End             Mac Mathematica Front End
       │       │                                │       │
       │       └─ 本地 Mathematica Kernel       │       └─ 本地 Mathematica Kernel
       │          轻量运算／输入检查              │          轻量运算／输入检查
       └────────────── SSH／受保护的 WSTP ───────┘
                              │
                AlmaLinux Wolfram 任务 kernel
               每个 RemoteEvaluate 请求独立启动／释放
                              │
           同机调用；不把大中间表达式往返传到桌面
                ┌─────────────┼──────────────┐
           FORM／TFORM    Blade＋FiniteFlow   Kira＋FireFly
           HyperFORM     NeatIBP＋Singular   精确代数依赖
                └─────────────┼──────────────┘
                     Libra／PolyLogTools
                     MBConicHulls／TOPCOM
                     需要时的其他解析算法
                              │
                条件、分支、符号结果与精简诊断
                              │
                    返回当前请求的交互端
```

**原则：Notebook 可以在两端使用，重型计算不应在三台机器之间来回迁移。** 默认只有 Linux 需要完整重型后端栈。Windows 不以 WSL 或 Windows 原生移植为前提，Mac 不必为远程使用安装所有 C/C++ 依赖；两端的本地执行仍复用同一数学代码，只允许调用本机确实具备的能力。

FORM 5 的官方说明已将 Windows 原生支持和 ParFORM 列为弃用方向，单台多核 Linux 上优先 TFORM；这加强了“统一 Linux 计算端”的选择，但不等于 FORM 当前完全不能在 Windows 运行。[A1]

## 3. Mathematica 与远程内核的搭配

### 3.1 第一阶段默认模式：本地 Mathematica kernel 提交完整远程任务

Windows 与 Mac 保留各自现有本地 Mathematica kernel；重型任务通过 Wolfram 自带 `RemoteEvaluate`／`KernelConfiguration` 以 SSH 启动 AlmaLinux 上的 `$HOME/opt/eftrix/env/eftrix-kernel`。SSH 目标使用客户端机器配置中的 alias `AlmaLinux`，不在 Notebook 或项目源码重复写 IP、用户名或密钥路径；Windows 路径已经实测需要同时接受小写 alias `almalinux`，因为 Wolfram 的 SSH URI 会规范化主机名大小写。[W2][W3]

每个远程请求都用 `IncludeDefinitions -> False`，并从本次任务配置显式取得 `EFTIX_SOURCE_ROOT`。**该变量表示本次实际执行源码根，不恒等于 `$HOME/src/EFTrix`**：正式发布并核对后可指向正式部署目录；正式发布前的 staged 验收必须指向为当前任务核对的隔离 staged 根。控制 kernel、后端额外启动的 Wolfram kernel 和任何需要加载 EFTrix 的子进程必须继承同一个已核对源码根，不能在子进程中回落到另一份服务器源码。这样既避免桌面 Global` 定义、旧会话变量或 Notebook 输出被复制到服务器，也避免 staged 外层调用最终加载正式目录中的其他代码。SSH 参数必须保留主机指纹校验和 `BatchMode=yes`；不能使用 Wolfram 默认的 `StrictHostKeyChecking=no`。

`Get`、`Needs`、外部程序调用和大表达式在一次远程任务内部都发生在 AlmaLinux；FORM、FiniteFlow、Singular 等依赖因此只需安装在实际执行 kernel 所在的服务器环境。桌面只提交当前物理输入和请求。返回值必须先以 `RemoteEvaluate` 的结果包装参数使用 `HoldComplete` 或等价惰性封装接收，在结构、命名空间和声明核对后再受控释放；不得让桌面已有的 Global` 同名赋值自动改写远程结果，也不得让摘要显示触发结果求值或本地 native library 加载。

**生命周期限制必须写入实现：`KernelConfiguration` 描述启动方式，不是持久连接；以该配置反复调用 `RemoteEvaluate`，会分别启动、使用并释放内核。** 因此一次调用必须包含必要初始化、求值、结果封装和清理。不能第一调用生成对象、第二调用指望该对象仍在内存，更不能用重复调用伪装状态查询或跨工作站续算。[W3]

这种模式是完整任务调用，不是把单个 `Together`、每个有限域采样点或每行 IBP 方程都远程调用一次。返回对象应是跨平台可解释的符号数据，不是 LibraryLink 指针、外部进程对象或远端内存地址。

### 3.2 可选连续交互：Front End 直接连接 AlmaLinux 持久 kernel

仅在确实需要一个 Notebook 长时间持有同一远端 kernel 状态时，再单独核验 Wolfram Front End 的 Remote Machine 配置、WSTP 连接和现有授权是否支持该用法。[W1] 在真实连接通过前，不新增第二套 EFTrix Front End profile，不用自制 launcher、端口转发或持久用户配置去模拟“已支持”。服务器 `WolframKernel` 能执行、`RemoteEvaluate` 能成功，都不能自动证明 Front End 持续远端 kernel 模式已可用。

如果后续启用该模式，Notebook 切换到远端 kernel 后必须从当前模型、源码和输入重新初始化；本地 kernel 状态不会自动搬迁，也不得读取 Notebook 保存的旧 Output cells 恢复数学状态。Windows 与 Mac 使用独立会话，不共享尚未规范化的可变变量。

### 3.3 并行子内核：计算资源，不是第三方包的替代品

Wolfram 支持通过 SSH 配置远程并行子内核，Windows 端也有官方 SSH 配置路径。[W4] 但本方案的大任务由每个 `RemoteEvaluate` 请求独立启动的 AlmaLinux controlling kernel 承担，所以需要并行 WL 时优先由该任务 kernel 按预算启动服务器本地 subkernels；不要再从桌面额外建立一套默认远程 kernel 层。

禁止默认在桌面启动一组远程子内核，然后让每个子内核无预算地再启动 Blade、NeatIBP 或一组 Wolfram kernels。须分别核对包内部的并行方式、它启动的是 standalone 主内核还是并行 subkernel，以及实际许可占用。

TFORM 线程、Kira/FireFly 或 FiniteFlow 的原生并行，不等于同数量的 Wolfram 子内核。可以用少量获许可的 WL 主控调用大量原生计算线程，但第三方包自己启动的所有 Wolfram 进程仍须计入许可和资源约束。[W5][A1][A2][A3][A4]

### 3.4 第一阶段不引入额外集群平台

当前只有一台高性能服务器，不先部署 Kubernetes、分布式数据库或新的大规模任务平台。首先使用 SSH、明确的进程所有权和服务器现有资源控制。如果服务器已由 Slurm 等调度器管理，遵守既有分配，不能绕过它直接占满计算节点。

WSTPServer 可作为后续内核池管理选项，官方提供共享池及专用池等机制。[W7] 它不自动赋予 Wolfram 许可、不等于保存科研状态，也不能据此声称任意客户端能无缝接管同一个运行中 Notebook。仅在连接管理确有需求、会话与资源语义验收后引入。

## 4. 必建第三方计算栈及安装位置

### 4.1 首批生产算法

“必建”表示本专项必须交付真实任务适配，不表示每个积分都要串行调用所有软件。两套归约策略是结构驱动的选择，不是重复跑完再投票。

| 算法层 | 选用工具与服务器侧依赖 | 运行位置及实际接口任务 | 不能代替的工作 |
| --- | --- | --- | --- |
| 标准族、外部方程与符号指标 | Kira 3.1＋external FireFly 的锁定安装继续作为归约后端；后续只在真实任务要求时扩展当前 scope，例如所需符号指标能力。Fermat 运行路径已固定。 | Linux 独立程序；复用 [ARCHITECTURE.md](ARCHITECTURE.md) 中当前 direct-family 接口，不重建第二套 adapter。 | reduction 不是积分答案；不能擅用普通 zero-sector 判断删除带测量或 regulator 的项，也不能跳过 C2 对原 `IntegralTaskIR` 到**本次所选合法后续表示**的数学转换证明与后端输入资格。[A4] |
| 紧凑 IBP | 复用 [ARCHITECTURE.md](ARCHITECTURE.md) 中已锁定的 NeatIBP／Singular／SpaSM→Kira 基础链；GNU Parallel 仍只是按规模需要的可选依赖。 | Linux Wolfram kernel 和原生依赖；后续只为新 family 扩展符号指标、spanning-cut 规模化或资源策略，不重复搭建基础接口。 | spanning cuts 是方程组织手段，不自动等同于物理 cut 选择；NeatIBP 方程生成也不能替代 C2 的物理支持域／boundary 证明。[A5] |
| 超对数解析积分 | HyperFORM，复用服务器 FORM／TFORM。 | Linux 原生数学引擎；在适用表示中完成参数积分或边界子积分。 | 不能宣称适用于任意一般指数、非线性不可约字母或任意椭圆积分。[A6] |
| 主积分微分系统 | Libra＋PolyLogTools；Libra 的 Fermatica／Fermat 加速按实际需求和许可启用。 | Linux Wolfram kernel；变换微分系统、组织特殊函数与适用的积分算法。 | 规范形式、symbol 或一般解不等于已经确定精确边界常数。[A7][A8] |
| MB／超几何解析分支 | MBConicHulls 1.3 系列＋MultivariateResidues＋TOPCOM。 | Linux Wolfram kernel 和 TOPCOM；处理适用多重 MB 积分，包括相应 polygamma 核。 | 新的未求值 MB 积分、未确定收敛域的形式级数不能直接作为完成。[A9] |

剩余归约建设只围绕新真实 family 暴露的额外 scope，例如 Kira 符号指标或 NeatIBP spanning-cut／资源规模化；基础 NeatIBP→Kira 路线不再是施工项。实际后端选择仍依据积分结构、闭合的指标移位、方程规模及所需解析基底，不依据 OPMC、DGLAP、图号或圈数标签选答案。当前已交付的归约接口及适用边界只在 [ARCHITECTURE.md](ARCHITECTURE.md) 维护。

Fermat、Maple 和 Wolfram 自身的许可分别核对，不能把整个工具链笼统称为完全开源。也不能假定引入 FireFly 就完全消除了某个 Kira 构建或运行路径对 Fermat 的需求。

### 4.2 扩展解析能力

**INITIAL＋FiniteFlow**：当实际主积分系统需要且满足算法前提时，用于适用的规范微分系统，包含文献所述椭圆情形；其定位不是任意特殊函数的自动求解器。[A10]

**HyperFLINT／HyperIntica**：作为与 HyperFORM 面向相应数学任务的加速或独立实现候选，纳入评估。官方现成 HyperFLINT 平台覆盖包括 macOS arm64/x86-64 和 Linux x86-64；不得由此推定尚未核验架构的服务器一定能用预编译包。只审查和适配所需数学引擎，不直接接管 SubTropica 的图形界面、结果库、默认持久配置、自动缓存或全套流程。[A11]

HyperInt／Maple 等额外路线在实际函数类或独立验证需要时再选择；不为堆软件数量同时建设多个完全重叠入口。第三方高速代数与归约仍是必建项，不因某个扩展包暂不适用而回退为全部自研。

### 4.3 二进制与 Wolfram 接口不能跨机器直接复制

纯 `.wl`／`.m` 数学代码与 native library 分开发布。FiniteFlow、SpaSM 及其他 LibraryLink／WSTP 组件须匹配**实际执行 kernel** 的操作系统、CPU 架构和所需 ABI；Linux `.so` 不能复制给 Mac 或 Windows 当作本地依赖。FiniteFlow 官方对 Apple Silicon 构建另有架构参数，故 Mac 本地调试也要先核验 `$SystemID`。[A3]

默认远程模式只在 Linux 装重型依赖。桌面可有轻量 EFTrix 定义和显示代码；纯符号结果的显示、检查不得触发本地加载不存在的 native library。远端包特有 head 必须有明确语义映射或所需的纯 WL 定义，不能仅返回一张图片遮蔽结果。

### 4.4 AlmaLinux 的统一静态软件根与远程开发布局

安装锁定记录只保存软件来源、版本／提交、许可证、构建选项和依赖关系，不保存积分结果、样本、catalog 或跨运行科研缓存。部署路径、kernel 路径、库路径和 SSH alias 属于机器配置，不写入通用数学算法，也不由运行时读取本计划获取。

AlmaLinux 上统一采用用户可管理的固定目录，不把第三方包散落到项目源码、`~/.Mathematica`、系统 `/usr/local` 或任意临时目录。默认逻辑布局为：

```text
$HOME/src/EFTrix/                         正式发布后的 EFTrix 源码部署；正式发布前 staged 验收不用此目录
$HOME/opt/eftrix/
├── sources/<package>/<revision>/         第三方源码，只保存锁定版本
├── build/<package>/<revision>/           可重建的静态构建目录
├── prefix/<package>/<revision>/          原生程序、库和正式安装前缀
├── wolfram/<package>/<revision>/         需要由 WL 直接 Get/Needs 的包
└── env/                                  EFTrix 会话级环境和 kernel 启动脚本
```

上述 `<package>/<revision>` 是逻辑布局，不要求为了统一外观迁移已经锁定并验收过的现有前缀；对 Kira／FireFly 等已安装组件，以 §0.2 的实际锁定路径为准，新的包再按同一静态软件根原则落盘。

FORM／TFORM、FiniteFlow、Kira／FireFly、Singular、SpaSM、TOPCOM 等原生组件放入 `prefix`；Blade、NeatIBP、Libra、PolyLogTools、MBConicHulls、INITIAL 等 Wolfram 侧入口按其官方布局放入 `wolfram`，其原生依赖仍进入 `prefix`。HyperFORM 及 HyperFLINT／HyperIntica 等扩展按实际构建形态归入相同根，不在项目仓库复制第三方源码。一个包若同时有原生库和 WL 接口，两部分使用同一锁定 revision，但分别安装到对应子树。

`$HOME/opt/eftrix/env/` 提供显式、可审查的会话启动入口：设置本次所需 `PATH`、动态库路径、各包根，并要求调用者为**本次任务**提供已核对的 `EFTIX_SOURCE_ROOT`。正式发布后的生产默认可解析为 `$HOME/src/EFTrix`；正式发布前的 staged 开发／验收则必须解析为当前任务核对的 staged 根。启动脚本不得无条件覆盖调用者已经指定的本次源码根。Windows／Mac 的远程 kernel configuration 与 batch 调用都指向这个入口；不修改全局 `init.m`、`.bashrc`、系统库搜索路径或现有 Wolfram 安装，也不依赖 `NotebookDirectory[]` 推导远端路径。

第三方静态软件根不是科研 scratch。服务器没有独立 `/scratch` 挂载，`/tmp` 位于仅约 70 GiB 的 root 文件系统，因此默认任务基目录固定为 `$HOME/var/eftrix/tasks`，权限 `0700`，位于 `/home` 的 XFS 上；每个请求再创建独占的一次性 `EFTIX_TASK_ROOT` 子目录并在成功、失败或中止后按 AGENT 清理。`/dev/shm` 约 24 GiB，只能在明确容量预算内用于本次任务的短生命期内存文件，不作为通用溢写位置。

是否采用容器在核验宿主环境后决定；单台服务器默认不引入容器，且容器不改变授权、Wolfram 激活和临时数据约束。

## 5. Wolfram 许可与三端并发前置检查

须核对 Linux 安装的是何种 Wolfram 产品／授权、适用用途、远程 Front End 连接资格、可同时运行的主内核和子内核数量，以及 Windows、Mac 与 Linux 同时使用时的许可关系。只记录核实结论和额度，不把激活密钥、mathpass 内容、凭据或完整许可标识写进仓库。

官方 Engine FAQ 区分 Community Edition 的开发／非生产用途与生产使用，也说明现有 Mathematica 等许可可能覆盖 Engine，但仍受对应条款限制。不能把“非商业科研”自动等同于免费 Engine 可以不受限制地产出论文结果；以实际许可和 Wolfram 确认为准。[W6]

CPU 数、内核配额与当前空闲资源是三个不同概念。Wolfram 官方明确区分 controlling kernels 与 subkernels；文档中的常见额度不是本用户额度。两台桌面同时工作时，服务端必须对总主内核、总子内核与所有外部程序统一计数。[W5]

若 Linux 只允许一个所需类型的活跃 Wolfram 主内核，先实施单活跃任务准入，不启动第二个不获许可的会话；需增加许可时明确提出需求，不以隐藏进程、轮换账号或改变启动参数规避。

## 6. EFTrix 内部职责和待接入边界

| 层 | 本专项需要实现的内容 | 不得侵入的职责 |
| --- | --- | --- |
| Physics | 继续提供唯一的模型、source、measurement、power counting、pole 与 regulator 声明。 | 不声明机器、后端路径和预存物理答案。 |
| IR | 表达完整积分语义、当前表示、必要贡献身份和变换条件。 | 不把状态 head、ID、缓存文件或服务器句柄当作正确性证书。 |
| Mathematics | 完整积分提取、结构等价、广义权重导数、参数化、分布与解析求解连接。 | 不按物理案例选择答案；不重新编写成熟重型外部算法。 |
| Backends | 每个数学工具的保真输入／输出映射、外部程序调用、错误传播和资源生命周期。 | 不推断 EFT 物理、不负责最终物理成功判定。 |
| Calculation | 从当前请求组织贡献、选择合法数学任务、组织主积分和边界求解、减除与结果闭合。 | 不把生产编排转移到 Example，也不把 SSH 和机器路径混入物理规则。 |
| Presentation／交互配置 | 本地或远程结果摘要、明确失败、会话与目标机器可见性。 | 显示不能触发隐式求值、联网、旧结果读取或后端安装。 |

远程执行优先复用 §3.1 已固定的 Wolfram `RemoteEvaluate`／`KernelConfiguration` 通信能力，不创造第二套通用远程求值框架，也不把按需的 Front End Remote Machine 模式混入生产默认路径。确实需要的资源准入、受控任务启动和取消逻辑应小而明确，并与数学选择分离。以上是职责，不预先保证任何拟议公共 API 已存在。

## 7. 完整积分流水线

### 7.1 从当前声明生成，不能以旧对象为答案

生产请求至少明确物理对象、`LoopOrder`、模型／source、measurement、所需 regulator 展开阶、一般参数的成立域，以及是否需要重整化。未明确的物理要求保留为待确定输入，不通过选择一个方便特例替代。

源码锚点包括 `Examples/OPMC/QuarkDGLAPProblem.wl`、`QuarkDGLAPDetector.wl`、`Kernel/Physics/Measurements/LightRay.wl`、`Kernel/Physics/SCETII/Model.wl` 与 `RapidityRegulator.wl`。OPMC 只是首个具体请求来源，不能成为通用层的默认物理。

当前可从相空间或区域贡献构造完整待求值积分任务、比较已支持的完整积分等价性，并生成当前已实现变换的证据与后端输入资格；具体当前接口以 [ARCHITECTURE.md](ARCHITECTURE.md) 为准。后续 C2 的表示转换、C3 的后端归约和 C4 的主积分／边界求值都必须基于本次当前输入推进。endpoint continuation 只通过当前 `Mathematics/Distributions` + `Reduction/EndpointDistributions.wl` 链执行，不再保留模型目录中的旧 endpoint 实现。

### 7.2 变换证据的输入边界

当前 `IntegralTaskIR`、`CompareIntegralTasks`、`TransformEvidenceIR`、coefficient-domain 与 backend-input qualification 的字段和证明范围以 [ARCHITECTURE.md](ARCHITECTURE.md) 为准，不在本计划复制已完成 schema。C2–C4 只能从这些当前对象继续：`Undetermined` 不能当作 equivalent，`Unqualified` transform 不能当作已完成转换，`Ineligible` coefficient 也不能送入有限域／有理重建后端。C2 必须真正产生目标数学表示及其证据，不能只新建一个 `Qualified` 状态标签。

任何新增**表示转换**只要把当前任务改写为另一数学表示——无论目标是外部后端输入、IBP family，还是 Fourier／Hankel／参数积分等直接解析表示——都必须按该转换实际涉及的义务明确证明 substitution、Jacobian、domain、orientation、branch 与 boundary-term 条件；不适用的义务也须由对应 evidence 明确标成 `NotApplicable`／等价语义，而不能直接省略。已有 `IncludedInExpression` 的 measure、support、regulator 和 transform witness 不得在新表示中无条件重复相乘。

### 7.3 保留适合不同算法的当前表示

不把所有贡献强制先消去所有 on-shell 变量，再送入归约器。对同一当前积分按需要保留适合 cut／动量积分族的表示，以及适合坐标／参数积分的表示，并记录合法变换关系。它们是当前计算中的数学表示，不是磁盘上的新旧缓存。

```text
当前声明与请求
   ↓
当前贡献、必要区域及 overlap 的数学对象
   ↓
保真提取和结构化简
   ├─ IBP 路径：动量／cut／广义权重 → 合法 family → reduction
   │      ├─ master-free → 精确闭合的 reduction 表达式
   │      └─ 非空 masters → 解析 masters／微分系统／精确 boundary
   │             ├─ HyperFORM：适用超对数积分
   │             ├─ Libra／PolyLogTools：适用微分系统及特殊函数
   │             ├─ MBConicHulls：适用 MB／超几何解析分支
   │             └─ 实际需要且适用的更广解析算法
   └─ 直接解析路径：坐标／参数表示 → 已证明适用的 Fourier、Hankel、Euler 或其他精确降维
          └─ 只对仍未求值的残余积分／边界子问题继续选解析算法
   ↓
各路径所需的精确分支／延拓、boundary 与符号阶数闭合
   ↓
按处方组织必要贡献组合、端点和 regulator 操作
   ↓
仅按 TargetStage 加入所需 overlap／反项／归一化／重整化
   ↓
最终解析结果；独立数值校验不回流生产路径
```

这张图规定**依赖关系而不是统一算法顺序**。直接解析已经合法闭合的贡献不要求为了形式统一再制造 IBP master；IBP 路径也不能因为 reduction 成功就跳过非空 master／boundary。具体变换是否合法、贡献在哪个阶段组合，以及某个 endpoint／regulator 操作是否需要执行，始终由当前数学结构、request 和处方共同决定。

### 7.4 cut、Fourier 与一般符号指数的适配

Reverse unitarity 转换不能丢失正能量条件。cut 传播子、普通 propagator、测量 delta 及其导数需分别表示；积分分部产生的边界项必须被证明消失或显式纳入，不能因外部包默认忽略而删除。

当前 detector 含一般 `J_L` 和形如 `exp(i b.p/z)` 的权重。对可写成 `W = z^lambda Product[L_r^(-alpha_r)] exp(i Phi)` 的光滑部分，可由其对数导数构造广义 IBP。Blade 的广义权重接口可承接 Fourier 因子，但实际 adapter 必须从源 Gram 证明五项标量积坐标构成恰满秩基底；额外 denominator 须先完成保处方的精确分解与全核重构，不能将冗余因子当成独立坐标。`ExtraIntDerivDen` 中各导数必须在该基底上闭合为有限 Laurent 多项式，同时保留 cut／support 的分布导数及边界证据。后端能力本身不证明当前 source 已合格；所得归约仍须处理实际剩余 masters／边界，不能当作积分解析结果。[A2]

将指数写成整数移位与符号偏移的明确组合。整数部分为零，不表示含 `alpha` 或 `J_L` 的因子消失；不能直接套用普通 sector 零判据。Kira 的符号指数能力只在所需指标上启用，并核对其当前接口约束。[A4]

有限个整数 `J_L` 的结果或递推关系不能自动确定一般复 `J_L` 的解析延拓。需要保留原积分给出的域、增长条件和边界信息，不能以多算几个矩替代一般参数答案。

### 7.5 多圈性能优先作用于整体目标

先按完整积分结构组族，批量生成和归约请求所需积分，不逐图重复求解相同数学任务。保留原贡献与系数的可追溯对应。

若 `I_i = Sum[R_ij M_j]`，最终量只需要某些 `C_j = Sum[c_i R_ij]`，则在数学和算法允许时，优先重建所需 `C_j` 或微分方程矩阵，而不是先展开整张巨大归约表。FiniteFlow 计算图适合承载这样的精确代数任务；不能把任意超越函数前因子混入有理重建域。[A3]

族合并、系数组合和抵消只能在处方及物理组合时机相容时进行。公共子表达式与当前任务内复用是优化，不是跨运行答案缓存。

### 7.6 主积分、边界与结果必须共同求解

归约时同时考虑主积分基底的解析可解性、微分系统复杂度、伪极点和边界难度，不只优化索引顺序。计算微分方程后，用适用的精确特殊点、渐近区域或参数积分确定全部所需边界常数。[A7]

HyperFORM 的函数类别、MB 级数的收敛域和解析延拓必须随结果携带。当前 source 到带明确轮廓及定义域的合法 Gamma-product MB 核的转换尚未实现，不能直接把 Fourier／相空间原核交给 MBConicHulls；只补所选后端需要的保真转换，不恢复自建通用参数积分器。一般 `alpha`／`J_L` 不保证存在单纯的 epsilon-form；不能先置零这些参数来获得方便形式。[A6][A7][A9]

超出普通多重多对数时，继续匹配适当解析函数空间。真正求出的椭圆或其他特殊函数表示可以接受，但须明确曲线／周期、积分核、基点、路径和精确常数等必要定义；为未求值 master 改名不算求值。[A10]

### 7.7 分布、regulator 和物理组合

端点分布按作用域及对测试函数的作用定义。含 `1/z` Fourier 相位时，先分析完整核的局部行为，不能未经证明按光滑测试函数直接做 plus 展开。应比较合法的积分次序与变换，而不是固定“角积分→rapidity→径向”。

当前 Becher–Bell prescription 声明 analytic regulator 先于 dimensional regulator；按实际需要执行有序极限，不能混用 eta 方案结果、令 `alpha = c epsilon` 替代顺序，或要求每个孤立 sector 先满足最终量的抵消。

当前显式 pipeline 尚未把各类终端求值接到请求闭合。按实际源输入补齐时须区分：literal zero 只对已合法定义的完整积分对象使用线性性；scaling zero 必须保留可重建的完整源证书、spectator 义务与 meromorphic 条件；空积分变量任务仍须排除未解析 subintegral、残余约束及未定义的 support／分布操作。§0.1 的有限源零证明已经包含原处方的独立原子恒等式与完整 task 重建，但其公有证据准入和终端接续仍未实现，不能外推到未经同样证明的新输入。`ValidateIntegralTaskIR` 的结构检查、零表达式或空变量列表均不能单独充当终端数学准入，不用零乘未定义对象或未知约分补齐结果。

现有 `CompleteScalarEndpointIntegralRegulators` 只消费其 scalar-endpoint 求值对象，其他合法终端结果的 ordered limits 接续尚未实现。须从原请求逐项核对次序、中心及展开阶数，保存每步证据和失败；零的恒等展开也须属于源定义允许的同一 meromorphic family。只有全部请求阶段完成才清空 `RemainingLimits`，并保留定义域、处方及其他展开义务；该字段为空不表示极点抵消或普通极限有限。根据最终所需阶数及外部系数极点反推展开深度，不支持的解析函数或分布明确保留未完成状态。

组装来源集合已核对，剩余请求来源工作是以当前完整 cuts／realizations 生成关系为准，逐一匹配经验证终端对象的原 source identity；合法零计入覆盖，重复、失败、未尝试及集合生成不完整均保留，不能过滤后报完整。只有源请求、目标阶段和解析条件相容时才能组合。当前 Born 的有限归一化范围见 §0.1；源权重、measure 与已声明归一化只计一次，不自动增加除 Born 操作。按 `TargetStage` 完成必要的 integrated overlap/zero-bin、counterterms 和归一化后再判断请求闭合，不把这些操作强加给 `Bare` 请求。

## 8. 服务器资源：WL kernels 与原生线程分别计费

### 8.1 统一预算

每个请求在启动前取得明确预算：CPU 集合／核数、内存上限、Wolfram 主内核及子内核额度、外部进程数、每进程线程数、墙钟限制，以及获准使用的通信／scratch 容量。Windows 和 Mac 的请求共享服务器总预算，不各自认为整机都空闲。

对同时运行的任务，至少满足：

```text
所有主控、子内核和外部程序的实际并行 CPU 需求 ≤ 本次可分配 CPU
所有任务的内存预算与安全余量之和 ≤ 可分配内存
所有任务实际 Wolfram 主内核／子内核数 ≤ 各自可用许可额度
所有获准 scratch 需求之和 ≤ 对应获准容量
```

外层任务并行和内层库线程只能由一个明确的预算所有者协调。不能 `LaunchKernels[C]` 后，让每个 worker 再以 C 线程启动 TFORM 或 OpenMP 库。BLAS／OpenMP 环境变量、FORM 线程选项和包自有并行设置按实际工具分别控制，不假定一个环境变量能约束所有程序。

单个内存密集归约可独占较大份额；许多独立且较小的精确任务可分组并行。是否启用 SMT、NUMA 绑定或特定线程数由本机测量决定，不在未知硬件上硬写“每核一个 Mathematica”。

### 8.2 数据局部性

模型编译、大表达式、积分族、方程系统、重建和主积分求解尽量留在 Linux 同一当前任务中。桌面传物理输入和明确覆盖值，接收精简诊断及所请求的符号结果。禁止按采样点跨网络往返、默认传回完整归约数据库，或为显示一个摘要把全部中间对象拉到桌面。

最终表达式很大时可分块传输或按用户授权导出最终结果，但不能把“返回一个服务器 handle”冒充交付。未授权保存时，默认结果保留在当前会话而非写进 Notebook 或共享盘。

### 8.3 性能评估的实际对象

比较同一当前输入、同一函数域与 regulator 阶数下的完整解析闭合成本：生成／映射、方程构造、消元、采样、重建、主积分与边界求解、传输、峰值内存和获准 scratch。后端论文中的倍数不直接写成 EFTrix 加速指标。

程序测量和独立数学／物理验收分开。有限域随机检验可筛查错误，但不能改称确定性符号证明；需要精确恒等式检查或有充分次数界的验证时，应真正完成。

## 9. 源码、路径与会话一致性

### 9.1 当前源码部署而非科研快照同步

Windows、Mac、AlmaLinux 必须使用同一当前接口和经确认的代码内容，但要区分**正式部署源码根**和**本次执行源码根**。正式部署目录为 `$HOME/src/EFTrix`，只承载正式发布后的当前源码，不混入第三方软件、构建树、任务 scratch 或旧结果。当前阻塞正式覆盖的是**现有项目路径上的文件内容差异尚未归属**：路径集合审计没有发现只存在于远端的额外项目路径，但有 21 个远端文件 blob 不存在于 Windows 本地 Git 对象库。本次执行源码根由任务显式指定并核对内容；在这一内容差异解决并正式发布前，当前 Windows→AlmaLinux 的开发与验收任务统一使用隔离 staged 根。提交请求时核对实际源码内容、源码根和必要依赖版本；只看同一个项目名称或相同 Git 分支不够。

本地存在未提交修改而 AlmaLinux 正式目录未收到时，不能静默用服务器旧代码计算。经授权正式发布当前源码、使用经核对的 staged 根，或明确拒绝不一致请求。无论选择哪种方式，控制 kernel 和后端启动的所有子进程都必须使用同一个本次源码根。源码部署、构建依赖锁定与保存科研中间态不同，但前者也不得覆盖其他客户端未提交的修改。

不用“同步整个 Notebook 输出、WXF、catalog、dump”解决会话差异。运行时只接受当前输入，不读取旧结果作为正确性基准。

### 9.2 路径按执行位置解析

远程内核的 `Get` 和外部命令看到的是 AlmaLinux 文件系统，不是桌面文件系统。禁止将 `D:\Fun\AI\Projects\EFTrix`、Mac Notebook 路径或 `NotebookDirectory[]` 的客户端位置直接作为远端工作目录。服务器端逻辑根中，`EFTIX_SOFTWARE_ROOT=$HOME/opt/eftrix` 是固定软件根；`EFTIX_SOURCE_ROOT` 是**本次执行源码根**，正式发布后通常为 `$HOME/src/EFTrix`，正式发布前的 staged 开发／验收则必须指向当前任务核对的 staged 目录；任务通信与 scratch 只通过本次会话解析出的 `EFTIX_TASK_ROOT` 使用。

Windows、Mac 与 AlmaLinux 各自只在机器配置层解析这些逻辑根；通用数学代码不得包含三端绝对路径。所有路径必须在实际执行机器上核验，不假定存在 SMB/NFS 挂载，也不通过共享盘偷渡旧 Notebook 输出或科研中间态。

现有 Windows QGRAF 3.6 路径继续用于 Windows 的明确执行配置，并且可作为桌面端生成当前 `IntegralTaskIR` 后提交 AlmaLinux 重型后端的上游入口。AlmaLinux 当前能发现的 `$HOME/temp/opt/herwig/bin/qgraf` 经二进制字符串核对为 **QGRAF 3.4.2**，不得伪装成 `QGRAFBackend["3.6", ...]` 的原生 3.6 执行证明；若要让服务器从原始图生成开始独立承担完整链，仍须把真正的 Linux QGRAF 3.6 锁定到 `$HOME/opt/eftrix/prefix/qgraf/<revision>`（或该固定根下等价目录）并通过 EFTrix 会话环境暴露。不得在 AlmaLinux 调用 `qgraf.exe`，也不因引入 FORM 而改用另一图生成算法冒充现有链等价。

### 9.3 无头执行与显示分离

服务端数学代码不能依赖 `NotebookEvaluate`、交互对话框、服务器浏览器或 GUI-only 初始化。采用内核可加载的代码入口；包示例 Notebook 不作为生产输入。

默认生产路径是 §3.1 的无头任务 kernel，不依赖本地 Front End 与远端 kernel 保持持续连接，也不要求 AlmaLinux 安装或运行图形桌面。只有用户明确启动 §3.2 时才讨论 Front End Remote Machine 连接；无论哪种模式，显示或结果排版都不能成为代数求值前提。

## 10. 通信安全、数据生命周期与失败处理

### 10.1 连接和权限

使用经用户配置的 SSH 身份、主机指纹校验和最小权限账号；不在项目中存私钥、密码或访问 token，不为方便禁用主机校验。需要无交互连接时使用获准的 SSH agent／密钥方案。[W2][W4]

不能假定“经 SSH 启动了进程”就证明全部 WSTP 数据流都已加密和可达；实际核验隧道、连接方向和防火墙行为。禁止将 WSTP／任意 WL 求值端口裸露公网。既有 VPN 或 SSH 隧道可复用，新增端口和服务另行授权。

### 10.2 四类数据必须分开

| 类别 | 默认处理 |
| --- | --- |
| 软件源码、二进制、静态机器配置 | 经部署授权保留；不含科研结果或秘密。 |
| 当前任务确需的外部工具通信文件 | 获授权后使用独占一次性目录；成功、失败、中止后清理本次文件。 |
| 排序溢写、方程数据库、日志、checkpoint、断线后状态 | 逐项核对用途、位置、容量、保存期限及授权；不能以“临时”之名默认启用。 |
| 用户请求的最终解析结果／文档 | 按明确输出请求保存；保存不自动授权跨运行复用为答案。 |

FORM、Kira 和 NeatIBP 等路径可能需要文件通信或更大的工作数据；不可声称整个工具链默认纯内存。FORM 官方文档讨论了排序临时文件。[A1] `tmpfs` 仍是文件存储，并可能受交换空间影响，不能自动当作没有保存行为。资源不足时报告所需授权，不隐式溢写、不恢复旧 job、不静默变数值。

第三方软件内置缓存、自动恢复、库查询、云端调用、日志和环境配置写入都要逐项审查。官方示例的便利默认值不是本项目许可；数学积分表或恒等式也必须按其实际数学角色和条件审查，不允许按具体图／过程检索结果绕过求值。

### 10.3 中止、断线和跨工作站切换

第一版默认采用与当前客户端绑定的同步会话，不承诺断线后继续运行或换台电脑自动续算。断线后可能存在的孤儿 kernel／外部进程属于需核实和清理的资源，不是已实现的恢复能力。

取消请求须传达到本任务的 WL kernel、子内核和外部进程组；等待退出并释放配额。不得使用无范围的 `killall`，也不得清理其他会话的目录。客户端的 `$Aborted` 不能直接当作外部程序已终止。

如果后续明确需要“Windows 提交、关机后 Mac 接管”，则单独实施受控的 detached job 模式：明确用户授权的远端驻留范围、所有者、单写者、有效期、状态查询、取消、最终结果交付和清理。进程内存驻留也属于远端保留，不自动豁免授权；服务器重启后的恢复更需要独立的持久化授权与验证。

不得以 `RemoteEvaluate` 重复调用或 WSTPServer 池的存在声称已经完成上述能力。[W3][W7]

### 10.4 必须保持可见的失败

连接失败、许可不足、源码不一致、依赖缺失、映射不支持、未闭合约束、IBP 边界未定、重建未验证、主积分未解、边界常数未定、分支条件未决、资源耗尽及清理失败均须向调用者返回明确原因。若计算／解析失败之后清理也失败，返回对象必须同时保留**原始失败**和**清理失败／未清理路径**；不能因为清理失败覆盖原始错误，也不能因为已有原始错误丢弃清理失败。后续新增或修改的外部后端同样必须满足这一生命周期契约。

未定义表达式、`Failure`、条件尚未满足和贡献缺失不能被过滤成成功列表；工具退出码、数学结果状态与资源清理状态分开判断。不为失败自动安装软件、改用旧输出、缩小参数范围或回退数值路径。

## 11. 实施工作包与验收门槛

以下均为**当前未完成工作包**，可能是尚未实现、已实现但待整改、或已实现但待原生／物理验收；不应把表中每一项理解成从零实现。可以在独立前提具备后并行推进，但不能把后端成功折算为物理量完成。

| 工作包 | 依赖与具体工作 | 完成门槛 |
| --- | --- | --- |
| C0（非阻塞）：Mac 客户端核对 | 在 Mac 可访问时核验 Mathematica 具体版本、`$SystemID`、当前源码位置、SSH alias `AlmaLinux` 与该客户端的许可/连接行为。 | 只约束 Mac 客户端自身；不得阻塞当前 Windows→AlmaLinux 的 C2/C3/C4。 |
| C1（非阻塞）：Mac 远程执行核对 | Mac 可访问时按 §3.1 的同一契约核验 SSH host-key、本次源码根显式加载、独立 kernel 生命周期、惰性结果接收、失败与清理。除非用户明确要求持续 Notebook 远端状态，否则不启动 §3.2。 | Mac 获得与 Windows 相同的粗粒度远程任务语义；本地已有同名 Global` 赋值不得改变惰性接收的远程数学对象，不修改全局 shell／`init.m`。 |
| C2：剩余真实任务到合法后续数学表示 | 冻结二圈请求的完整组装来源范围见 §0.1；当前按 fresh 实际源补齐后端资格与 adapter，整图分类只组织覆盖报告，不按 VV／RV／RR 字符串选择算法。full-virtual tasks 按可证明完整积分等价性／projection 恒等式去重并分别送入 fresh NeatIBP／Kira；real-emission／phase-space tasks 只补充目标第三方后端实际需要的保真表示、资格与 adapter。`CoupledTransverseRepresentationIR` 是可复用的后端无关表示证据，不是要求 EFTrix 自己继续完成 Gaussian／Schwinger／Feynman 参数积分。declared-subintegral spectator、mixed virtual／phase-space、张量角、更强 endpoint 等新结构按实际后端需求补足证明，确有必要时才实现 reverse unitarity。 | 每个新进入后端的实际任务都从当前完整输入真正构造目标数学对象并给出可验证的 substitution／domain／pole／boundary 等证据；一个已验收 master-free family 或一个三粒子 cut 不能替代其余真实 source/request 覆盖，也不能把 unresolved subintegral、未证明等价的 family 或另一个 loop 无条件合并／当 spectator。 |
| C3：按实际 family 扩展高性能归约 | 基础 direct Kira 与 NeatIBP→Kira 路线不再重复建设。只有新的合法 IBP family 暴露当前 scope／资源边界时才扩展，例如符号指标、spanning-cut 规模化、更多并行／内存策略或其他后端。FORM／Blade adapter 是否可在某个新任务中使用，以 [ARCHITECTURE.md](ARCHITECTURE.md) 的当前接口边界和 §13 的本次执行前置核验为准，不把“fresh 原生复验”计作新算法实现。 | 每项新增归约 scope 都以真实 family 的资格、作业生成、实际求解和 exact parser 验收为门槛；资源预算、unsupported 输入、失败和清理生命周期继续可验证。归约性能扩展不能替代 C2 表示转换或 C4/C5 的解析闭合。 |
| C4：主积分与边界解析链 | 对实际 **IBP reduction family** 先区分 master-free 与非空-master。只有确有 masters 时才继续求解 Euler scope 外的 loop eikonal／linear-denominator 或 general-polynomial masters、精确 boundary 和必要分支，并与 C2/C3 联合选择基底和函数空间；这里不重复 ARCHITECTURE §6.15 已处理的 `t=r^2` radial rational/Hankel 子积分。需要时接入 HyperFORM、Libra／PolyLogTools、MBConicHulls／TOPCOM 或更广函数空间。 | 当前请求所需的所有非空 masters 与全部边界得到解析结果、定义域和分支条件；master-free family 精确闭合且不得伪造 master／boundary；不留下未求值积分、未定常数或浮点生产初值。 |
| C5：分布、regulator 和贡献闭合 | 现有 scalar-endpoint 解析与 ordered expansion 的有限范围见 ARCHITECTURE §6.17／§6.17a，不重复建设。当前未完成项是按 §7.7 接入合法 source-zero 的可重建证据、核验 scaling 证书的 spectator／分布义务及空变量终端的数学准入，接续声明 ordered limits，并把经验证终端结果与完整源集合逐一对应后组合；依实际结构推进，不预建通用请求框架。源归一化及任何未来 `Subtracted`／`Renormalized` 操作均按原请求处理，不重复 §0.1 的当前 Born 局部验收；更高阶 regulator、多个 Bessel 或更强 endpoint Taylor subtraction 仍先回到 C2 扩展。 | 当前生成的每个合法 source identity 恰好覆盖一次，失败和未完成义务未被丢弃；得到与 `TargetStage` 一致的**完整贡献组合**解析对象，保留定义域、分支，完成请求展开及必要物理检验。来源计数或局部解析成功均不等于请求闭合，不把更高阶段工作强加给较低阶段请求。 |
| C6：首个多圈端到端与资源验收 | 基于已固定且完成 Bare 阶段验收的 OPMC 二圈请求，保持原 `LoopOrder`、`TargetStage`、一般参数及其域、regulator 展开深度、renormalization（若需要）和独立物理验收依据；从当前声明重建后续积分所需输入，补齐实际暴露的数学表示、求值及终端对应缺口。 | 在 Windows→AlmaLinux 当前主路径上完成该请求的解析闭合、资源与清理验收，程序与物理结论分开报告。Mac 一致性属于 C0/C1 的客户端并行验收，不因 Mac 暂不可用而阻塞 C6；若用户将 Mac 明确纳入该次交付范围，再要求同一输入结果相容。 |
| C7：按实际需要的接管与扩展 | 仅在明确需求和授权下实施 detached job、WSTPServer 池、更广函数类或额外计算节点。 | 所声明范围的接管、恢复、授权和数学能力真实可用；不扩大成任意高圈保证。 |

Mac 的 C0／C1 只约束 Mac 客户端自身，不是当前主线阻塞条件。**当前主线是冻结二圈请求的实际 C2 adapter／evidence、第三方后端 fresh 求值和 C5 源域／终端闭合；组装层来源覆盖不再作为未完成项，只在实际返回非空 masters 时推进 C4。** 当前多圈 full-virtual scalarization/family closure、单 transverse normalizer、保留 power／pole 的 scalarization、§6.13a coupled scalar/quadratic representation、§6.15 `t=r^2` 径向有理正规形／Hankel-Bessel，以及 §6.17 endpoint-local order-0 双端点／mirrored-Bessel continuation 都是可复用能力，不再列作当前待建积分算法。C3 只在新合法 family 暴露现有归约 scope 之外的需求时继续。Kira／FireFly 继续使用 §0.2 的锁定安装，不重复部署；其他第三方后端按实际任务函数类选择并 fresh 核验。

C6 的二圈只是首个验收里程碑，不是实现中按圈数返回答案的分支。若固定请求所需的源展开、cut、相空间或区域能力尚不足，按实际缺口补齐，不用减少贡献覆盖、改变 TargetStage 或选择更简单外态绕过。Gamma/Beta/Fourier/Hankel 等直接解析规则可以作为合法降维或边界组件，但不能用于跳过 C2 的表示转换证明，也不能替代该请求实际需要的后端归约、非空 master／boundary 求解或 C5 贡献闭合；若某条贡献在直接解析路径中已经合法闭合，则不要求为了形式统一再送入外部后端。

## 12. 专项交付检查

| 检查类别 | 必须验证的内容 |
| --- | --- |
| 三机行为 | 两端正确选择本地／远端；Linux 原生库只在 Linux 加载；控制 kernel 与子进程使用同一个本次源码根；远程结果先惰性接收且不受客户端已有 Global` 定义改写；客户端切换不偷搬或偷复用状态。 |
| 资源与权限 | 双客户端总配额、包内额外 kernels、外部线程预算、内存与获准 scratch；取消／断线／退出后清理边界。 |
| 数学 | 测度唯一计入、支持域和 cut 保真、合法 IBP、精确重建、主积分方程及精确边界、分支与有序展开。 |
| 物理 | 完整贡献、必要 overlap、端点分布的测试函数作用、所请求范围内的极点／RG／其他独立物理恒等式。 |
| 最终输出 | 返回解析表达式或有明确定义的分布／特殊函数；无未求值 master、未解积分、必需反项缺失或未解决条件。 |
| 数值隔离 | 数值校验通道不产生生产系数或边界；关闭数值工具不改变符号路径的数学定义。 |

程序检查、转换测试、资源故障注入和性能测量优先在当前内存或获准的一次性任务中完成；结束后按 AGENT 清理，不为本专项建立永久 debug／golden／regression 产物。可长期保留的 Example 检验必须具有独立物理依据。

## 13. 已固定配置与仍需真实核验的运行事实

AlmaLinux、SSH alias `AlmaLinux`、用户已配置密钥认证、服务器 Wolfram Engine 15.0.0，以及 `$HOME/src/EFTrix`、`$HOME/opt/eftrix/{sources,build,prefix,wolfram,env}` 与 `$HOME/var/eftrix/tasks` 已真实建立，不再反复列作架构未知项。真实运行仍必须核验下列会变化或尚未确认的事实。

| 项目 | 必须取得的事实 |
| --- | --- |
| SSH 运行状态 | 使用 alias `AlmaLinux` 的当前网络可达性、已验证主机指纹、必要的 VPN／路由／跳板状态和执行权限；不得以禁用 host-key 检查解决连接问题。 |
| 资源预算 | 根据实际任务确定 16 vCPU／46 GiB 内存如何在 WL kernels、原生线程和安全余量之间分配；`open files` soft limit 当前为 1024、hard limit 为 524288，后续只在明确会话中按后端需求提高。 |
| Wolfram | Mac 的准确版本／`$SystemID` 及其 §3.1 远程任务行为。只有未来用户明确要求 §3.2 的连续 Notebook 远端状态时，才单独核验 Front End Remote Machine 的连接、并发和许可；这些 Mac 项不作为当前 Windows→AlmaLinux 主线的前置条件。 |
| 项目部署 | Mac 当前源码位置仍待该设备可访问时核验。AlmaLinux `$HOME/src/EFTrix` 无 Git metadata；路径集合审计没有发现只存在于远端的额外项目路径，但当前仍有 21 个远端文件 blob 不存在于 Windows 本地 Git 对象库。正式发布当前源码前必须解决这些**现有路径上的内容差异**来源／归属，或采用明确的非破坏发布方式；在此之前，Windows→AlmaLinux 开发／验收任务使用隔离 staged 工作树，并把该目录作为本次 `EFTIX_SOURCE_ROOT` 传给控制 kernel 和全部需要加载 EFTrix 的子进程。 |
| 软件栈 | Kira 3.1／FireFly 的静态安装锁定见 §0.2；当前 FORM、Blade、Kira 与 NeatIBP 等 adapter 的已实现接口和数学 scope 以 [ARCHITECTURE.md](ARCHITECTURE.md) 为准，不把它们重新列作待安装／待实现项。**当某个后端下一次被实际任务选中时**，仍须用该任务已核对的 `EFTIX_SOURCE_ROOT`、当前二进制／依赖和真实 native 执行做 fresh 运行核验；这项核验确认“本次环境可执行当前接口”，不等于重建 adapter，也不能用旧原生验收替代。新软件版本、ABI、许可、文件通信和并行行为只在 C3/C4 的实际需求暴露时再核对。 |
| 物理请求 | 当前多圈主线已冻结为 OPMC `CurrentSoft`、`LoopOrder -> 2`、`TargetStage -> "Bare"`、一般复 `J_L`、Becher–Bell `Analytic -> Dimensional` 两个零阶有序 regulator limits、`Renormalization -> None`、`MatrixElement/ImpactParameterSpace`。后续修复和继续验收必须从同一请求 fresh 构造；不得为绕过 algebra、phase-space 或后端缺口改变这些输入。独立物理验收依据仍按本计划物理章节执行，不能由固定请求本身替代。 |
| 数据授权 | 各后端实际需要的排序溢写／方程文件容量、诊断留存、最终解析表达式保存位置；是否真正需要断线后驻留和跨端接管。任务 scratch 基目录已固定为 `$HOME/var/eftrix/tasks`，但每次内容仍按当前任务授权与清理规则处理。 |

默认结论不变：**Windows 与 Mac 保留 Mathematica 交互，AlmaLinux 高性能计算服务器集中执行重型符号算法；第三方计算栈统一放在 `$HOME/opt/eftrix`，正式发布后的项目源码根为 `$HOME/src/EFTrix`，正式发布前的 staged 开发／验收使用任务显式指定并核对的隔离源码根；任务 scratch 独立绑定。每次执行先核对本次源码根、运行事实和依赖，再按 C2–C5 的数学依赖推进解析闭合。**

## 14. 其他项目级未完成范围

本节保留原项目计划中未被多圈求值工作包覆盖的独立物理验收与请求驱动扩展。它们不是 C0–C7 的完成历史，也不能用计算后端成功替代。

### 14.1 相空间与 region／overlap 的独立物理验收

**状态：待物理验收。** 对请求实际涉及的贡献，独立核对相空间约束消元、Jacobian、支持域、region leading term 及 overlap 子集覆盖。表达式、测度、detector、rapidity 因子和积分域须在同一变换下保持一致；变量替换须有明确条件，不能仅靠换元后的外观相同认定两个物理区域等价。

验收须说明适用的 source、mode、约束、展开参数和次序。不能用某个极限为零、一个 cut 的成功返回或阶段标签证明全部 region／overlap 正确；未解决的约束保留为未完成条件。Integrated overlap、端点分布和最终贡献闭合仍由 C5 负责，两者不重复计为完成。

### 14.2 更广范围的独立物理验收

| 待验收范围 | 下一步工作 | 完成条件与启动范围 |
| --- | --- | --- |
| 一般运动学下的非阿贝尔 Ward 关系与 reference-vector independence | 对完整 pure-gluon 和 projected-quark multi-gluon 振幅、物理态求和建立符号或递归推导，统一 source、场表示、极化和 pole 条件。 | 优先取得结构性推导，而非机械增加随机点。结论只覆盖明确证明的运动学域、表示、颜色群和通道；不得以不同 projector 下的单个 atomic piece 相等替代完整物理组合。 |
| 更高重数与更复杂多真实胶子 cut | 在实际 coupling budget 需要时扩展 `m>4` contact 及相应 sequential emission、3g/4g 子流的联合验收，并检查所需颜色通道和多粒子 projector sum。 | 按实际请求启动；不把可实例化重数当成物理证明。采用有限点检查时，结论限于该范围，不改称任意重数或任意运动学证明。 |
| 一般多圈规范恒等式 | 针对所声明的 `LoopOrder` 和外态，组织完整 ghost-inclusive 贡献及所需反项，独立检验相应 Slavnov–Taylor 等关系。 | 不遗漏请求所需的规则与贡献；tree-level 或低圈结论不能替代更高圈验证，不要求每个单图独立满足完整和的恒等式。 |

模型、source、极化、处方或数学变换发生影响结果的修改时，只为受影响范围启动复验；不把已验收工作改名为常驻待办。

### 14.3 按需扩展的通用数学与模型范围

| 扩展方向 | 启动条件与要求 |
| --- | --- |
| 更广 IR 的质量维数与空间一致性 | 新的合法 IR 结构进入计算时，按其数学角色扩展局部量纲／空间检查；若需要任意 Bare 子对象的总维数证明，另行建立完整覆盖。未知结构不默认为无量纲，不能以对象 head 或状态字符串替代证明。 |
| 一般 active flavors／`n_f` | 显式声明 flavor 集合，并贯通 propagator、vertex、cut 的 flavor identity 与内部求和。仅修改 multiplicity 元数据或在过程答案上补一个 `n_f` 不构成实现；新增范围须有独立物理检验。 |
| Glauber-inclusive processes | 实际过程需要时，明确算符、matching、mode／overlap 和因子化适用条件，再接入通用计算；不能仅凭 Leading Power 或 decoupled-sector 声明排除 Glauber。 |
| 其他 EFT | 由对应 Physics 定义场、scaling、规则、源、处方及适用范围，复用通用数学层；不复制另一套按模型／圈数返回答案的计算器。 |

这些扩展不以本计划中的名称预先声明公共 API。是否新增入口、扩展现有算法或加强变换边界检查，由实际调用需求决定。

### 14.4 仍有效的理论来源定位

| 对应待办 | 来源 |
| --- | --- |
| Projected-collinear 多胶子、soft/collinear 与多圈规范范围 | Bauer–Fleming–Pirjol–Stewart, *An effective field theory for collinear and soft gluons: heavy to light decays*, arXiv `hep-ph/0011336v3`；Bauer–Pirjol–Stewart, *Soft-Collinear Factorization in Effective Field Theory*, arXiv `hep-ph/0109045v2`。复用时区分文献 soft/usoft 与当前 SCET-II 模式。 |
| Rapidity 积分与极限处方 | Becher–Bell, *Analytic Regularization in Soft-Collinear Effective Theory*, arXiv `1112.3907`。具体 cut 授权仍来自当前模型声明。 |
| 多胶子物理态求和的一般性检验 | Kachelrieß–Malmquist, *Using Covariant Polarisation Sums in QCD*, arXiv `2107.07187v2`。区分内部 ghost 与外部物理态，不能无条件混用协变和与物理 projector。 |
| Glauber 扩展 | Rothstein–Stewart, *An Effective Field Theory for Forward Scattering and Factorization Violation*, arXiv `1601.04695`。 |
| OPMC 最终量与归一化约定 | 仓库外手稿 `D:\Fun\AI\Projects\OPMC\OPMC_Research.tex`；以 `eq:current-composite-operator-definition`、`eq:number-regulated-joint-matrix-element` 定位物理对象。需独立核对当前手稿及其 regulator convention，不把其 eta-regulator 结果直接作为 Becher–Bell 下的积分答案。 |

## 15. 官方技术与算法来源

以下用于核对实现与约束，不供生产运行读取并选择答案。包仓库与作者论文支持的是各自声明的能力，不证明 EFTrix 已完成对应适配或物理计算。

### Wolfram 与远程执行

- **[W1]** Wolfram Documentation, [Connect to a Remote Kernel](https://reference.wolfram.com/language/howto/ConnectToARemoteKernel.html)：本地 Front End 与远端 kernel 的配置和分工。
- **[W2]** Wolfram Documentation, [RemoteEvaluate](https://reference.wolfram.com/language/ref/RemoteEvaluate.html)：SSH／WSTP 调用、定义传输选项与支持的目标形式。
- **[W3]** Wolfram Documentation, [KernelConfiguration](https://reference.wolfram.com/language/ref/KernelConfiguration.html)，尤其 Properties & Relations：配置不代表持久连接，每次 RemoteEvaluate 的内核生命周期。
- **[W4]** Wolfram Documentation, [Configuring Kernels for Parallel Computing](https://reference.wolfram.com/language/tutorial/ParallelKernelConfiguration.html)：SSH 子内核、Windows SSH 要求及远程可执行程序配置。
- **[W5]** Wolfram Support, [When do I need a Mathematica Core Extension license?](https://support.wolfram.com/27860)：controlling kernel 与 subkernel 的许可区分；文中示例额度不用于推定用户额度。
- **[W6]** Wolfram, [FAQ for Wolfram Engine](https://www.wolfram.com/engine/faq/)：具体 Engine 用途及许可边界；最终以用户实际授权为准。
- **[W7]** Wolfram, [WSTPServer](https://www.wolfram.com/wstpserver/)：内核连接与池管理；不作为自动会话持久化或额外许可的依据。

### 代数、归约与解析求值

- **[A1]** Davies et al., [FORM Version 5.0, arXiv:2601.19982](https://arxiv.org/abs/2601.19982)；[官方仓库](https://github.com/form-dev/form)：FLINT 接口、TFORM、临时排序与平台弃用说明。
- **[A2]** Guan et al., [Blade, arXiv:2405.14621](https://arxiv.org/abs/2405.14621)；[当前作者仓库](https://gitee.com/multiloop-pku/blade)：分块三角归约、一般 integrands 与算法边界；旧 GitLab 仓库已由其 README 标为不再支持。
- **[A3]** Peraro, [FiniteFlow, arXiv:1905.08019](https://arxiv.org/abs/1905.08019)；[官方仓库](https://github.com/peraro/finiteflow)：精确有限域／有理重建、计算图、C++ 与 Mathematica 接口和平台构建。
- **[A4]** [Kira 3, arXiv:2505.20197](https://arxiv.org/abs/2505.20197)；[官方仓库](https://gitlab.com/kira-pyred/kira)：seeding、方程选择、FireFly 与符号指数能力。
- **[A5]** Wu et al., [NeatIBP 1.1＋Kira, arXiv:2502.20778](https://arxiv.org/abs/2502.20778)；[官方仓库](https://github.com/yzhphy/NeatIBP)：Kira 接口、Singular／SpaSM 依赖、spanning cuts。
- **[A6]** Kardos, Moch, Schnetz, [HyperFORM, arXiv:2511.19992](https://arxiv.org/abs/2511.19992)；[作者仓库](https://github.com/adamkardos/HyperFORM)：有理函数乘超对数的符号积分。
- **[A7]** Lee, [Libra, arXiv:2012.00279](https://arxiv.org/abs/2012.00279)；[作者仓库](https://github.com/rnlg/Libra)：微分系统变换、解及边界渐近系数工具；Fermatica／Fermat 为可选加速路径。
- **[A8]** Duhr, Dulat, [PolyLogTools, arXiv:1904.07279](https://arxiv.org/abs/1904.07279)：多重多对数、symbol／coproduct 与相应参数积分算法；代码入口从论文核对。
- **[A9]** Banik, Friot, [Multiple Mellin-Barnes integrals with polygamma functions, arXiv:2512.19803](https://arxiv.org/abs/2512.19803)；[MBConicHulls 作者仓库](https://github.com/SumitBanikGit/MBConicHulls)：1.3 功能、MultivariateResidues 与 TOPCOM 依赖。
- **[A10]** Dlapa, Henn, Wagner, [Elliptic canonical differential equations, arXiv:2211.16357](https://arxiv.org/abs/2211.16357)；[INITIAL 作者仓库](https://github.com/UT-team/INITIAL)：适用椭圆系统及 FiniteFlow 依赖。
- **[A11]** [SubTropica／HyperFLINT 官方仓库](https://github.com/SubTropica/SubTropica)：独立数学引擎、支持平台及默认配置／结果库行为；本计划不直接采用其整体生产编排。
