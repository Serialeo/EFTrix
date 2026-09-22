# EFTrix — 当前未完成工作计划

## 0. 当前实施起点

开发基线只有 `/workspace/EFTrix` 当前 `main` 工作树，当前已提交恢复入口为本分支 Git `HEAD`（用 `git log -1` 确认具体提交）；提交身份不代表完整物理验收。新会话先检查 HEAD、未提交修改和 AGENTS/ARCHITECTURE，不从保存输出、其他 checkout 或旧运行恢复科研状态。

已提交 HEAD 包含 Bare／Integration 接口重组、紧凑最终对象与逐图 ledger、数学准入与求值分离、realization 结果收缩及统一请求队列；这些实现仍有待验收范围。当前源码还包含对独立 Reductions 模块目录、数学值／剩余积分／共同求和的作者接口与自动来源装配、受检规则简写及准入说明、方法元数据复用、请求上下文字段契约、按源／唯一作用准备的齐次上下文与局部分配证明、Fourier／radial／endpoint 中间表示准入、Bare 与 Integration 的精确键分组、任务交接与对象生命周期、请求模块职责、IBP 结果校验、运行时显式配置和端点证书的调整，以及生图／积分组装／约化／Bare 的独立产物交接、英文阶段报告和单请求总报告。仍需验收的执行和数据流范围包括：共享 backend 生命周期与 FORM 分块解析、realization 连续消费和动态队列、并发坐标准入、紧凑 evaluation 内容关联、IBP 内部增量累积，以及恒定字段和错误接口删除。当前接口采用 EFT 模型声明、矩阵元编译和显式 IntegralPipeline 命名；Calculation/Bare、Integration、Execution、IR、Diagnostics、Presentation 与各 backend 按实际职责分离。当前职责与接口见 ARCHITECTURE；此前版本的调度与表示曾用于 fresh EEC 一圈及完整二圈请求，FORM／TFORM 已做有限原生检查；0.2 所列当前准入、传输收缩和统一 source→integration 队列候选仍待新的真实请求验收，既往运行结论不覆盖这些后续修改。其余真实模型、多域及 IBP 原生后端仍待验收。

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

### 阶段产物交接的当前候选

独立费曼图绘制环节尚未实现：后续选择现成绘图工具，消费当前生图与 cut 产物及模型展示声明，明确图像产物与报告之间的交接。报告不得自行实现布局或传播线；当前保留结构表和阶段链接，不输出图示。

当前阶段接口与文件契约见 ARCHITECTURE，调用示例见 README。生图／组装仍需更广模型、cut scheme、大图集合及并行组装验收；约化仍需混合解析值／余项、真实完整双实组的跨内核继续计算与多 worker 验收。报告仍需更广张量／开放指标、特殊函数、自定义域／上下文，以及真实高阶余项测度的展示验收。新数学表示跨阶段交付前，须有自身的只读结构契约和完整人类数学记号；若引入上游尚未定义的参数、有效条件或分支，须声明对应的可读数学表达和展示位置，不恢复框架 BranchConventions 模板段落。

跨请求／多阶总报告、实际物理检验结果的报告接口，以及从当前余项进入积分族／IBP／主积分并回装 Bare 的条件性后继适配尚未实施。后续跨对象汇总须在构造边界核对实际物理输入与阶数，不能把现有仅基于名称身份的 ProblemSignature 当作内容一致性证明。当前单请求总报告只消费一个阶段对象和显式链接。阶段边界不扩展为全会话或多积分内部 checkpoint，程序检查不构成物理验收。

### 0.1 已实施候选的剩余验收（EEC 一圈及完整二圈已实测）

- EEC 以外真实输入的串并行在同一明确 IR 假设下的数学一致性；FORM/TFORM 更广外层并发与原生线程配置的组合；FORM 当前输出协议、Blade 最小通信表示、Kira 结构化结果接受及三个实际后端的创建、写入、执行、失败、中止和清理失败路径。不得使用内存门槛。
- fresh 多图请求的 realization 完整覆盖、分组完整性、独立任务并发及工作集；多域双实的共同角积分定义域、endpoint 相减、保留 pole 的精确零分支、完整 source coverage 和同次 ledger。`ExactSourceSumZero` 仅在共同数学准入后使用；仅移除处方才发生的抵消仍需独立分布/边界证明，非零 endpoint 数学族的 `power == -2` 限制保留。
- 实际需要的 native IBP 后端、family 分块/合并、跨代表元精确映射、reduction 与 master 解析结果回装。问题内容签名仅防止同 ID 不同输入混用，不能替代处方、target coverage、master closure、精确系数与解析域检查。
- 数据瘦身后真实 source/坐标/角积分/报表对象的存活期与 WSTP 载荷；不增加 payload 字节上限、持久缓存或内存溢写。局部调用计数/schema 缩减不能证明任意高圈输入的峰值内存已受控。
- 动态队列的真实多 worker context 安装／释放、失败时 cut／realization／source group 的可解释覆盖诊断，以及高负载 WSTP 中断、不可响应原生调用、worker 丢失与外部清理回包缺失的明确诊断。当前有限两 worker 消费队列和 Map 已完成局部检查，但并行 worker 失败清理未得到确认输出，仍须单独验收；cooperative 取消不等于 OS 硬截止，不关闭用户既有 kernels、不终止非本次进程。

resolver 共享、角像复用、已删除的无消费者矩阵通道、payload getter、紧凑最终 Bare 及 ledger 只消费同次结果的方向保留。原 task 的 measure/support/regulator/measurement 已包含在表达式中，不因删除恒定标记重复施加。物理检验与程序检查分开；不得为了显示或补验收重新积分已完成对象。

### 0.2 当前 review 后的实施起点

当前源码包含契约与后端修正，以及 Bare／Integration 内部编排分离、紧凑数学输入，光锥／虚圈、phase-space／Fourier／radial／endpoint 和 coupled-transverse 表示祖先链删除；用户入口只声明物理与几何，不选择内部算法。这些源码修改不是任意真实请求的验收结论。`Reports/StageHandoff/` 中的 HTML 是明确交付的阅读报告，不作为科研输入或物理正确性依据。提交后新增的未提交修改须通过 git status 单独确认。以下只列仍未完成的工作：

- 当前待验收的重复遍历／生命周期候选仍需真实 source 请求验收：producer 验证后的单次绑定和派发前数学投影，Fourier measure／measurement／constraint evidence 保真交接，单实／双实 Laplace context 复用，以及 source 与纯数学工作交错时的 context 释放／重装和局部 aggregation 编号复位。需检查完整覆盖、串并行解析一致性及实际 PSS／传输量；有限合成检查不证明内存量或加速倍数。消费式 scheduler 的历史槽已移除，成功状态只计数；请求级最终来源绑定和实际 evaluations 仍因 coverage／装配需要保留。NeatIBP 日志与解析文本及时释放的原生成功／失败路径仍待实际 backend 验收。

- 当前待验收的方法索引／集合协议候选须继续做真实有限支撑、RV、共同域双实与串并行完整覆盖验收：`DefineIntegralReduction` 将单文件模块的数学声明转为索引与执行契约，`Integration/Admission.wl` 按实际表示／目标／结构事实查候选；仍须用新增的真实数学约化检查其适用域、未准入说明及多 worker 的完整执行。普通作者在只含模块文件的 `Kernel/Integration/Reductions/` 中写准备／求值或受检条件规则，使用 `IntegralReductionValue` 与 `IntegralReductionRemainder`；框架装配来源、目标及状态，已有模块已迁移。仍需新的实际模块单文件扩展及真实串并行链验收：依据统一作者契约，在不改中央加载、索引、调度及其他模块定义的条件下，确认现有表示上的新增定理能够准入、消费准备结果并交付解析值或实际余项；新公共表示另行完成自身结构与记号契约。不能由目录迁移、声明加载或内存协议检查推定真实数学扩展已完成。加载后追加声明被拒绝，新的源文件须在新 kernel 中参与完整源码身份。扩展不能要求用户修改中央白名单或分组特例。作者的 `Summation` 只提供 prepared 数学域键，框架生成紧凑工作记录、来源读取和集合执行契约；controller 用精确键索引组，准备完成后复核来源与域。双实共用变换产生 `TwoCutAngularIntegralIR` 后选择端点方法，保留其分解供求值消费；需在真实非零关联密度上验收一般维数、快度参数、边界与共同初始收敛域保真，不以可分离密度的局部数学证明替代。还需真实多 worker 的模块加载、后到成员、不同准备程序的共同组、失败诊断与工作集验收；合成索引／分组成本不能外推为几千个真实高圈积分的性能。结构键命中大量重叠方法时仍可能顺序证明，新的结构划分只能依据真实数学必要条件，不按案例加路由。当前自动 Fourier 链的单径向／单标量、径向无关 support/regulator、单位置正距离与显式正质量 chart 尺度限制保留；更广 radial/endpoint 数学族按实际输入扩展。执行之后才发现新的跨源共同求和域时，remaining integral 尚不能返回 controller 重新收集，需有实际数学需求后建立保持来源覆盖与完整成员边界的集合接续；当前不猜测成员，也不把局部失败当作不适用。IBP/coupled-transverse 的自动表示→后端→解析 master→Bare 闭合仍未接入。
- 因式齐次准入及共享上下文候选仍需真实混合 scaling actions、有限边界／处方和高增长源核验收；局部分配只能在已证明可交换的外层标量代数中进行，剩余分支可能组合增长。后续更改必须重新检查公共构造次数与项数解耦，包括独立公共集合入口；不得让逐项接口恢复 source/action 重建入口。请求字段的嵌套失败须在准备边界截断，后继表示与完整组选择须复用同一准备结果；更广模块组合、错误和中止路径仍须按实际请求验收。源假设不同仍分别证明相容性，不把当前内存共享扩展为跨请求缓存。
- 当前方法路由与集合协议的请求级剩余验收包括 fresh EEC 完整二圈 Bare 的串并行解析一致性、更广 RV／非零双实输入、region 诊断与高负载工作集；一圈程序闭合及合成规模检查不覆盖这些范围。用户不传操作计划；Bare 只管理目标、来源完整性与装配，Integration 自行建立数学步骤和必要的完整求和类。更广算法只有实际数学输入需要时才扩展准入，不能引入 measurement 名称路由或失败后试算法。
- 紧凑 phase-space→Fourier→radial→endpoint 及 coupled-transverse 表示仍需真实有限支撑／多向量源、处方与解析域交接、同次 ledger 和工作集验收。当前待验收的径向准入／求值分离、正 Fourier scale 证明和余项经表示适配器继承解析条件的候选仍须覆盖这些真实输入；局部精确积分与协议检查不替代该验收。当前端点直接消费参数／域／分支，普通 Bare 验证上下文不保留完整源任务；这些修改不扩大算法范围。固定特殊维数使 Fourier 幂因子消失的径向输入、Bessel argument 在两个端点都为有限正常数的端点核，仍不在当前识别范围内；按实际数学需求补充相应准入与证明。IBP 等其他路径按实际消费者需要接入紧凑数学边界，不能为旧对象增加兼容读取。
- 当前调度已按游标生成 realization、优先消费后继并复用请求范围 worker；阶段上下文及时清空，线程策略显式且默认保留 runtime 设置。有限 EEC 实测的并行收益仍小，worker 总 PSS 随并发明显增加。已提交的 realization 结果收缩实现在 worker 首次发送固定上下文、后续只发送逐项载荷；controller 精确归组并只保留一次共同字段，完整覆盖闭合后才交给 worker 求和。求和描述现已逐对象构造一次，约束证明与描述分开，内部闭合不重复公共入口检查；双实 key 已改用当前坐标／域、实际平方距离与假设，完整 Parameters/Regulators 的 ParameterDomain 副本已删除。已提交的统一 `CalculateBareMatrixElement` 实现已接通 source 完成后的逐项准入和独立积分；当前由 `Calculation/Bare/Requests.wl` 负责请求调度，`Sources.wl` 负责物理源生产，collection／ledger 与统一请求共用逐源准入、后继就绪及消费协议，独立成员准备在准入后立即派发；求和集合在全部 source 准入后按实际数学键封闭，只有集合已闭且本组准备全部成功才派发求和；worker 只接收当前操作定义，成员与覆盖清单留在 controller。仍需 collection／ledger 与统一入口的真实 source 请求、准入和成员准备交错、后到同组成员、集合关闭早于／晚于准备完成、多数学组错开完成、双实必要相消的串并行数学结果、参数／处方交接、覆盖、异常清理与峰值工作集验收；局部合成检查不证明实际内存收益。下一步分析 source 组装、必要聚合与传输的实际耗时组成；不继续以扩大并发代替算法改造，不设置内存配额。双实成员只有共同数学准入后才能分组；若实际输入允许更早确定成员，须先证明完整分组再闭合，不能拆开必要相消。
- FORM live reader 已随 stdout 推进解析，不积累完整 payload；较大有限精确多项式和真实源组装已调用当前原生 FORM。其余高增长代数族的解析树／表达式工作集与 FORM/TFORM 线程组合仍需按实际输入验收；不从有限检查推广到任意大输出。
- Bare `AnalyticContext` 在双实、RV、scalar endpoint 与零积分路径的真实输入交接、冲突参数处理和通用条件合并仍需集中验收；保持最终对象精简，不能把初始收敛带变成延拓后的限制，不能重新引入 source/witness 树。
- 共享 `Mathematics/IBP/ReductionResults.wl` 的精确线性规则、target/master closure 和失败传播已作有限合成检查；Blade、Kira、NeatIBP 的真实 reduction 接续仍待验收。Kira 传播子归一化恢复前后输入不同，分别保留数学校验。Runtime 仅解析启动所需的 source/kernel 和显式配置的可选路径，已移除不存在的安装布局推断；各所选 backend 的原生依赖加载仍需实际验收。
- 端点证书现要求求解器完成，并在保留的背景假设下证明初始收敛域非空；局部数学检查不代表已经复现真实输入的旧证书误判，真实 regulator/kinematics 域交接仍待验收。
- 外部进程所有权仍须补齐脱离进程组的后代清理：有限 Linux 故障注入已确认 `setsid` 后代在超时和 consumer 失败后存活；本次注入进程和通信目录均已清理。普通同组后代的有限检查不能证明完整进程树或原生 backend 的生命周期。后续须建立本次任务的后代所有权与正常／失败／中止清理，不能终止其他任务进程。NeatIBP 独占目录路径仍需实际最小 family reduction、同父目录并发与中止验收。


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

后续 Bare 请求级接续统一使用 `AssembleBareMatrixElement` 的逐一覆盖与 source-content matching 语义；终端 matrix assembly 与可选 ledger 复用本次 source validation data 和 evaluation bindings；统一入口的 source 数据按已完成 cut 登记，终端再合并。公开 task 输入边界仍有完整校验；统一请求内部复用 producer 验证和一次内容绑定，完整调用链仍有数学／流水线边界校验、队列接收及结束覆盖检查，以及 Bare 终端的 target/content matching，不能记为全链仅校验一次。后续减少重复检查须先证明各自覆盖的约束已保留，不以计数下降替代正确性。检查不生成可供后续消费的 verification token，完整 source/evaluation 链不进入 `BareMatrixElementIR`。Bare 完成条件不是“表达式看起来为零”、不是“后端无 master”，也不是 regulator limit 已经执行；而是当前完整 source 集合的每一项都已经得到无残留积分的 exact regulator-dependent 解析结果，并能够共同构成紧凑的 `BareMatrixElementIR`。有限支撑 OPMC 与新 master 家族都必须接入这一边界。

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
