# EFTrix — 当前未完成工作计划

## 0. 当前实施起点

开发基线只有 `/workspace/EFTrix` 当前 `main` 工作树。新会话先检查 HEAD、未提交修改和 AGENT/ARCHITECTURE，不从保存输出、其他 checkout 或旧运行恢复科研状态。

当前未提交工作树使用 `BuildBareIntegralTasks` 构造未积分源，`EvaluateLaplaceIntegralCollection` 在 Reduction 中消费明确的任务集合；Calculation 不依赖积分方法或 HypExp。完整 integrated Bare 的数据边界是 `BareMatrixElementIR`：只有全部 supplied sources 一一覆盖、所有积分完成且 regulator 依赖原样保留时，`AssembleBareMatrixElement` 才能构造该对象。`CalculationRequest` 现在只以 `Regulators` 声明 bare regulator 参数；`IntegralTaskIR` 和各 bare transform 不再携带 `RegulatorLimits`、`RequestedLimits`、`ExpansionTargets` 或 `ExpansionOrder`。零变量、纯虚无尺度、一实发射、受支持的一实发射伴随虚圈，以及当前 two-massless-cut/unit-transverse-endpoint 双实 family 均直接在一般 regulator 下完成，不执行 regulator limit/asymptotic/Laurent expansion。双实相关部分的最后 Euler 积分使用普通 `3F2` 和标准 Kampé de Fériet 双超几何函数作为 exact analytic result。解析证据沿唯一源链保留，通过 `AnalyticEvaluationSources` 或 `BareMatrixElementSources` 恢复源列表，不将旧输出或 hash 当作物理证明。

EEC 的物理定义位于 `Examples/EEC/BackToBackSoftProblem.wl`，使用源复位移实现的指数快度正则化且没有物理纵向截断。OPMC 仍保持有限 soft-plus 支撑和原有 Becher–Bell 处方；DIS 源的 Wilson 线须从完整入射/出射路径与伴随声明生成，不再通过独立 pole/coupling 符号和默认 generator ordering 定义多发射算符。当前 OPMC soft 组合是 `W_nbar,Future W_n,Past`，有限插入点的规范变换相消；collinear `bar[xi]` 右侧的线为 `W_n,Future^dagger`。历史手写符号结果不能成为当前基准。

有限支撑 OPMC 的完整二圈符号矩阵收缩、积分和 region-subtracted 终端闭合仍未完成。已有 source/Wick/branch-adjoint 与低阶精确点规范检查不能代替全请求符号收缩和积分验收；后续仍须按真实张量网络结构控制中间表达式增长，并完成 mixed virtual/real、有限支撑、减除和请求级物理闭合。任何达到执行预算的部分贡献或前缀结果都不能当作全覆盖。

当前最高优先级是：

1. 有限支撑 OPMC 中剩余 RV／RR 的合法数学表示与真实解析求值；
2. 所选第三方后端需要的保真 adapter、资格证明和结果回装；
3. source domain、prescription、distribution 与 exact analytic continuation 的闭合；
4. 终端结果对当前完整 source 集合逐一对应并进入 `BareMatrixElementIR`；
5. 其他请求阶段要求时再处理 integrated overlap/zero-bin、表达式展开、反项、归一化与重整化，以及相应独立物理检验。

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

`ScalarMoments.wl` 在合法范围可以产生 regulator-dependent `MeijerG`、Gamma、Beta 与 hypergeometric 表示。只要积分已经完成、定义域/branch/analytic continuation 明确且没有残留未求值积分，这些 regulator-dependent special functions 本身就是合法的 Bare 解析结果，不要求在本阶段 Laurent 展开。完整 Bare 之后的独立 expression-expansion 模块第一阶段已经建立；展开意图仍不能重新写入 Bare 请求或积分对象，其 special-function 范围按 §3.5 单独扩展。

### 2.2 endpoint 与多变量奇点

现有 endpoint 数学只在确实需要定义 exact regulator-dependent distribution/meromorphic continuation 时参与 Bare 积分。新的待办只由真实任务暴露：同项多个 Bessel、更强 endpoint subtraction、多变量 corner/overlap singularities 或当前 branch 证明之外的结构。不得为了得到某个 Laurent coefficient 而把 regulator expansion 反向写进 Bare 积分算法。

### 2.3 mixed virtual／phase-space

现有 null-plane scaling 的 spectator 扩展只适用于精确分离的 virtual kernel。仍需核验：

- phase-space spectator domain 与 distribution 操作是否和缩放证明相容；
- 纯 dilation 情形是否需要公共 evaluator；
- 依赖 phase-space coordinates 的 virtual kernel 应采用何种合法后端表示；
- 是否确有需要引入 declared-subintegral spectator 或 reverse unitarity；若需要，必须先建立精确数学契约。

## 3. 通用 expression-expansion 模块

这个模块位于完整解析对象之后，不属于 Bare 积分，也不只服务 regulator。首个 source 类型为 `BareMatrixElementIR`；展开请求与 `CalculationRequest` 完全分离。参数候选从 source chain 中已经声明的 `IRScalarParameter` 建 catalog：request `Parameters`、`Regulators`、measurement/source parameters 都可以成为展开变量，来源只做审计，不决定算法。OPMC 的 `OPMC.JL` 是第一个必须覆盖的非-regulator 例子：它通过 light-ray weight `z^(2-D-JL)` 进入积分指数和 special-function 参数，因此必须能在用户显式指定的 `JL=J0` 附近展开；不得在 OPMC Example 或 detector 中硬编码 `J0`。

### 3.0 FeynCalc interchange 前置层 — 已完成

统一的数学 expression bridge 已实现：`MathematicalExpressionView` 读取经 validator 证明的当前数学 payload；`FeynCalcExpressionData`／`ToFeynCalcExpression` 转换到 FeynCalc 10.2.1 native internal form；`FromFeynCalcExpression` 独立解析调用方提供的 native tree；`ValidateFeynCalcRoundTrip` 检查 canonical mathematical content。Lorentz/color/Dirac/noncommutative algebra、linear composite momenta、causal denominator sign/power、IBP GLI、普通 scalar special functions以及 bare 双实的 Kampé de Fériet scalar head 均有明确规则；未知 production algebra role 不允许 opaque fallback。

fresh 验收已经覆盖 OPMC 当前 35 个 bare tasks、5 条有限支撑 real-emission 的 task→phase-space→Fourier→radial→scalar-endpoint 全链、真实 IBP projection，以及 EEC 当前二圈完整 bare expression 与全部解析 contributions。该层没有 Series/Limit/Laurent/asymptotic、过程名 dispatch 或 source selection。后续 expansion stage 必须复用同一 round-trip contract，不另建第二套 FeynCalc 表示。

### 3.1 source parameter catalog — 第一阶段已完成

`ExpansionParameterCatalog[bare]` 当前只接受完整 `BareMatrixElementIR`，从 retained source-task parameter declarations 与解析 evaluator 顶层显式 `Requirements` 收集 `IRScalarParameter`，按 ID 去重并拒绝冲突；不会递归扫描整个结果对象，因此内部 integration/chart 参数不会成为用户展开变量。catalog 记录 declaration、role、assumptions、mass dimension、source/evaluation ordinal 以及最终 bare expression 中是否实际出现。物理 role 只做 provenance，不参与 series backend 路由。

### 3.2 user pipeline 与 affine derived coordinates — 第一阶段已完成

用户通过一个 `ExpressionExpansionRequest` 一次列出 ordered `SeriesAt` stages，不逐次调用底层展开。`SeriesAt[parameterID,center,throughOrder]` 自动生成 deterministic fresh local coordinate，也可显式给显示 `Variable`；`D=4-2 epsilon` 由 `"Scale"->-2` 精确声明。当前 compiler 在执行前验证所有 coordinate、pivot、local-variable 捕获/重复、affine inverse 与质量维数；第一阶段 Scale 限于非零 exact integer/rational，有量纲 coordinate 仅支持零中心。

`DerivedExpansionCoordinate[id,expression]` 已支持由 source symbolic parameters 构造的 affine coordinate，并记录 dependency/Jacobian/rank；affine 判定按总单项式次数执行，交叉乘积不会被误收。实际验收已确认 `deltaD=D-4` 与直接 `D=4-2 epsilon` 得到同一展开结果，未声明 symbol 会失败。顶层 request 现在可在可选的公共 `SeriesAt` 前缀之后使用一个终端 `MultiChart`，其中每个 `ExpansionChart` 从完全相同的公共 sparse coefficient state 独立开始，因此同一底层参数可以在兄弟 chart 中采用不同局部中心。一个 chart 内若试图对已经形成有限请求级 coefficient representation 的底层参数重新换中心仍明确失败；有限阶旧中心系数不能通过变量替换伪造成另一个中心的局部级数。

### 3.3 compile-once ordered `SeriesAt` pipeline — 第一阶段已完成

一次 request 的 stage 列表就是展开顺序；`ExpandAnalyticExpression[bare,request]` 在任何 `Series` 执行前先编译整条 pipeline，因此未知 coordinate、无唯一 pivot、重复 local variable 等错误不会等前一级昂贵展开后才暴露。执行器从**完整 Bare 闭式表达式**开始，在 sparse mixed-power coefficient table 上逐 stage 变换；后一 stage 处理前一级的完整 coefficient expressions，而不是从某个手写 pole ansatz 或只选出的 singular factors 开始。

这里“完整展开”不表示构造无限级数，而表示整个当前解析表达式都参与展开。`ThroughOrder` 只给出用户要求保留的最高幂次；负幂、零次和所需正幂共同构成后续代数所消费的 coefficient data。正幂在更高微扰阶可能因为与低阶 counterterm poles 相乘而贡献目标阶系数，因此不能把“正阶”解释成数值收敛或误差控制；具体需要保留到多高必须由后续 counterterm/递推问题决定，当前模块不猜测该深度。

当前 `SeriesAt` 的 coefficient backend 分两层。优先调用纯数学 `ExactLaurentCoefficients`：当前支持 sums/products、rational algebra、整数幂、局部 branch 可证明的非整数/参数幂、`Exp`、natural `Log`、Euler `Gamma`、complete `Beta` 和显式非负整数阶 `PolyGamma`，再对**完整支持表达式**执行 exact Wolfram `Series` 到用户目标阶数并转成整数 Laurent coefficient map。pole × regular factor 的内部补阶由完整表达式运算自动完成；用户不用手工给内部 factor order。当前还没有把表达式拆成 factor/subexpression 后自行传播 order budget 的 planner。只有 direct engine 明确返回“unsupported head/arity/order”这类 V1 能力边界时，`SeriesAt` 才允许为兼容现有能力 fallback 到原 whole-expression Wolfram `Series`；`ExactLaurentNegativePowerLocalZeroUndetermined`、Gamma/PolyGamma pole-status 未定、branch 未定、nonfinite、essential singularity 等数学资格 Failure 必须直接终止，不能由 generic fallback 绕过。`OrderBudget` 记录 `CoefficientBackends`、`ExactEngineFallbackReasons`，并通过 `LocalValuations` 保存每个输入 coefficient 对当前新坐标的真实最低幂，即使该幂高于 `ThroughOrder`、当前输出表为空。不同 `SeriesAt` 顺序不默认可交换，整个线性前缀和所有 chart-local pipeline 仍在第一次实际 series 前全部编译。

OPMC manuscript 的 generic-`J_L` hierarchy 继续作为后续物理验收目标，而不是算法 dispatch。当前通用数学核已经验证“公共前缀 → 多个互不串行的局部 chart”的编译和执行：每个分支只消费同一个公共 coefficient state，mixed poles 沿各自 sparse coefficient/pole ledger 保留。`PP_x`、counterterm assignment、forest subtraction 与 renormalization **当前不进入 expression-expansion 模块**。

### 3.4 expansion history、pole ledger 与 result boundary — 第一阶段已完成

每一级 `ExpansionStageIR` 当前保存原始 declaration、resolved coordinate/pivot、held-fixed IDs、input-stage reference、`ThroughOrder`、sparse mixed-power coefficients、**已保留 representation** 的 mixed-power `Valuations`、`WholeCoefficientSeries` order-budget record、Wolfram `Series` 的首个未计算幂次信息、pole ledger、active local variables、可重建 expression 与 FeynCalc validation。`OrderBudget["LocalValuations"]` 另保存每个输入 coefficient 在当前新坐标上的真实最低幂，因此例如真实最低为 `eta^-1`、但用户只请求到 `eta^-2` 时，输出 coefficient table 可以为空而 local valuation 仍为 `-1`。空 coefficient state 统一表示精确零，后续 stages、FeynCalc 校验与 `PriorPowerVectors` 都保持空列表语义。代码字段 `Remainder`/`BigO` 只表示“请求级系数范围之外从哪一幂开始尚未计算”的符号 bookkeeping，不是 QCD 收敛性、数值误差、渐近精度或物理 remainder。

线性请求返回 `ExpressionExpansionIR`；multi-chart 请求返回 `ExpressionExpansionAtlasIR`，其中公共 stages 只保存一次，各 `ExpansionChartIR` 只保存本分支的 stage ledger 和最终局部 expression。`ExpansionHistory`、`ExpansionStageExpression`、`ExpansionCoefficient`、`ExpansionPoleLedger`、`ExpansionChartIDs` 和 `ExpansionChartExpression` 提供只读访问。atlas 本身没有单一数学表达式，必须显式选择 chart。记录仅存在当前内存对象中，不产生科研缓存。

pole ledger 保存所有当前 power vector 中含负次幂的项，并标记为 `Retained`；后续预期抵消不能使 expansion layer 删除它们。进入 pipeline 前完整 bare source 自身必须先通过 FeynCalc round-trip；每级 coefficients 与重建 expression 再分别验证。`ValidateExpressionExpansionIR` fresh 重建线性请求，`ValidateExpressionExpansionAtlasIR` fresh 重建公共前缀及全部 chart，并均要求 exact `SameQ`。`ExpansionCoefficient` 只在已请求的 `ThroughOrder` 范围内把缺项解释为精确零，越界 power 返回 Failure；零次 coefficient 只是普通 Laurent coefficient，不在这个层里被自动解释成“最终有限值”或 renormalized result。

### 3.5 `ExactLaurentCoefficients` 精确局部系数 engine — V1 已完成

`ExactLaurentCoefficients[expression,{variable,center,throughOrder}]` 是独立于 Bare／process 的纯数学入口。用户负责声明局部数学问题：展开变量、有限中心、最终保留阶数，以及必要的 `Assumptions`；用户不手工展开特殊函数、不指定某个 factor 要多算几阶。返回对象包含真实局部 `LowestPower`、整数 power→exact coefficient association、逐项 `Terms` 和由**请求范围内系数**重构的有限表达式。`LowestPower` 与 `ThroughOrder` 独立：例如 `ExactLaurentCoefficients[eps,{eps,0,0}]` 的 `Terms` 为空、重构表达式为 0，但 `LowestPower` 仍为 1；常数在 `ThroughOrder=-1` 时同样不保留 `eps^0`，但 `LowestPower=0`。

当前支持 sums/products、rational algebra、整数幂，以及在局部 branch 可证明时的非整数/参数幂、`Exp`、natural `Log`、Euler `Gamma`、complete `Beta[a,b]` 和显式非负整数阶 `PolyGamma[n,z]`。对非整数或参数幂，保守 contract 要求底数在中心由 assumptions 证明位于正实 branch；负整数幂若底数在中心既不能证明为 0、也不能证明非零，则拒绝，例如没有 assumptions 的 `1/(a+eps)`。`Log` argument 必须证明为正；Gamma/PolyGamma argument 必须在中心有限且 nonpositive-integer pole status 可判定。complete Beta 同时检查 `a`、`b` 与 `a+b` 三个 Gamma factors 的 pole status，从而允许真实 pole/cancellation 交给完整 exact series 处理。incomplete Gamma/Beta arity、symbolic/negative PolyGamma order、variable-dependent exponent 在中心发散等情况明确失败。

V1 不是 factorized series planner。它先完成上述支持类与 branch 检查，然后把**完整表达式**一次性交给 exact Wolfram `Series`。因此 pole × regular factor 的内部补阶由完整表达式运算自动完成；例如 `Gamma[-eps]^2 Exp[c eps]` 请求到 `eps^0` 时 finite coefficient 正确包含 `c^2/2`，而用户没有也不需要请求 `Exp[c eps]` 单独到 `eps^2`。未来若需要自己拆分特殊函数并传播 internal budgets，应在保持相同 coefficient contract 的前提下增加新的 backend，而不是改变用户层语义。

直接调用 `ExactLaurentCoefficients` 时，未知 variable-dependent head、branch/pole status 不充分、nonfinite coefficient、essential singularity、unsupported special-function arity/order 或非整数 Laurent power 都返回 Failure；不会冻结成 coefficient，也不会自动换成 asymptotic approximation。标准 FeynCalc Lorentz/color/Dirac structure 只要不含当前 variable，就作为 exact coefficient 原样保留。`Examples/Expansion/ExactLaurentCoefficients.wl` 现在固定 Gamma×Exp×power、rational、Log、branch-safe power、complete Beta、regular/pole PolyGamma、Gamma 双 pole 自动补阶、negative `ThroughOrder` 以及 ambiguous/unsupported failure cases。

### 3.6 `PrincipalPart` 小操作 — 已完成

当前不建立自动 counterterm／operator-mixing 流水线。operator basis 本身可能随圈数或理论探索而扩张，甚至在计算前并不知道闭合空间，因此这部分物理解释继续由用户掌握。EFTrix 只提供一个与 source provenance、Bare IR、过程名和 renormalization scheme 都无关的小型数学操作：

`PrincipalPart[expression, variable]`.

输入必须已经是关于 `variable` 的**有限 Laurent expression**。实现只做与该变量有关的代数分配和逐项检查，然后返回所有负整数幂项。任何不含 `variable` 的对象都被当作 opaque coefficient，因此普通 Mathematica scalar expression 与标准 FeynCalc internal expression 可以直接混合使用；`Pair[Momentum[b],...]`、Dirac `Dot`、color tensors、其他 regulator 或普通参数都原样保留在 coefficient 中。这个函数不调用 `Series`、不取 `Limit`、不做 subtraction，也不把结果命名成 `Z`。

如果 `variable` 仍出现在 `Gamma[variable]`、`1/(1+variable)`、非整数幂、未知 analytic head 等非 Laurent 结构里，`PrincipalPart` 返回 Failure。这里故意不尝试“帮用户展开一下”，因为那已经属于另一个数学问题。用户可以在拿到 principal part 后自行决定是否相减、取极限、换变量、比较 operator structures 或扩大 basis。

`Examples/Expansion/TwoRegulatorPrincipalPart.wl` 从一个 closed-form Gamma/幂函数 Bare fixture 出发，先由现有 expansion 模块生成 mixed Laurent expression，再调用 `PrincipalPart[...,etaLocal]`；另一个 regulator `epsLocal` 完整保留在 pole coefficient 中。Example 随后只用普通 Mathematica 操作由用户显式相减和取极限，再对得到的 eps series 调用第二次 `PrincipalPart`。这些后续操作不是 `PrincipalPart` 的一部分。`Examples/Expansion/PrincipalPartFeynCalc.wl` 直接用 FeynCalc 10.2.1 的 Lorentz、Dirac、color expression 验证 coefficient structure 原样通过。

### 3.7 special-function expansion ownership 与后续顺序

special-function ownership 现在由 `ExactLaurentCoefficients` 明确管理：Euler Gamma、complete Beta 与显式非负整数阶 PolyGamma 已进入 direct exact-engine 支持类，`Exp`/natural `Log`/power 由同一纯数学 contract 管理。incomplete Gamma/Beta、普通 hypergeometric、Meijer-G 等目前仍不属于 direct 支持类；`SeriesAt` 为保持既有能力可在 exact engine 返回 unsupported 后尝试原 `WholeCoefficientSeries` fallback，只有 Wolfram 内核真正给出所需 exact series 才成功，fallback 原因保存在 stage `OrderBudget`。参数依赖的 `IRKampeDeFeriet` 仍明确失败，不能冻结成 coefficient。以后增加 hypergeometric/Kampé de Fériet 等专用 backend 时，必须先定义数学任务、branch/版本契约、支持的参数依赖和 coefficient 重构，不能读取 OPMC/EEC 或预知物理系数。每级 coefficients 和 stage expression 继续复用 FeynCalc round-trip。

后续不预设自动 renormalization/operator-basis pipeline。理论探索需要什么小操作，就在明确数学边界后逐个增加；operator basis 的发现、闭合与物理解释不交给框架猜测。超出 V1 的一般 special-function 参数依赖、参数依赖 Kampé de Fériet、以及真正 simultaneous multivariate coefficient selection 仍是独立的 expansion 难题，按各自数学契约推进。通用 `AsymptoticAt`/transseries 分析同样不是当前 regulator 工作流的替代物。

## 4. 请求级终端闭合

后续 Bare 请求级接续统一使用 `AssembleBareMatrixElement` 的 source 内容重构与逐一覆盖语义。Bare 完成条件不是“表达式看起来为零”、不是“后端无 master”，也不是 regulator limit 已经执行；而是当前完整 source 集合的每一项都已经得到无残留积分的 exact regulator-dependent 解析结果，并能够共同构成 `BareMatrixElementIR`。有限支撑 OPMC 与新 master 家族都必须接入这一边界。

对 `Bare` 请求，不执行 regulator expansion，不擅自增加反项或重整化；一般 `D`、rapidity regulator 及其亚纯 poles 原样保留。严格 scaleless virtual integral 在纯 DR 中仍允许按其亚纯恒等式为零。对 `Subtracted`／`Renormalized` 以及未来 expression-expansion 请求，后续在 `BareMatrixElementIR` 之后建立独立模块和数学边界。

## 5. 多图性能与资源

性能整改继续以控制中间表达式规模和消除重复精确工作为主，不用扩大样本、提高并发或循环 benchmark 代替算法修正。

当前仍需完成：

- 一般 contracted-index/repeated-slash、循环迹、跨块共享指标、向量和等超出已验收网络的集中数学核验；
- inventory/representation 到后续 reduction 的更紧凑证据与流式接续，只有证明可无损重建后才允许释放大型原对象；
- `RunIBPFamilyInventory` 的超时、内存耗尽、worker 丢失、外部中止与用户已有 parallel pool 隔离/回收验收；
- 当前真实二圈积分阶段的请求级工作集、峰值内存、完成/未完成单元和原生后端线程预算核验；
- 必要时再根据真实负载不均衡证据调整并行调度，不先为更多 worker 重写编排。

未经用户授权不得用持久科研缓存、checkpoint 或落盘中间对象解决内存问题。

## 6. 独立物理验收

程序 validator、exact reconstruction、IBP reduction 和解析积分公式都不能替代物理验收。随着二圈请求闭合，需要分别执行并记录适用范围内的：

- gauge/Ward 或相关规范恒等式；
- RG/极点结构一致性；
- real/virtual/overlap 组合后的 regulator cancellation；
- normalization 与已知低阶/极限行为；
- 当前 OPMC 定义对应的独立物理关系。

这些物理检验只验证其明确对象，不把局部恒等式外推成整个框架的普遍正确性。

## 7. 按需扩展范围

以下不是当前主线，只有真实请求需要时才实施：

- subleading-power EFT；
- 其他 EFT 模型、Glauber、一般 `n_f`；
- 更一般 multiplicity/kinematics；
- 一般多圈 master/boundary 求值；
- 当前 proof scope 外的 integral equivalence、momentum rerouting 或 reverse unitarity；
- 新的外部解析后端。

扩展仍遵守同一原则：模型负责物理声明，Mathematics 负责通用数学，Reduction 负责证据化转换/回装，Backends 负责协议；不得按过程名、图号或已知答案增加特判。

## 8. 完成标准

一个计划项只有在目标代码实际实现、当前输入重建通过、相应数学/程序检查真实执行、临时产物清理，并且所需物理验收按适用范围完成后才能从本文件删除。未执行的检查不能写成通过；仅有设计、文件存在或状态标签不能折算为实现进度。
