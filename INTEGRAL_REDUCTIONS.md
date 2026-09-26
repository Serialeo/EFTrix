# 编写特殊约化模块

把一个约化的数学实现和声明放在 `Kernel/Integration/Reductions/YourReduction.wl`。这个目录只放模块文件；新增或修改后启动新的 kernel，框架自动加载。无需修改加载名单、路由表或并行代码。当前接口仍有真实扩展输入的待验收范围，见 [PLAN.md](PLAN.md)。内建模块和新增模块使用同一声明契约与缺省值。

模块解决的是当前积分的数学问题，路由完全按数学结构进行：结构索引给出候选，候选按优先级依次判断当前积分是否属于自己的形式，第一个接受的模块计算它。模块只回答“是本形式并计算”或“不是本形式”（`None`），不产生任何说明原因的对象。不能用测量名称、图号、RR/RV 或微扰圈阶替代数学结构。某个积分没有任何模块接受，说明流水线缺少对应的数学能力，应补充路由或模块，而不是在源码中记录原因。

## IBP master 求值模块

已经取得精确 IBP 关系后，使用独立入口 `EvaluateIBPMasters[problem, reduction, requirements, execution]`；`requirements` 必须显式给出 `Normalization` 和 `KinematicConditions`。`execution` 只包含本次可用的 `IBPBackend`、`AnalyticBackend`；续算入口为 `EvaluateIBPMasters[remainder, execution]`，backend 不写入 master 余项。master 求值模块放在 `Kernel/Integration/MasterEvaluators/*.wl`，新 kernel 自动按文件名发现；模块通过 `ibpDefineMasterEvaluator` 声明整数优先级和一个四参数求值符号。该符号消费完整 `IBPReductionProblemIR`、当前 `IBPIntegralIR`、已经合并族分支条件的 requirements 和本次 execution，只能返回：结构不适用时的 `None`、匹配后真实失败的 `Failure`，或通过完整解析结果契约的 `FamilyIntegralEvaluationIR`。

当前阶段不再为参数化、MB、DE、边界或角积分增加新的 IR head、显式阶段或保存格式。master 的局部数学例程从现有 problem/reduction 构造精确 DE 和边界积分，交给当前 Wolfram runtime 的通用符号后端 `DSolveValue`；只有实际求解证明它需要规范基变换时才在前面调用 Libra，不需要就删除这层。AMBRE／MB 可以在全部围道被解析消去时直接求 master，也可以提供边界；未求值参数积分、MB 围道、未固定常数、`DifferentialRoot` 或有限阶展开仍只能作为真实余项，不能冒充 `FamilyIntegralEvaluationIR`。

局部符号适配器 `ibpSolveExactDifferentialEquations[equations, functions, variables, boundaries, assumptions, identityReducer, quadratureEvaluator]` 接收原方程和完整边界方程，返回按函数顺序排列的解析值、`None` 或 `Failure`。边界可以含带方向的 `Inactive[Limit]`，其中的值必须来自原积分的实际计算。有限函数极限不翻译成奇点点值；按实际边界平移坐标后，`DSolveValue` 求通解，`Limit`／`Solve` 联立固定全部常数。对显式一阶系统，仅在边界不跨耦合块时按原生有向图给出的依赖次序分块求解；跨块边界仍整体处理。发散模式先通过整个线性组合的归一化极限取得必要常数关系，再代回未缩放边界，允许模式间相消；最终检查完整原限式、常数唯一固定及方程回代。通过显式传入的恒等式约简能力调用同一 Wolfram 引擎和已配置的 HYPERDIRE；后者负责通用整数参数位移约化，参考基和相邻整数基由同一包生成；适配器选择较小的精确表达式，不生成 master 的已知答案。先用可处理边界固定常数；边界仍依赖 inactive 求积时，先把必要的求积和求和交回同一引擎，再拟合其余常数。独立的 `quadratureEvaluator` 保留原生求积的绑定变量和上下限，先用同一包约简被积式再交积分后端。未求积项不提前交给 `Limit`，最终仍检查完成契约。

`ibpSolveAutomaticDifferentialSystem` 自动寻找常数化位置、构造二体虚度与角测度，并保留正能 θ 支撑。`PositiveCuts.wl` 对无质量、至多一个活动角方向且变换后仿射的核构造未来锥 Riesz 表示；Wolfram 先在辅助指数实部为正的域积分，再解析特化到 cut 阶数。共同大维数域控制解析特化的正则性，不意味着可先把负 cut 指数代进普通立方体积分。没有适用的 Riesz 坐标时仍可由原角表示构造局部质量导数边界。参数化原有的区间假设随 problem 传给后端；固定锚点时保留不含该坐标的条件，并允许沿原积分的解析分支延拓。此 DE 例程尚未接入生产 master 候选，其内域解不是完成 master。正式 `Symbolic` 候选对纯锥卷积和单个光状投影核使用原 Riesz 家族的联合收敛域回装完整支撑：控制阈值、零投影和锥尖，保留切系数符号、实数与主支条件，再联合延拓维数和指数。外部 Gram 不变量依赖的缩放、方向系数或指数不属于当前域；其它结构的全局延拓未闭合时仍不得生成 `FamilyIntegralEvaluationIR`。

路由会先验证 problem、reduction、签名、目标闭合和约化系数，再逐 master 调度。候选不得按 family 名、图号或 Example 识别输入，也不得把未求值积分、有限阶展开或数值拟合包装成完成值。全部 master 完成时返回值列表；部分结构尚无能力时返回 `IBPMasterEvaluationRemainderIR`，其已完成值和剩余 master 必须精确分割约化声明的 master 基。这个余项是实际未解数学对象，不是状态或失败说明。

生产 `IBPReduction` 收集同次请求已经准备好的投影，依据 `OuterInvariants` 的明确标量积定义统一局部不变量符号，再按现有精确族映射归并。每个代表族以目标并集运行一次 Kira；归一化及映射后的运动学条件相同的来源共享 master 求值，不同条件分别求值。独立代表族仍可并行。结果按每源的目标和实际使用的 master 裁剪，逆映射回原 problem 与符号；每源的系数、外层积分和来源绑定保留。

若只有部分 problem 完成，返回的 `IBPSourceEvaluationRemainderIR` 同时保存来源投影、已经得到的 Kira 约化、逐 problem 的 master 结果及外层积分数据；它可以进入显式约化阶段结果，也可以继续运行。接续只遍历 `RemainingMasters`，复用已有完成值和约化；若没有任何新值，准入返回 `None`，不得重新运行 Kira 或把同一余项当作进展。全部 master 完成后，来源重建通过 `ExternalKinematics` 把 family 内部外部运动学还原成原外动量的标量积及外向量，并在规范化代数时保持 momentum 身份；其逆映射也用于恢复 \(\theta(P^0)\) 等支撑条件。解析条件使用同一还原，随后才交给外层积分路由。

`SymbolicIntegration` 消费现有 `IRDeclaredIntegral` 中的标量 Lebesgue 参数积分。相同积分域和属性的有限和先按绑定变量重命名合并，提出共同外因子；只有标量适配器能够承载的剩余外因子才移入参数核，不能移动未积分测度或未知张量。此合并不交换内外积分顺序。完整参数核、全部变量、区间与条件交给原生 Wolfram `Integrate`；适配器只按线性关系提出与全部绑定坐标无关的乘法系数，保留其复幂主支，以免后端把外部符号幂重新合入积分核；不在调用前拆分变量块，不自写级数求积，也不因未求值而自动转 MB。时间限制和真实后端错误传播为 `Failure`。与参数无关的合法动量标量积和正能支撑可作为临时标量系数传入，结果通过精确逆映射恢复。显式零处方的线性分母按原定义转为标量积；非零或缺省处方不作该转换。积分沿用声明的收敛条件与亚纯延拓；有延拓声明时向后端传入初始收敛域，否则保留后端生成的条件。已消去全部参数时回装解析值，更新剩余 `DeclaredSubintegrals` 并继续同一路由；未求完则保留实际余项。来源回装即使没有 outer 动量，也不能把尚有参数积分的表达式作为完成值。

完整外动量的原生输入还包括全域换元方程：从实际 Lorentz 空间的两个实 null 方向及其 Gram 矩阵构造 proper boost，保持完整支撑、相位、裸测度和参数绑定。`WolframAnalytic` adapter 只构造此数学输入，不按图或 regulator 名指定权重、结果。隔离后端对严格换元不变的子表达式作精确缩写，保留原幂指数；原生计算完整核的变换权重，并以有限正 boost 恒等式检查分段边界和主支，不能仅凭普通求导的 Euler 残差完成。随后解精确方程 `t F'(t)=w F(t)`，边界 `w F(1)=0` 来自同一全域积分的换元不变性。这采用全维积分的亚纯正则化约定；完成值须由实际后端返回。一般维数与 regulator 不特化，阈值分布和主支不被替换成内域点值；参数积分保持原绑定，无共同普通收敛窗本身不触发该求值。有限支撑、变化的参数域、非不变假设、零权重、未知处方或非亚纯 regulator 分布不能用这条换元方程完成。

未切 master 的自动求值使用原 FeynCalc `FCFeynmanParametrize`、`GFAD` 与 Gram `FinalSubstitutions`，再交 Wolfram `Integrate`。参数测度使用标准单纯形到立方体的映射及其 Jacobian。简单双 cut 的多个光状仿射方向由 `ibpPositiveCutAngularData` 给出原角核与全锥联合收敛域，直接交给 Wolfram `CutIntegral`，无需 FeynCalc；高阶 cut 保留 Riesz 分布的辅助指数特化。共同域矛盾的 Riesz 表示不会排除仍有非空原角域的数学问题；选表示只检查输入与域，不依据后端超时或返回结果。参数化后的完整核直接交给原生 `Integrate`，残余积分仍未完成。自写 `OneLoopEuler` 自动候选已删除；独立显式公共评估器仍然存在。`GFAD` 不表示正能 cut，也不会把 prescription 0 改为 +1。

`ReduceBareIntegralCollection` 与 `EvaluateBareIntegralCollection` 的 `"Execution" -> <|...|>` 只允许覆盖本次 `IBPBackend`、`AnalyticBackend`。解析后端为 `WolframAnalyticBackend[version, <|"WolframKernel" -> ..., "JobDirectory" -> ..., "Packages" -> <|"FeynCalc" -> file|>, "TimeConstraint" -> ...|>]`；`Packages` 与 `TimeConstraint` 可省略，版本为 `ToString[$VersionNumber, InputForm]` 并由子进程核对。MB Tools 的安装配置不表示已有生产求值入口。execution 不改写已保存的数学上下文，不新增余项字段；已有完成值仍直接复用。

`FullyConstrainedMasslessPhaseSpace` 是普通积分模块，不是 master 识别器。它仅在一个正能无质量 outer 动量的一个光锥投影和全部横向投影已被 delta 完全固定、光锥基显式声明该投影零向量的正能时间定向，且每个加法分支的表达式与约束元数据精确同步时接受。它使用全光锥测度的 \(1/(2k^+)\) Jacobian，可在其他动量或参数仍待积分时完成这个单动量消元。余项同步约束、微分测度、动量基、测量与源动量表达式，参数子积分从新被积式重建；标量测度权重已包含在被积式中。缺少时间定向或被消元动量还有额外分布约束时返回 `None`，交由其他数学模块处理。

## 文件边界与依赖

统一文件布局为：写明定理与适用形式的源码注释、模块专用符号的 `ClearAll`、一个 `DefineIntegralReduction` 声明、数学实现。声明使用唯一名称，建议与文件名一致；函数使用模块专属前缀。框架先加载全部定义，再编译声明，因此声明可放在函数定义前。

加载器要求每个发现的文件恰有一个声明，并传播声明或加载错误；空文件、重复声明、一个文件声明多个模块均不能通过加载。声明只能来自当前加载的模块文件，不能放在其 `Get` 引入的另一个文件中，也不能在已加载 kernel 中追加。默认值和结构索引由框架展开，作者不维护第二份注册表。

模块顶层只声明能力和定义函数。仅清理或定义本模块拥有的符号；不修改系统符号、其他模块的定义、全局假设、框架索引或执行状态，不在加载时积分、创建 worker、读写科研数据或运行外部程序。这是可信 Wolfram 源码的编写契约，加载检查不构成执行任意源码的安全沙箱。

模块专用推导留在本文件。可复用的数学恒等式由 `Kernel/Mathematics/` 的相应数学模块提供；表示的构造、结构字段与只读校验归其表示所有者。直接调用已加载的共同数学函数，不从其他约化模块或 evaluator 借用私有实现，不自行 `Get`／`Needs` 加载依赖。确需新增公共数学能力时，在其职责目录定义并接入框架加载；单纯新增一个使用现有数学表示的约化，无须增加公开包装入口或改动中央代码。现有独立数学入口、来源与集合装配、表示适配器均在 `Reductions/` 目录外。

准备数据只保留后续实际使用的数学量，作为本次计算中的不可变输入显式传递。不携带整条源对象树，不用全局变量保存本次输入或证明，不跨请求缓存科研结果。跨模块坐标、域与处方必须通过数学对象交接，不能读取另一个模块的私有坐标符号。

## 一个普通模块

下面是声明骨架；注释处必须补全该定理的实际实现后才构成模块。

```wl
(* 写明实际积分、适用域、分支和推导依据。 *)
ClearAll[myReductionPrepare, myReductionEvaluate];

DefineIntegralReduction["MyReduction", <|
  "Prepare" -> myReductionPrepare,
  "Evaluate" -> myReductionEvaluate
|>];

(* myReductionPrepare[integral_, context_Association] := ... *)
(* myReductionEvaluate[prepared_] := ... *)
```

`myReductionPrepare[integral, context]` 检查适用条件并准备计算需要的数学量，可以返回关联表或自己的数学对象。`myReductionEvaluate[prepared]` 消费这个准备结果，执行解析计算。两个函数及其专用数学辅助函数都写在同一个文件中；通用数学函数可复用框架已有实现。使用模块专属的函数名，避免与其他模块的定义冲突。

默认输入是当前源积分的数学关联表。`Expression` 已包含本次构造的测量、测度、支撑和 regulator 因子，不能再重复相乘；`Integration` 描述变量、域、测度与尚未消去的子积分。参数声明、约束、假设及解析上下文同样来自当前输入。需要处理已有的特定数学表示时，显式声明 `Input -> representationHead`。作者需要理解自己处理的数学表示，无须了解此前如何调度到这里。

可选的 `Prepared -> head` 要求准备结果有这个 head。普通模块可以省略它，直接返回数学关联表。

声明字段统一如下；使用缺省值时省略对应字段。未知字段和不相容的组合在编译时失败。

| 字段 | 契约与缺省值 |
| --- | --- |
| `Prepare`、`Evaluate` | 函数符号，成对声明；签名分别为 `[input, preparedContext]`、`[prepared]` |
| `Rule`、`When` | `Rule` 是替代准备／求值的延迟规则；`When` 是可选谓词符号 |
| `Input` | 输入表示的 head，默认 `Association` |
| `Target` | 输出目标的 head，默认 `BareIntegralEvaluationIR` |
| `Prepared` | 可选的准备结果 head；只与 `Prepare` 一起使用 |
| `Collection` | 可选的集合数学操作，含 `Prepare`、`Evaluate`、`Assemble` 三个函数符号；只与普通 `Prepare`／`Evaluate` 一起使用 |
| `Context` | 字符串字段名到构造器符号的关联表，默认空关联表 |
| `Structure` | 必要结构条件的关联表或非空关联表列表，默认无额外结构条件 |
| `Priority` | 整数，默认 `100`；同优先级按模块名排序 |

不声明 `Plan`、操作列表、来源 getter、worker 配置或完成状态。`Rule` 与 `Prepare`／`Evaluate`／`Prepared` 不能混用，`When` 只用于 `Rule`。

## 集合内共享计算

`Collection` 用于多个积分可以共享数学工作的模块。其 `Prepare[preparedList]` 消费各来源已经得到的准备结果，返回 `<|"Inputs" -> independentInputs, "Context" -> assemblyData|>`。`Evaluate[input]` 计算一个独立输入；框架按队列分发这些输入。`Assemble[assemblyData, results]` 接收按输入顺序排列的结果，返回与 `preparedList` 一一对应的 `IntegralReductionValue` 或 `IntegralReductionRemainder` 列表。各操作的真实错误照常传播。

框架在源流关闭、准入与普通求值完成后收集共享操作；普通求值产生的余项也先重新准入，因此可与直接进入同一模块的来源一起处理。集合装配后的余项继续使用同一来源上下文与循环检测。集合准备数据只在当前请求中存在，不成为阶段文件或持久化表示；模块不负责来源绑定或 worker 管理。单积分 `Evaluate` 仍须提供相同的数学行为。

## 返回值

已经完成解析积分时，返回：

```wl
IntegralReductionValue[IRScalar[expression]]
```

框架保留原输入的参数、来源与计算目标，并构造最终积分结果。作者不填写来源 ID、内容签名或完成状态。表达式必须已经完成积分，保留一般 regulator 参数及其 poles；裸数、Completed 标签、未求值积分或 regulator 展开不能冒充完成的结果。显式的解析分布或其他受支持解析对象也可以作为 `expression` 返回，不要求先转成数值。

若数学推导增加了仍然有效的解析语义，可提供第二个参数：

```wl
IntegralReductionValue[expression, <|
  "Conditions" -> conditions,
  "BranchConventions" -> branches
|>]
```

允许的字段是 `Parameters`、`Definitions`、`Conditions`、`BranchConventions`，各字段取列表；可以只写需要增加的字段。 解析值必须属于当前支持的数学表达式结构，字符串、布尔状态、无定义函数和未求值积分不能成为 Value。自由标量符号须由 Parameters 中的声明或 Definitions 中的显式 `symbol -> expression` 定义引入；定义右端也须有来源。框架将其与原解析上下文合并并拒绝冲突。证明过程中使用的初始收敛带，不应直接写成亚纯延拓后结果的额外参数限制。

完成明确的数学变换后若还有积分，返回：

```wl
IntegralReductionRemainder[remainingIntegral]
```

框架根据这个实际剩余积分重新检查适用模块，沿用来源和已准备的请求上下文。剩余积分必须明确表达变换后的核、域、支撑与处方；新的局部数学表示不需要手写来源读取接口。它也可以使用第二个参数增加解析语义。`Prepare` 可以在完成受检表示转换后返回剩余积分，让框架继续准入。

同一接续链中重复出现完全相同的准入状态或准备工作时，框架返回 `IntegralReductionCycle`，不重复执行该工作。这个检查只识别精确循环，不代替模块对数学变换进展的论证。进入框架的单来源表示适配器时，来源、目标和新增解析语义由当前继承上下文补齐；作者无需把这些记录复制到余项中。

显式 `ReduceBareIntegralCollection` 请求在当前模块交付值或余项时结束独立阶段，而完整 `EvaluateBareIntegralCollection` 请求继续求值。两者使用同一模块声明与数学实现；作者不维护阶段路由。独立阶段的合法未约化输入原样保留，实际错误仍失败。当前独立约化阶段只接受具备 `Expression`、`Integration`、参数、支撑和处方等完整字段的数学关联表余项；自定义 head 可在同次完整求值中接续，但独立阶段会以 `UnsupportedRemainingIntegralRepresentation` 失败。若新局部表示需要保存、跨内核继续和出具报告，须先实现其只读结构契约与无歧义数学记号；框架继承来源，不保存准备函数或执行回调。已完成值不会在后继请求中再次求值。

默认目标是完整 Bare 积分。处理特定表示间数学变换的模块可声明 `Target -> outputHead`，返回 `IntegralReductionValue[mathematicalFields, additions]`，其中第一个参数是输出表示的数学字段关联表。框架构造 `outputHead[sourceID, data]`，自动加入来源、目标和解析上下文；数学字段中不填写这些记录。这个接口用于单来源表示变换，只完成相应数学操作。新的局部剩余积分也可用自己的 head 和数据布局，通过 `IntegralReductionRemainder` 继承来源，无需写来源访问器。

## 不属于本形式与错误

`Prepare` 在当前积分不属于本模块的数学形式时返回 `None`，框架随即交给下一个候选；不附带原因。实际构造或计算出错时返回 `Failure`，执行失败终止本次计算。完整输入在候选裁剪字段前检查一次；准备结果和已执行结果中的嵌套错误也会传播，包括关联表键中的错误。

各阶段的返回契约不能互换：

| 函数 | 合法返回 |
| --- | --- |
| `Prepare[input, preparedContext]` | 已准备数学量、受检变换后的 `IntegralReductionRemainder`、`None` 或 `Failure` |
| `When[input, preparedContext]` | `True`、`False` 或 `Failure`；其他结果均为错误 |
| `Evaluate[prepared]` 或规则右端 | `IntegralReductionValue`、`IntegralReductionRemainder` 或 `Failure` |

形式判断只属于准入；开始执行后不能返回 `None` 请求换算法。需要重用的正规形在 `Prepare` 中计算一次，`Evaluate` 消费它们，不重新准入或重建公共上下文。余项应保留真实的尚待计算对象，不能只返回一个状态标签。

## 公共上下文与候选筛选

声明 `Context -> <|"MyGeometry" -> prepareMyGeometry|>` 可添加请求上下文字段。同名字段必须指向同一个构造器；公共字段的含义和构造器由同一数学所有者定义。只有调用者实际提供该字段时，框架才在请求入口执行一次 `prepareMyGeometry[rawFieldValue]`，然后把准备结果传给各源的 `Prepare` 和后继模块；声明字段不等于自动补入默认值。缺少计算必需的上下文字段时，`Prepare` 返回 `Failure`。构造或原始字段中的嵌套错误立即终止，各源仍须证明依赖自身域与假设的条件。构造器不读取源对象或当前 worker 状态，逐项函数只消费准备结果。

可选 `Structure` 只提供廉价的必要条件。例如源数学 `Association` 支持 `CutCount` 与 `LoopCount`；这些数量约束数学公式的输入范围，不是 RR/RV 或图的微扰圈阶。已有表示的可用字段见 [ARCHITECTURE.md](ARCHITECTURE.md)。不使用结构索引时可以省略该字段，全部适用性仍由数学准入决定。`Priority` 只排列重叠候选，不能跳过条件证明。

简单恒等式可以用 `Rule` 替代 `Prepare`／`Evaluate`：左端匹配 `{integral, preparedContext}`，右端返回数学值或剩余积分。可选 `When -> predicate` 必须返回 `True`、`False` 或 `Failure`。右端只在选中后执行一次；数学条件写在 `When` 中，不使用规则内 `/;` 或左端 `?`。需要复用证明或正规形时使用 `Prepare`。

现有参考文件：[ZeroVariable.wl](Kernel/Integration/Reductions/ZeroVariable.wl)（准备与结果）、[ZeroIntegrand.wl](Kernel/Integration/Reductions/ZeroIntegrand.wl)（`Rule`／`When`）、[IBPReduction.wl](Kernel/Integration/Reductions/IBPReduction.wl)（请求上下文字段与外部后端）、[SymbolicIntegration.wl](Kernel/Integration/Reductions/SymbolicIntegration.wl)（完整参数核与全维动量换元方程交给通用后端）。

跨模块的数学坐标必须作为输入的一部分显式交接：后继模块从数学表示的显式字段读取坐标，不引用生产模块的私有坐标符号；核、条件和坐标一致重命名后仍表示同一个数学问题。

有限标量参数积分的第三方能力还包括显式配置的 Wolfram SpecialFunctions 包：`FractionalIntegration.wl` 将有限区间及端点幂按 Riemann–Liouville 定义转换为该包的公开 `FractionalOrderD` 调用。它只构造输入并核对正性、端点可积性、主支和完整输出，不维护 Euler／Appell 求积公式。该包版本已发现错误的 MeijerG 约定转换，因此不消费其 MeijerG／FoxH 输出；原生积分器继续接收原问题。
