# 编写特殊约化模块

把一个约化的数学实现和声明放在 `Kernel/Integration/Reductions/YourReduction.wl`。这个目录只放模块文件；新增或修改后启动新的 kernel，框架自动加载。无需修改加载名单、路由表或并行代码。当前接口仍有真实扩展输入的待验收范围，见 [PLAN.md](PLAN.md)。内建模块和新增模块使用同一声明契约与缺省值。

模块解决的是当前积分的数学问题，路由完全按数学结构进行：结构索引给出候选，候选按优先级依次判断当前积分是否属于自己的形式，第一个接受的模块计算它。模块只回答“是本形式并计算”或“不是本形式”（`None`），不产生任何说明原因的对象。不能用测量名称、图号、RR/RV 或微扰圈阶替代数学结构。某个积分没有任何模块接受，说明流水线缺少对应的数学能力，应补充路由或模块，而不是在源码中记录原因。

## IBP master 求值模块

已经取得精确 IBP 关系后，使用独立入口 `EvaluateIBPMasters[problem, reduction, requirements]`；`requirements` 必须显式给出 `Normalization` 和 `KinematicConditions`。master 求值模块放在 `Kernel/Integration/MasterEvaluators/*.wl`，新 kernel 自动按文件名发现；模块通过 `ibpDefineMasterEvaluator` 声明整数优先级和一个三参数求值符号。该符号消费完整 `IBPReductionProblemIR`、当前 `IBPIntegralIR` 和已经合并族分支条件的 requirements，只能返回：结构不适用时的 `None`、匹配后真实失败的 `Failure`，或通过完整解析结果契约的 `FamilyIntegralEvaluationIR`。

路由会先验证 problem、reduction、签名、目标闭合和约化系数，再逐 master 调度。候选不得按 family 名、图号或 Example 识别输入，也不得把未求值积分、有限阶展开或数值拟合包装成完成值。全部 master 完成时返回值列表；部分结构尚无能力时返回 `IBPMasterEvaluationRemainderIR`，其已完成值和剩余 master 必须精确分割约化声明的 master 基。这个余项是实际未解数学对象，不是状态或失败说明。

生产 `IBPReduction` 对一个来源投影的每个 problem 调用同一入口。若只有部分 problem 完成，返回的 `IBPSourceEvaluationRemainderIR` 同时保存来源投影、已经得到的 Kira 约化、逐 problem 的 master 结果及外层积分数据；它可以进入显式约化阶段结果，也可以在以后新增求值模块后继续运行。接续只遍历 `RemainingMasters`，复用已有完成值和约化；若没有任何新值，准入返回 `None`，不得重新运行 Kira 或把同一余项当作进展。全部 master 完成后，来源重建先把 family 内部不变量符号还原成原 outer 动量的协变标量积，并在规范化代数时保持这些绑定 momentum 的身份；解析条件使用同一还原，随后才交给外层积分路由。

`FullyConstrainedMasslessPhaseSpace` 是普通积分模块，不是 master 识别器。它仅在一个正能无质量 outer 动量的一个光锥投影和全部横向投影已被 delta 完全固定、光锥基显式声明该投影零向量的正能时间定向，且每个加法分支的表达式与约束元数据精确同步时接受。它使用全光锥测度的 \(1/(2k^+)\) Jacobian；缺少时间定向、残留任意动量分布或出现两个在壳 delta 时均返回 `None`，交由其他数学模块处理。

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
| `Context` | 字符串字段名到构造器符号的关联表，默认空关联表 |
| `Structure` | 必要结构条件的关联表或非空关联表列表，默认无额外结构条件 |
| `Priority` | 整数，默认 `100`；同优先级按模块名排序 |

不声明 `Plan`、操作列表、来源 getter、worker 配置或完成状态。`Rule` 与 `Prepare`／`Evaluate`／`Prepared` 不能混用，`When` 只用于 `Rule`。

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

现有参考文件：[ZeroVariable.wl](Kernel/Integration/Reductions/ZeroVariable.wl)（准备与结果）、[ZeroIntegrand.wl](Kernel/Integration/Reductions/ZeroIntegrand.wl)（`Rule`／`When`）、[IBPReduction.wl](Kernel/Integration/Reductions/IBPReduction.wl)（请求上下文字段与外部后端）、[ScalelessIntegral.wl](Kernel/Integration/Reductions/ScalelessIntegral.wl)（逐动量 Lorentz boost／伸缩的无尺度判据）。

跨模块的数学坐标必须作为输入的一部分显式交接：后继模块从数学表示的显式字段读取坐标，不引用生产模块的私有坐标符号；核、条件和坐标一致重命名后仍表示同一个数学问题。
