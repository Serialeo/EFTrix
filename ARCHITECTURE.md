# EFTrix 架构：从物理声明到积分后的矩阵元

本文说明计算对象、物理信息如何进入计算、数学分支如何选择，以及各层如何协作。项目原则见 [AGENTS.md](AGENTS.md)，实施计划见 [PLAN.md](PLAN.md)，约化模块的编写契约见 [INTEGRAL_REDUCTIONS.md](INTEGRAL_REDUCTIONS.md)。

## 1. 计算的物理对象

EFTrix 是面向高圈的有效场论矩阵元计算框架。架构以一般圈阶 \(L\)、完整 cut 集合和一般维数下的解析积分为对象；具体积分恒等式的适用范围属于数学模块内部。物理模型决定自由度、相互作用、算符及其 EFT 缩放；计算请求指定量子修正阶数、观测方式、参数与正则化。SCET-II 是一个具体模型，通用图论、代数和积分算法只消费由模型展开得到的数学对象。

双插入计算将时间有序的源和反时间有序的共轭源用同一个物理中间态连接。对当前请求的圈阶 \(L\) 和 EFT 阶 \(p\)，裸矩阵元可以按计算职责写成

\[
\mathcal B^{(L,p)}[\mathcal M;\boldsymbol\rho]
 =\sum_{c\in\mathcal C_{L,p}}\sum_{a\in\mathcal A_c}
   \int_{\Omega_c}\mathrm d\mu_c\;
   \mathcal I_{c,a}(\ell,k)\,
   \mathcal M_c(k)\,
   \mathcal R_c(\ell,k;\boldsymbol\rho).
\]

这里 \(c\) 是一个完整的图及其物理 cut，\(a\) 是同一 cut 上源项、顶点规则和 Wilson 线附着的一次内部组装选择；\(\ell\) 和 \(k\) 分别表示独立虚圈动量与 cut 动量。\(\mathcal I\) 包含耦合、传播子、指标收缩、统计符号与对称因子；\(\mathcal M\) 是测量权重；\(\mathcal R\) 是实际进入被积式的正则化因子。积分域 \(\Omega_c\) 和测度 \(\mathrm d\mu_c\) 保留在壳条件、正能量支撑、运动学约束及归一化。

这个分解用于说明物理来源。进入积分层的表达式已经乘入测量、测度、支撑与 regulator 因子，数学模块不会再次相乘。一般维数及其他 regulator 参数 \(\boldsymbol\rho\) 保留到最终解析结果，连同极点、定义域和分支约定一起交付。

**Bare 的终点是全部原始贡献积分后的总和。** 它不执行 regulator 极限、Laurent 展开、区域减除、反项或重整化。EFT power counting 与 loop order 分别控制低能展开和量子修正；模型声明二者的物理含义，通用层不从圈数推断 EFT 缩放。

### 1.1 术语、基数与可见性

下表是本项目中这些词的权威含义。对象名称的单数形式不表示各层一一对应；尤其不能把一个物理 cut、一个执行任务、一个标量积分和一个积分族互相等同。

| 术语 | 权威含义 | 与相邻层的关系 | 默认可见性 |
| --- | --- | --- | --- |
| 物理 cut（`CutGraphIR`） | 一个前向图在 T／AntiT 两支之间的物理切分，以及由此确定的共同在壳中间态、分支归属和 cut 图身份。它定义“哪一个物理贡献”，但此时还没有完成积分。 | 一个前向图可以有多个物理 cut；一个物理 cut 的完整贡献可以需要多个内部积分任务。 | 可出现在物理报告中，以 cut 图、cut 粒子和物理分类表示。 |
| 完整 cut 贡献 \(\mathcal C_c\) | 同一 `CutGraphID` 的全部内部组装项、源积分、族积分、master 和外层积分完成后的精确和。只有这个对象才称为“该 cut 的结果”。 | 每个物理 cut 恰有一个完整 cut 贡献；它通常是多个积分的线性组合，不等于一个标量积分。 | 用户可见的物理结果；未完成时只能报告真实的剩余数学对象。 |
| realization（组装实现项） | 固定物理 cut 后，对编译得到的源规则、相互作用规则、Wilson 线槽位及附着方式所作的一次相容选择，由组装器产生一个瞬态被积式成员。它不是新的物理过程，也不是独立的科学结果。 | 一个 cut 可有多个 realization；相同积分上下文中的成员先精确相加，再形成源积分任务。realization 数不能用来计数物理贡献或积分族。 | 仅限内部调度与开发诊断；不进入常规报告、阶段科学产物或最终结果。 |
| 源积分任务（`IntegralTaskIR`） | 将一个 cut 中具有同一积分变量、域、测度、支撑、处方和外层结构的成员聚合后形成的精确计算封装。其 `Expression` 可以是一个和式，因此名称中的 task 不表示“一个标量积分”。 | 一个 cut 可以产生一个或多个 task；一个 task 投影后可以为零、属于一个族，或分解为多个族问题。task 通过 cut 签名回联物理 cut。 | 内部执行对象；只可在显式请求的低层阶段数据或开发诊断中出现。 |
| 族投影分量（`IBPFamilyProjectionIR.Components`） | 一个不依赖族积分动量的外部因子、一个 IBP 标量积分的有限多项式，以及可选的精确参数积分绑定。通常它是线性组合；仅当积分变量、被积式、cut／处方和测度已严格分成独立 loop blocks 时，一个单项才是各 block 积分的乘积。若源是 (E_1L_1+E_2L_2)，它保存两个分量，而不会把 (E_i) 塞进普通标量系数。 | 一个 task 可产生多个投影分量；全部分量引用该投影实际构造的族问题，约化和 master 代入后按原外部因子、独立 block 乘积及参数积分精确回装。 | 内部数学数据；显式投影或约化阶段可以查看。 |
| 非 IBP 结果（`NonIBPOutcomes` 中的 `IntegralReductionOutcome`） | 在族投影前已经由通用积分路由确定的真实结果：严格零是 `Value`，没有内层族积分而只剩外层变量的是 `Remainder`。它不是投影失败或被丢弃的任务。 | inventory 的每个输入恰由 `SourceRecords`、`NonIBPOutcomes` 或 `FailureRecords` 之一覆盖；`ProjectionCount` 只计实际尝试并建立的族投影。 | 内部路由与来源回装数据；常规物理报告只展示其最终 cut 归属。 |
| IBP 标量积分（`IBPIntegralIR`，记为 \(I_{f\boldsymbol\nu}\)） | 固定积分族 \(f\) 中由整数指标向量 \(\boldsymbol\nu\) 指定的一个格点积分；符号基准幂另由族数据携带。 | 一个 task 通常含多个标量积分的精确线性组合；严格独立的 loop blocks 可形成不同 family 积分的乘积。同一标量积分也可从多个 cut 获得不同系数。 | 数学中间对象；不作为物理 cut 结果展示。 |
| IBP 族问题（`IBPReductionProblemIR`） | 一套固定的 loop／external 动量、分母坐标、cut mask、极点处方、测度语义和目标标量积分集合。族是容纳许多指标积分的坐标系统，不是一个积分。 | 一个 task 可以因和式、部分分式或不同分母闭包产生多个族问题；一个族问题通常含多个 target integrals。 | 仅在显式约化阶段或开发诊断中可见。 |
| 代表族／公共族 | 在保持测度、支撑、cut mask、处方、外动量身份和解析条件的精确变量映射下，若干 IBP 族问题的等价类及其规范代表。 | 多个 task、多个物理 cut 可以映射到同一代表族，也允许一个代表族只有一个成员。物理 cut 不“装在族里”，而是通过系数 \(A_{cf\boldsymbol\nu}\) 指向族中的积分。 | 内部数学组织；常规物理报告不得用代表族数量代替 cut 数量或完成度。 |
| IBP `Cut` 字段／cut mask | 与族分母一一对应的 reverse-unitarity 二进制标记，说明哪些分母表示 cut delta。 | 它属于一个族的积分定义，不是 `CutGraphIR`、`CutGraphID` 或完整物理 cut 贡献。 | 内部数学数据；显式约化输入中可以查看。 |
| master integral | IBP 关系选出的标量积分基元素。master 身份本身不是解析积分值；只有边界、分支和解析延拓全部确定后才得到 `FamilyIntegralEvaluationIR`。 | 多个目标积分和多个 cut 可以共享同一个 master；各 cut 的系数必须分别保留到回装完成。 | 可出现在显式约化结果中；常规最终物理报告只展示代入完整解析值后的 cut 与 Bare 结果。 |
| 裸矩阵元（`BareMatrixElementIR`） | 当前请求的全部完整 cut 贡献在一般维数和 regulator 下的积分后精确总和。 | \(\mathcal B=\sum_c\mathcal C_c\)。任何内部计数都不能替代完整 cut 覆盖与积分完成。 | 最终用户结果。 |

各层的精确关系是

\[
  \mathcal K_c=\sum_{r\in\mathcal R_c}\mathcal K_{cr},
  \qquad
  \mathcal C_c
   =\sum_{t\in\mathcal T_c}\mathcal E_{ct}
   =\sum_{f,\boldsymbol\nu}
      A_{cf\boldsymbol\nu}\,I_{f\boldsymbol\nu},
  \qquad
  \mathcal B=\sum_c\mathcal C_c.
\]

其中 \(\mathcal K_c\) 是 cut \(c\) 的积分前完整核，\(\mathcal E_{ct}\) 是内部 task \(t\) 所代表的精确积分贡献，\(\mathcal R_c\) 和 \(\mathcal T_c\) 分别是内部 realization 与 task 集合；这些内部划分在精确聚合和回装后消失。完成度只能按物理 cut 的完整来源覆盖和实际积分结果判断，不能从 realization、task、family problem、代表族或 master 的数量推断。

上式以连通积分 block 的线性项作简写；若一个 task 已严格分解为独立 blocks，对应项是 \(A_{c\alpha}\prod_{b\in B_\alpha}I_{f_b\boldsymbol\nu_b}\)。各因子分别约化后仍按原乘积回装，不能把它改写成不同 family 之间的线性和。

常规用户输出只使用物理请求、前向图／物理 cut、完整 cut 贡献和最终 Bare 等科学概念。realization 编号、task 编号、worker、调度 stage 和 family class 编号只属于内部日志；错误报告应定位物理 cut 并展示尚未处理的数学结构，不以这些内部编号解释物理结果。用户明确请求分阶段约化数据时，可以查看标量积分、族和 master，但这些对象必须标明为数学中间结果。

## 2. 自动化主流程

用户给出物理声明后，框架负责把它逐步变成可积分的数学对象。下图的箭头表示物理与数学数据的交接；串行和并行执行使用同一条链。

```mermaid
flowchart TD
    Model["EFT 模型<br/>场、相互作用、算符与 power counting"] --> Resolve["展开本阶物理规则<br/>确定源、耦合预算与共轭约定"]
    Request["物理请求<br/>圈阶、测量、运动学、regulator 与 Bare 目标"] --> Resolve
    Resolve --> Graphs["生成前向图并枚举物理 cut"]
    Graphs --> Momentum["建立 cut 与两分支的动量基<br/>将测量和运动学约束作用于当前 cut"]
    Momentum --> Kernel["组装每个物理组合<br/>收缩颜色、旋量与 Lorentz 指标"]
    Kernel --> PhaseSpace["物化正则化因子<br/>处理在壳条件、测度与支撑"]
    PhaseSpace --> Sources["形成完整源积分集合<br/>分离外层测量与内层族积分"]
    Sources --> Families["全部源映射到公共积分族<br/>按相同族积分精确合并系数"]
    Families --> IBP["对合并后的目标执行 IBP<br/>得到 master 基与总系数"]
    IBP --> Integrate["master 解析求值<br/>完成外层测量积分"]
    Integrate --> Assemble["核对完整来源覆盖<br/>合并解析上下文与最终表达式"]
    Assemble --> Bare["积分后的裸矩阵元<br/>保留一般维数与 regulator 依赖"]
```

主入口 `CalculateBareMatrixElement` 负责整个请求。生图确定完整 cut 集合，组装与族投影可以流水执行；全部源映射到公共积分族并精确合并同类项后，才形成 IBP 的目标集合。后续解析计算以 master 及其总系数为对象。

物理输入的权威来源分为三类：

| 输入 | 回答的物理问题 | 在流水线中的作用 |
| --- | --- | --- |
| 模型与源算符 | 有哪些场与相互作用，计算什么矩阵元，各结构如何随 EFT 参数缩放？ | 生成本阶规则、源发射、共轭、cut 与区域声明 |
| 测量与 cut 态运动学 | 对哪些中间态求和，测量哪些动量组合，保留哪些约束？ | 生成测量权重、delta 约束、正能量与剩余支撑 |
| 请求、参数与正则化 | 取哪一圈阶和目标，参数在哪个域，如何定义发散积分？ | 确定微扰预算、参数假设、实际 regulator 核和最终解析语义 |

参数的质量维数、定义域与假设在声明处确定。编译将缺省约定展开，并从模型的耦合阶规则得到本阶预算；当前编译采用模型的领头幂规则和 T／AntiT 双源结构。用户入口不包含内部积分算法的路线选择。

实现位置：[请求解析与编译](Kernel/Calculation/SpecificationResolution.wl)、[问题编译](Kernel/Calculation/MatrixElementCompilation.wl)、[完整请求编排](Kernel/Calculation/Bare/Requests.wl)。

## 3. 从前向图到一个完整 cut 贡献

前向图把两个源及其相互作用放在同一拓扑中。物理 cut 将它分成 T 与 AntiT 两支：同一支内的未切线形成虚传播与圈动量，跨支的 cut 线对应中间态粒子，并带在壳测度和物理状态求和。

```mermaid
flowchart LR
    G["同一前向图的物理 cut"] --> T["T 分支<br/>源、相互作用与虚传播"]
    G --> A["AntiT 分支<br/>共轭源、相互作用与虚传播"]
    T --> X["共同 cut 态 X<br/>在壳动量、正能量、颜色与极化求和"]
    A --> X
    X --> C["完整 cut 贡献<br/>测量权重 × 两分支的收缩表达式"]
    C -.-> Label["Born 相对分类<br/>仅用于报告与贡献元数据"]
    Born["显式生成的同通道 Born 图及其 cut"] -.-> Label
```

图中两支在 cut 态处合流表示共同的指标与态求和，并非先独立积分两支。动量路由同时处理 cut、T 与 AntiT 动量基；测量和守恒约束使用这份路由，避免同一个物理动量在不同阶段被重新解释。

R／V、RR／RV／VV 是完整贡献相对于显式 Born 通道的分类。cut 粒子总数不等于附加发射次数，未切传播子条数不等于虚圈数。没有明确 Born 参照时保留图的结构信息，不猜分类；分类结果不参与积分路由。

QGRAF 只负责由当前规则生成组合拓扑。机器输出只含图号、符号、对称因子、顶点别名，以及传播子的场别名和端点；解析器检查外部输出的语法、引用和辅助桥拓扑。框架随后把输出还原成前向图、构造物理 cut，并使用模型的场、共轭和 cut 规则赋予物理意义。后端为零发射源使用的辅助连接只属于图生成协议，不进入物理中间态。cut 方案显式声明 `AmputatedCutLegs`：为真时 cut 粒子是截断的外态，在以一条辅助边闭合 T／AntiT 转移动量的图中与某条 cut 边串联的未切边即外腿传播子，含它的 cut 不构成贡献；在壳留数由模型声明（SCET-II 无质量粒子在维数正规化下为 1，由 `SCETIICutScheme` 给出）。`VanishingSourceSubgraphs` 为真时，只经单个源顶点与其余部分相连、不含其它源和 cut 边的纯虚子图（含源顶点自圈）净动量为零、无外部尺度，含它的 cut 不构成贡献；这同样是模型声明（无质量场与光锥 Wilson 线）。

`GraphGenerationResult` 只交付有物理 cut 的前向图，在 `ForwardGraphs` 中各存一份；没有保留 cut 的图在生图阶段结束，不进入下游。cut ID 的首项是前向图 ID，不在 cut 数据中再复制整图或 ID。需要前向拓扑、cut scheme 和图权重的下游操作从同一结果取得。前向图 ID 的末项是 QGRAF 图号，故不另存图号溯源字段。QGRAF 原始行、原始动量名与解析时的溯源记录不进入图阶段产物；规范顶点／边标签、cut 粒子、规则身份和数学规范内容仍由 cut 持有。分类直接使用生图阶段给出的 cut 粒子与贡献元数据，不重建 cut 或重新规范化；后续阶段也不复核上游保存的候选规则集合。

实现位置：[生图阶段](Kernel/Calculation/Graphs/Generation.wl)、[物理 cut](Kernel/Calculation/Graphs/Cuts.wl)、[Born 相对分类](Kernel/Calculation/Contributions/BornClassification.wl)、[动量路由](Kernel/Mathematics/Graphs/MomentumRouting.wl)。

## 4. 从图得到积分核、测度与支撑

### 4.1 顶点与源的展开

同一拓扑可以对应多个源项、顶点实例和 Wilson 线附着组合。组装器按本阶耦合预算准备这些选择，并逐个物化组合，不先构造所有选择的笛卡尔积。它将传播子、顶点、测量和 cut 测度装配成实际被积式。

Grassmann 配对决定费米统计符号。AntiT 的伴随同时作用于指标与非交换乘积的顺序；Wilson 线方向及其伴随共同决定发射次序、耦合符号和极点处方。这些信息在规则展开和组装时确定，不能在得到标量核后按图的标签补入。

颜色、Dirac 与 Lorentz 运算由共同数学层执行。代数化简只分配参与当前收缩的和式，固定点迭代持续到表达式稳定；闭合 Clifford 网络可交给显式配置的 FORM。开放矩阵链保持其顺序，不使用迹的循环性质。

一次完整代数约化中，相同因子列表的乘积正规形由各子系统复用；键包含完整因子及其空间声明，复用表在调用返回、失败或中止时释放。不同请求不共享该表，重复的测度和分布因子仍保留，未证明非零的基底不提前抵消正负幂。

### 4.2 正则化与相空间

正则化声明必须成为被积式或测度中的实际因子。例如快度处方可给出 cut 动量的解析幂，或通过复位移产生指数阻尼。参数符号、假设和处方随数学对象向后传递。

族构造保留协变的在壳测度、守恒 delta 和正能量支撑。从实际测量与 regulator 表达式确定需要固定的动量组合，通过插入 delta 恒等式将这些组合分离为外层积分变量。内层保留待约化的虚动量与 cut 动量；二者耦合时进入同一个族问题。

约束消元和坐标替换同时变换核、测度、Jacobian 与支撑。生产源只参数化显式 cut-state 约束实际涉及的 cut 动量；未受这些约束的 cut 动量保持全维在壳表示，不能因同一贡献还含有其他受约束 cut 动量而一并降维。已经消去的自由度不能重新充当独立族动量。积分域独立保存，被积式代数收缩为零不会使域的定义消失。源积分携带这些完整数学数据，随后统一进入族投影与系数合并。

光锥基必须显式声明哪些零向量为未来指向；单纯的零模、归一化和投影名称不足以消去正能 theta。当一个无质量正能外层动量的一个正光锥分量和全部横向分量被独立 delta 精确固定，且表达式中的约束、在壳 delta、正能 theta 和测度与该元数据逐一相符时，通用外层模块按 \(\mathrm d^Dk\,\delta_+(k^2)=\mathrm dk^+\,\mathrm d^{D-2}k_\perp/(2k^+)\) 直接求值。该消元可以作用于多个外层动量中的一个，其他动量和声明参数积分继续保持绑定；余项同步当前约束、测度和动量基，标量测度权重保留在被积式中。两个耦合的在壳 delta 通常仍留下 \(D-2\) 维角积分，不属于这个完全固定形式。

### 4.3 区域展开是独立的物理操作

相空间约束消元不改变 EFT 区域；区域展开则根据模型声明的缩放取指定低能极限。区域操作同时展开积分核、测度与支撑。zero-bin／overlap 的组合系数由重叠子集的容斥关系确定，不由积分结果是否为零决定。

```mermaid
flowchart LR
    S["定义完整的相空间贡献"] --> B["原始源积分<br/>进入 Bare 主链"]
    S --> R["显式区域请求"]
    Scaling["模型的 scaling 与 overlap 声明"] --> R
    R --> Expand["同步展开核、测度与支撑"]
    Expand --> Regions["区域贡献与容斥系数<br/>供显式区域计算及诊断使用"]
```

Bare 终端接收未作区域减除的源。区域贡献不会因为含有相同的核或相同的图号而自动混入 Bare 总和。

实现位置：[被积式组装](Kernel/Calculation/Integrands/BareAssembly.wl)、[源生产](Kernel/Calculation/Bare/Sources.wl)、[正则化物化](Kernel/Calculation/Integrands/CutPhaseSpaceRegulators.wl)、[相空间处理](Kernel/Calculation/Integrands/CutPhaseSpace.wl)、[区域展开](Kernel/Calculation/Contributions/RegionExpansion.wl)、[区域组合](Kernel/Calculation/Contributions/RegionSubtractions.wl)。

## 5. 数学路由：为族约化构造精确表示

积分层处理的是“表达式＋变量与域＋假设＋支撑＋处方”。图号、模型名、R/V 分类和物理圈阶不构成算法选择条件。同一数学形式由同一个模块处理，即使它来自不同 EFT 或不同观测量。

表示变换将各源写成外层权重与内层族积分的有限表达式；连通 loop block 内是线性组合，严格独立的多个 block 按积分乘积回装。测量依赖总动量时固定总动量，依赖单个被测粒子时保留该粒子的动量；选择来自实际表达式。只有不依赖内层积分变量的因子才能移到外层。

```mermaid
flowchart TD
    S["完整源积分集合"] --> Separate["根据实际测量与 regulator<br/>精确分离外层变量和内层积分"]
    Separate --> Form{"内层核可直接写成<br/>族积分有限表达式？"}
    Form -->|"可以"| Project["构造全维积分族<br/>cut 使用 reverse unitarity 表示"]
    Form -->|"需要变换"| Transform["执行适用的精确表示变换<br/>保留原测量、regulator 与处方"]
    Transform --> Form
    Project --> Canonical["识别等价族并映射到代表族"]
    Canonical --> Combine["全部源按相同族积分<br/>精确合并系数"]
    Combine --> Reduce["合并后的目标集合进入 IBP"]
```

数学分支服务于表示变换和族构造。虚传播子、cut 分布与 eikonal 分母保留各自的数学语义，进入同一条约化链。含符号非整数幂的 regulator 不能被改成整数幂，也不能为适配后端而更换物理处方；相应变换必须保留其精确指数与解析定义。

模块按实际形式、变量和域选择，准备阶段计算后续所需的正规形与变换数据，执行阶段直接消费。发生真实错误时保留原始数学问题并传播错误，不将其当作零。严格零被积式和显式常量在代数处理中化简；无尺度积分为零则须来自适用的亚纯积分恒等式或族约化。

族映射与系数合并作用于全部源。源编号只用于追踪输入与线性映射，既不决定数学分支，也不要求后续给出单源积分值。局部积分恒等式的条件属于数学模块内部，不构成整个请求的圈阶限制。

同一次分解中的相同递归分母状态只求一次单位分子变换，活动分母集合的仿射依赖关系同样共享。相同初态之外，递归内部再次到达的状态也复用；恢复各来源系数与分子之后，仍对完整数学对象作精确重建。符号参数化不重复执行下一普通部分分式步骤的工作。

职责对应：[数学输入](Kernel/Integration/Tasks/MathematicalInput.wl)、[表示变换](Kernel/Integration/Representations)、[族投影](Kernel/Integration/IBP/FamilyProjection.wl)、[族集合](Kernel/Integration/IBP/FamilyInventory.wl)、[族等价关系](Kernel/Mathematics/IBP)。

族投影的仿射坐标转换按线性性处理稀疏单项式基：在同一次子族转换中，相同分子与分母整数幂只转换一次，相同系数行共享转换结果，相同系数和只化简与检查一次。按参数标记拆分积分组合时，相同组合共享拆分及重建检查；各来源分量仍按原顺序恢复自己的 marker、外因子与积分绑定。坐标逆变换、Laurent 重建、系数抵消及 cut 指标检查仍作用于实际数学对象。共享的基与系数表仅是求解过程中的局部数据，不增加 IR head、持久化格式或跨运行缓存。

## 6. 公共积分族、主积分与外层测量积分

### 6.1 全部源的族表示与系数合并

积分核投影先分离不依赖族积分动量的因子，再建立独立标量积坐标。对 \(L\) 条族积分动量和 \(E\) 条独立外动量，坐标空间包含 \(L(L+1)/2+LE\) 个 loop–loop 与 loop–external 标量积。分母关系、分子标量积和归一化全部进入每个连通 block 的精确线性组合。若实际 target 使用的分母、cut、符号基准幂或其他 loop 依赖把两个动量连接起来，它们仍是同一个 block；只有跨块辅助坐标在所有 target 中均为零、各块各自形成完整坐标基且测度可分时，才把原积分写成 block 积分的乘积。

外部因子与圈积分核的分离是有限线性分解，不要求把整个源表达式全局展开。相空间 delta、theta 或其他不含族积分动量的结构保留在 `Components.ExternalFactor`；`IntegralCombination` 是普通精确系数与 `IBPIntegralIR` 构成的有限多项式，每个单项至多含同一 family 的一个积分原子。跨 family 乘积只由上述独立 loop-block 分解产生，不能从 family 名不同推断。逐 block 处方规范化若翻转线性分母 \(P+i s0\)，须同时按整数指标回装 \((-1)^n\)；二次壳和符号基准幂不作这种翻转。若符号幂分母在标量积坐标中相关，则先在明确的初始收敛域使用 Euler／Feynman 参数恒等式合并相关分母；参数变量、区间、Gamma 权重、收敛条件和亚纯解析延拓随该 component 保留，并在族积分求值后作为真实的 `IRDeclaredIntegral` 回装。

在满足对应分布条件时，reverse unitarity 将 cut 的在壳 delta 表示为带 cut 标记的形式传播子。正能量方向和原始测度仍是积分定义的一部分。cut 标记不能在普通分母消去或部分分式中丢失；线性 eikonal 分母和二次传播子的极点处方也必须一同进入族。

不同源的族通过保持外动量身份、cut、处方及测度的映射归到代表族。公共积分族可以有多个：没有精确等价映射的族分别保留，不能仅因分母形状相似而合并。外层变量、积分域和权重也须经过一致变换，保留不同测量对系数的影响。

用 \(c\) 标记物理 cut，\(t\in\mathcal T_c\) 标记属于该 cut 的内部 task，\(f\) 标记代表族及其积分上下文，\(\boldsymbol\nu\) 标记分母指数，\(q\) 表示外层变量。投影先在每个 cut 内计算

\[
 A_{cf\boldsymbol\nu}(q)
   =\sum_{t\in\mathcal T_c}A_{ctf\boldsymbol\nu}(q),
 \qquad
 \mathcal C_c
   =\sum_f\int_{\Omega_{cf}}\mathrm d\mu_{cf}(q)\,
      \sum_{\boldsymbol\nu}
       A_{cf\boldsymbol\nu}(q)I_{f\boldsymbol\nu}(q),
 \qquad
 \mathcal B=\sum_c\mathcal C_c.
\]

式中的外层变量与测度按 cut 和族上下文确定，维数、regulator 和其他参数依赖省略未写。系数包含外层测量权重及投影产生的归一化。具有相同外层上下文时，请求级总系数 \(A_{f\boldsymbol\nu}=\sum_cA_{cf\boldsymbol\nu}\) 只是由逐 cut 系数矩阵派生的数据，不能取代它。**IBP 的输入是各代表族全部非零目标积分的并集，每个目标只约化一次；逐 cut 系数在约化关系上分别作用。** 同一 cut 内及跨 cut 可精确抵消的项按相应系数和消去，真实物理发散仍由原 regulator 定义并保留。

这里的单积分线性式同样只表示一个连通 block；独立 blocks 使用上一节的乘积单项。IBP 关系逐因子代入，随后在该单项内相乘，不把乘积本身提交给单 family backend。

族规范化固定 `ExternalKinematics` 声明的外动量身份，按实际多项式的带符号置换不变量划分 loop 组，仅在同组内枚举排列，并检查 loop 的符号翻转。分母、处方、正能 cut 动量和条件共同变换；规范数据保留 `LoopSourceSigns` 与 `ExternalIdentities`，逆映射按带符号的单位 Jacobian 变换执行。相同 core 的规范结果只在本次 inventory 构造内共享，不建立跨运行缓存。不能据此推断一般仿射 loop 位移已全部识别；未识别的等价表示仍分别保留。

进入 inventory 前，同一来源、完全相同外因子和参数域绑定的分量先精确相加，删除系数为零的目标。不同外层域、不同 cut 的结果不能因此丢失；随后按各来源非零目标的并集约化。完全相同的目标格点只提交一次，族内部其他对称性仍由精确族映射和 IBP 后端处理。

### 6.2 IBP 与 master 的解析求值

```mermaid
flowchart TD
    Targets["公共积分族<br/>合并后的目标与总系数"] --> Reduction["求解 IBP 关系"]
    Reduction --> Coefficients["代入总线性组合<br/>按相同 master 再合并系数"]
    Coefficients --> Masters{"结果含主积分？"}
    Masters -->|"含有"| Evaluation["master 解析求值<br/>运动学、边界条件与解析延拓"]
    Masters -->|"不含"| Reduced["精确代数结果"]
    Evaluation --> Restore["代回 master 总系数<br/>保留外层权重与积分域"]
    Reduced --> Restore
    Restore --> Remaining{"是否仍有外层积分？"}
    Remaining -->|"有"| Outer["对完整 master 线性组合<br/>执行外层测量积分"]
    Remaining -->|"无"| Value["完整请求的解析表达式"]
    Outer --> Value
```

积分族约化与主积分求值是两个独立的数学职责。IBP 给出

\[
 I_{f\boldsymbol\nu}
   =\sum_a r_{f\boldsymbol\nu a}M_{fa},
 \qquad
 C_{cfa}(q)
   =\sum_{\boldsymbol\nu}
       A_{cf\boldsymbol\nu}(q)r_{f\boldsymbol\nu a}(q).
\]

\(r\) 是精确约化系数，\(C_{cfa}\) 是物理 cut \(c\) 投影到 master 基后的系数；在外层上下文相同时，\(C_{fa}=\sum_cC_{cfa}\) 才是请求级派生总系数。主积分保留完整 loop 与 cut 结构、测度、处方和正能量支撑；IBP 不会把一个多圈积分自动变成低圈积分。

当某条未切传播子携带符号代数幂时，族把指数拆成基准幂 \(b_i\) 与整数晶格偏移 \(n_i\)。`SymbolicIBP` 按传播子位置保存 \(b_i\)，`IBPIntegralIR` 只保存 \(n_i\)，实际幂为 \(b_i+n_i\)；传播子重排、族等价映射和正规化恢复都使用这份合成指数。Kira adapter 将其原生翻译为 `symbolic_ibp` 及对应的 `b(position-1)`，其他不具备该协议的后端不接收这种族。

master 求值给出 \(M_{fa}\) 的解析表达式，并确定边界常数、定义域、分支与解析延拓。微分方程方法对运动学不变量求导，包含传播子中显式出现的不变量及外动量 Gram 关系的变化；导数目标通过同一 IBP 能力入口约化。局部构造器从传播子中选择满秩标量坐标，允许冗余分母；按精确秩补充独立 master，保持原基并用变换矩阵恢复连接，不把后端换基当作基数增长。多变量连接当场检查精确相容性。精确 DE 适配器接收闭合系统和完整边界数据，调用当前 Wolfram runtime 的 `DSolveValue`；生产 master 候选以整组基接入自动 DE：收到完整 problem、已有 reduction、已完成成员、requirements 和 execution 后，只构造一次共享系统。已有约化覆盖全部导数目标时直接使用；未覆盖时才提交同一基下的新约化。只有实际求解证明它需要规范变换时，Libra 才以显式 `ExpansionDimension` 做 Fuchsian／规范基变换并检查方程恒等式；若原系统可直接求解，master 主线不保留 Libra。AMBRE／MB 可以在全部围道被解析消去时直接给出完整表达式，也可以提供边界；仅生成 MB 表示不是求值结果。

DE 闭合采用增量计算：准入的局部传播子坐标、导数多项式与初始导数行显式传入执行；扩基只增加新成员的导数。后端接收缺失目标及用于换基的当前 master 成员，旧非 master 导数目标不重复提交。旧系数通过当次后端给出的基映射精确转移后再与新规则合并，闭合、秩及重叠关系不符均传播真实错误；不依赖后端继续选择同名 master。最终按不同积分提取系数行，以多右端 `LinearSolve` 恢复连接并回代矩阵恒等式及相容性。索引仅存在于本次构造，已有约化已经覆盖的目标不重新执行后端。

同次整基操作按活动分母集合与精确锚点共享 cut 几何；不同的 cut 阶数及符号幂只绑定各自的积分数据。条件检查不构造完整角积分核或 Riesz 立方体辅助指数，准入只保留紧凑边界数据，已知成员消元后才生成未知成员的边界输入。坐标构造器和表只由本次数学调用持有，退出时清空；仍被结果引用的临时符号不提前删除。 Riesz 换元按虚度和分数坐标收集为多项式，仅化简其外部标量系数，避免原生化简缓存持有新生成的坐标。

解析后端按族或完整边界值问题批量执行。直接 master 的独立输入共用一个进程，公共字段按精确相等传输一次；DE 的必要边界和系统求解也在一个进程内完成，条件与单侧极限原样交接。首个错误停止后继工作，必要边界未解则不启动 DE；不同成员的条件不混用，完成值和余项的现有契约不变。包在本批次内按需加载一次，进程、流和临时目录不跨请求复用。显式 `TimeConstraint` 覆盖整批启动、加载和计算，缺省无限；不按成员数隐式扩大截止时间。

`Kernel/Backends/ExactDifferentialEquations.wl` 的私有适配器消费局部方程、待求函数、变量、全部边界方程和解析条件，直接调用 `DSolveValue`。有限单侧边界保持为带方向的 `Inactive[Limit]`，不改成奇点处的点值。适配器按该边界作精确仿射坐标变换，由 `DSolveValue` 求一次通解，再用同一引擎的 `Limit`／`Solve` 固定全部常数。显式一阶系统由原生有向图算法识别耦合块；仅当各边界不跨块耦合时按依赖顺序求解，否则仍整体求解。有限极限按常数线性拆分前必须确认各系数极限有限；若系数发散，则以已证明模长趋于无穷的系数归一化整个组合，取得允许发散模式相消的必要关系，再反复代回原始边界。暂时未解析的边界会在其他关系固定常数后重试；原方程和全部原始边界最终仍须精确回代。HYPERDIRE 的 `pfq.m` 由显式 backend 配置在隔离进程中加载；它将一般参数下相差整数的超几何函数约化到共同基；适配器在参考基及其单步整数邻居中选择函数数目和表达式较小的结果，保持无关乘法系数在多项式化简外。EFTrix 只转换记号与参数坐标，全部相邻关系由包生成，用于原方程回代和实际求积核的化简。边界极限保持常数的主支，并将超几何函数换成 Gamma 因子与原生 regularized 函数的等价表示，避免把 Gamma 参数条件混入坐标极限。原生通解先用不依赖未求积项的边界固定常数；必要的 inactive 求积和求和交回同一 Wolfram 引擎执行后，再固定剩余常数，不把未求积项提前交给 `Limit`。可由边界消去的求积项不会提前被拒绝；输出仍必须消去全部待执行积分、隐式根、任意常数及截断展开，并精确满足原方程与全部边界。无法完成时返回 `None`，实际错误返回 `Failure`，不生成状态或证明对象。

极限和求积复用属于一次求解的局部数据，不是全局缓存。精确 DE 通过显式局部回调在各块、常数拟合和最终检查之间共享相同表达式、端点、方向选项与完整假设下的极限；未变化边界只按其实际依赖的待定常数复用关系。隔离 runner 以另一个局部回调共享相同定积分，保留积分次序、嵌套绑定、自由端点及全部条件；绑定重命名不捕获同名外部参数。不同假设、区间或极限方向不合并。所有原方程与边界检查保留，未求完积分保持真实余项，错误停止后继计算；局部表与回调在返回、失败和中止时释放，数学 IR 和阶段文件不增加字段。

`PositiveCuts.wl` 从原二体 cut 构造虚度、角测度、质量导数与正能 θ 支撑。对于可化为单个角方向的无质量核，`ibpPositiveCutRieszData` 改用原未来锥的归一化幂分布：先在辅助指数实部为正的域，将完整正锥区域映到单位立方体，再由 Wolfram `Integrate` 消去积分、`Limit` 特化辅助指数到 cut 阶数。维数和物理 regulator 不取极限；未切分母的负底数幂不被拆开。仿射因子的端点符号条件来自当前核，允许端点零而不跨越内部零点。局部 `ibpSolveAutomaticDifferentialSystem` 自动寻找常数化位置、共享构造 DE，并把边界和原 DE 交给同一后端。整基 `Differential` 候选通过该例程求解已具备完整联合域的族。当前完整图表要求 cut 动量与 Gram 在参数变化中固定、未切因子对所选参数仿射，且从原积分常数化锚点到当前参数的区间上同号、严格无零；这些条件来自各因子的角常数与 Gram 范数。准入在任何后端执行前检查全部基成员和实际导数目标的共同锥收敛域。超出此图表的输入仍由其他适用表示处理，内域解不能冒充全分布结果。正式符号候选对纯锥卷积及单个光状投影核已从原 Riesz 家族导出联合收敛域，将完整闭式、正能支撑和联合亚纯延拓写入现有完成结果；缩放和方向系数须独立于外部 Gram 不变量，切系数的符号与实数条件保留在结果域中。`ibpPositiveCutIntegralData` 只按完整数学域选择表示：Riesz 域若与当前条件矛盾，继续检查原简单壳测度的角积分域；不能因一个表示的空域而拒绝原积分。多个光状方向、同号仿射权重和简单双 cut 从原角核建立联合收敛域。若存在球面上退化的仿射因子，且显式配置 FeynCalc，则以该因子代数确定立体投影的极点，连同完整球面 Jacobian 和径向测度转成普通欧氏二次分母，再交 FeynCalc；此处不求积分值。否则原角核、质量和 cut 归一化交给 Wolfram `CutIntegral`。外部动量相关的空间 Gram 正性只放入 timelike 图表条件；结果的联合收敛域不限制绑定外动量的积分范围。后端先用原生 `Factor`、`Refine`、`Simplify` 整理质量特化后的原角核，再调用 `Integrate`；全部角域、主支与未被条件消去的 θ 因子保留。高阶 cut 仍由 Riesz 分布表示求值。未消去角积分的输出仍不算完成。

参数化生成的区间假设与参数维数来自同一声明，投影将它们带入 problem 的 `Parameters`／`BranchConditions`，供 master 后端使用。构造解析边界时，固定坐标的原区间和退化系数非零条件不代入锚点；保留其余参数条件，并由原积分在锚点重新构造坐标域。原积分区间不作为禁止解析延拓到该区间外边界的关卡。

`FamilyIntegrals.wl` 从传播子系数和外动量 Gram 关系构造独立参数方向与实际不变量，质量维数由声明及精确齐次方程确定；不能唯一推导的权重不猜测，光状方向不被一律赋予动量的维数。正尺度换元保留全部 loop 测度、有效指数、cut 正能条件与因果处方。`Homogeneity` 只在消去尺度后没有未定运动学比值函数时，将原族在单位尺度的积分作为边界，与准确的缩放方程交给同一后端。多尺度族仍由通用原积分输入消费，不用一个并未简化问题的边界加 ODE 包装重复求积。负尺度通过正模长缩放，原复幂主支保留；维数和物理 regulator 不作展开。

`FamilyIntegration.wl` 是直接 master 和原积分边界的共同输入及值装配所有者。一般多圈 cut 可在实际非退化类时外动量 Gram 图表上改写为 loop-loop、loop-external 标量坐标；独立 cut 分母先选作坐标，余下传播子和必要不可约标量积补全坐标。平行 Jacobian、横向 Gram 行列式测度、全部正能 theta 与 cut 的分布导数都由原问题构造。高阶 cut 在完整密度上求导后才代入约束；非零未切处方先保留正辅助参数，完成积分后再取指定方向的因果边界。实际 Gram、实性及维数收敛条件随值保留，该实图表不自行声称覆盖 null 阈值、Gram 退化或所有接触项延拓。

当 cut 导数后只剩普通密度时，变量相关的 theta 支撑可交给原生实代数柱状分解。完整有限柱状区间以保持变量次序的三角换元映到单位立方体，Jacobian 是实际各区间宽度之积；宽度正性和参数实性必须由原条件推出。保留分解给出的区间，不能用逻辑最简式删掉换元所需的外层界。有 Dirac 分布时不作这个转换；非单柱状、非紧或尚未证明的区域仍以原区域表示交给后端。此决定发生在积分之前，不以超时或未解返回切换算法。

入口 `EvaluateIBPMasters[problem, reduction, requirements, execution]` 消费相互匹配的完整族问题、精确约化、显式归一化／运动学条件及本次运行能力，不接受算法名。`execution` 只允许 `IBPBackend`、`AnalyticBackend`，经共享构造器检查后传给整基五参数候选 `[problem,reduction,completed,requirements,execution]`；余项续算使用 `EvaluateIBPMasters[remainder, execution]`，不在余项中保存 backend。现有入口保持完成值、真实错误和未解 master 精确分割的边界。生产入口已接入整基精确 DE、FeynCalc 参数化、Wolfram 精确积分，以及具有原锥联合收敛域的 cut 解析结果。候选的 `None` 仅表示未执行的数学形式不相容；完成值列表（可以为空）表示该操作已执行，其未解部分由公共入口构成真实余项，不因后端未求完而回退到另一个算法。其它 cut 的局部 DE 求解仍须补齐全局分布边界才能接成完成值；转换只使用局部数学表达式，不增加新的 IR head、阶段对象或持久化契约。具体未完成工作见 `PLAN.md`。

生产链在全部公共族的 IBP 关系返回后，先收缩原来源的精确系数，再进入 master 求值。`SourceCoefficients.wl` 对相同外层域、参数绑定和非标量外因子的分量形成净 master 多项式；可交换且不依赖绑定变量的有理标量系数进入该多项式，独立 loop 块的乘积不改写成线性和。来源注册只在同一物理 cut、完整数学域和上下文相同的输入之间使用有限线性关系合并，保留全部原始来源绑定；cut 标识在进入数学模块前删除，不选择算法，也不把不同 cut 的抵消用于删除逐 cut 贡献。family 对象隐含的参数依赖必须和绑定一起变换，不能单独重命名 IBP 标签外面的哑变量。

现有 `IBPSourceMasterEvaluation` 是共享集合操作。其准备阶段只构造当前输入，不执行积分；等价族、相同要求与现有关系合并后只提交一次整基求值。不同已完成关系表若使用不同 master 基，以原精确线性方程行约化构造共同基，再转移系数和已完成函数。新的 `Targets` 只包含净系数实际需要的积分；既有 `Results` 可以保留覆盖这些目标之外的正确关系，供增量 DE 使用。所需 master 是目标 RHS 的依赖，不是整个历史后端基。DE 闭合仍可增加必要方向，不能因为某个最终系数为零就丢掉求解其它成员所需的依赖。完整求值入口自动接续；独立 `ReduceBareIntegralCollection` 请求可以在现有 post-IBP 来源余项边界结束，后继请求消费已有关系而非重跑 IBP。

来源回装只读取当前净组合实际使用的 master，不再次验证上游整个投影、全部约化系数或重复计算未使用的 RHS。新返回值由公共候选边界检查一次，来源 join 检查对象身份、归一化和覆盖。`ExternalKinematics` 精确还原协变标量积与外向量。master 的有效条件附在相应表达式内并随原参数绑定进入外层积分；原 `AnalyticDomain` 也保留在剩余数学关联表中，不能仅因为条件包含绑定变量就丢弃。不存在新增的 DE 阶段、已验证状态或持久化科研缓存。

整基求解沿用已完成成员。其函数在当前内域代入完整原方程，原方程中剩下的代数约束可以由原生 `Solve` 唯一确定其它成员；只有整个原系统精确回代成立才消费这个解。否则未知分量的微分与代数约束一起交给原生精确 DE 后端。已完成函数不再积分，也不被重新当作需要计算的边界。

同一请求的未解工作只保留精确瞬态键：完整问题、约化、已有完成成员、条件及当前能力。键随既有调度接续传递；公共族回装时记录精确逆映射后的来源问题，避免随后以相同能力重新求解。键不进入数学余项、阶段文件或最终结果，退出请求后释放；新的显式请求、输入、完成成员或能力变化仍可执行。这里不缓存科学值，不以来源 ID 或图号替代数学相等。串行 master、条件组、来源与边界求值在首个真实失败处停止新计算；并行只清理已派发的本次工作。

Bare 和 master 的完成边界使用严格的完成表达式谓词，区别于允许 `IRDeclaredIntegral` 的余项语法。未执行积分、未解 IBP 标签、待定常数、绑定动量、未消费的测度及截断展开不能进入完成结果，也不能藏在额外 scalar Definitions 中。合法外部参数、外部张量与分布仍可保留。声明积分允许有向有限区间及 ±Infinity 端点，表达式中的无效无穷和 ComplexInfinity 仍不合法。

`AnalyticDomains.wl` 统一处理值条件和域。边界后端新产生的条件通过 `ConditionalExpression` 回传，不能只在子进程中使用后丢弃。自由参数条件进入解析上下文；绑定变量上的局部条件必须在原区间被证明覆盖后才能解除，否则保持真实未解积分。普通密度检查开区间，含分布时端点参与条件；反向区间保留方向，不通过空区间逻辑跳过覆盖。`Piecewise` 按实际首个适用分支处理，不把互斥分区条件相与。Bare 域合并检查可由原生精确逻辑推出的矛盾及显式定义冲突；未能判定不被解释为非空证明。初始 regulator 收敛域的解除必须来自已有明确的解析延拓，不能连同物理符号和局部图表限制一并删除。

`Bindings.wl` 是核心参数积分和隔离 DE 求积共同使用的绑定重命名实现。原变量自己的端点是自由表达式，前面的变量绑定后续区间；嵌套积分、求和、极限、函数和区域量词各自保留作用域。域证明的重名坐标使用局部量化的索引变量，不给原生化简缓存每次引入新的符号名，也不把这些量化变量写入结果。

来源回装的结构校验允许已记录外层动量的待积分测度及合法投影 delta，只在临时校验表达式中处理这些绑定对象，不放宽完成 Bare 的语法。带标量系数的向量和式按各向量所属空间检查。来源回装会同步当前动量微分测度、动量基、剩余 cut delta 数及 `IRDeclaredIntegral`，只有 outer 变量和声明参数积分都已消去才能直接生成完成值。标量 Lebesgue 参数积分先统一交给 Wolfram `Integrate`，支持非多项式被积式和一般标量积分区间，不以前置 MB 正多项式条件排除输入。`Integrate` 未完成时保留实际余项，时间限制和真实后端错误传播为 `Failure`。参数无关的合法动量标量积和正能支撑作为瞬态标量系数传入，求值后精确还原；未知张量及仍依赖积分参数的未约化向量不被冒充为常数。整个过程沿用原声明的收敛条件和亚纯延拓约定；有显式延拓声明时，原初始收敛条件也传入后端。后端未消去参数时，原积分继续保留。

自动候选中没有先于第三方求值的自有无尺度判零模块。`SymbolicIntegration` 对完整单个外动量的全维积分，还可从声明的非退化实 null 平面构造 proper Lorentz boost。裸动量测度的 Jacobian 为 1，正能支撑（包括 null 边界和锥顶）、动量平方和声明正交的横向相位保持不变。绑定参数积分必须有同一联合亚纯延拓且域不随 boost 变化。完整核、参数域、标量对象和变换作用均传给隔离 Wolfram 后端；后端只对严格换元不变的子表达式作精确缩写，并保留幂指数之间的 regulator 关系；原生 `D`／`Together`／`Cancel` 计算并回代一般权重，`FullSimplify` 还须证明完整核的有限正 boost 恒等式，避免遗漏移动分段边界和主支跳跃，再以 `DSolveValue` 求换元方程及由全域不变性给出的边界。这里采用全维积分的亚纯正则化约定，不将发散的普通 Mellin 积分称为收敛积分，也不交换内外积分、特化维数或取 regulator 有限部分。权重为零、域或相位不保持的对象继续保留为待求积分。


结果可以是具有明确语义的特殊函数、分布或其他解析对象，不要求归结为某一类初等积分公式，也不以 regulator 展开替代一般参数下的结果。局部可直接积分的结构由通用求值过程自动化简；直接公式是优化，不是把其余输入挡在求值入口之外的前置路线。

分母之间的关系通过精确线性代数处理。对未切分母，存在非齐次仿射关系时可作相应部分分式；cut 分布不被当成普通有理分母处理。未声明处方的分母与显式无须处方的分母也不同：相关边界值表示及其权重由投影保留，最终表达式须消除人为引入的权重依赖。

职责对应：[动量标量化](Kernel/Mathematics/Integrals/LoopScalarization.wl)、[族坐标](Kernel/Mathematics/IBP/FamilyCoordinates.wl)、[IBP 后端](Kernel/Backends/IBP)、[约化结果](Kernel/Integration/IBP)、[解析积分结果契约](Kernel/IR/IntegralEvaluations.wl)。

### 6.3 外层测量积分与 Bare

master 求值后，外层计算的对象为

\[
 \mathcal B
   =\sum_c\sum_f\int_{\Omega_{cf}}\mathrm d\mu_{cf}(q)\,
      \sum_a C_{cfa}(q)M_{fa}(q).
\]

外层测度保留测量约束、正能量和剩余支撑，系数保留已分离的测量与 regulator 权重。先在每个 cut 内按相同 master 合并精确系数，再对所得表达式执行外层积分；不恢复 realization 或逐 task 积分。不同 cut 只有在外层积分上下文也相同并已保留 \(c\) 方向的系数映射时才能共享计算。对 master 项分别积分须满足所用解析表示的成立条件，可抵消结构不能因拆项丢失。

坐标替换、参数化、Fourier 或 Mellin 变换等是这个数学对象内部的求值方法，只由实际核和积分域决定。各步保留 Jacobian、归一化、参数条件和解析分支。一般维数与 regulator 依赖贯穿全过程，真实极点保留到裸矩阵元。

独立约化阶段可以交付明确的 master 线性组合或实际外层余项。完整 Bare 则要求全部积分完成，并覆盖本次请求的全部来源。

## 7. 请求级依赖、调度与结果装配

自动化的闭合单位是整个物理请求。图和 cut 的完整性由生图与源生产负责；逐 cut 系数矩阵记录物理 cut 到公共族积分的线性映射，内部 task 身份只用于构造这份映射。终端检查每个 cut 的全部来源是否进入相应 \(\mathcal C_c\)，再检查 \(\sum_c\mathcal C_c\) 是否形成总表达式；不要求每个内部 task 有单独的积分值，也不从收到的内部结果数量反推物理贡献数量。

```mermaid
flowchart TD
    Cuts["完整物理 cut 集合"] --> Make["按需组装并在每个 cut 内<br/>聚合内部实现项"]
    Make --> Project["按数学结构精确投影<br/>形成 cut→族积分系数矩阵"]
    Project --> Accumulate["映射到代表族<br/>保留逐 cut 系数并合并目标"]
    Accumulate --> Complete["全部 cut 来源投影完成<br/>确定目标积分并集"]
    Complete --> IBP["按独立积分族调度 IBP"]
    IBP --> Masters["合并 master 系数<br/>调度解析求值与外层积分"]
    Masters --> Total["完整来源覆盖与解析上下文一致<br/>装配 Bare 并释放瞬态数据"]
```

组装、投影和系数累加可以流水执行，IBP 依赖完整的合并结果。并行单元来自独立的数学任务及其真实依赖。调度器管理任务依赖与资源，不决定物理区域、族等价关系或积分公式。

生产集合与流式请求使用同一积分调度器。声明 `Collection` 的模块在源流、准入和普通求值结束后收集已准备输入，数学模块给出独立计算与逐源装配。`IBPReduction` 在本次请求内按 `ExternalKinematics` 的标量积和外向量定义统一局部符号，连同不变量维数的键一致映射，通过族 inventory 合并目标，每个代表族的非零目标并集只提交一次配置的 IBP 后端，并按归一化和运动学条件共享 master 求值。代表族独立并行，约化和 master 结果按原源目标裁剪并逆映射；每源的系数、cut 绑定和外层数据继续保留。调度中的分组关联表不进入持久化阶段契约。

集合准备仅交付独立输入与回装数据；`Assemble[assemblyData, results, preparedList]` 直接接收调度器已持有的准备输入，`assemblyData` 不复制这些输入。投影后准备对象保留逐问题条件和剩余外层数据，不额外持有原始被积式。用户仍引用的输入或结果不由框架删除。

公共上下文按真实依赖准备并共享：请求级共享数据每个 worker 只安装一次，cut 上下文由 worker 从 cut 本身就地准备，不跨链路传输准备结果；任务按需传输，使用完的 cut 上下文及时释放。失败沿任务依赖传播时携带所在 cut 编号与未被接受的原始积分，`BareCalculationFailureSummary` 只读地展示它们。并发数量限制在途任务数，内存统计不成为拒绝计算的数学条件。正常结果、真实错误与取消沿任务依赖传播；发生错误时停止续派并清理本任务拥有的资源，计数增长不等于贡献已积分。

执行层的输入、返回值和共享闭包在传输时携带实际临时符号的属性信息，接收端恢复这些属性；这些信息不进入科学 IR 或阶段文件。队列在结果移交后显式释放私有结果表、在途包与回调引用，不清除调用方仍持有的数学对象。

最终 `BareMatrixElementIR` 保存总解析表达式、参数与定义、条件和分支、计算目标。瞬态图树、worker 状态和仅用于装配的来源结构在边界处释放。后续读取、显示、结构检查和显式保存不调用 evaluator，也不重建已经完成的科学计算。

职责对应：[请求编排](Kernel/Calculation/Bare/Requests.wl)、[族集合](Kernel/Integration/IBP/FamilyInventory.wl)、[通用调度](Kernel/Execution/Scheduler.wl)、[Bare 装配](Kernel/Calculation/Bare/Assembly.wl)、[终态结构](Kernel/IR/BareMatrixElements.wl)。

## 8. 职责分层与外部工具

层的边界按“谁决定物理、谁执行数学、谁管理运行”划分。下表是职责定位，不是另一个计算顺序。

| 层 | 拥有的职责 | 源码位置 |
| --- | --- | --- |
| 物理声明 | 场、相互作用、源算符、power counting、cut、测量、正则化与区域约定 | [Physics](Kernel/Physics)、[Examples](Examples) |
| 计算编排 | 把物理声明变成图和积分，组织本阶完整源集合与 Bare 总和 | [Calculation](Kernel/Calculation) |
| 积分与表示 | 族表示与等价映射、精确系数合并、IBP、master 求值及外层积分 | [Integration](Kernel/Integration) |
| 通用数学 | 图论、代数、指标、运动学、坐标、族关系与区域级数运算 | [Mathematics](Kernel/Mathematics) |
| 对象契约 | 保存明确的物理或数学数据，检查结构、类型、维数与来源覆盖 | [IR](Kernel/IR) |
| 工具适配 | 把明确数学任务翻译到外部协议，解析精确输出与恢复约定 | [Backends](Kernel/Backends) |
| 执行资源 | 管理队列、worker、外部进程与任务独占工作区 | [Execution](Kernel/Execution)、[Runtime](Runtime) |
| 交付与诊断 | 显式阶段读写、已有结果的报告与逐贡献 ledger | [IO](Kernel/IO)、[Presentation](Kernel/Presentation)、[Diagnostics](Kernel/Diagnostics) |

QGRAF 输出组合拓扑；FORM／TFORM 处理显式代数任务；Kira、NeatIBP→Kira 与 Blade＋FiniteFlow 处理各自契约内的积分族约化。它们不选择 EFT 模型，不定义测量，也不凭退出码决定某个物理量是否已经算完。自动 `IBPReduction` 使用请求中显式提供的单个或扁平列表形式的 Kira、Blade、NeatIBP 能力，按实际数学输入的表示兼容性构造约化；重叠能力按显式顺序选择，真实执行失败不触发跨后端试错，随后把实际 master 交给通用解析求值路由；Libra 只通过独立 DE 变换入口处理明确的微分方程对象，不是生产 IBP 步骤的必选后端。epsilon-form 变换不是 master 的解析值；没有边界积分及解析延拓时，不生成 `FamilyIntegralEvaluationIR`。

Kira 的 FireFly 空黑盒诊断只在真实非零退出后接续同一作业内的 Fermat 求解；接续不重新初始化或计算对称性，工作区不跨请求复用。真空族允许空外动量列表。

后端保持明确的数学范围。例如 Kira 的 cut 标记、线性分母、符号基准幂、顶层处方和归一化来自实际族数据；Blade adapter 把 cut 标记传给 `BLFamilyDefine`，不再由公共输入检查一概拒绝 cut 族；NeatIBP 的当前输入契约不接收 physical cut 或 Kira `symbolic_ibp` 族。具体输入条件在 [IBP 输入边界](Kernel/Backends/IBP/Input.wl) 和各 adapter 中维护，不在主流程上用物理过程名称代替。

`WolframAnalyticBackend[version, data]` 显式携带 `WolframKernel`、`JobDirectory`，可选 `Packages` association（当前允许 `FeynCalc -> file`、`HYPERDIRE -> file`、`SpecialFunctions -> file`）及可选 `TimeConstraint`。`version` 为 `ToString[$VersionNumber, InputForm]`，子进程会核对 Wolfram 版本。对完整标量核只按线性关系提出与全部绑定坐标无关的乘法系数，保持该系数的复幂主支；有限单变量多项式幂核可按 Riemann–Liouville 定义转换为配置的 Wolfram SpecialFunctions 包的 `FractionalOrderD` 输入；坐标宽度、端点幂、Gamma 归一化与主支全部保留，解析值由包返回。正性与端点可积性由原生实代数消元检查；使用实域消元前先从原条件证明参数实性和域非空，条件中的实部与虚部可用局部实变量表示。多坐标核只有在每个乘法因子仅依赖一个坐标、区间独立且各因子已证明绝对可积时，才按 Fubini 定理分别交给同一包求值。仅激活包返回的显式 Appell／超几何函数，未求值操作不作为完成结果；已确认该包版本的 MeijerG 约定转换有错误，适配器不消费其 MeijerG／FoxH 输出。其余完整核连同全部变量、区间和条件交给原生 `Integrate`。不在适配器中写入积分公式或生成有限阶展开。FeynCalc 参数化输出在标准单纯形规范下映入单位立方体，保留完整 Jacobian；欧氏输入显式使用包的 `Euclidean` 选项。`SymbolicIntegration` 在相同域和属性上按有限线性关系合并参数核，重命名绑定变量以避免捕获；共同外因子留在积分外，非共同因子须能由标量适配器承载。显式零处方线性分母按其原定义转为标量积，非零和未声明的处方保留。请求和结果通过本次独占目录内的 WXF 传递，子进程检查真实退出码，失败、未解和中止均清理作业。MB Tools 可在运行环境中记录安装位置，目前没有生产自动求值入口。

第三方工具安装在仓库外，由 `Config/local.env` 引入 toolchain 环境；调用显式传入 executable、package root、作业根目录和资源配置。每次外部任务在独占临时目录中通信，读取本次退出状态与输出，并按成功、失败和中止路径清理。通用数学代码不硬编码机器路径。

外部进程正常退出后仍须释放其受管句柄和标准流；读取完输出与真实退出码后立即释放。失败或中止也执行同样的资源释放，并按任务所有权标记清理剩余子进程，再删除本次独占目录。

主包通过显式加载表组织框架实现，物理模型使用独立入口。特殊约化目录是声明发现边界：每个模块文件拥有自身数学符号和一份声明，框架统一编译结构索引，串行与并行使用相同源码。共享数学依赖归其数学所有者，不通过互相调用约化模块的私有函数建立隐藏依赖。

## 9. 阶段交付与只读结果消费

`ReduceBareIntegralCollection` 和 `EvaluateBareIntegralCollection` 接受 `"Execution" -> <|...|>`，仅覆盖本次 `IBPBackend`、`AnalyticBackend`，不改写已保存上下文或已完成值。

完整请求与分阶段执行使用相同的物理对象和数学模块。阶段边界按科学内容划分，而不是按内部算法名划分。

| 阶段产物 | 表达的科学内容 | 接续方式 |
| --- | --- | --- |
| 生图产物 | 编译后的物理问题、前向图、物理 cut 及显式 Born 分类 | 用已有 cuts 组装被积式，不重新生图 |
| 积分组装产物 | 完整源积分、域、处方、参数和来源编号 | 投影到公共积分族并合并系数 |
| 族投影 inventory | 全部输入的公共族分类、合并目标、逐源重构系数、非 IBP 结果与真实失败 | 读取该 inventory 后只对代表族做 IBP reduction 与 master 求值，不重新投影源积分 |
| 约化产物 | 公共族或 master 的总线性组合、已有解析值、实际余项及来源映射 | 保留已完成的约化与解析值，只计算剩余数学对象 |
| Bare 产物 | 本阶积分后的总解析表达式及独立报告上下文 | 读取、显示或显式保存，不重新求值 |

`GenerateMatrixElementGraphs`、`BuildBareIntegralSources`、`BuildIBPFamilyInventoryReport` 与 `ReduceBareIntegralCollection` 提供各自已有的阶段边界；`WriteIBPFamilyInventory` / `ReadIBPFamilyInventory` 显式交接只含当前 `IBPFamilyInventoryIR` 的 WXF。inventory 接续路径是 `ReadIBPFamilyInventory` → `IBPFamilyInventoryRepresentatives`，随后把每个代表问题显式交给 IBP backend；得到完整代表族约化后由 `ReconstructIBPFamilySources` 映回全部源。它不是 `ReduceBareIntegralCollection` 的隐式重载，也不会重新投影源积分。完整求值使用 `EvaluateBareIntegralCollection`，全值约化产物也可直接装配成 Bare。`CalculateBareMatrixElement[graphs,context]` 从给定的生图产物接续完整请求，声明入口在生图后调用它。入口名称对应产生的科学对象，单个低层算法不会成为框架级 collection 的名称。

阶段 IO 只按调用者显式给定的位置保存和读取当前格式；不存在“发现文件就恢复”的自动科研缓存。下游阶段无条件信任上游产物：阶段文件不绑定源码哈希或摘要，读取与消费时不重新校验上游结构。报告消费阶段对象，使用模型和 Example 声明的题目、符号与 LaTeX，只展示本阶段输入输出，通过稳定积分编号和显式链接关联上游。报告链接不触发文件读取或计算。

物理阶段报告使用英文和标准 LaTeX 记号；公共约定集中说明，拓扑以顶点、腿和传播子端点编号表展示，对称因子记为 \(S\)。报告不自行计算费曼图布局，只消费调用者明确提供的绘图产物。逐贡献 ledger 只读取本次已有拓扑、分类和被积式。最终报告读取裸矩阵元的总解析表达式，不从总结果虚构单图积分值。

表达式互操作与用户侧小工具处于结果消费边界。FeynCalc 桥接转换显式数学表达式；`PrincipalPart` 从用户已有的有限 Laurent 表达式中提取负整数幂。两者均不向 Bare 生产链添加 regulator 展开。
