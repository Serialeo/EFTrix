# SCET 模型

物理包提供 `SCET1Model` 和 `SCET2Model`，两者均为可直接放入问题声明 `"Model"` 的完整模型记录。场、传播子、顶点、切割规则、共轭、光锥几何和 power counting 由共用的模型级构造器生成。

```wl
Needs["EFTrix`"];
Needs["EFTrix`Physics`"];

model = SCET1Model;
definition = model["Definition"];
powerCounting = definition["PowerCounting"];
fields = definition["Fields"];
cutRules = definition["CutRules"];
```

问题的 `SourceContract`、测量、运动学约束和 `Request` 仍由调用者声明。现有 OPMC DGLAP Example 使用 `SCET2Model`。

## 标度和重叠

分量次序为 `(n.p, nbar.p, p_perp)`，`n.nbar = 2`；表内数字为小参数的幂次，硬尺度为 `Q`。

| 模型 | `NCollinear` | `NBarCollinear` | 低能模式 | zero-bin |
| --- | --- | --- | --- | --- |
| `SCET1Model` | `(2, 0, 1)` | `(0, 2, 1)` | `Ultrasoft: (2, 2, 2)` | 两个共线模式分别减去 ultrasoft 极限 |
| `SCET2Model` | `(2, 0, 1)` | `(0, 2, 1)` | `Soft: (1, 1, 1)` | 两个共线模式分别减去 soft 极限 |

两个模型各自的小参数定义由相应尺度层级决定。这些模式遵循 [Bauer、Pirjol、Stewart 对 SCET I/II 的定义](https://arxiv.org/abs/hep-ph/0303156)。`PowerCounting` 集中保存 `ModeScalings`、`FieldScalings`、`ZeroBins` 和 `LeadingPower -> 0`；`FieldScalings` 将每个场绑定到它所属的动量模式。几何单独保存在 `LightConeBasis` 中。

区域展开使用目标模式与母模式的幂次之差。`NCollinear` 的 ultrasoft 极限因此使用 `(0, 2, 1)`，soft 极限使用 `(-1, 1, 0)`；`NBarCollinear` 对应交换前两项。积分测度的 Jacobian 和 delta 的标度一起计算。

横向约束保留线性组合的实际系数。区域展开只抽取已知非零的数值系数，使用 `delta^(dT)(c v) = Abs[c]^(-dT) delta^(dT)(v)`；符号系数保留在 delta 内。向量表达式的系数可包含声明的标量参数及固定外向量的标量积。展开后只含外部测量参数的 delta 仍保留为分布，联立约束产生的外部参数关系也保留；标量 delta 的自变量为非零数值时才判为空支撑。

`FixedTransfer` 的完整动量 delta 分解为两个光锥 delta 与一个横向 delta，整体坐标因子为 `Abs[n.nbar]`。固定外动量的横向偏移保留在约束中。下游相空间整理遇到不等权组合或互相重叠的总动量组合时，保留相关的独立外层积分变量。

数学层按仿射约束消元：完整向量 delta 直接消去一个向量；横向 delta 留下核空间坐标，再由光锥 delta 消去相应的标量坐标。消元系数须在已声明条件下为非零实数，各步保留绝对值 Jacobian。这适用于加权组合、固定偏移和耦合约束；坐标全部消去时交付解析表达式，否则保留剩余标量积分。只约束外部参数的 delta 留在表达式中，不再占用积分变量；若声明的条件能证明其自变量不为零，则该项支撑为空，例如 `Q > 0` 下的 `DiracDelta[Q]`。

约束消元后，仍需积分的无质量壳保留为实际仿射动量的平方，以便与能量支撑一起传入 IBP。无质量壳上的正、负能量条件既可用时间分量表示，也可用已声明的未来因果方向的标量积表示；相同能量支撑的公共因子一并处理。含外层参数的因果锥归属按声明条件判定，不能确定符号时保留原来的边界值处方。

区域展开前，正能量条件从严格类时方向 `theta((n+nbar).k)` 出发，先按模型声明的母模式计数取 leading power，再施加目标模式相对于母模式的缩放。这样不会在相对缩放中误提升母模式的次领先能量分量；`NCollinear` 与 `NBarCollinear` 分别选出相应的大光锥分量。展开后输出得到的光锥条件；即使其多项式未变，也不恢复原来的时间分量形式，因为与它配对的质量壳可能已经展开。判定 scaleless 时，若同一项仍含该动量未展开的无质量壳，则壳上 `n.k nbar.k >= 0`，`theta(a n.k + b nbar.k)`（数值 `a, b >= 0`）在任意正缩放下不变，只要求 `n.k` 与 `nbar.k` 各自齐次；软动量沿 boost 方向的 rapidity scaleless 项因此判为零。

剩余标量 delta 作为 reverse-unitarity cut 进入 IBP；已化为外层参数分布的约束不再把原积分动量当成外部动量。非线性标量分母通过插入 `delta(t - d)` 引入独立外层坐标，保留相应的积分域、质量维数和 Jacobian。非线性 cut 经投影后产生的系数可能取零，不用它们消去其他权重，以免丢掉零点处的支撑分支。线性相关的极点、投影后重合的不同处方，以及清分母时符号未定的边界值，也按这一数学构造保留在外层积分中。regulator 权重中的替换持续到全部已投影的标量积均被替换，外层系数的和保持因式形式。Kira 接口使用其一般传播子格式传递含参数系数的二次多项式；正有理数归一化避免 Kira 错误尝试动量平方重建，约化结果按各条线的有效幂次恢复原归一化。

每个模式均声明质量为零的 `Quark`、`AntiQuark`、`Gluon`、`Ghost` 和 `AntiGhost`。场 ID 是模式名与物种名的拼接，例如 `UltrasoftQuark`、`UltrasoftGluon`、`NCollinearQuark`。物理 cut 的 ID 在夸克、反夸克和胶子的场 ID 后加 `Cut`；ghost 只出现在内部传播子和顶点中。

## 相互作用和源算符

模型实现 leading power。SCET I 使用 [BPS 场重定义](https://arxiv.org/abs/hep-ph/0109045)之后的共线场：bulk 规则按 sector 分离，ultrasoft 与源的连接通过源算符中显式声明的 Wilson lines 表达。两个模型共享共线投影夸克规则及任意胶子数的接触顶点族；soft 与 ultrasoft 使用同一套未投影的无质量规范理论规则。

例如，沿 `n` 从零到正无穷的 ultrasoft Wilson line 按已有接口声明：

```wl
ultrasoftEmission = SemiInfiniteWilsonEmissionRule[
  "Current.Yn.rule", "Current.Yn", "UltrasoftGluon",
  NVector, "Future", False
];
```

将该 emission rule 放入源的 `SourceEmissionRules`，并由源中的相同 `LineID` 和 `EmissionRuleIDs` 引用。路径、伴随、源顺序与测量依具体问题声明。共轭分支由模型的 `BranchConjugation` 生成。

内部胶子传播子采用 Feynman gauge；物理胶子 cut 默认使用参考向量 `(n+nbar)/2` 的极化投影。`WithCutPolarizationReference[model, reference]` 对两个模型均适用；所选参考向量须在切割积分域内非奇异。

## Regulator

`SCET1Model` 的 `DefaultRapidityRegulatorBinding` 为 `None`，各物理 cut 的 `PhaseSpaceFactors` 为空列表，模型参数中不附加 rapidity scale。维数 regulator 和所需有序极限由 `Request` 声明。

`SCET2Model` 在每个物理实粒子的 cut measure 上保留 Becher–Bell analytic prescription，并以 `BecherBellAnalyticBinding` 为默认绑定。其 scale、domain 和 assumptions 从该绑定读取；请求必须显式声明相应的无量纲实 exponent regulator。

若问题需要改变 regulator，须同时在模型中声明实际 cut-measure factors、prescription 和参数，并在源或模型中声明 binding；单独设置 binding 不会为 cut measure 添加因子。
