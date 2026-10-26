# OPMC 当前计算流程与验证范围

更新于 2026-10-25。问题定义见 `Examples/OPMC/QuarkDGLAP.wl`，开发原则见
`AGENTS.md`，本地依赖见 [Toolchain.md](Toolchain.md)。本页描述当前实现；
已撤回的路线、诊断过程和旧编号由 Git 历史保留。

## 解析计算

| 阶段 | 内容 | 主要实现 |
|---|---|---|
| 01 | 从模型、源算符与 power counting 生成图并枚举切割 | `Kernel/Calculation/Graphs/` |
| 02 | 装配完整数学积分，包括测量、正规子、处方与区域扣除 | `Kernel/Calculation/Integrands/`、`MathematicalProjection.wl` |
| 03 | 投影外层变量，构造标量积分族与源系数 | `Kernel/Mathematics/IBP/NativeProjection.wl` |
| 04 | Kira 约化、源积分回映射 | `Kernel/Backends/IBP/`、`Kernel/Integration/IBP/` |
| 05 | 微分方程、参数区域边界与切向原函数；线性分组外层积分 | `DifferentialSystems.wl`、`DifferentialBoundaries.wl`、`ParametricBoundaries.wl`、`TangentialPrimitives.wl` |
| 06 | 外层积分、Euler 端点扣除、超对数积分和请求的有序展开 | `Kernel/Mathematics/OuterIntegrals/`、`Kernel/Mathematics/Expansions/` |

模型只在声明层给出物理事实，数学模块不按来源编号或已知结果分支。
05 的主积分保留精确的维数和正规子依赖。其三角微分系统写成
`M_k = Φ_k (C_k + I_k)`：`Φ_k` 为字母幂乘积，`C_k` 由原积分在参数区域的
角点渐近得到，`I_k` 由切向归一化的径向 Mellin 积分和有限路径积分表示。
未完成的数学对象保留为积分或极限，不赋零。

`OuterIntegrals` 目标止于 05；Example 声明的是 `OrderedExpansion`，止于 06。
07 是显式启动的独立数值复核：由 02 重新计算数值系数，与 06 比较，
不改变解析目标的交付；实现见 `Kernel/Calculation/Bare/NumericalChecks.wl`。
06 将各组最外层标量积分按项类拆成独立项。每项先做一次非 Euler 工作，
Euler 部分返回计划；候选变量次序的立方体并行构造并排序，每个立方体积分、
更换候选和求和取 δ⁰ 分别作为项执行。父项不因子项重跑。

能精确积分的值取自所述收敛域的亚纯延拓；其余部分按声明的有序极限，
保留精确端点指数和极点，展开余项再积分，截断写入分支约定。

## OPMC 的有序极限

顺序由 Example 的请求集中声明：

1. 固定 D 与一般 `J_L`，对 η 在 0 展开到 η⁰。
2. 固定 D，取汇聚到 `J_L = 2-D` 的各个 `J_L` 极点主部。
3. 代入 `D = 4-2ε`，对 ε 展开到 ε⁰。
4. 在扣除这些主部后的余项中取 `J_L -> 2-D`。

比较不同路线时须使用同一有序展开，不能把 06 中已经截断的部分当成一般
非整数维数下的完整函数。移动极点的留数和余项分别保留。

## 当前结果与独立验证

Order0、Order1、Order2 都已生成完成的 `06-outer.wxf`。本地每阶目录中的
`06-outer-summary.json` 均没有失败、待做或受阻项；Order2 的 57 个源组成
两个结果组。这描述已保存的阶段状态，不是本轮重新运行的结论。

Order2 有序展开已不含私有 `mplG`：相关常数化为 `Log[2]`、π、ζ(3)、
`PolyLog[4, 1/2]`。负宗量对数按主值与声明的符号条件展开，合并可消去的
虚部；正有理数对数按素因子整理。该次重跑的展开为显式实形式。

| 独立路径 | 已完成范围 | 记录 |
|---|---|---|
| AMFlow | Order2 的 74 个族任务、116 个主积分，最大相对差约 `4×10^-14` | [主积分数值核对](AMFlowNumericalChecks.md) |
| pySecDec，自新生成的 02 开始 | 当前公开入口完整重跑 Order2 的 57 个源，39 个系数比较条目全部通过；RR／软夸克对和 RV 最大相对差分别约 `3.02×10^-6`、`9.97×10^-9` | [完整积分数值核对](PySecDecNumericalChecks.md) |

2026-10-25 的全量数值作业从当前源码重新生成、编译和积分。RR 的 η⁰ε⁰
有限项在 900 秒时限内未达到请求的 `10^-6` 相对误差目标，但与解析值的差
小于其误差估计；详细精度、运行时间与结果位置见上述记录。

## 运行、保存与续跑

本地工具路径在 `Config/local.env` 声明，Runtime 启动器自动加载：

```sh
Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl 2 8
Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl --resume Examples/OPMC/Stages/Order2 8
Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl --numerical Examples/OPMC/Stages/Order2 4
```

默认输出为 `Examples/OPMC/Stages/Order<阶>/`。每次调用覆盖该阶上一份
阶段产物和日志；续跑先读入已有阶段与已完成项，再重建输出目录。
完成项逐项落盘，单项错误保留原输入并报告。阶段完成后，其阶段文件取代
本轮的项文件。保存和读取不重算、不对上游结果做重复校验。

`--numerical` 保留 01–06，只替换 07 的产物与日志；`--resume` 在存在 07 时
继续其未完成项。07 每组的数值积分、解析系数和比较分别落盘，完整结果为
`07-numerical.wxf`、`07-numerical.html`，并链接到本阶总览。精度目标与比较
门槛分开记录，详见 [07 数值复核](PySecDecNumericalChecks.md)。

WXF 使用普通记录与标准数学表达式，并集中声明参数、几何、积分域、
条件、正规子、归一化和分支。05 的主积分函数定义只声明一次。
Example 只声明数值点并调用 07；复核逻辑在框架中。开发时的程序检查仍是
一次性的，不建立永久测试套件。
