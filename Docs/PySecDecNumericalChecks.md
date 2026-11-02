# 07 独立数值复核

`CheckBareNumericalResult[assembly, expansion, point, backend]` 从 02 的原始
数学积分独立计算数值系数，与 06 的解析结果比较，返回 `NumericalCheckStage`。
解析生产流程止于 06；07 由调用方显式启动。Example 只声明数值点并调用该入口，
分组、比较、调度、保存和报告均由框架完成。

## 阶段入口与续跑

07 只用于核对解析结果，不接入后续计算。OPMC 的积分目标与比较门槛都取相对 `10^-4`，
绝对积分目标取 `10^-8`，使接近零的分量不必单独达到相对精度；不设时限，积分器按误差目标收敛：

```sh
Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl --numerical Examples/OPMC/Stages/Order2 4
Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl --resume Examples/OPMC/Stages/Order2 4
```

`--numerical` 显式读取同一目录的 `02-assembly.wxf` 和 `06-outer.wxf`，
覆盖本轮 07 的产物与日志，保留解析阶段。`--resume` 先读取已落盘的 07
及其已完成项，再重建 07 输出；已完成的积分、解析系数和比较都不重算。
命令中的 worker 数用于 pySecDec，最多同时执行两个阶段项。

在已加载 EFTrix 与 Example 的 Mathematica 会话中：

```wl
assembly = ReadBareIntegralAssemblyResult[FileNameJoin[{directory, "02-assembly.wxf"}]];
analytic = ReadBareOrderedExpansionResult[FileNameJoin[{directory, "06-outer.wxf"}]];
check = CheckBareNumericalResult[
  assembly, analytic, OPMCNumericalPoint[assembly],
  <|"PythonExecutable" -> Environment["EFTRIX_PYSECDEC_PYTHON"],
    "Workers" -> 4, "RelativeError" -> 10^-4, "AbsoluteError" -> 10^-8|>,
  "StageDirectory" -> directory, "ParallelWorkers" -> 2, "RelativeTolerance" -> 10^-4
];

(* 在需要续跑的会话中显式读取；不自动寻找或读取旧数值。 *)
pending = ReadBareCalculationStages[directory];
check = CheckBareNumericalResult[pending, "StageDirectory" -> directory];
```

一般调用者自行声明 `point`；OPMC 的点定义只在 Example 中出现一次。
07 的数值部分只依赖 02：积分按参数区域集合分组，同组在各区域合并，不按物理通道、
阶数、来源编号或 06 的结构分支。全部数值组求和后，与 06 全部 outcome 之和在声明的数值点、按原有有序极限比较一次。
共同的参数、定义和函数从 06 直接消费；数值后端只收到 02、极限、点与配置。
系数里的 `mplG[w, 1]` 由 pySecDec 安装自带的 GiNaC `ginsh` 取 50 位数值，
符号 `-1` 对应字母的 `a - I 0`；可执行文件由 `PythonExecutable` 定位，不需要
另外配置。

每个数值组、每个解析 outcome 的系数求值和最后的比较各为一项，完成即写入
`07-numerical-items/result-*.wxf`。单项失败保留原输入，写入
`failures/07-numerical/`，其他项继续；项日志位于 `log/07-numerical/`。
完整阶段写为 `07-numerical.wxf` 与 `07-numerical.html`，接入 `index.html`；
全部完成后移除项目录。WXF 保留输入、后端实际返回值、系数表、误差与判定。
这些文件只在本地 `Stages/Order<阶>/`，不纳入 Git。

`StageDirectory -> None` 只在内存计算。公开读写与报告接口分别为
`ReadBareNumericalCheckResult`、`WriteBareNumericalCheckResult`、
`WriteBareNumericalCheckReport`，它们不重新计算已完成项。

比较门槛是
`Max[ErrorMultiplier × 估计误差, RelativeTolerance × Abs[解析值], AbsoluteTolerance]`；
三个选项缺省为 `5`、`10^-5`、`10^-10`。误差目标仍由后端的
`RelativeError`、`AbsoluteError` 决定，与比较是否通过分开记录。
结果中的 `Summary` 给出完成数、通过数与精度达标数。

## 独立数值后端

`EvaluatePySecDecIntegral[tasks, limits, point, backend]` 计算一组
`MathematicalIntegral` 的和，返回请求有序极限下的数值系数与误差估计。
实现集中在 `Kernel/Backends/PySecDec.wl`，由
`Kernel/Mathematics/ImplementationFiles.wl` 加载，并在
`Kernel/Mathematics/PublicSymbols.wl` 导出。

这是 OPMC 的 RR、软夸克对和 RV 完整积分数值比较后端。2026-10-25 已从
重新生成的 02，通过当前公开入口完成全部 57 个源的生成、编译、积分与比较。
它只接收 02 的原始数学积分、声明的有序极限与数值点，不读取 03–06 的
积分族、约化表、主积分、边界常数或解析值。

## 实现与调用链

| 实现 | 职责 |
|---|---|
| `psdKinematics` | 按声明的光锥方向消去无质量在壳条件、测量 δ，构造横向几何与测度 |
| `psdFeynman`、`psdLinearParameter` | 一个虚圈的 Feynman 参数化、张量分子和可精确积分的线性参数 |
| `psdScale` | 转动平均平面波，并按齐次性做整体横向尺度的 Mellin 积分 |
| `psdCelestialScale` | 天球核的矩；核减局域极限（`CelestialFourierRemainder`）是图的矩减去各局域平面波的矩，每一项都在参数中延拓后求和 |
| `psdRecords`、`psdIntegrals`、`psdCubes` | 将原积分写成单位立方体上的多项式幂，保留围道处方 |
| `psdMerge`、`psdSplit` | 同一参数区域先求和、精确约消，再切分需要围道的立方体 |
| `psdSteps`、`psdAnalyzeScript`、`psdLocations` | 翻译有序极限，从扇区指数读取碰撞极点的位置和所需展开阶 |
| `psdRunScript`、`psdExecute` | pySecDec 生成、编译、数值积分与独占工作目录的生命周期 |
| `psdTree` | 组装 Laurent 系数、各位置的主部及扣除主部后的余项 |

合并依据是参数化区域和数学因子，不按 RR/RV、来源编号或已知答案分支。
先求和再分解保留了来源之间的精确抵消。`psdMerge` 还会在精确算术中约掉
分子与普通分母、围道多项式的公因子，避免把可去零点送成高阶数值极点。

FORM 前保留精确多项式。生成 C++ 时，作业内的 `export_sector` 副本将大于
32 位有符号整数上限的十进制常量输出为浮点字面量，避免上游复数运算重载
把大整数截成 32 位。不会修改安装的 pySecDec，也没有旧的 46 位分子舍入。

## 输入与结果

`tasks` 是非空列表，即使只计算一个积分也传 `{task}`。
`limits` 使用阶段请求中的已解析 `OrderedLimits`，参数是数学符号。
`point` 为精确整数或有理数规则列表；外部横向向量通过
`Dot[b, metric, b] -> bSquared` 给出。

已有 02 阶段记录 `assembly`、需要计算的 `tasks` 与数值点 `point` 时：

```wl
numeric = EFTrix`EvaluatePySecDecIntegral[
  tasks,
  assembly["Request"]["OrderedLimits"],
  point,
  <|"PythonExecutable" -> Environment["EFTRIX_PYSECDEC_PYTHON"],
    "Workers" -> 4|>
];
```

`tasks` 可直接取 `assembly["IntegralTasks"]`，也可由调用方选取需要计算的积分和。
07 在框架层对照 06；后端本身不接收解析参考值。

| 配置键 | 含义与缺省 |
|---|---|
| `PythonExecutable` | 必填，安装 pySecDec 的 Python 可执行文件 |
| `JobDirectory` | 已存在的工作目录根，缺省 `$TemporaryDirectory` |
| `TimeConstraint` | 整个外部作业时限，缺省 `Infinity` |
| `RelativeError` | 每个展开位置的数值积分相对误差目标，缺省 `10^-5` |
| `AbsoluteError` | 每个展开位置的数值积分绝对误差目标，缺省 `10^-10` |
| `Workers` | 单个生成、构建或积分阶段的并行度，缺省 `$ProcessorCount` |

不同展开位置的生成与构建可同时执行，因此 `Workers` 目前不是整个调用的
全局进程数上限。数值误差是积分器估计，不是认证误差界。各位置的主部与余项组合后，最终系数的误差
可能超过单个位置请求的相对误差目标。

成功结果含 `Integrals`、`Point`、`Cubes`、`Locations`、`Seconds` 和
`OrderedExpansion`；数值叶为 `<|"Value" -> value, "Error" -> error|>`。
不属于参数化数学形式的输入返回 `None`；配置、执行和文件操作的真实失败
返回 `Failure`。每次调用的外部文件只存在于其独占目录中，结束后清理，结果
留在内存，不自动保存。构建日志直接写入该目录，失败时将末段带回错误结果。

## 2026-10-25：从新 02 完整重跑 57 个源

通过 Mathematica MCP 加载当前源码，调用图生成和 `BuildBareIntegralSources`：
109 张前向图、192 个切割全部完成，生成 57 个数学积分源，装配耗时约 309 秒。
新产物写入 `Examples/OPMC/Stages/Order2/01-graphs.wxf` 与 `02-assembly.wxf`。
原有 06 解析结果保留用于比较。

按 02 的贡献记录中虚圈数分成 43 个 RR／软夸克对源和 14 个 RV 源。
一次性检查确认两组无重复地覆盖全部 57 个源，并与 06 的来源分组对应。
两组分别调用本页的公开入口；参数化、极点分析、pySecDec 生成、FORM、
C++ 编译和积分全部在本轮新目录中执行，未使用旧 FORM 或编译产物。
正式源码在这次全量运行期间没有修改。

数值点为 `Q = ν = g = 1`、`b·b = -1`、`C_F = 4/3`、`N_c = 3`。
每组配置为 `Workers -> 4`、`RelativeError -> 10^-6`、
`AbsoluteError -> 10^-11`、`IntegrationTime -> 900`；两组同时启动。
比较遵循请求的 η、`J_L` 主部、ε 与最后 `J_L` 极限的原有顺序。

| 积分和 | 源数 | 参数立方体 | 展开位置 | 比较条目 | 非零系数最大相对差 | 公开调用墙钟时间 |
|---|---:|---:|---:|---:|---:|---:|
| RR + 软夸克对 | 43 | 30 | 5 | 28 / 28 通过 | `3.02×10^-6` | 3630 秒 |
| RV | 14 | 520 | 2 | 11 / 11 通过 | `9.97×10^-9` | 1265 秒 |

比较包含非零系数、解析零系数和数值输出中额外出现的极点系数。
采用的门槛是 `绝对差 <= Max[5 × 估计误差, 10^-5 × Abs[解析值], 10^-10]`。
全部 39 个条目通过，所有非零系数也都落在 5 倍估计误差内。
RV 的 η⁰ε⁻⁴ 解析值为零，数值结果为 `1.63×10^-19`、估计误差为零；
这个浮点舍入残差在报告中保留，并与严格的 5 倍误差统计分开。

### 精度目标与时间限制

38 / 39 个最终系数的误差估计满足
`Max[10^-6 × Abs[数值], 10^-11]`。唯一未达到这一目标的是 RR 余项的 η⁰ε⁰：

| 项目 | 数值 |
|---|---:|
| 06 解析值 | `-0.08587389464460604` |
| 独立数值实部 | `-0.08587375481509124` |
| 独立数值虚部 | `-3.204433365846783×10^-10` |
| 误差估计 | `2.0811305794945157×10^-7` |
| 与解析值的绝对差 | `1.3982988197526851×10^-7` |
| 与解析值的相对差 | `1.628316528020097×10^-6` |

RR 主展开点在 900 秒积分时限后返回；其实际差约为估计误差的 0.67 倍。
因此，这次结果支持完整公开路径跑通并与解析结果一致，但没有达到所有
最终系数的 `10^-6` 相对误差目标。该精度限制随结果保留。

RR 的生成最长约 1256 秒、整个构建约 1345 秒、各位置积分合计约 903 秒；
RV 对应约 294 秒、929 秒和 13.2 秒。各位置同时生成和构建，结果中的
`Build` 是同一批构建墙钟时间，不能跨位置重复相加。

### gluon Order2

当前坐标系下 gluon 两组共 48 个源，比较 70 个条目，全部通过，69 个达到精度目标。
第 1 组 34 个源、18 个立方体、4 个展开位置，用 8 个 worker 耗时 1717 秒，内存峰值
7.5 GB。比较时 `mplG` 常数由 GiNaC 求值。结果在
`Examples/OPMC/GluonDGLAP/Stages/Order2/07-numerical.wxf`。

### 保留结果与代码边界

已完成的两组公开后端返回值显式转入 07 的数值项，未重新积分；07 重新执行
其通用解析系数与比较流程，仍为 39 / 39 通过、38 / 39 精度达标。
结果现保存在 `Examples/OPMC/Stages/Order2/07-numerical.wxf`，逐项报告为
同目录 `07-numerical.html`；原一次性 `numerical-check/` 目录已由正式阶段取代。

生成脚本、编译库副本和一次性程序检查均已清理。正式实现包括独立后端
`Kernel/Backends/PySecDec.wl`、通用有序系数比较
`Kernel/Mathematics/Expansions/NumericalComparison.wl`、阶段调度
`Kernel/Calculation/Bare/NumericalChecks.wl` 与对应的阶段读写、报告。
