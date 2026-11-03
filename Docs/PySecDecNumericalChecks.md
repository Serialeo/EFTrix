# 07 独立数值复核

`CheckBareNumericalResult[assembly, expansion, point, backend]` 从 02 的原始
数学积分独立计算数值系数，与 06 的解析结果比较，返回 `NumericalCheckStage`。
解析生产流程止于 06；07 由调用方显式启动。Example 只声明数值点并调用该入口，
分组、比较、调度、保存和报告均由框架完成。

## 阶段入口与续跑

07 只用于核对解析结果，不接入后续计算。每个数值系数带有它的尺度，即组成它的
各扇区积分绝对值之和。OPMC 的积分目标与比较门槛都取该尺度的 `10^-4`：每一部分
达到 `10^-4` 即可，相消得到的小系数和结构为零的系数不需要单独的绝对目标。
不设时限，积分器按误差目标收敛：

```sh
Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl --numerical Examples/OPMC/Stages/Order2 4
Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl --resume Examples/OPMC/Stages/Order2 4
```

`--numerical` 显式读取同一目录的 `02-assembly.wxf` 和 `06-outer.wxf`，
重写 07，保留解析阶段。`--resume` 读取已落盘的 07 及其已完成项，先把它们
写进新的 `07-numerical.wxf`，再替换已被它包含的项目录；已完成的积分、解析
系数和比较都不重算。
命令中的 worker 数用于 pySecDec，最多同时执行两个阶段项。

在已加载 EFTrix 与 Example 的 Mathematica 会话中：

```wl
assembly = ReadBareIntegralAssemblyResult[FileNameJoin[{directory, "02-assembly.wxf"}]];
analytic = ReadBareOrderedExpansionResult[FileNameJoin[{directory, "06-outer.wxf"}]];
check = CheckBareNumericalResult[
  assembly, analytic, OPMCNumericalPoint[assembly],
  <|"PythonExecutable" -> Environment["EFTRIX_PYSECDEC_PYTHON"],
    "Workers" -> 4, "RelativeError" -> 10^-4|>,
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
`Max[ErrorMultiplier × 估计误差, RelativeTolerance × Max[Abs[解析值], 尺度], AbsoluteTolerance]`；
三个选项缺省为 `5`、`10^-5`、`10^-10`。`AbsoluteTolerance` 只吸收解析参考值
高精度求值留下的舍入残差。精度达标指 `估计误差 <= RelativeError × 尺度`，
与比较是否通过分开记录。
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

对底数不依赖 regulator、指数为 regulator 仿射式的幂乘积，生成器将
regulator 导数保留为原乘积乘以各底数对数的线性组合的幂，再与其余因子的
导数做 Leibniz 卷积。每个对数保留原底数的分支，不展开对数和的高次幂，
也不除以可能为零的分子。不满足该数学形式或涉及积分变量导数时，使用
pySecDec 原求导路径。这一处理减少高阶乘法求导生成的重复表达式，
不会改变积分输入、所需展开阶或误差目标。

只请求较低 Laurent 阶时，若后续 regulator 的目标阶是 `n`，而移动极点
阶数是 `m`，留数需计算到 `n+m`。位置分析的初始阶、探测与补阶均相对于
声明的目标阶进行；目标阶为负也适用，不必计算无关的高阶系数。

regulator 的 Taylor 展开每取一阶都替换变量并复制表达式树。生成器让常数
系数直接包住替换后的新对象，不再经乘法整树深拷贝；不含被替换变量的普通
多项式叶子共享而不复制；求导时判断常数是否为零，只展开其系数之和，不经
字符串和 sympy 解析。这些只改变对象的共享与检测方式，生成的数学表达式
不变。BFKL2 最慢位置在 16 个 worker 下，生成从 154 秒、内存峰值 32.9 GB
降到 81 秒、18.6 GB。

同一包的扇区共用一个 `form.set`。FORM 的 WorkSpace 从 50M 起步时，溢出后
按三倍扩大并重跑整个扇区，小 WorkSpace 还会让排序经过文件；生成器因此直接
取 `1350M`。上述位置的 FORM 与编译从 235 秒降到 165 秒，每个 FORM 进程约
1.5 GB。FORM 的时间主要在代入分子及其导数的代数运算，代码优化级别不影响。

FORM 前保留精确多项式。生成 C++ 时，作业内的 `export_sector` 副本将大于
32 位有符号整数上限的十进制常量输出为浮点字面量，避免上游复数运算重载
把大整数截成 32 位。QMC 变换在权重为零处会舍入到 1，使 `1 - x` 的对数
为 `0 log(0)`；副本在 CPU 与 CUDA 模板中都把变换后的坐标限制在 1 以下，
CUDA 模板缺少这一限制时每个内核都返回 NaN。不会修改安装的 pySecDec，
也没有旧的 46 位分子舍入。

C++ 以 `-O1 -march=native` 编译：被积函数使用 4 个 double 宽的向量，缺省
目标会把它拆成两半，同一位置的积分 378 秒降到 256 秒。有 `nvcc` 且
`pysecdec_listcuda` 列出 CUDA 设备时，再按各设备的计算能力编译 fatbin，
每个设备一个 CUDA worker 积分；否则用 CPU worker。上述位置在 RTX 5090 D
上以双精度积分 67–75 秒，系数与 CPU 结果在误差内一致。消费级显卡的 FP64
吞吐只有 FP32 的 1/64，但单精度在高阶 ε 系数上与双精度相差 3e-4 到
8e-3（端点减除项相消），不能满足 1e-4 的目标。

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
| `RelativeError` | 每个系数的误差目标相对其尺度（组成它的各扇区积分绝对值之和），缺省 `10^-5` |
| `Workers` | 单个生成、构建或 CPU 积分阶段的并行度，缺省 `$ProcessorCount`；有 CUDA 设备时积分用设备，不受它限制 |

不同展开位置的生成与构建可同时执行，因此 `Workers` 目前不是整个调用的
全局进程数上限。数值误差是积分器估计，不是认证误差界。各位置的主部与余项
组合时，误差按平方和合成，尺度按系数绝对值线性相加，因此组合后的系数仍以
其各部分的尺度衡量精度。位置分析中，一个极点系数超过其估计误差的 5 倍才算
非零；误判为非零只多做一轮展开。

成功结果含 `Integrals`、`Point`、`Cubes`、`Locations`、`Seconds` 和
`OrderedExpansion`；数值叶为 `<|"Value" -> value, "Error" -> error, "Scale" -> scale|>`。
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

## 2026-11-02：BFKL2 Order2

合并加紧凑求导的完整结果覆盖 12 组、142 个源；98 个总系数全部通过独立
解析比较，其中 91 个满足最终相对 `10^-4`、绝对 `10^-8` 的误差目标。
余下 7 个系数的误差不足随报告保留，不能把比较通过等同于全部精度达标。

本轮主生产完成 319 母类、577 位置，4 母类并行、每母类 2 个后端 worker，
墙钟 14899.684775 秒；已有完整组与位置直接沿用，该数值不是从零重跑耗时。
沿用源中的旧分支相位问题单独复算 220.495947 秒修正。对剩余一个低阶
系数，先做 1760.309999 秒投影，再只加密 16 个主要误差位置，共 275.235771 秒；
最终数值与解析参考之差为其误差估计的约 1.10 倍。原有其他完整系数没有重算。

标准产物在 `Examples/OPMC/BFKL2/Stages/Order2/07-numerical.wxf` 与同名 HTML；
`07-numerical-results.md` 列出全部 12 组的 301 条稀疏系数、98 条总和、
误差及精度不足项。数值后端未读取解析答案。
