# EEC soft function 二圈：本次运行与内存观测

## 当前结论

四项实现修改已进入当前未提交工作树。本次真实 EEC 请求完成了二圈源构造与积分，返回 regulator 状态为 `Retained` 的 `BareMatrixElementIR`；零圈与一圈也完成。这里的完成指生产构造器覆盖本次提供的全部 source tasks 并返回解析对象，不等于完整物理验收。

Born 归一化检查通过。Abelian 指数化检查**未形成有效结论**，本次检查驱动以退出码 2 结束。检查器直接提取 `SCETIINc` 的负幂，但模型把 `SCETIICF` 作为独立的二次 Casimir 保留；提取到零不能证明物理系数为零，也不能证明指数化恒等式违反。尚未对本次结果完成有效的 `CF^2` 检验。计算 kernel 已退出，未保存科研中间对象或最终表达式；本报告只消费当时的运行统计，不重新执行 evaluator。

## 输入与适用范围

- 当前源码工作树，提交锚点 `9d4592f`，包含未提交修改；提交身份不代表结果基准。
- `Examples/EEC/BackToBackSoftProblem.wl` 的 outgoing fundamental Wilson dipole，`PolarizationReference -> SCETIINVector`，一个 massless quark flavor、`TF=1/2`。
- 目标为二圈 integrated Bare；另外计算零圈、一圈供同次独立关系检查。一般 `D`、有限正 `EECSoftRapidityTime`、`bSquared > 0` 保留。
- 不执行 regulator limit、Laurent/asymptotic expansion、finite-part 投影、counterterm 或 renormalization。
- 两个外层 workers；QGRAF 3.6、FORM 5.0.1，Wolfram Kernel 15.0.0 for Linux x86 (64-bit)。可执行文件来自当前运行环境。
- 临时 backend 工作目录已清理；没有设置 controller/worker 内存限额。

## 实测时间

开始时间（UTC）：2026-09-21T10:38:57.330059+00:00。下表秒数来自阶段 `AbsoluteTiming`，涵盖各调用的并行初始化、计算和清理。

| 阶段 | source tasks | 秒 |
| --- | ---: | ---: |
| 二圈源构造 | 154 | 41.951875 |
| 二圈积分与 Bare 装配 | 全部 154 项 | 18.692443 |
| 一圈源构造 | 9 | 6.173977 |
| 一圈积分与 Bare 装配 | 全部 9 项 | 5.730822 |
| 零圈源构造 | 1 | 0.043502 |
| 零圈积分与 Bare 装配 | 全部 1 项 | 0.002027 |

二圈两个生产阶段合计 **60.644318 秒**。包括启动、加载、低阶计算、检查驱动和退出在内的监测墙钟时间为 **80.179895 秒**。本次不报告加速比，也不把源码任务数当成物理成功证明。

## 内存时间线

![本次进程 RSS 时间线与热力图](memory_timeline.png)

约每秒采样本次 controller、workers 和可观察到的后代进程 RSS，共 75 个采样时刻。采样到的 RSS 总和峰值为 **2194.766 MiB**（约 2.143 GiB），在启动后约 63.594 秒、二圈积分阶段。

采样的阶段峰值如下（MiB）；各列分别取最大值，不能把不同时间发生的峰值相加。未采到独立时刻的零圈及物理检查阶段不填入推测值。

| 阶段 | controller 峰值 | workers 合计峰值 | 同时刻进程 RSS 总和峰值 |
| --- | ---: | ---: | ---: |
| 启动／加载 | 255.438 | 0.000 | 255.438 |
| 二圈源构造 | 917.508 | 629.852 | 1542.297 |
| 二圈积分 | 1600.559 | 665.797 | 2194.766 |
| 一圈源构造 | 460.234 | 514.297 | 974.531 |
| 一圈积分 | 460.234 | 937.473 | 1397.699 |

RSS 总和可能重复统计共享页，不是机器独占物理内存，也不是 Wolfram `MemoryInUse[]`。采样可能遗漏短暂峰值及短命 FORM/QGRAF 进程；本次 CSV 实际采到的是各 WolframKernel 进程。阶段标线使用监测侧收到事件的时刻，受输出传输和轮询延迟影响；精确阶段时长以表中 `AbsoluteTiming` 为准。此图描述本次工作集，不证明任意高圈输入的内存增长已受控。

原始测量：[CSV](memory_timeline.csv)；事件和阶段统计：[JSON](run_summary.json)；图表：[PDF](memory_timeline.pdf)。这些文件仅记录本次用户要求的性能观测，不作为下一次计算的物理参考或缓存。

## 物理检查的剩余条件

对同一正则化定义，分解 `S = 1 + S1 + S2 + ...`，在耦合幂保留于各阶结果的约定下，独立 Abelian 指数化要求二圈 `CF^2` 系数等于一圈 `CF` 系数平方的一半。指数正则化的测量在 Laplace 表示中逐粒子因子化，支持这一检验；理论依据见 Li–Neill–Zhu, *An exponential regulator for rapidity divergences*, Section 3（[论文](https://inspirehep.net/files/1783af03dee22074c7f521a1ab369d0a)，[DOI](https://doi.org/10.1016/j.nuclphysb.2020.115193)）。该关系不需要展开 regulator，也不能替代非阿贝尔通道、一般 Ward 恒等式或其他物理检验。

下一次明确请求的 fresh 计算应在退出 kernel 前，直接按模型声明的 `SCETIICF` 分解同次结果、核对非零系数与完整颜色结构，再检查上述恒等式。完成对象只读访问不得触发重新积分。当前未完成条件维护在 `PLAN.md`，本报告不把这次无效检查记作通过。
