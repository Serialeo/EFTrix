# EEC soft function 一圈实测

本次从提交 `8789a0644a7ab9f6826eb83c2e1b5ed353986187` 的当前源码启动 fresh Wolfram kernel，完成一圈 integrated Bare。进程退出码为 0。没有读取旧计算结果；没有执行 regulator limit、Laurent expansion 或重整化。

## 计算范围与结果

使用 `Examples/EEC/BackToBackSoftProblem.wl` 中的 outgoing-dipole、指数快度正则化声明，调用 `EECSoftRequest[1]`。为记录阶段边界，依次调用 Example 包装函数内部相同的两个公开阶段：`BuildBareIntegralSources` 和 `EvaluateBareIntegralCollection`；没有筛选贡献或更改数学路径。

本次构造了 9 个积分任务：8 个无 cut 粒子、含 1 个积分变量的任务，以及 1 个单 cut 粒子、含 2 个积分变量的任务。全部任务交给 collection；它完成覆盖检查及求值装配，返回 `BareMatrixElementIR`，一般 regulator 依赖保留。对最终对象仅执行结构校验，没有重新积分。

本次返回的一圈项，令 $\tau=\mathrm{EECSoftRapidityTime}$、$b^2=\mathrm{bSquared}$、$g_s=\mathrm{SCETIIStrongCoupling}$，为

$$
S_{\mathrm{bare}}^{(1)}=
\frac{2^{2-D}\pi^{-D/2} C_F g_s^2\tau^{4-D}\Gamma(D/2-2)^2}{\Gamma(D/2-1)}
\,{}_2F_1\!\left(D/2-2,D/2-2;D/2-1;-\frac{b^2}{4\tau^2}\right).
$$

这里 $b^2>0$、$\tau>0$，$D$ 保持一般值及亚纯 poles。这是一圈项，不包含额外手加的 Born 常数。它是当前实现本次实际得到的结果；本轮没有执行独立 Ward 恒等式、规范参考独立性或文献公式比较，不能据此宣称物理验收全部通过。

### 完整 Bare 表达式与原始返回

上式中的 $C_F=\mathrm{SCETIICF}$ 为基本表示二次 Casimir，$D$ 为时空维数；$g_s$ 是模型声明的强耦合，质量维数为 $(4-D)/2$。$b^2$ 是横向位置的正平方长度，$\tau=e^{-\gamma_E}/\nu>0$ 是有限的快度正则化长度。本次没有把耦合改写为 $\alpha_s$，也没有额外插入 $\mu$ 因子。

完整标量表达式按本次输出的 Wolfram Language 符号和因子写为（仅调整换行）：

```wolfram
(2^(2 - D) * EECSoftRapidityTime^(4 - D) *
 Pi^(1 + (-2 + D)/2 - D) * SCETIICF * SCETIIStrongCoupling^2 *
 Gamma[-1 + (-2 + D)/2]^2 *
 Hypergeometric2F1[
   -1 + (-2 + D)/2,
   -1 + (-2 + D)/2,
   (-2 + D)/2,
   -1/4*bSquared/EECSoftRapidityTime^2
 ]) / Gamma[(-2 + D)/2]
```

以下逐字保留本次终端记录中的完整返回对象，包含 `IRScalar`、regulator 状态与计算目标；这是终端显示文本，未作为可重新加载的序列化文件：

```text
InputForm[BareMatrixElementIR[IntegratedBareMatrixElement, <|Expression -> IRScalar[(2^(2 - D)*EECSoftRapidityTime^(4 - D)*Pi^(1 + (-2 + D)/2 - D)*SCETIICF*SCETIIStrongCoupling^2*Gamma[-1 + (-2 + D)/2]^2*Hypergeometric2F1[-1 + (-2 + D)/2, -1 + (-2 + D)/2, (-2 + D)/2, -1/4*bSquared/EECSoftRapidityTime^2])/Gamma[(-2 + D)/2]], BareRegulatorStatus -> Retained, CalculationTarget -> <|Stage -> Bare, AnalyticTarget -> <|Kind -> MatrixElement, Representation -> ImpactParameterSpace|>, Renormalization -> None|>|>]]
```

这里只转录同次已完成结果，没有重新执行 evaluator 或积分。

## 执行配置与资源

- 节点：EFTrix 开发容器 `/workspace/EFTrix`；Wolfram 15.0.0，Linux x86-64。
- CPU：容器可用 16 个逻辑核；source 与 integration 阶段分别显式设置 4 个 worker。
- 后端：当前运行时提供的 QGRAF 3.6、FORM 5.0.1；FORM flavor 为单进程 `FORM`。仅声明 backend 不代表每种运算实际调用它。
- 未增加 controller／worker 内存额度、载荷上限或内存超限拒绝机制。

| 指标 | 本次观测 |
|---|---:|
| 内核启动到退出的监测总时长 | 21.055 s |
| Source construction | 7.285 s |
| Integration 与 Bare assembly | 7.173 s |
| 阶段计时之前的内核／包初始化 | 5.908 s |
| 观测到的累计进程 CPU 时间 | 41.57 CPU-s |
| 按总时长平均的观测 CPU 占用 | 197.4%（约 1.97 核） |
| 采样区间内进程树 CPU 峰值 | 1540.8%（约 15.41 核） |
| 进程树 RSS 总和峰值 | 1.393 GiB |
| 进程树 PSS 总和峰值 | 1.086 GiB |
| 采样数／目标间隔／最大间隔 | 85 / 0.250 s / 0.252 s |
| 采样捕获的不同进程身份数 | 16（含启动辅助程序） |

CPU 峰值主要来自主内核的原生多线程活动；4 个 worker 的调度设置不是整个进程树的 CPU 核数上限。source 阶段与 integration 阶段各自创建、关闭 worker，热力图显示两组进程生命周期和中间的工作集下降。该观测不能单独证明增加或减少 worker 会更快。

## 热力图与采样口径

![任务进程树 CPU 与内存热力图](cpu_memory_heatmap.png)

[PDF 图](cpu_memory_heatmap.pdf)；[宿主机逐核 CPU 热力图](host_cpu_heatmap.png)。宿主机逐核图包含其他容器和用户负载，不能把其中全部占用归因于 EEC。

采样器在启动内核前开始计时，跟踪该进程及其后代，以 PID 和启动时间区分身份，持续到退出。CPU 来自 `/proc/PID/stat` 的用户态与内核态时间增量，100% 表示一个逻辑核。RSS 来自驻留页数；PSS 来自 `smaps_rollup`，按比例计算共享页。RSS 总和会重复计入共享页，PSS 更适合观察该进程树的物理内存占用。采样器自身不计入任务进程树。

这是覆盖完整运行时段的离散采样，不是每个瞬间的精确追踪。寿命短于采样间隔的 QGRAF／FORM 或启动辅助进程可能未被捕获；峰值是观测峰值，累计进程 CPU 时间也可能遗漏退出前的最后一段及短命进程。Linux `wait4` 返回的已回收子进程 CPU 时间另存于 JSON，未将其当作完整后代总 CPU 时间；宿主机逐核占用也不用于补算任务消耗。

本次统计和最终解析结果仅是本次实测报告，不作为后续计算的输入或物理正确性基准。

## 输出与清理

- `resources.csv`：完整时段的进程树 CPU、RSS、PSS 汇总。
- `processes.csv`：逐进程资源采样，包括实际进程名、线程数及身份。
- `host_cpu_cores.csv`：宿主机逐逻辑核占用。
- `run_summary.json`：配置、阶段事件、同次最终输出和测量摘要。

最终检查显示 `Kernels[]` 为空，运行后容器进程列表中没有本次内核或 backend。独占 backend 通信目录为空后删除。临时执行／采样／绘图脚本及绘图缓存已清理；没有保留科研中间态、程序测试脚本或修改 Notebook 输出。
