# AMFlow 独立数值路径

`EvaluateAMFlowIntegral[problem, integral, point, backend]` 从一个 `IBPProblem`
和一个族积分直接计算固定维数、固定运动学点的数值。AMFlow 自行约化、构造辅助质量
微分方程并确定边界；入口不接收 EFTrix 的 04 约化表、05 微分方程、边界常数或解析值。
它随 `Kernel/EFTrix.wl` 和独立的 `Kernel/Mathematics.wl` 加载，不参与解析生产路线的算法选择。

## 当前数学范围

- 传播子有效指数在给定点为整数；零幂和负整数分子保留。
- 无 cut 的圈积分，以及下述可精确消去测量 δ 的 cut 积分。
- 活跃二次传播子为正有理倍的动量平方减质量平方；也接收线性传播子。
- 虚圈各活跃传播子须声明 `+i0` 或 `-i0`。二次线按实际动量依赖确定每个圈的处方；
  线性线需要时连同 `i0` 一起反向，并乘回整数幂的符号。互不连接的圈可以有不同处方。
- `point` 显式给出维数和全部运动学参数。维数是实有理数，运动学值允许精确有理复数。
  `IBPProblem` 的 `NumericRules` 不作为求值点使用；声明的 `BranchConditions` 必须在该点成立。

不属于这些数学形式时返回 `None`，不启动求值。配置错误、未给全的数值点、进程失败、
超时和文件读写失败返回 `Failure`。非整数正规化幂不会被近似成整数。

AMFlow 的 `Prescription` 是逐圈列表，EFTrix 的同名字段是逐传播子列表。AMFlow 的
`Cut` 对应末态正能量相空间，而 EFTrix 的 `Cut` 还可表示线性测量 δ 和二次投影约束。
因此不直接互译这两种 cut 记录。入口从原始传播子建立独立标量积坐标，按实际约束
消去一阶 δ，保留绝对 Jacobian、Gram 支撑和 `CutEnergyMomenta` 的正能量条件。
`FutureDirections` 给出能量定向。整个转换不调用生产路线的参数图、DE 或边界求值器。

剩余数学形式决定转换：

| 支撑与剩余积分 | AMFlow 输入 |
|---|---|
| 测量固定所有实动量标量积，仍有虚圈 | 实动量作为具有固定 Gram 的外部向量；直接计算原虚圈积分 |
| 测量固定全部积分变量 | 精确 δ 消元值，无需启动 AMFlow |
| 正定二次椭球上的有理角积分 | 改变维数的标准无质量二体相空间；只含两条物理 cut |
| 两变量秩一抛物支撑上的有理积分 | 改变维数的欧氏一圈，Wick 旋转为普通 AMFlow 虚圈 |

所有保留的正能量条件与子 Gram 条件都必须由相应完整支撑蕴含；普通分母不能在支撑
内部有零点。积分端点奇点按维数的亚纯延拓处理。闭支撑为空时由实代数条件精确得零；
整个支撑塌缩的阈值点不赋零，返回 `None`。
更高阶 cut、未消完的混合实虚积分或上述形式之外的支撑返回 `None`。

### 测度与独立转换

对 `L` 个实积分动量、`E` 个独立外部向量，消元后的积分写为
`C Integrate[g(z)^α Product[L_j(z)^(-ν_j)], z]`，其中
`α=(D-E-L-1)/2`。`C` 包含原始标量积测度与 δ 消元的绝对行列式。
若 `G_ext` 是外部 Gram 矩阵，`A` 是从独立标量积到 cut 多项式及剩余坐标的线性矩阵，则

```text
C = Product[π^((D-E-i+1)/2)/Γ((D-E-i+1)/2), {i,1,L}]
    |det G_ext|^((E+1-D)/2) / |det A|.
```

若 `g=γ-(z-c).K.(z-c)`、`K>0`，有 `n` 个剩余坐标，取
`d=2α+n+3`、`P²=4`、`P.r_i=0`、`r_i.r_j=-γ Inverse[K][[i,j]]`。
在 `k²=(P-k)²=0` 上令 `z_i=c_i-r_i.k`。乘回 AMFlow 二体相空间的因子为

```text
C 4 (2π)^(d-2) γ^(α+n/2) Γ(α+1) / (sqrt(det K) π^(α+1)).
```

未 cut 的线性分母加上 `k²` 完成平方，在第一条物理 cut 上恒等；没有将测量 δ
变成额外末态粒子。外部 Gram 只需有理数，不引入近似平方根运动学。

若仿射变换后 `g=κ(X-Y²)`、`κ>0`，取 `d=2α+3`、`X=l_E²`、`Y=l_E·n_E`。
欧氏分母 `a+bX+cY` 映为 `s(b k²+c n·k-a)`，其中 `n²=-1`，`s` 使二次系数为正。
乘回的因子是

```text
C |Jacobian| κ^α Γ(α+1) sqrt(π) Product[(-s_j)^ν_j].
```

这里 `C` 的定义尚未包含该仿射变换的 Jacobian。以上关系先在共同收敛域成立，再按同一
分支亚纯延拓到请求维数；没有有限宽度 δ 的拟合或丢弃虚部。

## 版本与配置

本地安装为官方 **AMFlow 2.0**，固定提交
[`2b751f08f48efcf9257b966af3e42bf8f9b35b7a`](https://gitlab.com/multiloop-pku/amflow/-/commit/2b751f08f48efcf9257b966af3e42bf8f9b35b7a)，
本机位于 `Toolchain/amflow-2.0/`，不纳入 Git。模块不假定这个安装位置；
本地路径统一由 `Config/local.env` 声明，完整工具链配置见 [Toolchain.md](Toolchain.md)。

按[官方安装说明](https://gitlab.com/multiloop-pku/amflow/-/blob/2b751f08f48efcf9257b966af3e42bf8f9b35b7a/README.md)
在 AMFlow 的 `ibp_interface/Kira/install.m` 设置 Kira 与 Fermat 可执行文件路径。
本机已配置现有工具链的 Kira 3.1、Fermat 7.9b。求值使用 2.0 的 Mathematica
微分方程求解器 `DESolver -> "MMA"`，不要求额外构建 C++/WSTP 求解器。

`backend` 接受以下键：

| 键 | 含义与缺省 |
|---|---|
| `"PackageFile"` | 必填，已配置安装的 `AMFlow.m` 绝对路径 |
| `"KernelExecutable"` | Wolfram 内核；缺省为当前内核可执行文件 |
| `"KernelArguments"` | 启动参数字符串列表；使用当前内核时继承其显式 `-pwfile` 参数，否则缺省 `{}` |
| `"JobDirectory"` | 已存在的临时目录根；缺省 `$TemporaryDirectory` |
| `"WorkingPrecision"` | AMFlow 工作精度，缺省 80 |
| `"ExpansionOrder"` | 辅助质量展开截断阶，缺省 100 |
| `"ExtraExpansionOrder"` | 辅助质量额外展开阶，缺省 30 |
| `"TimeConstraint"` | 本项外部执行时限（秒），缺省 300，可设 `Infinity` |

工作精度与辅助质量截断阶是数值计算参数，不是经过认证的误差界。
求解维数映射到 `BlackBoxAMFlow` 的 `eps = (4-d)/2`；不拟合 ε Laurent 系数。

## 调用与结果

已有 `problem`、其族积分 `integral` 和明确的数值替换 `point` 时，
在通过 `Runtime/eftrix-exec` 启动、已载入本地环境配置的内核中调用：

```wl
Get[FileNameJoin[{projectRoot, "Kernel", "Mathematics.wl"}]];
numeric = EFTrix`EvaluateAMFlowIntegral[
  problem, integral, point,
  <|"PackageFile" -> Environment["EFTRIX_AMFLOW_PACKAGE"]|>
];
```

成功结果保留 `Integral`、`Point`、`Dimension`，并提供：

- `AMFlowValue`：AMFlow 转换后积分的归一化数值；虚圈测度为
  `d^d l/(i σ π^(d/2))`，标准二体相空间为裸 δ 积分除以 `(2π)^(d-2)`。
- `Normalization`：恢复原族积分的精确因子，包括 δ 消元、维数变换与测度。
- `Value`：对应 EFTrix 原始族积分的 `Product[d^D l_r]` 与原始 cut 定义。
- `AMFlowDimension`、`Transformation`：实际求解维数和所用数学转换。
- `AMFlowVersion`：实际载入的包版本。

完全消元或严格空支撑的结果只返回 `Value` 与 `Transformation`，不伪报 AMFlow 求值。

返回值按请求的积分标签提取；AMFlow 同时返回的附带主积分不参与选择。

模型、相空间和源系数中额外的 `2π`、耦合或测量因子仍属于各自定义，不能重复乘入族积分。
解析值的独立数值求值及比较应在调用方的一次性检查中进行，不写入生产 Example 或运行时自检。

每次调用只执行一个目标积分。AMFlow、它启动的 Wolfram 子内核和外部程序均处于该项独占
的临时目录中；使用当前输入，不读既往缓存，完成、失败和超时后清理目录与进程树。
失败记录保留原问题、目标、数值点及真实执行错误。结果返回内存，不自动保存。

## 一次性验证

使用上面的最新安装、60 位工作精度和辅助质量展开阶 80。2026-10-18 的无 cut 验证：

| 数学对象 | 独立参照 | 结果 |
|---|---|---|
| 等质量泡图，`D=18/5, m²=1, p²=-1` | `Gamma[1/5] Integrate[(1+x(1-x))^(-1/5),{x,0,1}]` 的直接数值积分 | 归一化值相对差约 `5.5×10^-28` |
| 无质量泡图，`D=18/5, p²=2, -i0` | `Gamma[1/5] Gamma[4/5]^2/Gamma[8/5] 2^(-1/5) Exp[-I Pi/5]` | 恢复裸圈测度后相对差约 `2.3×10^-28` |

同一点的 `+i0` 求值也已完成，保留了非零复相位。单项四秒超时返回真实
`BackendTimeLimit`，保留输入，执行目录清理完成。

2026-10-19，直接消费现有 `03-families.wxf` 的原始问题和目标，未读取解析约化或主积分结果。
以下为真实 AMFlow 进程的结果；参照在本轮单独求值：

| 原始数学对象 | 数值（省略后续位） | 独立参照与相对差 |
|---|---|---|
| RR 三粒子相空间，含三个测量约束；`D=22/5, Q=1, (y,ξ,κ,z)=(1,3/10,1/20,2/5)` | `109.8395243415024399127` | 一维角积分的 Beta／Gauss 表达式，`2.5×10^-26` |
| 软相空间，两个普通分母各一次；`D=26/5, Q=1, (x,s,w)=(3/10,7/5,1)` | `-713.6881047323264712224` | 欧氏一圈的直接 Feynman 参数积分，`4.1×10^-28` |
| 固定测量后的 RV 单质量三角形，`-i0`；`D=18/5, Q=1, (y,ξ)=(1,3/10)` | `-141.3464561703860121687 - 194.5467067955904564367 I` | 两体测量相空间乘单质量三角形的 Gamma 表达式，`2.3×10^-28` |
| 同一运动学点的 RV 线性／二次混合传播子，线性线需反向处方 | `-141.3464561703860121687 - 194.5467067955904564367 I` | 零质量程函线的独立 Schwinger／Beta 表达式，`8.1×10^-28` |

这几个实积分的残余虚部与数值误差同阶；RV 的非零复相位未被丢弃。

现有 148 个族的 936 个目标在上述各类内点全部完成转换检查：

| 转换 | 目标数 |
|---|---:|
| 椭球角积分 | 188 |
| 抛物支撑 | 24 |
| 固定测量后的虚圈 | 712 |
| 完全 δ 消元 | 4 |
| 无 cut 虚圈 | 8 |

这是全量输入转换覆盖检查；上表四项为实际数值交叉检验，不表示已对 936 项全部运行 AMFlow。

另外直接检查
`Integrate[δ₊(k²-1) δ(n·k-2),d^D k] = π^((D-1)/2) 3^((D-3)/2)/Γ((D-1)/2)`
（`n²=1`、未来指向），确认 measurement δ 不会被误作第二条物理壳层而算成零。
负能量空支撑严格得零，塌缩阈值和高阶 cut 正确返回 `None`。官方 CodeInspector 无报告项。
检查在内存和一次性诊断目录中进行，不建立永久测试套件。

### 2026-10-22：恢复到当前代码并全量核对 Order2 主积分

后端取自 d5fa5bc，随 `Kernel/Mathematics/ImplementationFiles.wl` 加载，`EvaluateAMFlowIntegral`
为公开名。当前 `ibpQuadraticPropagatorData` 多一个参数表参数，虚圈转换按新接口传入族的
`Parameters`；否则二次传播子数据不求值，所有虚圈与固定测量后的虚圈都会返回 `None`。

核对对象是 05 的实际求值输入：从 04 的 `MasterIntegralCombination` 经
`ibpSourceMasterEvaluationPrepare`、`ibpSourceMasterCollectionPrepare` 得到 74 个族任务
（单位尺度的 IBP 问题、待求主积分与运动学条件），每个任务用 05 的
`ibpMasterEvaluationItemInputs` 求出解析值，再把同一问题、同一主积分交给 AMFlow
（工作精度 30，展开阶 50/20）。点取在声明的定义域内、使该主积分取非零分支的有理点
（随机取样，不行则由分支条件 `FindInstance`）。解析值中的路径积分逐层数值积分，Mellin
边界常数的极限在收敛区内直接取值，因此维数取在各表示的收敛区中：一般 `D=46/5`；
RV 顶扇区的 Mellin 积分要求 `D<6` 或 `D<4`，相应取 `D=26/5`（3 个）与 `D=18/5`（4 个）。

| 结果 | 主积分数 |
|---|---:|
| 05 的 116 个主积分中与 AMFlow 一致（最大相对差 4×10⁻¹⁴，多数 10⁻¹⁵–10⁻¹⁶） | 116 |
| 其中闭式 / 含路径积分与 Mellin 边界常数 | 70 / 46 |
| AMFlow 转换：椭球角积分 / 固定测量后的虚圈 / 抛物支撑 / δ 完全消元 / 无 cut 虚圈 | 75 / 33 / 4 / 2 / 2 |

纯虚圈族 42、44 的分支条件含该族参数之外的符号（`Element[projection, Reals]`），AMFlow 的
定义域检查无法判真；核对时只保留只含族参数的条件，生产数据未改。
