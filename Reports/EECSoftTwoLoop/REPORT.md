# EEC soft function 完整二圈实测

本次从提交 `8789a0644a7ab9f6826eb83c2e1b5ed353986187` 的当前源码启动 fresh Wolfram kernel，完成 `EECSoftRequest[2]` 指定的 integrated Bare。全部 154 个 source tasks 交给同次 collection，最终返回 `BareMatrixElementIR`，进程退出码为 0。没有使用以前保存的计算结果。

## 计算范围与完成状态

物理声明来自 `Examples/EEC/BackToBackSoftProblem.wl`：SCET-II outgoing dipole、源复位移实现的指数快度正则化、正的横向平方距离，以及 reference 模型中的一个无质量 quark flavor（`T_F=1/2`）。不隐式添加一般 `n_f` 求和。

为记录阶段时间，调用 Example 包装函数内相同的两个公开阶段：`BuildBareIntegralSources` 和 `EvaluateBareIntegralCollection`。请求为二圈、`TargetStage -> "Bare"`，未筛选贡献、未修改数学路径。全部当前 source 集合完成求值、覆盖检查及最终装配；最终对象只做结构检查和表达式显示，没有为报告重新执行积分。

| Cut 粒子数 | 每任务积分变量数 | 构造并提交的任务数 |
|---:|---:|---:|
| 0 | 2 | 113 |
| 1 | 3 | 36 |
| 2 | 4 | 5 |
| 合计 | — | 154 |

表中记录的是结构信息；没有用 cut 粒子数猜测 Born-relative R/V 标签。这次所有 source tasks 均被完整 Bare 接受，未处理任务数为 0。数学分组可以同时处理多个 source，不能把 154 解释为独立 evaluator 调用次数。未执行 regulator limit、渐近／Laurent 展开、finite-part 投影、counterterm 或重整化。

本报告中的表达式是**二圈项**，未额外相加 Born 和一圈项。当前实现本次返回完整解析结果，不等同于独立物理验收已经完成；本轮未执行 Ward 恒等式、规范参考独立性、非阿贝尔指数化或文献公式比较。

## 完整 Bare 表达式

采用以下符号：

| 输出符号 | 含义 |
|---|---|
| `D` | 一般时空维数，保留亚纯 poles |
| `EECSoftRapidityTime` | $\tau=e^{-\gamma_E}/\nu>0$，有限快度正则化长度 |
| `bSquared` | $b^2>0$，横向位置的正平方长度 |
| `SCETIIStrongCoupling` | $g_s$，模型中的强耦合，质量维数 $(4-D)/2$ |
| `SCETIICF` | $C_F$，基本表示二次 Casimir |
| `SCETIINc` | $N_c$，模型的颜色数 |

没有把耦合改写为 $\alpha_s$，也未手工插入 $\mu$ 因子。以下是本次最终 `Expression` 的完整 Wolfram Language 文本，包含所有系数、相位、特殊函数及其参数，无省略号；外层 `IRScalar` 是最终标量表示。相位保留本次实际返回的形式，不进行额外处方简化。

```wolfram
IRScalar[(2^(3 - 2*D)*EECSoftRapidityTime^(8 - 2*D)*SCETIICF^2*SCETIIStrongCoupling^4*
    Gamma[-1 + (-2 + D)/2]^4*Hypergeometric2F1[-1 + (-2 + D)/2, -1 + (-2 + D)/2, (-2 + D)/2,
      -1/4*bSquared/EECSoftRapidityTime^2]^2)/(Pi^D*Gamma[(-2 + D)/2]^2) +
  (2^(7 - 3*D)*EECSoftRapidityTime^(8 - 2*D)*Pi^(7/2 + (-2 + D)/2 - (3*D)/2)*SCETIICF*SCETIINc*
    SCETIIStrongCoupling^4*Gamma[(-6 + D)/2 + (-2 + D)/2]^2*
    Hypergeometric2F1[(-6 + D)/2 + (-2 + D)/2, (-6 + D)/2 + (-2 + D)/2, (-2 + D)/2,
     -1/4*bSquared/EECSoftRapidityTime^2])/(E^((I/2)*D*Pi)*(-1 + Cos[D*Pi])*Gamma[(-3 + D)/2]*
    Gamma[(-2 + D)/2]) - (8^(2 - D)*E^((I/2)*D*Pi)*EECSoftRapidityTime^(8 - 2*D)*
    Pi^(7/2 + (-2 + D)/2 - (3*D)/2)*SCETIICF*SCETIINc*SCETIIStrongCoupling^4*Csc[(D*Pi)/2]^2*
    Gamma[(-6 + D)/2 + (-2 + D)/2]^2*Hypergeometric2F1[(-6 + D)/2 + (-2 + D)/2,
     (-6 + D)/2 + (-2 + D)/2, (-2 + D)/2, -1/4*bSquared/EECSoftRapidityTime^2])/
   (Gamma[(-3 + D)/2]*Gamma[(-2 + D)/2]) + (2^(8 - 3*D)*EECSoftRapidityTime^(8 - 2*D)*
    Pi^(1 + (-1 + D)/2 - (3*D)/2)*SCETIICF*SCETIIStrongCoupling^4*
    Beta[(-4 + D)/2, (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2]*Gamma[-4 + D]^2*
    HypergeometricPFQ[{-4 + D, -4 + D}, {-3 + D}, -1/4*bSquared/EECSoftRapidityTime^2])/
   ((-4 + D)*(-1 + D)*Gamma[-1 + D/2]*Gamma[(-1 + D)/2]) -
  (3*2^(6 - 3*D)*D*EECSoftRapidityTime^(8 - 2*D)*Pi^(1 + (-1 + D)/2 - (3*D)/2)*SCETIICF*
    SCETIIStrongCoupling^4*Beta[(-4 + D)/2, (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2]*Gamma[-4 + D]^2*
    HypergeometricPFQ[{-4 + D, -4 + D}, {-3 + D}, -1/4*bSquared/EECSoftRapidityTime^2])/
   ((-4 + D)*(-1 + D)*Gamma[-1 + D/2]*Gamma[(-1 + D)/2]) +
  (2^(5 - 3*D)*D^2*EECSoftRapidityTime^(8 - 2*D)*Pi^(1 + (-1 + D)/2 - (3*D)/2)*SCETIICF*
    SCETIIStrongCoupling^4*Beta[(-4 + D)/2, (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2]*Gamma[-4 + D]^2*
    HypergeometricPFQ[{-4 + D, -4 + D}, {-3 + D}, -1/4*bSquared/EECSoftRapidityTime^2])/
   ((-4 + D)*(-1 + D)*Gamma[-1 + D/2]*Gamma[(-1 + D)/2]) +
  (2^(5 - 3*D)*D*EECSoftRapidityTime^(8 - 2*D)*Pi^(1 + (-1 + D)/2 - (3*D)/2)*SCETIICF*SCETIINc*
    SCETIIStrongCoupling^4*Beta[(-4 + D)/2, (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2]*Gamma[-4 + D]^2*
    HypergeometricPFQ[{-4 + D, -4 + D}, {-3 + D}, -1/4*bSquared/EECSoftRapidityTime^2])/
   ((-4 + D)*(-1 + D)*Gamma[-1 + D/2]*Gamma[(-1 + D)/2]) +
  (2^(4 - 3*D)*D^2*EECSoftRapidityTime^(8 - 2*D)*Pi^(1 + (-1 + D)/2 - (3*D)/2)*SCETIICF*SCETIINc*
    SCETIIStrongCoupling^4*Beta[(-4 + D)/2, (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2]*Gamma[-4 + D]^2*
    HypergeometricPFQ[{-4 + D, -4 + D}, {-3 + D}, -1/4*bSquared/EECSoftRapidityTime^2])/
   ((-4 + D)*(-1 + D)*Gamma[-1 + D/2]*Gamma[(-1 + D)/2]) -
  (3*2^(7 - 3*D)*EECSoftRapidityTime^(8 - 2*D)*Pi^(1 + (-1 + D)/2 - (3*D)/2)*SCETIICF*SCETIINc*
    SCETIIStrongCoupling^4*Beta[(-4 + D)/2, 1 + (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2]*
    Gamma[-4 + D]^2*IRKampeDeFeriet[{}, {1, 1, (-4 + D)/2}, {-1 + (-4 + D)/2 + (-2 + D)/2,
      -1 + (-4 + D)/2 + (-2 + D)/2, 1 + (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2},
     {-3 + (4 - D)/2 + (-2 + D)/2 + D}, {(-2 + D)/2}, {(-2 + D)/2}, 1,
     -1/4*bSquared/EECSoftRapidityTime^2])/((-4 + D)*Gamma[-1 + D/2]*Gamma[(-1 + D)/2]) +
  (2^(7 - 3*D)*D*EECSoftRapidityTime^(8 - 2*D)*Pi^(1 + (-1 + D)/2 - (3*D)/2)*SCETIICF*SCETIINc*
    SCETIIStrongCoupling^4*Beta[(-4 + D)/2, 1 + (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2]*
    Gamma[-4 + D]^2*IRKampeDeFeriet[{}, {1, 1, (-4 + D)/2}, {-1 + (-4 + D)/2 + (-2 + D)/2,
      -1 + (-4 + D)/2 + (-2 + D)/2, 1 + (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2},
     {-3 + (4 - D)/2 + (-2 + D)/2 + D}, {(-2 + D)/2}, {(-2 + D)/2}, 1,
     -1/4*bSquared/EECSoftRapidityTime^2])/((-4 + D)*Gamma[-1 + D/2]*Gamma[(-1 + D)/2]) +
  (3*2^(8 - 3*D)*EECSoftRapidityTime^(8 - 2*D)*Pi^(1 + (-1 + D)/2 - (3*D)/2)*SCETIICF*SCETIINc*
    SCETIIStrongCoupling^4*Beta[1 + (-4 + D)/2, (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2]*
    Gamma[-4 + D]^2*IRKampeDeFeriet[{(4 - D)/2 + (-4 + D)/2 + (-2 + D)/2}, {1, 1},
     {-1 + (-4 + D)/2 + (-2 + D)/2, -1 + (-4 + D)/2 + (-2 + D)/2},
     {-3 + (4 - D)/2 + (-2 + D)/2 + D}, {(-2 + D)/2}, {(-2 + D)/2}, 1,
     -1/4*bSquared/EECSoftRapidityTime^2])/((-4 + D)*Gamma[-1 + D/2]*Gamma[(-1 + D)/2]) -
  (2^(8 - 3*D)*D*EECSoftRapidityTime^(8 - 2*D)*Pi^(1 + (-1 + D)/2 - (3*D)/2)*SCETIICF*SCETIINc*
    SCETIIStrongCoupling^4*Beta[1 + (-4 + D)/2, (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2]*
    Gamma[-4 + D]^2*IRKampeDeFeriet[{(4 - D)/2 + (-4 + D)/2 + (-2 + D)/2}, {1, 1},
     {-1 + (-4 + D)/2 + (-2 + D)/2, -1 + (-4 + D)/2 + (-2 + D)/2},
     {-3 + (4 - D)/2 + (-2 + D)/2 + D}, {(-2 + D)/2}, {(-2 + D)/2}, 1,
     -1/4*bSquared/EECSoftRapidityTime^2])/((-4 + D)*Gamma[-1 + D/2]*Gamma[(-1 + D)/2])]
```

### 特殊函数的定义与分支

`Hypergeometric2F1` 是 Gauss 超几何函数，`HypergeometricPFQ` 的上下参数列表直接给出一般超几何函数。`Beta` 与 `Gamma` 均保留一般维数参数。令 $z=-b^2/(4\tau^2)<0$；负实参数轴上的解析延拓不穿越 Gauss 的正实分支切。

`IRKampeDeFeriet[A,B,C,D0,E0,F0,x,y]` 是具有明确解析定义的 Kampé de Fériet 函数，参数顺序和级数为

$$
\mathcal K(A;B;C\mid D_0;E_0;F_0;x,y)
=\sum_{m,n\ge0}
\frac{\prod_{a\in A}(a)_{m+n}\prod_{b\in B}(b)_m\prod_{c\in C}(c)_n}
     {\prod_{d\in D_0}(d)_{m+n}\prod_{e\in E_0}(e)_m\prod_{f\in F_0}(f)_n}
\frac{x^m y^n}{m!\,n!}.
$$

其中 $(a)_n$ 为 Pochhammer 符号，空参数列表的乘积为 1。此处的 `D0` 是函数下参数列表，与时空维数 `D` 不同。源码定义见 [TwoBodyAngles.wl](../../Kernel/Mathematics/Integrals/TwoBodyAngles.wl)；具体二圈参数映射和初始域见 [TwoCutUnitEndpointLaplace.wl](../../Kernel/Integration/Evaluators/TwoCutUnitEndpointLaplace.wl)。

本次最终表达式中该函数的自变量为 $(1,z)$。Euler–Beta 推导先在共同绝对收敛域及 $|z|<1$ 建立，再对参数作亚纯延拓，并从 $-1<z<0$ 沿有限 regulator 的负实轴延拓。若 Euler 权重为 $y^{a-1}(1-y)^{b-1}$、角 Gauss 上参数为 $u,v$、下参数为 $c$，初始域要求 $\Re a>0$、$\Re b>0$；角自变量为 $y$ 时还要求 $\Re(b+c-u-v)>0$，角自变量为 $1-y$ 时则要求 $\Re(a+c-u-v)>0$。这些条件定义推导起点，不要求在 $D\to4$ 附近把级数逐项当作收敛数值和；一般维数采用该亚纯延拓。

### 完整返回对象

以下为同次最终对象的完整 `InputForm`，包含目标和 regulator 状态；报告排版仅去掉行末空白：

```wolfram
BareMatrixElementIR["IntegratedBareMatrixElement",
 <|"Expression" -> IRScalar[(2^(3 - 2*D)*EECSoftRapidityTime^(8 - 2*D)*SCETIICF^2*
       SCETIIStrongCoupling^4*Gamma[-1 + (-2 + D)/2]^4*Hypergeometric2F1[-1 + (-2 + D)/2,
         -1 + (-2 + D)/2, (-2 + D)/2, -1/4*bSquared/EECSoftRapidityTime^2]^2)/
      (Pi^D*Gamma[(-2 + D)/2]^2) + (2^(7 - 3*D)*EECSoftRapidityTime^(8 - 2*D)*
       Pi^(7/2 + (-2 + D)/2 - (3*D)/2)*SCETIICF*SCETIINc*SCETIIStrongCoupling^4*
       Gamma[(-6 + D)/2 + (-2 + D)/2]^2*Hypergeometric2F1[(-6 + D)/2 + (-2 + D)/2,
        (-6 + D)/2 + (-2 + D)/2, (-2 + D)/2, -1/4*bSquared/EECSoftRapidityTime^2])/
      (E^((I/2)*D*Pi)*(-1 + Cos[D*Pi])*Gamma[(-3 + D)/2]*Gamma[(-2 + D)/2]) -
     (8^(2 - D)*E^((I/2)*D*Pi)*EECSoftRapidityTime^(8 - 2*D)*Pi^(7/2 + (-2 + D)/2 - (3*D)/2)*
       SCETIICF*SCETIINc*SCETIIStrongCoupling^4*Csc[(D*Pi)/2]^2*Gamma[(-6 + D)/2 + (-2 + D)/2]^2*
       Hypergeometric2F1[(-6 + D)/2 + (-2 + D)/2, (-6 + D)/2 + (-2 + D)/2, (-2 + D)/2,
        -1/4*bSquared/EECSoftRapidityTime^2])/(Gamma[(-3 + D)/2]*Gamma[(-2 + D)/2]) +
     (2^(8 - 3*D)*EECSoftRapidityTime^(8 - 2*D)*Pi^(1 + (-1 + D)/2 - (3*D)/2)*SCETIICF*
       SCETIIStrongCoupling^4*Beta[(-4 + D)/2, (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2]*Gamma[-4 + D]^2*
       HypergeometricPFQ[{-4 + D, -4 + D}, {-3 + D}, -1/4*bSquared/EECSoftRapidityTime^2])/
      ((-4 + D)*(-1 + D)*Gamma[-1 + D/2]*Gamma[(-1 + D)/2]) -
     (3*2^(6 - 3*D)*D*EECSoftRapidityTime^(8 - 2*D)*Pi^(1 + (-1 + D)/2 - (3*D)/2)*SCETIICF*
       SCETIIStrongCoupling^4*Beta[(-4 + D)/2, (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2]*Gamma[-4 + D]^2*
       HypergeometricPFQ[{-4 + D, -4 + D}, {-3 + D}, -1/4*bSquared/EECSoftRapidityTime^2])/
      ((-4 + D)*(-1 + D)*Gamma[-1 + D/2]*Gamma[(-1 + D)/2]) +
     (2^(5 - 3*D)*D^2*EECSoftRapidityTime^(8 - 2*D)*Pi^(1 + (-1 + D)/2 - (3*D)/2)*SCETIICF*
       SCETIIStrongCoupling^4*Beta[(-4 + D)/2, (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2]*Gamma[-4 + D]^2*
       HypergeometricPFQ[{-4 + D, -4 + D}, {-3 + D}, -1/4*bSquared/EECSoftRapidityTime^2])/
      ((-4 + D)*(-1 + D)*Gamma[-1 + D/2]*Gamma[(-1 + D)/2]) +
     (2^(5 - 3*D)*D*EECSoftRapidityTime^(8 - 2*D)*Pi^(1 + (-1 + D)/2 - (3*D)/2)*SCETIICF*SCETIINc*
       SCETIIStrongCoupling^4*Beta[(-4 + D)/2, (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2]*Gamma[-4 + D]^2*
       HypergeometricPFQ[{-4 + D, -4 + D}, {-3 + D}, -1/4*bSquared/EECSoftRapidityTime^2])/
      ((-4 + D)*(-1 + D)*Gamma[-1 + D/2]*Gamma[(-1 + D)/2]) +
     (2^(4 - 3*D)*D^2*EECSoftRapidityTime^(8 - 2*D)*Pi^(1 + (-1 + D)/2 - (3*D)/2)*SCETIICF*SCETIINc*
       SCETIIStrongCoupling^4*Beta[(-4 + D)/2, (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2]*Gamma[-4 + D]^2*
       HypergeometricPFQ[{-4 + D, -4 + D}, {-3 + D}, -1/4*bSquared/EECSoftRapidityTime^2])/
      ((-4 + D)*(-1 + D)*Gamma[-1 + D/2]*Gamma[(-1 + D)/2]) -
     (3*2^(7 - 3*D)*EECSoftRapidityTime^(8 - 2*D)*Pi^(1 + (-1 + D)/2 - (3*D)/2)*SCETIICF*SCETIINc*
       SCETIIStrongCoupling^4*Beta[(-4 + D)/2, 1 + (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2]*
       Gamma[-4 + D]^2*IRKampeDeFeriet[{}, {1, 1, (-4 + D)/2}, {-1 + (-4 + D)/2 + (-2 + D)/2,
         -1 + (-4 + D)/2 + (-2 + D)/2, 1 + (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2},
        {-3 + (4 - D)/2 + (-2 + D)/2 + D}, {(-2 + D)/2}, {(-2 + D)/2}, 1,
        -1/4*bSquared/EECSoftRapidityTime^2])/((-4 + D)*Gamma[-1 + D/2]*Gamma[(-1 + D)/2]) +
     (2^(7 - 3*D)*D*EECSoftRapidityTime^(8 - 2*D)*Pi^(1 + (-1 + D)/2 - (3*D)/2)*SCETIICF*SCETIINc*
       SCETIIStrongCoupling^4*Beta[(-4 + D)/2, 1 + (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2]*
       Gamma[-4 + D]^2*IRKampeDeFeriet[{}, {1, 1, (-4 + D)/2}, {-1 + (-4 + D)/2 + (-2 + D)/2,
         -1 + (-4 + D)/2 + (-2 + D)/2, 1 + (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2},
        {-3 + (4 - D)/2 + (-2 + D)/2 + D}, {(-2 + D)/2}, {(-2 + D)/2}, 1,
        -1/4*bSquared/EECSoftRapidityTime^2])/((-4 + D)*Gamma[-1 + D/2]*Gamma[(-1 + D)/2]) +
     (3*2^(8 - 3*D)*EECSoftRapidityTime^(8 - 2*D)*Pi^(1 + (-1 + D)/2 - (3*D)/2)*SCETIICF*SCETIINc*
       SCETIIStrongCoupling^4*Beta[1 + (-4 + D)/2, (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2]*
       Gamma[-4 + D]^2*IRKampeDeFeriet[{(4 - D)/2 + (-4 + D)/2 + (-2 + D)/2}, {1, 1},
        {-1 + (-4 + D)/2 + (-2 + D)/2, -1 + (-4 + D)/2 + (-2 + D)/2},
        {-3 + (4 - D)/2 + (-2 + D)/2 + D}, {(-2 + D)/2}, {(-2 + D)/2}, 1,
        -1/4*bSquared/EECSoftRapidityTime^2])/((-4 + D)*Gamma[-1 + D/2]*Gamma[(-1 + D)/2]) -
     (2^(8 - 3*D)*D*EECSoftRapidityTime^(8 - 2*D)*Pi^(1 + (-1 + D)/2 - (3*D)/2)*SCETIICF*SCETIINc*
       SCETIIStrongCoupling^4*Beta[1 + (-4 + D)/2, (4 - D)/2 + (-4 + D)/2 + (-2 + D)/2]*
       Gamma[-4 + D]^2*IRKampeDeFeriet[{(4 - D)/2 + (-4 + D)/2 + (-2 + D)/2}, {1, 1},
        {-1 + (-4 + D)/2 + (-2 + D)/2, -1 + (-4 + D)/2 + (-2 + D)/2},
        {-3 + (4 - D)/2 + (-2 + D)/2 + D}, {(-2 + D)/2}, {(-2 + D)/2}, 1,
        -1/4*bSquared/EECSoftRapidityTime^2])/((-4 + D)*Gamma[-1 + D/2]*Gamma[(-1 + D)/2])],
  "BareRegulatorStatus" -> "Retained", "CalculationTarget" ->
   <|"Stage" -> "Bare", "AnalyticTarget" -> <|"Kind" -> "MatrixElement",
      "Representation" -> "ImpactParameterSpace"|>, "Renormalization" -> None|>|>]
```

另附 [bare_expression.wl](bare_expression.wl) 和 [bare_result.wl](bare_result.wl)，分别保存同次最终表达式和最终对象；没有保存 source tree、catalog、未求值任务或计算 checkpoint。这些最终结果是本次报告附件，不是后续运行的输入或物理正确性基准。

## 执行配置与资源

- 开始时间（UTC）：`2026-09-21T12:22:50.549923+00:00`。
- 节点：EFTrix 开发容器 `/workspace/EFTrix`；Wolfram 15.0.0，Linux x86-64。
- 可用 CPU：16 个逻辑核；source 与 integration 阶段分别配置 4 个 worker。
- 当前运行时提供 QGRAF 3.6 和 FORM 5.0.1，FORM flavor 为 `FORM`；backend 路径由环境显式传入。
- 没有增加内存额度、载荷上限或内存超限拒绝机制。

| 指标 | 本次实测 |
|---|---:|
| 从内核启动到退出的全程时长 | 91.459 s |
| 内核／包初始化至 source 阶段开始 | 5.780 s |
| Source construction | 50.390 s |
| Integration 与 Bare assembly | 34.568 s |
| 观测到的累计进程 CPU 时间 | 430.38 CPU-s |
| 平均观测 CPU 占用 | 470.6%（约 4.71 核） |
| 采样区间进程树 CPU 峰值 | 1591.4%（约 15.91 核） |
| 进程树 RSS 总和峰值 | 2.466 GiB |
| 进程树 PSS 总和峰值 | 2.027 GiB |
| 采样数／目标间隔／最大间隔 | 366 / 0.250 s / 0.254 s |
| 捕获的不同进程身份数 | 15（含启动辅助程序） |

source 阶段的大部分时间可见约 4 核并发。integration 阶段开始后存在主要由主内核消耗 CPU 的区间，随后出现新的一组 worker；因此 4-worker 设置不是整个进程树的 CPU 核数上限。采样没有记录主内核当时的函数调用栈，不能仅从该热力图判定这段时间对应哪一个具体数学步骤。

两阶段之间，source worker 退出，进程树工作集明显下降；integration worker 随后启动。主内核保留本次后续步骤仍需要的对象。热力图描述本次实际生命周期，不构成任意高圈内存可扩展性的证明，也不能单凭一次运行推出最佳 worker 数。

## CPU 与内存热力图

![二圈任务进程树全程 CPU 与内存热力图](cpu_memory_heatmap.png)

[PDF 图](cpu_memory_heatmap.pdf)；[宿主机逐逻辑核 CPU 热力图](host_cpu_heatmap.png)。逐进程 CPU 色条采用标注的幂色标以显示低占用区间，顶部 CPU 总曲线保持线性刻度。

采样从启动 fresh kernel 前开始，到进程树退出后结束。以 PID 和启动时间识别进程，追踪本次主内核、worker 及捕获到的后代。CPU 取 `/proc/PID/stat` 用户态和内核态时间增量，100% 等于一个逻辑核；RSS 为驻留页总量，PSS 从 `smaps_rollup` 读取并按比例计入共享页。RSS 求和会重复计算共享页；PSS 更适合观察该进程树物理页占用。采样器本身不纳入任务资源总和。逐进程采样并非严格同一瞬间的原子快照。

这是覆盖完整运行时段的离散采样。短于约 0.25 秒的外部 backend 或辅助进程可能没有被捕获；CPU／内存峰值是观测峰值，累计 CPU 可能遗漏短命进程和退出前的最后一段。`wait4` 的已回收子进程 CPU 另存 JSON，不替代完整后代观测。宿主机逐核图还包含其他容器及用户负载，不用于补算 EEC 的 CPU 消耗。

## 文件、检查与清理

- `resources.csv`：全程进程树 CPU、RSS、PSS 汇总。
- `processes.csv`：全部捕获进程的资源采样、线程数及进程身份。
- `host_cpu_cores.csv`：宿主机逐逻辑核采样。
- `run_summary.json`：当前配置、阶段事件及资源摘要。
- `bare_expression.wl`、`bare_result.wl`：同次已完成最终结果。

实际完成的程序检查：最终对象通过不重新积分的结构校验；退出码为 0；`Kernels[]` 为 0；运行后的容器进程列表没有本次计算内核或 backend；报告包含完整最终表达式。没有执行独立物理恒等式检验。

本次 backend 使用独占临时通信目录，结束时目录为空并已删除。临时执行、采样、绘图与报告生成脚本以及绘图缓存均已删除。没有保留永久测试脚本、科研中间态或 Notebook 输出；本目录只维护这次报告与其附件。
