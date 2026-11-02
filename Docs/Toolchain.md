# 本地工具链

计算工具安装在项目的 `Toolchain/`；项目仅接入 Mathematica MCP，服务安装在用户级目录 `~/.local/opt/mathematica-mcp/`。无需 sudo，不修改全局 PATH。MCP 连接设置仅保存在项目根的通用 `.mcp.json`（标准 `mcpServers` 格式），不注册到用户级全局 MCP 配置；`.pi/mcp.json` 是指向它的符号链接，供 Pi 读取。`Toolchain/`、`Config/local.env`、`.mcp.json`、`.pi/` 不纳入 Git；复用现有 Wolfram 15.0 安装与许可证。

## 安装位置

| 工具 | 版本 | 路径（未以 `~` 开头者相对项目根） |
|---|---|---|
| QGRAF | 4.0.6（上游 RC） | `Toolchain/qgraf-4/bin/qgraf` |
| FORM / TFORM | 5.0.2 | `Toolchain/form-5.0.2-x86_64-linux/{form,tform}` |
| Kira / FireFly | Kira 3.1，静态构建，含 FireFly/FLINT | `Toolchain/kira-3.1/bin/kira` |
| Fermat | 7.9b | `Toolchain/fermat-7.9b/Ferl7/fer64` |
| pySecDec | 1.6.6，独立 Python 环境 | `Toolchain/pysecdec-1.6.6/bin/python` |
| Mathematica MCP | mathematica-mcp-full 1.1.2 | `~/.local/opt/mathematica-mcp/` |

QGRAF 与 Kira 的来源、安装及构建说明见各自目录的 `INSTALLATION.md`。保留源码、QGRAF 的本地编译器与编译产物。FORM 来自 [官方 release](https://github.com/form-dev/form/releases/tag/v5.0.2)，Fermat 来自 [作者网站](https://home.bway.net/lewis/fermat.html)。

通用 Fermat 后端在每次独立调用开始时用 `&_t` 关闭快速概率整除测试，避开 7.9b 中已复现的内部 `poly_mult` 错误。失败记录保留完整标准输出和标准错误，防止启动信息遮掉真正的报错。

各工具遵守自身许可证，不随 EFTrix 再分发。QGRAF 仅限获许可的学术研究与教学用途；Fermat 商业用途须取得作者授权。

## 计算入口

`Config/local.env` 声明 `EFTRIX_WOLFRAM_KERNEL`、`EFTRIX_QGRAF`、`EFTRIX_FORM`、`EFTRIX_TFORM`、`EFTRIX_KIRA`、`EFTRIX_FERMAT` 与 `EFTRIX_PYSECDEC_PYTHON`。`Runtime/eftrix-exec` 和 `Runtime/eftrix-kernel` 自动加载这些设置；调用方已有的环境变量优先。

测试、诊断与异常输入重放应在操作系统的内存硬上限下启动，以便尽快拿到部分结果；确认资源行为后的生产运行不设时间或内存上限，额度取决于所在机器。Linux 上可用用户级 systemd 服务：下面的 16 GiB 是整个计算进程组的总额度，包含 Wolfram 并行内核和它启动的 FORM、Kira 等子进程；交换空间禁用。单项诊断可将 `16G` 改为 `4G`。同时运行多批计算时，还须为它们所在的共同 slice 设置总上限；不能把每个 worker 的额度当作整批额度。

```bash
systemd-run --user --wait --pipe --collect --service-type=exec \
  --property=MemoryMax=16G --property=MemorySwapMax=0 \
  --property=OOMPolicy=kill --property="WorkingDirectory=$PWD" \
  "$PWD/Runtime/eftrix-kernel" -script Examples/OPMC/QuarkDGLAP.wl 2 4
```

超过额度时任务失败，已经落盘的单项结果保留供显式续跑。`MaxMemoryUsed[]` 不涵盖已复现的底层代数库分配，Wolfram 内部的时间或内存限制不能替代此进程组上限；资源受限退出也不代表数学计算完成。

pySecDec 从 02 的原始数学积分计算有序展开的数值系数；07 阶段显式调用它并与 06 对照，支持逐项保存与续跑。API、运行命令与已完成验证的范围见 [PySecDecNumericalChecks.md](PySecDecNumericalChecks.md)。该数值后端由调用方显式使用，不参与解析生产路线的算法选择。

计算路径与项目级 MCP 配置含本机绝对路径。移动项目时，需同步修改 `Config/local.env`，以及 `.mcp.json` 中的 `EFTRIX_SOURCE_ROOT`。用户级 Mathematica MCP 服务无需随项目移动；移动服务本身时需重建虚拟环境并更新调用路径。

## MCP 与实时 Notebook

Mathematica MCP 服务包含源码、独立 `venv/`、`kernel.py` 和 `runtime/`。依赖版本见服务目录中的 `requirements.lock.txt`，安装说明见 `EFTrix-install.md`。服务使用含 12 个工具的 lean profile，在服务端裁剪工具集，所有客户端看到相同的工具集。`timeout` 为 Pi 等客户端的单次请求超时（秒），不识别该字段的客户端忽略它。

实时 Notebook 控制由 `~/.local/opt/mathematica-mcp/addon/MathematicaMCP.wl` 提供。用户级 `~/.Wolfram/Kernel/init.m` 已配置自动加载：仅 Notebook 前端内核启动时启用，监听 `127.0.0.1:9881`，命令行内核不启动此插件。通过 Mathematica MCP 的 `status` 检查连接，前端连接成功时 `connection_mode` 为 `addon`。

Pi 首次加载项目 MCP 配置时，由用户执行 `/trust` 保存信任，再执行 `/reload`；通过 `/mcp` 查看服务状态。Claude Code 直接读取 `.mcp.json`，首次使用时批准项目 MCP 服务。
