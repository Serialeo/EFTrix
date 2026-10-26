# 本地工具链

计算工具安装在项目的 `Toolchain/`；两个 MCP 服务安装在用户级目录 `~/.local/opt/WolframMCP/` 与 `~/.local/opt/mathematica-mcp/`。无需 sudo，不修改全局 PATH。MCP 连接设置仅保存在项目根的通用 `.mcp.json`（标准 `mcpServers` 格式），不注册到用户级全局 MCP 配置；`.pi/mcp.json` 是指向它的符号链接，供 Pi 读取。`Toolchain/`、`Config/local.env`、`.mcp.json`、`.pi/` 不纳入 Git；复用现有 Wolfram 15.0 安装与许可证。

## 安装位置

| 工具 | 版本 | 路径（未以 `~` 开头者相对项目根） |
|---|---|---|
| QGRAF | 4.0.6（上游 RC） | `Toolchain/qgraf-4/bin/qgraf` |
| FORM / TFORM | 5.0.2 | `Toolchain/form-5.0.2-x86_64-linux/{form,tform}` |
| Kira / FireFly | Kira 3.1，静态构建，含 FireFly/FLINT | `Toolchain/kira-3.1/bin/kira` |
| Fermat | 7.9b | `Toolchain/fermat-7.9b/Ferl7/fer64` |
| AMFlow | 2.0，提交 `2b751f08f48efcf9257b966af3e42bf8f9b35b7a` | `Toolchain/amflow-2.0/AMFlow.m` |
| pySecDec | 1.6.6，独立 Python 环境 | `Toolchain/pysecdec-1.6.6/bin/python` |
| Wolfram LSP | wolfram-mcp 0.2.0 | `~/.local/opt/WolframMCP/` |
| Mathematica MCP | mathematica-mcp-full 1.1.2 | `~/.local/opt/mathematica-mcp/` |

QGRAF 与 Kira 的来源、安装及构建说明见各自目录的 `INSTALLATION.md`。保留源码、QGRAF 的本地编译器与编译产物。FORM 来自 [官方 release](https://github.com/form-dev/form/releases/tag/v5.0.2)，Fermat 来自 [作者网站](https://home.bway.net/lewis/fermat.html)，AMFlow 来自 [官方仓库](https://gitlab.com/multiloop-pku/amflow)。

各工具遵守自身许可证，不随 EFTrix 再分发。QGRAF 仅限获许可的学术研究与教学用途；Fermat 商业用途须取得作者授权。

## 计算入口

`Config/local.env` 声明 `EFTRIX_WOLFRAM_KERNEL`、`EFTRIX_QGRAF`、`EFTRIX_FORM`、`EFTRIX_TFORM`、`EFTRIX_KIRA`、`EFTRIX_FERMAT`、`EFTRIX_AMFLOW_PACKAGE` 与 `EFTRIX_PYSECDEC_PYTHON`。`Runtime/eftrix-exec` 和 `Runtime/eftrix-kernel` 自动加载这些设置；调用方已有的环境变量优先。

AMFlow 的 `ibp_interface/Kira/install.m` 指向本项目的 Kira 与 Fermat，使用 Mathematica 微分方程求解器。AMFlow API 见 [AMFlowNumericalChecks.md](AMFlowNumericalChecks.md)。

pySecDec 从 02 的原始数学积分计算有序展开的数值系数；07 阶段显式调用它并与 06 对照，支持逐项保存与续跑。API、运行命令与已完成验证的范围见 [PySecDecNumericalChecks.md](PySecDecNumericalChecks.md)。这两个数值后端都由调用方显式使用，不参与解析生产路线的算法选择。

计算路径与项目级 MCP 配置含本机绝对路径。移动项目时，需同步修改 `Config/local.env`、AMFlow 的 `install.m`，以及 `.mcp.json` 中的项目根参数和 `EFTRIX_SOURCE_ROOT`。两个用户级 MCP 服务无需随项目移动；移动服务本身时需重建虚拟环境并更新调用路径。

## MCP 与实时 Notebook

两个服务各自包含源码、独立 `venv/`、`kernel.py` 和 `runtime/`。依赖版本见各自的 `requirements.lock.txt`，安装说明见各自的 `EFTrix-install.md`。Wolfram LSP 经启动器 `~/.local/opt/WolframMCP/lsp.py` 在服务端只注册七个源码导航与诊断工具；Mathematica MCP 使用含 12 个工具的 lean profile。两者均在服务端裁剪，所有客户端看到相同的工具集。`timeout` 为 Pi 等客户端的单次请求超时（秒），不识别该字段的客户端忽略它。

实时 Notebook 控制由 `~/.local/opt/mathematica-mcp/addon/MathematicaMCP.wl` 提供。用户级 `~/.Wolfram/Kernel/init.m` 已配置自动加载：仅 Notebook 前端内核启动时启用，监听 `127.0.0.1:9881`，命令行与 LSP 内核不启动此插件。通过 Mathematica MCP 的 `status` 检查连接，前端连接成功时 `connection_mode` 为 `addon`。

Pi 首次加载项目 MCP 配置时，由用户执行 `/trust` 保存信任，再执行 `/reload`；通过 `/mcp` 查看服务状态。Claude Code 直接读取 `.mcp.json`，首次使用时批准项目 MCP 服务。
