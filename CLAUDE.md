@AGENTS.md

# Mathematica 计算

- 每次计算都从 `Runtime/` 启动一个干净的内核，`Runtime/init.wl` 会载入 EFTrix。
- 一分钟内的探查：写成一次性 `.wl`，用 `Runtime/eftrix-kernel -script file.wl` 前台运行。
- 超过一分钟的作业：用 `Runtime/eftrix-diag run NAME --memory SIZE --time SPAN file.wl` 在后台运行，并按 AGENTS.md 第六节控制运行。
- 用 Monitor 运行 `Runtime/eftrix-diag wait NAME` 跟踪作业，每条通知都向用户报告一句进度。
