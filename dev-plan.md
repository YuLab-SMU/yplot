# yplot 开发计划（dev plan）

目标：实现一套“图形语法（The Why）”的中间表示（IR），并与渲染后端（The How）解耦；后端可选 base、grid、D3 等，且可通过插件机制扩展。

## 总体原则

- 先规范化：任何新能力优先落在 spec/IR 与 build 阶段，再由后端消费。
- 后端只渲染：后端不再自行推导 mapping/range/默认值，避免跨后端不一致。
- 可测试：把绘图拆成可单测的流水线：spec → build → render。

## 版本里程碑

### v0.0.1（Alpha：闭环可用）

范围：稳定开发体验与最小跨后端出图能力。

交付物：

- roxygen 自动生成 NAMESPACE（不手改）。
- 全局后端选择：`yplot_backend("base"|"grid"|"d3")`，一次设置持续生效。
- 最小导出接口：增加 `y_save()`，在无图形设备环境也能“出图”。
- 示例可复现：base/grid/d3 的最小示例各 1 个。

验收标准：

- `Rscript -e 'devtools::check()'` 不出现 ERROR/WARNING。
- `y_save(p, "plot.png")` 在任意环境生成文件；D3 后端生成 HTML 文件。

风险与对策：

- 交互设备差异：优先提供 `y_save()`/`y_save_html()`，减少对 IDE 设备的依赖。

### v0.1.0（MVP：Build Pipeline）

范围：引入 `spec → build → render`，统一数据流。

交付物：

- `y_build(plot)`：输出 `built_plot`（每层已求值数据、范围、合并后的参数）。
- mapping 合并规则：全局 mapping + layer mapping 的覆盖策略。
- base/grid/d3 渲染改为消费 `built_plot`。

验收标准：

- 同一 `built_plot` 在 base/grid 的几何位置一致。
- `built_plot` 可序列化（为 Web 后端做准备）。

状态：已完成（当前版本：0.1.0）。

### v0.2.0（Scales & Guides）

范围：建立从“数据值”到“视觉值”的标度系统。

交付物：

- aesthetics 扩展：`color/size/alpha`（至少 color/size）。
- scales：连续/离散最小实现。
- legend/guide：至少在 grid 或 d3 后端可用。

验收标准：

- 相同映射在不同后端的颜色一致（同一 palette）。

状态：已完成（当前版本：0.2.0）。

### v0.3.0（Stats & Position）

范围：支持常见统计变换与位置调整。

交付物：

- stats：`stat_identity`、`stat_bin`、`stat_smooth`（最小可用）。
- position：`position_identity`、`position_jitter`。

验收标准：

- 直方图/平滑曲线可在 base/grid/d3 出图。

状态：已完成（当前版本：0.3.0）。

### v0.4.0（Facets & Coords & Theme）

范围：排版系统与主题。

交付物：

- `y_facet_wrap()`（先 wrap）。
- `y_coord_cartesian()`（裁剪/缩放）。
- 最小主题对象并适配后端。

验收标准：

- 分面数据正确切分；坐标裁剪一致。

状态：已完成（当前版本：0.4.0）。

### v0.5.0（后端插件化）

范围：后端协议稳定并可独立扩展。

交付物：

- renderer 协议：`renderer$render(built_plot, ...)`。
- 注册机制：`yplot_register_backend(name, renderer)`。
- D3 后端按 layer 渲染（point/line 完整支持）。

验收标准：

- 外部包可注册新后端，无需改动 yplot 核心代码。

状态：已完成（当前版本：0.5.0）。

### v1.0.0（稳定版）

范围：核心语法与后端协议冻结，文档与示例齐备。

验收标准：

- API 变更具备 deprecate 机制；检查无警告；核心示例跨后端一致。

## 推荐开发节奏

- 关键路径：v0.0.1 → v0.1.0 → v0.2.0 → v0.3.0 → v0.4.0 → v0.5.0。
- 可并行：D3/HTML 能力增强可与 v0.1/v0.2 并行推进，但必须以 build 产物为输入。

## Milestone 工作流（每次完成一个里程碑都执行）

1. 提升版本号（DESCRIPTION），并在 NEWS.md 增加同版本段落。
2. 同步更新文档：man、README、vignette（qmd）。
3. 补齐 tests：覆盖新增/改动的 build 与渲染入口。
4. 质量门禁：
   - `Rscript -e 'devtools::document()'`
   - `Rscript -e 'devtools::test()'`
   - `Rscript -e 'devtools::check()'`
5. git 提交：把版本号、NEWS、tests、文档一起 commit。
6. 进入下一个里程碑：从 dev-plan.md 的下一段开始实现，完成后重复流程。
