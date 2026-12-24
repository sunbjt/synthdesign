# Changelog

## synthdesign 0.1.0

- 首个完整可运行版本，基于 `coresynth`（1.2.0）与
  `highs`（1.15.1-2）构建。

### 新特性（Features）

- **同店口径清洗
  ([`prep_panel()`](https://sunbjt.github.io/synthdesign/reference/prep_panel.md))**：
  - 支持 `min_active_rate` 过滤非同店（新开/闭店）与 `exclude_dates`
    剔除异常大促日。
  - 支持 `aggregate_to_cluster = TRUE` 在原始门店级完成 LFL
    过滤后再按城市/片区聚合。
- **声明式业务约束
  ([`design_spec()`](https://sunbjt.github.io/synthdesign/reference/design_spec.md),
  [`add_constraints()`](https://sunbjt.github.io/synthdesign/reference/add_constraints.md))**：
  - 支持实验单元数 `n_treated`、大盘占比 `treated_share`、预算上限
    `max_budget`、多维分层均衡 `stratify_by`、强制黑白名单 `forced_in` /
    `forced_out`。
  - 支持空间防外溢隔离带 `spillover_dist` +
    `buffer_km`，将邻近对照店自动移出 Donor Pool，并将隔离损失量化进
    MDE。
  - 支持整城聚类分配 `cluster_assign = TRUE` 与分批交错上线 `cohorts`。
- **三级漏斗搜索引擎
  ([`search_designs()`](https://sunbjt.github.io/synthdesign/reference/search_designs.md))**：
  - Level 1：利用 SVD 趋势主成分 + 体量做 L1
    代理平衡，结合店数轮询、预算惩罚梯度与 No-Good
    Cuts，快速生成多样化可行解。
  - Level 2：支持 `"weekly"`（按 7
    天步长对齐星期）、`"non_overlapping"`（不重叠测试窗口）与 `"even"`
    三种滚动窗口模式，运行 `coresynth` 点估计快筛。
  - Level 3：支持 `sdid`、`gsc`、`scm`、`mc` 四种 `coresynth` 后端及
    `furrr` 多核并行，同时输出经验插值 `mde` 与解析近似 `mde_se`。
- **冻结预注册与投后复盘
  ([`export_design_config()`](https://sunbjt.github.io/synthdesign/reference/export_design_config.md),
  [`analyze_experiment()`](https://sunbjt.github.io/synthdesign/reference/analyze_experiment.md))**：
  - 导出包含实验名单、隔离名单、干净对照名单与分批偏移量（`cohort_offsets`）的
    JSON 配置单。
  - 投后自动运行 `coresynth` 主推断与事前 30% 时段 Backdating
    安慰剂检验。
- **可视化
  ([`plot.sd_result()`](https://sunbjt.github.io/synthdesign/reference/plot.sd_result.md))**：
  - 提供 `"frontier"`（预算 vs MDE 帕累托前沿）、`"power"`（经验 Power
    曲线）与 `"screening"`（L2 安慰剂筛店分布）三种 `ggplot2` 图表。
