# synthdesign

**带业务约束的投前实验设计器（Powered by `coresynth` & `highs`）**

`synthdesign`
是一个面向多门店、多城市、多单元面板准实验（Quasi-Experiment）的 R
语言投前实验设计与复盘包。它不重复造底层因果算法轮子，而是将 **`highs`
混合整数线性规划（MILP）**、**[`coresynth`](https://cran.r-project.org/package=coresynth)
面板因果引擎（SDID / GSC / SCM / MC）** 与 **实验预注册冻结机制**
整合为一套完整闭环。

## 为什么选择 `synthdesign`？

在连锁零售、餐饮与区域营销场景中，实验单元往往只有几十到几百家门店，简单随机抽样极易失衡，且必须满足严苛的现实业务约束：

- **同店口径清洗
  ([`prep_panel()`](https://sunbjt.github.io/synthdesign/reference/prep_panel.md))**：自动剔除新开/闭店等非同店（LFL）与异常大促日，支持城市聚合（先门店过滤再聚合）。
- **声明式硬约束
  ([`add_constraints()`](https://sunbjt.github.io/synthdesign/reference/add_constraints.md))**：原生支持实验店数量、大盘占比、预算上限、多维分层均衡（`stratify_by`）、**空间防外溢隔离带（`buffer_km`）**、强制黑白名单及**分批交错上线（`cohorts`）**。
- **三级漏斗搜索
  ([`search_designs()`](https://sunbjt.github.io/synthdesign/reference/search_designs.md))**：
  1.  **Level 1 (MILP)**：用 SVD 历史趋势主成分与体量特征做 L1
      代理平衡，配合禁忌割平面将百亿级组合快速剪枝为多样化合规候选；
  2.  **Level 2 (快筛)**：在多个滚动历史窗口（支持 `weekly` 周对齐 /
      `non_overlapping` 不重叠）上跑 `coresynth`
      点估计，淘汰高偏差组合；
  3.  **Level 3 (精算)**：真实注入多档效应重跑 `coresynth`
      推断，输出经验 Power 曲线、解析 `mde_se` 与预算-MDE 帕累托前沿。
- **预注册防 p-hacking
  ([`export_design_config()`](https://sunbjt.github.io/synthdesign/reference/export_design_config.md)
  &
  [`analyze_experiment()`](https://sunbjt.github.io/synthdesign/reference/analyze_experiment.md))**：投前冻结
  JSON 配置单，投后严格按锁定名单与参数重跑评估并强制附带 Backdating
  事前安慰剂自检。

## 安装

文档网站：<https://sunbjt.github.io/synthdesign/>

``` r

# 先安装核心依赖 coresynth 与 highs
install.packages(c("coresynth", "highs"))

# 从 GitHub 安装 synthdesign
# install.packages("remotes")
remotes::install_github("sunbjt/synthdesign")
```

## 快速上手（5 步工作流）

``` r

library(synthdesign)

# 1. 同店（LFL）清洗与面板准备
panel <- prep_panel(
  raw_df,
  unit = "store_id", time = "date", outcome = "gmv",
  cluster = "city_id", budget_col = "promo_cost",
  stratify_cols = c("city_tier", "store_type"),
  min_active_rate = 0.95
)

# 2. 声明业务硬约束
spec <- design_spec(panel, train_days = 50L, test_days = 14L) |>
  add_constraints(
    n_treated      = c(8L, 14L),
    treated_share  = c(0.15, 0.30),
    max_budget     = 320000,
    stratify_by    = c("city_tier", "store_type"),
    buffer_km      = 2.5,
    spillover_dist = dist_mat,
    forced_out     = c("S_01")
  )

# 3. 三级漏斗搜索最优方案（coresynth SDID 后端）
res <- search_designs(
  spec,
  method = "sdid",
  inf_method = "placebo",
  target_effects = c(0.01, 0.02, 0.04, 0.06),
  n_windows = 6L,
  window_mode = "weekly",
  workers = 4L
)

print(res)
plot(res, type = "frontier")
plot(res, type = "power", design_id = 1L)

# 4. 导出冻结配置单
cfg <- export_design_config(res, design_id = 1L, file = "frozen_design_1.json")

# 5. 实验结束后按冻结配置复盘（含 Backdating 事前安慰剂检验）
analysis <- analyze_experiment(
  observed_data = post_df,
  config = "frozen_design_1.json",
  unit = "store_id", time = "date", outcome = "gmv",
  treatment_start = as.Date("2026-09-01")
)
print(analysis)
```

## 更多阅读

- **快速入门（Get Started）**：见
  [`vignette("synthdesign-intro")`](https://sunbjt.github.io/synthdesign/articles/synthdesign-intro.md)
- **方法论、滚动窗口与千店规模扩展**：见
  [`vignette("methodology-and-scaling")`](https://sunbjt.github.io/synthdesign/articles/methodology-and-scaling.md)
- **完整 50 家门店零售示例**：见 `examples/retail_50_stores_demo.R`
