# ZEE Car Performance — 车辆综合性能评分系统

一个可复现、可审计、可在本机 R 环境一键运行的车辆性能评分系统。

**核心特性**

- **外部百分位校准**：每个指标先换算成该车在外部 66,210 车基准池中的百分位，
  使 0–100 分具备**绝对意义**，而非样本内相对分；
- **多方法集成权重**：等权 / 熵权法 / CRITIC / AHP 四法归一化后取平均，
  权重显式可审计（不再是 PCA 隐含权重）；
- **PCA 方向数据驱动**：主成分符号由与等权分的相关性自动确定，
  修复旧报告"假设方向"的缺陷；
- **稳健性检验**：Bootstrap 置信区间（基准池重抽样 + 权重扰动）、
  留一指标敏感性、分级稳定性；
- **多算法扩展**：多准则决策（TOPSIS / AHP）、多算法聚类（KMeans / 层次 / DBSCAN / GMM）、
  赛道圈速预测（随机森林 / GAM / LM）、机器学习分级（RF / GBM）；
- **可视化对比框架**：7 张静态图 + 2 个交互式 HTML（plotly）。

---

## 目录结构

```
├── R/
│   ├── 00_config.R        全局配置（路径、指标注册表、单位常数、种子、池定义）
│   ├── 01_data.R          自有数据读取、清洗、派生、level 推断
│   ├── 02_external.R      外部数据标准化、基准池、百分位标尺
│   ├── 03_scoring.R       评分引擎（权重方法、PCA、TOPSIS、分级）★核心
│   ├── 04_robustness.R    稳健性（Bootstrap / 权重扰动 / 留一指标 / 分级稳定性）
│   ├── 05_clustering.R    多算法聚类 + k 选择 + 稳定性
│   ├── 06_laptime.R       赛道圈速预测建模（v1）
│   ├── 07_ml_grade.R      机器学习分级 + 外部标签验证
│   ├── 08_viz.R           可视化对比框架
│   ├── 09_pipeline.R      流水线装配（run_all.R 与报告共用）
│   ├── 10_pool_sensitivity.R  基准池 × 权重基准敏感性（6 口径 + 留一车型）
│   ├── 11_mi_brake.R      制动维度多重插补（mice + Rubin + 掩码实验）
│   ├── 12_transfer_cluster.R  外部锚定聚类（池上聚类 + 38 辆投射）
│   ├── 13_laptime_v2.R    圈速模型 v2（嵌套 CV + 特征工程 + stack）
│   ├── 14_legacy_compare.R    旧版 PC1 精确复现与新旧对照
│   ├── 15_weight_simulator.R  交互式权重模拟器（单文件 HTML）
│   ├── 16_extended_dataset.R  扩展数据集构建与合并（38 → 5,898 辆）
│   ├── 17_peer_groups.R   同级分组与标杆车（83 组 + 小众候选）
│   └── 18_merged_scoring.R    合并集评分、自有车定位与稳健性
├── data/
│   ├── raw/               自有原始数据（Car_performance.xlsx）
│   ├── external/          第三方数据集（不纳入版本控制，见下）
│   └── derived/           规范化中间结果
├── report/ZEE_Scoring_2026.Rmd   分析报告
├── output/
│   ├── tables/            结果 CSV
│   ├── figures/           静态图
│   └── interactive/       交互式 HTML
├── setup/
│   ├── install_packages.R       依赖安装（幂等）
│   ├── packages_lock.csv        版本锁定
│   └── download_external_data.R 重新获取第三方数据
├── tests/run_tests.R      关键不变量断言
└── run_all.R              一键入口
```

---

## 快速开始

```powershell
# 1. 安装依赖（幂等，已装则跳过）
& "D:\Program files\R\R-4.6.1\bin\Rscript.exe" --vanilla setup\install_packages.R

# 2. 获取第三方数据（data/external/ 不纳入版本控制）
& "D:\Program files\R\R-4.6.1\bin\Rscript.exe" --vanilla setup\download_external_data.R

# 3. 一键运行（含报告渲染）
& "D:\Program files\R\R-4.6.1\bin\Rscript.exe" --vanilla run_all.R

# 4. 跑断言测试
& "D:\Program files\R\R-4.6.1\bin\Rscript.exe" --vanilla tests\run_tests.R
```

可选参数：`--no-report`（只算不渲染）、`--no-cache`（忽略缓存重算）、
`score robust`（只跑指定阶段）。

> **报告渲染需要 pandoc**。命令行运行时设置
> `$env:RSTUDIO_PANDOC = 'C:\Program Files\RStudio\resources\app\bin\quarto\bin\tools'`；
> 在 RStudio 内 Knit 会自动处理。

---

## 数据来源与许可

| 数据 | 来源 | 许可 |
|---|---|---|
| 自有数据 `data/raw/Car_performance.xlsx` | 作者自有 | — |
| `car-performance-data.csv`（66,210 × 37） | [geoffmyers/car-performance-comparison](https://github.com/geoffmyers/car-performance-comparison) | 仓库 **GPL-3.0** |
| `SportsCars.arff`（475 × 13） | [OpenML 43855 / MaRDI](https://portal.mardi4nfdi.de/wiki/SportsCars) | **CC0** |

第三方数据**不纳入版本控制**（体积约 9 MB 且为第三方数据），
克隆后用 `setup/download_external_data.R` 重新获取。
字段口径映射、单位换算与已知坑见 `docs/external_data.md`。

---

## 重要口径说明

1. **功率统一为公制马力 PS**：自有数据 `hp` 为 PS（Ferrari SF90 = 1000 CV = 735.5 kW 可证）；
   外部 `power_hp` 口径混杂（83.4% 机械马力、10.4% 已是 PS），故统一用 `power_kw × 1.35962`。
2. **制动维度不跨库比较**：外部为 100–0 mph / 英尺，自有为 100–0 km/h / 米，初速不同不可直接换算。
3. **`level` 为推断值**：原列已随旧数据集丢失，仅 5 条历史记录可锚定，其余按车型级别推断，
   所有涉及 `level` 的统计只作描述性参考。
4. **圈速与 ML 概率不进入综合分**：前者口径噪声大且外推风险高，后者存在强分布漂移。

---

## 已知局限

- **完整 38 辆排名跨口径不稳健**：ρ 最低 0.48，Top10 重叠最低 40%，第一名会变；
  可以较有底气报告的只有"perf 池下 Top3 对权重基准不变"；
- **⚠️ SUV 校准池错配**：`perf` 校准池 SUV/Crossover = 0，自有 3 辆 SUV 的低分（34–36）
  是口径错配；改用含 SUV 的池重算为 69–71；
- **合并集档位不可与旧档位互比**：切点 54.4/78.1 → 31.1/57.1，
  档位变化 **100% 来自切点而非分数**；
- **同级分组不是性能同质簇**：83 组整体 silhouette = −0.191（仅 9/83 组 >0）；
- 外部基准池非随机样本，`perf` 池仅 3,537 辆，p99 以上参照仅约 27–35 辆；
- n=38 下**聚类不稳定**（无方法达到 bootstrap 平均 ARI ≥ 0.75）；
- 制动维度缺失 15/38 且多重插补不可靠（超跑子群掩码 ρ=0.32），不纳入主口径；
- 圈速精度有限且存在乐观偏差，必须用嵌套 CV 口径；
- ML 外部验证存在强分布漂移（|SMD| 1.75–4.21），不参与排序。

---

## 命名空间陷阱（维护者注意）

部分模块会 `library()` 掩盖常用泛型，跨模块调用时需显式限定：

| 被掩盖 | 掩盖者 | 表现 |
|---|---|---|
| `ggplot2::margin` | `randomForest::margin` | `argument "observed" is missing` |
| `dplyr::count` | `mclust::count` | `unused arguments (...)` |

新增代码请对 `margin()` / `count()` 显式加 `ggplot2::` / `dplyr::` 前缀。

---

## 数据读取陷阱

`data/derived/*.csv` 用默认 `read_csv()` 读回后类型会变：
`form` 变 character、外部车的 `level`/`category`（全 NA）会被猜成 logical。
请按 `output/tables/extended_dataset_schema.csv` 的 `readr_type` 列读入：

```r
ext_col_types <- cols(
  .default = col_character(),
  year = col_integer(),
  hp = col_double(), torque = col_double(), maxsp = col_double(),
  spup = col_double(), weight = col_double(), disp_cc = col_double(),
  form = col_factor(levels = c("all", "fr", "mr", "ff")),
  level = col_factor(levels = c("A", "B", "C", "D", "S", "G"), ordered = TRUE),
  category = col_factor(levels = c("Performance_Car", "Supercar"))
)
merged <- read_csv("data/derived/merged_cars_strict.csv",
                   col_types = ext_col_types, na = c("", "NA"))
```

**合并数据集版本**：`merged_cars.csv`（5,909 行，含 11 条被源字段误标为 Petrol 的电动/混动车）
与 `merged_cars_strict.csv`（5,898 行，**本项目采用**）。差异 0.19%，结论无实质变化。
