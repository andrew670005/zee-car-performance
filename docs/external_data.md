# 外部数据标准化、基准池与百分位标尺

- **模块**：`R/02_external.R`
- **产出**：`data/derived/external_cars.csv`（66,210 行 × 17 列）、`data/derived/benchmark_pools_summary.csv`（18 行 × 21 列）、本文档
- **依赖**：`R/00_config.R` 的 `CFG`（指标注册表、单位常数、池定义）；`data/derived/our_cars.csv` 仅用于第 6 节重叠分析
- **下游**：`R/03_scoring.R`、`R/04_robustness.R` 通过 `build_benchmark_pool()` 使用本模块的池与百分位
- **数据快照 / 文档更新**：2026-12-24
- **写入范围**：本模块只写上述 3 个文件与 `R/02_external.R`，不修改 `R/00_config.R`、`R/01_data.R` 或其他模块

---

## 0. 一页结论

| 项目 | 结果 |
|---|---|
| 外部主数据 | 66,210 行 × 37 列 |
| 解析失败（整行丢弃） | **0 行**；`torque` 40,591 条非空值全部符合 `lb-ft` 格式，必用数值列无非数值 token |
| 量级/口径筛除 | **312 个单元格 / 290 行**（逐指标置 NA，不删行；见 §3.2） |
| 输出表 | 66,210 行 × 17 列；`bkmr` **全 NA**（制动不跨库比较） |
| 池样本量 | `all` 66,210；`perf`（主池）3,452；`era` 26,392 |
| `perf` 各指标可用 n | hp 3,452；torque 3,393；maxsp 2,711；spup 3,187；weight 3,329；bkmr 0 |
| 38 辆车在 `perf` 池的百分位 | hp 13.93–99.36（中位 87.30）；torque 31.95–99.29（70.72）；maxsp 9.37–99.04（88.51）；spup 18.17–98.79（89.08）；weight 3.97–99.97（63.82） |
| 外推风险 | **0/38 辆**超出池内 min/max；严格超过池 p99 的观测共 7 个（hp 4、torque 2、weight 1），另有 3 辆 maxsp=350 恰好并列于池 p99；>99.5 分位仅 1 个（KTM weight 99.97） |

**一句话**：外部 66k 库经严格解析与量级筛选后作为 `perf` 基准池（3,452 辆）；38 辆车全部落在池内支撑区间，没有硬外推，但集中在高分位端，p99 以上仅有 27–35 辆参照车，尾部百分位应保守解读。

---

## 1. 数据来源与许可

| 角色 | 文件 | 规模 | 许可 | 来源 |
|---|---|---|---|---|
| **主基准池** | `data/external/car-performance-data.csv` | 66,210 行 × 37 列 | **GPL-3.0** | <https://github.com/geoffmyers/car-performance-comparison> |
| **辅助校验**（不入池） | `data/external/SportsCars.arff` | 475 行 × 13 列 | **CC0** | OpenML 43855：<https://www.openml.org/d/43855>；原始条目：<https://portal.mardi4nfdi.de/wiki/SportsCars> |

- 两个文件均由项目下载并存放于 `data/external/`；本模块只读，不修改原始文件。
- **GPL-3.0**：外部 66k 数据来自 `geoffmyers/car-performance-comparison` 仓库，按其仓库许可 GPL-3.0 分发；再分发/衍生发布时需保留来源、版权与许可声明。本文档与 `R/02_external.R` 仅做格式标准化与统计，不改变原数据许可。
- **CC0**：SportsCars 数据集来自 OpenML 43855（Mardi 门户条目），CC0 公共领域贡献；本模块仅作辅助一致性检查使用并在此引用。
- 文件快照（SHA-256）：
  - `car-performance-data.csv`：`9857335f4f647b3f3b61df1bf48639c2853c6b2d89e38f82fcfb7bc76344b9fa`
  - `SportsCars.arff`：`a742d673dc82225ac12cbb3a6118ca379fa2dcc97863f3e04192b84f2bd844ec`

---

## 2. 字段口径映射

### 2.1 主数据表（car-performance-data.csv → external_cars.csv）

| 外部字段 | 原始格式 / 单位 | 标准列 | 标准单位 | 换算 / 解析规则 | 方向 | core |
|---|---|---|---|---|---|---|
| `car_id` | 16 位十六进制字符串 | `car_id` | — | 原样保留（强制 character，避免被读成数字） | — | — |
| `manufacturer`、`model` | 字符串 | 同名 | — | `trimws`；空串 → NA | — | — |
| `year` | 整数（年） | `year` | 年 | `as.numeric`；量级筛 [1886, 2027] | — | — |
| `body_style` | 字符串 | `body_style` | — | 原样；空串 → NA；`perf` 池只允许 5 类 | — | — |
| `drivetrain` | FWD/RWD/AWD/4WD | `drivetrain` | — | 原样；空串 → NA | — | — |
| `propulsion` | Petrol/Diesel/Electric/… | `propulsion` | — | 原样；空串 → NA | — | — |
| `power_hp` | hp（**机械马力为主**，见 §3.4） | `hp` | hp | **直接使用，不再乘系数** | higher | TRUE |
| `torque` | 带单位字符串，如 `"462 lb-ft"` | `torque` | Nm | 正则提取数值 × `1.3558179483314004`；兼容 `"<数值> Nm"`（原样） | higher | TRUE |
| `top_speed_kmh` | km/h | `maxsp` | km/h | 直接使用 | higher | TRUE |
| `0_100_kmh_sec` | s | `spup` | s | 直接使用 | lower | TRUE |
| `curb_weight_lb` | 磅（lb） | `weight` | kg | × `0.45359237` | lower | TRUE |
| `engine_displacement` | **升（L）**，如 `7`、`3.5` | `disp_cc` | cc | × 1000 | — | — |
| `braking_100_0_ft` | 英尺，**100→0 mph** 制停 | `bkmr` | m | **一律 NA**（口径不可比，见 §3.3） | lower | FALSE |
| `power_kw` | kW | 不输出 | — | 未使用；仅用于 §3.4 的口径审计 | — | — |

换算公式（全部来自 `CFG$units`，不写死数值）：

```text
torque_Nm  = value_lbft × 1.3558179483314004
weight_kg  = curb_weight_lb × 0.45359237
disp_cc    = engine_displacement_L × 1000
hp         = power_hp                         # 按 CFG$metrics$external_field，不做二次换算
bkmr       = NA_real_                         # 不跨库比较
```

方向、core、label、unit 全部读自 `CFG$metrics`（单一口径来源）：
`hp`/`torque`/`maxsp` 为 higher；`spup`/`weight`/`bkmr` 为 lower。

### 2.2 输出列（17 列，顺序即契约）

```text
car_id, manufacturer, model, year, body_style, drivetrain, propulsion,
hp, torque, maxsp, spup, weight, disp_cc, bkmr,
pool_all, pool_perf, pool_era
```

`pool_all` 为 TRUE；`pool_perf`/`pool_era` 为无 NA 的 logical。`bkmr` 全为 `NA_real_`。
`disp_cc` 是字段标准化产物，**不是评分指标**，不进入 `CFG$metrics` 与 `percentile_reference()`；其可用样本量为 62,372（94.2%），范围 300–8,400 cc（量级筛后）。

### 2.3 SportsCars 映射（辅助，仅 `load_sportscars_aux()` 使用）

| ARFF 属性 | 类型 / 单位 | 标准列 | 换算 |
|---|---|---|---|
| `brand`、`type`、`model` | string | 同名 | 原样 |
| `cubic_capacity` | cc | `disp_cc` | 原样 |
| `max_power` | **kW** | `hp` | × `CFG$units$kw_to_hp`（= 1.3596216，公制 PS） |
| `max_torque` | Nm | `torque` | 原样 |
| `top_speed` | km/h | `maxsp` | 原样 |
| `seconds_to_100` | s | `spup` | 原样（`?` → NA） |
| `weight` | kg | `weight` | 原样 |
| `seats`、`max_engine_speed`、`sports_car`、`tau` | numeric | 同名 | 原样保留 |

SportsCars **没有 `year`、`body_style`**，无法套用 CFG 的池定义，因此不进入 `pool_*` 与 `metric_percentile()`（详见 §7）。

---

## 3. 清洗与质量控制

### 3.1 读取策略：先全字符读入，再显式解析

- 原始 CSV 以 `col_types = cols(.default = col_character())`、`na = character()` 全字符读入；**不让 readr 自动把 `"NA"` 当缺失**，以便逐列区分语义。
- **字面量 `"NA"` 陷阱**：全表只有 `engine_aspiration` 出现 `"NA"`（39,673 行），它表示 **Naturally Aspirated（自然吸气）**，不是缺失！同列还有 `TC` 22,474、`SC` 1,149、空串 2,914。该列不进入标准化输出，因此不会误删或误判；若直接 `read_csv()` 默认 `na="NA"`，会把 39,673 个自然吸气车型当成缺失。
- 必用数值列（year、power_hp、torque、top_speed_kmh、0_100_kmh_sec、curb_weight_lb、engine_displacement）中的空串与 `"NA"` 视为缺失；其他非空 token 必须能解析为有限数值（torque 需匹配单位正则），否则记入解析失败。
- 原始缺失情况（空串或 `"NA"`；百分比以 66,210 为分母）：

| 原始字段 | 标准用途 | 缺失数 | 占比 |
|---|---|---:|---:|
| `year` | 池筛选 | 306 | 0.5% |
| `body_style` | 池筛选 | 9,300 | 14.0% |
| `drivetrain` | 描述保留 | 1,038 | 1.6% |
| `propulsion` | 描述保留 | 946 | 1.4% |
| `power_hp` | `hp` | 25,332 | 38.3% |
| `torque` | `torque` | 25,619 | 38.7% |
| `top_speed_kmh` | `maxsp` | 36,185 | 54.7% |
| `0_100_kmh_sec` | `spup` | 35,428 | 53.5% |
| `curb_weight_lb` | `weight` | 27,158 | 41.0% |
| `engine_displacement` | `disp_cc` | 3,829 | 5.8% |
| `braking_100_0_ft` | 不入 `bkmr` | 65,862 | 99.5% |

**解析失败（行级）**

- 规则：任一必用字段非空却无法解析（含非有限值、torque 不符合单位格式）→ 该整行丢弃，并在 `external_data_audit()$parse_failures` 中记录 `row`（原始数据第 1 行起，不含表头）、`car_id`、`field`、`raw_value`、`reason`；`audit$n_parse_failed_rows` 为去重后的失败行数。
- **实测结果：0 行失败。** `torque` 40,591 条非空值全部匹配 `^[0-9]+(\.[0-9]+)?\s*lb[- ]?ft$`；其中 4 条数值为 `0 lb-ft`（解析通过、量级筛除，见 §3.2）。没有 `"<数值> Nm"` 单位行，也没有 `N/A`、`?` 等异常 token。
- 解析器支持 `"<数值> lb-ft"`（乘 `lbft_to_nm`）与 `"<数值> Nm"`（原样）；其他单位/格式（如 `kg-m`、带千分位逗号）一律记为失败而不会静默变 NA。
- 该机制已用合成数据验证：5 行中 `torque="not-a-torque"` 与 `power_hp="not-a-number"` 的 2 行被记录并整行丢弃，保留 3 行；`"NA"` torque 视为缺失（见 §8 冒烟测试）。

### 3.2 量级筛选（按指标置 NA，不删行）

统计离群规则不适合本数据：性能车分布右偏，Lotus Evija（2,012 hp）、Rimac Nevera（2,360 Nm）、Koenigsegg One:1（439.3 km/h）、Ariel Atom（612 kg）等合法极值会被误删。因此采用**先验工程合理区间**，只剔除明显的单位/量级录入错误：

| 字段 | 单位 | 合理区间（闭） | 低于下界 | 高于上界 | 合计置 NA | 其中 perf 池内 | 其中 era 池内 |
|---|---|---:|---:|---:|---:|---:|---:|
| `year` | 年 | 1886–2027 | 4 | 1 | 5 | 0 | 0 |
| `hp` | hp | 20–3000 | 30 | 1 | 31 | 0 | 4 |
| `torque` | Nm | 20–3000 | 7 | 42 | 49 | 6 | 10 |
| `maxsp` | km/h | 50–600 | 10 | 6 | 16 | 0 | 9 |
| `spup` | s | 1–60 | 0 | 2 | 2 | 0 | 1 |
| `weight` | kg | 400–3500 | 22 | 178 | 200 | 4 | 46 |
| `disp_cc` | cc | 300–10000 | 3 | 6 | 9 | 0 | 6 |
| **合计** | | | **76** | **236** | **312** | **10** | **76** |

- 共影响 **290 行 / 312 个单元格**（有的行多个字段越界）；**没有整行删除**，因此 `external_cars.csv` 仍是 66,210 行。每个值被置 NA 的计数在 `external_data_audit()$screening` 与 `benchmark_pools_summary.csv` 的 `n_screened_out` 中可查。
- 典型被筛记录（均为原始值）：
  - **torque**：Audi R8 Spyder `391430 lb-ft`；Porsche 911 `3319 lb-ft`；Toyota Aristo `3183`、Celsior `3168`（疑为 Nm 写成 lb-ft 或多数一位）；McLaren Speedtail / Tesla Model S 等 `0 lb-ft`（4 条）。`perf` 池合法上限保留到 Rimac Nevera 的 2,360.48 Nm（`all` 池最大 2,990.93 Nm）。
  - **weight**：Chevrolet Monte Carlo `34890 lb`（15.8 t）；Subaru Outback `8673 lb`（3,934 kg）；Audi S3 `355 lb`、Audi S7 `464 lb`（明显少一位）；另有 Honda Motocompacto `42 lb`、Civic `88 lb` 等两轮/微型车。`perf` 池合法上限保留到 Ram Power Wagon 的 3,311.22 kg（`all` 池最大 3,474.52 kg）。
  - **hp**：General Motors Electro-Motive `SD-60` 机车 `4100 hp`；30 条 0.7–19 hp 的早期微型车/低速电动车。合法上限保留 Lotus Evija 2,012 hp（`all` 池最大 2,079 hp）。
  - **maxsp**：Mercedes-Benz Viano `1997 km/h`、Fiat Freemont `1819`、SsangYong `1725/1638/1633`、Daewoo Gentra `1635`（量级错误）；低端 16.1–48 km/h（老车/摩托）。
  - **spup**：GMC Yukon `806 s`、Fiat Panda City Cross `102 s`。
  - **disp_cc**：Ford Transit Connect `40.8 L`、Mercedes GLE350 `32.6 L`、Mercedes-AMG A35 `20 L`、BMW 1-series `19.4 L`、Bugatti Type 5 `12.9 L`、Type 41 `12.7 L`；低端 Citroën AMI / Opel Astra `0.1 L`、Bajaj Qute `0.2 L`。合法最大 8.4 L。
  - **year**：1100、1300、1500（2 条）、3000 共 5 条置 NA；2027 款（4 条，数据快照含提前款）保留。仅 1 条原本属于 `era` 的记录（Mitsubishi，year=3000）因此移出 `era`；`perf` 不变。
- **对评分的影响很小**：若不筛除而直接算百分位，38 辆车的 5 个指标百分位最大绝对变化为：torque 0.146 pp（均值 0.096）、weight 0.060 pp（0.034）、hp/maxsp/spup 0.000 pp。筛选主要作用是让 `max`、p99 与"外推"判断不被脏值主导。
- 这是**分析决策而非数据源自带标注**；区间与计数全部可复现（`EXT_SCREEN_BOUNDS`、`external_data_audit()`）。原始值仍可从 `data/external/car-performance-data.csv` 复核。

### 3.3 制动：为什么 `bkmr` 一律 NA

- 外部字段 `braking_100_0_ft` 是 **100→0 mph 的制停距离（英尺）**；自有 `bkmr` 是 **100→0 km/h 的制动距离（米）**。
- 初速不同：100 mph = 160.9 km/h，是 100 km/h 的 1.609 倍。制动距离近似与初速平方成正比，同车同条件下约为 `1.609² ≈ 2.59` 倍；因此把英尺乘 `0.3048` 只是**单位换算**，并不能得到与自有 `bkmr` 同口径的数值（例如 318 ft → 96.9 m，直接对比会显得"制动距离是 3 倍"，实为初速不同）。
- 即便再加 `v²` 折算，测试路面、轮胎、载荷、制动系统状态与测量协议也不同；用户已确认口径为「标准换算 + 制动不跨库比较」。
- 因此：`bkmr = NA_real_`（66,210 行全部）；`metric_percentile(x, "bkmr")` 明确报错（池内无可用观测）；`percentile_reference()` 保留 bkmr 行且 `n = 0`、统计量 NA；`R/03_scoring.R` 对 bkmr 只用自有 38 辆的内部百分位，不进入外部标尺。
- 外部还有 `braking_70_0_ft`（3,070 条非空）、`skidpad_g`（2,922 条）、`nurburgring_lap_sec`（434 条）等，均未进入标准化表或百分位标尺；保留在原始文件供其他模块按需使用。

### 3.4 其它已知坑

1. **`power_hp` 的"马力"定义混合**：`power_hp ≈ power_kw × 1.34102`（机械 hp）在 84.4% 行成立；另有约 16.0% 行更接近 `× 1.35962`（公制 PS）；两者只差 1.39%。`CFG$units$kw_to_hp = 1.35962`、`hp_to_kw = 0.7457` 分属两种定义。**本模块严格按契约 `hp ← power_hp` 直接使用，不用 `power_kw` 反推。** 若把外部 hp 整体乘 1.01387 统一到 PS，38 辆车的 hp 百分位平均变化约 −0.96 pp、最大 −2.04 pp（多数小幅下降）；当前口径下该差异未做调整，需在 CFG 层决策。另有 229 行（0.56%）两列偏差 >2%（如 Škoda Fabia 110 hp / 44.7 kW、Bentley Continental 240 hp / 317.7 kW），无法用定义差解释。
2. **`body_style` 缺失多、分类粗**：全表缺失 9,300 行（14.0%）；在 `year>=2000 & hp>=250` 的 7,207 条候选中有 1,648 条缺 `body_style`（22.9%）而被 `perf` 排除。其余被排除：SUV 601、Crossover 733、Truck 472、Van 193、Roadster 83、Targa 25（合计 2,107）；保留 5 类共 3,452 条。即：`perf` 池中**没有 SUV/Crossover/Truck/Van/Roadster/Targa**；这是 `CFG$benchmark$perf` 的定义，不是本模块额外收紧。
3. **`Wagon` 不全是旅行车**：源数据把部分皮卡/大型车归为 Wagon（如 Ram Power Wagon），按原样保留；`perf` 池内会包含这类记录。
4. **数据集含摩托/微型车/概念车/机车**：如 Honda Motocompacto、Ducati、Zero 摩托、Bajaj Qute、Electro-Motive SD-60 机车。量级筛选只能挡掉极端值，无法判断"是否乘用车"；`perf` 池的 hp≥250 + 5 类车身已基本把这类记录挡在外面，但 `all` 池仍包含，故 `all` 仅作参考，主结论用 `perf`。
5. **重复记录**：忽略 `car_id` 后没有完全相同的行（0 条）；但同一车型的不同年款/配置/来源会作为多条独立记录存在（`perf` 池 3,452 条里有 961 条 `model` 名重复，如 Audi RS3 7 条、BMW M4 coupe 7 条）。池是**记录级**，不是车型级去重；这符合"外部性能车参考分布"的定位，但会放大热门车型的权重。
6. **缺失非随机**：`power_hp` 缺 38.3%、`top_speed_kmh` 缺 54.7%、`0_100_kmh_sec` 缺 53.5%、`curb_weight_lb` 缺 41.0%。`perf` 池因要求 hp 非空且 ≥250，hp 覆盖率为 100%；但其他指标仍是"有则可算"的逐指标非空池（n 分别为 3,393/2,711/3,187/3,329）。`all` 池各指标 n 差别很大（30,009–40,847），不要把 `n_pool = 66,210` 误当分母算百分比。
7. **`0_200_kmh_sec` 整列为空**；`engine`、`top_gear_*`、`lightning_lap_sec`、`nurburgring_*` 等高稀疏列未使用（`nurburgring_lap_sec` 仅 434 条）。圈速建模模块若用这些列，需自行处理缺失与选择偏差。
8. **`year` 的 2027 款**：快照（2026-12）包含 4 条 2027 款（BMW iX3、Ferrari Amalfi、Mercedes CLA-Class、Mercedes GLC-Class EV）；保留在 `perf`/`era`。若后续快照更新，需 `refresh = TRUE` 重新评估。
9. **`power_kw` 未进入输出**；`top_speed_mph` 与 `top_speed_kmh` 基本自洽（29,991/30,025 行在 1% 内），`0_60_mph_sec` 未使用。`sources` 字段保留来源线索（Autoevolution/Kaggle 等），没有做来源分层校正。
10. **`bkmr` 的外部替代值**（`braking_100_0_ft` 348 条、`braking_70_0_ft` 3,070 条、`skidpad_g` 2,922 条）在标准化表中**不保留列**，避免下游误用；原始文件中仍可查到。

---

## 4. 基准池定义与样本量

池定义完全来自 `CFG$benchmark`，由 `build_benchmark_pool(pool)` 直接复用 `pool_*` 标记：

| 池 | 定义 | n_pool |
|---|---|---:|
| `all` | 全部解析成功的外部车辆记录（逐指标取非空值） | **66,210** |
| `perf`（主池，`CFG$benchmark$primary`） | `year >= 2000` 且 `hp >= 250` 且 `body_style ∈ {Coupe, Convertible, Hatchback, Sedan, Wagon}` | **3,452** |
| `era` | `year >= 2010` | **26,392** |

- `perf` 池的 `body_style` 筛选明细：7,207 条（year≥2000 且 hp≥250） = 保留 3,452 + 允许车身外 2,107 + 缺失 `body_style` 1,648。
- 各指标**逐指标非空**计数（括号为占该池 n_pool 的比例）：

| 池 | n_pool | hp | torque | maxsp | spup | weight | bkmr |
|---|---:|---:|---:|---:|---:|---:|---:|
| `all` | 66,210 | 40,847 (61.7%) | 40,542 (61.2%) | 30,009 (45.3%) | 30,780 (46.5%) | 38,852 (58.7%) | 0 (0.0%) |
| `perf` | 3,452 | 3,452 (100.0%) | 3,393 (98.3%) | 2,711 (78.5%) | 3,187 (92.3%) | 3,329 (96.4%) | 0 (0.0%) |
| `era` | 26,392 | 12,511 (47.4%) | 12,385 (46.9%) | 9,593 (36.3%) | 11,089 (42.0%) | 12,164 (46.1%) | 0 (0.0%) |

完整明细（含 `n_missing`、`n_screened_out`、`p10/p50/p90/p99/min/max` 以及审计列）在 `data/derived/benchmark_pools_summary.csv`（18 = 3 池 × 6 指标）。

### `perf` 池参考分位（`percentile_reference("perf")`）

| metric | 指标 | 单位 | 方向 | n | min | p10 | p50 | p90 | p99 | max |
|---|---|---|---:|---:|---:|---:|---:|---:|---:|---:|
| hp | 最大功率 | hp | higher | 3,452 | 250.00 | 264.00 | 363.00 | 600.90 | 821.94 | 2012.00 |
| torque | 最大扭矩 | Nm | higher | 3,393 | 89.48 | 349.80 | 489.45 | 749.77 | 1017.08 | 2360.48 |
| maxsp | 最高车速 | km/h | higher | 2,711 | 120.00 | 234.00 | 250.00 | 317.00 | 350.00 | 439.30 |
| spup | 0-100km/h 加速时间 | s | lower | 3,187 | 1.70 | 3.41 | 4.97 | 6.80 | 8.39 | 11.00 |
| weight | 整备质量 | kg | lower | 3,329 | 612.35 | 1475.08 | 1749.96 | 2138.69 | 2652.25 | 3311.22 |
| bkmr | 100-0km/h 制动距离 | m | lower | 0 | NA | NA | NA | NA | NA | NA |

- 分位数使用 R `quantile(type = 7)`；数值为筛后口径。`all` / `era` 的同格式表见附录 A。
- `percentile_reference()` 返回列严格为 `metric, n, p10, p50, p90, p99, max, min`，行顺序 = `CFG$all_metrics`，bkmr 保留为 `n=0` 行（统计量 NA）以便报告样本量；若下游只想要 5 个有数据指标，请自行 `filter(n > 0)`。
- 注意 `hp` 的 `min = 250`（池门槛造成截断），所以 `hp` 的最小值并非"任意车"，而是"250 hp 这一档"；`p10 = 264` 说明池内 10% 的车集中在 250–264 hp（共 88 辆恰为 250 hp，占 2.55%）。

---

## 5. 百分位标尺

### 5.1 定义（与 `R/03_scoring.R` 的 `.empirical_percentile` 完全一致）

对指标 `m`、池内非空参照值 `x_1..x_n`、待评分值 `v`：

```text
方向 higher：pct(v) = 100 × ( #{x < v} + 0.5 × #{x == v} ) / n
方向 lower ：pct(v) = 100 − 上述值
```

- 等价于平均秩：`100 × (rank_avg − 0.5) / n`（`ties = "average"`），其中 `rank_avg = #{x < v} + (#{x == v} + 1)/2`。
- 方向取自 `CFG$metrics$direction`：hp/torque/maxsp 越大越好；spup/weight 越小越好（自动反转，`100 − p`），因此返回值统一为"**越大越好**，0–100"。
- **边界**：`v` 严格小于池内最小非空值 → 0；严格大于池内最大非空值 → 100。若 `v` 恰等于池内最小值且有并列，则取并列组中位（例如 hp 池 88 辆恰为 250 hp，`v=250` 得 1.27 分位，而不是 0）；最大值 2012 hp 唯一 → 99.99。
- `ties` 参数：`"average"`（默认，平均秩）、`"min"`（只算严格小于）、`"max"`（含并列全部）。例：hp=400 时三者分别为 56.605 / 57.402 / 58.198；日常只用默认。
- `PERCENTILE` 是**描述性排名**，不是概率/置信区间；它回答"在 2000 年后的外部性能车池中，有多少比例的参照车比它低"。
- 与 `rank` 的对应：当参照值无并列时，`pct = 100 * (rank − 0.5) / n`，即契约中建议的公式；有并列时取平均秩。`findInterval(v, sort(pool), left.open = TRUE)` 用于计算 `#{x < v}`，与 03_scoring 自包含实现逐元素一致（已核对 38 辆 × 5 指标，最大绝对差 0）。

### 5.2 接口行为

```r
metric_percentile(values, metric, pool = "perf", ties = "average") -> numeric(0-100)
```

- `values`：数值向量；长度保持。`NA` 保留为 `NA`；`numeric(0)` → `numeric(0)`；输入有 names 时输出保留 names；非有限值返回 NA。非数值输入报错。
- `metric`：必须是 `CFG$all_metrics` 之一；未知指标报"未注册的指标"。
- `pool`：`all` / `perf` / `era`（`match.arg` 风格，取首项）；未知池报"未知的基准池"。
- `bkmr` 在外部池内无任何非空值 → 抛清晰错误：
  > `基准池 'perf' 中指标 'bkmr' 无可用观测，无法计算百分位（bkmr 等口径不可比指标不参与外部百分位标尺）。`
- 实现带会话缓存（`.ext_state`）与池值缓存；`load_external_cars(refresh = TRUE)` 会清空池缓存，避免旧值污染。

### 5.3 例子（`perf` 池）

| 输入 | 指标 | 百分位 | 解读 |
|---|---:|---:|---|
| 400 | hp | 57.40 | 高于约 57% 的 perf 参照车 |
| 500 | torque | 50.57 | 约在池中位 |
| 300 | maxsp | 81.11 | 高于约 81% |
| 3.8 | spup | 82.74 | 3.8 s 比约 83% 的参照车更快（越小越好 → 高分位） |
| 1668 | weight | 63.62 | 1,668 kg 比约 64% 的参照车更轻 |

### 5.4 参考统计

`percentile_reference(pool)` 返回 `tibble(metric, n, p10, p50, p90, p99, max, min)`：

- `n` = 该池该指标非空值数；空池（bkmr）`n = 0`，统计量为 `NA_real_`；
- 分位点为 R `quantile(..., type = 7)`；`min`/`max` 为筛后池内极值；
- 列顺序固定，行顺序 = `CFG$all_metrics`；不附加其他列（审计信息走 `external_data_audit()` 或汇总 CSV）。

---

## 6. 与自有 38 辆车的分布重叠与外推风险

> 车辆：`data/derived/our_cars.csv` 的 38 辆；参照：`perf` 池（3,452 条，2000+、hp≥250、5 类车身）。百分位按 §5 公式计算，越大越好。

### 6.1 重叠总表

| 指标 | 方向 | 我们 38 辆范围 | 池 min–max | 池 p1–p99 | 我们百分位 min / 中位 / max | 前 10% 辆数 | 超出 p99 辆数 | 超出池 min/max 辆数 |
|---|---|---|---:|---:|---:|---:|---:|---:|
| hp | higher | 272–1016 | 250.0–2012.0 | 250.0–821.94 | 13.93 / 87.30 / 99.36 | 16 | 4 | **0** |
| torque | higher | 400–1055 | 89.5–2360.5 | 298.1–1017.08 | 31.95 / 70.72 / 99.29 | 11 | 2 | **0** |
| maxsp | higher | 231–350 | 120.0–439.3 | 199.7–350.0 | 9.37 / 88.51 / 99.04 | 19 | 0（3 辆并列 p99） | **0** |
| spup | lower | 2.5–6.25 | 1.7–11.0 | 2.49–8.39 | 18.17 / 89.08 / 98.79 | 18 | 0 | **0** |
| weight | lower | 860–2369 | 612.3–3311.2 | 1250.1–2652.25 | 3.97 / 63.82 / 99.97 | 11 | 1 | **0** |

- "前 10% 辆数"：higher 为 `> p90`，lower 为 `< p10`（即百分位 > 90）；"超出 p99"：higher 为 `> p99`，lower 为 `< p1`（严格值比较）；最后一列为 0 表示没有任何车超出池内支撑。
- 38 辆中高于池中位数（higher `> p50`，lower `< p50`）的辆数：hp 33、torque 31、maxsp 33、spup 33、weight 25 —— 我们是有意挑选的性能车集合，整体偏向池的上半区。
- 最低端（百分位最小值）分别是：hp MINI Clubman JCW（272 hp，13.93）；torque KTM X-BOW GT（400 Nm，31.95）；maxsp KTM X-BOW GT（231 km/h，9.37）；spup Benz GLE 450 2.5（6.25 s，18.17）；weight Benz GLE 450 2.5（2,369 kg，3.97）。

### 6.2 是否存在外推？

**结论：不存在硬外推。** 五个核心指标上，38 辆车的取值范围都严格落在 `perf` 池的 min–max 之内（超界观测 0 个），没有"比池内最强还强/比池内最弱还弱"的情况。具体：

| 指标 | 我们最强 | 池最强（方向端） | 余量 |
|---|---:|---:|---:|
| hp | 1016 hp（Revuelto） | 2012 hp（Lotus Evija） | 996 hp |
| torque | 1055 Nm（296 GTB） | 2360.48 Nm（Rimac Nevera） | 1305 Nm |
| maxsp | 350 km/h（Revuelto / Aventador SVJ / LaFerrari） | 439.3 km/h（Koenigsegg One:1） | 89.3 km/h |
| spup | 2.5 s（Revuelto / SF90） | 1.7 s（池最快） | 0.8 s |
| weight | 860 kg（KTM X-BOW GT） | 612.35 kg（Ariel Atom） | 247.65 kg |

**但尾部仍需谨慎**：

- 38 辆车在池中的位置集中在高分位：各指标中位百分位为 63.8–89.1。
- 严格超过池 p99 的观测共 **7 个**（hp 4、torque 2、weight 1）；另有 **3 辆** maxsp=350 km/h 恰等于池 p99（百分位 99.04，因并列）。按"百分位 > 99"计共 10 个。清单：
  - hp：Lamborgini Revuelto 1016（99.36）、Ferrari SF90 1000（99.30）、Ferrari LaFerrari 963（99.30）、Ferrari 296 GTB 830（99.04）；
  - torque：Ferrari 296 GTB 1055（99.29）、AMG C63 S 1020（99.12）；
  - maxsp：无严格超出；Lamborgini Revuelto、Aventador SVJ、Ferrari LaFerrari 均为 350 km/h（= p99，99.04）；
  - weight：KTM X-BOW GT 860 kg（99.97，唯一 >99.5 的观测；池内仅 Ariel Atom 612 kg 比它轻）；
  - spup：无；最快 2.5 s 对应池 p1=2.49 s，百分位 98.79。
- **尾部参照样本很少**：`perf` 池 p99 以上仅约 27–35 辆车（1% × n），超过 p99.5 的观测仅 1/38。百分位每 1 分对应约 34 辆（hp）~33 辆（weight）；p99 以上数值的细微差异（如 99.3 vs 99.4）没有实质统计意义。p99 以上应理解为"处于约前 1%"，而不是精确的名次刻度。
- 池本身是**非概率样本**（全球车型记录、跨年代、含重复配置/多来源），百分位是描述性参照，不是对"所有性能车"的推断；统计不确定性/稳健性由 `R/04_robustness.R` 的重抽样另行处理。
- 口径提示：`perf` 池不含 SUV/Crossover；我们 38 辆中的 BMW X5 xDrive40i、Benz GLE 450 3.0、Benz GLE 450 2.5 属于 SUV 车身，却被拿来与轿跑/轿车/旅行车池比较，其较低分位部分反映车身类别差异（这是 `CFG$benchmark$perf` 的定义，本模块未改动）。KTM X-BOW GT 极轻（860 kg）且极速低（231 km/h），在各指标上呈两极化，属预期。
- 另外，§3.4 的马力定义差异（外部以机械 hp 为主，自有 hp 更像公制 PS）若把外部 hp 统一到 PS，会令 hp 百分位平均 −0.96 pp、最大 −2.04 pp；当前按契约 `hp <- power_hp` 未调整，结论"无外推"不受影响。

逐车百分位见附录 B。

---

## 7. 辅助数据源：SportsCars.arff（不进入基准池）

- **来源 / 许可**：OpenML 43855（<https://www.openml.org/d/43855>；Mardi 条目 <https://portal.mardi4nfdi.de/wiki/SportsCars>），**CC0**。
- **规模**：475 行 × 13 列；字符串用单引号；缺失值 `?`。缺失仅出现在 `seconds_to_100`（24 条）；其余字段 0 缺失。`sports_car` 标记为 0/1：0 = 403、1 = 72。
- **读取**：`load_sportscars_aux()` 解析 ARFF，把 `max_power`(kW) × `CFG$units$kw_to_hp` 换为公制 PS，`cubic_capacity` 已为 cc，`max_torque` 已为 Nm，`weight` 已为 kg；返回列：`brand, type, model, disp_cc, hp, torque, maxsp, spup, weight, seats, max_engine_speed, sports_car, tau`。
- **命名说明**：`R/07_ml_grade.R` 为其 ML 训练自带了同名 `load_sportscars()`（返回结构不同、用于 `sports_car` 标签建模）。为避免 source 顺序造成覆盖，本模块的辅助读取函数命名为 `load_sportscars_aux()`，不占用 `load_sportscars()` 这个名字。
- **为何不并入基准池**：
  1. 没有 `year`、没有 `body_style`，无法套用 `CFG$benchmark` 的 `perf`/`era` 筛选；也没有制动字段；
  2. 样本偏老、偏普通车：全池 hp 28.55–455.47 PS（中位 100.6）、torque 39–500 Nm、maxsp 115–298 km/h、spup 4.8–32.3 s、weight 585–1940 kg；即便只看 `sports_car=1` 的 72 辆，上限也只有 hp 455.47 PS、torque 500 Nm、maxsp 298 km/h、最快 4.8 s；
  3. 我们 38 辆大量超出其支撑：hp 26/38 高于 455.47；torque 27/38 高于 500；maxsp 25/38 高于 298；spup 33/38 快于 4.8 s；weight 6/38 重于 1940 kg。拿它做基准会造成严重外推。

| 指标 | SportsCars 范围 | 我们范围 | 我们低于其 min 辆数 | 我们高于其 max 辆数 |
|---|---:|---:|---:|---:|
| hp (PS) | 28.6–455.5 | 272.0–1016.0 | 0 | 26 |
| torque (Nm) | 39–500 | 400–1055 | 0 | 27 |
| maxsp (km/h) | 115–298 | 231–350 | 0 | 25 |
| spup (s) | 4.8–32.3 | 2.5–6.25 | 33 | 0 |
| weight (kg) | 585–1940 | 860–2369 | 0 | 6 |

- **用途**：仅作外部一致性/描述性校验（例如确认 `max_power` 的 kW→PS 换算、量级分布合理）；`metric_percentile()` 的 `pool` 只接受 `all`/`perf`/`era`，**不会**使用 SportsCars。若将来要把它作为第二参考分布，需要另立池定义与口径（并且只能用于其覆盖的指标，制动仍不可用）。

---

## 8. 复现、校验与冒烟测试

### 8.1 运行方式

```powershell
& 'D:\Program files\R\R-4.6.1\bin\Rscript.exe' 'R\02_external.R'
```

脚本开头设置 `.libPaths("C:/Users/31150/AppData/Local/R/win-library/4.6")`，并 `source("R/00_config.R")`；直接运行时会：重新解析原始 CSV（`refresh = TRUE`）→ 写 `external_cars.csv` → 打印审计与 `perf` 参考 → 写 `benchmark_pools_summary.csv` → 运行 54 项冒烟测试。被其他脚本 `source()` 时不会执行主流程（`sys.nframe() == 0L` 保护）。

```r
source("R/02_external.R")
ext   <- load_external_cars()                 # 有缓存读缓存；refresh = TRUE 重解析
pool  <- build_benchmark_pool("perf")         # 注意：不传参时为 "all"（match.arg 首项）
ref   <- percentile_reference("perf")
pct   <- metric_percentile(cars$hp, "hp", "perf")
audit <- external_data_audit()                # 解析失败明细 + 量级筛除计数
export_benchmark_summary()                    # 重写 benchmark_pools_summary.csv
run_external_smoke_tests()                    # 54 项自检
```

- **缓存**：`load_external_cars(refresh = FALSE)` 优先用会话内缓存（并校验磁盘缓存 mtime）；否则读 `data/derived/external_cars.csv`（显式 `col_types`，防止 `car_id` 被读成数字）；缓存缺失时才重新解析。`refresh = TRUE` 会重新读 `data/external/car-performance-data.csv` 并覆盖缓存，同时清空池/指标值缓存。缓存读入时会再次验证：17 列、`pool_*` 无 NA logical、`bkmr` 全 NA、`car_id` 唯一、数值在量级区间内。
- **文件 SHA-256**（2026-12-24 生成；重新运行若上游不变应一致）：
  - `data/derived/external_cars.csv`：`db6450caf91ee17eb513faa414e4343e11e937d348d12992bfd5c55e488c50f1`
  - `data/derived/benchmark_pools_summary.csv`：`65b3de2c9d29d206556ae892b5fb1b4f0303736521fc857f55102a5b5dc5cea4`
  - `R/02_external.R`：`10264103b137af73b593bd1959ce4f443f8a0331d49187c90153b4fe1598e6d5`
- 原始输入哈希见 §1。输出为 UTF-8（无 BOM）；`external_cars.csv` 中 NA 写为空字段，logical 写为 `TRUE`/`FALSE`。

### 8.2 冒烟测试结果：54 / 54 通过

`run_external_smoke_tests()` 覆盖：

- **数据与解析**：`load_external_cars()` 行数 66,210；17 列名/顺序与契约一致；输入=保留=66,210；解析失败 0；池样本 66,210 / 3,452 / 26,392；`pool_*` 无 NA；`bkmr` 全 NA；`car_id` 唯一；`year` 已在 [1886, 2027]；缓存往返 `all.equal` 通过。
- **基准池**：`build_benchmark_pool` 行数=标记和；默认 ≡ `all`；`perf` 规则（year≥2000 & hp≥250 & 5 类车身）；`era` 规则（year≥2010）；`perf` 内 bkmr 全 NA。
- **参考统计**：列名/顺序；6 个指标；`perf` n = 3452/3393/2711/3187/3329/0；分位数单调；bkmr n=0 且统计量全 NA。
- **百分位单调性 / 边界 / 方向**：每个核心指标用"池最小−极差、池最小、Q1、中位、Q3、池最大、池最大+极差"七个探针验证；边界探针表：

| 指标 | 方向 | n | 池 min | 池 max | 低于池 min | 等于池 min | 等于池 max | 高于池 max |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| hp | higher | 3452 | 250.00 | 2012.00 | 0.000 | 1.27 | 99.99 | 100.000 |
| torque | higher | 3393 | 89.48 | 2360.48 | 0.000 | 0.01 | 99.99 | 100.000 |
| maxsp | higher | 2711 | 120.00 | 439.30 | 0.000 | 0.02 | 99.98 | 100.000 |
| spup | lower | 3187 | 1.70 | 11.00 | 100.000 | 99.98 | 0.02 | 0.000 |
| weight | lower | 3329 | 612.35 | 3311.22 | 100.000 | 99.98 | 0.02 | 0.000 |

  - higher 指标：百分位随值单调递增；lower 指标（spup、weight）：单调递减（方向已反转）。池外低值 → 0/100，池外高值 → 100/0。
  - 池内极值：hp 最小值 250 有 88 辆并列 → 平均秩 1.27（不是 0）；hp 最大 2012 唯一 → 99.99；torque/maxsp/spup/weight 的最小/最大值均为唯一边界 → 0.01–0.02 / 99.98–99.99。ties 参数 min ≤ average ≤ max（hp=400 时 56.605 / 57.402 / 58.198）；NA 位置保留；`numeric(0)` → `numeric(0)`；相同输入输出一致。
  - 显式方向反转：spup 池最小 1.7 s → 99.98、最大 11 s → 0.02；weight 池最小 612 kg → 99.98、最大 3311 kg → 0.02。
- **报错路径**：`bkmr` 报"无可用观测"；未知指标报"未注册"；未知池报"未知的基准池"。
- **合成坏行**：5 行输入（1 行正常 lb-ft、1 行坏 torque、1 行坏 hp、1 行 Nm、1 行 torque="NA"）→ 失败 2 行（字段/行号记录正确：torque 行 2、power_hp 行 3），保留 3 行；`400 lb-ft → 542.327 Nm`、`300 Nm → 300`、`"NA" → NA`；坏行不进入结果，也不产生 NA 垃圾。
- **SportsCars**：475 × 13；仅 spup 缺 24；max_power 换算（335 kW → 455.47 PS）。
- **38 辆百分位**：全部落在 (0, 100)。

> 完整逐项 PASS 输出可直接运行 `Rscript R/02_external.R` 查看（或 `run_external_smoke_tests()`）。此测试为模块自检，未改动 `tests/`（不在本模块写入范围）。

---

## 9. 已知限制与未决事项

1. **量级边界是人为先验**：如 hp 3000、torque 3000 Nm、weight 3500 kg 等；它们保留了合法超跑极值、排除了明显错误，但边界附近的极端改装车/重型车可能被误置 NA。所有边界与计数已公开，可按需调整 `EXT_SCREEN_BOUNDS` 后 `refresh = TRUE` 重算。
2. **马力定义混合**（§3.4）：外部 `power_hp` 多数为机械 hp、少数为公制 PS，自有 `hp` 更像 PS；按契约 `hp ← power_hp` 未做对齐。若要求严格同口径，需要 lead 在 CFG/契约层决定统一系数（把外部 hp 整体 ×1.01387 会令 hp 百分位平均 −0.96 pp、最大 −2.04 pp）。
3. **`perf` 池不含 SUV/Crossover/Truck/Van/Roadster/Targa**（CFG 定义）。自有 38 辆含 3 辆 SUV（BMW X5 xDrive40i、Benz GLE 450 ×2）；这是用户/CFG 的池定义，不是本模块遗漏。若认为不公平，应在 CFG 层扩展池，而非在本模块偷偷放行。
4. **外部数据不是随机样本**：跨 1966–2027 年、全球市场、含多来源/重复配置/概念车；百分位是描述性参照。4,000 多条记录（约 6%）没有 hp，`perf` 依赖 hp；`all` 池按指标非空分别计算，不是同一批车。
5. **制动只做自有内部分位**：`bkmr` 在外部全 NA；外部 `braking_100_0_ft` 等原始值保留在源文件，未转换、未进入标尺。若未来要跨库制动比较，需先统一测试协议或找到 100–0 km/h 的独立数据源。
6. **尾部精度**：p99 以上仅约 27–35 辆参照车；超过 p99.5 的只有 weight 的 KTM 1 个观测。百分位在 99 以上的小数位不宜过度解读；建议报告时同时给 n 与分位区间。
7. **未做车型级去重、来源分层、年份趋势校正**；`all` 池含历史车/摩托/微型车，只作背景对照；`era` 与 `perf` 更适合主分析。
8. **`year=2027` 的 4 辆**保留；若快照/当前年份变化，可考虑重新设定上限。
9. **SportsCars 仅辅助**：数据较老且量纲为 kW，本模块按 `kw_to_hp` 换算为 PS；其与外部 66k 库的马力定义/样本年代不同，不能混池。`sports_car=1` 子集（72 辆）也仍远低于我们 38 辆的上限。
10. **`benchmark_pools_summary.csv` 分位数为 4 位小数**（面向报告的取整），`percentile_reference()` 返回全精度；两者可能在小数第 5 位不同，属预期。
11. **代码/运行环境**：R 4.6.1；依赖 `tidyverse`/`readr`/`dplyr`/`tibble`（见 `setup/packages_lock.csv`）。模块不使用 `Rscript -e`；临时脚本均在系统 temp，项目内只写 4 个允许文件。

---

## 附录 A：`all` 与 `era` 池参考分位

### all（66,210 条记录；逐指标非空）

| metric | 单位 | 方向 | n | min | p10 | p50 | p90 | p99 | max |
|---|---|---|---:|---:|---:|---:|---:|---:|---:|
| hp | hp | higher | 40,847 | 20.00 | 80.00 | 150.00 | 343.00 | 640.00 | 2079.00 |
| torque | Nm | higher | 40,542 | 21.69 | 124.74 | 245.40 | 519.28 | 900.26 | 2990.93 |
| maxsp | km/h | higher | 30,009 | 50.00 | 156.00 | 193.00 | 250.00 | 328.30 | 496.22 |
| spup | s | lower | 30,780 | 1.35 | 4.90 | 9.70 | 14.60 | 21.50 | 52.00 |
| weight | kg | lower | 38,852 | 439.98 | 1018.12 | 1480.07 | 2057.04 | 2710.66 | 3474.52 |
| bkmr | m | lower | 0 | NA | NA | NA | NA | NA | NA |

### era（year ≥ 2010；26,392 条记录）

| metric | 单位 | 方向 | n | min | p10 | p50 | p90 | p99 | max |
|---|---|---|---:|---:|---:|---:|---:|---:|---:|
| hp | hp | higher | 12,511 | 37.00 | 105.00 | 185.00 | 502.00 | 806.80 | 2079.00 |
| torque | Nm | higher | 12,385 | 24.40 | 150.50 | 337.60 | 649.44 | 1000.59 | 2360.48 |
| maxsp | km/h | higher | 9,593 | 50.00 | 171.00 | 209.00 | 279.00 | 343.08 | 496.22 |
| spup | s | lower | 11,089 | 1.70 | 4.00 | 7.87 | 12.20 | 15.50 | 35.00 |
| weight | kg | lower | 12,164 | 449.96 | 1174.80 | 1607.98 | 2184.95 | 2740.15 | 3474.52 |
| bkmr | m | lower | 0 | NA | NA | NA | NA | NA | NA |

---

## 附录 B：38 辆车逐车百分位（`perf` 池，0–100，越大越好）

| Model | hp | torque | maxsp | spup | weight |
|---|---:|---:|---:|---:|---:|
| Audi RS3 | 57.4 | 50.6 | 77.8 | 82.7 | 75.8 |
| Audi RS4 | 68.8 | 69.0 | 77.8 | 81.3 | 38.4 |
| Audi RS6 | 89.7 | 94.1 | 81.1 | 89.1 | 7.7 |
| Audi R8 | 92.2 | 67.5 | 96.1 | 93.9 | 64.1 |
| BMW M5 | 93.2 | 90.3 | 81.1 | 89.1 | 25.3 |
| BMW M760Li | 91.0 | 94.1 | 81.1 | 84.5 | 4.9 |
| BMW M4 | 80.8 | 78.7 | 81.1 | 88.7 | 45.7 |
| A45 AMG | 63.0 | 50.6 | 70.0 | 79.0 | 62.4 |
| C63 AMG | 78.1 | 86.2 | 77.8 | 76.0 | 32.0 |
| AMG GT BS | 97.3 | 94.1 | 93.3 | 92.6 | 60.7 |
| Civic Type R | 24.2 | 33.7 | 70.9 | 31.1 | 93.5 |
| Honda NSX | 87.2 | 76.7 | 85.9 | 90.9 | 48.3 |
| 911 Turbo S | 88.3 | 86.2 | 95.7 | 95.3 | 63.5 |
| Mclaren 570S | 86.4 | 69.0 | 94.4 | 94.7 | 97.9 |
| 911 Carrera 4S | 68.8 | 58.5 | 84.7 | 92.6 | 83.9 |
| 718 Boxter S | 47.3 | 33.7 | 75.8 | 76.0 | 94.9 |
| KTM X-BOW GT | 35.0 | 31.9 | 9.4 | 82.7 | 100.0 |
| AMG C63 S | 96.1 | 99.1 | 73.5 | 90.5 | 42.9 |
| Lotus Evora GT410 | 61.2 | 33.7 | 73.5 | 73.0 | 98.7 |
| Jaguar F-Type SVR | 87.4 | 86.2 | 92.5 | 83.3 | 54.1 |
| Huraran EVO | 94.5 | 69.0 | 93.3 | 96.2 | 92.8 |
| Lamborgini Revuelto | 99.4 | 94.2 | 99.0 | 98.8 | 47.0 |
| Aventador SVJ | 98.0 | 87.5 | 99.0 | 97.4 | 84.9 |
| Lamborgini Gallardo | 86.4 | 61.3 | 91.1 | 90.5 | 97.9 |
| Ferrari F430 | 78.1 | 47.1 | 91.1 | 86.7 | 97.6 |
| Ferrari 458 | 90.6 | 61.3 | 93.3 | 94.7 | 95.5 |
| Ferrari 599 | 92.2 | 72.5 | 95.7 | 84.5 | 60.7 |
| Ferrari 612 | 81.6 | 68.5 | 91.1 | 73.0 | 38.4 |
| Ferrari 812 | 98.6 | 86.6 | 97.6 | 94.7 | 68.0 |
| Ferrari 488 GTB | 95.7 | 90.7 | 95.7 | 94.7 | 90.2 |
| Ferrari Roma | 92.2 | 90.7 | 91.1 | 90.5 | 81.4 |
| Ferrari 296 GTB | 99.0 | 99.3 | 95.7 | 96.2 | 91.0 |
| Ferrari SF90 | 99.3 | 96.5 | 97.6 | 98.8 | 63.5 |
| Ferrari LaFerrari | 99.3 | 98.0 | 99.0 | 94.7 | 67.3 |
| MINI Clubman JCW | 13.9 | 41.1 | 48.0 | 35.2 | 72.3 |
| BMW X5 xDrive40i | 43.9 | 41.1 | 48.0 | 32.5 | 6.7 |
| Benz GLE 450 3.0 | 51.3 | 50.6 | 48.0 | 25.3 | 5.1 |
| Benz GLE 450 2.5 | 51.3 | 50.6 | 48.0 | 18.2 | 4.0 |

> 表中 `weight` 100.0 为 KTM X-BOW GT 的四舍五入显示（实际 99.97）；原始精度见 `R/02_external.R` 冒烟输出或 `metric_percentile()`。
