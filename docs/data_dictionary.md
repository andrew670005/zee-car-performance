# 数据字典

本文档由 `R/01_data.R` 的 `FIELD_NOTES` 与 `LEVEL_MAP` 生成，是自有数据集
`data/raw/Car_performance.xlsx`（38 行 × 17 列）的字段口径说明。

> ⚠️ **口径可信度标注**：部分字段的物理含义无法从数据本身唯一确定，
> 下表「可信度」列标注为「推测」的字段，其解释来自数值量级与常识推断，
> **不是原始数据自带的元数据**。使用这些字段做结论时请注意。

## 1. 字段说明

| 字段 | 含义 | 单位 | 可信度 | 依据 |
|---|---|---|---|---|
| `Model` | 车型名称 | — | 确定 | 文本 |
| `disp` | 发动机排量 | cc | 确定 | 数值量级（如 2480、6592） |
| `cyl` | 气缸数 | 个 | 确定 | 数值量级（4–12） |
| `turbo` | 涡轮增压器数量 | 个 | 确定 | 取值 0/1/2 |
| `hp` | 最大功率 | **公制马力 PS** | 确定 | Ferrari SF90 = 1000 CV = 735.5 kW；若按机械马力则为 745.7 kW，与官方不符 |
| `torque` | 最大扭矩 | Nm | 确定 | 数值量级（如 500、1020） |
| `maxsp` | 最高车速 | km/h | 确定 | 数值量级（231–350） |
| `spup` | 0–100 km/h 加速时间 | s | 确定 | 数值量级（2.5–6.25），越小越好 |
| `brake` | 制动规格（前+后活塞总数） | 个 | **推测** | 取值 4/6/8/10；未进入任何评分口径 |
| `bkmr` | 100–0 km/h 制动距离 | m | 确定 | 数值量级（31.5–42.8），越小越好；**缺失 15 条** |
| `weight` | 整备质量 | kg | 确定 | 数值量级（860–2369） |
| `ratio` | 推重比 = hp / weight | hp/kg | 确定 | 由 `hp/weight` 精确复算验证 |
| `tran` | 变速箱挡位数 | 个 | 确定 | 取值 6–9 |
| `fuel` | 综合油耗 | L/100km | **推测** | 数值量级（7.7–17.9）；缺失 16 条 |
| `width` | 后轮轮胎宽度 | mm | **推测** | 数值量级（225–355）；LaFerrari 345 mm 与官方后胎规格吻合 |
| `radius` | 最小转弯半径 | m | 确定 | 数值量级（5.7–6.1）；缺失 33 条 |
| `form` | 驱动形式 | — | 确定 | `all`=四驱、`fr`=前置后驱、`mr`=中置后驱、`ff`=前置前驱 |

## 2. 派生字段（由 `R/01_data.R` 计算）

| 字段 | 公式 | 单位 | 说明 |
|---|---|---|---|
| `ratio` | `hp / weight` | hp/kg | 覆盖原列，保证口径一致 |
| `pwr_kw` | `hp × 0.745699872` | kW | 供跨库比较（外部库以 kW 为主） |
| `torque_kw` | `torque / pwr_kw` | Nm/kW | 扭矩功率比 |

## 3. 缺失情况

| 字段 | 缺失数 | 说明 |
|---|---|---|
| `bkmr` | 15 | 第 21–34 行（14 辆 Lamborghini/Ferrari）全缺 + 第 38 行缺失 |
| `fuel` | 16 | 超跑普遍缺失 |
| `radius` | 33 | 绝大多数缺失 |
| `brake` | 14 | 与 `bkmr` 缺失高度重合 |
| 其余字段 | 0 | 核心 5 指标（hp/torque/maxsp/spup/weight）**无缺失** |

> **重要**：旧报告的 PCA 只剩 20 辆，正是因为 `bkmr` 在旧数据第 21–34 行全缺失
> 且被 `na.omit()` 整行剔除。本系统改为「核心 5 指标无缺失 → 38 辆全部纳入主口径，
> 制动维度单列为 `s_full`」。

## 4. `level` 与 `category`（**推断值**）

原 `level` 列已随旧数据集丢失。以下映射由 `R/01_data.R` 的 `LEVEL_MAP` 定义，
依据全部来自旧报告残留证据：

| 依据 | 内容 |
|---|---|
| **历史记录** | 旧报告 `sample_n(5)` 输出直接给出 5 条：Civic Type R = A、BMW M760Li = D、911 Turbo S / Lotus Evora GT410 / Ferrari 812 = S |
| **Rmd 注释** | 旧 Rmd 第 64 行「S 级和 G 级(KTM) 归为超级跑车」⟹ KTM X-BOW GT = G |
| **计数约束** | 旧 34 行中 A+B+C+D = 10、S+G = 24（与旧报告 `table(category)` 完全吻合） |
| **平台推断** | 其余按车型级别（紧凑/中型/中大型/大型旗舰）推断 A/B/C/D |

### 关键洞察：`level` 不是性能排序

锚点 **BMW M760Li = D**，但它的性能并非 A–D 组最高（AMG C63 S 的 680 hp 更高）。
这说明 `level` 反映的是**车型级别/定位**（紧凑 → 旗舰），而非综合性能。
因此本系统**不使用 `level` 作为评分输入**，只用它做描述性对照（AUC、ARI）。

### 映射表

| level | category | 数量 | 车型 |
|---|---|---|---|
| A | Performance_Car | 3 | Civic Type R、A45 AMG、MINI Clubman JCW |
| B | Performance_Car | 4 | Audi RS3、BMW M4、C63 AMG、AMG C63 S |
| C | Performance_Car | 6 | Audi RS4、BMW M5、Audi RS6、BMW X5 xDrive40i、Benz GLE 450 3.0、Benz GLE 450 2.5 |
| D | Performance_Car | 1 | BMW M760Li |
| S | Supercar | 23 | 全部超跑（除 KTM） |
| G | Supercar | 1 | KTM X-BOW GT |

`level_source` 列标注每条记录的来源：
`historical_record` / `historical_rmd_comment` / `inferred_platform` / `inferred_new`。

## 5. 旧报告一致性自检

`R/01_data.R::check_legacy_consistency()` 每次运行都会校验三项：

| 校验项 | 期望 | 实际 |
|---|---|---|
| 旧 34 行中 Performance_Car | 10 | 10 ✅ |
| 旧 34 行中 Supercar | 24 | 24 ✅ |
| 旧 PCA 样本量（6 指标完整） | 20 | 20 ✅ |

同时可推出：**旧 CSV 的 34 行 = 现存 xlsx 的第 1–34 行**，
第 35–38 行（MINI Clubman JCW、BMW X5 xDrive40i、Benz GLE 450 3.0/2.5）
是旧报告中不存在的 4 辆新增车。
