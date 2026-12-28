# ![ZhenMeasure · 自动饲喂测定站的采食与体重记录质控](docs/figures/workflow-zh.svg)

<p align="center">
  <a href="README.md"><strong>English</strong></a> ·
  <a href="#跑通第一个示例">快速开始</a> ·
  <a href="#换成自己的数据">输入格式</a> ·
  <a href="docs/user-guide.md">手册</a> ·
  <a href="https://github.com/Akitamato/ZhenMeasure/releases/latest">最新发布</a>
</p>

**ZhenMeasure** 是一个 R 包，用来检查猪自动饲喂测定站的原始记录。采食和称重分开做质控。即使当天没称到体重，有效的采食量仍可计入。你可以从一笔进站记录查到当天的采食量和体重，再看整个测定期的生长和饲料效率。

## 跑通第一个示例

请使用 **R 4.1 或更高版本**。这次直接用包里的标准表，跟着 8 头虚构猪看 100 天的采食和称重记录。

```r
install.packages("remotes")  # 首次安装
remotes::install_github(
  "Akitamato/ZhenMeasure",
  ref = "v1.5.2", upgrade = "never"
)
```

```r
library(ZhenMeasure)

demo <- system.file(
  "extdata", "demo",
  package = "ZhenMeasure", mustWork = TRUE
)
input <- file.path(
  demo, "STANDARD", "raw", "visits.csv"
)
out <- tempfile("zm-demo-")

x <- run_zhen_measure(
  data_path = input,
  data_type = "STANDARD",
  output_dir = out
)
cols <- c(
  "animal_id", "ADG_g", "ADFI_g", "FCR"
)
as.data.frame(x$phenotypes)[cols]
normalizePath(out)
```

**4,800 条进站记录 → 800 条日记录 → 8 行表型。** [v1.5.2 正式版](https://github.com/Akitamato/ZhenMeasure/releases/tag/v1.5.2) 的第一头猪结果如下，数值已四舍五入。

| 字段 | 示例猪 `000101` | 含义 |
|---|---:|---|
| `ADG_g` | 755.87 | 平均每天增重多少克 |
| `ADFI_g` | 2,521.12 | 平均每天吃多少克饲料 |
| `FCR` | 3.631 | 每增重 1 千克消耗多少千克饲料 |

最后一行会打印临时目录的位置。要长期保存 CSV，请把 `output_dir` 设为项目中的新目录。[查看国内镜像和本地安装方法](docs/installation.md)

## 跟着 000101 看两笔记录

![3 月 17 日，速率封顶后，全天采食量从 2,376 克变为 1,958.5 克。3 月 31 日，去掉超量程的 175 千克，保留当天另一次实测的 63.239 千克。](docs/figures/demo-qc-zh.png)

- **3 月 17 日，采食太快。** 设备记录这头猪 15 秒吃了 460 克。按默认上限 170 克/分钟，这次只计入 **42.5 克**。其他几次照常计算，当天合计从 2,376 克变为 **1,958.5 克**。
- **3 月 31 日，有一次称重超出范围。** 当天称到了 175 千克和 63.239 千克。程序去掉超出范围的 175 千克，保留另一次实测的 63.239 千克。这一天无需插补体重。

<details>
<summary><strong>在刚才的结果中找到那条被封顶的记录</strong></summary>

```r
visits <- as.data.frame(x$corrected_records)
subset(
  visits,
  animal_id == "000101" &
    feed_record_action == "rate_cap",
  select = c(
    record_date, duration_sec,
    raw_feed_g, feed_counted_g
  )
)
```

`raw_feed_g` 是设备原始记录换算成的克数，`feed_counted_g` 是第一次汇总时实际计入的克数。之后按天做的校正和插补只体现在日表里。进站明细只包含保留下来的记录。

</details>

### 想查什么，就打开哪张表

| 想知道什么 | 打开哪个 CSV | 重点看什么 |
|---|---|---|
| 这头猪当天吃了多少？ | `daily_records.csv` | 最终日采食量看 `daily_feed_g`。是否实测或插补，看 `feed_was_observed`、`is_imputed_feed` 和 `is_imputed_wt`。 |
| 这次进站为什么改了？ | `corrected_records.csv` | 比较`raw_feed_g` 与 `feed_counted_g`，再看处理原因 `feed_record_action` 和整日量程标记 `feed_day_range_rejected`。 |
| 最终算出的性状是多少？ | `phenotypes.csv` | 先核对起止日期和体重，再看日增重、日采食量和料重比。 |
| 质控影响了多少记录？ | `qc_overall_summary.csv` 和 `qc_summary.csv` | 查看整体筛选和各项质控的汇总。 |

**别把进站表里的 `imported_daily_feed_g` 逐行相加。** 导入时的全天合计可能在同一天重复出现。

**实测为零和没测到要分开看。** 示例猪 `000103` 在 4 月 6 日实测 6 次都是零，`000104` 在 4 月 10 日没测到采食量，程序才做了插补。[对照这两天的日表标记](docs/zero-and-missing.md)

## 换成自己的数据

**通用标准表。** 可以从 [CSV 示例](inst/extdata/demo/STANDARD/raw/visits.csv)、[Excel 示例](inst/extdata/demo/alternate/standard-visits.xlsx) 或内存中的 R 数据框开始。一行写一次进站或一次独立称重，常用表头有 6 列。

```text
animal_id,record_date,start_time,duration_sec,feed_g,weight_g
```

猪号用文本保存。只有设备正常、确认实际采食为零时才填 `0`。未测、故障或含义不明的零，一律留空。如果用千克，采食和体重两列一起改成 `feed_kg` 和 `weight_kg`。同一张表或同一目录内都要统一单位。

<details>
<summary><strong>正式跑之前，先检查格式</strong></summary>

```r
template <- ZhenM_create_standard_template(
  format = "standard", example = TRUE
)
ZhenM_check_standard_data(data = template)
```

短模板用来演示填写方式。自己的完整数据框可用 `run_zhen_measure(data = df, output_dir = out)`，记得换一个新的输出目录。CSV、TSV、TXT、XLSX、XLS 文件或同格式文件夹用 `data_type = "STANDARD"` 和 `data_path` 读取。如果缺具体时刻，同一天可能有两次相同的采食量，建议填 `visit_id` 区分。[通用标准数据填写说明](inst/standard-input/standard-input-guide.md)

</details>

**设备原表。** 同样的 8 头猪还提供了 5 种设备格式。点设备名查看原始示例和列名对照文件。换成自己的数据时，先确认导出列的位置和单位与示例相符。

[扬翔](inst/extdata/demo/YANGXIANG) · [FIRE](inst/extdata/demo/FIRE) · [NEDAP](inst/extdata/demo/NEDAP) · [博思](inst/extdata/demo/BOSI) · [中粮](inst/extdata/demo/ZHONGLIANG)

<details>
<summary><strong>换一种设备跑同样的 8 头猪</strong></summary>

沿用上面定义的 `demo`。把 `device` 换成 `"YANGXIANG"`、`"FIRE"`、`"NEDAP"`、`"BOSI"` 或 `"ZHONGLIANG"` 即可。

```r
device <- "NEDAP"
birth <- if (device != "YANGXIANG") {
  file.path(demo, "shared", "birth.csv")
}
folder <- file.path(demo, device)
z <- run_zhen_measure(
  data_path = file.path(folder, "raw"),
  data_type = device,
  format_path = file.path(
    folder, "format", "mapping.json"
  ),
  birth_info_path = birth,
  output_dir = tempfile("zm-device-")
)
nrow(z$phenotypes)
```

</details>

## 哪些设置会影响结果

- **筛选个体。** 从 [v1.5.2](NEWS.md) 起，所有输入都按整天比较。首末记录当天都计入跨度。默认最多缺 15%，60 天内缺 9 天通过这项检查，缺 10 天就会被筛掉。某天有记录但缺体重，仍然算有记录的一天。后面还要检查体重是否覆盖测定范围。要改比例，请在 `national_standard` 下设置 `max_missing_rate`，旧配置中的 `missing_rate_mode` 可以移除。
- **补缺失。** 体重默认用共享参数 Kalman，整天缺采食量时默认用附近几天的中位数。一天内只少记了一部分采食量时，额外补偿默认关闭。
- **增加性状。** 设置 `feeding_traits = "all"`，分餐、进站和采食韧性性状会另存到 `feeding_phenotypes.csv`。其中两项需要用 `cohort_map` 指定同群。计算剩余采食量用 `ZhenM_calc_rfi()` 并指定同群。[国标达重日龄](man/ZhenM_calc_standard_age.Rd)和[国标日增重](man/ZhenM_calc_standard_adg.Rd)需要另备测定资料。[查看 30 头合成猪的进阶示例](inst/extdata/demo/advanced)
- **多核处理。** `threads` 默认为 1，可以填正整数用于多文件读取和体重质控。读取单个文件时自动用单核。

在 R 中输入 `?run_zhen_measure` 查询参数，输入 `citation("ZhenMeasure")` 获取当前安装版本的引用信息。[反馈问题](https://github.com/Akitamato/ZhenMeasure/issues)时请提供包版本和可复现的虚构小样例。

[许可说明](docs/licensing.md) · 代码 **MIT** · 合成数据 **CC0** · 文档和图件 **CC BY 4.0**
