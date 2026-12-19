# ZhenMeasure 使用手册

[中文首页](../README_zh.md) · [English README](../README.md) · [安装](installation.md)

## 先跑通一种设备

安装本仓的 R 包后，六套示例都可以在 `system.file("extdata", "demo", package = "ZhenMeasure")` 下找到。它们是同一组虚构访问的六种写法，适合逐个比较。也可下载仓库到电脑，在终端进入 `inst/extdata/demo`，例如运行以下命令。

```sh
Rscript tools/quick-start.R STANDARD
Rscript tools/quick-start.R FIRE
```

脚本打印八头猪的表型，并显示输出位置。第二个参数可指定一个新的输出目录。使用已安装的程序包时，请把输出写到自己的工作目录或临时目录，不要写回包的安装目录。

| 入口 | 要提供的文件 |
| --- | --- |
| `STANDARD` | 逐次记录标准表。使用示例 `STANDARD/raw/visits.csv` 即可，免格式文件 |
| `YANGXIANG` | 原始工作簿及 `format/mapping.json`，示例内包含可独立归日的称重 |
| `FIRE` | 旧式二进制 Excel 文件 `.xls`、对应格式文件、出生日期表 |
| `NEDAP` | 按原顺序读取的多个 CSV、对应格式文件、出生日期表 |
| `BOSI`、`ZHONGLIANG` | 逐次采食或称重日志工作簿、对应格式文件、出生日期表 |

例如在 R 中运行 FIRE。示例的格式文件写明单位，换成其他导出规格时应核对自己的列名和单位。

```r
library(ZhenMeasure)
demo <- system.file("extdata", "demo", package = "ZhenMeasure", mustWork = TRUE)
out <- tempfile("zm-fire-")
z <- run_zhen_measure(data_path = file.path(demo, "FIRE", "raw"),
                      data_type = "FIRE",
                      format_path = file.path(demo, "FIRE", "format", "mapping.json"),
                      birth_info_path = file.path(demo, "shared", "birth.csv"),
                      output_dir = out, threads = 1L)
```

## 换成自己的数据

标准输入每行是一笔访问或一笔独立称重。首先保留正确的猪号、日期、时刻和单位。以字符保存带前导零的猪号。设备正常且确实测到零采食才填 `0`，未测、故障或含义不明的零留空。`weight_kg`、`feed_kg` 表示千克，`weight_g`、`feed_g` 表示克。不要在同一张标准表或同一批标准文件中混用克列和千克列。

```r
template <- ZhenM_create_standard_template(format = "standard", example = TRUE)
ZhenM_check_standard_data(data = template)
# 已准备好的内存表 df 可使用 run_zhen_measure(data = df, output_dir = tempfile())
```

列名、空称重时刻、多表与判重规则见[标准数据填写说明](../inst/standard-input/standard-input-guide.md)。标准 Excel 另有一份与文本输入互相独立的示例，在 `demo/alternate`。多核参数 `threads` 默认为 1，例如可设为 2 或 4。单文件读取会自动用一个核。

## 怎样读输出

- `phenotypes.csv` 是最终表型。先看猪号、测定窗口、起止体重，再看 ADG、ADFI 和 FCR。实际 FCR 按实际增重计算，固定分母版本另有列。
- `daily_records.csv` 是经过处理的日表。想判断某个数是否实测，查看表中的观察和插补标记。
- `corrected_records.csv` 可查看访问级处理结果。要解释“当天确实吃了零克”，同时核对原始访问与日表。见[合成数据示例](zero-and-missing.md)。
- 没有正常采食证据的整窗结果可为空。窗口内某天缺体重，不会自动抵销已经记录的采食。不同表型方法使用的窗口和分母可能不同。
- 默认只给出所选流程的表型。残余采食量（RFI）需要明确的同群信息，国标达重日龄需要相应的称重与停料记录。普通设备称重本身不能证明国标称重条件。

可在 R 中用 `?run_zhen_measure` 看主入口参数，通过 `help(package = "ZhenMeasure")` 查看各个性状的函数和参数。进阶 STANDARD 示例另备 30 头虚构猪和相应分群、称重元数据，放在 `demo/advanced`。这 30 头包含前面的 8 头，不应相加当成 38 头。


## 1.5.1 的访问明细和缺失日期

逐次访问表中，原来的 daily_feed_g 改名为 imported_daily_feed_g。它保存导入时携带的日合计，同一天可能重复出现，不能按行累加。算每天最终吃了多少，请读日表中的 daily_feed_g。

raw_feed_g 保存标准化后的原始克数，feed_counted_g 记录首次按日汇总时该行计入的克数。feed_record_action 解释这次访问怎样处理，feed_day_range_rejected 说明整天是否因量程检查被排除。明细仅覆盖保留下来的行。日级校正和插补不会倒填到访问记录里。

## 1.5.2 的缺失日期判断

所有设备和标准输入都按整数天数判断。每头猪从首条记录到末条记录，首尾都算。某天有多条记录只算一天。这个阶段统计完全没有记录的日期，单独缺少体重或采食值不等于这一天没有记录。

默认上限仍为 15%。60 天缺 9 天正好达标。63 天或 66 天也最多缺 9 天，67 天才允许缺 10 天。通过这一项后仍需通过其余质控。旧版本恰好达到上限时可能误剔，所以升级后部分个体可能重新进入后续分析。

要改比例，可设置 `config = list(national_standard = list(max_missing_rate = 0.20))`。请移除旧配置中的 `missing_rate_mode`。旧值 `integer_days` 仍能运行，旧值 `legacy` 会提示并统一按整数天数判断。
