# 通用标准数据填写说明

ZhenMeasure 1.5.0 可以直接接收一行一次真实访问或一次独立称重的记录。使用已有厂家文件时，仍可调用原有五种设备入口。

## 从哪里运行

```r
library(ZhenMeasure)

visits <- ZhenM_create_standard_template(format = "standard", example = TRUE)
ZhenM_check_standard_data(data = visits)

ZhenM_check_standard_data(data_path = "visits.xlsx", tz = "Asia/Shanghai")
run_zhen_measure("visits.xlsx", "STANDARD",
  config = list(standard_input_tz = "Asia/Shanghai"),
  output_dir = "result")

ZhenM_check_standard_data(data_path = "visits_directory", threads = 4)
run_zhen_measure("visits_directory", "STANDARD", threads = 4,
  birth_info_path = "birth.csv", output_dir = "result")
```

无参数的 `ZhenM_create_standard_template()` 仍返回原来的空模板。`example = TRUE` 仅演示填写格式。正式表型仍要求原有测定窗口和有效称重覆盖。

## 文件与工作表

- 文本文件可用 `.csv`、`.tsv` 或 `.txt`，三种后缀都接受逗号或制表符。首行为列名。列名区分大小写且不能重复。
- Excel 支持真实的 `.xlsx`、`.xls` 工作簿。列名放在第一行，从 A1 开始，避免标题、合并单元格或空列表头。唯一的标准数据工作表自动读取，可以保留说明页。若多个标准数据工作表都含记录，错误会列出工作表名称。把它们各自另存为单表工作簿，或汇到一张名为任意名称的标准表，再重试。
- 文件夹只读取当前层这五种后缀的文件，按文件名顺序合并。跳过 Excel 的 `~$` 临时文件、出生表、指定输出和已知历史导出。出生表通过 `birth_info_path` 提供，使用带 `animal_id`、`birth_date` 的分隔文本。目录中的每个数据文件必须使用完全相同的列名和单位，列的先后顺序可不同。单文件读表使用一核，多文件的 `threads` 同时受实际 CPU 分配限制。读表线程数与体重质控核数分别确定。
- `ZhenM_check_standard_data()` 返回问题位置和汇总。Excel 和目录的追溯表保存文件、工作表和文件内数据行。问题中的第一条数据行号为 1，对应 Excel 的第 2 行。它也保留判重被合掉的来源行。

## 推荐填写的列

| 列名 | 如何填写 |
| --- | --- |
| `animal_id` | 原始猪号，Excel 中先把整列设为文本再输入，例如 `00042`。若读取数字耳标，程序按已存的数字转成文本并提示，显示格式中的前导零无法恢复。 |
| `record_date` | 事件自然日，写 `2026-05-12`，或用原生 Excel 日期单元格。 |
| `start_time` | 实测开始时刻，可填 `06:30:00` 或 `2026-05-12 06:30:00`。Excel 原生时间、日期时间也可以。只知道日期时留空，确认的午夜填 `00:00:00`。 |
| `duration_sec` | 实测访问时长，以秒填写。 |
| `feed_g`、`weight_g` | 实测采食和体重，单位为克。也可以整表声明 `feed_kg`、`weight_kg`，程序按列名乘 1,000 并报告实际转换列。只测一个性状可以只给一列。 |

选填 `end_time`、`age_day`、`location`、`weight_time`、`visit_id`。用 Excel 原生日期与时刻格式或 ISO 文本，避免填写未设置日期格式的裸序列数字。无偏移的时间按站点时区解释，默认 UTC。独立称重按称重日期计，不增加访问或采食。一次访问的称重跨日时只移动称重。

- 质量列即使全空也按列名检查。跨几个文件也必须统一单位。若某个文件的 `weight_g` 有至少 95% 的有限正数落在 5 至 250，程序会阻断并要求核对单位。核对后改列名为 `weight_kg` 或先乘 1,000。与采食列一起统一。
- 只有确认实测为零才填 `0`，设备故障、未测或不确定时留空。Excel 单元格保留这两个区别。
- `visit_id` 建议使用原始文本编号。同一猪号和访问编号在整个目录内识别同一次访问。有效载荷一致只计一次，内容冲突时列出来源并报错。编号不同的访问分别计量。无编号也无实测开始时间时保留记录并给出提示。
- 厂家专有的确认、批次前缀和原始查账资料需要原始文件才能追溯。
