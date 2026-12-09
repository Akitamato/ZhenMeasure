# ZhenMeasure

[English](README.md) · [安装](docs/installation.md) · [使用手册](docs/user-guide.md) · [许可说明](docs/licensing.md)

ZhenMeasure 是一个 R 包，把猪的逐次采食和称重记录整理成日表，再计算日增重、日采食量和料重比等性状。可以读取五类设备原表，也可以直接使用自己的标准表。有独立称重时刻时，体重按称重当天计算。日表保留实测和插补标记。

![从设备输入到日表和表型](docs/figures/workflow.svg)

## 五分钟运行第一个示例

```r
install.packages("remotes")  # 首次安装
remotes::install_github("Akitamato/ZhenMeasure")
library(ZhenMeasure)

demo <- system.file("extdata", "demo", package = "ZhenMeasure", mustWork = TRUE)
out <- tempfile("zm-demo-")
x <- run_zhen_measure(data_path = file.path(demo, "STANDARD", "raw", "visits.csv"),
                      data_type = "STANDARD", output_dir = out, threads = 1L)
x$phenotypes[, c("animal_id", "ADG_g", "ADFI_g", "FCR")]
normalizePath(out)
```

这份数据有 8 头虚构猪、4,800 笔访问，最终应得到 8 行表型。`ADG_g` 是日增重，`ADFI_g` 是日采食量，两者都是克/天。`FCR` 是每增重 1 千克消耗的饲料千克数。

![合成示例中实测值和清洗后曲线](docs/figures/demo-qc.png)

[切换设备、使用自己的数据、读输出](docs/user-guide.md) · [标准数据填写规则](inst/standard-input/standard-input-guide.md) · [怎样区分实测为零和没有测到](docs/zero-and-missing.md)。本仓库仅提供 R 包、合成示例和使用文档，不含企业原始数据。
