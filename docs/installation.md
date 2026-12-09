# 安装 ZhenMeasure

[中文首页](../README_zh.md) · [English README](../README.md) · [使用手册](user-guide.md)

## 从 GitHub 安装

```r
install.packages("remotes")
remotes::install_github("Akitamato/ZhenMeasure", upgrade = "never")
library(ZhenMeasure)
packageVersion("ZhenMeasure")
```

建议使用近期版本的 R。需要编译依赖时，Windows 用户应安装与 R 版本匹配的 Rtools。下载 CRAN 依赖较慢时，可以先切换镜像。

```r
options(repos = c(CRAN = "https://mirrors.tuna.tsinghua.edu.cn/CRAN/"))
```

## 已下载源码

在仓库首页点 **Code → Download ZIP**，解压后选中包含 `DESCRIPTION` 的目录。也可以使用项目提供的正式 R 源码包。以下命令支持两种安装方式，分别使用即可。

```r
remotes::install_local("path/to/unpacked/ZhenMeasure", upgrade = "never")
# 或选择已经下载的 R 源码包（.tar.gz）
remotes::install_local(file.choose(), upgrade = "never")
```

此公开仓首版的六套示例放在包内。若手中是另一个不含示例的旧源码包，仍可从本仓下载示例，使用解压目录中的 `inst/extdata/demo`。首次运行请用新目录保存结果，以免混入以前的输出。当前公开源码与 GitHub Release 附件分开管理，不要根据源码中的版本号猜测存在同名 Release。
