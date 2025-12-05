🌲 高级森林图生成器 (Forest Plot Tool)

这是一个基于 R 语言 (Shiny框架) 开发的可视化小工具，用于快速绘制学术出版级别的森林图。

## ✨ 主要功能
* **数据支持**：支持 Excel、CSV 上传或直接粘贴文本数据。
* **自动计算**：自动处理百分比格式，自动合并 OR 和 CI 区间。
* **高度自定义**：可以修改显著/非显著颜色、调整列名、设置字体大小。
* **高清导出**：支持一键下载 PDF, SVG, PNG 格式图片。

## 🚀 如何运行
1. 确保安装了 R 和 RStudio。
2. 打开 `森林图绘制.R` 文件。
3. 点击 RStudio 右上角的 "Run App" 按钮即可启动。

## 📦 依赖包
代码会自动检测并安装以下包：
shiny, forestploter, dplyr, readxl, stringr, DT, colourpicker, grid
