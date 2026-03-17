# 1. 安装和加载包 -----------------------------------------------------------
if (!require(readxl)) install.packages("readxl")
if (!require(meta)) install.packages("meta")
if (!require(metafor)) install.packages("metafor")
if (!require(ggplot2)) install.packages("ggplot2")
library(readxl)    # 读取Excel文件
library(meta)      # Meta分析核心包
library(metafor)   # Metafor包
library(ggplot2)   # 绘图支持

# 2. 设置文件路径和参数 -------------------------------------------------------
data_path <- "C:/Users/user/Desktop/data/meta_data.xlsx"
output_dir <- "C:/Users/user/Desktop/data/MetaAnalysis_Results"
dir.create(output_dir, showWarnings = FALSE)  # 创建输出目录

# 图片格式和尺寸设置
image_format <- "tiff"  # 设置为"tiff"或"png"
image_dpi <- 600        # 分辨率
image_width_single <- 3.2   # 单栏宽度
image_width_double <- 6.9   # 双栏宽度
image_height_forest <- 6.9  # 森林图高度
image_height_funnel <- 3.2  # 漏斗图高度

# 3. 定义分析函数 ------------------------------------------------------------
perform_meta_analysis <- function(sheet_data, sheet_name, analysis_type = "default") {
  tryCatch({
    # 根据分析类型选择不同的Meta分析参数
    if (analysis_type == "sub_population") {
      meta_result <- metabin(event.e = event_e, n.e = n_e, event.c = event_c, n.c = n_c,
                             studlab = study, data = sheet_data, sm = "OR", method = "MH",
                             add = c(0.5, 0.5), subgroup = population,
                             method.tau = "DL", common = TRUE, random = FALSE,
                             method.random.ci = FALSE, prediction = TRUE)
      
    } else if (analysis_type == "sub_comparator") {
      meta_result <- metabin(event.e = event_e, n.e = n_e, event.c = event_c, n.c = n_c,
                             studlab = study, data = sheet_data, sm = "OR", method = "MH",
                             add = c(0.5, 0.5), subgroup = comparator,
                             method.tau = "DL", common = TRUE, random = FALSE,
                             method.random.ci = FALSE, prediction = TRUE)
      
    } else {  # 默认分析
      meta_result <- metabin(event.e = event_e, n.e = n_e, event.c = event_c, n.c = n_c,
                             studlab = study, data = sheet_data, sm = "OR", method = "MH",
                             add = c(0.5, 0.5), method.tau = "DL",
                             common = TRUE, random = FALSE, method.random.ci = FALSE,
                             prediction = TRUE)
    }
    
    # 保存结果到文本文件
    sink(file.path(output_dir, paste0(sheet_name, "_results.txt")))
    print(summary(meta_result))
    sink()
    
    # 生成森林图 - 增加宽度和高度以适应更多内容
    forest_filename <- file.path(output_dir, paste0(sheet_name, "_forest.", image_format))
    
    tiff(forest_filename, 
           width = image_width_double, height = image_height_forest, 
           units = "in", res = image_dpi, compression = "lzw")
    
    # 设置边距以适应更多内容
    par(mar = c(4, 4, 3, 2) + 0.1, mgp = c(2.5, 1, 0))
    
    # 简化列显示，避免重叠
    forest(meta_result,
           prediction = TRUE, common = TRUE, random = FALSE, test.overall = TRUE,
     
           # 调整列间距
           colgap = unit(2, "mm"),  # 列间距
           # 调整列宽比例
           colgap.forest = unit(1, "mm"),  # 森林图区域的列间距
           # 调整行间距
           spacing = 0.65,  # 减少行间距
           # 调整字体大小
           fontsize = 8,   # 减小字体大小
           
 
           
           # ============== 列显示设置 ==============
           leftcols = c("studlab", "event.e", "n.e", "event.c", "n.c"), # 左侧显示的列
           leftlabs = c("Study", "Events", "Total",  "Events", "Total"), # 左侧列标签
           rightcols = c("effect", "ci", "w.fixed"),   # 右侧显示的列
           rightlabs = c("OR", "95% CI", "Weight"),    # 右侧列标签
           
           # ============== 文本标签 ==============
           label.e = "Tirzepatide",         # 实验组标签
           label.c = "Comparator",         # 对照组标签
           label.left = "In favor of tirzepatide",  # 左侧效应方向标签
           label.right = "In favor of comparator", # 右侧效应方向标签
           
           # ============== 图形样式 ==============
           col.square = "#1E88E5",     # 方块颜色（蓝色）
           col.diamond = "#D81B60",    # 菱形颜色（玫红）
           col.diamond.lines = "black",# 菱形边框颜色
           col.inside = "white",       # 方块内文字颜色
           col.predict = "#FFC107",    # 预测区间颜色（琥珀色）
           lty.predict = "dashed",     # 预测区间线型
  
           print.tau2 = TRUE, print.Q = TRUE, print.df.Q = TRUE, 
           print.pval.Q = TRUE, print.I2 = TRUE,
           xlim = c(0.01, 200), at = c(0.01, 0.1, 1, 10, 100), lwd = 1,
           smlab = paste("Odds Ratio 95% CI"))
    
    dev.off()
    
    # 生成漏斗图 - 增加尺寸并减少标签重叠
    funnel_filename <- file.path(output_dir, paste0(sheet_name, "_funnel.", image_format))
    

    tiff(funnel_filename, 
           width = image_width_single, height = image_height_funnel, 
           units = "in", res = image_dpi, compression = "lzw")
    
    
    # 设置边距并减少标签重叠
    par(mar = c(4, 4, 2, 2) + 0.1, mgp = c(2.5, 1, 0), cex = 0.8)
    
    # 使用更简洁的漏斗图，不显示研究标签
    funnel(meta_result, 
           xlab = "Odds Ratio (log scale)",
           studlab = FALSE,  # 不显示研究标签以避免重叠
           contour = c(0.9, 0.95, 0.99),
           col.contour = c("gray50", "gray70", "gray90"),
           pch = 16, cex = 1.2)
    
    title(main = paste("Funnel Plot -", sheet_name), line = 0.5, cex.main = 1)
    legend("topright", 
           legend = c("p < 0.1", "p < 0.05", "p < 0.01"), 
           fill = c("gray50", "gray70", "gray90"),
           cex = 0.8, bty = "n")
    
    dev.off()
    
    # 执行Egger检验
    egger_test <- metabias(meta_result, method = "linreg", plot = FALSE)
    sink(file.path(output_dir, paste0(sheet_name, "_egger_test.txt")))
    print(egger_test)
    sink()
    
    # 执行Begg检验 - 修正输出
    begg_test <- metabias(meta_result, method = "rank", plot = FALSE)
    sink(file.path(output_dir, paste0(sheet_name, "_begg_test.txt")))
    print(begg_test)  # 添加打印语句
    sink()
    
    cat("已完成分析:", sheet_name, "\n")
    return(TRUE)
    
  }, error = function(e) {
    cat("分析", sheet_name, "时出错:", e$message, "\n")
    return(FALSE)
  })
}

# 4. 主执行循环 ---------------------------------------------------------------
# 获取所有工作表名称
sheet_names <- excel_sheets(data_path)

# 循环处理每个工作表
for (i in 1:length(sheet_names)) {
  sheet_name <- sheet_names[i]
  cat("正在处理工作表:", sheet_name, "...\n")
  
  # 读取数据
  meta_data <- read_excel(data_path, sheet = i)
  
  # 根据工作表名称确定分析类型
  if (grepl("sub_population", sheet_name, ignore.case = TRUE)) {
    analysis_type <- "sub_population"
  } else if (grepl("sub_comparator", sheet_name, ignore.case = TRUE)) {
    analysis_type <- "sub_comparator"
  } else {
    analysis_type <- "default"
  }
  
  # 执行Meta分析
  success <- perform_meta_analysis(meta_data, sheet_name, analysis_type)
  
  if (success) {
    cat("成功完成工作表:", sheet_name, "\n")
  } else {
    cat("处理工作表失败:", sheet_name, "\n")
  }
}

cat("所有分析已完成！结果保存在", output_dir, "目录中。\n")
