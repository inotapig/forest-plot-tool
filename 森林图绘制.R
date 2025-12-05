install.packages(c("shiny", "forestploter", "grid", "stringr", "dplyr", "readxl", "DT", "colourpicker"))
library(shiny)
library(forestploter)
library(dplyr)
library(stringr)
library(readxl)
library(DT)
library(colourpicker)
library(grid)


# 1. 核心逻辑函数 (保持不变)


# --- 安全读取列数据的辅助函数 ---
safe_extract <- function(df, col_name) {
  if (is.null(col_name) || col_name == "None" || !col_name %in% names(df)) {
    return(NULL)
  }
  return(df[[col_name]])
}

# --- A. 提取数据组 (N, OR, CI, P) ---
extract_group_data <- function(df_data,
                               group_id, 
                               col_N, col_Percent, 
                               col_OR, 
                               ci_type, 
                               col_CI_str, 
                               col_CI_lo, col_CI_hi, 
                               col_OR_CI_combo,    
                               col_P, col_P_inter,
                               # 自定义列名 (带默认值保护)
                               head_N = "N(%)",
                               head_Est = "OR (95% CI)",
                               head_P = "P value",
                               head_P_int = "P (interaction)",
                               auto_scale_pct = TRUE) { 
  
  n_rows <- nrow(df_data)
  if (n_rows == 0) return(NULL)
  
  if (is.null(head_N) || is.na(head_N) || head_N == "") head_N <- "N(%)"
  if (is.null(head_Est) || is.na(head_Est) || head_Est == "") head_Est <- "OR (95% CI)"
  if (is.null(head_P) || is.na(head_P) || head_P == "") head_P <- "P value"
  if (is.null(head_P_int) || is.na(head_P_int) || head_P_int == "") head_P_int <- "P (interaction)"
  
  plot_df <- data.frame(row.names = 1:n_rows)
  
  # --- 1. 处理 N(%) ---
  val_N <- safe_extract(df_data, col_N)
  val_Pct <- safe_extract(df_data, col_Percent)
  
  if (!is.null(val_N) && !is.null(val_Pct)) {
    Pct_raw <- as.character(val_Pct)
    Pct_clean <- gsub("[^0-9\\.]", "", Pct_raw)
    Pct_num <- suppressWarnings(as.numeric(Pct_clean))
    
    scale_factor <- 1
    if (isTRUE(auto_scale_pct)) {
      valid_nums <- Pct_num[!is.na(Pct_num)]
      if (length(valid_nums) > 0) {
        max_val <- max(valid_nums, na.rm = TRUE)
        if (max_val <= 1.0 && max_val > 0) {
          scale_factor <- 100
        }
      }
    }
    
    Pct_final_num <- Pct_num * scale_factor
    Pct_str <- ifelse(is.na(Pct_final_num), "", sprintf("%.1f%%", Pct_final_num))
    N_str <- as.character(val_N)
    N_str[is.na(N_str)] <- ""
    combo_str <- ifelse(N_str == "", "", 
                        ifelse(Pct_str == "", N_str, paste0(N_str, " (", Pct_str, ")")))
    plot_df[[head_N]] <- combo_str
    
  } else if (!is.null(val_N)) {
    val_N_str <- as.character(val_N)
    val_N_str[is.na(val_N_str)] <- ""
    plot_df[[head_N]] <- val_N_str
  } else {
    plot_df[[head_N]] <- ""
  }
  
  # --- 2. 插入森林图占位列 ---
  forest_col_name <- paste0("FOREST_PLOT_COL_", group_id)
  plot_df[[forest_col_name]] <- paste(rep(" ", 20), collapse = " ")
  
  # --- 3. 处理 OR 和 CI ---
  est <- rep(NA_real_, n_rows)
  low <- rep(NA_real_, n_rows)
  hi  <- rep(NA_real_, n_rows)
  
  val_Combo <- safe_extract(df_data, col_OR_CI_combo)
  val_OR    <- safe_extract(df_data, col_OR)
  
  if (ci_type == "combined" && !is.null(val_Combo)) {
    raw_combo <- as.character(val_Combo)
    extracted <- str_extract_all(raw_combo, "-?\\d+\\.?\\d*")
    for(i in 1:length(extracted)) {
      nums <- as.numeric(extracted[[i]])
      if(length(nums) >= 3) {
        est[i] <- nums[1]; low[i] <- nums[2]; hi[i]  <- nums[3]
      } else if (length(nums) == 2) { 
        low[i] <- nums[1]; hi[i]  <- nums[2]
      }
    }
    plot_df[[head_Est]] <- raw_combo
    
  } else {
    if (!is.null(val_OR)) est <- as.numeric(val_OR)
    val_CI_str <- safe_extract(df_data, col_CI_str)
    val_CI_lo  <- safe_extract(df_data, col_CI_lo)
    val_CI_hi  <- safe_extract(df_data, col_CI_hi)
    
    if (ci_type == "string" && !is.null(val_CI_str)) {
      raw_ci <- as.character(val_CI_str)
      extracted <- str_extract_all(raw_ci, "-?\\d+\\.?\\d*")
      for(i in 1:length(extracted)) {
        nums <- as.numeric(extracted[[i]])
        if(length(nums) >= 2) { low[i] <- min(nums); hi[i]  <- max(nums) }
      }
    } else if (ci_type == "separate" && !is.null(val_CI_lo) && !is.null(val_CI_hi)) {
      low <- as.numeric(val_CI_lo)
      hi  <- as.numeric(val_CI_hi)
    }
    
    txt_est <- ifelse(is.na(est), "", sprintf("%.2f", est))
    txt_low <- ifelse(is.na(low), "", sprintf("%.2f", low))
    txt_hi  <- ifelse(is.na(hi),  "", sprintf("%.2f", hi))
    final_txt <- ifelse(txt_est == "" & txt_low == "", "", 
                        paste0(txt_est, " (", txt_low, " - ", txt_hi, ")"))
    plot_df[[head_Est]] <- final_txt
  }
  
  # --- 4. 处理 P 值 ---
  p_numeric <- rep(NA_real_, n_rows)
  val_P <- safe_extract(df_data, col_P)
  
  if (!is.null(val_P)) {
    raw_p <- as.character(val_P)
    clean_p <- gsub("[<>]", "", raw_p)
    p_numeric <- suppressWarnings(as.numeric(clean_p))
    
    val_str <- sapply(1:length(p_numeric), function(k) {
      if (is.na(p_numeric[k])) return("")
      if (p_numeric[k] < 0.001) return("<0.001")
      return(sprintf("%.3f", p_numeric[k]))
    })
    plot_df[[head_P]] <- val_str
  } else {
    plot_df[[head_P]] <- ""
  }
  
  # --- 5. 处理 交互 P 值 ---
  val_P_int <- safe_extract(df_data, col_P_inter)
  if (!is.null(val_P_int)) {
    plot_df[[head_P_int]] <- as.character(val_P_int)
  }
  
  return(list(
    display = plot_df,
    est = est,
    low = low,
    hi = hi,
    p_val = p_numeric
  ))
}

# --- B. 提取标签列 (Variable + Factor) ---
extract_labels <- function(df_data, col_var, col_factor, indent_subgroup = FALSE) {
  res_df <- data.frame(row.names = 1:nrow(df_data))
  
  val_Var <- safe_extract(df_data, col_var)
  var_vec <- rep("", nrow(df_data))
  
  if (!is.null(val_Var)) {
    raw_var <- as.character(val_Var)
    var_vec[1] <- raw_var[1]
    if (nrow(df_data) > 1) {
      for (i in 2:nrow(df_data)) {
        curr <- raw_var[i]
        prev <- raw_var[i-1]
        if (!is.na(curr) && !is.na(prev) && curr == prev) {
          var_vec[i] <- "" 
        } else {
          var_vec[i] <- ifelse(is.na(curr), "", curr)
        }
      }
    }
    res_df$Variable <- var_vec
  } else {
    res_df$Variable <- "" 
  }
  
  val_Factor <- safe_extract(df_data, col_factor)
  if (!is.null(val_Factor)) {
    sub_vec <- as.character(val_Factor)
    sub_vec[is.na(sub_vec)] <- ""
    if (isTRUE(indent_subgroup)) {
      sub_vec <- paste0("  ", sub_vec)
    }
    res_df$Subgroup <- sub_vec
  } else {
    res_df$Subgroup <- ""
  }
  
  return(res_df)
}



# 2. UI 界面


create_group_ui <- function(i, all_cols) {
  prefix <- paste0("g", i, "_")
  choices <- c("不显示/无" = "None", all_cols)
  
  tabPanel(
    title = paste("第", i, "组"),
    value = i,
    br(),
    
    fluidRow(
      column(4, colourInput(paste0(prefix, "color_sig"), "显著结果颜色 (P<0.05):", value = "#E64B35")),
      column(4, colourInput(paste0(prefix, "color_ns"), "非显著结果颜色:", value = "#4DBBD5")),
      column(4, checkboxInput(paste0(prefix, "use_sig_color"), "启用显著性高亮", value = TRUE))
    ),
    
    hr(),
    h5(strong("列名映射 (Column Mapping):")),
    
    fluidRow(
      column(4, selectInput(paste0(prefix, "sel_N"), "N 列:", choices = choices)),
      column(4, selectInput(paste0(prefix, "sel_Pct"), "% 列:", choices = choices)),
      column(4, checkboxInput(paste0(prefix, "auto_pct"), "自动处理百分比 (小数x100)", value = TRUE))
    ),
    
    radioButtons(paste0(prefix, "ci_mode"), "效应量格式:", 
                 choices = c("合并一列: OR(95%CI)" = "combined",
                             "分开三列: OR, Lower, Upper" = "separate",
                             "两列: OR, CI(文本)" = "string"), inline = TRUE),
    
    conditionalPanel(condition = paste0("input['", prefix, "ci_mode'] == 'combined'"),
                     selectInput(paste0(prefix, "sel_OR_CI_combo"), "OR(95%CI) 列:", choices = choices)),
    conditionalPanel(condition = paste0("input['", prefix, "ci_mode'] != 'combined'"),
                     selectInput(paste0(prefix, "sel_OR"), "OR 列:", choices = choices)),
    conditionalPanel(condition = paste0("input['", prefix, "ci_mode'] == 'string'"),
                     selectInput(paste0(prefix, "sel_CI_str"), "CI 文本列:", choices = choices)),
    conditionalPanel(condition = paste0("input['", prefix, "ci_mode'] == 'separate'"),
                     fluidRow(column(6, selectInput(paste0(prefix, "sel_CI_lo"), "Lower 列:", choices = choices)),
                              column(6, selectInput(paste0(prefix, "sel_CI_hi"), "Upper 列:", choices = choices)))),
    
    fluidRow(
      column(6, selectInput(paste0(prefix, "sel_P"), "P 列 (用于颜色判断):", choices = choices)),
      column(6, selectInput(paste0(prefix, "sel_P_inter"), "交互 P 列:", choices = choices))
    ),
    
    hr(),
    h5(strong("自定义表格列名 (Output Column Headers):")),
    fluidRow(
      column(3, textInput(paste0(prefix, "head_N"), "N(%) 表头:", value = "N(%)")),
      column(3, textInput(paste0(prefix, "head_Est"), "OR 表头:", value = "OR (95% CI)")),
      column(3, textInput(paste0(prefix, "head_P"), "P 表头:", value = "P value")),
      column(3, textInput(paste0(prefix, "head_P_int"), "交互 P 表头:", value = "P (interaction)"))
    )
  )
}

ui <- fluidPage(
  titlePanel("高级森林图生成器 (Advanced Forest Plot)"),
  
  sidebarLayout(
    sidebarPanel(
      width = 4,
      
      # 1. 数据
      h4("1. 数据导入"),
      radioButtons("dataType", NULL, choices = c("上传文件"="upload", "粘贴文本"="paste"), inline = TRUE),
      conditionalPanel(condition = "input.dataType == 'upload'",
                       fileInput("file1", "CSV/Excel文件", accept = c(".csv", ".xlsx", ".xls")),
                       uiOutput("sheet_selector")),
      conditionalPanel(condition = "input.dataType == 'paste'",
                       textAreaInput("paste_area", "粘贴区域", height="150px", placeholder="Variable\tSubgroup\tN\t%..."),
                       radioButtons("sep", "分隔符", choices = c("Tab"="\t", "逗号"=",", "分号" = ";"), inline=T)),
      hr(),
      
      # 2. 标签列
      h4("2. 标签列 (左侧)"),
      uiOutput("var_selector"),      
      uiOutput("factor_selector"), 
      checkboxInput("indent_sub", "缩进 Subgroup 列", value = FALSE),
      
      hr(),
      
      # 3. 组别
      h4("3. 组别设置"),
      numericInput("num_groups", "组别数量:", value = 1, min = 1, max = 5),
      uiOutput("dynamic_tabs_ui"),
      
      hr(),
      
      # 4. 绘图参数
      h4("4. 绘图参数"),
      textInput("xlim_input", "CI 显示范围 (Min, Max):", value = "", placeholder = "例如: 0.1, 5"),
      
      fluidRow(
        column(6, colourInput("row_col", "背景条纹色", value = "#F5F5F5")),
        column(6, sliderInput("opacity", "条纹不透明度", min=0, max=1, value=1))
      ),
      sliderInput("ci_size", "点的大小 (Point Size)", min=1, max=6, value=3, step=0.5),
      
      hr(),
      
      # ========================================================================
      # 5. 导出设置 (新增功能区域)
      # ========================================================================
      h4("5. 导出设置 (Export)"),
      textInput("dl_fname", "文件名 (不含后缀):", value = "ForestPlot_Output"),
      
      fluidRow(
        column(6, selectInput("dl_format", "图片格式:", 
                              choices = c("PNG" = "png", "PDF" = "pdf", "TIFF" = "tiff", "SVG" = "svg", "JPEG" = "jpg"))),
        column(6, numericInput("dl_dpi", "分辨率 (DPI):", value = 300, min = 72, max = 600))
      ),
      
      fluidRow(
        column(6, numericInput("dl_width", "宽度 (inch):", value = 12, min = 4)),
        column(6, numericInput("dl_height", "高度 (inch):", value = 8, min = 4))
      ),
      helpText("提示: PDF和SVG为矢量图，DPI设置无效。"),
      
      downloadButton("downloadPlot", "下载图片", class = "btn-primary btn-block")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("数据预览", DTOutput("raw_data_table")),
        tabPanel("森林图预览", plotOutput("forest_plot", height = "800px"))
      )
    )
  )
)


# 3. Server 逻辑


server <- function(input, output, session) {
  
  # --- 数据读取 ---
  raw_data <- reactive({
    df <- NULL
    if (input$dataType == "upload") {
      req(input$file1)
      ext <- tools::file_ext(input$file1$name)
      if (ext == "csv") {
        tryCatch({ 
          df <- read.csv(input$file1$datapath, header = TRUE, check.names = FALSE) 
        }, error = function(e) NULL)
      } else if (ext %in% c("xlsx", "xls")) {
        req(input$excel_sheet)
        df <- read_excel(input$file1$datapath, sheet = input$excel_sheet)
      }
    } else {
      req(input$paste_area)
      if (input$paste_area != "") {
        tryCatch({
          df <- read.table(text = input$paste_area, sep = input$sep, header = TRUE, 
                           check.names = FALSE, fill = TRUE, stringsAsFactors = FALSE)
        }, error = function(e) NULL)
      }
    }
    
    if (!is.null(df) && ncol(df) > 0) {
      new_names <- paste0("[", 1:ncol(df), "] ", colnames(df))
      colnames(df) <- new_names
    }
    
    return(df)
  })
  
  output$sheet_selector <- renderUI({
    req(input$file1)
    ext <- tools::file_ext(input$file1$name)
    if (ext %in% c("xlsx", "xls")) {
      sheets <- readxl::excel_sheets(input$file1$datapath)
      selectInput("excel_sheet", "选择Sheet:", choices = sheets)
    } else NULL
  })
  
  output$raw_data_table <- renderDT({
    req(raw_data())
    datatable(raw_data(), options = list(scrollX = TRUE))
  })
  
  # --- 标签列选择器 ---
  output$var_selector <- renderUI({
    req(raw_data())
    cols <- colnames(raw_data())
    selectInput("sel_Var", "变量名列 (Variable - 自动隐藏重复):", choices = c("无"="None", cols), selected = cols[1])
  })
  
  output$factor_selector <- renderUI({
    req(raw_data())
    cols <- colnames(raw_data())
    def <- if(length(cols)>1) cols[2] else "None"
    selectInput("sel_Factor", "因子/亚组列 (Subgroup Level):", choices = c("无"="None", cols), selected = def)
  })
  
  output$dynamic_tabs_ui <- renderUI({
    req(raw_data(), input$num_groups)
    cols <- colnames(raw_data())
    my_tabs <- lapply(1:input$num_groups, function(i) create_group_ui(i, cols))
    do.call(tabsetPanel, my_tabs)
  })
  
  # --- 核心数据组装 ---
  plot_data_bundle <- reactive({
    req(raw_data(), input$num_groups)
    df_full <- raw_data()
    req(nrow(df_full) > 0)
    
    label_df <- extract_labels(df_full, input$sel_Var, input$sel_Factor, input$indent_sub)
    
    all_displays <- list()
    all_ests <- list()
    all_lows <- list()
    all_his <- list()
    all_ci_colors <- list()
    
    for (i in 1:input$num_groups) {
      prefix <- paste0("g", i, "_")
      
      res <- extract_group_data(
        df_data = df_full,
        group_id = i, 
        col_N = input[[paste0(prefix, "sel_N")]], 
        col_Percent = input[[paste0(prefix, "sel_Pct")]],
        col_OR = input[[paste0(prefix, "sel_OR")]], 
        ci_type = input[[paste0(prefix, "ci_mode")]],
        col_CI_str = input[[paste0(prefix, "sel_CI_str")]], 
        col_CI_lo = input[[paste0(prefix, "sel_CI_lo")]], 
        col_CI_hi = input[[paste0(prefix, "sel_CI_hi")]],
        col_OR_CI_combo = input[[paste0(prefix, "sel_OR_CI_combo")]],
        col_P = input[[paste0(prefix, "sel_P")]], 
        col_P_inter = input[[paste0(prefix, "sel_P_inter")]],
        head_N = input[[paste0(prefix, "head_N")]],
        head_Est = input[[paste0(prefix, "head_Est")]],
        head_P = input[[paste0(prefix, "head_P")]],
        head_P_int = input[[paste0(prefix, "head_P_int")]],
        auto_scale_pct = input[[paste0(prefix, "auto_pct")]]
      )
      
      if (is.null(res)) next
      
      all_displays[[i]] <- res$display
      all_ests[[i]] <- res$est
      all_lows[[i]] <- res$low
      all_his[[i]] <- res$hi
      
      use_sig <- input[[paste0(prefix, "use_sig_color")]]
      col_sig <- input[[paste0(prefix, "color_sig")]]
      col_ns  <- input[[paste0(prefix, "color_ns")]]
      if (is.null(col_ns)) col_ns <- "#4DBBD5"
      if (is.null(col_sig)) col_sig <- "#E64B35"
      
      if (isTRUE(use_sig) && !is.null(res$p_val)) {
        row_colors <- ifelse(!is.na(res$p_val) & res$p_val < 0.05, col_sig, col_ns)
        row_colors[is.na(row_colors)] <- col_ns
      } else {
        row_colors <- rep(col_ns, nrow(df_full))
      }
      all_ci_colors[[i]] <- row_colors
    }
    
    if (length(all_displays) == 0) return(NULL)
    
    final_df <- cbind(label_df, do.call(cbind, all_displays))
    
    ci_cols_idx <- grep("FOREST_PLOT_COL_", names(final_df))
    if (length(ci_cols_idx) > 0) {
      names(final_df)[ci_cols_idx] <- sapply(1:length(ci_cols_idx), function(k) paste(rep(" ", k), collapse = ""))
    }
    
    nms <- names(final_df)
    seen <- c()
    for (i in seq_along(nms)) {
      orig <- nms[i]
      candidate <- orig
      while (candidate %in% seen) {
        candidate <- paste0(candidate, " ") 
      }
      nms[i] <- candidate
      seen <- c(seen, candidate)
    }
    names(final_df) <- nms
    
    return(list(
      display = final_df,
      est = all_ests,
      low = all_lows,
      hi = all_his,
      ci_cols = ci_cols_idx,
      ci_colors = all_ci_colors
    ))
  })
  
  # --- 绘图函数 ---
  draw_forest <- function() {
    bundle <- plot_data_bundle()
    req(bundle)
    
    custom_xlim <- NULL
    if (input$xlim_input != "") {
      try({
        vals <- as.numeric(unlist(strsplit(input$xlim_input, "[,，]")))
        if (length(vals) == 2) custom_xlim <- vals
      })
    }
    
    if (is.null(custom_xlim)) {
      all_low <- unlist(bundle$low); all_hi <- unlist(bundle$hi)
      if (all(is.na(all_low)) || all(is.na(all_hi))) {
        custom_xlim <- c(0.1, 10) 
      } else {
        x_min <- min(all_low, na.rm = TRUE); x_max <- max(all_hi, na.rm = TRUE)
        if(is.infinite(x_min)) x_min <- 0.1
        if(is.infinite(x_max)) x_max <- 5
        custom_xlim <- c(x_min, x_max)
      }
    }
    
    bg_color <- as.character(scales::alpha(input$row_col, input$opacity))
    
    num_groups <- length(bundle$ci_colors)
    
    if (num_groups == 1) {
      tm <- forest_theme(
        base_size = 12,
        ci_pch = 15,
        ci_col = "#377eb8",
        core = list(bg_params = list(fill = c("white", bg_color)))
      )
    } else {
      unified_colors <- sapply(bundle$ci_colors, function(col_vec) {
        unique_cols <- unique(col_vec[! is.na(col_vec)])
        if(length(unique_cols) > 0) as.character(unique_cols[1]) else "#377eb8"
      })
      unified_colors <- as.character(unified_colors)
      
      tm <- forest_theme(
        base_size = 12,
        ci_pch = 15,
        ci_col = unified_colors, 
        legend_name = "Group",
        legend_value = paste("Group", 1:num_groups),
        core = list(bg_params = list(fill = c("white", bg_color)))
      )
    }
    
    pt_size <- input$ci_size
    if (! is.numeric(pt_size)) pt_size <- 2.5
    
    p <- forest(
      data = bundle$display,
      est = bundle$est,
      lower = bundle$low,
      upper = bundle$hi,
      sizes = pt_size / 5,
      ci_column = bundle$ci_cols,
      ref_line = 1,
      xlim = custom_xlim,
      theme = tm
    )
    
    if (num_groups == 1) {
      ci_col_idx <- bundle$ci_cols[1]
      colors <- as.character(bundle$ci_colors[[1]])
      unique_colors <- unique(colors[!is.na(colors) & colors != ""])
      for (color in unique_colors) {
        rows_with_color <- which(colors == color)
        if (length(rows_with_color) > 0) {
          p <- edit_plot(p, row = rows_with_color, col = ci_col_idx, which = "ci", gp = gpar(col = color, fill = color))
        }
      }
    } else {
      for (g in 1:num_groups) {
        ci_col_idx <- bundle$ci_cols[g]
        colors <- as.character(bundle$ci_colors[[g]])
        unique_colors <- unique(colors[!is.na(colors) & colors != ""])
        for (color in unique_colors) {
          rows_with_color <- which(colors == color)
          if (length(rows_with_color) > 0) {
            p <- edit_plot(p, row = rows_with_color, col = ci_col_idx, which = "ci", gp = gpar(col = color, fill = color))
          }
        }
      }
    }
    return(p)
  }
  
  output$forest_plot <- renderPlot({
    p <- draw_forest()
    plot(p)
  })
  
  # ============================================================================
  # 4. 下载逻辑 (核心修改部分)
  # ============================================================================
  output$downloadPlot <- downloadHandler(
    filename = function() {
      fname <- input$dl_fname
      if(is.null(fname) || fname == "") fname <- "ForestPlot"
      # 组合文件名和后缀
      paste0(fname, ".", input$dl_format)
    },
    content = function(file) {
      p <- draw_forest()
      
      # 获取用户设置
      w <- input$dl_width
      h <- input$dl_height
      res <- input$dl_dpi
      fmt <- input$dl_format
      
      # 根据格式调用不同的设备
      if (fmt == "pdf") {
        pdf(file, width = w, height = h)
      } else if (fmt == "svg") {
        # 如果没有安装 svglite，可以使用 base svg
        if(requireNamespace("svglite", quietly=TRUE)) {
          svglite::svglite(file, width = w, height = h)
        } else {
          svg(file, width = w, height = h)
        }
      } else if (fmt == "png") {
        png(file, width = w, height = h, units = "in", res = res, type = "cairo")
      } else if (fmt == "tiff") {
        tiff(file, width = w, height = h, units = "in", res = res, compression = "lzw")
      } else if (fmt == "jpg") {
        jpeg(file, width = w, height = h, units = "in", res = res, quality = 90)
      }
      
      # 绘制并关闭设备
      plot(p)
      dev.off()
    }
  )
}

shinyApp(ui, server)