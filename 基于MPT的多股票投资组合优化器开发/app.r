# ==============================
# app.R - MPT投资组合优化器 (bslib美化版)
# ==============================

# 1. 加载包
if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  shiny, bslib, bsicons,  # UI框架
  httr, jsonlite,          # HTTP请求
  dplyr, tidyverse, purrr, # 数据处理
  lubridate, zoo,          # 时间序列
  riingo, quadprog,        # 金融计算
  PerformanceAnalytics,    # 投资分析
  ggplot2, ggcorrplot,     # 可视化
  gt, gtExtras,            # 美化表格
  reshape2
)

# 2. 加载工具函数
source("utils.R")

# ==============================
# 3. UI界面 (bslib主题)
# ==============================
ui <- page_navbar(
  title = "MPT投资组合优化器",
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#2c3e50",
    secondary = "#18bc9c",
    success = "#18bc9c",
    "navbar-bg" = "#2c3e50"
  ),
  
  # 侧边栏
  sidebar = sidebar(
    width = 320,
    title = "参数设置",
    
    # 股票输入卡片
    card(
      card_header(
        class = "bg-primary text-white",
        bsicons::bs_icon("graph-up-arrow"), " 股票代码"
      ),
      numericInput("num_stocks", "股票数量:", min = 2, max = 10, value = 2),
      uiOutput("stock_inputs"),
      helpText("A股: 600519 | 美股: AAPL | 港股ADR: TCEHY")
    ),
    
    # 分析参数卡片
    card(
      card_header(
        class = "bg-secondary text-white",
        bsicons::bs_icon("sliders"), " 分析参数"
      ),
      dateRangeInput("date_range", "时间区间:",
                     start = Sys.Date() - 365,
                     end = Sys.Date(),
                     language = "zh-CN"),
      sliderInput("risk_level", "风险偏好系数:", 
                  min = 0, max = 1, value = 0.5, step = 0.1),
      numericInput("target_return", "目标年化收益率:", 
                   min = 0, max = 2, value = 0.2, step = 0.05),
      checkboxInput("short_selling", "允许卖空", value = FALSE)
    ),
    
    # 运行按钮
    actionButton("run_analysis", "运行模型分析", 
                 class = "btn-primary btn-lg w-100 mt-3",
                 icon = icon("play"))
  ),
  
  # ===== 标签页1: 分析概览 =====
  nav_panel(
    title = "分析概览",
    icon = bsicons::bs_icon("clipboard-data"),
    
    layout_columns(
      col_widths = c(12),
      
      # 概览信息卡片
      card(
        card_header(class = "bg-light", "📊 分析概览"),
        card_body(
          uiOutput("summary_cards")
        )
      )
    ),
    
    layout_columns(
      col_widths = c(6, 6),
      
      # 个股表现 (gt表格)
      card(
        card_header(class = "bg-light", "📈 个股表现"),
        card_body(gt_output("stock_performance_gt"))
      ),
      
      # 投资组合权重 (gt表格)
      card(
        card_header(class = "bg-light", "⚖️ 投资组合权重分配"),
        card_body(gt_output("portfolio_weights_gt"))
      )
    ),
    
    # 投资组合对比表
    card(
      card_header(class = "bg-light", "🎯 投资组合策略对比"),
      card_body(gt_output("portfolio_comparison_gt"))
    )
  ),
  
  # ===== 标签页2: 可视化分析 =====
  nav_panel(
    title = "可视化分析",
    icon = bsicons::bs_icon("bar-chart-line"),
    
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("有效前沿曲线"),
        card_body(plotOutput("efficient_frontier_plot", height = "400px"))
      ),
      card(
        card_header("权重分配对比"),
        card_body(plotOutput("weights_plot", height = "400px"))
      )
    ),
    
    card(
      card_header("累计收益率走势"),
      card_body(plotOutput("returns_plot", height = "350px"))
    )
  ),
  
  # ===== 标签页3: 高级图表 =====
  nav_panel(
    title = "高级图表",
    icon = bsicons::bs_icon("graph-up"),
    
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("股票相关性热力图"),
        card_body(plotOutput("correlation_heatmap", height = "400px"))
      ),
      card(
        card_header("收益率分布直方图"),
        card_body(plotOutput("returns_distribution_plot", height = "400px"))
      )
    ),
    
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("夏普比率对比"),
        card_body(plotOutput("sharpe_ratio_plot", height = "350px"))
      ),
      card(
        card_header("卡玛比率对比"),
        card_body(plotOutput("calmar_ratio_plot", height = "350px"))
      )
    )
  ),
  
  # ===== 标签页4: 详细数据 =====
  nav_panel(
    title = "详细数据",
    icon = bsicons::bs_icon("table"),
    
    layout_columns(
      col_widths = c(8, 4),
      card(
        card_header("日收益率数据"),
        card_body(dataTableOutput("returns_data"))
      ),
      card(
        card_header("协方差矩阵"),
        card_body(gt_output("cov_matrix_gt"))
      )
    ),
    
    downloadButton("download_data", "下载分析结果", class = "btn-success mt-3")
  ),
  
  # ===== 标签页5: 使用说明 =====
  nav_panel(
    title = "使用说明",
    icon = bsicons::bs_icon("question-circle"),
    
    layout_columns(
      col_widths = c(4, 4, 4),
      
      # 股票代码说明
      card(
        card_header(
          class = "bg-primary text-white",
          bsicons::bs_icon("tag"), " 股票代码格式"
        ),
        card_body(
          gt_output("help_stock_codes_gt")
        )
      ),
      
      # 参数说明
      card(
        card_header(
          class = "bg-secondary text-white",
          bsicons::bs_icon("gear"), " 参数说明"
        ),
        card_body(
          gt_output("help_params_gt")
        )
      ),
      
      # 组合策略说明
      card(
        card_header(
          class = "bg-success text-white",
          bsicons::bs_icon("pie-chart"), " 组合策略"
        ),
        card_body(
          gt_output("help_strategies_gt")
        )
      )
    ),
    
    # 风险提示
    card(
      card_header(class = "bg-warning", "⚠️ 风险提示"),
      card_body(
        class = "text-muted",
        p("1. 本工具仅供学习研究使用，不构成任何投资建议"),
        p("2. 历史收益不代表未来表现，投资需谨慎"),
        p("3. MPT模型假设收益率服从正态分布，实际市场可能存在偏离")
      )
    )
  )
)

# ==============================
# 4. Server逻辑
# ==============================
server <- function(input, output, session) {
  
  # 动态生成股票输入框
  output$stock_inputs <- renderUI({
    num <- input$num_stocks
    defaults <- c("AAPL", "MSFT", rep("", 8))
    
    lapply(1:num, function(i) {
      textInput(paste0("stock", i), 
                label = paste0("股票 ", i, ":"),
                value = defaults[i],
                placeholder = "如: AAPL 或 600519")
    })
  })
  
  # 获取股票代码
  get_stock_symbols <- reactive({
    num <- input$num_stocks
    symbols <- sapply(1:num, function(i) input[[paste0("stock", i)]])
    symbols <- symbols[nchar(trimws(symbols)) > 0]
    symbols <- trimws(symbols)
    if (length(symbols) < 2) return(NULL)
    symbols
  })
  
  # 存储分析结果
  analysis_results <- reactiveVal(NULL)
  
  # 运行分析
  observeEvent(input$run_analysis, {
    stock_symbols <- get_stock_symbols()
    
    if (is.null(stock_symbols)) {
      showNotification("请至少输入2个有效的股票代码", type = "error")
      return()
    }
    
    progress <- showNotification(
      paste("正在获取", length(stock_symbols), "只股票数据..."),
      type = "message", duration = NULL
    )
    
    tryCatch({
      result <- optimize_portfolio(
        stock_codes = stock_symbols,
        start_date = as.character(input$date_range[1]),
        end_date = as.character(input$date_range[2]),
        tiingo_api_key = tiingo_api_key,
        short_selling = input$short_selling,
        target_return = input$target_return,
        risk_coefficient = input$risk_level
      )
      
      analysis_results(result)
      removeNotification(progress)
      showNotification(
        paste("分析完成！共处理", result$有效交易日数, "个交易日"),
        type = "message", duration = 5
      )
    }, error = function(e) {
      removeNotification(progress)
      showNotification(paste("分析错误:", e$message), type = "error")
    })
  })
  
  # ===== 概览卡片 =====
  output$summary_cards <- renderUI({
    req(analysis_results())
    r <- analysis_results()
    
    best_portfolio <- r$投资组合$最大夏普组合
    
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(
        title = "股票数量",
        value = length(r$股票组合),
        showcase = bsicons::bs_icon("collection"),
        theme = "primary"
      ),
      value_box(
        title = "交易日数",
        value = r$有效交易日数,
        showcase = bsicons::bs_icon("calendar-check"),
        theme = "secondary"
      ),
      value_box(
        title = "最优夏普比率",
        value = round(best_portfolio$夏普比率, 3),
        showcase = bsicons::bs_icon("trophy"),
        theme = "success"
      ),
      value_box(
        title = "最优组合收益",
        value = paste0(round(best_portfolio$组合期望收益率 * 100, 1), "%"),
        showcase = bsicons::bs_icon("graph-up-arrow"),
        theme = "info"
      )
    )
  })
  
  # ===== 个股表现 (gt表格) =====
  output$stock_performance_gt <- render_gt({
    req(analysis_results())
    r <- analysis_results()
    
    data.frame(
      股票代码 = names(r$个股年化收益率),
      年化收益率 = r$个股年化收益率,
      年化波动率 = r$个股年化波动率
    ) %>%
      gt() %>%
      fmt_percent(columns = c(年化收益率, 年化波动率), decimals = 2) %>%
      cols_label(
        股票代码 = "股票",
        年化收益率 = "年化收益",
        年化波动率 = "年化波动"
      ) %>%
      tab_style(
        style = cell_fill(color = "#e8f5e9"),
        locations = cells_body(columns = 年化收益率, rows = 年化收益率 > 0)
      ) %>%
      tab_style(
        style = cell_fill(color = "#ffebee"),
        locations = cells_body(columns = 年化收益率, rows = 年化收益率 < 0)
      ) %>%
      tab_options(
        table.font.size = px(14),
        heading.align = "left"
      )
  })
  
  # ===== 投资组合权重 (gt表格) =====
  output$portfolio_weights_gt <- render_gt({
    req(analysis_results())
    r <- analysis_results()
    
    weights_df <- data.frame(股票代码 = names(r$投资组合[[1]]$权重))
    
    for (name in names(r$投资组合)) {
      weights_df[[name]] <- r$投资组合[[name]]$权重
    }
    
    weights_df %>%
      gt() %>%
      fmt_percent(columns = -股票代码, decimals = 1) %>%
      data_color(
        columns = -股票代码,
        palette = c("#fff3e0", "#ff9800")
      ) %>%
      tab_options(table.font.size = px(13))
  })
  
  # ===== 投资组合策略对比 (gt表格) =====
  output$portfolio_comparison_gt <- render_gt({
    req(analysis_results())
    r <- analysis_results()
    
    comparison_df <- data.frame(
      策略名称 = character(),
      年化收益率 = numeric(),
      年化波动率 = numeric(),
      夏普比率 = numeric(),
      stringsAsFactors = FALSE
    )
    
    for (name in names(r$投资组合)) {
      p <- r$投资组合[[name]]
      comparison_df <- rbind(comparison_df, data.frame(
        策略名称 = name,
        年化收益率 = p$组合期望收益率,
        年化波动率 = p$组合波动率,
        夏普比率 = p$夏普比率
      ))
    }
    
    comparison_df %>%
      gt() %>%
      fmt_percent(columns = c(年化收益率, 年化波动率), decimals = 2) %>%
      fmt_number(columns = 夏普比率, decimals = 3) %>%
      cols_label(
        策略名称 = "投资策略",
        年化收益率 = "预期收益",
        年化波动率 = "风险(波动率)",
        夏普比率 = "夏普比率"
      ) %>%
      tab_style(
        style = list(cell_fill(color = "#e3f2fd"), cell_text(weight = "bold")),
        locations = cells_body(rows = 夏普比率 == max(夏普比率))
      ) %>%
      tab_spanner(label = "风险收益指标", columns = c(年化收益率, 年化波动率, 夏普比率)) %>%
      tab_options(table.font.size = px(14))
  })
  
  # ===== 协方差矩阵 (gt表格) =====
  output$cov_matrix_gt <- render_gt({
    req(analysis_results())
    r <- analysis_results()
    
    cov_df <- as.data.frame(r$年化协方差矩阵)
    cov_df <- round(cov_df, 5)
    cov_df$股票 <- rownames(cov_df)
    cov_df <- cov_df %>% select(股票, everything())
    
    cov_df %>%
      gt() %>%
      data_color(
        columns = -股票,
        palette = c("#e3f2fd", "#1565c0")
      ) %>%
      tab_options(table.font.size = px(12))
  })
  
  # ===== 使用说明表格 =====
  output$help_stock_codes_gt <- render_gt({
    data.frame(
      市场 = c("A股", "美股", "港股ADR"),
      格式 = c("6位数字", "英文字母", "英文字母"),
      示例 = c("600519, 000858", "AAPL, MSFT", "TCEHY, BABA")
    ) %>%
      gt() %>%
      tab_options(table.font.size = px(13)) %>%
      cols_align(align = "center")
  })
  
  output$help_params_gt <- render_gt({
    data.frame(
      参数 = c("风险偏好系数", "目标年化收益率", "允许卖空"),
      说明 = c("0(保守)~1(激进)", "期望的年化回报率", "是否允许负权重")
    ) %>%
      gt() %>%
      tab_options(table.font.size = px(13))
  })
  
  output$help_strategies_gt <- render_gt({
    data.frame(
      策略 = c("最小方差", "最大夏普", "等权重", "风险调整"),
      特点 = c("风险最低", "收益风险比最优", "简单均衡", "个性化定制")
    ) %>%
      gt() %>%
      tab_options(table.font.size = px(13))
  })
  
  # ===== 可视化图表 =====
  
  # 有效前沿图
  output$efficient_frontier_plot <- renderPlot({
    req(analysis_results())
    r <- analysis_results()
    
    p <- ggplot(r$有效前沿, aes(x = 最小波动率 * 100, y = 目标收益率 * 100)) +
      geom_line(color = "#2c3e50", size = 1.2) +
      labs(title = "有效前沿与投资组合", x = "年化波动率 (%)", y = "年化收益率 (%)") +
      theme_minimal(base_size = 14)
    
    portfolio_points <- data.frame()
    for (name in names(r$投资组合)) {
      port <- r$投资组合[[name]]
      if (!is.null(port$组合期望收益率)) {
        portfolio_points <- rbind(portfolio_points, data.frame(
          波动率 = port$组合波动率 * 100,
          收益率 = port$组合期望收益率 * 100,
          类型 = name
        ))
      }
    }
    
    if (nrow(portfolio_points) > 0) {
      p <- p + 
        geom_point(data = portfolio_points, aes(x = 波动率, y = 收益率, color = 类型), size = 4) +
        geom_text(data = portfolio_points, aes(x = 波动率, y = 收益率, label = 类型), 
                  vjust = -1, size = 3.5) +
        scale_color_brewer(palette = "Set1")
    }
    p
  })
  
  # 权重分配图
  output$weights_plot <- renderPlot({
    req(analysis_results())
    r <- analysis_results()
    
    weights_df <- data.frame()
    for (name in names(r$投资组合)) {
      port <- r$投资组合[[name]]
      weights_df <- rbind(weights_df, data.frame(
        股票代码 = names(port$权重),
        权重 = port$权重 * 100,
        组合类型 = name
      ))
    }
    
    ggplot(weights_df, aes(x = 股票代码, y = 权重, fill = 组合类型)) +
      geom_bar(stat = "identity", position = "dodge") +
      geom_text(aes(label = sprintf("%.1f%%", 权重)),
                position = position_dodge(width = 0.9), vjust = -0.3, size = 3) +
      labs(title = "不同组合策略的权重分配", x = "股票代码", y = "权重 (%)", fill = "组合类型") +
      theme_minimal(base_size = 14) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
      scale_fill_brewer(palette = "Set2") +
      ylim(0, max(weights_df$权重) * 1.2)
  })
  
  # 累计收益率走势图
  output$returns_plot <- renderPlot({
    req(analysis_results())
    r <- analysis_results()
    
    returns_long <- r$日收益率数据 %>%
      pivot_longer(-date, names_to = "stock", values_to = "return") %>%
      group_by(stock) %>%
      mutate(cum_return = cumsum(return))
    
    ggplot(returns_long, aes(x = date, y = cum_return, color = stock)) +
      geom_line(size = 1) +
      labs(title = "累计收益率走势", x = "日期", y = "累计收益率", color = "股票代码") +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom")
  })
  
  # 相关性热力图
  output$correlation_heatmap <- renderPlot({
    req(analysis_results())
    r <- analysis_results()
    
    returns <- r$日收益率数据 %>% select(-date)
    cor_matrix <- cor(returns, use = "complete.obs")
    
    ggcorrplot(cor_matrix, method = "circle", type = "lower", lab = TRUE, lab_size = 4,
               colors = c("#6D9EC1", "white", "#E46726"),
               title = "股票收益率相关性") +
      theme(plot.title = element_text(hjust = 0.5, size = 16))
  })
  
  # 收益率分布图
  output$returns_distribution_plot <- renderPlot({
    req(analysis_results())
    r <- analysis_results()
    
    returns_data <- r$日收益率数据 %>%
      pivot_longer(-date, names_to = "stock", values_to = "return") %>%
      mutate(return_pct = return * 100)
    
    ggplot(returns_data, aes(x = return_pct, fill = stock)) +
      geom_histogram(aes(y = ..density..), alpha = 0.6, bins = 30, position = "identity") +
      geom_vline(xintercept = 0, linetype = "dashed", color = "red", alpha = 0.5) +
      facet_wrap(~stock, scales = "free") +
      labs(title = "日收益率分布", x = "日收益率 (%)", y = "频率密度") +
      theme_minimal(base_size = 12) +
      theme(legend.position = "none") +
      scale_fill_brewer(palette = "Set1")
  })
  
  # 夏普比率图
  output$sharpe_ratio_plot <- renderPlot({
    req(analysis_results())
    r <- analysis_results()
    
    sharpe_data <- calculate_sharpe_ratios(r$日收益率数据)
    
    portfolio_sharpe <- data.frame()
    for(name in names(r$投资组合)) {
      p <- r$投资组合[[name]]
      if(!is.null(p$夏普比率)) {
        portfolio_sharpe <- rbind(portfolio_sharpe, data.frame(
          名称 = name, 夏普比率 = p$夏普比率, 类型 = "投资组合"
        ))
      }
    }
    
    all_sharpe <- rbind(
      data.frame(名称 = sharpe_data$股票代码, 夏普比率 = sharpe_data$夏普比率, 类型 = "个股"),
      portfolio_sharpe
    ) %>% arrange(desc(夏普比率))
    
    ggplot(all_sharpe, aes(x = reorder(名称, 夏普比率), y = 夏普比率, fill = 类型)) +
      geom_bar(stat = "identity", width = 0.7) +
      geom_hline(yintercept = c(0, 1, 2), linetype = c("solid", "dashed", "dashed"),
                 color = c("black", "green", "blue"), alpha = 0.5) +
      geom_text(aes(label = sprintf("%.2f", 夏普比率)), vjust = -0.5, size = 3.5) +
      labs(title = "夏普比率对比", subtitle = "> 1为良好, > 2为优秀",
           x = "", y = "夏普比率", fill = "类型") +
      theme_minimal(base_size = 14) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
      scale_fill_manual(values = c("个股" = "#1f77b4", "投资组合" = "#ff7f0e"))
  })
  
  # 卡玛比率图
  output$calmar_ratio_plot <- renderPlot({
    req(analysis_results())
    r <- analysis_results()
    
    calmar_data <- calculate_calmar_ratios(r$日收益率数据)
    
    portfolio_calmar <- data.frame()
    for(name in names(r$投资组合)) {
      p <- r$投资组合[[name]]
      if(!is.null(p$权重)) {
        info <- calculate_portfolio_calmar(p$权重, r$日收益率数据)
        portfolio_calmar <- rbind(portfolio_calmar, data.frame(
          名称 = name, 卡玛比率 = info$卡玛比率, 类型 = "投资组合"
        ))
      }
    }
    
    all_calmar <- rbind(
      data.frame(名称 = calmar_data$股票代码, 卡玛比率 = calmar_data$卡玛比率, 类型 = "个股"),
      portfolio_calmar
    ) %>% arrange(desc(卡玛比率))
    
    ggplot(all_calmar, aes(x = reorder(名称, 卡玛比率), y = 卡玛比率, fill = 类型)) +
      geom_bar(stat = "identity", width = 0.7) +
      geom_hline(yintercept = c(0, 1, 3), linetype = c("solid", "dashed", "dashed"),
                 color = c("black", "green", "blue"), alpha = 0.5) +
      geom_text(aes(label = sprintf("%.2f", 卡玛比率)), vjust = -0.5, size = 3.5) +
      labs(title = "卡玛比率对比", subtitle = "= 年化收益率 / 最大回撤",
           x = "", y = "卡玛比率", fill = "类型") +
      theme_minimal(base_size = 14) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
      scale_fill_manual(values = c("个股" = "#1f77b4", "投资组合" = "#ff7f0e"))
  })
  
  # 日收益率数据表
  output$returns_data <- renderDataTable({
    req(analysis_results())
    analysis_results()$日收益率数据
  }, options = list(pageLength = 10, scrollX = TRUE))
  
  # 下载数据
  output$download_data <- downloadHandler(
    filename = function() {
      req(analysis_results())
      paste0("MPT分析结果_", Sys.Date(), ".zip")
    },
    content = function(file) {
      req(analysis_results())
      r <- analysis_results()
      temp_dir <- tempdir()
      
      write.csv(r$日收益率数据, file.path(temp_dir, "日收益率数据.csv"), row.names = FALSE)
      write.csv(r$有效前沿, file.path(temp_dir, "有效前沿.csv"), row.names = FALSE)
      write.csv(r$年化协方差矩阵, file.path(temp_dir, "协方差矩阵.csv"), row.names = TRUE)
      
      zip_files <- list.files(temp_dir, pattern = "\\.csv$", full.names = TRUE)
      zip(file, zip_files, flags = "-j")
    }
  )
}

# ==============================
# 5. 运行应用
# ==============================
shinyApp(ui, server)
