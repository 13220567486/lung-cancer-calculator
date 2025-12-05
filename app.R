
# lung_cancer_risk_calculator/app.R
# 完整可运行的Shiny应用代码

library(shiny)
library(DT) # 用于美化表格显示（可选）
library(ggplot2) # 用于绘图

# --------------------------------------------
# 1. 用户界面 (UI)
# --------------------------------------------
ui <- fluidPage(
  
  # 应用标题
  titlePanel(title = div(img(src = "https://www.r-project.org/logo/Rlogo.png", height = 50), "肺癌并发症风险计算器 (INSCOC)")),
  
  # 侧边栏布局
  sidebarLayout(
    
    # 侧边栏面板：用于输入参数
    sidebarPanel(
      width = 4,
      h4("步骤 1: 选择预测目标"),
      helpText("请首先选择患者的性别和您想评估的并发症类型。"),
      
      # 性别选择
      selectInput(inputId = "gender",
                  label = "选择性别:",
                  choices = c("男性" = "male", "女性" = "female"),
                  selected = "male"),
      
      # 并发症选择
      selectInput(inputId = "complication",
                  label = "选择并发症:",
                  choices = c("恶液质" = "Cachexia",
                              "肌肉减少症" = "Sarcopenia",
                              "营养不良" = "Malnutrition"),
                  selected = "Cachexia"),
      
      hr(),
      h4("步骤 2: 输入患者指标"),
      helpText("请输入以下5个关键指标的测量值。输入完成后，点击底部的计算按钮。"),
      
      # 动态生成的输入框将显示在这里
      uiOutput(outputId = "dynamic_inputs_ui"),
      
      hr(),
      # 计算按钮
      actionButton(inputId = "calculate_btn",
                   label = strong("开始计算风险"),
                   icon = icon("calculator"),
                   class = "btn-primary btn-block",
                   width = "100%"),
      
      hr(),
      # 脚注
      tags$div(class = "panel panel-default",
               tags$div(class = "panel-body",
                        tags$small(icon("info-circle"), " 说明："),
                        tags$br(),
                        tags$small("1. 本工具预测结果仅供临床医生参考，不能替代专业诊断。"),
                        tags$br(),
                        tags$small(paste0("2. 模型基于INSCOC队列（n=4,226）开发，使用了XGBoost等算法。"))
               )
      )
    ),
    
    # 主面板：用于显示结果
    mainPanel(
      width = 8,
      tabsetPanel(
        type = "tabs",
        
        # 第一个标签页：风险预测结果
        tabPanel(
          title = icon("chart-line") |> tagAppendAttributes(class = "fa-1x"), # 图标
          h3("风险预测结果"),
          br(),
          # 结果输出框
          wellPanel(
            style = "background-color: #f8f9fa; padding: 20px;",
            h4(textOutput(outputId = "result_title")),
            hr(),
            verbatimTextOutput(outputId = "risk_output"),
            br(),
            # 风险等级可视化
            plotOutput(outputId = "risk_gauge", height = "150px")
          ),
          br(),
          h4("输入数据概览"),
          DTOutput(outputId = "input_table")
        ),
      
        # 第二个标签页：关于
        tabPanel(
          title = icon("info-circle") |> tagAppendAttributes(class = "fa-1x"),
          h3("关于此计算器"),
          p("本工具基于INSCOC队列研究数据，采用机器学习模型开发。"),
          p("用于辅助临床评估肺癌患者发生恶液质、肌肉减少症及营养不良的风险。"),
          p("详细信息请参考相关研究论文。")
        )
      )
    )
  ),
  
  # 页脚
  hr(),
  tags$footer(
    align = "center",
    style = "font-size: 0.8em; color: #6c757d;",
    "© 2024 INSCOC研究组 | 工具版本：1.0 | ",
    tags$a(href = "https://github.com/your_username/lung-cancer-risk-calculator", 
           icon("github"), "查看源代码", target = "_blank")
  )
)

# --------------------------------------------
# 2. 服务器逻辑 (Server)
# --------------------------------------------
server <- function(input, output, session) {
  
  # 2.1 定义变量映射列表（必须与RDS文件完全一致）
  feature_map <- list(
    male_Cachexia = c("BMI", "GripStrength", "CRP", "calfCircumference", "BFP"),
    male_Sarcopenia = c("BMI", "GripStrength", "age", "calfCircumference", "BFP"),
    male_Malnutrition = c("GripStrength", "BMI", "ALB", "CRP", "calfCircumference"),
    female_Cachexia = c("BMI", "GripStrength", "CRP", "PM", "BFP"),
    female_Sarcopenia = c("BMI", "GripStrength", "PM", "age", "BFP"),
    female_Malnutrition = c("GripStrength", "CRP", "PM", "BMI", "ALB")
  )
  
  # 用于存储当前输入的变量名（小写，用于匹配输入ID）
  current_features <- reactiveVal()
  
  # 2.2 动态生成输入框 UI
  output$dynamic_inputs_ui <- renderUI({
    req(input$gender, input$complication)
    
    # 生成组合键，例如: "male_Cachexia"
    combo_key <- paste(input$gender, input$complication, sep = "_")
    
    # 从映射列表中获取该模型需要的特征名称
    features <- feature_map[[combo_key]]
    # 存储当前的特征列表（转为小写），供后续预测使用
    current_features(tolower(features))
    
    # 定义每个特征的默认值、最小值、最大值和步长
    defaults <- list(
      "bmi" = c(22, 15, 40, 0.1),
      "gripstrength" = c(28, 5, 60, 0.1),
      "crp" = c(5, 0.1, 200, 0.1),
      "calfcircumference" = c(34, 20, 50, 0.1),
      "bfp" = c(25, 5, 60, 0.1),
      "age" = c(65, 18, 100, 1),
      "alb" = c(40, 20, 60, 0.1),
      "pm" = c(9, 5, 20, 0.1)
    )
    
    # 为每个特征创建一个输入框
    input_tags <- lapply(features, function(f) {
      f_lower <- tolower(f)
      params <- defaults[[f_lower]]
      numericInput(inputId = f_lower,
                   label = tags$span(style = "font-weight:bold;", f), # 粗体显示标签
                   value = params[1],
                   min = params[2],
                   max = params[3],
                   step = params[4],
                   width = "100%")
    })
    
    # 返回所有输入框
    do.call(tagList, input_tags)
  })
  
  # 2.3 加载预测模型（这是您需要替换的核心部分）
  model_functions <- readRDS("Cancer_Complication_Risk_Predictor.rds")
  
  get_prediction_model <- reactive({
    
    # 生成组合键，例如 “male_Cachexia”
    combo_key <- paste(input$gender, input$complication, sep = "_")
    
    # 从列表中取出对应的预测函数
    prediction_function <- model_functions[[combo_key]]
    
    # 返回一个函数，该函数的作用仅仅是“正确地调用”您已有的预测函数
    function(newdata) {
      # 确保依赖包已加载
      if (!require(dplyr, quietly = TRUE)) {
        stop("预测计算需要‘dplyr’包，但加载失败。请确保已安装。")
      }
      
      # 调用您的预测函数，它会返回一个包含多项信息的列表
      pred_result <- prediction_function(newdata)
      
      # >>>>>>>> 【核心修改】从返回的列表中提取“风险概率” <<<<<<<<<
      # 根据诊断，我们需要的是 `risk_probability` 这个元素
      risk_probability <- pred_result$risk_probability
      
      # 返回风险概率（确保是数值）
      return(as.numeric(risk_probability))
    }
  })
  
  # 2.4 响应计算按钮
  observeEvent(input$calculate_btn, {
    req(current_features())
    
    # 2.4.1 收集所有输入值，并构建模型所需的数据框
    input_data <- reactiveValuesToList(input)
    feature_names <- current_features()
    
    # 提取当前模型所需的输入值
    combo_key <- paste(input$gender, input$complication, sep = "_")
    original_feature_names <- feature_map[[combo_key]] 
    data_for_pred <- data.frame(matrix(nrow = 1, ncol = length(original_feature_names)))
    colnames(data_for_pred) <- original_feature_names 
    for (i in seq_along(feature_names)) {
      data_for_pred[1, original_feature_names[i]] <- as.numeric(input_data[[feature_names[i]]])
    }
    
    # 2.4.2 调用模型进行预测
    pred_func <- get_prediction_model()
    risk_probability <- pred_func(data_for_pred)
    
    # 2.4.3 生成结果标题
    output$result_title <- renderText({
      paste0(input$gender, "患者 - ", input$complication, "风险预测")
    })
    
    # 2.4.4 生成详细文本结果
    output$risk_output <- renderPrint({
      cat("===============================================\n")
      cat(sprintf("           %s风险预测报告\n", input$complication))
      cat("===============================================\n")
      cat(sprintf("模型类型： %s - %s\n", input$gender, input$complication))
      cat("-----------------------------------------------\n")
      cat("输入指标：\n")
      for (i in seq_along(feature_names)) {
        orig_name <- feature_map[[paste(input$gender, input$complication, sep = "_")]][i]
        cat(sprintf("  %-20s: %8.2f\n", orig_name, data_for_pred[1, i]))
      }
      cat("-----------------------------------------------\n")
      cat(sprintf("预测风险概率:    %6.1f%%\n", risk_probability * 100))
      cat("-----------------------------------------------\n")
      cat("风险等级: ")
      if (risk_probability < 0.3) {
        cat("[低风险]\n")
      } else if (risk_probability < 0.7) {
        cat("[中风险]\n")
      } else {
        cat("[高风险]\n")
      }
      cat("===============================================\n")
    })
    
    # 2.4.5 生成风险仪表盘图
    output$risk_gauge <- renderPlot({
      # 定义三个风险区间的数据
      df <- data.frame(
        level = c("低", "中", "高"),
        start = c(0, 30, 70),
        end = c(30, 70, 100),
        color = c("#2ecc71", "#f39c12", "#e74c3c") # 绿、橙、红
      )
      
      # 计算当前风险概率对应的百分比
      risk_pct <- risk_probability * 100
      
      ggplot(df) +
        # 1. 绘制三个色块
        geom_rect(aes(xmin = start, xmax = end, ymin = 0, ymax = 1, fill = color), alpha = 0.7) +
        scale_fill_identity() + # 直接使用颜色值
        
        # 2. 【优化点】使用 annotate 添加单一的“指针线”和“指针点”，避免与df数据混淆
        annotate("segment", 
                 x = risk_pct, xend = risk_pct,
                 y = 0, yend = 1.2,
                 color = "black", linewidth = 1.5, linetype = "solid") +
        annotate("point", 
                 x = risk_pct, y = 1.2,
                 size = 5, color = "black") +
        
        # 3. 设置坐标轴和主题
        scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, by = 10)) +
        labs(x = "风险概率 (%)", y = NULL,
             title = paste("当前风险概率:", round(risk_pct, 1), "%")) +
        theme_minimal() +
        theme(
          axis.text.y = element_blank(),
          axis.ticks.y = element_blank(),
          panel.grid.major.y = element_blank(),
          panel.grid.minor.y = element_blank(),
          plot.title = element_text(hjust = 0.5, size = 14, margin = margin(b = 10))
        )
    })
    
    # 2.4.6 生成输入数据表格
    output$input_table <- renderDT({
      display_df <- data.frame(
        `特征指标` = feature_map[[paste(input$gender, input$complication, sep = "_")]],
        `输入值` = unlist(data_for_pred[1, ]),
        `单位/参考` = c("kg/m²", "kg", "mg/L", "cm", "%", "岁", "g/L", "kg")[1:length(feature_names)], # 根据实际情况调整
        check.names = FALSE
      )
      datatable(display_df, 
                rownames = FALSE,
                options = list(dom = 't', pageLength = 5, scrollX = TRUE),
                class = 'cell-border stripe hover') %>%
        formatRound(columns = '输入值', digits = 2)
    })
  }) # observeEvent结束
  
  # 2.5 会话开始时显示提示信息
  showNotification(
    ui = "请选择性别和并发症类型，然后输入指标并点击‘开始计算风险’。",
    duration = 10,
    type = "message",
    id = "startup_msg"
  )
  
} # server函数结束

# --------------------------------------------
# 3. 运行应用
# --------------------------------------------
shinyApp(ui = ui, server = server)