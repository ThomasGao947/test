library(shiny)
library(DT)
library(dplyr)
library(tibble)

# -----------------------------
# 说明（助教注释）
# 本文件把原来可以由用户自定义的变量、函数名、UI 元素 ID 全部替换为中文名称（便于辨识
# 哪些是 Shiny 框架自带的，哪些是可随意命名的）。
# 保持 Shiny、DT、dplyr 等框架关键函数不变，功能逻辑与原程序一致。
# 如果要把中文改回英文，直接按对应名称替换即可。
# -----------------------------

# 可调参数（演示用）
最大行数演示 <- 2e5
每页行数   <- 50

# UI：页面头部样式 + 右上固定按钮区域 + 主内容输出
ui <- fluidPage(
  tags$head(
    tags$style(HTML(
      "#右上按钮 {\n  position: fixed;\n  top: 80px;\n  right: 20px;\n  z-index: 9999;\n}\n\n#右上按钮 .btn {\n  background-image:\n    linear-gradient(to bottom, rgba(255,255,255,0.75), rgba(255,255,255,0.0)),\n    linear-gradient(to bottom, #9dd7ff, #1f78d1);\n  color: #ffffff;\n  font-weight: 600;\n  padding: 10px 22px;\n  border-radius: 14px;\n  border: 1px solid #0f5fae;\n  box-shadow: 0 6px 14px rgba(31,120,209,0.25), inset 0 1px 0 rgba(255,255,255,0.25);\n  text-shadow: 0 1px 1px rgba(0,0,0,0.25);\n  font-size: 14px;\n  line-height: 1;\n  transition: transform 0.08s ease, box-shadow 0.12s ease, filter 0.12s ease;\n  -webkit-font-smoothing: antialiased;\n  cursor: pointer;\n}\n\n#右上按钮 .btn:hover {\n  transform: translateY(-2px);\n  box-shadow: 0 10px 18px rgba(31,120,209,0.20);\n  filter: brightness(1.04);\n  background-image: linear-gradient(to bottom, rgba(255,255,255,0.85), rgba(255,255,255,0.0)), linear-gradient(to bottom, #bfe8ff, #2a88e0);\n}\n\n#右上按钮 .btn:active {\n  transform: translateY(0px);\n  box-shadow: 0 4px 8px rgba(0,0,0,0.18);\n  background-image: linear-gradient(to bottom, rgba(255,255,255,0.35), rgba(255,255,255,0.0)), linear-gradient(to bottom, #7fc6ff, #1760b8);\n}\n\n#右上按钮 .btn[disabled] {\n  opacity: 0.6;\n  cursor: not-allowed;\n  filter: grayscale(0.05) opacity(0.85);\n}\n"
    ))
  ),
  titlePanel("多步骤 Shiny SQL 示例（简洁版：适合新手改）"),
  div(id = "右上按钮", uiOutput("右上按钮")),
  hr(),
  uiOutput("主界面")
)

# -----------------------------
# 工具函数（助教注释）
# 这些函数抽象了验证、取得演示数据、合并、更新等逻辑。生产环境可替换为真实 SQL / DBI 调用。
# -----------------------------

校验_年_月 <- function(年, 月) {
  if (is.null(年) || is.null(月) || is.na(年) || is.na(月)) {
    return(list(ok = FALSE, msg = "年份/月份不能为空。"))
  }
  if (年 < 1900 || 年 > 2100) {
    return(list(ok = FALSE, msg = "年份必须在 1900 到 2100 之间。"))
  }
  if (月 < 1 || 月 > 12) {
    return(list(ok = FALSE, msg = "月份必须在 1 到 12 之间。"))
  }
  list(ok = TRUE, msg = "OK")
}

取得_tb1_演示 <- function(年, 月, 行数 = 最大行数演示) {
  set.seed(年 * 100 + 月)
  tibble(
    x     = 1:行数,
    y     = rnorm(行数),
    z     = paste0("row_", 1:行数),
    jahr  = 年,
    monat = 月
  )
}

取得_tb2_演示 <- function(tb1_df) {
  set.seed(999)
  n_rows2 <- as.integer(nrow(tb1_df) * 0.7)
  tibble(
    x = sample(tb1_df$x, n_rows2, replace = FALSE),
    w = runif(n_rows2),
    u = sample(LETTERS, n_rows2, replace = TRUE)
  )
}

执行_join <- function(tb1_df, tb2_df) {
  tb1_df %>% left_join(tb2_df, by = "x")
}

执行_update_演示 <- function(合并_df, 模式 = c("prod", "test")) {
  模式 <- match.arg(模式)
  list(ok = TRUE, rows = nrow(合并_df), msg = paste0("（演示）", 模式, " 模拟 UPDATE 成功"))
}

# -----------------------------
# 每一步的界面函数（助教注释）
# 将主界面拆成函数让程序结构一目了然，便于新手修改。
# -----------------------------

界面_步骤1 <- function() {
  tagList(
    h3("欢迎使用本 Shiny 应用"),
    p("本程序将引导你完成以下步骤："),
    tags$ol(
      tags$li("输入 年 + 月"),
      tags$li("运行第一条 SQL 得到 TB1 并显示"),
      tags$li("运行第二条 SQL 得到 TB2，做 LEFT JOIN 并显示"),
      tags$li("确认后执行 UPDATE")
    ),
    br(),
    strong("如果要继续，请点击右上角“OK，继续”。不继续可直接关闭窗口。")
  )
}

界面_步骤2 <- function() {
  tagList(
    h3("步骤 2：请输入查询的年份和月份"),
    p("输入后点击右上角“下一步：运行 SQL 查询”。"),
    numericInput("输入_年份",  "年份（4 位，例如 2025）", value = 2025, min = 1900, max = 2100, step = 1),
    numericInput("输入_月份", "月份（1-12）",           value = 1,    min = 1,    max = 12,   step = 1)
  )
}

界面_步骤3 <- function() {
  tagList(
    h3("步骤 3：第一条 SQL 查询结果（TB1）"),
    p("DT 表格支持翻页/排序。你这个场景≤10万行通常没问题。"),
    DTOutput("主表格"),
    br(),
    p("继续请点击右上角“合并显示”。")
  )
}

界面_步骤4 <- function() {
  tagList(
    h3("步骤 4：合并结果（TB1 LEFT JOIN TB2）"),
    DTOutput("主表格"),
    br(),
    p("确认后点击右上角“保存和更新”。")
  )
}

界面_步骤5 <- function() {
  tagList(
    h3("步骤 5：更新结果"),
    verbatimTextOutput("更新信息"),
    br(),
    p("你可以关闭窗口，或重新运行应用。")
  )
}

# -----------------------------
# Server：状态机 + 事件（助教注释）
# 使用 reactiveValues 把所有状态集中管理，避免多个 reactiveVal 分散。
# -----------------------------

server <- function(input, output, session) {
  状态 <- reactiveValues(
    步骤         = 1,
    弹窗活跃     = FALSE,
    表1          = NULL,
    表2          = NULL,
    合并结果     = NULL,
    更新信息文本 = ""
  )
  
  output$右上按钮 <- renderUI({
    if (isTRUE(状态$弹窗活跃)) return(NULL)
    switch(
      as.character(状态$步骤),
      "1" = actionButton("按钮_开始", "OK，继续"),
      "2" = actionButton("按钮_下一步",  "下一步：运行 SQL 查询"),
      "3" = actionButton("按钮_合并",  "合并显示（TB1 LEFT JOIN TB2）"),
      "4" = actionButton("按钮_保存",  "保存和更新（执行 UPDATE）"),
      NULL
    )
  })
  
  output$主界面 <- renderUI({
    switch(
      as.character(状态$步骤),
      "1" = 界面_步骤1(),
      "2" = 界面_步骤2(),
      "3" = 界面_步骤3(),
      "4" = 界面_步骤4(),
      "5" = 界面_步骤5()
    )
  })
  
  output$主表格 <- DT::renderDT({
    req(状态$步骤 %in% c(3, 4))
    data_to_show <- if (状态$步骤 == 3) 状态$表1 else 状态$合并结果
    req(!is.null(data_to_show))
    datatable(
      data_to_show,
      rownames = FALSE,
      options = list(
        pageLength  = 每页行数,
        lengthMenu  = c(10, 25, 50, 100, 500),
        deferRender = TRUE,
        scrollX     = TRUE
      )
    )
  }, server = TRUE)
  
  output$更新信息 <- renderText(状态$更新信息文本)
  
  observeEvent(input$按钮_开始, {
    状态$步骤 <- 2
  })
  
  observeEvent(input$按钮_下一步, {
    v <- 校验_年_月(input$输入_年份, input$输入_月份)
    if (!isTRUE(v$ok)) {
      showNotification(paste0("时间输入有误：", v$msg), type = "error")
      return(NULL)
    }
    状态$表1 <- 取得_tb1_演示(input$输入_年份, input$输入_月份)
    状态$表2    <- NULL
    状态$合并结果 <- NULL
    状态$更新信息文本 <- ""
    状态$步骤 <- 3
  })
  
  observeEvent(input$按钮_合并, {
    req(!is.null(状态$表1))
    状态$表2 <- 取得_tb2_演示(状态$表1)
    状态$合并结果 <- 执行_join(状态$表1, 状态$表2)
    状态$步骤 <- 4
  })
  
  observeEvent(input$按钮_保存, {
    req(!is.null(状态$合并结果))
    状态$弹窗活跃 <- TRUE
    showModal(
      modalDialog(
        title = "确认保存和更新",
        "将基于当前合并结果执行 SQL UPDATE 操作。请选择：",
        footer = tagList(
          actionButton("按钮_取消弹窗", "取消"),
          actionButton("按钮_测试保存",    "在测试环境运行"),
          actionButton("按钮_确认保存", "确定执行 UPDATE")
        )
      )
    )
  })
  
  observeEvent(input$按钮_取消弹窗, {
    removeModal()
    状态$弹窗活跃 <- FALSE
  })
  
  observeEvent(input$按钮_确认保存, {
    removeModal()
    状态$弹窗活跃 <- FALSE
    req(!is.null(状态$合并结果))
    result <- 执行_update_演示(状态$合并结果, 模式 = "prod")
    if (isTRUE(result$ok)) {
      状态$更新信息文本 <- paste0("【正式环境】更新成功！受影响行数：", result$rows, "\n", result$msg)
      showNotification("【正式环境】更新成功", type = "message")
    } else {
      状态$更新信息文本 <- paste0("【正式环境】更新失败：", result$msg)
      showNotification("【正式环境】更新失败", type = "error")
    }
    状态$步骤 <- 5
  })
  
  observeEvent(input$按钮_测试保存, {
    removeModal()
    状态$弹窗活跃 <- FALSE
    req(!is.null(状态$合并結果))
    # 注意：此处演示与正式相同，日后可改为连接测试库
    result <- 执行_update_演示(状态$合并結果, 模式 = "test")
    if (isTRUE(result$ok)) {
      状态$更新信息文本 <- paste0("【测试环境】更新成功！受影响行数：", result$rows, "\n", result$msg)
      showNotification("【测试环境】更新成功", type = "message")
    } else {
      状态$更新信息文本 <- paste0("【测试环境】更新失败：", result$msg)
      showNotification("【测试环境】更新失败", type = "error")
    }
    状态$步骤 <- 5
  })
}

shinyApp(ui = ui, server = server)
