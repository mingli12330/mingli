
## ====================================================================
## 肝纤维化风险预测工具 (Advanced Fibrosis / Cirrhosis Risk Prediction)
## 基于最佳机器学习模型自动生成 | 请在本文件所在目录下运行
## ====================================================================
library(shiny)
library(recipes)
library(caret)
library(dplyr)

meta        <- readRDS("app_meta.rds")
best_model  <- readRDS("best_model_object.rds")
ml_recipe   <- readRDS("ml_recipe_prepped.rds")

num_inputs <- meta$num_inputs
cat_inputs <- meta$cat_inputs
cat_levels <- meta$cat_levels
defaults   <- meta$defaults
all_pred   <- meta$all_predictors
sel_cols   <- meta$sel_cols

ui <- fluidPage(
  titlePanel("肝纤维化风险预测工具 (Advanced Fibrosis / Cirrhosis Risk Prediction)"),
  sidebarLayout(
    sidebarPanel(
      h4("请输入临床指标（仅展示LASSO筛选出的关键变量）："),
      lapply(num_inputs, function(v) {
        numericInput(inputId = v, label = v, value = round(defaults[[v]], 2))
      }),
      lapply(cat_inputs, function(v) {
        selectInput(inputId = v, label = v, choices = cat_levels[[v]],
                    selected = defaults[[v]])
      }),
      actionButton("predict_btn", "开始预测", class = "btn-primary")
    ),
    mainPanel(
      h4("预测结果："),
      verbatimTextOutput("risk_text"),
      br(),
      p(paste("当前使用模型：", meta$best_model_name))
    )
  )
)

server <- function(input, output, session) {
  observeEvent(input$predict_btn, {
    newdata <- as.data.frame(t(sapply(all_pred, function(v) NA)), stringsAsFactors = FALSE)
    names(newdata) <- all_pred
    for (v in names(defaults)) newdata[[v]] <- defaults[[v]]
    for (v in num_inputs) newdata[[v]] <- as.numeric(input[[v]])
    for (v in cat_inputs) newdata[[v]] <- input[[v]]

    for (v in names(newdata)) {
      if (v %in% names(cat_levels) && !is.null(cat_levels[[v]])) {
        newdata[[v]] <- factor(as.character(newdata[[v]]), levels = cat_levels[[v]])
      } else {
        newdata[[v]] <- as.numeric(newdata[[v]])
      }
    }

    baked_new <- bake(ml_recipe, new_data = newdata)
    baked_new <- baked_new[, intersect(sel_cols, names(baked_new)), drop = FALSE]

    prob <- tryCatch(
      predict(best_model, newdata = baked_new, type = "prob")[, "Early"],
      error = function(e) NA
    )

    output$risk_text <- renderText({
      if (is.na(prob)) {
        "预测失败，请检查输入。"
      } else {
        paste0(
          "Early Fibrosis (Absence/Early) 预测概率：", sprintf("%.1f%%", prob * 100), "\n",
          "风险分层：", ifelse(prob >= 0.5, "低风险 - 早期肝纤维化可能性大 (Low risk of advanced fibrosis)",
                                "高风险 - 晚期肝纤维化/肝硬化可能性大 (High risk of advanced fibrosis)")
        )
      }
    })
  })
}

shinyApp(ui = ui, server = server)

