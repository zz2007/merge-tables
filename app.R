library(shiny)
library(shinydashboard)
library(readr)
library(dplyr)
library(readxl)
library(shinyFiles)
# library(reactable)

# 提高上传文件大小上限（默认 5MB）
options(shiny.maxRequestSize = 100 * 1024^2)

ui <- dashboardPage(
  dashboardHeader(disable = TRUE),
  dashboardSidebar(disable = TRUE),
  dashboardBody(
    box(
      width = 3,
      status = "primary",
      
      fileInput("Btn_GetFile", label = "需要合并的文件(>=2)：",
                multiple = TRUE, accept = c(".csv", ".tsv", ".xlsx")),
      
      tableOutput("t_files"),
      
      radioButtons("suffix", "文件类型：", choices = c("xlsx", "csv", "tsv"),
                   selected = "xlsx", inline = TRUE),
      
      radioButtons("method", "连接方式：", 
                   choices = c("full join", "inner join", "left join", "right join"),
                   selected = "full join", inline = TRUE),
      
      # uiOutput("inputbox"),
      
      actionButton("submit", "提交")
      
      
      
    ),
    box(width = 9, 
        uiOutput("outputbox")),
    box(width = 9,
        actionButton("checkdata", "检查数据"),
        uiOutput("checkedbox")),
    box(width = 3,
        status = "warning",
        downloadButton("download", "下载联合表格"),
        icon = icon("download")
    )
  ))

server <- function(input, output, session) {
  
  # input ====
  
  files <- reactive({ 
    input$Btn_GetFile
    })
  
  output$t_files <- renderTable({
    files()[, 1:2]
  })
  
  datas <- eventReactive(input$submit, {
    
    if(isTruthy(files())){
      lapply(1:nrow(files()), function(i){ 
        if(input$suffix == "xlsx"){
          read_excel(files()$datapath[[i]], 1)
        } else if(input$suffix == "csv") {
          read_csv(files()$datapath[[i]])
        } else {
          read_tsv(files()$datapath[[i]])
        }
        
      })
    }
    
  })
  
  output$outputbox <- renderUI({
    lapply(1:length(datas()), function(i){
      data <- datas()[[i]]
      box(width = 6,
          status = "success",
          h3(files()$name[i]),
          checkboxGroupInput(paste0("cols", i), "需要的列：",
                             choices = colnames(data), selected = colnames(data),
                             inline = TRUE),
          radioButtons(paste0("key", i), "连接所用的key列：",
                       choices = colnames(data), selected = colnames(data)[1],
                       inline = TRUE),
          tableOutput(paste0("table", i))
      )
    })
  })
  
  observe({
    lapply(1:length(datas()), function(i){
      output[[paste0("table", i)]] <- renderTable({ head(datas()[[i]]) })
    })
  })
  
  
  checked_datas <- eventReactive(input$checkdata, {
    if(isTruthy(files())){
      lapply(1:nrow(files()), function(i){ 
        df <- datas()[[i]][, input[[paste0("cols", i)]]]
        colnames(df)[colnames(df) == input[[paste0("key", i)]]] <- "key"
        df
      })
    }
  })
  
  observeEvent(input$checkdata, {
    output$checkedbox <- renderUI({
      lapply(1:length(datas()), function(i){
        data <- datas()[[i]]
        box(width = 6,
            status = "primary",
            h3(files()$name[i]),
            tableOutput(paste0("checked_table", i)),
            uiOutput(paste0("warnings", i))
        )
      })
    })
  })
  
  observe({
    lapply(1:length(datas()), function(i){
      output[[paste0("checked_table", i)]] <- renderTable({ head(checked_datas()[[i]]) })
      col_key <- checked_datas()[[i]]$key
      text_warnings <- ""
      if(sum(is.na(col_key)) > 0){
        text_warnings <- paste(text_warnings, "有空值！")
      }
      if(sum(duplicated(col_key)) > 0){
        text_warnings <- paste(text_warnings, "重复值：", paste(col_key[duplicated(col_key)], collapse = "、"))
      }
      output[[paste0("warnings", i)]] <- renderUI({p(text_warnings, style = "color: red;")})
    })
  })
  
  
  output$download <- downloadHandler(
    filename = "joined_table.csv",
    content = function(path) {
      df1 <- datas()[[1]][, input$cols1]
      colnames(df1)[colnames(df1) == input$key1] <- "key"
      df1 <- df1[!is.na(df1$key), ]
      for(i in 2:length(datas())) { 
        key_col <- input[[paste0("key", i)]]
        df2 <- datas()[[i]][, input[[paste0("cols", i)]]]
        colnames(df2)[colnames(df2) == key_col] <- "key"
        df2 <- df2[!is.na(df2$key), ]
        if(input$method == "full join"){
          df1 <- full_join(df1, df2, by = c("key"))
        } else if(input$method == "inner join") {
          df1 <- inner_join(df1, df2, by = c("key"))
        } else if(input$method == "left join") {
          df1 <- left_join(df1, df2, by = c("key"))
        } else {
          df1 <- right_join(df1, df2, by = c("key"))
        }
        
        
      }
      print(dim(df1))
      # 写带 UTF-8 BOM 的 CSV，避免 Excel 打开中文乱码
      readr::write_excel_csv(df1, path)
    }
  )
  
}

shinyApp(ui = ui, server = server)
