library(shiny)
library(bslib)
library(rhandsontable)


ui <- page_sidebar(
  title = "Fail Safe k and ITTSIM Effect Size Calculator",
  theme = bs_theme(version = 5, 
                   #bootswatch = "darkly"
                   bootswatch = "minty"
                   ),
  sidebar = sidebar("Setup",
    width = 350,
    accordion(
      accordion_panel(
        title = "Load Data",
        fileInput("file_load",
          "Choose data file. Excel or CSV only.",
          accept = c(".csv", ".xlsx", ".xlsx", ".txt")
        ),
        actionButton("load_Tarlow", "Try Example Data",
          icon = icon("chart-line")
        )
      ),
      accordion_panel(
        title = "View Data",
        rHandsontableOutput("data_to_load",
          width = 250
        ),
        actionButton("run_analysis","Calculate...",
                     icon = icon("calculator"),
                     disabled = TRUE,class = "btn-success")
      ),
      accordion_panel(
        title = "Parameters",
        numericInput("dx", "Treatment Effect Size", -1.1),
        numericInput("seed_value", "Monte Carlo Factor (i.e., seed value)",NULL),
        "The Monte Carlo uses pseudorandom values. Setting 
                   a seed value will make the process produce the same 
                   pseudorandom values. Having the same psuedorandom values will make 
                   your exact results repeatable."
      ),
      open = c("Load Data", "View Data")
    ),
  ),
  "Output",
  DTOutput("sim_results_tbl",
           width = "75%"),
  plotOutput("main_fig",
             width = "100%")
  
  # textOutput("test_text")
)

