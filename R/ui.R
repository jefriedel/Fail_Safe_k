library(shiny)
library(bslib)
library(rhandsontable)


ui <- page_sidebar(
  title = HTML("<span>Fail-Safe <i>k</i> and ITTSIM Effect Size Calculator</span>"),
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
        actionButton("run_analysis","Calculate...",
                     icon = icon("calculator"),
                     disabled = TRUE,class = "btn-success"),
        rHandsontableOutput("data_to_load",
          width = 250
        )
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
  accordion(
    accordion_panel(
      title = HTML("Typical Fail-Safe <i>k</i>"),
      DTOutput("app_results_tbl",
               width = "75%"),
      htmlOutput("app_interpretation")
      ),
    accordion_panel(
      title = HTML("Fail-Safe <i>k</i> based on text description"),
      DTOutput("text_results_tbl",
               width = "75%"),
      htmlOutput("text_interpretation")
    ),
    accordion_panel(
      title = "Figure",
      plotOutput("main_fig",
                 width = "100%")),
    open = c(HTML("Typical Fail-Safe <i>k</i>"),"Figure")
  )

  
  # textOutput("test_text")
)

