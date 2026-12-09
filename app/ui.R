ui <- page_sidebar(
  title = HTML(
    "<span>Fail-Safe <i>k</i> and ITSSIM Effect Size Calculator</span>"
  ),
  theme = bs_theme(
    version = 5,
    #bootswatch = "darkly"
    bootswatch = "minty"
  ),
  sidebar = sidebar(
    "Setup",
    width = 350,
    accordion(
      accordion_panel(
        title = "Load Data",
        fileInput(
          "file_load",
          "Choose data file. Excel or CSV only.",
          accept = c(".csv", ".xlsx", ".xlsx", ".txt")
        )
      ),
      accordion_panel(
        title = "Example Data",
        actionButton(
          "extreme_Tarlow",
          "Large Increase - Modified ITSSIM Data",
          icon = icon("chart-line"),
          class = "mb-3"
        ),
        actionButton(
          "load_Tarlow",
          "No Increase - Original ITSSIM Data",
          icon = icon("arrow-up-right-dots"),
          class = "mb-3"
        ),
        actionButton(
          "data_set_3",
          "No Decrease - Authors' Constructed Data",
          icon = bs_icon("activity"),
          class = "mb-3"
        ),
        actionButton(
          "load_Falligant",
          "Large Decrease - Falligant's Example Data",
          icon = bs_icon("graph-down"),
          class = "mb-3"
        )
      ),
      accordion_panel(
        title = "View Data",
        actionButton(
          "run_analysis",
          "Calculate...",
          icon = icon("calculator"),
          disabled = TRUE,
          ,
          class = "btn-success mb-3"
        ),
        rHandsontableOutput("data_to_load", width = 250)
      ),
      accordion_panel(
        title = "Parameters",
        numericInput("dx", "Treatment Effect Size", -1.1),
        numericInput(
          "seed_value",
          "Monte Carlo Factor (i.e., seed value)",
          NULL
        ),
        "The Monte Carlo uses pseudorandom values. Setting 
                   a seed value will make the process produce the same 
                   pseudorandom values. Having the same psuedorandom values will make 
                   your exact results repeatable."
      ),
      open = c("Load Data", "View Data")
    ),
  ),
  if (in_browser) {
    div(
      class = "alert alert-info",
      role = "status",
      strong("Browser version. "),
      "This app runs entirely in your web browser: R and the analysis were ",
      "downloaded to your computer, and your data never leaves it. ",
      "Calculations may take longer than the server version, and the first ",
      "visit takes longer to download."
    )
  },
  navset_underline(
    nav_panel(
      title = HTML("<span>Fail-Safe <i>k</i></span>"),
      accordion(
        accordion_panel(
          title = HTML("Typical Fail-Safe <i>k</i>"),
          DTOutput("app_results_tbl", width = "75%"),
          htmlOutput("app_interpretation")
        ),
        accordion_panel(
          title = HTML("Fail-Safe <i>k</i> based on text description"),
          DTOutput("text_results_tbl", width = "75%"),
          htmlOutput("text_interpretation")
        ),
        accordion_panel(
          title = "Figure",
          plotOutput("main_fig", width = "100%"),
          htmlOutput("figure_warning")
        ),
        open = c(HTML("Typical Fail-Safe <i>k</i>"), "Figure")
      )
    )
    #,
    # nav_panel(
    #   title = "Future Analysis 1",
    #   p("Outputs for the next analysis will go here and will use the same sidebar data.")
    # ),
    # nav_panel(
    #   title = "Future Analysis 2",
    #   p("Outputs for another analysis.")
    # )
  )
)
