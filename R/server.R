library(shiny)
library(dplyr)
library(readxl)
library(DT)
library(rhandsontable)
library(tibble)
library(tools)


server <- function(input, output, session) {
  tarlow_dat <- tibble(
    Behavior = c(5, 8, 5, 4, 6, 3, 4, 9, 1, 0, 2, 0, 0),
    Phase = c(rep("A", times = 8), rep("B", times = 5))
  )

  default_dat <- tibble(
    "Behavior" = as.numeric(NA),
    "Phase" = as.character(NA)
  )

  input_data <- reactiveValues(data = default_dat)

  reset_trigger <- reactiveVal(0)

  test_out <- reactiveVal("test text")

  seed_val <- reactiveVal(as.integer(Sys.time()) %% 1000000)

  sim_result <- reactiveVal(NULL)

  output$data_to_load <-
    renderRHandsontable({
      reset_trigger()

      rhandsontable(isolate(input_data$data)) %>%
        hot_cols(manualColumnResize = TRUE)
    })

  observeEvent(input$data_to_load, {
    input_data$data <- hot_to_r(input$data_to_load)
  })

  observeEvent(input$load_Tarlow, {
    sim_result(NULL)

    input_data$data <- tarlow_dat
    reset_trigger(reset_trigger() + 1)

    updateActionButton(session,
      "run_analysis",
      disabled = FALSE
    )
  })


  observe({
    updateNumericInput(session, "seed_value", value = seed_val())
  })

  observeEvent(input$file_load, {
    req(input$file_load)
    sim_result(NULL)

    upload_exten <- file_ext(input$file_load$name)

    tryCatch(
      if (upload_exten == "csv") {
        temp_input <- read_csv(input$file_load$datapath,
          show_col_types = FALSE
        )
      } else if (upload_exten %in% c("xls", "xlsx")) {
        temp_input <- read_excel(input$file_load$datapath)
      } else {
        showNotification("Invalid file type! Please upload a CSV or Excel file.", type = "error")
        return(NULL)
      },
      error = function(e) {
        showNotification(paste("Error reading file:", e$message), type = "error")
        NULL # Returns NULL if the file is corrupted/missing
      }
    )

    req(temp_input)
    if (ncol(temp_input) != 2) {
      showNotification("The uploaded file must contain exactly 2 columns.", type = "error")
      return(NULL)
    }

    col_list <- colnames(temp_input)

    behav_col <- which(grepl("behav|score|resp|val|dv|target|^y$", col_list, ignore.case = TRUE))
    phase_col <- which(grepl("phase|cond|sess|id(x)?|index|^x$", col_list, ignore.case = TRUE))

    # If one of each, and they are not each other
    if (length(behav_col) == 1 && length(phase_col) == 1 && behav_col != phase_col) {
      colnames(temp_input)[behav_col] <- "Behavior"
      colnames(temp_input)[phase_col] <- "Phase"

      showNotification("Columns automatically matched!", type = "message")

      updateActionButton(session,
        "run_analysis",
        disabled = FALSE
      )
    } else {
      colnames(temp_input) <- c("Behavior", "Phase")

      showNotification(
        "Could not auto-detect column names. Defaulting to: Col 1 = Behavior, Col 2 = Phase.",
        type = "warning",
        duration = 8
      )
    }

    # Put alone just to not lose track of it
    temp_input$Behavior <- as.numeric(temp_input$Behavior)
    temp_input$Phase <- as.character(temp_input$Phase)

    input_data$data <- as_tibble(temp_input)
    reset_trigger(reset_trigger() + 1)
  })

  observeEvent(input$seed_value, {
    req(input$seed_value)
    seed_val(input$seed_value)
  })

  observeEvent(input$run_analysis, {
    processed_data <- input_data$data %>%
      mutate(
        original_Phase = Phase,
        Phase = LETTERS[match(Phase, unique(Phase))]
      )

    sim_output <- ITTSIM(processed_data, input$seed_value)
    sim_result(sim_output) # Saves the list globally
  })

  output$sim_results_tbl <- renderDT({
    req(sim_result()) # Triggers update when values exist

    res <- sim_result()
    
    app_k = fail_safe_k(kb = res$n_b,
                        do = res$stan_effect_app,
                        input$dx)
    
    text_k = fail_safe_k(kb = res$n_b,
                         do = res$stan_effect_text,
                         input$dx)
    
    effects_df <- data.frame(
      "Metric" = c(
        "Fail Safe k (App)",
        "Standardized Effect (App)",
        "Fail Safe k (Text)",
        "Standardized Effect (Text)",
        "Unstandardized Effect"
      ),
      "Value" = c(
        app_k,
        res$stan_effect_app,
        text_k,
        res$stan_effect_text,
        res$unstan_effect
      ),
      stringsAsFactors = FALSE
    )

    base_table <- round(effects_df$Value, 3)

    datatable(effects_df,
      rownames = FALSE,
      options = list(
        dom = "t",
        autoWidth = TRUE,
        columnDefs = list(
          list(targets = 0, width = "50%"),
          list(targets = 1, width = "50%", className = "dt-right")
        )
      )
    ) %>% # Formatting jiggle so decimal points align.
      formatRound(columns = "Value", digits = 3)
  })

  output$main_fig <-
    renderPlot({
     
      req(sim_result())
      
      fail_safe_plot(
        input_data$data,
        input$dx,
        sim_result()
      )
       
    })
  
  
  # output_tibble <-
  #   tibble(
  #   Parameter = c("Fail safe k"),
  #   Value = c(fail_safe_k(sim_result[Params] %>% pluck(n_a)))
  # )

  # observeEvent(input$seed_value,
  #              seed_value
  #              )

  # output$testing_df_output <-
  #   renderRHandsontable({
  #     rhandsontable(input_data$data) %>%
  #       hot_cols(manualColumnResize = TRUE)
  #   })
  # 
  # output$test_text <-
  #   renderText(test_out())
}
