suppressPackageStartupMessages({
  library(shiny)
  library(dplyr)
  library(readxl)
  library(DT)
  library(rhandsontable)
  library(tibble)
  library(tools)
})

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(rhandsontable)
  library(bsicons)
})

server <- function(input, output, session) {
  tarlow_dat <- tibble(
    Behavior = c(5, 8, 5, 4, 6, 3, 4, 9, 1, 0, 2, 0, 0),
    Phase = c(rep("A", times = 8), rep("B", times = 5))
  )

  tarlow_big <- tibble(
    Behavior = c(15, 18, 15, 14, 16, 13, 14, 19, 1, 0, 2, 0, 0),
    Phase = c(rep("A", times = 8), rep("B", times = 5))
  )

  falligant_dat <-
    tibble(
      Behavior = c(
        3.3,
        0.7,
        0.4,
        7.3,
        8.8,
        8,
        6.7,
        7.3,
        5.3,
        0.4,
        0,
        0.6,
        0.2,
        0.4,
        0.2
      ),
      Phase = c(rep("Baseline", times = 8), rep("Treatment", times = 7))
    )

  third_dat <-
    tibble(
      Behavior = c(10, 11, 10, 11, 10, 4, 4, 10, 5, 3, 4, 3, 4, 5, 4),
      Phase = c(rep("A", times = 8), rep("B", times = "7"))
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

  app_interp <- reactiveVal(NULL)

  text_interp <- reactiveVal(NULL)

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

    updateActionButton(session, "run_analysis", disabled = FALSE)
  })

  observeEvent(input$extreme_Tarlow, {
    sim_result(NULL)

    input_data$data <- tarlow_big
    reset_trigger(reset_trigger() + 1)

    updateActionButton(session, "run_analysis", disabled = FALSE)
  })

  observeEvent(input$load_Falligant, {
    sim_result(NULL)

    input_data$data <- falligant_dat
    reset_trigger(reset_trigger() + 1)

    updateActionButton(session, "run_analysis", disabled = FALSE)
  })

  observeEvent(input$data_set_3, {
    sim_result(NULL)

    input_data$data <- third_dat
    reset_trigger(reset_trigger() + 1)

    updateActionButton(session, "run_analysis", disabled = FALSE)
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
        temp_input <- read_csv(input$file_load$datapath, show_col_types = FALSE)
      } else if (upload_exten %in% c("xls", "xlsx")) {
        temp_input <- read_excel(input$file_load$datapath)
      } else {
        showNotification(
          "Invalid file type! Please upload a CSV or Excel file.",
          type = "error"
        )
        return(NULL)
      },
      error = function(e) {
        showNotification(
          paste("Error reading file:", e$message),
          type = "error"
        )
        NULL # Returns NULL if the file is corrupted/missing
      }
    )

    req(temp_input)
    if (ncol(temp_input) != 2) {
      showNotification(
        "The uploaded file must contain exactly 2 columns.",
        type = "error"
      )
      return(NULL)
    }

    col_list <- colnames(temp_input)

    behav_col <- which(grepl(
      "behav|score|resp|val|dv|target|^y$",
      col_list,
      ignore.case = TRUE
    ))
    phase_col <- which(grepl(
      "phase|cond|sess|id(x)?|index|^x$",
      col_list,
      ignore.case = TRUE
    ))

    # If one of each, and they are not each other
    if (
      length(behav_col) == 1 && length(phase_col) == 1 && behav_col != phase_col
    ) {
      colnames(temp_input)[behav_col] <- "Behavior"
      colnames(temp_input)[phase_col] <- "Phase"

      showNotification("Columns automatically matched!", type = "message")

      temp_input <-
        temp_input %>%
        filter(!is.na(Behavior) | !is.na(Phase))

      #Added supressWarnings so it doesn't get logged to console
      #if someone adds non numeric data
      temp_input$Behavior <- suppressWarnings(as.numeric(temp_input$Behavior))
      temp_input$Phase <- as.character(temp_input$Phase)

      if (any(is.na(temp_input$Behavior))) {
        showNotification(
          "Upload failed: The Behavior column contains text or missing data. Numbers only.",
          type = "error",
          duration = 8
        )
        return(NULL)
      }

      temp_input$Phase <- trimws(as.character(temp_input$Phase))
      unique_phases <- unique(temp_input$Phase)

      if (length(unique_phases) != 2) {
        showNotification(
          paste(
            "Upload failed: The data must contain exactly 2 phases. We found:",
            paste(unique_phases, collapse = ", ")
          ),
          type = "error",
          duration = 10
        )
        return(NULL)
      }

      updateActionButton(session, "run_analysis", disabled = FALSE)
    } else {
      colnames(temp_input) <- c("Behavior", "Phase")

      showNotification(
        "Could not auto-detect column names. Defaulting to: Col 1 = Behavior, Col 2 = Phase.",
        type = "warning",
        duration = 8
      )
    }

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

    withProgress(
      message = if (in_browser) {
        "Running simulation in your browser..."
      } else {
        "Running simulation..."
      },
      value = 0.5,
      {
        sim_output <- ITTSIM(processed_data, input$seed_value)
      }
    )

    sim_result(sim_output) # Saves the list globally
  })

  #Moved to two tables, so made single container for both
  results_dfs <- reactive({
    req(sim_result()) # Triggers update when values exist
    res <- sim_result()

    app_k <- fail_safe_k(kb = res$n_b, do = res$stan_effect_app, input$dx)

    text_k <- fail_safe_k(kb = res$n_b, do = res$stan_effect_text, input$dx)

    #Set value to zero if k is negative
    app_k <- max(0, app_k)
    text_k <- max(0, text_k)

    app_interp2 <- ifelse(
      app_k < res$n_b,
      "more sessions are necessary to demonstrate an effect",
      "your data currently indicate a behavior change"
    )

    app_interp(HTML(
      paste0(
        "The typical calculation for Fail-Safe <i>k</i> indicates <strong>",
        app_interp2,
        "</strong>."
      )
    ))

    text_interp2 <- ifelse(
      text_k < res$n_b,
      "more sessions are necessary to demonstrate an effect",
      "your data currently indicate a behavior change"
    )

    text_interp(HTML(
      paste0(
        "The typical calculation for Fail-Safe <i>k</i> indicates <strong>",
        text_interp2,
        "</strong>."
      )
    ))

    rm(app_interp2, text_interp2)

    prob_fsk_app <-
      prob_fsk(
        input_data$data,
        res,
        app_k,
        input$dx
      )

    prob_fsk_text <-
      prob_fsk(input_data$data, res, text_k, input$dx)

    text_df <- data.frame(
      "Metric" = c(
        "Fail-Safe k",
        "Probability of k Baseline Level Sessions",
        "Standardized Effect",
        "Unstandardized Effect"
      ),
      "Value" = c(
        text_k,
        prob_fsk_text,
        res$stan_effect_text,
        res$unstan_effect
      ),
      stringsAsFactors = FALSE
    )

    app_df <- data.frame(
      "Metric" = c(
        "Fail-Safe k",
        "Probability of k Baseline Level Sessions Occuring",
        "Standardized Effect",
        "Unstandardized Effect"
      ),
      "Value" = c(app_k, prob_fsk_app, res$stan_effect_app, res$unstan_effect),
      stringsAsFactors = FALSE
    )

    list(text = text_df, app = app_df)
  })

  #Helper for formatting the tables
  format_results_dt <- function(df) {
    datatable(
      df,
      rownames = FALSE,
      options = list(
        dom = "t",
        autoWidth = TRUE,
        columnDefs = list(
          list(targets = 0, width = "50%"),
          list(targets = 1, width = "50%", className = "dt-right")
        )
      )
    ) %>%
      formatRound(columns = "Value", digits = 3)
  }

  output$text_results_tbl <- renderDT({
    format_results_dt(results_dfs()$text)
  })

  output$app_results_tbl <- renderDT({
    format_results_dt(results_dfs()$app)
  })

  output$app_interpretation <- renderUI({
    req(sim_result())
    app_interp()
  })

  output$text_interpretation <- renderUI(
    {
      req(sim_result())

      text_interp()
    }
  )

  output$figure_warning <- renderUI({
    req(sim_result())

    HTML(
      "<strong>Note</strong>, the dashed lines and gray error bars are the ITSSIM
    predictions for the observed data. The line extending past the actual data represents
         the number of treatment sessions (fail-safe <i>k</i>) at the baseline
         level that would would make the behavior change in treatment unconvincing."
    )
  })

  output$main_fig <-
    renderPlot(
      {
        req(sim_result())

        observed_data <- input_data$data %>%
          mutate(Phase = LETTERS[match(Phase, unique(Phase))])

        fail_safe_plot(
          observed_data,
          input$dx,
          sim_result()
        )
      },
      res = 110
    )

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
