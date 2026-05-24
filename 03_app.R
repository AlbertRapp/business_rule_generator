library(shiny)
library(bslib)
library(dplyr)
library(yaml)
library(purrr)
library(shinyjs)

# Source the business rules
source("02_multiarg_setup.R")

# ============================================================================
# UI
# ============================================================================

ui <- page_sidebar(
  title = "Business Rule Composer",
  theme = bs_theme(bootswatch = "flatly"),

  sidebar = sidebar(
    width = 350,

    h4("Available Variables"),
    selectInput(
      "variable",
      "Variable",
      choices = c(
        "Credit Score" = "credit_score",
        "Debt/Income Ratio" = "debt_income_ratio",
        "Loan Amount" = "loan_amount",
        "Employment Years" = "employment_years"
      )
    ),

    selectInput(
      "operator",
      "Operator",
      choices = c(
        "Less than" = "lt",
        "Less than or equal" = "lte",
        "Greater than" = "gt",
        "Greater than or equal" = "gte",
        "Equal to" = "eq",
        "Not equal to" = "neq",
        "Between" = "between",
        "In set" = "in_set"
      )
    ),

    conditionalPanel(
      condition = "input.operator != 'between' && input.operator != 'in_set'",
      numericInput("threshold", "Threshold", value = 0)
    ),

    conditionalPanel(
      condition = "input.operator == 'between'",
      numericInput("lower", "Lower Bound", value = 0),
      numericInput("upper", "Upper Bound", value = 100)
    ),

    conditionalPanel(
      condition = "input.operator == 'in_set'",
      textInput("values", "Values (comma-separated)", value = "")
    ),

    hr(),

    actionButton("add_condition", "Add Condition", class = "btn-primary w-100"),
    actionButton("add_and", "AND", class = "btn-secondary fw-bold w-100 mt-2"),
    actionButton("add_or", "OR", class = "btn-secondary fw-bold w-100 mt-2"),

    hr(),

    actionButton("clear_all", "Clear All", class = "btn-danger w-100"),
    downloadButton(
      "download_yaml",
      "Download YAML",
      class = "btn-success w-100 mt-2"
    )
  ),

  # Main panel
  shinyjs::useShinyjs(),
  navset_card_tab(
    nav_panel(
      "Rule Builder",

      h4("Current Rules"),
      uiOutput("rules_display"),

      hr(),

      h4("Add New Rule"),
      textInput("rule_name", "Rule Name", placeholder = "e.g., is_high_risk"),
      actionButton("save_rule", "Save Rule", class = "btn-success"),

      hr(),

      h4("Saved Rules"),
      tableOutput("saved_rules_table")
    ),

    nav_panel(
      "Test Rules",

      div(
        class = 'd-flex',
        div(
          class = 'me-4',
          h4("Test Your Rules"),

          numericInput(
            "test_credit_score",
            "Credit Score",
            value = 720,
            min = 300,
            max = 850
          ),
          numericInput(
            "test_debt_ratio",
            "Debt/Income Ratio",
            value = 0.35,
            min = 0,
            max = 1,
            step = 0.01
          ),
          numericInput(
            "test_loan_amount",
            "Loan Amount",
            value = 45000,
            min = 0,
            step = 1000
          ),
          numericInput(
            "test_employment_years",
            "Employment Years",
            value = 4,
            min = 0,
            step = 0.5
          ),

          actionButton("run_test", "Test Rules", class = "btn-primary")
        ),

        div(
          h4("Test Results"),
          verbatimTextOutput("test_results")
        )
      )
    ),

    nav_panel(
      "YAML Preview",

      h4("YAML Configuration"),
      verbatimTextOutput("yaml_preview")
    ),

    nav_panel(
      "R Code",

      h4("Generated R Code"),
      verbatimTextOutput("r_code")
    )
  )
)

# ============================================================================
# Server
# ============================================================================

server <- function(input, output, session) {
  # Reactive values to store conditions and rules
  conditions <- reactiveVal(list())
  saved_rules <- reactiveVal(list())

  # Add a single condition
  observeEvent(input$add_condition, {
    req(input$variable, input$operator)

    new_condition <- list(
      type = "condition",
      variable = input$variable,
      operator = input$operator
    )

    if (input$operator == "between") {
      new_condition$lower <- input$lower
      new_condition$upper <- input$upper
    } else if (input$operator == "in_set") {
      new_condition$values <- strsplit(input$values, ",\\s*")[[1]]
    } else {
      new_condition$threshold <- input$threshold
    }

    current <- conditions()
    conditions(c(current, list(new_condition)))
  })

  # Add AND operator
  observeEvent(input$add_and, {
    shinyjs::click('add_condition')

    current <- conditions()
    conditions(c(current, list(list(type = "operator", op = "AND"))))
  })

  # Add OR operator
  observeEvent(input$add_or, {
    shinyjs::click('add_condition')

    current <- conditions()
    conditions(c(current, list(list(type = "operator", op = "OR"))))
  })

  # Clear all conditions
  observeEvent(input$clear_all, {
    conditions(list())
  })

  # Save current rule
  observeEvent(input$save_rule, {
    req(input$rule_name, length(conditions()) > 0)

    current_saved <- saved_rules()
    current_saved[[input$rule_name]] <- conditions()
    saved_rules(current_saved)

    # Clear conditions after saving
    conditions(list())
    updateTextInput(session, "rule_name", value = "")

    showNotification(paste("Rule", input$rule_name, "saved!"), type = "message")
  })

  # Display current conditions
  output$rules_display <- renderUI({
    conds <- conditions()

    if (length(conds) == 0) {
      return(div(class = "alert alert-info", "No conditions added yet."))
    }

    condition_text <- map_chr(conds, function(cond) {
      if (cond$type == "operator") {
        return(paste0("<strong style='color: #3498db;'>", cond$op, "</strong>"))
      } else {
        op_display <- switch(
          cond$operator,
          "lt" = "<",
          "lte" = "≤",
          "gt" = ">",
          "gte" = "≥",
          "eq" = "==",
          "neq" = "!=",
          "between" = "between",
          "in_set" = "in"
        )

        if (cond$operator == "between") {
          value_display <- paste(cond$lower, "and", cond$upper)
        } else if (cond$operator == "in_set") {
          value_display <- paste0("{", paste(cond$values, collapse = ", "), "}")
        } else {
          value_display <- cond$threshold
        }

        paste0(
          "<code style='background: #ecf0f1; padding: 2px 6px; border-radius: 3px;'>",
          cond$variable,
          " ",
          op_display,
          " ",
          value_display,
          "</code>"
        )
      }
    })

    HTML(paste(condition_text, collapse = " "))
  })

  # Display saved rules table
  output$saved_rules_table <- renderTable({
    rules <- saved_rules()

    if (length(rules) == 0) {
      return(data.frame(Message = "No rules saved yet."))
    }

    data.frame(
      Rule = names(rules),
      Conditions = map_int(rules, length)
    )
  })

  # Generate YAML
  yaml_content <- reactive({
    rules <- saved_rules()

    if (length(rules) == 0) {
      return("# No rules defined yet")
    }

    yaml_list <- map(names(rules), function(rule_name) {
      conds <- rules[[rule_name]]

      conditions_yaml <- map(conds, function(cond) {
        if (cond$type == "operator") {
          list(operator = cond$op)
        } else {
          result <- list(
            variable = cond$variable,
            operator = cond$operator
          )

          if (cond$operator == "between") {
            result$lower <- cond$lower
            result$upper <- cond$upper
          } else if (cond$operator == "in_set") {
            result$values <- cond$values
          } else {
            result$threshold <- cond$threshold
          }

          result
        }
      })

      list(
        name = rule_name,
        conditions = conditions_yaml
      )
    })

    as.yaml(list(rules = yaml_list))
  })

  # Display YAML preview
  output$yaml_preview <- renderText({
    yaml_content()
  })

  # Generate R code
  output$r_code <- renderText({
    rules <- saved_rules()

    if (length(rules) == 0) {
      return("# No rules defined yet")
    }

    r_code_lines <- c(
      "# Generated R code from Business Rule Composer",
      "# Source the business_rules_refactored.R file first",
      "",
      "library(dplyr)",
      ""
    )

    for (rule_name in names(rules)) {
      conds <- rules[[rule_name]]

      # Build the expression
      expr_parts <- c()

      for (cond in conds) {
        if (cond$type == "operator") {
          expr_parts <- c(
            expr_parts,
            switch(
              cond$op,
              "AND" = "&",
              "OR" = "|",
              "NOT" = "!"
            )
          )
        } else {
          if (cond$operator == "between") {
            part <- sprintf(
              '%s("%s", %s, %s)',
              cond$operator,
              cond$variable,
              cond$lower,
              cond$upper
            )
          } else if (cond$operator == "in_set") {
            values_str <- paste0(
              "c(",
              paste(shQuote(cond$values), collapse = ", "),
              ")"
            )
            part <- sprintf(
              '%s("%s", %s)',
              cond$operator,
              cond$variable,
              values_str
            )
          } else {
            part <- sprintf(
              '%s("%s", %s)',
              cond$operator,
              cond$variable,
              cond$threshold
            )
          }
          expr_parts <- c(expr_parts, part)
        }
      }

      # Combine into single expression
      rule_expr <- paste(expr_parts, collapse = " ")
      r_code_lines <- c(
        r_code_lines,
        sprintf("%s <- %s", rule_name, rule_expr),
        ""
      )
    }

    paste(r_code_lines, collapse = "\n")
  })

  # Test rules
  observeEvent(input$run_test, {
    output$test_results <- renderText({
      rules <- saved_rules()

      if (length(rules) == 0) {
        return("No rules to test.")
      }

      test_args <- list(
        credit_score = input$test_credit_score,
        debt_income_ratio = input$test_debt_ratio,
        loan_amount = input$test_loan_amount,
        employment_years = input$test_employment_years
      )

      results <- map_chr(names(rules), function(rule_name) {
        conds <- rules[[rule_name]]

        # Build and evaluate the predicate
        pred <- build_predicate_from_conditions(conds)
        result <- tryCatch(
          do.call(pred, test_args),
          error = function(e) paste("ERROR:", e$message)
        )

        status <- if (is.logical(result) && result) {
          "✓ TRUE"
        } else if (is.logical(result) && !result) {
          "✗ FALSE"
        } else {
          paste("ERROR:", result)
        }

        sprintf("%s: %s", rule_name, status)
      })

      paste(
        c(
          sprintf("Test Input:"),
          sprintf("  Credit Score: %s", test_args$credit_score),
          sprintf("  Debt/Income Ratio: %s", test_args$debt_income_ratio),
          sprintf("  Loan Amount: %s", test_args$loan_amount),
          sprintf("  Employment Years: %s", test_args$employment_years),
          "",
          "Results:",
          paste("  ", results)
        ),
        collapse = "\n"
      )
    })
  })

  # Download YAML
  output$download_yaml <- downloadHandler(
    filename = function() {
      paste0("business_rules_", Sys.Date(), ".yml")
    },
    content = function(file) {
      writeLines(yaml_content(), file)
    }
  )
}

# ============================================================================
# Helper function to build predicates from conditions
# ============================================================================

build_predicate_from_conditions <- function(conds) {
  if (length(conds) == 0) {
    stop("No conditions provided")
  }

  # Convert to infix notation and build predicates
  # Strategy: Process conditions left to right, building up the expression

  result <- NULL
  i <- 1

  while (i <= length(conds)) {
    cond <- conds[[i]]

    if (cond$type == "condition") {
      # Build predicate
      if (cond$operator == "between") {
        pred <- between(cond$variable, cond$lower, cond$upper)
      } else if (cond$operator == "in_set") {
        pred <- in_set(cond$variable, cond$values)
      } else {
        pred_fn <- get(cond$operator)
        pred <- pred_fn(cond$variable, cond$threshold)
      }

      if (is.null(result)) {
        result <- pred
      } else {
        # This shouldn't happen if operators are added correctly
        stop("Two conditions in a row without operator")
      }
    } else if (cond$type == "operator") {
      if (cond$op == "NOT") {
        # NOT applies to the next condition
        i <- i + 1
        if (i > length(conds)) {
          stop("NOT requires a following condition")
        }

        next_cond <- conds[[i]]
        if (next_cond$type != "condition") {
          stop("NOT must be followed by a condition")
        }

        # Build the next predicate
        if (next_cond$operator == "between") {
          next_pred <- between(
            next_cond$variable,
            next_cond$lower,
            next_cond$upper
          )
        } else if (next_cond$operator == "in_set") {
          next_pred <- in_set(next_cond$variable, next_cond$values)
        } else {
          pred_fn <- get(next_cond$operator)
          next_pred <- pred_fn(next_cond$variable, next_cond$threshold)
        }

        # Apply NOT
        next_pred <- !next_pred

        # Now check if we need to combine with result
        if (is.null(result)) {
          result <- next_pred
        } else {
          # Look ahead for the combining operator
          if (i + 1 <= length(conds) && conds[[i + 1]]$type == "operator") {
            # Will be handled in next iteration
            result <- next_pred
          } else {
            result <- next_pred
          }
        }
      } else if (cond$op == "AND") {
        # AND combines result with next condition
        i <- i + 1
        if (i > length(conds)) {
          stop("AND requires a following condition")
        }

        next_cond <- conds[[i]]

        # Handle NOT before the condition
        is_negated <- FALSE
        if (next_cond$type == "operator" && next_cond$op == "NOT") {
          is_negated <- TRUE
          i <- i + 1
          if (i > length(conds)) {
            stop("NOT requires a following condition")
          }
          next_cond <- conds[[i]]
        }

        if (next_cond$type != "condition") {
          stop("AND must be followed by a condition")
        }

        # Build the next predicate
        if (next_cond$operator == "between") {
          next_pred <- between(
            next_cond$variable,
            next_cond$lower,
            next_cond$upper
          )
        } else if (next_cond$operator == "in_set") {
          next_pred <- in_set(next_cond$variable, next_cond$values)
        } else {
          pred_fn <- get(next_cond$operator)
          next_pred <- pred_fn(next_cond$variable, next_cond$threshold)
        }

        if (is_negated) {
          next_pred <- !next_pred
        }

        result <- result & next_pred
      } else if (cond$op == "OR") {
        # OR combines result with next condition
        i <- i + 1
        if (i > length(conds)) {
          stop("OR requires a following condition")
        }

        next_cond <- conds[[i]]

        # Handle NOT before the condition
        is_negated <- FALSE
        if (next_cond$type == "operator" && next_cond$op == "NOT") {
          is_negated <- TRUE
          i <- i + 1
          if (i > length(conds)) {
            stop("NOT requires a following condition")
          }
          next_cond <- conds[[i]]
        }

        if (next_cond$type != "condition") {
          stop("OR must be followed by a condition")
        }

        # Build the next predicate
        if (next_cond$operator == "between") {
          next_pred <- between(
            next_cond$variable,
            next_cond$lower,
            next_cond$upper
          )
        } else if (next_cond$operator == "in_set") {
          next_pred <- in_set(next_cond$variable, next_cond$values)
        } else {
          pred_fn <- get(next_cond$operator)
          next_pred <- pred_fn(next_cond$variable, next_cond$threshold)
        }

        if (is_negated) {
          next_pred <- !next_pred
        }

        result <- result | next_pred
      }
    }

    i <- i + 1
  }

  if (is.null(result)) {
    stop("Failed to build predicate")
  }

  result
}

# ============================================================================
# Run app
# ============================================================================

shinyApp(ui, server) |> print()
