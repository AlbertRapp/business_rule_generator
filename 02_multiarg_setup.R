# ============================================================================
# Multi-Argument Business Rule Generator
# ============================================================================

# Core predicate constructor that tracks argument metadata
as_pred <- function(f, arg_name = NULL) {
  if (inherits(f, "pred")) {
    return(f)
  }

  structure(
    f,
    class = c("pred", class(f)),
    arg_name = arg_name
  )
}

# Helper to create single-argument predicates
pred1 <- function(arg_name, test_fn) {
  force(arg_name)
  force(test_fn)

  as_pred(
    function(...) {
      args <- list(...)
      if (is.null(names(args)) || !(arg_name %in% names(args))) {
        stop(glue::glue("Argument {arg_name} not found in provided arguments"))
      }
      test_fn(args[[arg_name]])
    },
    arg_name = arg_name
  )
}

# Operator overloading for composition
`&.pred` <- function(e1, e2) {
  e1 <- as_pred(e1)
  e2 <- as_pred(e2)

  as_pred(
    function(...) {
      e1(...) & e2(...)
    }
  )
}

`|.pred` <- function(e1, e2) {
  e1 <- as_pred(e1)
  e2 <- as_pred(e2)

  as_pred(
    function(...) {
      e1(...) | e2(...)
    }
  )
}

`!.pred` <- function(x) {
  x <- as_pred(x)

  as_pred(
    function(...) {
      !x(...)
    }
  )
}

# ============================================================================
# Primitive Comparison Functions
# ============================================================================

lt <- function(arg_name, threshold) {
  force(arg_name)
  force(threshold)
  pred1(arg_name, function(x) x < threshold)
}

lte <- function(arg_name, threshold) {
  force(arg_name)
  force(threshold)
  pred1(arg_name, function(x) x <= threshold)
}

gt <- function(arg_name, threshold) {
  force(arg_name)
  force(threshold)
  pred1(arg_name, function(x) x > threshold)
}

gte <- function(arg_name, threshold) {
  force(arg_name)
  force(threshold)
  pred1(arg_name, function(x) x >= threshold)
}

eq <- function(arg_name, value) {
  force(arg_name)
  force(value)
  pred1(arg_name, function(x) x == value)
}

neq <- function(arg_name, value) {
  force(arg_name)
  force(value)
  pred1(arg_name, function(x) x != value)
}

between <- function(arg_name, lower, upper) {
  force(arg_name)
  force(lower)
  force(upper)
  pred1(arg_name, function(x) x >= lower & x <= upper)
}

in_set <- function(arg_name, values) {
  force(arg_name)
  force(values)
  pred1(arg_name, function(x) x %in% values)
}

# ============================================================================
# Business Rules - Composable Predicates
# ============================================================================

# Rule 1: Highest Risk (Reject)
is_critical_reject <-
  gt("loan_amount", 100000) |
  gt("debt_income_ratio", 0.6) |
  lt("credit_score", 600)

# Rule 2: High Risk (Subprime)
is_high_risk <-
  lt("credit_score", 650) |
  gt("debt_income_ratio", 0.5) |
  lt("employment_years", 1)

# Rule 3: Medium-High Risk
is_medium_high_risk <-
  gte("credit_score", 650) &
  lte("debt_income_ratio", 0.4) &
  between("employment_years", 2, 3)

# Rule 4: Medium Risk
is_medium_risk <-
  gte("credit_score", 700) &
  lte("debt_income_ratio", 0.5) &
  gte("employment_years", 3)

# Rule 5: Low Risk (Prime)
is_low_risk <-
  gte("credit_score", 750) &
  lte("debt_income_ratio", 0.3) &
  lte("loan_amount", 50000) &
  gte("employment_years", 5)

# ============================================================================
# Assessment Function Using Composable Rules
# ============================================================================

assess_credit_risk_v2 <- function(
  credit_score,
  debt_income_ratio,
  loan_amount,
  employment_years
) {
  # Create named argument list for predicate evaluation
  args <- list(
    credit_score = credit_score,
    debt_income_ratio = debt_income_ratio,
    loan_amount = loan_amount,
    employment_years = employment_years
  )

  # Evaluate rules in priority order
  risk_level <- dplyr::case_when(
    do.call(is_critical_reject, args) ~ "Reject",
    do.call(is_high_risk, args) ~ "High",
    do.call(is_medium_high_risk, args) ~ "Medium-High",
    do.call(is_medium_risk, args) ~ "Medium",
    do.call(is_low_risk, args) ~ "Low",
    .default = "Review"
  )

  decision <- dplyr::case_when(
    risk_level %in% c("Low", "Medium") ~ "Approve",
    risk_level == "Reject" ~ "Deny",
    .default = "Review"
  )

  return(list(
    risk_level = risk_level,
    decision = decision,
    score = credit_score
  ))
}


# ============================================================================
# Testing
# ============================================================================

if (interactive() || !exists("skip_tests")) {
  library(cli)

  cli_h1("Testing Individual Predicates")

  test_args <- list(
    credit_score = 720,
    debt_income_ratio = 0.35,
    loan_amount = 45000,
    employment_years = 4
  )

  cli_alert_info("Test arguments:")
  cli_ul(paste(names(test_args), test_args, sep = " = "))
  cli_text()

  pred_result <- function(label, result) {
    if (result) {
      cli_alert_success("{label}: {col_green('TRUE')}")
    } else {
      cli_alert_danger("{label}: {col_red('FALSE')}")
    }
  }

  pred_result(
    "credit_score >= 750",
    do.call(gte("credit_score", 750), test_args)
  )
  pred_result(
    "credit_score >= 700",
    do.call(gte("credit_score", 700), test_args)
  )
  pred_result(
    "debt_ratio <= 0.4",
    do.call(lte("debt_income_ratio", 0.4), test_args)
  )
  pred_result("is_critical_reject", do.call(is_high_risk, test_args))
  pred_result("is_high_risk", do.call(is_high_risk, test_args))
  pred_result("is_medium_high_risk", do.call(is_medium_high_risk, test_args))
  pred_result("is_medium_risk", do.call(is_medium_risk, test_args))
  pred_result("is_low_risk", do.call(is_low_risk, test_args))

  cli_text()
  cli_h1("Testing Full Assessment")

  test_case <- function(name, result, ...) {
    dots <- list(...)
    cli_h2(name)
    cli_dl(c(
      "Credit Score" = dots$credit_score,
      "Debt/Income Ratio" = dots$debt_income_ratio,
      "Loan Amount" = scales::dollar(dots$loan_amount),
      "Employment Years" = dots$employment_years
    ))

    risk_color <- switch(
      result$risk_level,
      "Low" = col_green,
      "Medium" = col_blue,
      "Medium-High" = col_yellow,
      "High" = col_magenta,
      "Reject" = col_red,
      col_grey
    )

    decision_symbol <- switch(
      result$decision,
      "Approve" = symbol$tick,
      "Deny" = symbol$cross,
      symbol$info
    )

    cli_alert(
      "{decision_symbol} Risk: {risk_color(result$risk_level)} | Decision: {.strong {result$decision}}"
    )
    cli_text()
  }

  # Test case 1: Prime borrower (Low risk)
  result1 <- assess_credit_risk_v2(
    credit_score = 780,
    debt_income_ratio = 0.25,
    loan_amount = 40000,
    employment_years = 6
  )
  test_case(
    "Prime Borrower",
    result1,
    credit_score = 780,
    debt_income_ratio = 0.25,
    loan_amount = 40000,
    employment_years = 6
  )

  # Test case 2: Risky borrower (Reject)
  result2 <- assess_credit_risk_v2(
    credit_score = 550,
    debt_income_ratio = 0.7,
    loan_amount = 120000,
    employment_years = 0.5
  )
  test_case(
    "Risky Borrower",
    result2,
    credit_score = 550,
    debt_income_ratio = 0.7,
    loan_amount = 120000,
    employment_years = 0.5
  )

  # Test case 3: Medium risk
  result3 <- assess_credit_risk_v2(
    credit_score = 720,
    debt_income_ratio = 0.35,
    loan_amount = 45000,
    employment_years = 4
  )
  test_case(
    "Medium Risk",
    result3,
    credit_score = 720,
    debt_income_ratio = 0.35,
    loan_amount = 45000,
    employment_years = 4
  )

  # Test case 4: Edge case requiring review
  result4 <- assess_credit_risk_v2(
    credit_score = 680,
    debt_income_ratio = 0.45,
    loan_amount = 60000,
    employment_years = 2.5
  )
  test_case(
    "Review Case",
    result4,
    credit_score = 680,
    debt_income_ratio = 0.45,
    loan_amount = 60000,
    employment_years = 2.5
  )
}
