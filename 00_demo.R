assess_credit_risk <- function(
  credit_score,
  debt_income_ratio,
  loan_amount,
  employment_years
) {
  risk_level <- dplyr::case_when(
    # 1. HIGHEST RISK: Critical reject conditions
    loan_amount > 100000 |
      debt_income_ratio > 0.6 |
      credit_score < 600 ~ "Reject",

    # 2. HIGH RISK: Subprime indicators
    credit_score < 650 |
      debt_income_ratio > 0.5 |
      employment_years < 1 ~ "High",

    # 3. MEDIUM-HIGH RISK: Fair credit with limited stability
    credit_score >= 650 &
      debt_income_ratio <= 0.4 &
      dplyr::between(employment_years, 2, 3) ~ "Medium-High",

    # 4. MEDIUM RISK: Good credit with manageable debt
    credit_score >= 700 &
      debt_income_ratio <= 0.5 &
      employment_years >= 3 ~ "Medium",

    # 5. LOWEST RISK: Prime borrowers
    credit_score >= 750 &
      debt_income_ratio <= 0.3 &
      loan_amount <= 50000 &
      employment_years >= 5 ~ "Low",

    .default = "Review"
  )

  return(list(
    risk_level = risk_level,
    decision = dplyr::case_when(
      risk_level %in% c("Low", "Medium") ~ "Approve",
      risk_level == "Reject" ~ "Deny",
      .default = "Review"
    ),
    score = credit_score
  ))
}

assess_credit_risk(
  credit_score = 500,
  debt_income_ratio = 0.35,
  loan_amount = 45000,
  employment_years = 4
)
