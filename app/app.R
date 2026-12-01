library(shiny)
library(tidyverse)
library(plotly)
library(DT)

payroll_data <- read_csv("mlb_model1_project_data_2011_2025.csv")
revenue_data <- read_csv("mlb_model2_project_data_2017_2025.csv")

payroll_effect <- 0.0273665
payroll_effect_se <- 0.0144992
revenue_effect <- 0.4535044

gini <- function(x) {
  x <- sort(x)
  n <- length(x)
  (2 * sum(seq_len(n) * x) / (n * sum(x))) - (n + 1) / n
}

clamp <- function(x, low, high) {
  pmax(low, pmin(high, x))
}

rescale01 <- function(x) {
  good <- is.finite(x)
  
  if (sum(good) == 0) {
    return(rep(0.5, length(x)))
  }
  
  lo <- min(x[good])
  hi <- max(x[good])
  
  if (abs(hi - lo) < 0.0000001) {
    return(rep(0.5, length(x)))
  }
  
  result <- (x - lo) / (hi - lo)
  result[!good] <- 0.5
  result
}

fmt1 <- function(x) {
  sprintf("%.1f", x)
}

fmt2 <- function(x) {
  sprintf("%.2f", x)
}

fmt3 <- function(x) {
  sprintf("%.3f", x)
}

money_text <- function(x, digits = 1) {
  number <- if (digits == 1) {
    sprintf("%.1f", abs(x))
  } else {
    sprintf("%.2f", abs(x))
  }
  
  paste0(
    ifelse(x >= 0, "+$", "-$"),
    number,
    "M"
  )
}

percent_text <- function(x, digits = 1) {
  number <- if (digits == 1) {
    sprintf("%.1f", abs(x))
  } else {
    sprintf("%.2f", abs(x))
  }
  
  paste0(
    ifelse(x > 0, "+", ifelse(x < 0, "-", "")),
    number,
    "%"
  )
}

score_text <- function(x) {
  paste0(
    sprintf("%.1f", x),
    "/100"
  )
}

metric_card <- function(label, output_id, explanation) {
  div(
    class = "metric",
    div(
      class = "metric-label",
      label
    ),
    div(
      class = "metric-value",
      textOutput(output_id)
    ),
    div(
      class = "metric-help",
      explanation
    )
  )
}

formula_box <- function(tex) {
  withMathJax(
    div(
      class = "formula-box",
      HTML(
        paste0(
          "\\[",
          tex,
          "\\]"
        )
      )
    )
  )
}

historical_efficiency <- payroll_data %>%
  filter(
    Year >= 2016,
    Year <= 2025,
    Year != 2020
  ) %>%
  mutate(
    Relative_Winning = Win_Pct / 0.500,
    Payroll_Efficiency = Relative_Winning / Payroll_Index
  ) %>%
  group_by(Team_ID) %>%
  summarise(
    Avg_Historical_Efficiency = mean(
      Payroll_Efficiency,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

# 2026 observed team payroll, winning percentage and attendance; Model 5A revenue estimate.
# Normalize recorded win rates to a common 162-game league schedule (2,430 wins).
team_2026 <- read_csv("model5_2026_inputs.csv", show_col_types = FALSE)
stopifnot(nrow(team_2026) == 30L, !anyDuplicated(team_2026$Team_ID),
          all(team_2026$Payroll_2026_Dollars > 0), all(team_2026$Prior_Revenue_Millions > 0),
          all(team_2026$Attendance_2026 > 0), all(team_2026$Prior_Attendance > 0))
base <- team_2026 %>%
  transmute(Team_ID, Team_Name,
            Payroll_M = Payroll_2026_Dollars / 1000000,
            Win_Pct = Win_Pct_2026 - mean(Win_Pct_2026) + 0.5,
            Revenue_Millions = Prior_Revenue_Millions * exp(0.047417 +
              0.156374 * log(Attendance_2026 / Prior_Attendance) +
              0.141378 * (Win_Pct_2026 - Prior_Win_Pct))) %>%
  left_join(historical_efficiency, by = "Team_ID")
stopifnot(nrow(base) == 30L, all(is.finite(base$Revenue_Millions)),
          all(is.finite(base$Avg_Historical_Efficiency)), abs(sum(base$Win_Pct)*162-2430)<1e-7)

base_avg_payroll <- mean(base$Payroll_M)
base_total_payroll <- sum(base$Payroll_M)
base_gini <- gini(base$Payroll_M)
baseline_win_spread <- sd(base$Win_Pct * 162)
baseline_prearb_pool <- 50
baseline_modeled_comp <- base_total_payroll + baseline_prearb_pool

base <- base %>%
  mutate(
    Model3_Wins_From_25M =
      payroll_effect *
      (
        log(
          (Payroll_M + 25) /
            base_avg_payroll
        ) -
          log(
            Payroll_M /
              base_avg_payroll
          )
      ) *
      162
  )

current_cba_policy <- function() {
  list(
    upper_rule = "cbt",
    upper_value = 244,
    upper_tax_rate = 20,
    lower_rule = "none",
    lower_value = NA_real_,
    lower_tax_rate = 0,
    revenue_sharing = 20,
    required_spending = 0,
    central_media = FALSE,
    player_revenue_share = 50,
    minimum_salary_under2 = 0.78,
    minimum_salary_2plus = 0.78,
    prearb_pool = 50,
    arbitration = "3",
    free_agency = "6",
    qualifying_offer = TRUE
  )
}

mlb_proposal_policy <- function() {
  list(
    upper_rule = "cap",
    upper_value = 258.2,
    upper_tax_rate = 0,
    lower_rule = "floor",
    lower_value = 180.2,
    lower_tax_rate = 0,
    revenue_sharing = 20,
    required_spending = 0,
    central_media = TRUE,
    player_revenue_share = 50,
    minimum_salary_under2 = 0.90,
    minimum_salary_2plus = 1.00,
    prearb_pool = 65,
    arbitration = "3",
    free_agency = "5_age30",
    qualifying_offer = FALSE
  )
}

simulate_policy <- function(
    policy,
    payroll_coef = payroll_effect,
    behavior_multiplier = 1,
    full = TRUE
) {
  contributions <-
    base$Revenue_Millions *
    (
      policy$revenue_sharing /
        100
    )
  
  league_pool <- sum(contributions)
  equal_share <- league_pool / nrow(base)
  net_transfer <- equal_share - contributions
  
  required_payroll_from_sharing <-
    pmax(
      net_transfer,
      0
    ) *
    (
      policy$required_spending /
        100
    )
  
  new_payroll <-
    base$Payroll_M +
    required_payroll_from_sharing
  
  if (policy$lower_rule == "floor") {
    new_payroll <-
      pmax(
        new_payroll,
        policy$lower_value
      )
  }
  
  if (policy$lower_rule == "tax") {
    lower_gap <-
      pmax(
        policy$lower_value -
          new_payroll,
        0
      )
    
    lower_response <-
      clamp(
        (
          policy$lower_tax_rate /
            100
        ) *
          behavior_multiplier,
        0,
        1
      )
    
    new_payroll <-
      new_payroll +
      lower_gap *
      lower_response
  }
  
  if (policy$upper_rule == "cap") {
    new_payroll <-
      pmin(
        new_payroll,
        policy$upper_value
      )
  }
  
  if (policy$upper_rule == "cbt") {
    upper_excess <-
      pmax(
        new_payroll -
          policy$upper_value,
        0
      )
    
    upper_response <-
      clamp(
        (
          policy$upper_tax_rate /
            100
        ) *
          behavior_multiplier,
        0,
        1
      )
    
    new_payroll <-
      new_payroll -
      upper_excess *
      upper_response
  }
  
  scenario_avg_payroll <- mean(new_payroll)
  
  current_relative <-
    base$Payroll_M /
    base_avg_payroll
  
  new_relative <-
    new_payroll /
    scenario_avg_payroll
  
  raw_change_win_pct <-
    payroll_coef *
    (
      log(new_relative) -
        log(current_relative)
    )
  
  change_win_pct <-
    raw_change_win_pct -
    mean(raw_change_win_pct)
  
  change_wins <-
    change_win_pct *
    162
  
  new_win_pct <-
    base$Win_Pct +
    change_win_pct
  
  new_wins <-
    new_win_pct *
    162
  
  revenue_change <-
    base$Revenue_Millions *
    (
      exp(
        revenue_effect *
          change_win_pct
      ) -
        1
    )
  
  cbt_tax <-
    rep(
      0,
      nrow(base)
    )
  
  low_spending_tax <-
    rep(
      0,
      nrow(base)
    )
  
  if (policy$upper_rule == "cbt") {
    cbt_tax <-
      pmax(
        new_payroll -
          policy$upper_value,
        0
      ) *
      (
        policy$upper_tax_rate /
          100
      )
  }
  
  if (policy$lower_rule == "tax") {
    low_spending_tax <-
      pmax(
        policy$lower_value -
          new_payroll,
        0
      ) *
      (
        policy$lower_tax_rate /
          100
      )
  }
  
  payroll_change <-
    new_payroll -
    base$Payroll_M
  
  added_payroll <-
    pmax(
      payroll_change,
      0
    )
  
  if (sum(added_payroll) > 0) {
    recipient_efficiency <-
      weighted.mean(
        base$Avg_Historical_Efficiency,
        added_payroll,
        na.rm = TRUE
      )
    
    recipient_marginal_wins <-
      weighted.mean(
        base$Model3_Wins_From_25M,
        added_payroll,
        na.rm = TRUE
      )
  } else {
    recipient_efficiency <- NA_real_
    recipient_marginal_wins <- NA_real_
  }
  
  total_payroll <- sum(new_payroll)
  
  payroll_change_total <-
    total_payroll -
    base_total_payroll
  
  new_gini <-
    gini(new_payroll)
  
  new_win_spread <-
    sd(new_wins)
  
  competitive_balance_change <-
    (
      (
        baseline_win_spread -
          new_win_spread
      ) /
        baseline_win_spread
    ) *
    100
  
  modeled_player_comp <-
    total_payroll +
    policy$prearb_pool
  
  total_revenue_change <-
    sum(revenue_change)
  
  direct_club_effect <-
    total_revenue_change -
    payroll_change_total
  
  metrics <- list(
    total_payroll = total_payroll,
    payroll_change = payroll_change_total,
    player_comp = modeled_player_comp,
    player_comp_change =
      modeled_player_comp -
      baseline_modeled_comp,
    gini = new_gini,
    win_spread = new_win_spread,
    competitive_balance_change =
      competitive_balance_change,
    revenue_change =
      total_revenue_change,
    club_effect =
      direct_club_effect,
    cbt_tax =
      sum(cbt_tax),
    low_spending_tax =
      sum(low_spending_tax),
    recipient_efficiency =
      recipient_efficiency,
    recipient_marginal_wins =
      recipient_marginal_wins
  )
  
  if (!full) {
    return(
      list(
        metrics = metrics
      )
    )
  }
  
  team <- tibble(
    Team_ID = base$Team_ID,
    Team_Name = base$Team_Name,
    Original_Payroll_M = base$Payroll_M,
    New_Payroll_M = new_payroll,
    Payroll_Change_M = payroll_change,
    Original_Wins = base$Win_Pct * 162,
    Predicted_Wins = new_wins,
    Change_Wins = change_wins,
    Historical_Efficiency =
      base$Avg_Historical_Efficiency,
    Model3_Wins_From_25M =
      base$Model3_Wins_From_25M,
    Revenue_Change_M =
      revenue_change,
    Direct_Club_Effect_M =
      revenue_change -
      payroll_change,
    CBT_Exposure_M =
      cbt_tax,
    Low_Spending_Tax_M =
      low_spending_tax
  )
  
  list(
    team = team,
    metrics = metrics
  )
}

negotiation_scores <- function(
    policy,
    metrics
) {
  payroll_equality_score <-
    clamp(
      50 +
        (
          base_gini -
            metrics$gini
        ) *
        250,
      0,
      100
    )
  
  win_balance_score <-
    clamp(
      50 +
        metrics$competitive_balance_change *
        4,
      0,
      100
    )
  
  mlb_balance <-
    0.55 *
    win_balance_score +
    0.45 *
    payroll_equality_score
  
  mlb_club_cost <-
    clamp(
      60 -
        metrics$payroll_change /
        10,
      0,
      100
    )
  
  media_score <-
    ifelse(
      policy$central_media,
      90,
      45
    )
  
  player_share_alignment <-
    clamp(
      100 -
        abs(
          policy$player_revenue_share -
            50
        ) *
        10,
      0,
      100
    )
  
  mlb_revenue_structure <-
    0.60 *
    media_score +
    0.40 *
    player_share_alignment
  
  mlb_upper_alignment <-
    if (policy$upper_rule == "cap") {
      clamp(
        100 -
          abs(
            policy$upper_value -
              258.2
          ) *
          1.2,
        50,
        100
      )
    } else if (policy$upper_rule == "cbt") {
      55
    } else {
      30
    }
  
  mlb_lower_alignment <-
    if (policy$lower_rule == "floor") {
      clamp(
        100 -
          abs(
            policy$lower_value -
              180.2
          ) *
          1.2,
        50,
        100
      )
    } else if (policy$lower_rule == "tax") {
      60
    } else {
      30
    }
  
  mlb_free_agency_alignment <-
    ifelse(
      policy$free_agency ==
        "5_age30",
      90,
      55
    )
  
  mlb_qo_alignment <-
    ifelse(
      policy$qualifying_offer,
      45,
      90
    )
  
  mlb_policy_alignment <-
    mean(
      c(
        mlb_upper_alignment,
        mlb_lower_alignment,
        mlb_free_agency_alignment,
        mlb_qo_alignment
      )
    )
  
  mlb_score <-
    0.30 *
    mlb_balance +
    0.25 *
    mlb_club_cost +
    0.20 *
    mlb_revenue_structure +
    0.25 *
    mlb_policy_alignment
  
  mlbpa_compensation <-
    clamp(
      50 +
        metrics$player_comp_change /
        10,
      0,
      100
    )
  
  mlbpa_market_freedom <-
    if (policy$upper_rule == "cap") {
      15
    } else if (policy$upper_rule == "cbt") {
      70
    } else {
      100
    }
  
  under2_score <-
    clamp(
      (
        (
          policy$minimum_salary_under2 -
            0.78
        ) /
          (
            1.50 -
              0.78
          )
      ) *
        100,
      0,
      100
    )
  
  plus2_score <-
    clamp(
      (
        (
          policy$minimum_salary_2plus -
            0.78
        ) /
          (
            1.50 -
              0.78
          )
      ) *
        100,
      0,
      100
    )
  
  prearb_score <-
    clamp(
      (
        (
          policy$prearb_pool -
            50
        ) /
          100
      ) *
        100,
      0,
      100
    )
  
  mlbpa_early_pay <-
    0.35 *
    under2_score +
    0.35 *
    plus2_score +
    0.30 *
    prearb_score
  
  arbitration_score <-
    ifelse(
      policy$arbitration == "2",
      90,
      55
    )
  
  free_agency_score <-
    ifelse(
      policy$free_agency ==
        "5_age30",
      90,
      55
    )
  
  qo_score <-
    ifelse(
      policy$qualifying_offer,
      45,
      90
    )
  
  mlbpa_player_rights <-
    mean(
      c(
        arbitration_score,
        free_agency_score,
        qo_score
      )
    )
  
  lower_spending_score <-
    if (policy$lower_rule == "floor") {
      90
    } else if (policy$lower_rule == "tax") {
      75
    } else {
      40
    }
  
  required_spending_score <-
    clamp(
      40 +
        policy$required_spending *
        0.60,
      0,
      100
    )
  
  revenue_sharing_score <-
    clamp(
      40 +
        policy$revenue_sharing *
        1.20,
      0,
      100
    )
  
  mlbpa_spending_incentives <-
    mean(
      c(
        lower_spending_score,
        required_spending_score,
        revenue_sharing_score
      )
    )
  
  mlbpa_score <-
    0.30 *
    mlbpa_compensation +
    0.25 *
    mlbpa_market_freedom +
    0.15 *
    mlbpa_early_pay +
    0.20 *
    mlbpa_player_rights +
    0.10 *
    mlbpa_spending_incentives
  
  mlb_score <-
    clamp(
      mlb_score,
      0,
      100
    )
  
  mlbpa_score <-
    clamp(
      mlbpa_score,
      0,
      100
    )
  
  compromise_score <-
    min(
      mlb_score,
      mlbpa_score
    )
  
  support_gap <-
    abs(
      mlb_score -
        mlbpa_score
    )
  
  negotiation_viability <-
    clamp(
      compromise_score -
        0.20 *
        support_gap,
      0,
      100
    )
  
  list(
    mlb = mlb_score,
    mlbpa = mlbpa_score,
    compromise = compromise_score,
    viability = negotiation_viability,
    gap = support_gap,
    
    mlb_components =
      tibble(
        Component =
          c(
            "Competitive balance and payroll compression",
            "Club payroll and cost impact",
            "Revenue structure and media",
            "Alignment with MLB negotiating positions"
          ),
        Weight =
          c(
            30,
            25,
            20,
            25
          ),
        Score =
          c(
            mlb_balance,
            mlb_club_cost,
            mlb_revenue_structure,
            mlb_policy_alignment
          )
      ),
    
    mlbpa_components =
      tibble(
        Component =
          c(
            "Modeled player compensation",
            "Player labor-market freedom",
            "Minimum salaries and Pre-Arbitration Bonus Program",
            "Salary arbitration, free agency and Draft Pick Compensation",
            "Spending and revenue-sharing incentives"
          ),
        Weight =
          c(
            30,
            25,
            15,
            20,
            10
          ),
        Score =
          c(
            mlbpa_compensation,
            mlbpa_market_freedom,
            mlbpa_early_pay,
            mlbpa_player_rights,
            mlbpa_spending_incentives
          )
      )
  )
}

policy_label <- function(policy) {
  upper <-
    switch(
      policy$upper_rule,
      "cap" = "Salary Cap",
      "cbt" = "Competitive Balance Tax (CBT)",
      "none" = "No Upper Payroll Restriction"
    )
  
  lower <-
    switch(
      policy$lower_rule,
      "floor" = "Payroll Floor",
      "tax" = "Low-Spending Tax",
      "none" = "No Lower Payroll Restriction"
    )
  
  paste0(
    upper,
    " + ",
    lower
  )
}

ui <- fluidPage(
  
  tags$head(
    tags$style(
      HTML("
        html, body {
          height: 100%;
          margin: 0;
          overflow: hidden;
          background: #f5f6f8;
        }

        .container-fluid {
          padding: 0;
          height: 100vh;
        }

        .app-header {
          height: 95px;
          padding: 16px 28px;
          background: white;
          border-bottom: 1px solid #dddddd;
        }

        .app-title {
          font-size: 28px;
          font-weight: 700;
        }

        .app-subtitle {
          color: #666666;
          margin-top: 4px;
          font-size: 14px;
        }

        .dashboard-row {
          height: calc(100vh - 95px);
          margin: 0;
        }

        .control-col {
          height: 100%;
          overflow-y: auto;
          padding: 18px 20px 80px 20px;
          background: white;
          border-right: 1px solid #dddddd;
        }

        .results-col {
          height: 100%;
          overflow-y: auto;
          padding: 18px 28px 90px 28px;
        }

        .control-card {
          border: 1px solid #dddddd;
          border-radius: 9px;
          padding: 15px;
          margin-bottom: 16px;
          background: #fafafa;
        }

        .preset-box {
          border: 2px solid #333333;
          border-radius: 9px;
          padding: 15px;
          margin-bottom: 16px;
          background: white;
        }

        .metric {
          border: 1px solid #dddddd;
          border-radius: 9px;
          padding: 14px;
          margin-bottom: 15px;
          background: white;
          min-height: 125px;
        }

        .metric-label {
          font-size: 12px;
          font-weight: 700;
          text-transform: uppercase;
          color: #555555;
        }

        .metric-value {
          font-size: 25px;
          font-weight: 700;
          margin-top: 5px;
          overflow-wrap: anywhere;
        }

        .metric-help {
          font-size: 12px;
          color: #666666;
          margin-top: 7px;
          line-height: 1.4;
        }

        .section-title {
          font-size: 19px;
          font-weight: 700;
          margin-bottom: 12px;
        }

        .best-box {
          border: 2px solid #333333;
          border-radius: 10px;
          padding: 20px;
          background: white;
          margin: 15px 0;
        }

        .best-title {
          font-size: 27px;
          font-weight: 700;
          margin-bottom: 15px;
        }

        .deal-section {
          border-top: 1px solid #dddddd;
          padding-top: 12px;
          margin-top: 12px;
        }

        .deal-row {
          padding: 6px 0;
          font-size: 15px;
        }

        .plain-box {
          background: #f7f7f7;
          border-left: 4px solid #777777;
          padding: 13px 16px;
          margin: 14px 0;
        }

        .important-box {
          background: white;
          border: 2px solid #555555;
          border-radius: 9px;
          padding: 16px;
          margin: 14px 0;
        }

        .model-details {
          background: white;
          border: 1px solid #dddddd;
          border-radius: 8px;
          margin-bottom: 12px;
          padding: 12px 15px;
        }

        .model-details summary {
          cursor: pointer;
          font-size: 18px;
          font-weight: 700;
        }

        .formula-box {
          background: #f7f7f7;
          border: 1px solid #dddddd;
          border-radius: 8px;
          padding: 7px 12px;
          margin: 12px 0;
          overflow-x: auto;
        }

        .model-flow {
          display: flex;
          align-items: center;
          flex-wrap: wrap;
          gap: 8px;
          margin: 18px 0;
        }

        .flow-box {
          border: 1px solid #bbbbbb;
          border-radius: 8px;
          padding: 10px 14px;
          background: white;
          font-weight: 700;
        }

        .flow-arrow {
          font-size: 22px;
          font-weight: 700;
        }

        .small-note {
          color: #666666;
          font-size: 12px;
        }

        .btn {
          margin-right: 5px;
          margin-bottom: 5px;
        }

        @media (max-width: 900px) {
          html, body {
            overflow: auto;
          }

          .dashboard-row {
            height: auto;
          }

          .control-col,
          .results-col {
            height: auto;
            overflow: visible;
          }
        }
      ")
    )
  ),
  
  div(
    class = "app-header",
    
    div(
      class = "app-title",
      "Build Your Own MLB CBA"
    ),
    
    div(
      class = "app-subtitle",
      "Independent sports economics research | 2026 team baseline | November 19, 2026 policy snapshot" , tags$p(class="small-note", "2026 opening-day payroll and season win rates; 2026 revenue is a Model 5A estimate. Win rates are normalized to a 162-game league schedule. Historical regressions remain unchanged.")
    )
  ),
  
  fluidRow(
    class = "dashboard-row",
    
    column(
      width = 4,
      class = "control-col",
      
      div(
        class = "preset-box",
        
        div(
          class = "section-title",
          "Load a CBA Setup"
        ),
        
        actionButton(
          "load_current",
          "Current CBA"
        ),
        
        actionButton(
          "load_mlb",
          "MLB Proposal (Nov. 19 snapshot)"
        ),
        
        actionButton(
          "reset_inputs",
          "Reset"
        ),
        
        p(
          class = "small-note",
          "Load a starting system, then change any rule you want."
        )
      ),
      
      div(
        class = "control-card",
        
        div(
          class = "section-title",
          "1. High-Payroll Rule"
        ),
        
        selectInput(
          "upper_rule",
          NULL,
          choices =
            c(
              "Salary Cap" = "cap",
              "Competitive Balance Tax (CBT)" = "cbt",
              "No Upper Payroll Restriction" = "none"
            ),
          selected = "cbt"
        ),
        
        conditionalPanel(
          condition = "input.upper_rule == 'cap'",
          
          sliderInput(
            "cap_value",
            "Salary Cap ($M)",
            min = 180,
            max = 400,
            value = 258.2,
            step = 1
          )
        ),
        
        conditionalPanel(
          condition = "input.upper_rule == 'cbt'",
          
          sliderInput(
            "cbt_value",
            "CBT Threshold ($M)",
            min = 180,
            max = 350,
            value = 244,
            step = 1
          ),
          
          sliderInput(
            "cbt_rate",
            "CBT Rate (%)",
            min = 0,
            max = 100,
            value = 20,
            step = 5
          )
        )
      ),
      
      div(
        class = "control-card",
        
        div(
          class = "section-title",
          "2. Low-Payroll Rule"
        ),
        
        selectInput(
          "lower_rule",
          NULL,
          choices =
            c(
              "Payroll Floor" = "floor",
              "Low-Spending Tax" = "tax",
              "No Lower Payroll Restriction" = "none"
            ),
          selected = "none"
        ),
        
        conditionalPanel(
          condition = "input.lower_rule == 'floor'",
          
          sliderInput(
            "floor_value",
            "Payroll Floor ($M)",
            min = 50,
            max = 220,
            value = 180.2,
            step = 1
          )
        ),
        
        conditionalPanel(
          condition = "input.lower_rule == 'tax'",
          
          sliderInput(
            "low_benchmark",
            "Low-Payroll Benchmark ($M)",
            min = 50,
            max = 220,
            value = 150,
            step = 1
          ),
          
          sliderInput(
            "low_tax_rate",
            "Low-Spending Tax Rate (%)",
            min = 0,
            max = 100,
            value = 25,
            step = 5
          )
        )
      ),
      
      div(
        class = "control-card",
        
        div(
          class = "section-title",
          "3. Revenue Structure"
        ),
        
        sliderInput(
          "revenue_sharing",
          "Revenue Sharing (%)",
          min = 0,
          max = 50,
          value = 20,
          step = 5
        ),
        
        sliderInput(
          "required_spending",
          "Revenue-Sharing Transfer Required for Payroll (%)",
          min = 0,
          max = 100,
          value = 50,
          step = 5
        ),
        
        checkboxInput(
          "central_media",
          "Centralize Media Revenues",
          value = FALSE
        ),
        
        sliderInput(
          "player_revenue_share",
          "Baseball Revenue Going to Players (%)",
          min = 40,
          max = 60,
          value = 50,
          step = 1
        )
      ),
      
      div(
        class = "control-card",
        
        div(
          class = "section-title",
          "4. Player Pay"
        ),
        
        sliderInput(
          "minimum_salary_under2",
          "Minimum Salary: Under 2 Years of Major League Service ($M)",
          min = 0.78,
          max = 2,
          value = 0.90,
          step = 0.05
        ),
        
        sliderInput(
          "minimum_salary_2plus",
          "Minimum Salary: 2+ Years of Major League Service ($M)",
          min = 0.78,
          max = 2,
          value = 1.00,
          step = 0.05
        ),
        
        sliderInput(
          "prearb_pool",
          "Pre-Arbitration Bonus Pool ($M)",
          min = 50,
          max = 150,
          value = 65,
          step = 5
        ),
        
        p(
          class = "small-note",
          "Minimum salaries affect bargaining scores but are not mechanically added to club payroll because the project does not contain individual player service-time data."
        )
      ),
      
      div(
        class = "control-card",
        
        div(
          class = "section-title",
          "5. Player Rights"
        ),
        
        selectInput(
          "arbitration",
          "Salary Arbitration Eligibility",
          choices =
            c(
              "Generally Current Timing (~3 Years)" = "3",
              "Earlier Eligibility (~2 Years)" = "2"
            ),
          selected = "3"
        ),
        
        selectInput(
          "free_agency",
          "Free Agency / Period of Reserve",
          choices =
            c(
              "Generally 6 Years of Major League Service" = "6",
              "5 Years for Certain Age-30+ Players" = "5_age30"
            ),
          selected = "5_age30"
        ),
        
        checkboxInput(
          "qualifying_offer",
          "Keep Qualifying Offer / Draft Pick Compensation",
          value = FALSE
        ),
        
        p(
          class = "small-note",
          "Clubs can negotiate contract extensions with players at any time. These rules determine when an unsigned player can reach the open market."
        )
      ),
      
      div(
        class = "control-card",
        
        div(
          class = "section-title",
          "6. How Strongly Clubs React to Taxes"
        ),
        
        sliderInput(
          "behavior_response",
          NULL,
          min = 0.5,
          max = 1.5,
          value = 1,
          step = 0.1
        ),
        
        p(
          class = "small-note",
          "0.5 = weak response | 1.0 = medium | 1.5 = strong. Hard rules force payroll changes; taxes create incentives."
        )
      )
    ),
    
    column(
      width = 8,
      class = "results-col",
      
      tabsetPanel(
        
        tabPanel(
          "Results",
          
          br(),
          
          h2(
            textOutput("policy_name")
          ),
          
          fluidRow(
            
            column(
              3,
              metric_card(
                "Payroll Gini",
                "gini",
                "Measures inequality in club payrolls. Lower means payroll spending is distributed more evenly across MLB."
              )
            ),
            
            column(
              3,
              metric_card(
                "Win Total Spread",
                "win_spread",
                "Standard deviation of predicted club win totals. Lower means team records are closer together; higher means larger gaps between strong and weak clubs."
              )
            ),
            
            column(
              3,
              metric_card(
                "Competitive Balance Change",
                "balance_change",
                "Percentage change in Win Total Spread relative to 2026. Positive means the spread becomes smaller and competitive balance improves."
              )
            ),
            
            column(
              3,
              metric_card(
                "Modeled Player Compensation",
                "player_comp",
                "Total simulated club payroll plus the Pre-Arbitration Bonus Pool."
              )
            )
          ),
          
          fluidRow(
            
            column(
              3,
              metric_card(
                "Total Payroll Change",
                "payroll_change",
                "Change in combined MLB club payroll relative to the 2026 payroll baseline."
              )
            ),
            
            column(
              3,
              metric_card(
                "Predicted Revenue Change",
                "revenue_change",
                "One-season revenue change predicted through the payroll → winning → revenue model."
              )
            ),
            
            column(
              3,
              metric_card(
                "CBT Exposure",
                "cbt_exposure",
                "Modeled tax exposure for clubs remaining above the Competitive Balance Tax threshold."
              )
            ),
            
            column(
              3,
              metric_card(
                "Low-Spending Tax Exposure",
                "low_tax_exposure",
                "Modeled penalty exposure for clubs remaining below the low-payroll benchmark."
              )
            )
          ),
          
          h3("What Changed?"),
          
          uiOutput("what_changed"),
          
          h3("Payroll Change vs. Predicted Win Change"),
          
          p(
            "Hover over any dot to see the club and its exact model results."
          ),
          
          plotlyOutput(
            "payroll_plot",
            height = "500px"
          ),
          
          h3("Largest Predicted Changes"),
          
          DTOutput("impact_table")
        ),
        
        tabPanel(
          "Negotiation",
          
          br(),
          
          h2("Negotiation Analysis"),
          
          fluidRow(
            
            column(
              3,
              metric_card(
                "MLB Support",
                "mlb_score",
                "Weighted score based on competitive balance, club costs, revenue structure and alignment with MLB bargaining priorities."
              )
            ),
            
            column(
              3,
              metric_card(
                "MLBPA Support",
                "mlbpa_score",
                "Weighted score based on player compensation, labor-market freedom, pre-arbitration pay, player rights and spending incentives."
              )
            ),
            
            column(
              3,
              metric_card(
                "Compromise Score",
                "compromise_score",
                "Uses the weaker side's support because a CBA cannot be a strong compromise if either side strongly rejects it."
              )
            ),
            
            column(
              3,
              metric_card(
                "Modeled Negotiation Viability",
                "viability_score",
                "A model-based bargaining index that also penalizes large gaps between MLB and MLBPA support. It is not a literal probability of ratification."
              )
            )
          ),
          
          div(
            class = "important-box",
            
            h3(
              textOutput("negotiation_verdict")
            ),
            
            p(
              "These are structured bargaining indicators, not predictions of how individual owners or players will vote."
            )
          ),
          
          h3("How MLB's Score Is Built"),
          
          DTOutput("mlb_components"),
          
          h3("Why MLB Might Support or Oppose It"),
          
          uiOutput("mlb_reasons"),
          
          h3("How MLBPA's Score Is Built"),
          
          DTOutput("mlbpa_components"),
          
          h3("Why the MLBPA Might Support or Oppose It"),
          
          uiOutput("mlbpa_reasons")
        ),
        
        tabPanel(
          "Best Compromise",
          
          br(),
          
          h2(
            "Best Economically Strong, Negotiable Compromise"
          ),
          
          div(
            class = "important-box",
            
            p(
              strong("How it works:"),
              " The simulator first evaluates packages economically. It then removes packages with weak modeled support from either MLB or the MLBPA. Among the packages that remain reasonably negotiable, it chooses the strongest robust economic result."
            ),
            
            p(
              "The economic ranking does not automatically reward a package simply because it uses a Salary Cap, CBT, Payroll Floor or Low-Spending Tax."
            )
          ),
          
          actionButton(
            "find_best",
            "Run Best Compromise Search",
            class = "btn-primary"
          ),
          
          br(),
          br(),
          
          uiOutput("best_policy_box"),
          
          uiOutput("best_search_summary"),
          
          fluidRow(
            
            column(
              4,
              metric_card(
                "Policy Packages Tested",
                "best_packages",
                "Different combinations of high-payroll rules, low-payroll rules, revenue sharing and required payroll spending."
              )
            ),
            
            column(
              4,
              metric_card(
                "Assumptions per Package",
                "best_assumptions",
                "Each package is tested under three payroll-effect assumptions and three behavioral-response assumptions."
              )
            ),
            
            column(
              4,
              metric_card(
                "Total Simulations",
                "best_runs",
                "Total simulations used to identify the recommendation."
              )
            )
          ),
          
          fluidRow(
            
            column(
              3,
              metric_card(
                "Payroll Gini",
                "best_gini",
                "Payroll inequality under the recommended package."
              )
            ),
            
            column(
              3,
              metric_card(
                "Win Total Spread",
                "best_win_spread",
                "Predicted standard deviation of club win totals."
              )
            ),
            
            column(
              3,
              metric_card(
                "Competitive Balance Change",
                "best_balance_change",
                "Positive means club records are closer together than the 2026 baseline."
              )
            ),
            
            column(
              3,
              metric_card(
                "Modeled Player Compensation",
                "best_player_comp",
                "Total simulated payroll plus the selected Pre-Arbitration Bonus Pool."
              )
            )
          ),
          
          fluidRow(
            
            column(
              3,
              metric_card(
                "MLB Support",
                "best_mlb_support",
                "Modeled bargaining support from MLB and club interests."
              )
            ),
            
            column(
              3,
              metric_card(
                "MLBPA Support",
                "best_mlbpa_support",
                "Modeled bargaining support from the players' side."
              )
            ),
            
            column(
              3,
              metric_card(
                "Compromise Score",
                "best_compromise_score",
                "Uses the weaker side's support."
              )
            ),
            
            column(
              3,
              metric_card(
                "Modeled Negotiation Viability",
                "best_viability",
                "Model-based bargaining viability. This is not a literal probability that the CBA will be accepted."
              )
            )
          ),
          
          h3("Why the Model Chose It"),
          
          uiOutput("best_reason"),
          
          actionButton(
            "apply_best",
            "Apply Best Compromise to Controls"
          )
        ),
        
        tabPanel(
          "Compare",
          
          br(),
          
          h2(
            "Current CBA vs. MLB Proposal vs. Best Compromise"
          ),
          
          p(
            "The same economic model is used for all three systems."
          ),
          
          DTOutput("comparison_table"),
          
          p(
            class = "small-note",
            "Run Best Compromise before the recommended system appears in the third column."
          )
        ),
        
        tabPanel(
          "All 30 Clubs",
          
          br(),
          
          h2("All 30 MLB Clubs"),
          
          p(
            "Click a numeric column once to sort highest-to-lowest. Click it again to sort lowest-to-highest."
          ),
          
          DTOutput("team_table")
        ),
        
        tabPanel(
          "How the Model Works",
          
          br(),
          
          h2("How the MLB CBA Model Works"),
          
          div(
            class = "plain-box",
            
            strong("Research question:"),
            
            p(
              "How can Major League Baseball improve competitive balance while protecting player compensation and maintaining an efficient market for player labor?"
            )
          ),
          
          div(
            class = "model-flow",
            
            div(
              class = "flow-box",
              "Payroll"
            ),
            
            div(
              class = "flow-arrow",
              "→"
            ),
            
            div(
              class = "flow-box",
              "Winning"
            ),
            
            div(
              class = "flow-arrow",
              "→"
            ),
            
            div(
              class = "flow-box",
              "Revenue"
            ),
            
            div(
              class = "flow-arrow",
              "→"
            ),
            
            div(
              class = "flow-box",
              "CBA Policy"
            )
          ),
          
          tags$details(
            class = "model-details",
            
            tags$summary(
              "Model 1 — Payroll → Winning"
            ),
            
            p(
              "Model 1 estimates the historical relationship between club payroll and winning."
            ),
            
            p(
              "The dataset covers 2011–2025. The shortened 2020 season is excluded from the main regression."
            ),
            
            h4("Relative Payroll"),
            
            formula_box(
              "Relative\\ Payroll=\\frac{Club\\ Payroll}{League\\ Average\\ Payroll}"
            ),
            
            p(
              "A Relative Payroll of 1.50 means a club spends 50% more than the league average."
            ),
            
            h4("Adjusted Payroll"),
            
            formula_box(
              "Adjusted\\ Payroll=\\ln(Relative\\ Payroll)"
            ),
            
            p(
              "The logarithm represents diminishing marginal returns. The same dollar increase is a much larger percentage payroll increase for a low-payroll club than a high-payroll club."
            ),
            
            h4("Regression"),
            
            formula_box(
              "WinPct_{it}=\\beta_0+\\beta_1AdjustedPayroll_{it}+\\beta_2PriorWinPct_{it}+Team_i+Year_t+\\epsilon_{it}"
            ),
            
            p(
              "The estimated Adjusted Payroll coefficient is approximately 0.0274. Its p-value is approximately 0.060, so the relationship should be treated as suggestive rather than definitive causal proof."
            ),
            
            formula_box(
              "\\Delta WinPct=0.0273665\\left[\\ln(NewRelativePayroll)-\\ln(CurrentRelativePayroll)\\right]"
            ),
            
            formula_box(
              "\\Delta Wins=\\Delta WinPct\\times162"
            )
          ),
          
          tags$details(
            class = "model-details",
            
            tags$summary(
              "Model 2 — Winning → Revenue"
            ),
            
            p(
              "Model 2 estimates the historical relationship between winning and club revenue."
            ),
            
            p(
              "The dataset covers 2017–2025."
            ),
            
            formula_box(
              "AdjustedRevenue_{it}=\\beta_0+\\beta_1WinPct_{it}+\\beta_2PriorRevenue_{it}+Team_i+Year_t+\\epsilon_{it}"
            ),
            
            p(
              "The estimated winning-percentage coefficient is approximately 0.4535."
            ),
            
            formula_box(
              "RevenueChange=CurrentRevenue\\left(e^{0.4535\\times\\Delta WinPct}-1\\right)"
            ),
            
            p(
              "The simulator therefore uses the chain payroll change → predicted win change → predicted revenue change."
            ),
            
            p(
              "This does not fully capture playoff value, sponsorships, long-term fan growth, franchise value or other strategic benefits of winning."
            )
          ),
          
          tags$details(
            class = "model-details",
            
            tags$summary(
              "Model 3 — Payroll Efficiency"
            ),
            
            formula_box(
              "Relative\\ Winning=\\frac{WinPct}{0.500}"
            ),
            
            formula_box(
              "Payroll\\ Efficiency=\\frac{Relative\\ Winning}{Relative\\ Payroll}"
            ),
            
            p(
              "A value above 1.00 means a club produced more winning relative to its payroll. A value below 1.00 means less winning relative to payroll."
            ),
            
            p(
              "Efficiency is not the same as overall success. A low-payroll club can be efficient without being one of MLB's best teams."
            ),
            
            formula_box(
              "PredictedWinsFrom25M=0.0273665\\left[\\ln\\left(\\frac{Payroll+25}{LeagueAverage}\\right)-\\ln\\left(\\frac{Payroll}{LeagueAverage}\\right)\\right]\\times162"
            ),
            
            p(
              "This measures the diminishing predicted return to another $25M in payroll."
            )
          ),
          
          tags$details(
            class = "model-details",
            
            tags$summary(
              "Model 4 — CBA Policy Simulation"
            ),
            
            h4("Salary Cap"),
            
            formula_box(
              "NewPayroll=\\min(CurrentPayroll,SalaryCap)"
            ),
            
            h4("Payroll Floor"),
            
            formula_box(
              "NewPayroll=\\max(CurrentPayroll,PayrollFloor)"
            ),
            
            h4("Competitive Balance Tax"),
            
            formula_box(
              "Response=TaxRate\\times BehavioralResponse"
            ),
            
            formula_box(
              "NewPayroll=Payroll-(ExcessAboveCBT\\times Response)"
            ),
            
            h4("Low-Spending Tax"),
            
            formula_box(
              "NewPayroll=Payroll+(GapBelowBenchmark\\times Response)"
            ),
            
            p(
              "Hard rules force payroll changes. Taxes create incentives, so the Behavioral Response setting controls how strongly clubs react."
            )
          ),
          
          tags$details(
            class = "model-details",
            
            tags$summary(
              "Revenue Sharing"
            ),
            
            formula_box(
              "Contribution_i=Revenue_i\\times RevenueSharingRate"
            ),
            
            formula_box(
              "LeaguePool=\\sum Contribution_i"
            ),
            
            formula_box(
              "NetTransfer_i=EqualShare-Contribution_i"
            ),
            
            formula_box(
              "RequiredPayrollIncrease=PositiveNetTransfer\\times RequiredPayrollShare"
            ),
            
            p(
              "This is a simplified revenue-sharing model because MLB's full internal revenue-sharing calculations are not public."
            )
          ),
          
          tags$details(
            class = "model-details",
            
            tags$summary(
              "Why Wins Are Zero-Sum"
            ),
            
            p(
              "Every MLB win has a corresponding loss, so the league cannot create wins overall."
            ),
            
            formula_box(
              "AdjustedChange_i=RawChange_i-AverageRawChange"
            ),
            
            p(
              "Subtracting the league-average raw change keeps total predicted league wins approximately unchanged."
            )
          ),
          
          tags$details(
            class = "model-details",
            
            tags$summary(
              "Win Total Spread"
            ),
            
            formula_box(
              "WinTotalSpread=SD(PredictedTeamWins)"
            ),
            
            p(
              "Win Total Spread is the standard deviation of predicted team win totals across MLB."
            ),
            
            p(
              "Lower values mean teams are clustered more closely around the league-average win total. Higher values mean larger differences between strong and weak clubs."
            ),
            
            p(
              paste0(
                "The 2026 baseline in this project is ",
                fmt2(
                  baseline_win_spread
                ),
                " wins."
              )
            ),
            
            p(
              "For example, a Win Total Spread of 10.80 means a typical club is roughly 10.8 wins away from the league-average win total."
            )
          ),
          
          tags$details(
            class = "model-details",
            
            tags$summary(
              "Competitive Balance Change"
            ),
            
            formula_box(
              "CompetitiveBalanceChange=\\frac{BaselineWinSpread-NewWinSpread}{BaselineWinSpread}\\times100"
            ),
            
            p(
              "Competitive Balance Change measures how much the spread of team records changes relative to the 2026 baseline."
            ),
            
            p(
              "A positive number means Win Total Spread becomes smaller and club records become closer together."
            ),
            
            p(
              "A negative number means Win Total Spread becomes larger and competitive balance gets worse."
            ),
            
            p(
              "Example: +5.2% means the spread of predicted team wins is 5.2% smaller than it was in the 2026 baseline."
            )
          ),
          
          tags$details(
            class = "model-details",
            
            tags$summary(
              "Player Pay, Service Time and Contract Extensions"
            ),
            
            p(
              "The simulator uses standard MLB terminology including Major League service, pre-arbitration players, salary arbitration and free agency."
            ),
            
            p(
              "Clubs can negotiate contract extensions with players at any time. Service-time rules determine when a player can reach the open market if the player has not signed an extension that changes that path."
            ),
            
            p(
              "Because the project uses team-level data rather than individual player data, minimum salaries, arbitration timing and free-agency timing affect bargaining scores but are not mechanically converted into exact team payroll changes."
            ),
            
            formula_box(
              "ModeledPlayerCompensation=TotalClubPayroll+PreArbitrationBonusPool"
            )
          ),
          
          tags$details(
            class = "model-details",
            
            tags$summary(
              "How Best Compromise Works"
            ),
            
            p(
              "The recommendation engine searches different high-payroll rules, low-payroll rules, revenue-sharing rates and required payroll-spending rates."
            ),
            
            p(
              "Your selected Player Pay and Player Rights settings remain fixed during the search."
            ),
            
            formula_box(
              "13\\ Upper\\ Structures\\times13\\ Lower\\ Structures\\times3\\ RevenueSharing\\ Rates\\times3\\ Spending\\ Rates=1,521"
            ),
            
            formula_box(
              "3\\ Payroll\\ Effects\\times3\\ Behavioral\\ Responses=9\\ Assumptions"
            ),
            
            formula_box(
              "1,521\\times9=13,689\\ Simulations"
            ),
            
            h4("Stage 1: Economic evaluation"),
            
            p(
              "Every package is evaluated using Competitive Balance Change, modeled player compensation change and direct club financial effect."
            ),
            
            p(
              "No automatic economic bonus is given simply because the package uses a Salary Cap, CBT, Payroll Floor or Low-Spending Tax."
            ),
            
            h4("Stage 2: Negotiation feasibility"),
            
            p(
              "Each package then receives separate MLB and MLBPA support scores."
            ),
            
            p(
              "Packages with weak support from one side are removed before the final recommendation is selected."
            )
          ),
          
          tags$details(
            class = "model-details",
            
            tags$summary(
              "MLB Support"
            ),
            
            tags$ul(
              tags$li(
                "30% — Competitive balance and payroll compression"
              ),
              tags$li(
                "25% — Club payroll and cost impact"
              ),
              tags$li(
                "20% — Revenue structure and media centralization"
              ),
              tags$li(
                "25% — Alignment with MLB negotiating positions"
              )
            )
          ),
          
          tags$details(
            class = "model-details",
            
            tags$summary(
              "MLBPA Support"
            ),
            
            tags$ul(
              tags$li(
                "30% — Modeled player compensation"
              ),
              tags$li(
                "25% — Player labor-market freedom"
              ),
              tags$li(
                "15% — Minimum salaries and Pre-Arbitration Bonus Program"
              ),
              tags$li(
                "20% — Salary arbitration, free agency and Draft Pick Compensation"
              ),
              tags$li(
                "10% — Spending and revenue-sharing incentives"
              )
            )
          ),
          
          tags$details(
            class = "model-details",
            
            tags$summary(
              "Compromise Score and Negotiation Viability"
            ),
            
            formula_box(
              "CompromiseScore=\\min(MLBSupport,MLBPASupport)"
            ),
            
            p(
              "The weaker side determines the Compromise Score because both sides must approve a CBA."
            ),
            
            formula_box(
              "NegotiationViability=CompromiseScore-0.20\\times|MLBSupport-MLBPASupport|"
            ),
            
            p(
              "Negotiation Viability also penalizes a large gap between the two sides. An 80/80 proposal therefore performs better than a 55/100 proposal."
            ),
            
            p(
              "This is a heuristic negotiation index, not an empirically calibrated probability of ratification."
            )
          ),
          
          tags$details(
            class = "model-details",
            
            tags$summary("Limitations"),
            
            p(
              "Payroll does not guarantee winning. Injuries, player development, trades, roster construction and luck matter."
            ),
            
            p(
              "The regression models show historical relationships and do not prove that every simulated payroll change will cause the exact predicted change in wins."
            ),
            
            p(
              "The public team-level datasets cannot fully model individual player contracts, service time, extensions, arbitration cases or free-agent decisions."
            ),
            
            p(
              "Revenue sharing and media economics are simplified because complete internal MLB financial data are not public."
            ),
            
            p(
              "The simulator is best understood as a policy-comparison and decision-support tool rather than an exact prediction machine."
            )
          )
        ),
        
        tabPanel(
          "Learn",
          
          br(),
          
          h2("MLB CBA Terms"),
          
          h3("Competitive Balance Tax (CBT)"),
          
          p(
            "A tax system applied to clubs with CBT payroll above a specified threshold. It is often called the luxury tax."
          ),
          
          h3("Salary Cap"),
          
          p(
            "A hard maximum payroll under a cap system."
          ),
          
          h3("Payroll Floor"),
          
          p(
            "A minimum payroll that clubs must reach."
          ),
          
          h3("Pre-Arbitration Player"),
          
          p(
            "A player who has not yet reached salary-arbitration eligibility."
          ),
          
          h3("Pre-Arbitration Bonus Program"),
          
          p(
            "A system that provides additional compensation to eligible pre-arbitration players."
          ),
          
          h3("Major League Service"),
          
          p(
            "The service-time system used to determine eligibility for several player rights, including salary arbitration and free agency."
          ),
          
          h3("Salary Arbitration"),
          
          p(
            "A salary-setting process that gives eligible players more leverage before free agency."
          ),
          
          h3("Free Agency"),
          
          p(
            "The point at which an eligible player can negotiate with clubs throughout MLB. Clubs may negotiate extensions with their own players before free agency."
          ),
          
          h3("Qualifying Offer / Draft Pick Compensation"),
          
          p(
            "A free-agent system that can create Draft pick consequences when a player rejects a qualifying offer and signs elsewhere."
          ),
          
          h3("Revenue Sharing"),
          
          p(
            "A system that redistributes some club revenue across MLB."
          ),
          
          h3("PPI"),
          
          p(
            "Prospect Promotion Incentive. A system designed to reward clubs for promoting certain top prospects without delaying their Major League service."
          ),
          
          h3("40-Man Roster"),
          
          p(
            "The larger roster that protects players from certain transactions and establishes eligibility for the active Major League roster."
          ),
          
          h3("Option"),
          
          p(
            "A transaction that allows a club to send an eligible player to the Minor Leagues while keeping that player on the 40-man roster."
          ),
          
          h3("Rule 5 Draft"),
          
          p(
            "A Draft that allows clubs to select certain eligible players who were not protected on another club's 40-man roster."
          )
        )
      )
    )
  )
)

server <- function(
    input,
    output,
    session
) {
  
  current_policy <- reactive({
    
    upper_value <-
      if (input$upper_rule == "cap") {
        input$cap_value
      } else if (input$upper_rule == "cbt") {
        input$cbt_value
      } else {
        NA_real_
      }
    
    upper_tax_rate <-
      if (input$upper_rule == "cbt") {
        input$cbt_rate
      } else {
        0
      }
    
    lower_value <-
      if (input$lower_rule == "floor") {
        input$floor_value
      } else if (input$lower_rule == "tax") {
        input$low_benchmark
      } else {
        NA_real_
      }
    
    lower_tax_rate <-
      if (input$lower_rule == "tax") {
        input$low_tax_rate
      } else {
        0
      }
    
    list(
      upper_rule = input$upper_rule,
      upper_value = upper_value,
      upper_tax_rate = upper_tax_rate,
      lower_rule = input$lower_rule,
      lower_value = lower_value,
      lower_tax_rate = lower_tax_rate,
      revenue_sharing = input$revenue_sharing,
      required_spending = input$required_spending,
      central_media = input$central_media,
      player_revenue_share = input$player_revenue_share,
      minimum_salary_under2 = input$minimum_salary_under2,
      minimum_salary_2plus = input$minimum_salary_2plus,
      prearb_pool = input$prearb_pool,
      arbitration = input$arbitration,
      free_agency = input$free_agency,
      qualifying_offer = input$qualifying_offer
    )
  })
  
  observe({
    
    if (
      input$upper_rule == "cap" &&
      input$lower_rule == "floor"
    ) {
      
      req(
        input$cap_value,
        input$floor_value
      )
      
      if (
        input$floor_value >=
        input$cap_value
      ) {
        
        updateSliderInput(
          session,
          "cap_value",
          value =
            min(
              400,
              input$floor_value + 5
            )
        )
      }
    }
  })
  
  simulation <- reactive({
    
    simulate_policy(
      current_policy(),
      payroll_coef = payroll_effect,
      behavior_multiplier = input$behavior_response,
      full = TRUE
    )
  })
  
  scores <- reactive({
    
    negotiation_scores(
      current_policy(),
      simulation()$metrics
    )
  })
  
  best_result <- reactiveVal(NULL)
  
  observeEvent(
    input$load_current,
    {
      
      p <- current_cba_policy()
      
      updateSelectInput(
        session,
        "upper_rule",
        selected = p$upper_rule
      )
      
      updateSliderInput(
        session,
        "cbt_value",
        value = p$upper_value
      )
      
      updateSliderInput(
        session,
        "cbt_rate",
        value = p$upper_tax_rate
      )
      
      updateSelectInput(
        session,
        "lower_rule",
        selected = p$lower_rule
      )
      
      updateSliderInput(
        session,
        "revenue_sharing",
        value = p$revenue_sharing
      )
      
      updateSliderInput(
        session,
        "required_spending",
        value = p$required_spending
      )
      
      updateCheckboxInput(
        session,
        "central_media",
        value = p$central_media
      )
      
      updateSliderInput(
        session,
        "player_revenue_share",
        value = p$player_revenue_share
      )
      
      updateSliderInput(
        session,
        "minimum_salary_under2",
        value = p$minimum_salary_under2
      )
      
      updateSliderInput(
        session,
        "minimum_salary_2plus",
        value = p$minimum_salary_2plus
      )
      
      updateSliderInput(
        session,
        "prearb_pool",
        value = p$prearb_pool
      )
      
      updateSelectInput(
        session,
        "arbitration",
        selected = p$arbitration
      )
      
      updateSelectInput(
        session,
        "free_agency",
        selected = p$free_agency
      )
      
      updateCheckboxInput(
        session,
        "qualifying_offer",
        value = p$qualifying_offer
      )
    }
  )
  
  observeEvent(
    input$load_mlb,
    {
      
      p <- mlb_proposal_policy()
      
      updateSelectInput(
        session,
        "upper_rule",
        selected = p$upper_rule
      )
      
      updateSliderInput(
        session,
        "cap_value",
        value = p$upper_value
      )
      
      updateSelectInput(
        session,
        "lower_rule",
        selected = p$lower_rule
      )
      
      updateSliderInput(
        session,
        "floor_value",
        value = p$lower_value
      )
      
      updateSliderInput(
        session,
        "revenue_sharing",
        value = p$revenue_sharing
      )
      
      updateSliderInput(
        session,
        "required_spending",
        value = p$required_spending
      )
      
      updateCheckboxInput(
        session,
        "central_media",
        value = p$central_media
      )
      
      updateSliderInput(
        session,
        "player_revenue_share",
        value = p$player_revenue_share
      )
      
      updateSliderInput(
        session,
        "minimum_salary_under2",
        value = p$minimum_salary_under2
      )
      
      updateSliderInput(
        session,
        "minimum_salary_2plus",
        value = p$minimum_salary_2plus
      )
      
      updateSliderInput(
        session,
        "prearb_pool",
        value = p$prearb_pool
      )
      
      updateSelectInput(
        session,
        "arbitration",
        selected = p$arbitration
      )
      
      updateSelectInput(
        session,
        "free_agency",
        selected = p$free_agency
      )
      
      updateCheckboxInput(
        session,
        "qualifying_offer",
        value = p$qualifying_offer
      )
    }
  )
  
  observeEvent(
    input$reset_inputs,
    {
      
      updateSelectInput(
        session,
        "upper_rule",
        selected = "cbt"
      )
      
      updateSliderInput(
        session,
        "cbt_value",
        value = 244
      )
      
      updateSliderInput(
        session,
        "cbt_rate",
        value = 20
      )
      
      updateSelectInput(
        session,
        "lower_rule",
        selected = "none"
      )
      
      updateSliderInput(
        session,
        "revenue_sharing",
        value = 20
      )
      
      updateSliderInput(
        session,
        "required_spending",
        value = 50
      )
      
      updateCheckboxInput(
        session,
        "central_media",
        value = FALSE
      )
      
      updateSliderInput(
        session,
        "player_revenue_share",
        value = 50
      )
      
      updateSliderInput(
        session,
        "minimum_salary_under2",
        value = 0.90
      )
      
      updateSliderInput(
        session,
        "minimum_salary_2plus",
        value = 1.00
      )
      
      updateSliderInput(
        session,
        "prearb_pool",
        value = 65
      )
      
      updateSelectInput(
        session,
        "arbitration",
        selected = "3"
      )
      
      updateSelectInput(
        session,
        "free_agency",
        selected = "5_age30"
      )
      
      updateCheckboxInput(
        session,
        "qualifying_offer",
        value = FALSE
      )
      
      updateSliderInput(
        session,
        "behavior_response",
        value = 1
      )
    }
  )
  
  observeEvent(
    input$find_best,
    {
      
      fixed_terms <- current_policy()
      
      upper_candidates <-
        bind_rows(
          tibble(
            upper_rule = "cap",
            upper_value =
              c(
                220,
                250,
                280
              ),
            upper_tax_rate = 0
          ),
          
          tidyr::crossing(
            upper_rule = "cbt",
            upper_value =
              c(
                220,
                250,
                280
              ),
            upper_tax_rate =
              c(
                20,
                40,
                60
              )
          ),
          
          tibble(
            upper_rule = "none",
            upper_value = NA_real_,
            upper_tax_rate = 0
          )
        )
      
      lower_candidates <-
        bind_rows(
          tibble(
            lower_rule = "floor",
            lower_value =
              c(
                120,
                150,
                180
              ),
            lower_tax_rate = 0
          ),
          
          tidyr::crossing(
            lower_rule = "tax",
            lower_value =
              c(
                120,
                150,
                180
              ),
            lower_tax_rate =
              c(
                20,
                40,
                60
              )
          ),
          
          tibble(
            lower_rule = "none",
            lower_value = NA_real_,
            lower_tax_rate = 0
          )
        )
      
      candidates <-
        merge(
          upper_candidates,
          lower_candidates,
          by = NULL
        ) %>%
        tidyr::crossing(
          revenue_sharing =
            c(
              10,
              20,
              30
            ),
          required_spending =
            c(
              25,
              50,
              75
            )
        ) %>%
        filter(
          !(
            upper_rule == "cap" &
              lower_rule == "floor" &
              upper_value <= lower_value
          )
        ) %>%
        mutate(
          candidate_id =
            row_number()
        )
      
      payroll_low <-
        max(
          0.001,
          payroll_effect -
            payroll_effect_se
        )
      
      payroll_high <-
        payroll_effect +
        payroll_effect_se
      
      behavior_low <-
        max(
          0.25,
          input$behavior_response *
            0.75
        )
      
      behavior_high <-
        min(
          2,
          input$behavior_response *
            1.25
        )
      
      assumptions <-
        tidyr::crossing(
          payroll_coef =
            c(
              payroll_low,
              payroll_effect,
              payroll_high
            ),
          behavior =
            c(
              behavior_low,
              input$behavior_response,
              behavior_high
            )
        ) %>%
        mutate(
          assumption_id =
            row_number()
        )
      
      result_rows <-
        withProgress(
          message = "Testing CBA packages...",
          value = 0,
          {
            
            lapply(
              seq_len(
                nrow(candidates)
              ),
              function(i) {
                
                candidate <-
                  candidates[
                    i,
                  ]
                
                policy <-
                  fixed_terms
                
                policy$upper_rule <-
                  candidate$upper_rule
                
                policy$upper_value <-
                  candidate$upper_value
                
                policy$upper_tax_rate <-
                  candidate$upper_tax_rate
                
                policy$lower_rule <-
                  candidate$lower_rule
                
                policy$lower_value <-
                  candidate$lower_value
                
                policy$lower_tax_rate <-
                  candidate$lower_tax_rate
                
                policy$revenue_sharing <-
                  candidate$revenue_sharing
                
                policy$required_spending <-
                  candidate$required_spending
                
                candidate_results <-
                  lapply(
                    seq_len(
                      nrow(assumptions)
                    ),
                    function(j) {
                      
                      assumption <-
                        assumptions[
                          j,
                        ]
                      
                      sim <-
                        simulate_policy(
                          policy,
                          payroll_coef =
                            assumption$payroll_coef,
                          behavior_multiplier =
                            assumption$behavior,
                          full = FALSE
                        )
                      
                      negotiation <-
                        negotiation_scores(
                          policy,
                          sim$metrics
                        )
                      
                      tibble(
                        candidate_id =
                          candidate$candidate_id,
                        assumption_id =
                          assumption$assumption_id,
                        balance =
                          sim$metrics$competitive_balance_change,
                        player_comp =
                          sim$metrics$player_comp_change,
                        club_effect =
                          sim$metrics$club_effect,
                        gini =
                          sim$metrics$gini,
                        efficiency =
                          sim$metrics$recipient_marginal_wins,
                        mlb_support =
                          negotiation$mlb,
                        mlbpa_support =
                          negotiation$mlbpa,
                        compromise =
                          negotiation$compromise,
                        viability =
                          negotiation$viability
                      )
                    }
                  )
                
                incProgress(
                  1 /
                    nrow(candidates)
                )
                
                bind_rows(
                  candidate_results
                )
              }
            )
          }
        )
      
      all_results <-
        bind_rows(
          result_rows
        ) %>%
        group_by(
          assumption_id
        ) %>%
        mutate(
          balance_score =
            rescale01(balance),
          
          player_score =
            rescale01(player_comp),
          
          club_score =
            rescale01(club_effect),
          
          economic_score =
            pmin(
              balance_score,
              player_score,
              club_score
            ),
          
          economic_rank =
            min_rank(
              desc(economic_score)
            )
        ) %>%
        ungroup()
      
      summary_table <-
        all_results %>%
        group_by(
          candidate_id
        ) %>%
        summarise(
          top3_economic_share =
            mean(
              economic_rank <=
                3
            ),
          
          median_economic =
            median(
              economic_score
            ),
          
          median_balance =
            median(balance),
          
          balance_positive_share =
            mean(
              balance >=
                0
            ),
          
          median_player_comp =
            median(
              player_comp
            ),
          
          player_positive_share =
            mean(
              player_comp >=
                0
            ),
          
          median_club_effect =
            median(
              club_effect
            ),
          
          median_mlb_support =
            median(
              mlb_support
            ),
          
          median_mlbpa_support =
            median(
              mlbpa_support
            ),
          
          median_compromise =
            median(
              compromise
            ),
          
          median_viability =
            median(
              viability
            ),
          
          negotiable_share =
            mean(
              mlb_support >= 60 &
                mlbpa_support >= 60
            ),
          
          median_gini =
            median(gini),
          
          median_efficiency =
            if (
              all(
                is.na(efficiency)
              )
            ) {
              NA_real_
            } else {
              median(
                efficiency,
                na.rm = TRUE
              )
            },
          
          .groups = "drop"
        ) %>%
        left_join(
          candidates,
          by = "candidate_id"
        )
      
      feasible <-
        summary_table %>%
        filter(
          median_balance >= 0,
          median_player_comp >= 0,
          median_mlb_support >= 60,
          median_mlbpa_support >= 60,
          negotiable_share >= 2 / 3
        )
      
      if (nrow(feasible) == 0) {
        feasible <-
          summary_table %>%
          filter(
            median_mlb_support >= 55,
            median_mlbpa_support >= 55,
            median_balance >= 0,
            median_player_comp >= 0
          )
      }
      
      if (nrow(feasible) == 0) {
        feasible <-
          summary_table
      }
      
      best <-
        feasible %>%
        arrange(
          desc(median_economic),
          desc(top3_economic_share),
          desc(median_compromise),
          desc(median_viability),
          desc(median_balance)
        ) %>%
        slice(1)
      
      recommended_policy <-
        fixed_terms
      
      recommended_policy$upper_rule <-
        best$upper_rule
      
      recommended_policy$upper_value <-
        best$upper_value
      
      recommended_policy$upper_tax_rate <-
        best$upper_tax_rate
      
      recommended_policy$lower_rule <-
        best$lower_rule
      
      recommended_policy$lower_value <-
        best$lower_value
      
      recommended_policy$lower_tax_rate <-
        best$lower_tax_rate
      
      recommended_policy$revenue_sharing <-
        best$revenue_sharing
      
      recommended_policy$required_spending <-
        best$required_spending
      
      recommended_sim <-
        simulate_policy(
          recommended_policy,
          payroll_coef = payroll_effect,
          behavior_multiplier = input$behavior_response,
          full = TRUE
        )
      
      recommended_scores <-
        negotiation_scores(
          recommended_policy,
          recommended_sim$metrics
        )
      
      best_result(
        list(
          best = best,
          policy = recommended_policy,
          simulation = recommended_sim,
          scores = recommended_scores,
          tested = nrow(candidates),
          assumptions = nrow(assumptions)
        )
      )
    }
  )
  
  output$policy_name <- renderText({
    policy_label(
      current_policy()
    )
  })
  
  output$gini <- renderText({
    fmt3(
      simulation()$metrics$gini
    )
  })
  
  output$win_spread <- renderText({
    paste0(
      fmt2(
        simulation()$metrics$win_spread
      ),
      " wins"
    )
  })
  
  output$balance_change <- renderText({
    percent_text(
      simulation()$metrics$competitive_balance_change,
      1
    )
  })
  
  output$player_comp <- renderText({
    paste0(
      "$",
      fmt2(
        simulation()$metrics$player_comp /
          1000
      ),
      "B"
    )
  })
  
  output$payroll_change <- renderText({
    money_text(
      simulation()$metrics$payroll_change,
      1
    )
  })
  
  output$revenue_change <- renderText({
    money_text(
      simulation()$metrics$revenue_change,
      1
    )
  })
  
  output$cbt_exposure <- renderText({
    paste0(
      "$",
      fmt1(
        simulation()$metrics$cbt_tax
      ),
      "M"
    )
  })
  
  output$low_tax_exposure <- renderText({
    paste0(
      "$",
      fmt1(
        simulation()$metrics$low_spending_tax
      ),
      "M"
    )
  })
  
  output$what_changed <- renderUI({
    
    m <- simulation()$metrics
    team <- simulation()$team
    
    payroll_up <-
      sum(
        team$Payroll_Change_M >
          0.01
      )
    
    payroll_down <-
      sum(
        team$Payroll_Change_M <
          -0.01
      )
    
    tags$ul(
      
      tags$li(
        paste0(
          payroll_up,
          " clubs increase payroll and ",
          payroll_down,
          " clubs reduce payroll."
        )
      ),
      
      tags$li(
        paste0(
          "Total MLB payroll changes by ",
          money_text(
            m$payroll_change,
            1
          ),
          "."
        )
      ),
      
      tags$li(
        paste0(
          "Win Total Spread changes from ",
          fmt2(
            baseline_win_spread
          ),
          " wins to ",
          fmt2(
            m$win_spread
          ),
          " wins."
        )
      ),
      
      tags$li(
        paste0(
          "Competitive Balance Change is ",
          percent_text(
            m$competitive_balance_change,
            1
          ),
          "."
        )
      ),
      
      tags$li(
        paste0(
          "Modeled player compensation changes by ",
          money_text(
            m$player_comp_change,
            1
          ),
          "."
        )
      )
    )
  })
  
  output$payroll_plot <- renderPlotly({
    
    plot_data <-
      simulation()$team %>%
      mutate(
        x_group =
          round(
            Payroll_Change_M,
            2
          ),
        
        y_group =
          round(
            Change_Wins,
            2
          )
      ) %>%
      group_by(
        x_group,
        y_group
      ) %>%
      mutate(
        overlap_count = n(),
        
        overlap_number =
          row_number(),
        
        angle =
          ifelse(
            overlap_count > 1,
            2 *
              pi *
              (
                overlap_number -
                  1
              ) /
              overlap_count,
            0
          ),
        
        Plot_X =
          Payroll_Change_M +
          ifelse(
            overlap_count > 1,
            0.8 *
              cos(angle),
            0
          ),
        
        Plot_Y =
          Change_Wins +
          ifelse(
            overlap_count > 1,
            0.06 *
              sin(angle),
            0
          )
      ) %>%
      ungroup() %>%
      mutate(
        hover =
          paste0(
            "<b>",
            Team_Name,
            "</b>",
            
            "<br>2026 Payroll: $",
            fmt1(
              Original_Payroll_M
            ),
            "M",
            
            "<br>Simulated Payroll: $",
            fmt1(
              New_Payroll_M
            ),
            "M",
            
            "<br>Payroll Change: ",
            money_text(
              Payroll_Change_M,
              1
            ),
            
            "<br>Predicted Wins: ",
            fmt1(
              Predicted_Wins
            ),
            
            "<br>Predicted Win Change: ",
            ifelse(
              Change_Wins > 0,
              "+",
              ""
            ),
            fmt2(
              Change_Wins
            ),
            
            "<br>Predicted Revenue Change: ",
            money_text(
              Revenue_Change_M,
              1
            )
          )
      )
    
    plot_ly(
      data = plot_data,
      x = ~Plot_X,
      y = ~Plot_Y,
      type = "scatter",
      mode = "markers",
      text = ~hover,
      hoverinfo = "text",
      marker =
        list(
          size = 11,
          opacity = 0.80
        )
    ) %>%
      layout(
        xaxis =
          list(
            title =
              "Payroll Change ($M)",
            zeroline =
              TRUE
          ),
        
        yaxis =
          list(
            title =
              "Predicted Win Change",
            zeroline =
              TRUE
          ),
        
        hovermode =
          "closest",
        
        annotations =
          list(
            list(
              x = 0,
              y = -0.15,
              xref = "paper",
              yref = "paper",
              text =
                "Clubs with identical model results are slightly separated visually. Hover values show the exact model results.",
              showarrow = FALSE,
              xanchor = "left",
              font =
                list(
                  size = 11
                )
            )
          ),
        
        margin =
          list(
            b = 100
          )
      )
  })
  
  output$impact_table <- renderDT({
    
    simulation()$team %>%
      arrange(
        desc(
          abs(Change_Wins)
        )
      ) %>%
      slice_head(
        n = 10
      ) %>%
      transmute(
        Club = Team_Name,
        
        `2026 Payroll ($M)` =
          round(
            Original_Payroll_M,
            1
          ),
        
        `Simulated Payroll ($M)` =
          round(
            New_Payroll_M,
            1
          ),
        
        `Payroll Change ($M)` =
          round(
            Payroll_Change_M,
            1
          ),
        
        `Predicted Win Change` =
          round(
            Change_Wins,
            2
          ),
        
        `Revenue Change ($M)` =
          round(
            Revenue_Change_M,
            1
          )
      ) %>%
      datatable(
        rownames = FALSE,
        options =
          list(
            paging = FALSE,
            searching = FALSE,
            info = FALSE,
            ordering = TRUE
          )
      )
  })
  
  output$team_table <- renderDT({
    
    table_data <-
      simulation()$team %>%
      transmute(
        Club = Team_Name,
        
        `2026 Payroll ($M)` =
          round(
            Original_Payroll_M,
            1
          ),
        
        `Simulated Payroll ($M)` =
          round(
            New_Payroll_M,
            1
          ),
        
        `Payroll Change ($M)` =
          round(
            Payroll_Change_M,
            1
          ),
        
        `Predicted Wins` =
          round(
            Predicted_Wins,
            1
          ),
        
        `Predicted Win Change` =
          round(
            Change_Wins,
            2
          ),
        
        `Historical Payroll Efficiency` =
          round(
            Historical_Efficiency,
            2
          ),
        
        `Revenue Change ($M)` =
          round(
            Revenue_Change_M,
            1
          ),
        
        `CBT Exposure ($M)` =
          round(
            CBT_Exposure_M,
            1
          ),
        
        `Low-Spending Tax ($M)` =
          round(
            Low_Spending_Tax_M,
            1
          )
      )
    
    datatable(
      table_data,
      rownames = FALSE,
      options =
        list(
          pageLength = 30,
          lengthChange = FALSE,
          searching = TRUE,
          info = FALSE,
          
          order =
            list(
              list(
                0,
                "asc"
              )
            ),
          
          columnDefs =
            list(
              list(
                targets = 0,
                orderSequence =
                  c(
                    "asc",
                    "desc"
                  )
              ),
              
              list(
                targets = 1:9,
                orderSequence =
                  c(
                    "desc",
                    "asc"
                  )
              )
            )
        )
    )
  })
  
  output$mlb_score <- renderText({
    score_text(
      scores()$mlb
    )
  })
  
  output$mlbpa_score <- renderText({
    score_text(
      scores()$mlbpa
    )
  })
  
  output$compromise_score <- renderText({
    score_text(
      scores()$compromise
    )
  })
  
  output$viability_score <- renderText({
    paste0(
      fmt1(
        scores()$viability
      ),
      "%"
    )
  })
  
  output$negotiation_verdict <- renderText({
    
    v <- scores()$viability
    
    if (v >= 75) {
      "Strong Negotiating Position"
    } else if (v >= 65) {
      "Potentially Negotiable"
    } else if (v >= 55) {
      "Negotiable, But Significant Tradeoffs Remain"
    } else if (v >= 40) {
      "Low Negotiation Viability"
    } else {
      "Major Bargaining Conflict"
    }
  })
  
  output$mlb_components <- renderDT({
    
    scores()$mlb_components %>%
      mutate(
        Weight =
          paste0(
            Weight,
            "%"
          ),
        
        Score =
          round(
            Score,
            1
          )
      ) %>%
      datatable(
        rownames = FALSE,
        options =
          list(
            paging = FALSE,
            searching = FALSE,
            ordering = FALSE,
            info = FALSE
          )
      )
  })
  
  output$mlbpa_components <- renderDT({
    
    scores()$mlbpa_components %>%
      mutate(
        Weight =
          paste0(
            Weight,
            "%"
          ),
        
        Score =
          round(
            Score,
            1
          )
      ) %>%
      datatable(
        rownames = FALSE,
        options =
          list(
            paging = FALSE,
            searching = FALSE,
            ordering = FALSE,
            info = FALSE
          )
      )
  })
  
  output$mlb_reasons <- renderUI({
    
    policy <- current_policy()
    m <- simulation()$metrics
    
    reasons <- c()
    
    if (
      m$competitive_balance_change >
      0
    ) {
      
      reasons <-
        c(
          reasons,
          paste0(
            "POSITIVE: Win Total Spread falls, producing a ",
            fmt1(
              m$competitive_balance_change
            ),
            "% improvement in competitive balance versus 2026."
          )
        )
      
    } else {
      
      reasons <-
        c(
          reasons,
          paste0(
            "CONCERN: Win Total Spread increases, producing a ",
            fmt1(
              abs(
                m$competitive_balance_change
              )
            ),
            "% deterioration in competitive balance."
          )
        )
    }
    
    if (m$payroll_change > 0) {
      
      reasons <-
        c(
          reasons,
          paste0(
            "CONCERN: Combined club payroll increases by approximately $",
            fmt1(
              m$payroll_change
            ),
            "M."
          )
        )
      
    } else {
      
      reasons <-
        c(
          reasons,
          paste0(
            "POSITIVE: Combined club payroll decreases by approximately $",
            fmt1(
              abs(
                m$payroll_change
              )
            ),
            "M."
          )
        )
    }
    
    if (policy$central_media) {
      reasons <-
        c(
          reasons,
          "POSITIVE: The package centralizes media revenues, aligning with MLB's current negotiating direction."
        )
    }
    
    if (policy$upper_rule == "cap") {
      reasons <-
        c(
          reasons,
          "POSITIVE: The package uses a Salary Cap, a central feature of MLB's current proposal."
        )
    }
    
    if (policy$lower_rule == "floor") {
      reasons <-
        c(
          reasons,
          "POSITIVE: The Payroll Floor requires lower-spending clubs to increase Major League payroll."
        )
    }
    
    tags$ul(
      lapply(
        reasons,
        tags$li
      )
    )
  })
  
  output$mlbpa_reasons <- renderUI({
    
    policy <- current_policy()
    m <- simulation()$metrics
    
    reasons <- c()
    
    if (policy$upper_rule == "cap") {
      
      reasons <-
        c(
          reasons,
          "MAJOR CONCERN: A Salary Cap directly restricts the upper end of the player labor market."
        )
      
    } else if (policy$upper_rule == "cbt") {
      
      reasons <-
        c(
          reasons,
          "PARTIAL POSITIVE: The CBT taxes high spending but does not create a hard maximum payroll."
        )
      
    } else {
      
      reasons <-
        c(
          reasons,
          "POSITIVE: There is no upper payroll restriction on club spending."
        )
    }
    
    if (m$player_comp_change >= 0) {
      
      reasons <-
        c(
          reasons,
          paste0(
            "POSITIVE: Modeled player compensation increases by approximately $",
            fmt1(
              m$player_comp_change
            ),
            "M."
          )
        )
      
    } else {
      
      reasons <-
        c(
          reasons,
          paste0(
            "CONCERN: Modeled player compensation decreases by approximately $",
            fmt1(
              abs(
                m$player_comp_change
              )
            ),
            "M."
          )
        )
    }
    
    if (
      policy$minimum_salary_under2 >=
      0.90
    ) {
      
      reasons <-
        c(
          reasons,
          paste0(
            "POSITIVE: The minimum salary for players with less than two years of Major League service is $",
            fmt2(
              policy$minimum_salary_under2
            ),
            "M."
          )
        )
    }
    
    if (policy$prearb_pool > 50) {
      
      reasons <-
        c(
          reasons,
          paste0(
            "POSITIVE: The Pre-Arbitration Bonus Pool increases to $",
            fmt1(
              policy$prearb_pool
            ),
            "M."
          )
        )
    }
    
    if (policy$arbitration == "2") {
      reasons <-
        c(
          reasons,
          "POSITIVE: Earlier salary-arbitration eligibility gives players additional salary leverage."
        )
    }
    
    if (
      policy$free_agency ==
      "5_age30"
    ) {
      
      reasons <-
        c(
          reasons,
          "POSITIVE: Certain age-30+ players can reach free agency after five years of Major League service."
        )
    }
    
    if (!policy$qualifying_offer) {
      
      reasons <-
        c(
          reasons,
          "POSITIVE: Qualifying Offer / Draft Pick Compensation is eliminated."
        )
    }
    
    if (
      policy$lower_rule %in%
      c(
        "floor",
        "tax"
      )
    ) {
      
      reasons <-
        c(
          reasons,
          "POSITIVE: The low-payroll rule creates pressure for lower-spending clubs to put more money into Major League payroll."
        )
    }
    
    tags$ul(
      lapply(
        reasons,
        tags$li
      )
    )
  })
  
  output$best_policy_box <- renderUI({
    
    b <- best_result()
    
    req(b)
    
    policy <- b$policy
    
    upper_text <-
      if (policy$upper_rule == "cap") {
        
        paste0(
          "Salary Cap: $",
          fmt1(
            policy$upper_value
          ),
          "M"
        )
        
      } else if (policy$upper_rule == "cbt") {
        
        paste0(
          "CBT Threshold: $",
          fmt1(
            policy$upper_value
          ),
          "M at ",
          fmt1(
            policy$upper_tax_rate
          ),
          "%"
        )
        
      } else {
        
        "No Upper Payroll Restriction"
      }
    
    lower_text <-
      if (policy$lower_rule == "floor") {
        
        paste0(
          "Payroll Floor: $",
          fmt1(
            policy$lower_value
          ),
          "M"
        )
        
      } else if (policy$lower_rule == "tax") {
        
        paste0(
          "Low-Spending Tax Benchmark: $",
          fmt1(
            policy$lower_value
          ),
          "M at ",
          fmt1(
            policy$lower_tax_rate
          ),
          "%"
        )
        
      } else {
        
        "No Lower Payroll Restriction"
      }
    
    arbitration_text <-
      ifelse(
        policy$arbitration == "2",
        "Earlier Eligibility (~2 Years)",
        "Generally Current Timing (~3 Years)"
      )
    
    free_agency_text <-
      ifelse(
        policy$free_agency == "5_age30",
        "5 Years for Certain Age-30+ Players",
        "Generally 6 Years of Major League Service"
      )
    
    div(
      class = "best-box",
      
      div(
        class = "best-title",
        policy_label(policy)
      ),
      
      div(
        class = "deal-section",
        
        h4("Payroll System"),
        
        div(
          class = "deal-row",
          strong("High-Payroll Rule: "),
          upper_text
        ),
        
        div(
          class = "deal-row",
          strong("Low-Payroll Rule: "),
          lower_text
        )
      ),
      
      div(
        class = "deal-section",
        
        h4("Revenue Structure"),
        
        div(
          class = "deal-row",
          strong("Revenue Sharing: "),
          paste0(
            fmt1(
              policy$revenue_sharing
            ),
            "%"
          )
        ),
        
        div(
          class = "deal-row",
          strong("Revenue-Sharing Transfer Required for Payroll: "),
          paste0(
            fmt1(
              policy$required_spending
            ),
            "%"
          )
        ),
        
        div(
          class = "deal-row",
          strong("Centralize Media Revenues: "),
          ifelse(
            policy$central_media,
            "Yes",
            "No"
          )
        ),
        
        div(
          class = "deal-row",
          strong("Baseball Revenue Going to Players: "),
          paste0(
            fmt1(
              policy$player_revenue_share
            ),
            "%"
          )
        )
      ),
      
      div(
        class = "deal-section",
        
        h4("Player Pay"),
        
        div(
          class = "deal-row",
          strong("Minimum Salary, <2 Years Major League Service: "),
          paste0(
            "$",
            fmt2(
              policy$minimum_salary_under2
            ),
            "M"
          )
        ),
        
        div(
          class = "deal-row",
          strong("Minimum Salary, 2+ Years Major League Service: "),
          paste0(
            "$",
            fmt2(
              policy$minimum_salary_2plus
            ),
            "M"
          )
        ),
        
        div(
          class = "deal-row",
          strong("Pre-Arbitration Bonus Pool: "),
          paste0(
            "$",
            fmt1(
              policy$prearb_pool
            ),
            "M"
          )
        )
      ),
      
      div(
        class = "deal-section",
        
        h4("Player Rights"),
        
        div(
          class = "deal-row",
          strong("Salary Arbitration: "),
          arbitration_text
        ),
        
        div(
          class = "deal-row",
          strong("Free Agency: "),
          free_agency_text
        ),
        
        div(
          class = "deal-row",
          strong("Qualifying Offer / Draft Pick Compensation: "),
          ifelse(
            policy$qualifying_offer,
            "Keep",
            "Eliminate"
          )
        ),
        
        p(
          class = "small-note",
          "Clubs may negotiate extensions with players before free agency."
        )
      )
    )
  })
  
  output$best_search_summary <- renderUI({
    
    b <- best_result()
    
    req(b)
    
    total_runs <-
      b$tested *
      b$assumptions
    
    div(
      class = "plain-box",
      
      strong("Search process:"),
      
      p(
        paste0(
          "The model tested ",
          format(
            b$tested,
            big.mark = ","
          ),
          " policy packages under ",
          b$assumptions,
          " assumptions each, producing ",
          format(
            total_runs,
            big.mark = ","
          ),
          " total simulations."
        )
      ),
      
      p(
        paste0(
          "The recommended package has MLB Support of ",
          fmt1(
            b$scores$mlb
          ),
          "/100, MLBPA Support of ",
          fmt1(
            b$scores$mlbpa
          ),
          "/100 and Modeled Negotiation Viability of ",
          fmt1(
            b$scores$viability
          ),
          "%."
        )
      )
    )
  })
  
  output$best_packages <- renderText({
    
    b <- best_result()
    
    req(b)
    
    format(
      b$tested,
      big.mark = ","
    )
  })
  
  output$best_assumptions <- renderText({
    
    b <- best_result()
    
    req(b)
    
    b$assumptions
  })
  
  output$best_runs <- renderText({
    
    b <- best_result()
    
    req(b)
    
    format(
      b$tested *
        b$assumptions,
      big.mark = ","
    )
  })
  
  output$best_gini <- renderText({
    
    b <- best_result()
    
    req(b)
    
    fmt3(
      b$simulation$metrics$gini
    )
  })
  
  output$best_win_spread <- renderText({
    
    b <- best_result()
    
    req(b)
    
    paste0(
      fmt2(
        b$simulation$metrics$win_spread
      ),
      " wins"
    )
  })
  
  output$best_balance_change <- renderText({
    
    b <- best_result()
    
    req(b)
    
    percent_text(
      b$simulation$metrics$competitive_balance_change,
      1
    )
  })
  
  output$best_player_comp <- renderText({
    
    b <- best_result()
    
    req(b)
    
    paste0(
      "$",
      fmt2(
        b$simulation$metrics$player_comp /
          1000
      ),
      "B"
    )
  })
  
  output$best_mlb_support <- renderText({
    
    b <- best_result()
    
    req(b)
    
    score_text(
      b$scores$mlb
    )
  })
  
  output$best_mlbpa_support <- renderText({
    
    b <- best_result()
    
    req(b)
    
    score_text(
      b$scores$mlbpa
    )
  })
  
  output$best_compromise_score <- renderText({
    
    b <- best_result()
    
    req(b)
    
    score_text(
      b$scores$compromise
    )
  })
  
  output$best_viability <- renderText({
    
    b <- best_result()
    
    req(b)
    
    paste0(
      fmt1(
        b$scores$viability
      ),
      "%"
    )
  })
  
  output$best_reason <- renderUI({
    
    b <- best_result()
    
    req(b)
    
    m <- b$simulation$metrics
    s <- b$scores
    
    tags$ul(
      
      tags$li(
        paste0(
          "Competitive Balance Change: ",
          percent_text(
            m$competitive_balance_change,
            1
          ),
          "."
        )
      ),
      
      tags$li(
        paste0(
          "Win Total Spread changes from ",
          fmt2(
            baseline_win_spread
          ),
          " to ",
          fmt2(
            m$win_spread
          ),
          " wins."
        )
      ),
      
      tags$li(
        paste0(
          "Modeled player compensation changes by ",
          money_text(
            m$player_comp_change,
            1
          ),
          "."
        )
      ),
      
      tags$li(
        paste0(
          "MLB Support is ",
          fmt1(
            s$mlb
          ),
          "/100 and MLBPA Support is ",
          fmt1(
            s$mlbpa
          ),
          "/100."
        )
      ),
      
      tags$li(
        paste0(
          "Modeled Negotiation Viability is ",
          fmt1(
            s$viability
          ),
          "%."
        )
      ),
      
      tags$li(
        "The selected Player Pay and Player Rights settings were held fixed during the search."
      )
    )
  })
  
  observeEvent(
    input$apply_best,
    {
      
      b <- best_result()
      
      req(b)
      
      p <- b$policy
      
      updateSelectInput(
        session,
        "upper_rule",
        selected = p$upper_rule
      )
      
      if (p$upper_rule == "cap") {
        updateSliderInput(
          session,
          "cap_value",
          value = p$upper_value
        )
      }
      
      if (p$upper_rule == "cbt") {
        updateSliderInput(
          session,
          "cbt_value",
          value = p$upper_value
        )
        
        updateSliderInput(
          session,
          "cbt_rate",
          value = p$upper_tax_rate
        )
      }
      
      updateSelectInput(
        session,
        "lower_rule",
        selected = p$lower_rule
      )
      
      if (p$lower_rule == "floor") {
        updateSliderInput(
          session,
          "floor_value",
          value = p$lower_value
        )
      }
      
      if (p$lower_rule == "tax") {
        updateSliderInput(
          session,
          "low_benchmark",
          value = p$lower_value
        )
        
        updateSliderInput(
          session,
          "low_tax_rate",
          value = p$lower_tax_rate
        )
      }
      
      updateSliderInput(
        session,
        "revenue_sharing",
        value = p$revenue_sharing
      )
      
      updateSliderInput(
        session,
        "required_spending",
        value = p$required_spending
      )
      
      updateCheckboxInput(
        session,
        "central_media",
        value = p$central_media
      )
      
      updateSliderInput(
        session,
        "player_revenue_share",
        value = p$player_revenue_share
      )
      
      updateSliderInput(
        session,
        "minimum_salary_under2",
        value = p$minimum_salary_under2
      )
      
      updateSliderInput(
        session,
        "minimum_salary_2plus",
        value = p$minimum_salary_2plus
      )
      
      updateSliderInput(
        session,
        "prearb_pool",
        value = p$prearb_pool
      )
      
      updateSelectInput(
        session,
        "arbitration",
        selected = p$arbitration
      )
      
      updateSelectInput(
        session,
        "free_agency",
        selected = p$free_agency
      )
      
      updateCheckboxInput(
        session,
        "qualifying_offer",
        value = p$qualifying_offer
      )
    }
  )
  
  output$comparison_table <- renderDT({
    
    current_policy_fixed <-
      current_cba_policy()
    
    proposal_policy <-
      mlb_proposal_policy()
    
    current_sim <-
      simulate_policy(
        current_policy_fixed,
        payroll_coef = payroll_effect,
        behavior_multiplier = input$behavior_response,
        full = FALSE
      )
    
    proposal_sim <-
      simulate_policy(
        proposal_policy,
        payroll_coef = payroll_effect,
        behavior_multiplier = input$behavior_response,
        full = FALSE
      )
    
    current_scores_fixed <-
      negotiation_scores(
        current_policy_fixed,
        current_sim$metrics
      )
    
    proposal_scores <-
      negotiation_scores(
        proposal_policy,
        proposal_sim$metrics
      )
    
    comparison <-
      tibble(
        Metric =
          c(
            "Payroll Gini",
            "Win Total Spread",
            "Competitive Balance Change",
            "Modeled Player Compensation",
            "Total Payroll Change",
            "Predicted Revenue Change",
            "MLB Support",
            "MLBPA Support",
            "Compromise Score",
            "Modeled Negotiation Viability"
          ),
        
        `Current CBA` =
          c(
            fmt3(
              current_sim$metrics$gini
            ),
            
            paste0(
              fmt2(
                current_sim$metrics$win_spread
              ),
              " wins"
            ),
            
            percent_text(
              current_sim$metrics$competitive_balance_change,
              1
            ),
            
            paste0(
              "$",
              fmt2(
                current_sim$metrics$player_comp /
                  1000
              ),
              "B"
            ),
            
            money_text(
              current_sim$metrics$payroll_change,
              1
            ),
            
            money_text(
              current_sim$metrics$revenue_change,
              1
            ),
            
            score_text(
              current_scores_fixed$mlb
            ),
            
            score_text(
              current_scores_fixed$mlbpa
            ),
            
            score_text(
              current_scores_fixed$compromise
            ),
            
            paste0(
              fmt1(
                current_scores_fixed$viability
              ),
              "%"
            )
          ),
        
        `MLB Proposal (Nov. 19 snapshot)` =
          c(
            fmt3(
              proposal_sim$metrics$gini
            ),
            
            paste0(
              fmt2(
                proposal_sim$metrics$win_spread
              ),
              " wins"
            ),
            
            percent_text(
              proposal_sim$metrics$competitive_balance_change,
              1
            ),
            
            paste0(
              "$",
              fmt2(
                proposal_sim$metrics$player_comp /
                  1000
              ),
              "B"
            ),
            
            money_text(
              proposal_sim$metrics$payroll_change,
              1
            ),
            
            money_text(
              proposal_sim$metrics$revenue_change,
              1
            ),
            
            score_text(
              proposal_scores$mlb
            ),
            
            score_text(
              proposal_scores$mlbpa
            ),
            
            score_text(
              proposal_scores$compromise
            ),
            
            paste0(
              fmt1(
                proposal_scores$viability
              ),
              "%"
            )
          )
      )
    
    b <- best_result()
    
    if (!is.null(b)) {
      
      comparison$`Best Compromise` <-
        c(
          fmt3(
            b$simulation$metrics$gini
          ),
          
          paste0(
            fmt2(
              b$simulation$metrics$win_spread
            ),
            " wins"
          ),
          
          percent_text(
            b$simulation$metrics$competitive_balance_change,
            1
          ),
          
          paste0(
            "$",
            fmt2(
              b$simulation$metrics$player_comp /
                1000
            ),
            "B"
          ),
          
          money_text(
            b$simulation$metrics$payroll_change,
            1
          ),
          
          money_text(
            b$simulation$metrics$revenue_change,
            1
          ),
          
          score_text(
            b$scores$mlb
          ),
          
          score_text(
            b$scores$mlbpa
          ),
          
          score_text(
            b$scores$compromise
          ),
          
          paste0(
            fmt1(
              b$scores$viability
            ),
            "%"
          )
        )
      
    } else {
      
      comparison$`Best Compromise` <-
        rep(
          "Run Best Compromise",
          nrow(comparison)
        )
    }
    
    datatable(
      comparison,
      rownames = FALSE,
      options =
        list(
          paging = FALSE,
          searching = FALSE,
          ordering = FALSE,
          info = FALSE
        )
    )
  })
}

shinyApp(
  ui = ui,
  server = server
)