library(shiny)
library(tidyverse)
library(plotly)
library(DT)
source("scenario_accounting.R", local=TRUE)
source("bargaining_model.R", local=TRUE)
source("optimizer.R", local=TRUE)
source("research_validation.R", local=TRUE)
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
            CBT_Payroll_M = Payroll_2026_Dollars / 1000000,
            Attendance = Attendance_2026,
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
    minimum_salary_under2 = 1.00,
    minimum_salary_2plus = 1.00,
    prearb_pool = 65,
    arbitration = "3",
    free_agency = "5_age30",
    qualifying_offer = FALSE,
    cap_start=2028,media_start=2028,arbitration_bonus_pct=5,
    arbitration_bonus_start=2028,veteran_bonus=0.5,prearb_min_bonus=0.1
  )
}

# Illustrative union scenario; unconfirmed rates are assumptions.
mlbpa_proposal_policy <- function() {
  p <- current_cba_policy()
  p$upper_value <- 300
  p$lower_rule <- "tax"
  p$lower_value <- 150
  p$lower_tax_rate <- 25
  p$required_spending <- 50
  p$central_media <- TRUE
  p$minimum_salary_under2 <- 1.50
  p$minimum_salary_2plus <- 1.50
  p$prearb_pool <- 180
  p$free_agency <- "5_age30"
  p$qualifying_offer <- FALSE
  p$media_start <- 2027
  p$super_two_pct <- 44
  p$min_arb_salary <- 3
  p
}

simulate_policy <- function(
    policy,
    payroll_coef = payroll_effect,
    behavior_multiplier = 1,
    full = TRUE,
    baseline = base
) {
  policy <- complete_policy(policy)
  base <- baseline
  base_avg_payroll <- mean(base$Payroll_M)
  base_total_payroll <- sum(base$Payroll_M)
  baseline_win_spread <- sd(base$Win_Pct*162)
  baseline_modeled_comp <- base_total_payroll+50
  cap_deferred <- policy$upper_rule=="cap" && policy$scenario_year<policy$cap_start
  if(cap_deferred) {
    policy$upper_rule <- "cbt"
    policy$upper_value <- 244
    policy$upper_tax_rate <- 20
    if(policy$lower_rule=="floor") policy$lower_rule <- "none"
  }
  transfers <- policy_transfers(policy,base)
  costs <- player_pay_costs(policy,nrow(base))
  cbt_offset <- if("CBT_Payroll_M" %in% names(base)) base$CBT_Payroll_M-base$Payroll_M else rep(0,nrow(base))
  net_transfer <- transfers$net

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
    base$Payroll_M + costs$minimum + costs$earlier_arb + costs$arb_floor +
    required_payroll_from_sharing
  
  if (policy$lower_rule == "floor") {
    new_payroll <-
      pmax(
        new_payroll,
        policy$lower_value - cbt_offset
      )
  }
  
  if (policy$lower_rule == "tax") {
    lower_gap <-
      pmax(
        policy$lower_value -
          new_payroll - cbt_offset,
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
        policy$upper_value - cbt_offset
      )
  }
  
  if (policy$upper_rule == "cbt") {
    upper_excess <-
      pmax(
        new_payroll + cbt_offset -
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
  
  new_payroll <- pmax(new_payroll,1)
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
  
  attendance_change <- if("Attendance" %in% names(base)) base$Attendance*expm1(policy$attendance_coef*change_win_pct) else rep(NA_real_,nrow(base))
  revenue_change <- if("Attendance" %in% names(base)) {
    base$Revenue_Millions*expm1(policy$revenue_growth-0.047417+0.156374*policy$attendance_coef*change_win_pct+0.141378*change_win_pct)
  } else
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
        new_payroll + cbt_offset -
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
          new_payroll - cbt_offset,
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
    total_payroll + policy$prearb_pool + sum(costs$arbitration_bonus+costs$veteran_bonus)
  
  total_revenue_change <-
    sum(revenue_change)
  
  direct_club_effect <-
    total_revenue_change - payroll_change_total - sum(costs$prearb_delta+costs$arbitration_bonus+costs$veteran_bonus)
  
  low_revenue <- base$Revenue_Millions <= median(base$Revenue_Millions)
  metrics <- list(
    score_context=list(baseline=base,assumptions=policy[bargaining_assumptions],coef=payroll_coef,response=behavior_multiplier),
    revenue_gini_reduction=gini(base$Revenue_Millions)-gini(base$Revenue_Millions+transfers$net),
    low_revenue_payroll_change=sum(payroll_change[low_revenue]),
    worst_club_effect_share=min((revenue_change+transfers$net-payroll_change-costs$prearb_delta-costs$arbitration_bonus-costs$veteran_bonus)/base$Revenue_Millions),
    baseline_gini=gini(base$Payroll_M),baseline_win_spread=baseline_win_spread,
    minimum_salary_cost=sum(costs$minimum),earlier_arb_cost=sum(costs$earlier_arb),arbitration_floor_cost=sum(costs$arb_floor),prearb_pool=policy$prearb_pool,
    prearb_delta=sum(costs$prearb_delta),prearb_min_allocation=policy$prearb_min_bonus*policy$prearb_eligible*nrow(base),
    prearb_remaining=policy$prearb_pool-policy$prearb_min_bonus*policy$prearb_eligible*nrow(base),
    arbitration_bonus=sum(costs$arbitration_bonus),veteran_bonus=sum(costs$veteran_bonus),
    media_redistributed=sum(pmax(transfers$media,0)),cap_deferred=cap_deferred,
    attendance_change=if(all(is.na(attendance_change))) NA_real_ else sum(attendance_change),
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
    Revenue_Change_M = revenue_change,
    Media_Transfer_M=transfers$media,Ordinary_Revenue_Transfer_M=transfers$ordinary,
    Minimum_Salary_Increment_M=costs$minimum,Earlier_Arbitration_Cost_M=costs$earlier_arb,Arbitration_Floor_Cost_M=costs$arb_floor,
    Prearb_Pool_Cost_Change_M=costs$prearb_delta,Arbitration_Bonus_M=costs$arbitration_bonus,
    Veteran_Bonus_M=costs$veteran_bonus,Predicted_Attendance_Change=attendance_change,
    Projected_CBT_Payroll_M=new_payroll+cbt_offset,
    Direct_Club_Effect_M=revenue_change+transfers$net-payroll_change-costs$prearb_delta-costs$arbitration_bonus-costs$veteran_bonus,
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

research_section <- function(n,title,summary,...) {
  div(id=paste0("research-",n),class="research-section",
    div(class="research-section-head",span(class="research-number",sprintf("%02d",n)),div(h3(title),p(summary))),
    div(class="research-body",...))
}

app_table <- function(data,...,selection="none") {
  DT::datatable(data,...,selection=selection)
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
  
  tags$head(tags$style(HTML(".app-header {height:95px}.dashboard-panel{background:white;border:1px solid #ddd;padding:12px;margin:12px 0}.metric{min-height:105px}.support-label{display:flex;justify-content:space-between}.support-track{height:7px;background:#eee;margin:5px 0 12px}.support-fill{height:7px;background:#337ab7}.research-section{background:white;padding:14px;margin:12px 0;border:1px solid #ddd}.research-jump a{display:inline-block;margin:5px}.research-number,.eyebrow{display:none}.research-weights,.assumption-grid{display:grid;grid-template-columns:repeat(auto-fit,minmax(230px,1fr));gap:12px}.assumption-card{padding:12px;background:white;border:1px solid #ddd}.chart-legend span{margin-right:6px}.legend-gain{color:#25816b}.legend-loss{color:#b65b54}.legend-neutral{color:#718398}.nav-tabs{margin-bottom:12px}.preset-grid .btn{margin-bottom:5px}.research-finding{margin:10px 0}"))),

  tags$head(tags$style(HTML("
    #dashboard_tab {display:flex;flex-wrap:wrap;align-items:center;gap:4px;background:#fff;border:1px solid #dedfe2;border-radius:7px;padding:5px;margin:0 0 18px;}
    #dashboard_tab>li {float:none;margin:0;}
    #dashboard_tab>li>a {font-size:13px;font-weight:600;line-height:1.35;padding:9px 11px;margin:0;color:#535b64;border:1px solid transparent;border-radius:4px;white-space:nowrap;}
    #dashboard_tab>li>a:hover {background:#f0f3f6;color:#245d91;border-color:transparent;}
    #dashboard_tab>li.active>a,#dashboard_tab>li.active>a:focus,#dashboard_tab>li.active>a:hover {color:#245d91;background:#eaf1f7;border:1px solid #d8e4ef;}
    #dashboard_tab .dropdown-menu {border-color:#dedfe2;border-radius:6px;padding:5px;min-width:210px;box-shadow:0 5px 15px rgba(0,0,0,.08);}
    #dashboard_tab .dropdown-menu>li>a {font-size:13px;padding:9px 12px;border-radius:4px;}
    #dashboard_tab .dropdown-menu>li.active>a {background:#eaf1f7;color:#245d91;}
    @media (max-width:1200px) {#dashboard_tab>li>a {font-size:12px;padding:8px 8px;}}
  "))),
  div(class="app-header",div(class="app-title","Build Your Own MLB CBA"),
      div(class="app-subtitle","2026 team data · CBA economics · 30 clubs")),
  fluidRow(class="dashboard-row",
      column(
      width = 4,
      class = "control-col",
      div(class="eyebrow","CBA POLICY CONTROLS"),
      
      div(
        class = "preset-box",
        
        div(
          class = "section-title",
          "Load a CBA Setup"
        ),
        
        div(class="preset-grid",
          actionButton("load_current","Current CBA"),actionButton("load_mlb","MLB Proposal"),
          actionButton("load_mlbpa","MLBPA Proposal"),actionButton("reset_inputs","Create Your Own CBA")),
        
        p(
          class = "small-note",
          "Choose a starting agreement, then adjust any provision. Results update automatically."
        ),
        p(class="small-note","2026 baseline: opening-day payroll, season wins, attendance and estimated revenue."),
        selectInput("scenario_year","Policy effective year",c("2027","2028"),selected="2027"),
        p(class="small-note","2028 tests later provisions against the same baseline, not a 2028 forecast.")
      ),
      
      div(class="control-card",div(class="section-title","1. High-Payroll Rule"),
        
        selectInput(
          "upper_rule",
          "Upper payroll restriction",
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
            step = 0.1
          ),
          selectInput("cap_start","Cap/floor implementation begins",c("2027","2028"))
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
      
      div(class="control-card",div(class="section-title","2. Low-Payroll Rule"),
        
        selectInput(
          "lower_rule",
          "Lower payroll restriction",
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
            step = 0.1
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
      
      div(class="control-card",div(class="section-title","3. Revenue Structure"),
        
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
        conditionalPanel("input.central_media",
          sliderInput("media_share_pct","Share of estimated media revenue pooled (%)",0,100,100,step=5),
          selectInput("media_start","Media sharing begins",c("2027","2028")),
          p(class="small-note","Team media revenue is unavailable; 20% is an illustrative assumption. Pooled media is excluded from ordinary revenue sharing.")),
        
        sliderInput(
          "player_revenue_share",
          "Illustrative Player Revenue Share (%) — not modeled as a negotiated wage rule",
          min = 40,
          max = 60,
          value = 50,
          step = 1
        )
      ),
      
      div(class="control-card",div(class="section-title","4. Player Pay"),
        
        sliderInput(
          "minimum_salary_under2",
          "Minimum Salary: Under 2 Years of Major League Service ($M)",
          min = 0.78,
          max = 2,
          value = 0.90,
          step = 0.01
        ),
        
        sliderInput(
          "minimum_salary_2plus",
          "Minimum Salary: 2+ Years of Major League Service ($M)",
          min = 0.78,
          max = 2,
          value = 1.00,
          step = 0.01
        ),
        
        sliderInput(
          "prearb_pool",
          "Pre-Arbitration Bonus Pool ($M)",
          min = 50,
          max = 200,
          value = 65,
          step = 5
        ),
        sliderInput("prearb_min_bonus","Minimum qualifying pre-arbitration bonus ($M)",0,0.25,0,step=0.01),
        sliderInput("arbitration_bonus_pct","Arbitration settlement bonus (%)",0,15,0,step=0.5),
        selectInput("arbitration_bonus_start","Settlement bonus begins",c("2027","2028"),selected="2028"),
        sliderInput("veteran_bonus","Veteran signing bonus per club ($M; assumed full take-up)",0,1,0,step=0.05),
        
        p(
          class = "small-note",
          "Costs use adjustable full-season-equivalent player counts, not observed service-time rosters. Central bonuses are separate from team payroll. The minimum bonus allocation below is inside the pool, not extra money."
        )
      ),
      
      div(class="control-card",div(class="section-title","5. Player Rights"),
        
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
        sliderInput("super_two_pct","Super Two eligibility share (%) — scenario assumption",22,100,22,step=1),
        sliderInput("min_arb_salary","Minimum arbitration salary ($M; 0 = no separate floor)",0,5,0,step=0.25),
        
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
      
      div(class="control-card",div(class="section-title","Research assumptions"),
        sliderInput("behavior_response","Club response to taxes",.5,1.5,1,step=.1),
        p(class="small-note","1 = standard response. Other values test weaker or stronger reactions."),
        p(class="small-note","The other research inputs are available in Model Assumptions.")
      )
      ),
    column(width=8,class="results-col",tabsetPanel(id="dashboard_tab",selected="Results",
        tabPanel(
          "Results",
          div(class="page-head",div(class="eyebrow","CBA SIMULATOR"),h2(textOutput("policy_name",inline=TRUE)),
            p("Economic effects across all 30 clubs, relative to the selected baseline."),textOutput("baseline_description")),
          uiOutput("policy_timing_note"),
          fluidRow(class="primary-metrics",
            column(3,metric_card("Competitive Balance Change","balance_change","Positive means closer team records.")),
            column(3,metric_card("Player Compensation Change","player_comp_change","Estimated change in total player pay.")),
            column(3,metric_card("Payroll Gini coefficient","gini","Lower means more equal payrolls.")),
            column(3,metric_card("Direct Club Financial Effect","club_effect","Change in revenue minus change in player pay; not total profit."))),
          div(class="dashboard-panel",h3("Payroll Change vs. Predicted Win Change"),
            p("Hover over a point to see the club, payroll change and predicted win change."),
            div(class="chart-legend",span(class="legend-gain","●"),span("Win gains"),span(class="legend-loss","●"),span("Win losses"),span(class="legend-neutral","●"),span("No change")),
            plotlyOutput("payroll_plot",height="330px"),
            p(class="small-note","Green: predicted win gains. Red: predicted win losses. Identical outcomes share a larger marker; hover to see the clubs. Points are never moved artificially.")),
          fluidRow(column(6,div(class="dashboard-panel",h3("Negotiation Summary"),uiOutput("result_support_bars"),
            p(class="small-note","Scores compare the economic results with the current CBA and both proposals. They are not probabilities of agreement."))),
            column(6,div(class="dashboard-panel",h3("Economic Interpretation"),uiOutput("what_changed")))),
          div(class="dashboard-panel",h3("Payroll inequality"),p("The Lorenz curve shows the share of total payroll held by clubs, from lowest to highest payroll. The closer the curve is to the diagonal, the more equal the payroll distribution."),
            plotlyOutput("payroll_lorenz",height="280px"),p(class="small-note","The Gini coefficient is the area between the Lorenz curve and the equality line divided by the area below the equality line.")),
          h3("Additional Economic Results"),
          fluidRow(column(3,metric_card("Win Total Spread","win_spread","Standard deviation of predicted club wins.")),
            column(3,metric_card("Total Player Compensation","player_comp","Payroll plus central bonuses.")),
            column(3,metric_card("Total Payroll Change","payroll_change","Across all clubs.")),
            column(3,metric_card("Predicted Revenue Change","revenue_change","One-season modeled effect."))),
          fluidRow(column(6,metric_card("CBT Exposure","cbt_exposure","Remaining modeled tax exposure.")),
            column(6,metric_card("Low-Spending Tax Exposure","low_tax_exposure","Remaining modeled penalty exposure."))),
          tags$details(class="model-details",tags$summary("Player Compensation and Revenue Redistribution"),DTOutput("compensation_breakdown")),
          div(class="dashboard-panel",h3("Largest Predicted Changes"),DTOutput("impact_table"))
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
                "Estimated Negotiation Viability",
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
          h3("Bargaining score benchmark audit"),
          p("Compare each raw indicator with the Current CBA, MLB and MLBPA scenarios under the same empirical assumptions. Component scores are relative to these reference outcomes, not acceptance probabilities."),
          DTOutput("bargaining_benchmarks"),
          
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
              " The simulator maximizes the existing Compromise Score (the weaker side’s support) among economically sound, realistic packages. The support indices incorporate modeled economic outcomes and bargaining positions. No minimum support-score cutoff applies."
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
          checkboxInput("lock_player_terms","Hold selected player pay and rights fixed",FALSE),
          tags$details(tags$summary("Recommendation constraints"),p("Manual sliders remain unrestricted. The optimizer requires a cap or CBT, a $220–300M cap beginning no earlier than 2028 with a compatible floor, or a $220–325M CBT with a 10–60% tax. Lower thresholds $120–190M; at least $50M gap between upper/lower thresholds; hard floor no more than 80% of cap. Sharing and compensation ranges are inspired by reported proposals, not agreed legal terms. Equal media pooling is preserved."),p("Minimum salaries $0.78–1.5M, pre-arbitration pool $50–180M with sufficient funding, Super Two 22–44%, arbitration floor up to $3M, settlement bonus up to 5%, veteran bonus up to $0.5M. Model-based cost guard: direct leaguewide club effect cannot fall below −5% of league revenue and no club below −15% of its revenue in any tested assumption. These are illustrative risk tolerances, not observed operating margins or a solvency guarantee.")),
          p(class="small-note","Find the highest support score among agreements that meet the economic and contract requirements. Test the result under different assumptions."),
          
          br(),
          br(),
          
          uiOutput("best_policy_box"),
          
          uiOutput("best_search_summary"),
          h3("Alternative objectives"),
          DTOutput("optimizer_alternatives"),
          selectInput("best_objective","Choose a package to apply",choices=c("Run the search first"="1")),
          
          fluidRow(
            
            column(
              4,
              metric_card(
                "Shortlisted Packages",
                "best_packages",
                "Promising agreements tested under different economic assumptions."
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
                "Initial agreements tested, plus tests under different assumptions."
              )
            )
          ),
          
          fluidRow(
            
            column(
              3,
              metric_card(
                "Payroll Gini coefficient",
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
                "Positive means club records are closer together than the selected baseline."
              )
            ),
            
            column(
              3,
              metric_card(
                "Modeled Player Compensation",
                "best_player_comp",
                "Total simulated payroll plus the selected Pre-Arbitration Bonus Pool and centrally funded signing bonuses."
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
                "Estimated Negotiation Viability",
                "best_viability",
                "Model-based bargaining viability. This is not a literal probability that the CBA will be accepted."
              )
            )
          ),
          
          h3("Why the Model Chose It"),
          
          uiOutput("best_reason"),
          
          actionButton(
            "apply_best",
            "Apply Selected Package to Controls"
          )
        ),
        
        tabPanel(
          "Compare",
          
          br(),
          
          h2(
            "Compare CBA Setups"
          ),
          
          p(
            "Compare the selected CBA setup with the three fixed starting scenarios and the recommended compromise. Changes to the sliders affect the selected setup, not the fixed columns."
          ),
          
          DTOutput("comparison_table"),
          
          p(
            class = "small-note",
            "Run Best Compromise to add the recommended system to the comparison."
          )
        ),
        
        tabPanel(
          "All 30 Clubs",
          
          br(),
          
          h2("All 30 MLB Clubs"),
          
          p(
            "Click a numeric column once to sort highest-to-lowest. Click it again to sort lowest-to-highest."
          ),
          
          selectInput("club_detail", "Explore a club", choices = setNames(base$Team_ID, base$Team_Name)),
          DTOutput("club_detail_table"),
          h3("All club results"),
          DTOutput("team_table")
        ),
        
        navbarMenu("Research",
        tabPanel(
          "How the Model Works",
          div(class="page-head",div(class="eyebrow","RESEARCH & BACKGROUND"),h2("How I Built the Model"),
            p("Five connected economic models: payroll, winning, revenue, payroll efficiency and CBA policy scenarios.")),
          div(class="research-jump",lapply(seq_along(c("Question & data","Model 1","Model 2","Model 3","Model 4","Model 5A","Model 5B","Model 5C","Bargaining & optimization","Limitations")),function(i)
            tags$a(c("Question & data","Model 1","Model 2","Model 3","Model 4","Model 5A","Model 5B","Model 5C","Bargaining & optimization","Limitations")[i],href=paste0("#research-",i)))),
          research_section(1,"Research Question & Data","How can MLB improve competitive balance while protecting player compensation and maintaining an efficient market for player labor?",
            div(class="model-flow",span(class="flow-box","Payroll"),span(class="flow-arrow","→"),span(class="flow-box","Winning"),span(class="flow-arrow","→"),span(class="flow-box","Revenue"),span(class="flow-arrow","→"),span(class="flow-box","CBA policy")),
            h4("Data collection"),p("Models 1 and 3 use 2011–2025 team payroll and winning (450 team-seasons before exclusions). Model 2 uses 2017–2025 team revenue and winning. Model 5 adds 2026 payroll, wins and attendance. Team identifiers connect the datasets, and monetary amounts are expressed in millions of dollars."),
            p("Relative payroll adjusts for leaguewide growth. The shortened 2020 season is excluded from the Model 1 regression; Model 2 excludes 2020–2021. Missing lagged observations are omitted. See Sources for dataset definitions and snapshot dates.")),
          research_section(2,"Model 1 — Payroll and Winning","Estimate the historical relationship between relative payroll and winning percentage.",
            formula_box("RelativePayroll_{it}=\\frac{Payroll_{it}}{\\overline{Payroll}_t},\\quad AdjustedPayroll_{it}=\\ln(RelativePayroll_{it})"),
            p("The logarithm captures diminishing marginal returns: the same payroll increase matters more for a low-payroll club."),
            formula_box("WinPct_{it}=\\beta_0+\\beta_1\\ln(RelativePayroll_{it})+\\beta_2WinPct_{i,t-1}+\\alpha_i+\\gamma_t+\\epsilon_{it}"),
            p("Team fixed effects control for persistent club differences; year fixed effects account for common season conditions. Prior-year winning captures persistence."),
            div(class="research-finding",strong("Estimated payroll coefficient: 0.0273665.")," The estimated prior-win coefficient is approximately 0.3654. The payroll relationship is suggestive rather than definitive causal evidence."),
            formula_box("\\Delta Wins_i=162\\times0.0273665\\ln\\left(\\frac{RelativePayroll_{i,new}}{RelativePayroll_{i,base}}\\right)"),
            p("Holding average league payroll fixed, doubling a club's payroll predicts approximately 3.07 additional wins before adjusting for the fact that every win is another team's loss."),
            plotOutput("model1_curve",height="220px")),
          research_section(3,"Model 2 — Winning and Revenue","Estimate how winning affects team revenue.",
            formula_box("AdjustedRevenue_{it}=\\beta_0+\\beta_1WinPct_{it}+\\beta_2PriorRevenue_{it}+\\alpha_i+\\gamma_t+\\epsilon_{it}"),
            p("Adjusted revenue is log-relative revenue. Prior revenue and fixed effects control for persistent financial differences and common trends."),
            div(class="research-finding",strong("Estimated winning coefficient: 0.4535044.")," This is the historical revenue relationship; the 2026-based simulator uses the attendance-linked Model 5 estimate."),
            formula_box("\\Delta Revenue_i=Revenue_{i,base}\\left[e^{0.4535044\\Delta WinPct_i}-1\\right]"),
            p("Ten additional wins imply approximately 2.84% more revenue under Model 2. This conditional estimate does not fully capture postseason revenue or long-term franchise value. Model 5 separately estimates attendance-linked revenue."),
            plotOutput("model2_curve",height="220px")),
          research_section(4,"Model 3 — Payroll Efficiency","Evaluate relative production and diminishing marginal returns to player spending.",
            formula_box("RelativeWinning_i=\\frac{WinPct_i}{0.500},\\quad Efficiency_i=\\frac{RelativeWinning_i}{RelativePayroll_i}"),
            p("A ratio above one indicates more relative winning than relative payroll; it is not a direct measure of overall team quality."),
            formula_box("MarginalWins_i(\\Delta P)=162\\times0.0273665\\ln\\left(\\frac{P_i+\\Delta P}{P_i}\\right)"),
            p("A $25M increase predicts roughly 1.28 gross wins at $75M payroll versus 0.42 at $250M. The simulator calculates payroll-weighted historical efficiency and marginal returns for clubs gaining payroll."),
            plotOutput("marginal_returns_plot",height="240px")),
          research_section(5,"Model 4 — CBA Policy Simulation","Combine financial and labor rules with Models 1–3 to evaluate each club.",
            h4("Step 1 — Revenue sharing and compensation"),
            formula_box("MediaPool_i=Revenue_i\\times MediaShare\\times PoolRate"),
            formula_box("OrdinaryPool_i=(Revenue_i-MediaPool_i)\\times SharingRate"),
            formula_box("NetTransfer_i=\\overline{MediaPool}-MediaPool_i+\\overline{OrdinaryPool}-OrdinaryPool_i"),
            p("Revenue transfers are zero-sum. Pooled media is excluded from ordinary sharing; team-specific media revenue is unavailable, so its share is adjustable."),
            formula_box("P_i^*=P_{i,base}+MinSalaryCost_i+ArbitrationCost_i+\\max(NetTransfer_i,0)\\times RequiredSpend"),
            p("Minimum salary increases use estimated player counts by service tier. Earlier arbitration uses the assumed eligible cohort and incremental pay; a separate cohort receives arbitration salary-floor increases. These are gross costs before payroll-rule offsets."),
            h4("Step 2 — Payroll rules"),
            formula_box("Floor:\\ P_i'=\\max(P_i^*,Floor-Offset_i)"),
            formula_box("LowTax:\\ P_i'=P_i^*+\\max(Benchmark-P_i^*-Offset_i,0)\\times Response"),
            formula_box("Cap:\\ P_i'=\\min(P_i^*,Cap-Offset_i)"),
            formula_box("CBT:\\ P_i'=P_i^*-\\max(P_i^*+Offset_i-CBT,0)\\times Response"),
            p("Apply lower restrictions before upper restrictions. Tax response is tax rate times the behavioral multiplier, clipped to 0–1. The cash-to-CBT offset remains fixed; deferred 2028 cap/floor terms are inactive during 2027."),
            h4("Step 3 — Winning and competitive balance"),
            formula_box("Adjusted\\Delta WinPct_i=Raw\\Delta WinPct_i-\\overline{Raw\\Delta WinPct}"),
            formula_box("WinSpread=SD(162\\times PredictedWinPct_i)"),
            formula_box("BalanceChange=100\\times\\frac{Spread_{base}-Spread_{new}}{Spread_{base}}"),
            p("Every win corresponds to a loss. Centering changes preserves total expected wins. Positive competitive balance change means closer team records; payroll Gini separately measures spending inequality."),
            h4("Step 4 — Player and club financial outcomes"),
            formula_box("PlayerComp=\\sum_i P_i'+PrearbPool+SettlementBonuses+VeteranBonuses"),
            formula_box("DirectClubEffect_i=\\Delta Revenue_i+NetTransfer_i-\\Delta Payroll_i-\\Delta CentralBonuses_i"),
            p("Minimum qualifying bonuses are allocated inside the pre-arbitration pool. The direct club effect excludes other operating expenses and tax settlement flows, so it is not profit. CBT and low-spending penalties are reported separately. Free agency and qualifying offers affect bargaining preferences, not individual roster decisions.")),
          research_section(6,"Model 5A — Estimate 2026 Revenue","Build a more recent financial baseline before projecting 2027.",
            formula_box("\\widehat R_{2026}=R_{2025}\\exp[0.047417+0.156374\\ln(A_{2026}/A_{2025})+0.141378\\Delta WinPct]"),
            p("Forbes revenue estimates are released with a lag. Prior revenue, attendance growth and win changes estimate the missing season. The growth intercept is a model estimate, not guaranteed revenue growth."),
            div(class="research-finding",strong("Estimated, not observed.")," The 2026 values remain labeled estimates until the corresponding financial figures are available.")),
          research_section(7,"Model 5B — Winning and Attendance","Translate predicted winning changes into attendance changes.",
            formula_box("\\widehat A_{2027}=A_{2026}\\exp(0.7638659\\Delta WinPct)"),
            p("Ten additional wins imply approximately 4.83% higher attendance under the model. Capacity, ticket prices and local demand may constrain actual attendance."),
            plotOutput("model5_curve",height="220px")),
          research_section(8,"Model 5C — Forecast 2027","Translate simulated win changes into attendance and incremental revenue.",
            formula_box("\\widehat R_{2027}=\\widehat R_{2026}\\exp[0.047417+0.156374\\ln(\\widehat A_{2027}/A_{2026})+0.141378\\Delta WinPct]"),
            p("The interview simulator uses observed 2026 opening-day payroll and season records, with the win-rate baseline normalized to 2,430 league wins. Payroll-rule changes are centered across clubs. The attendance-linked revenue calculation measures the incremental scenario effect, excluding the baseline growth intercept unless the research assumption is changed."),
            p("Opening-day payroll is used as an illustrative CBT proxy; current contracts are not needed for this fixed historical baseline.")),
          research_section(9,"Bargaining & Optimization","Maximize the weaker side's modeled support among economically eligible realistic packages.",
            h4("Support scores based on economic comparisons"),
            formula_box("Score_j=100\\times\\operatorname{clip}\\left(\\frac{x_j-\\min(x_{j,ref})}{\\max(x_{j,ref})-\\min(x_{j,ref})},0,1\\right)"),
            p("Each reference scenario (Current CBA, MLB proposal, MLBPA proposal) is evaluated with identical empirical assumptions. Identical reference values receive neutral 50. Indicators are oriented so higher is favorable. The weights reflect assumptions about how much each side values different economic outcomes. The scores are not voting probabilities."),
            div(class="research-weights",div(h4("MLB support"),tags$ul(tags$li("30% — Competitive balance and payroll equality"),tags$li("25% — Aggregate and worst-club financial effects"),tags$li("20% — Revenue equality and media pooling"),tags$li("25% — Cap and floor alignment"))),
              div(h4("MLBPA support"),tags$ul(tags$li("30% — Total compensation"),tags$li("25% — Labor-market freedom and CBT exposure"),tags$li("15% — Early-career pay"),tags$li("20% — Arbitration, free agency and qualifying-offer rights"),tags$li("10% — Lower-revenue club spending and media pooling")))),
            formula_box("Compromise=\\min(S_{MLB},S_{MLBPA})"),
            formula_box("Viability=\\operatorname{clip}[0.70\\min(S_M,S_P)+0.30(S_M+S_P)/2-0.40|S_M-S_P|,0,100]"),
            h4("Finding the best agreement"),
            p("Compare realistic agreements, refine promising combinations and test three estimates of payroll effects and three estimates of club responses. Choose the highest support score among agreements meeting the economic requirements. No minimum score is imposed."),
            p("Eligibility requires nonnegative central and median competitive balance and compensation changes, a funded bonus pool, and illustrative club-cost limits. Model 3 compares marginal returns to payroll when agreements have similar support. The highest eligible score is verified within the searched combinations, not every conceivable slider value.")),
          research_section(10,"Validation & Limitations","Explain what the model can and cannot establish.",
            p("Historical regression and chronological holdout tests remain in the research code. Model 1 compares payroll-based predictions with .500 and prior-year performance; Model 2 uses revenue benchmarks. The app checks 30-club coverage, zero-sum wins and transfers, funded compensation and the eligible optimizer maximum."),
            p("The models do not establish causal certainty or estimate ratification probabilities. Individual performance, injuries, roster decisions, capacity constraints, complete operating costs and private financial records are not modeled. Revenue is estimated and payroll is a CBT proxy. The tool supports economic comparisons rather than predicting actual agreement outcomes.")),
          h3("Regression results"),DTOutput("regression_table"),h3("Chronological holdout validation"),DTOutput("validation_table")
        ),
        tabPanel("Model Assumptions",
          div(class="page-head",div(class="eyebrow","RESEARCH & BACKGROUND"),h2("Model Assumptions"),p("Optional sensitivity analysis. These inputs are not CBA provisions. Player counts and media shares are illustrative estimates, not observed team-level records.")),
          div(class="assumption-grid",
            div(class="assumption-card",h3("Minimum pay and pre-arbitration"),p("Estimated full-season player counts determine gross costs."),sliderInput("prearb_eligible","Estimated number of players eligible for the bonus pool per team",0,25,12,step=1),
sliderInput("min_players_under2","Estimated minimum-salary players with under 2 years of service",0,26,12,step=1),
sliderInput("min_players_2plus","Estimated minimum-salary players with 2+ years of service",0,14,5,step=1)),
            div(class="assumption-card",h3("Arbitration costs"),p("A $3M arbitration floor and an estimated $2M existing salary imply a $1M increase per affected player, before payroll offsets."),sliderInput("arbitration_payroll","Estimated salary of arbitration-eligible players per team ($M)",0,80,22,step=1),
sliderInput("arb_candidates","Estimated players per team with 2 years of service",0,12,4,step=1),
sliderInput("arb_raise","Estimated salary increase from earlier arbitration ($M/player)",0,8,2,step=0.25),
sliderInput("arb_floor_players","Estimated players affected by an arbitration salary minimum",0,12,3,step=1),
sliderInput("arb_floor_baseline","Estimated current salary of those players ($M)",0.78,5,2,step=0.01)),
            div(class="assumption-card",h3("Media and economic coefficients"),p("Media revenue is an assumption; regression coefficients are research estimates."),sliderInput("media_revenue_pct","Assumed media share of club revenue (%)",0,50,20,step=5),
sliderInput("payroll_coef","Estimated effect of payroll on winning",0.005,0.06,0.0273665,step=0.0001),
sliderInput("attendance_coef","Effect of winning on attendance (Model 5)",0,1.5,0.7638659,step=0.01),
sliderInput("revenue_growth","Estimated underlying revenue growth (Model 5)",0,0.1,0.047417,step=0.001))
          ),actionButton("reset_assumptions","Restore research defaults",class="btn-primary")
        ),

        tabPanel(
          "CBA Explained",
          
          br(),
          
          h2("MLB CBA Terms"),
          tags$details(class="model-details",tags$summary("Current CBA and bargaining proposals"),
          tags$details(
            class = "model-details",
            tags$summary("Current CBA — terms and assumptions"),
            p("This tab shows the existing Current CBA preset used in the research simulator. The economic results use the selected baseline and simplified rules, not the actual financial results of the agreement."),
            p(class = "small-note", "The CBT rate is simplified and revenue-sharing and player revenue-share inputs are modeling assumptions. The preset is not a complete legal summary of the CBA."),
            h3("Policy Settings"),
            DTOutput("current_policy_settings"),
            h3("Modeled Economic Results"),
            DTOutput("current_policy_results"),
            p(tags$a("MLB Collective Bargaining Agreement information", href = "https://www.mlb.com/glossary/transactions/collective-bargaining-agreement", target = "_blank", rel = "noopener noreferrer"))
          ),

          tags$details(
            class = "model-details",
            tags$summary("MLB Proposal — terms and assumptions"),
            p("Last reviewed: November 23, 2026."),
            h3("Reported proposal"),
            p("2028: $258.2M cap and $180.2M floor, using CBT payroll. The current CBT and revenue-sharing system would continue in 2027."),
            p("2027: $1M minimum salary, $65M pre-arbitration pool, changes to free agency and draft compensation. MLB also proposed arbitration settlement and veteran bonuses."),
            p(tags$a("MLB — November 4", href = "https://www.mlb.com/news/mlb-increases-cap-and-floor-in-latest-proposal-sets-2028-target", target = "_blank", rel = "noopener noreferrer"), " | ", tags$a("MLB — November 23", href = "https://www.mlb.com/news/mlb-cba-proposal-minimum-salary-increase", target = "_blank", rel = "noopener noreferrer")),
            p(class = "small-note", "The cap and floor are inactive in the 2027 scenario and can be tested in 2028 against the selected baseline, not a 2028 forecast. The CBT offset, player-count assumptions and spending response are simplified estimates."),
            h3("Policy Settings"),
            DTOutput("mlb_policy_settings"),
            h3("Modeled Economic Results"),
            DTOutput("mlb_policy_results")
          ),

          tags$details(
            class = "model-details",
            tags$summary("MLBPA Proposal — terms and assumptions"),
            p("Last reviewed: November 23, 2026."),
            h3("Reported proposal"),
            p("The union opposes a hard cap. Its opening proposal includes a $300M CBT threshold, a tax on spending below $150M, a $1.5M minimum salary and a $180M pre-arbitration pool."),
            p("The union proposed doubling Super Two eligibility from 22% to 44%, a $3M arbitration salary minimum, earlier free agency for certain players age 30 or older, removing qualifying-offer draft penalties and increasing support for lower-revenue clubs."),
            p(tags$a("MLB Trade Rumors — Super Two details",href="https://www.mlbtraderumors.com/2026/05/mlbpa-releases-details-of-collective-bargaining-proposal.html",target="_blank",rel="noopener noreferrer")),
            p("On November 23, the union accepted equal media-revenue sharing across clubs, with increased support for lower-revenue clubs starting in 2027 under its proposal."),
            p(tags$a("MLBPA — May 27", href = "https://www.mlbplayers.com/press-releases/mlbpa-makes-opening-proposals-to-benefit-all-players-and-build-upon-industry-momentum", target = "_blank", rel = "noopener noreferrer"), " | ", tags$a("AP — reported numeric details", href = "https://apnews.com/article/mlb-labor-negotiations-f2892f59d219d68249c2133afb86291e", target = "_blank", rel = "noopener noreferrer"), " | ", tags$a("MLBPA — November 23", href = "https://www.mlbplayers.com/press-releases/players-agree-to-mlb-proposal-to-share-all-media-revenue-equally-across-clubs-addressing-concerns-about-revenue-disparity-and-blackouts", target = "_blank", rel = "noopener noreferrer")),
            p(class = "small-note", "The scenario uses the published thresholds and compensation figures. The 20% upper tax, 25% lower tax, 20% revenue-sharing rate and 50% required payroll spending are model assumptions. The Super Two expansion and arbitration floor use assumed affected player counts; detailed revenue-sharing incentives are not yet modeled."),
            h3("Illustrative Policy Settings"),
            DTOutput("mlbpa_policy_settings"),
            h3("Modeled Economic Results"),
            DTOutput("mlbpa_policy_results")
          )
          ),
          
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
        ),

        tabPanel(
          "Negotiations Background",
          h2("CBA Negotiations"),
          p("Last reviewed: November 23, 2026. These are manually reviewed updates, not a live news feed."),
          h3("November 23"),
          p("The union agreed to equal media-revenue sharing. MLB updated its player compensation offer."),
          p(tags$a("MLBPA media proposal", href = "https://www.mlbplayers.com/press-releases/players-agree-to-mlb-proposal-to-share-all-media-revenue-equally-across-clubs-addressing-concerns-about-revenue-disparity-and-blackouts", target = "_blank", rel = "noopener noreferrer"), " | ", tags$a("MLB salary proposal", href = "https://www.mlb.com/news/mlb-cba-proposal-minimum-salary-increase", target = "_blank", rel = "noopener noreferrer")),
          h3("November 20"),
          p("The union proposed changes to international amateur signings without an international draft."),
          p(tags$a("MLBPA statement", href = "https://www.mlbplayers.com/press-releases/mlbpa-makes-international-amateur-signing-proposal-to-protect-support-the-rights-of-young-players", target = "_blank", rel = "noopener noreferrer")),
          h3("November 19"),
          p("MLB reaffirmed its position on a salary cap and floor."),
          p(tags$a("MLB bargaining update", href = "https://www.mlb.com/news/commissioner-rob-manfred-discusses-salary-cap-and-floor-proposals", target = "_blank", rel = "noopener noreferrer")),
          h3("November 4"),
          p("MLB proposed delaying the cap and floor until 2028."),
          p(tags$a("MLB transition proposal", href = "https://www.mlb.com/news/mlb-increases-cap-and-floor-in-latest-proposal-sets-2028-target", target = "_blank", rel = "noopener noreferrer")),
          p(class = "small-note", "Historical bargaining snapshot, not a live news feed.")
        ),
        tabPanel("Sources",h2("Data Sources"),
          p("Historical regression datasets: 2011–2025 payroll and wins, 2017–2025 team revenue. The 2026 baseline uses opening-day payroll, regular-season wins and attendance. 2026 revenue is a Model 5A estimate; historical payroll is a CBT proxy."),
          tags$ul(tags$li(tags$a("Forbes MLB team valuations and revenue estimates",href="https://www.forbes.com/mlb-valuations/",target="_blank")),
            tags$li(tags$a("The Baseball Cube: 2026 MLB season summary",href="https://www.thebaseballcube.com/content/mlb_summary/2026/",target="_blank")),
            tags$li(tags$a("Original full economic research project",href="https://github.com/HSEcon/Build-Your-Own-MLB-CBA-Full",target="_blank"))),
          p("The proposal assumptions reflect the November 23, 2026 reviewed snapshot. Negotiation indices are modeled comparisons, not probabilities."))
        ),
        tabPanel("About Me",
          div(style="max-width:800px;margin:8px auto 30px;padding:24px 28px;background:#fff;border:1px solid #dedfe2;border-radius:8px;",
            div(style="font-size:12px;letter-spacing:1px;text-transform:uppercase;color:#657387;font-weight:600;","About the creator"),
            h2("Henry Sills"),
            p(style="font-size:18px;font-weight:500;color:#536579;","Economics, data and baseball"),
            p(style="color:#536579;font-size:15px;","University of Washington | Economics"),
            p("I'm an economics student at the University of Washington with a lifelong interest in baseball. I'm especially interested in how economic incentives, financial decisions and statistical analysis shape the way sports organizations operate."),
            h3("Why I created this project"),
            p("I wanted to combine my interest in baseball with what I've learned in economics and apply it to a real-world problem: how Major League Baseball can improve competitive balance while protecting player compensation and maintaining financially sustainable clubs. I developed this project to make the tradeoffs behind collective bargaining easier to understand and explore."),
            h3("What I learned"),
            p("Through this project, I've worked with historical data, econometric models, financial forecasting, sensitivity analysis and constrained optimization. I've used R and Shiny to turn the research into an interactive tool, with AI-assisted coding and testing support. The project emphasizes transparent assumptions and the limitations of model-based results."),
            h3("Career interests"),
            p("I'm interested in opportunities where I can apply economics, quantitative analysis and problem-solving to real business decisions, particularly in sports analytics, finance and economic research."),
            h3("Explore my work"),
            p(tags$a("GitHub portfolio",href="https://github.com/HSEcon",target="_blank",rel="noopener noreferrer"),"  |  ",
              tags$a("CBA simulator",href="https://hsecon.github.io/Build-Your-Own-MLB-CBA-/",target="_blank",rel="noopener noreferrer"),"  |  ",
              tags$a("Full baseball economics project",href="https://hsecon.github.io/Build-Your-Own-MLB-CBA-Full/",target="_blank",rel="noopener noreferrer"))))
    ))
  )
)

server <- function(
    input,
    output,
    session
) {
  
  observeEvent(input$reset_assumptions,{
    p <- policy_assumptions()
    for(id in c("prearb_eligible","min_players_under2","min_players_2plus","arbitration_payroll","arb_candidates","arb_raise","arb_floor_players","arb_floor_baseline","media_revenue_pct","payroll_coef","attendance_coef","revenue_growth")) updateSliderInput(session,id,value=p[[id]])
    updateSliderInput(session,"behavior_response",value=1)
  })
  output$club_detail_table <- renderDT({
    req(input$club_detail)
    d <- simulation()$team
    row <- d[d$Team_ID == input$club_detail,,drop=FALSE]
    req(nrow(row)==1)
    fields <- c("Original_Payroll_M","New_Payroll_M","Payroll_Change_M","Change_Wins","Direct_Club_Effect_M")
    app_table(data.frame(Measure=c("Baseline payroll ($M)","Scenario payroll ($M)","Payroll change ($M)","Predicted win change","Direct club financial effect ($M)"),Result=round(as.numeric(unlist(row[1,fields])),2)),rownames=FALSE,options=list(dom="t",ordering=FALSE))
  })
  scenario_baseline <- reactive(base)
  comparison_context <- reactive({
    p <- current_policy()
    p[c("scenario_year","media_revenue_pct","media_share_pct","min_players_under2","min_players_2plus","arbitration_payroll","arb_candidates","arb_raise","arb_floor_players","arb_floor_baseline","prearb_eligible","attendance_coef","revenue_growth","payroll_coef")]
  })
  preset_with_context <- function(p) modifyList(complete_policy(p),comparison_context())
  output$baseline_description <- renderText("2026 team baseline | opening-day payroll as CBT proxy | 2026 revenue estimated")
  output$policy_timing_note <- renderUI({
    m <- simulation()$metrics
    tagList(if(m$cap_deferred) div(class="plain-box","Cap and floor begin in 2028 under this proposal. The 2027 scenario uses a simplified CBT. Choose 2028 to test later terms against the same baseline."),
      if(m$prearb_remaining<0) div(class="important-box","The assumed minimum bonus allocation exceeds the selected pool. Increase the pool or reduce the qualifying-player count or minimum bonus. This package is not feasible."))
  })
  output$compensation_breakdown <- renderDT({
    m <- simulation()$metrics
    fixed_policy_table(data.frame(Component=c("Minimum salary cost before payroll-rule offsets","Earlier arbitration cost before payroll-rule offsets","Arbitration salary floor cost before payroll-rule offsets","Pre-arbitration pool (total)","Pre-arbitration pool increase","Minimum bonus allocation within pool","Remaining bonus pool after minimum allocation","Arbitration settlement bonus","Veteran bonuses","Media redistribution (zero-sum)","Predicted attendance change"),
      Estimate=c(fmt1(m$minimum_salary_cost),fmt1(m$earlier_arb_cost),fmt1(m$arbitration_floor_cost),fmt1(m$prearb_pool),fmt1(m$prearb_delta),fmt1(m$prearb_min_allocation),fmt1(m$prearb_remaining),fmt1(m$arbitration_bonus),fmt1(m$veteran_bonus),fmt1(m$media_redistributed),ifelse(is.na(m$attendance_change),"Not modeled",format(round(m$attendance_change),big.mark=","))),Unit=c(rep("$M",10),"Visits")))
  })
  validation <- reactive({research_validation(payroll_data,revenue_data)})
  output$regression_table <- renderDT({
    app_table(validation()$coefficients,rownames=FALSE,options=list(dom="t",scrollX=TRUE)) %>% formatRound(c("Estimate","SE","T","R_squared","Adjusted_R_squared"),4) %>% formatSignif("P",4)
  })
  output$validation_table <- renderDT({
    app_table(validation()$validation,rownames=FALSE,options=list(dom="t",scrollX=TRUE)) %>% formatRound("RMSE",5)
  })
  output$model1_curve <- renderPlot({
    x <- seq(.5,2,length.out=100)
    plot(x,162*payroll_effect*log(x),type="l",lwd=3,col="#245d91",xlab="New payroll / baseline payroll",ylab="Predicted gross win change",bty="l"); abline(h=0,v=1,lty=2,col="gray65")
  })
  output$model2_curve <- renderPlot({
    x <- seq(-15,15,length.out=100)
    plot(x,100*expm1(revenue_effect*x/162),type="l",lwd=3,col="#245d91",xlab="Change in wins",ylab="Predicted revenue change (%)",bty="l"); abline(h=0,v=0,lty=2,col="gray65")
  })
  output$model5_curve <- renderPlot({
    x <- seq(-15,15,length.out=100)
    plot(x,100*expm1(.7638659*x/162),type="l",lwd=3,col="#245d91",xlab="Change in wins",ylab="Predicted attendance change (%)",bty="l"); abline(h=0,v=0,lty=2,col="gray65")
  })
  output$marginal_returns_plot <- renderPlot({
    x <- seq(50,350,by=5)
    plot(x,162*payroll_effect*log1p(25/x),type="l",lwd=3,col="#245d91",xlab="Initial payroll ($M)",ylab="Predicted marginal wins",main="Diminishing marginal returns to an additional $25M")
    grid()
  })
  policy_settings_table <- function(policy) {
    upper <- if (policy$upper_rule == "cap") "Salary cap" else if (policy$upper_rule == "cbt") "CBT" else "None"
    lower <- if (policy$lower_rule == "floor") "Payroll floor" else if (policy$lower_rule == "tax") "Low-spending tax" else "None"
    data.frame(
      Rule = c("High-payroll rule", "Upper payroll threshold ($M)", "Upper tax rate (%)",
        "Low-payroll rule", "Lower payroll threshold ($M)", "Lower tax rate (%)",
        "Revenue sharing assumption (%)", "Required payroll spending assumption (%)", "Equal media sharing",
        "Minimum salary: under 2 years ($M)", "Minimum salary: 2+ years ($M)",
        "Pre-arbitration bonus pool ($M)", "Free agency eligibility", "Qualifying offer"),
      Setting = c(upper, policy$upper_value, policy$upper_tax_rate, lower,
        ifelse(is.na(policy$lower_value), "Not applicable", policy$lower_value),
        policy$lower_tax_rate, policy$revenue_sharing, policy$required_spending,
        ifelse(policy$central_media, "Yes", "No"), policy$minimum_salary_under2, policy$minimum_salary_2plus,
        policy$prearb_pool, ifelse(policy$free_agency == "6", "Generally 6 years", "5 years for certain age-30+ players"),
        ifelse(policy$qualifying_offer, "Retained", "Removed"))
    )
  }
  policy_results_table <- function(policy) {
    m <- simulate_policy(preset_with_context(policy),baseline=scenario_baseline())$metrics
    data.frame(
      Metric = c("Payroll Gini coefficient", "Win Total Spread", "Competitive Balance Change",
        "Modeled Player Compensation ($M)", "Total Payroll Change ($M)",
        "Predicted Revenue Change ($M)", "Direct Club Financial Effect ($M)"),
      Result = c(fmt3(m$gini), fmt2(m$win_spread),
        paste0(fmt1(m$competitive_balance_change), "%"), fmt1(m$player_comp),
        fmt1(m$payroll_change), fmt1(m$revenue_change), fmt1(m$club_effect))
    )
  }
  fixed_policy_table <- function(d) {
    app_table(d, rownames = FALSE, options = list(dom = "t", ordering = FALSE, paging = FALSE))
  }
  output$current_policy_settings <- renderDT(fixed_policy_table(policy_settings_table(current_cba_policy())))
  output$current_policy_results <- renderDT(fixed_policy_table(policy_results_table(current_cba_policy())))
  output$mlb_policy_settings <- renderDT(fixed_policy_table(policy_settings_table(mlb_proposal_policy())))
  output$mlb_policy_results <- renderDT(fixed_policy_table(policy_results_table(mlb_proposal_policy())))
  output$mlbpa_policy_settings <- renderDT(fixed_policy_table(policy_settings_table(mlbpa_proposal_policy())))
  output$mlbpa_policy_results <- renderDT(fixed_policy_table(policy_results_table(mlbpa_proposal_policy())))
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
      qualifying_offer = input$qualifying_offer,
      scenario_year=as.integer(input$scenario_year %||% "2027"),
      media_share_pct=input$media_share_pct %||% 100,media_revenue_pct=input$media_revenue_pct %||% 20,
      media_start=as.integer(input$media_start %||% "2027"),cap_start=as.integer(input$cap_start %||% "2027"),
      min_players_under2=input$min_players_under2 %||% 12,min_players_2plus=input$min_players_2plus %||% 5,
      prearb_min_bonus=input$prearb_min_bonus %||% 0,prearb_eligible=input$prearb_eligible %||% 12,
      arbitration_payroll=input$arbitration_payroll %||% 22,arbitration_bonus_pct=input$arbitration_bonus_pct %||% 0,
      arbitration_bonus_start=as.integer(input$arbitration_bonus_start %||% "2028"),veteran_bonus=input$veteran_bonus %||% 0,
      super_two_pct=input$super_two_pct %||% 22,arb_candidates=input$arb_candidates %||% 4,arb_raise=input$arb_raise %||% 2,
      min_arb_salary=input$min_arb_salary %||% 0,arb_floor_players=input$arb_floor_players %||% 3,arb_floor_baseline=input$arb_floor_baseline %||% 2,
      attendance_coef=input$attendance_coef %||% 0.7638659,revenue_growth=input$revenue_growth %||% 0.047417,payroll_coef=input$payroll_coef %||% payroll_effect
    )
  })
  
  observe({
    req(input$upper_rule, input$lower_rule)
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
      payroll_coef = current_policy()$payroll_coef,
      behavior_multiplier = input$behavior_response,
      full = TRUE,baseline=scenario_baseline()
    )
  })
  
  scores <- reactive({
    
    negotiation_scores(
      current_policy(),
      simulation()$metrics
    )
  })
  
  best_result <- reactiveVal(NULL)
  
  load_setup <- function(p) {
    p <- complete_policy(p)
    updateSliderInput(session,"media_share_pct",value=p$media_share_pct)
    updateSelectInput(session,"cap_start",selected=as.character(p$cap_start))
    updateSelectInput(session,"media_start",selected=as.character(p$media_start))
    updateSelectInput(session,"arbitration_bonus_start",selected=as.character(p$arbitration_bonus_start))
    updateSliderInput(session,"arbitration_bonus_pct",value=p$arbitration_bonus_pct)
    updateSliderInput(session,"veteran_bonus",value=p$veteran_bonus)
    updateSliderInput(session,"prearb_min_bonus",value=p$prearb_min_bonus)
    updateSliderInput(session,"super_two_pct",value=p$super_two_pct)
    updateSliderInput(session,"min_arb_salary",value=p$min_arb_salary)
    updateSelectInput(session, "upper_rule", selected = p$upper_rule)
    if (p$upper_rule == "cap") updateSliderInput(session, "cap_value", value = p$upper_value)
    if (p$upper_rule == "cbt") {
      updateSliderInput(session, "cbt_value", value = p$upper_value)
      updateSliderInput(session, "cbt_rate", value = p$upper_tax_rate)
    }
    updateSelectInput(session, "lower_rule", selected = p$lower_rule)
    if (p$lower_rule == "floor") updateSliderInput(session, "floor_value", value = p$lower_value)
    if (p$lower_rule == "tax") {
      updateSliderInput(session, "low_benchmark", value = p$lower_value)
      updateSliderInput(session, "low_tax_rate", value = p$lower_tax_rate)
    }
    updateSliderInput(session, "revenue_sharing", value = p$revenue_sharing)
    updateSliderInput(session, "required_spending", value = p$required_spending)
    updateCheckboxInput(session, "central_media", value = p$central_media)
    updateSliderInput(session, "player_revenue_share", value = p$player_revenue_share)
    updateSliderInput(session, "minimum_salary_under2", value = p$minimum_salary_under2)
    updateSliderInput(session, "minimum_salary_2plus", value = p$minimum_salary_2plus)
    updateSliderInput(session, "prearb_pool", value = p$prearb_pool)
    updateSelectInput(session, "arbitration", selected = p$arbitration)
    updateSelectInput(session, "free_agency", selected = p$free_agency)
    updateCheckboxInput(session, "qualifying_offer", value = p$qualifying_offer)
    updateSliderInput(session, "behavior_response", value = 1)
  }

  observeEvent(input$load_current, load_setup(current_cba_policy()))
  observeEvent(input$load_mlb, load_setup(mlb_proposal_policy()))
  observeEvent(input$load_mlbpa, load_setup(mlbpa_proposal_policy()))

  observeEvent(input$reset_inputs, {
    p <- current_cba_policy()
    p$required_spending <- 50
    p$minimum_salary_under2 <- 0.90
    p$minimum_salary_2plus <- 1.00
    p$prearb_pool <- 65
    p$free_agency <- "5_age30"
    p$qualifying_offer <- FALSE
    load_setup(p)
    updateSliderInput(session, "cap_value", value = 258.2)
    updateSliderInput(session, "floor_value", value = 180.2)
    updateSliderInput(session, "low_benchmark", value = 150)
    updateSliderInput(session, "low_tax_rate", value = 25)
  })

  observeEvent(input$find_best, {
    terms <- current_policy()
    baseline <- scenario_baseline()
    result <- tryCatch(withProgress(message="Searching CBA packages...",value=0,{
      optimize_cba(terms,baseline,input$behavior_response,isTRUE(input$lock_player_terms),
        progress=function(i,n,stage) {
          setProgress(value=if(stage=="screen") .65*i/n else .65+.35*i/n,
            detail=if(stage=="screen") paste("Screening",i,"of",n,"packages") else paste("Sensitivity tests",i,"of",n))
        })
    }),error=function(e) { showNotification(conditionMessage(e),type="warning",duration=10); NULL })
    best_result(result)
    if(is.null(result)) return()
    updateSelectInput(session,"best_objective",choices=setNames(as.character(seq_len(nrow(result$alternatives))),result$alternatives$Objective),selected="1")
  })
  observeEvent(list(input$scenario_year,input$media_revenue_pct,input$min_players_under2,input$min_players_2plus,input$prearb_eligible,input$arbitration_payroll,input$arb_candidates,input$arb_raise,input$arb_floor_players,input$arb_floor_baseline,input$attendance_coef,input$revenue_growth,input$payroll_coef,input$behavior_response), { best_result(NULL) },ignoreInit=TRUE)

  output$policy_name <- renderText({
    policy_label(
      current_policy()
    )
  })
  
  output$player_comp_change <- renderText(money_text(simulation()$metrics$player_comp_change,1))
  output$club_effect <- renderText(money_text(simulation()$metrics$club_effect,1))
  output$result_support_bars <- renderUI({
    s <- scores()
    tagList(lapply(c("MLB Support","MLBPA Support","Compromise Score"),function(label){
      v <- switch(label,"MLB Support"=s$mlb,"MLBPA Support"=s$mlbpa,s$compromise)
      div(class="support-row",div(class="support-label",span(label),strong(score_text(v))),
        div(class="support-track",div(class="support-fill",style=paste0("width:",v,"%"))))
    }))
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
            m$baseline_win_spread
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
    plot_data <- simulation()$team %>% group_by(Payroll_Change_M,Change_Wins) %>%
      summarise(Clubs=paste(Team_Name,collapse="<br>"),Count=n(),.groups="drop") %>%
      mutate(Hover=paste0("<b>",Count,ifelse(Count==1," club"," clubs"),"</b><br>",Clubs,
        "<br>Payroll change: ",money_text(Payroll_Change_M,2),"<br>Predicted win change: ",sprintf("%+.3f",Change_Wins)),
        PointSize=8+3*sqrt(Count),Color=ifelse(Change_Wins>1e-8,"#25816b",ifelse(Change_Wins< -1e-8,"#b65b54","#718398")))
    xr <- max(10,abs(plot_data$Payroll_Change_M))*1.10
    yr <- max(.5,abs(plot_data$Change_Wins))*1.15
    plot_ly(plot_data,x=~Payroll_Change_M,y=~Change_Wins,type="scatter",mode="markers",
      text=~Hover,hoverinfo="text",marker=list(size=plot_data$PointSize,color=plot_data$Color,opacity=.85,line=list(color="#ffffff",width=1.2))) %>%
      layout(xaxis=list(title="Change in payroll ($M)",range=c(-xr,xr),automargin=TRUE,zeroline=TRUE,zerolinecolor="#9aa9b8",gridcolor="#e8edf2"),
        yaxis=list(title="Predicted change in wins",range=c(-yr,yr),automargin=TRUE,zeroline=TRUE,zerolinecolor="#9aa9b8",gridcolor="#e8edf2"),
        font=list(family="Arial",color="#31465b"),paper_bgcolor="#ffffff",plot_bgcolor="#ffffff",
        hovermode="closest",margin=list(b=60,l=65,r=20,t=10)) %>% config(displaylogo=FALSE)
  })

  output$payroll_lorenz <- renderPlotly({
    s <- simulation()$team
    lorenz <- function(x) c(0,cumsum(sort(x))/sum(x))
    p <- seq(0,1,length.out=nrow(s)+1)
    plot_ly(x=p,y=p,type="scatter",mode="lines",name="Equal payrolls",line=list(color="#9aa9b8",dash="dash"),hoverinfo="skip") %>%
      add_lines(x=p,y=lorenz(s$Original_Payroll_M),name="Baseline",line=list(color="#718398")) %>%
      add_lines(x=p,y=lorenz(s$New_Payroll_M),name="Selected CBA",line=list(color="#245d91",width=3)) %>%
      layout(xaxis=list(title="Cumulative share of clubs",tickformat=".0%"),yaxis=list(title="Cumulative share of payroll",tickformat=".0%"),
        legend=list(orientation="h",x=0,y=-.23),margin=list(b=90,l=65,t=8,r=10)) %>% config(displaylogo=FALSE)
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
        
        `Baseline Payroll ($M)` =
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
      app_table(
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
        
        `Baseline Payroll ($M)` =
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
    
    app_table(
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
      "/100"
    )
  })
  
  output$negotiation_verdict <- renderText({
    s <- scores()
    paste(if(s$mlb<s$mlbpa) "MLB is the limiting side." else if(s$mlbpa<s$mlb) "MLBPA is the limiting side." else "Both indices are equal.",
      "Difference between support scores:",fmt1(s$gap),"points.")
  })

  output$bargaining_benchmarks <- renderDT({
    app_table(scores()$benchmark_components %>% mutate(across(where(is.numeric),~round(.x,3))),rownames=FALSE,options=list(dom="t",scrollX=TRUE))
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
      app_table(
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
      app_table(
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
            "% improvement in competitive balance versus the selected baseline."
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
  
  output$optimizer_alternatives <- renderDT({
    b <- best_result();req(b)
    d <- b$alternatives
    policies <- b$alternative_policies
    app_table(data.frame(Objective=d$Objective,Setup=vapply(policies,policy_label,character(1)),`MLB support`=round(d$central_mlb,1),`MLBPA support`=round(d$central_mlbpa,1),`Compromise score (/100)`=round(d$central_compromise,2),`Economic index (/100)`=round(100*d$median_economic,2),`Median competitive balance change (%)`=round(d$median_balance,2),`Median player change ($M)`=round(d$median_player_comp,1),`Balance and player pay maintained`=ifelse(d$qualified,"Yes","No"),check.names=FALSE),rownames=FALSE,options=list(dom="t",ordering=FALSE,scrollX=TRUE))
  })
  output$best_search_summary <- renderUI({
    
    b <- best_result()
    
    req(b)
    
    total_runs <-
      b$screened + b$tested *
      b$assumptions
    
    div(
      class = "plain-box",
      
      strong(if(b$qualified) "Highest mutual support among economically eligible screened packages" else "No economically qualifying package found — financial tradeoff only"),
      p(paste0("Compromise score: ",fmt2(b$best$central_compromise),"/100. Economic comparison score: ",fmt2(100*b$best$median_economic),"/100. Neither is an acceptance probability.")),
      p(paste("Higher-scoring candidate audit:",b$checked_for_max,"packages checked in descending mutual support order.")),
      p(paste0("Starting weaker-side support: ",fmt1(b$starting_support),"/100. Highest central weaker-side support found (realistic ranges and cost limits): ",fmt1(b$best_central_support),"/100. A high score alone does not show that an agreement is affordable or improves competitive balance. The chosen package maximizes central mutual support among economically eligible screened packages; no minimum bargaining score applies.")),
      p(paste("Initial search:",format(b$screened,big.mark=","),"packages. Agreements tested under different assumptions:",b$tested,"packages. The search finds the best eligible agreement among the combinations tested.")),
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
          "/100 and Estimated Negotiation Viability of ",
          fmt1(
            b$scores$viability
          ),
          "/100."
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
      "/100"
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
            m$baseline_win_spread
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
          "Estimated Negotiation Viability is ",
          fmt1(
            s$viability
          ),
          "/100."
        )
      ),
      
      tags$li(
        if(b$locked) "Player pay and rights were held fixed." else "The search considered alternative compensation and player-rights packages."
      )
    )
  })
  
  observeEvent(input$apply_best, {
    b <- best_result();req(b)
    i <- as.integer(input$best_objective %||% "1")
    req(i>=1,i<=length(b$alternative_policies))
    load_setup(b$alternative_policies[[i]])
    updateSliderInput(session,"behavior_response",value=b$behavior)
  })

  output$comparison_table <- renderDT({
    policy_column <- function(policy) {
      policy <- preset_with_context(policy)
      sim <- simulate_policy(policy,payroll_coef=policy$payroll_coef,behavior_multiplier=1,full=FALSE,baseline=scenario_baseline())
      metrics_column(sim$metrics,negotiation_scores(policy,sim$metrics))
    }
    metrics_column <- function(m, s) {
      c(fmt3(m$gini), paste0(fmt2(m$win_spread), " wins"),
        percent_text(m$competitive_balance_change, 1),
        paste0("$", fmt2(m$player_comp / 1000), "B"),
        money_text(m$payroll_change, 1), money_text(m$revenue_change, 1),
        score_text(s$mlb), score_text(s$mlbpa), score_text(s$compromise),
        score_text(s$viability))
    }
    b <- best_result()
    comparison <- data.frame(
      Metric = c("Payroll Gini coefficient", "Win Total Spread", "Competitive Balance Change",
        "Modeled Player Compensation", "Total Payroll Change", "Predicted Revenue Change",
        "MLB Support", "MLBPA Support", "Compromise Score", "Negotiation Viability"),
      "Current CBA" = policy_column(current_cba_policy()),
      "MLB Proposal Scenario" = policy_column(mlb_proposal_policy()),
      "MLBPA Scenario" = policy_column(mlbpa_proposal_policy()),
      "Selected Setup" = metrics_column(simulation()$metrics, scores()),
      "Best Compromise" = if (is.null(b)) rep("Run Best Compromise", 10)
        else metrics_column(b$simulation$metrics, b$scores),
      check.names = FALSE
    )
    app_table(comparison, rownames = FALSE,
      options = list(paging = FALSE, searching = FALSE, ordering = FALSE, info = FALSE, scrollX = TRUE))
  })
}

shinyApp(
  ui = ui,
  server = server
)
