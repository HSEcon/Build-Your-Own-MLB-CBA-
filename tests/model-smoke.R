setwd("app")
e <- new.env(parent = globalenv())
sys.source("app.R", envir = e)
stopifnot(nrow(e$base)==30L, length(unique(e$base$Team_ID))==30L, abs(sum(e$base$Win_Pct)*162-2430)<1e-7, all(is.finite(e$base$Revenue_Millions)))
for (p in list(e$current_cba_policy(), e$mlb_proposal_policy())) {
  x <- e$simulate_policy(p)
  stopifnot(nrow(x$team)==30L, all(is.finite(x$team$New_Payroll_M)),
    all(x$team$New_Payroll_M>0), all(is.finite(x$team$Predicted_Wins)),
    abs(sum(x$team$Change_Wins))<1e-7, abs(sum(x$team$Predicted_Wins)-2430)<1e-7,
    is.finite(x$metrics$competitive_balance_change),
    is.finite(x$metrics$player_comp_change),
    is.finite(x$metrics$club_effect))
  if (p$upper_rule=="cap") stopifnot(all(x$team$New_Payroll_M<=p$upper_value+1e-7))
  if (p$lower_rule=="floor") stopifnot(all(x$team$New_Payroll_M>=p$lower_value-1e-7))
}
cat("PASS: 30 clubs, finite outputs, zero-sum win changes, hard cap/floor constraints.\n")
