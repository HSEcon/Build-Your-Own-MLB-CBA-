setwd("app")
e <- new.env(parent=globalenv())
sys.source("app.R", envir=e)
stopifnot(nrow(e$base)==30L, !anyDuplicated(e$base$Team_ID),
          abs(sum(e$base$Win_Pct)*162-2430)<1e-7, all(is.finite(e$base$Revenue_Millions)), all(e$base$Attendance>0))
for (p in list(e$current_cba_policy(), e$mlb_proposal_policy(), e$mlbpa_proposal_policy())) {
  for(y in c(2027,2028)) {
    p <- e$complete_policy(p); p$scenario_year <- y
    x <- e$simulate_policy(p); sc <- e$negotiation_scores(p,x$metrics)
    stopifnot(nrow(x$team)==30L, all(is.finite(x$team$New_Payroll_M)), all(x$team$New_Payroll_M>0),
      abs(sum(x$team$Predicted_Wins)-2430)<1e-7,
      abs(sum(x$team$Media_Transfer_M))<1e-7, abs(sum(x$team$Ordinary_Revenue_Transfer_M))<1e-7,
      all(is.finite(unlist(sc[c("mlb","mlbpa","compromise","viability")]))),
      abs(sc$compromise-min(sc$mlb,sc$mlbpa))<1e-9)
    if(p$upper_rule=="cap" && y>=p$cap_start) {
      stopifnot(all(x$team$Projected_CBT_Payroll_M<=p$upper_value+1e-7))
      if(p$lower_rule=="floor") stopifnot(all(x$team$Projected_CBT_Payroll_M>=p$lower_value-1e-7))
    }
  }
}
p <- e$complete_policy(e$mlbpa_proposal_policy())
p$scenario_year <- 2028
b <- e$optimize_cba(p,e$base)
stopifnot(nrow(b$alternatives)>0, b$assumptions==9, b$screened>0,
          b$best$central_compromise>=max(b$ranked_packages$central_compromise)-1e-8)
if(b$qualified) stopifnot(abs(b$best$central_compromise-b$verified_max)<1e-8)
cat("PASS: current policy engine, 2026 baseline, negotiation scores, zero-sum wins/transfers, deferred cap/floor and robust optimizer.\n")
