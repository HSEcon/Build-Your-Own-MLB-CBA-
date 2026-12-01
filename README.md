# Build Your Own MLB CBA

An independent sports economics research project and interactive CBA simulator. Explore how salary caps, payroll floors, luxury taxes and revenue sharing affect competitive balance, player compensation and club economics across all 30 MLB teams.

This standalone interview edition restores the original R Shiny interface and the original econometric research models. It uses a fixed 2025 team baseline and November 19, 2026 policy assumptions, not a live transaction or bargaining feed. Negotiation scores are illustrative model indices, not actual ratification probabilities.

## Run locally
```r
install.packages(c("shiny", "tidyverse", "plotly", "DT"))
shiny::runApp("app")
```

Source: [original simulator](https://github.com/HSEcon/Build-Your-Own-MLB-CBA-Full/commit/9d55d547ee21c0c7aefd3ea0103f259f380688aa). Full baseball analytics project: [separate repository](https://github.com/HSEcon/Build-Your-Own-MLB-CBA-Full).

GitHub Pages deployment is gated on model and export validation. If necessary, select GitHub Actions under Settings → Pages → Build and deployment.
