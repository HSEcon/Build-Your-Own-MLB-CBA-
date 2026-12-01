# Build Your Own MLB CBA

Standalone interview edition of the full MLB economics research project. Original light split-screen interface; full site's current policy engine, benchmark-relative bargaining scores and constrained robust optimizer, using the fixed 2026 team baseline. No player analytics, transactions or front-office tools.

2026 payroll, winning and attendance are taken from the original research inputs. Model 5A estimates 2026 revenue. Win rates are centered to 2,430 league wins on a 162-game schedule; historical opening-day payroll is an illustrative CBT proxy. Historical regression samples remain unchanged. Policy assumptions reflect the November 23, 2026 reviewed snapshot; support indices are not ratification probabilities.

Run locally: install shiny, tidyverse, plotly, DT and digest, then shiny::runApp("app"). Pages uses a validation-gated Shinylive export. Enable GitHub Actions in Settings → Pages if needed.

Full project: https://github.com/HSEcon/Build-Your-Own-MLB-CBA-Full
