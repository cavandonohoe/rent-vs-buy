# Rent vs. Buy Calculator

[![Deploy to Connect Cloud](https://github.com/cavandonohoe/rent-vs-buy/actions/workflows/deploy.yml/badge.svg)](https://github.com/cavandonohoe/rent-vs-buy/actions/workflows/deploy.yml)
[![R tests](https://github.com/cavandonohoe/rent-vs-buy/actions/workflows/test.yml/badge.svg)](https://github.com/cavandonohoe/rent-vs-buy/actions/workflows/test.yml)

**Live app:** [cavandonohoe-rent-vs-buy.share.connect.posit.cloud](https://cavandonohoe-rent-vs-buy.share.connect.posit.cloud/) (hosted on Posit Connect Cloud)

[![Screenshot of the Rent vs. Buy calculator showing the verdict, breakeven cards, and net-worth-over-time chart](man/figures/screenshot.png)](https://cavandonohoe-rent-vs-buy.share.connect.posit.cloud/)

An interactive Shiny app that compares the financial outcome of buying a home versus renting and investing the difference. Adjust any assumption and see the impact in real time.

## What it does

Both scenarios start with the same amount of cash (equal to the buyer's down payment + closing costs). The buyer spends it on the house; the renter invests it. Each month, whoever pays less for housing invests the difference. At the end of your time horizon, the app compares total net worth.

### Inputs

| Category | Parameters |
|---|---|
| **Home Purchase** | Price, down payment %, mortgage rate, loan term (15/20/30), closing costs, appreciation rate, selling costs |
| **Ownership Costs** | Property tax rate, Prop 13 assessment cap, insurance, maintenance |
| **Rental** | Monthly rent, annual rent increase |
| **Financial** | Investment return rate, inflation rate |
| **Personal** | Gross monthly income, time horizon |

### Outputs

- **Verdict** — which option wins and by how much
- **Net worth over time** — two-line chart (buy vs. rent + invest)
- **Monthly cost comparison** — how housing costs diverge over time
- **Equity breakdown** — home value, loan balance, and net equity
- **Breakeven analysis** — sensitivity chart sweeping home prices to find the inflection point
- **Amortization table** — year-by-year mortgage breakdown alongside rent vs. buy net worth
- **Summary table** — key metrics at milestone years
- **How It Works** — plain-English explainer of every concept and assumption

### Saving inputs

Inputs auto-save to your browser, so reopening the app on the same device restores everything. The **Saved Inputs** panel in the sidebar also lets you:

- **Copy shareable link** — encodes all inputs in the URL. Open it on another device or send it to someone to load the same scenario.
- **Download inputs (.json)** — save the current scenario to a file. Useful for keeping multiple scenarios or moving between devices/browsers.
- **Load inputs (.json)** — restore from a downloaded file.
- **Reset to defaults** — clear saved inputs and restore the starting values.

### Breakeven metrics

- **Breakeven Home Price** — max price where buying still wins
- **Breakeven Rent** — min rent where buying beats renting
- **Breakeven Year** — when the buy line crosses above rent

## California / Prop 13

The model supports assessment caps. In California, property tax is based on purchase price (not market value) and the assessed value can only increase 2%/year regardless of appreciation. This is the default. To model other states, set the assessment growth cap equal to your home appreciation rate.

Rent increase defaults to 2%/year based on Santa Monica rent control (75% of CPI, capped at 3%).

## Run locally

```bash
git clone https://github.com/cavandonohoe/rent-vs-buy.git
cd rent-vs-buy
Rscript -e 'shiny::runApp("app.R")'
```

**Requirements:** R with `shiny`, `bslib`, `shinyWidgets`, `ggplot2`, `scales`, `jsonlite`.

```r
install.packages(c("shiny", "bslib", "shinyWidgets", "ggplot2", "scales", "jsonlite"))
```

## Deploy to Posit Connect Cloud

Pushes to `main` that touch `app.R` auto-deploy via the [Deploy workflow](.github/workflows/deploy.yml). The workflow needs two repo secrets, `RSCONNECT_CLIENT_ID` and `RSCONNECT_CLIENT_SECRET` (create them at <https://login.posit.cloud/identity/credentials> with "Use with: Connect Cloud"), and two repo variables: `RSCONNECT_USERNAME` (the Connect Cloud account name) and `CONNECT_CONTENT_ID` (the UUID in the app's `https://connect.posit.cloud/<account>/content/<content-id>` URL).

To deploy manually (rsconnect 1.11.0 or newer), point the local deployment record at the Connect Cloud content first, or `deployApp()` creates a duplicate item instead of updating the app:

```r
rsconnect::migrateToConnectCloud(".", contentId = "<content-id>", appName = "rent-vs-buy")
rsconnect::deployApp(".")
```

## What the model does NOT include

- Tax benefits (mortgage interest deduction, capital gains exclusion)
- PMI (if down payment < 20%)
- Rental income from house-hacking
- Emotional factors (stability, freedom to renovate, maintenance stress)

Tax benefits tend to favor buying; PMI and emotional costs tend to favor renting. For most people these roughly offset.
