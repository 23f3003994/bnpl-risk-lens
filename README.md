# BNPL Risk Lens

An interactive R Shiny dashboard that explores who is most likely to default on Buy Now, Pay Later (BNPL), and why.

- **Live dashboard:** https://theertha.shinyapps.io/bnpl-risk-lens/
- **Video walkthrough (2 min):** https://youtu.be/P3GzW1AMnXE

> The free hosting puts the app to sleep when idle, so the first load can take a few seconds.

## What it shows

The dashboard uses 10,000 synthetic shoppers, each labelled with a default risk of Low, Medium or High. It has seven tabs:

| Tab | What you can do |
|---|---|
| Overview | See the risk split (88.0% Low, 6.8% Medium, 5.2% High) and click a group to compare it with everyone else |
| Simulator | Enter an income, debt, credit score and late-payment answer, then see which shoppers are similar and how risky they are |
| Segments | Filter by employment, age and other traits to see how High risk changes |
| Categories | Compare High-risk rates across shopping categories, with a simple test of whether the differences are real |
| Risk map | Find the employment and category combinations where High risk is most concentrated |
| Data | Browse and download the table behind the charts |
| Notes | Read the data source, assumptions and limits |

## Main findings

- High risk is concentrated in a few groups. **36.8% of unemployed shoppers are High risk, against 0.2% of employed ones.**
- Shoppers who have paid late before are High risk far more often than those who never have.
- Age and shopping category barely matter once employment is taken into account.
- Risk is linked most strongly to debt-to-income ratio, then income and credit score.

## Data

`bnpl_data.csv` is the Kaggle dataset
[Buy Now Pay Later (BNPL) Default Risk](https://www.kaggle.com/datasets/itzzomkar/buy-now-pay-later-bnpl-default-risk)
by Omkar Kadam.

- It is **synthetic**, not real customers.
- The author modelled `Default_Risk` from debt-to-income ratio, credit score and late-payment history, so strong links with those three are built into the data.
- About 3% of `Income_USD` and `Credit_Score` values are missing on purpose. They are left as they are, not filled in.

## Run it yourself

1. Install R, then the packages:

   ```r
   install.packages(c("shiny", "bslib", "plotly", "dplyr", "tidyr", "scales", "DT"))
   ```

2. Put `app.R`, `logo.R` and `bnpl_data.csv` in one folder.
3. Run:

   ```r
   shiny::runApp("path/to/that/folder")
   ```

The fonts (Fraunces, Inter, JetBrains Mono) load from Google Fonts, so they need an internet connection. Without one, the app falls back to system fonts.

## Files

| File | Purpose |
|---|---|
| `app.R` | The dashboard (interface and charts) |
| `logo.R` | The logo in the navigation bar |
| `bnpl_data.csv` | The dataset |

## About

Built by Theertha T for the Visualization course project, Chennai Mathematical Institute.
Made with R, Shiny, bslib and plotly.
