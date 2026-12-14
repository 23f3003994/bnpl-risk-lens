# =====================================================================
#  BNPL Risk Lens  -  an analytics dashboard for Buy-Now-Pay-Later default risk
#  Author: Theertha T   |   Course: Visualization (CMI)
#  Data  : bnpl_data.csv  (10,000 synthetic BNPL shoppers, 11 columns)
#
#  Run   : keep this file and bnpl_data.csv in the SAME folder, then
#          shiny::runApp()   (or press "Run App" in RStudio)
#  Needs : shiny, bslib (>= 0.6), plotly, dplyr, tidyr, scales, DT
#  Theme : opens in dark mode; use the moon/sun switch (top right) for light.
# =====================================================================
library(shiny)
library(bslib)
library(plotly)
library(dplyr)
library(tidyr)
library(scales)
library(DT)
source("logo.R")

# ---------------------------------------------------------------------
# 1. DATA PREPARATION (runs once at start-up)
# ---------------------------------------------------------------------
risk_levels <- c("Low", "Medium", "High")

# -------------------------------------------------------------------------


# Risk colours: teal / amber / vermilion. Checked for colour-blind separation
# against both the dark and the light card surfaces.
risk_cols <- c(Low = "#1B8F7C", Medium = "#CC8A22", High = "#C8432B")

MIN_N <- 50   # groups smaller than this are flagged as unreliable
FONT  <- "Inter, 'Segoe UI', system-ui, sans-serif"
# ---- Headline font: change this one word to switch ("Fraunces", "Cormorant Garamond", "Newsreader") ----
HEAD_FONT <- "Fraunces"
HEAD <- list(
  "Fraunces"           = list(q = "Fraunces:opsz,wght@9..144,300..700", w = 400, scale = 1.00, track = "0.005em"),
  "Cormorant Garamond" = list(q = "Cormorant+Garamond:ital,wght@0,400..700;1,400..700", w = 500, scale = 1.18, track = "0em"),
  "Newsreader"         = list(q = "Newsreader:ital,opsz,wght@0,6..72,400..600;1,6..72,400..600", w = 400, scale = 1.00, track = "0em")
)[[HEAD_FONT]]
MONO  <- "'JetBrains Mono', ui-monospace, Menlo, Consolas, monospace"

if (!file.exists("bnpl_data.csv")) stop("bnpl_data.csv not found. Put it in the same folder as app.R.")

df <- read.csv("bnpl_data.csv", stringsAsFactors = FALSE)
df$Default_Risk         <- factor(df$Default_Risk, levels = risk_levels)
df$Late_Payment_History <- factor(df$Late_Payment_History, levels = c("No", "Yes"))
df$Employment_Status    <- factor(df$Employment_Status)
df$Shopping_Category_Most_Frequent <- factor(df$Shopping_Category_Most_Frequent)

# Engineered features. Missing income / credit values stay NA (not imputed).
df$Debt_to_Income <- df$Total_BNPL_Debt_USD / df$Income_USD
df$Debt_to_Income[!is.finite(df$Debt_to_Income)] <- NA
df$is_high   <- as.integer(df$Default_Risk == "High")
df$is_late   <- as.integer(df$Late_Payment_History == "Yes")
df$Age_Group <- cut(df$Age, breaks = c(-Inf, 24, 34, 44, 54, Inf),
                    labels = c("18-24", "25-34", "35-44", "45-54", "55+"))

emp_choices <- levels(df$Employment_Status)
cat_choices <- sort(levels(df$Shopping_Category_Most_Frequent))

N_TOTAL      <- nrow(df)
PCT_HIGH     <- mean(df$is_high) * 100
PCT_LATE     <- mean(df$is_late) * 100
DTI_MED_ALL  <- median(df$Debt_to_Income, na.rm = TRUE)
dti_med_risk <- tapply(df$Debt_to_Income, df$Default_Risk, median, na.rm = TRUE)
N_RISK       <- table(df$Default_Risk)

# Colour sets for the two themes (used by every chart)
pal_dark <- list(dark = TRUE, ink = "#EDEFF7", muted = "#8B92AA", grid = "#1D2233", card = "#0F121B",
                 neutral = "#8FA3D6", neutral2 = "#4B5A85", accent = "#8B83F5",
                 hover_bg = "#EDEFF7", hover_ink = "#0B0D14", seq_lo = "#2E3454", seq_hi = "#F0674B",
                 div_lo = "#5B86D6", div_mid = "#2A2F45", late_no = "#9DB0E0", late_yes = "#F0674B",
                 med_text = "#0B0D14")
pal_light <- list(dark = FALSE, ink = "#12172B", muted = "#5D6580", grid = "#E6E9F2", card = "#FFFFFF",
                  neutral = "#5B6B8C", neutral2 = "#C4C9D8", accent = "#4338CA",
                  hover_bg = "#12172B", hover_ink = "#FFFFFF", seq_lo = "#FBF1E6", seq_hi = "#C8432B",
                  div_lo = "#3D5A80", div_mid = "#F4F4F4", late_no = "#8FA3C0", late_yes = "#C8432B",
                  med_text = "#12172B")

# ---------------------------------------------------------------------
# 2. SMALL HELPERS
# ---------------------------------------------------------------------
`%||%` <- function(a, b) if (is.null(a)) b else a
pct <- function(x, d = 1) paste0(formatC(x, format = "f", digits = d), "%")

# Turn three shares into whole numbers that add up to exactly 100 (for the dot grid)
alloc100 <- function(n) {
  raw <- n / sum(n) * 100
  f <- floor(raw)
  r <- 100 - sum(f)
  if (r > 0) { idx <- order(raw - f, decreasing = TRUE)[seq_len(r)]; f[idx] <- f[idx] + 1 }
  f
}

# Plotly styling that follows the active theme `k`
pl <- function(p, k, ...) {
  p %>%
    layout(font = list(family = FONT, size = 12, color = k$ink),
           paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
           margin = list(l = 10, r = 10, t = 10, b = 10),
           hoverlabel = list(font = list(family = FONT, size = 13, color = k$hover_ink),
                             bgcolor = k$hover_bg, bordercolor = k$hover_bg),
           ...) %>%
    config(displayModeBar = FALSE, responsive = TRUE)
}
ax <- function(k, title = "", fam = MONO, ...) list(title = list(text = title, font = list(color = k$muted, size = 12)),
                                                    fixedrange = TRUE, zeroline = FALSE, gridcolor = k$grid, linecolor = k$grid,
                                                    tickfont = list(color = k$muted, size = 10.5, family = fam), ...)
ax0 <- function(k, title = "", ...) ax(k, title, fam = FONT, showgrid = FALSE, ...)

# One bar trace per risk level so the colour mapping never changes
add_risk_bars <- function(p, k, d, x, y, text = NULL, hover = NULL) {
  for (lv in risk_levels) {
    s <- d[d$Default_Risk == lv, ]
    if (!nrow(s)) next
    p <- add_trace(p, x = s[[x]], y = s[[y]], type = "bar", name = lv,
                   marker = list(color = unname(risk_cols[lv]), line = list(color = k$card, width = 1.5)),
                   text = if (!is.null(text)) s[[text]] else NULL, textposition = "inside",
                   insidetextanchor = "middle", textangle = 0,
                   textfont = list(color = if (lv == "Medium") k$med_text else "white", size = 11, family = MONO),
                   hovertemplate = if (!is.null(hover)) paste0(s[[hover]], "<extra></extra>") else NULL)
  }
  p
}

# A big, light-weight number with a label above and an optional bar below
kpi <- function(label, value, unit = NULL, foot = NULL, bar = NULL, col = "var(--accent)") {
  div(class = "kpi",
      div(class = "lab", label),
      div(class = "num", value, if (!is.null(unit)) span(class = "unit", unit)),
      if (!is.null(bar)) div(class = "track", tags$i(style = sprintf("width:%s%%;background:%s", min(max(bar, 1.5), 100), col))),
      if (!is.null(foot)) div(class = "foot", foot))
}

tier_of <- function(p) ifelse(p >= 15, "High", ifelse(p >= 5, "Medium", "Low"))

# ---------------------------------------------------------------------
# 3. LOOK AND FEEL
# ---------------------------------------------------------------------
app_theme <- bs_theme(
  version = 5, bg = "#F3F4F9", fg = "#12172B", primary = "#4338CA",
  "body-bg-dark" = "#07080D", "body-color-dark" = "#EDEFF7",
  base_font = font_collection(font_google("Inter", wght = c(300, 400, 500, 600, 700), local = FALSE),
                              "system-ui", "-apple-system", "Segoe UI", "Helvetica Neue", "Arial", "sans-serif"),
  "font-size-base" = "0.875rem"
)

css_raw <- "
@import url('https://fonts.googleapis.com/css2?family=@@Q@@&family=JetBrains+Mono:wght@400;500&display=swap');
:root { --serif:'@@NAME@@', Georgia, 'Times New Roman', serif; --sw:@@W@@; --ss:@@SS@@; --st:@@TR@@; --mono:'JetBrains Mono', ui-monospace, Menlo, Consolas, monospace; }
:root, [data-bs-theme='light'] {
  --bg:#F3F4F9; --card:#FFFFFF; --card2:#F7F8FC; --line:#E2E5EF; --ink:#12172B; --muted:#5D6580; --accent:#4338CA;
  --track:#E6E9F2; --pill-bg:#ECEEF6; --pill-on:#12172B; --pill-ink:#FFFFFF; --card-glow:none;
  --low:#1B8F7C; --mid:#CC8A22; --high:#C8432B;
  --low-t:#137262; --mid-t:#8A5A0A; --high-t:#A3321C; --low-b:rgba(27,143,124,.14); --mid-b:rgba(204,138,34,.17); --high-b:rgba(200,67,43,.13);
}
[data-bs-theme='dark'] {
  --bg:#07080D; --card:#0F121B; --card2:#141826; --line:#1D2233; --ink:#EDEFF7; --muted:#8B92AA; --accent:#8B83F5;
  --track:#1D2233; --pill-bg:#141826; --pill-on:#EDEFF7; --pill-ink:#0B0D14;
  --card-glow:radial-gradient(520px 220px at 0% 0%, rgba(120,110,255,.10), transparent 70%);
  --low-t:#5FD3BD; --mid-t:#E9B15A; --high-t:#F0826B; --low-b:rgba(27,143,124,.22); --mid-b:rgba(204,138,34,.22); --high-b:rgba(200,67,43,.25);
}
body { background:var(--bg); color:var(--ink); font-variant-numeric:tabular-nums; }
.bslib-page-navbar, .tab-content { background:var(--bg); }
h1,h2,h3,h4 { letter-spacing:-.02em; font-weight:600; }

/* navigation bar (always dark) */
.navbar { background:#0B0D14 !important; border-bottom:1px solid #1D2233; padding:0 1.25rem; }
.navbar-brand { display:flex; align-items:center; gap:.7rem; font-family:var(--serif); font-weight:600; font-size:calc(1.15rem*var(--ss)); letter-spacing:var(--st); color:#fff !important; }
.pay4 { display:inline-flex; gap:3px; }
.pay4 i { width:5px; height:16px; border-radius:2px; display:block; }
.pay4 i:nth-child(1) { background:var(--low); } .pay4 i:nth-child(2) { background:var(--mid); } .pay4 i:nth-child(3) { background:var(--high); }
.navbar .nav-link { position:relative; color:#8F97B3 !important; font-weight:500; font-size:.86rem; padding:.5rem .9rem; margin:0 .1rem;
  background:transparent !important; border:0 !important; border-radius:0 !important; box-shadow:none !important; outline:0; }
.navbar .nav-link::after { content:''; position:absolute; left:.9rem; right:.9rem; bottom:.2rem; height:2px; border-radius:2px; background:#8B83F5; transform:scaleX(0); transition:transform .18s ease; }
.navbar .nav-link:hover { color:#fff !important; }
.navbar .nav-link.active { color:#fff !important; }
.navbar .nav-link.active::after { transform:scaleX(1); }
.navbar .nav-link:focus-visible { box-shadow:0 0 0 2px #8B83F5 !important; border-radius:6px !important; }
.navbar .bslib-input-dark-mode { color:#9AA1BB; }

/* page frame */
.page { max-width:1260px; margin:0 auto; padding:1.6rem 1.1rem 3.5rem; }
.page-title { font-family:var(--serif); font-weight:var(--sw); font-size:calc(2rem*var(--ss)); letter-spacing:var(--st); margin:0 0 .3rem; }
.page-sub { color:var(--muted); max-width:70ch; margin:0 0 1.5rem; line-height:1.55; }

/* cards */
.card { border:1px solid var(--line); border-radius:14px; box-shadow:none; background:var(--card-glow), var(--card); color:var(--ink); }
.card-header { background:transparent; border-bottom:0; font-weight:600; font-size:.9rem; padding:1rem 1.25rem .1rem; color:var(--ink); }
.card-body { padding:.4rem 1.25rem 1.1rem; }
.card-note { color:var(--muted); font-size:.78rem; margin:.5rem 0 0; line-height:1.5; }
.bslib-sidebar-layout { --bslib-sidebar-bg:var(--card); border:1px solid var(--line); border-radius:14px; background:var(--bg); }
.bslib-sidebar-layout > .sidebar { background:var(--card); color:var(--ink); }
.sidebar-title { font-weight:600; }
.form-label, .control-label { color:var(--muted); font-size:.8rem; }
.form-select, .form-control { background-color:var(--card2); color:var(--ink); border-color:var(--line); }

/* big numbers */
.kpis { display:grid; grid-template-columns:repeat(4,1fr); gap:1.5rem; margin:.2rem 0 1.4rem; }
.kpis.three { grid-template-columns:repeat(3,1fr); }
@media (max-width:900px) { .kpis { grid-template-columns:1fr 1fr; } }
.kpi .lab { color:var(--muted); font-size:.78rem; margin-bottom:.3rem; }
.kpi .num { font-family:var(--serif); font-size:calc(2.6rem*var(--ss)); font-weight:var(--sw); letter-spacing:var(--st); line-height:1; }
.kpi .unit { font-family:inherit; font-size:.55em; font-weight:400; color:var(--muted); margin-left:.2rem; letter-spacing:0; }
.kpi .track { height:3px; border-radius:2px; background:var(--track); margin-top:.8rem; max-width:190px; }
.kpi .track i { display:block; height:100%; border-radius:2px; }
.kpi .foot { font-family:var(--mono); color:var(--muted); font-size:.7rem; margin-top:.55rem; }

/* hero: the dot grid */
.hero { border:1px solid var(--line); border-radius:18px; padding:1.4rem 1.6rem 1.7rem; height:100%;
        background:radial-gradient(700px 380px at 12% 0%, rgba(120,110,255,.20), transparent 62%), #0B0D16; color:#EDEFF7; }
.hero-head { display:flex; justify-content:space-between; align-items:center; gap:1rem; flex-wrap:wrap; }
.hero-head .t { font-weight:600; font-size:.9rem; }
.hero-grid { display:grid; grid-template-columns:minmax(220px,300px) 1fr; gap:2.2rem; align-items:center; margin-top:1.3rem; }
@media (max-width:760px) { .hero-grid { grid-template-columns:1fr; } }
.waffle { display:grid; grid-template-columns:repeat(10,1fr); gap:8px; }
.dot { aspect-ratio:1; border-radius:50%; }
.dot.low { background:var(--low); } .dot.medium { background:var(--mid); }
.dot.high { background:var(--high); box-shadow:0 0 14px rgba(200,67,43,.55); }
.hero h2 { font-family:var(--serif); font-weight:var(--sw); font-size:calc(2.1rem*var(--ss)); line-height:1.1; letter-spacing:var(--st); margin:0 0 .7rem; }
.hero h2 b { font-weight:600; font-style:normal; font-size:1.2em; }
.hero .sub { color:#9AA1BB; line-height:1.5; margin:0 0 1.1rem; max-width:40ch; }
.legend { display:flex; gap:1.3rem; flex-wrap:wrap; font-size:.84rem; }
.legend span { display:inline-flex; align-items:center; gap:.45rem; }
.legend i { width:10px; height:10px; border-radius:50%; display:inline-block; }
.hero .pills { --pill-bg:#141826; --pill-on:#EDEFF7; --pill-ink:#0B0D14; --line:#232A40; --muted:#9AA1BB; }

/* pill toggles (radio groups) */
.pills .shiny-options-group { display:inline-flex; gap:2px; background:var(--pill-bg); padding:3px; border-radius:999px; border:1px solid var(--line); flex-wrap:wrap; }
.pills .shiny-input-container { margin:0; width:auto; }
.pills .control-label:empty, .pills .shiny-label-null { display:none; }
.pills label.radio-inline { margin:0 !important; padding:0 !important; position:relative; cursor:pointer; }
.pills label.radio-inline input { position:absolute; opacity:0; pointer-events:none; margin:0; }
.pills label.radio-inline span { display:inline-block; padding:.28rem .85rem; border-radius:999px; font-size:.78rem; color:var(--muted); }
.pills label.radio-inline input:checked + span { background:var(--pill-on); color:var(--pill-ink); font-weight:600; }
.pills label.radio-inline input:focus-visible + span { outline:2px solid var(--accent); outline-offset:1px; }

/* scorecard table */
.score { width:100%; border-collapse:collapse; margin-top:.5rem; }
.score th { color:var(--muted); font-weight:500; font-size:.74rem; text-align:left; padding:.4rem .5rem; }
.score td { padding:.75rem .5rem; border-top:1px dashed var(--line); font-size:.85rem; }
.score td.num, .barcell .v { font-family:var(--mono); font-size:.8rem; }
.score tfoot td { border-top:2px solid var(--muted); font-weight:600; padding-top:.85rem; }
.score tfoot td:first-child { font-family:var(--mono); font-size:.78rem; }
.score .grp { font-weight:600; }
.score .num { text-align:right; } .score th.num { text-align:right; }
.barcell { display:flex; align-items:center; gap:.7rem; min-width:150px; }
.barcell .bar { flex:1; height:6px; border-radius:3px; background:var(--track); overflow:hidden; }
.barcell .bar i { display:block; height:100%; border-radius:3px; }
.barcell .v { width:3.4rem; text-align:right; }
.pill { display:inline-block; padding:.15rem .65rem; border-radius:999px; font-family:var(--mono); font-size:.72rem; font-weight:500; }
.pill.low { background:var(--low-b); color:var(--low-t); }
.pill.medium { background:var(--mid-b); color:var(--mid-t); }
.pill.high { background:var(--high-b); color:var(--high-t); }

/* callouts */
.callout { border-left:3px solid var(--accent); padding:.1rem 0 .1rem .95rem; margin:1rem 0; line-height:1.6; max-width:64ch; color:var(--ink); }
.callout.warn { border-left-color:var(--mid); }
.verdict { font-family:var(--serif); font-size:calc(1.4rem*var(--ss)); font-weight:var(--sw); letter-spacing:var(--st); line-height:1.3; margin-bottom:.35rem; }

/* tables (DT) */
table.dataTable, .dataTables_wrapper { color:var(--ink) !important; font-size:.86rem; }
table.dataTable thead th { color:var(--muted) !important; border-bottom:1px solid var(--line) !important; font-weight:500; }
table.dataTable tbody tr, table.dataTable tbody td { background:transparent !important; color:var(--ink) !important; box-shadow:none !important; border-color:var(--line) !important; }
table.dataTable tbody tr:hover td { background:var(--card2) !important; }
.dataTables_wrapper .dataTables_info, .dataTables_wrapper .dataTables_paginate .paginate_button { color:var(--muted) !important; }
.dataTables_wrapper .dataTables_paginate .paginate_button.current { background:var(--card2) !important; border:1px solid var(--line) !important; color:var(--ink) !important; }
.btn-primary { border-radius:999px; background:var(--accent); border-color:var(--accent); }
"

css <- gsub("@@Q@@", HEAD$q, css_raw, fixed = TRUE)
css <- gsub("@@NAME@@", HEAD_FONT, css, fixed = TRUE)
css <- gsub("@@W@@", HEAD$w, css, fixed = TRUE)
css <- gsub("@@SS@@", HEAD$scale, css, fixed = TRUE)
css <- gsub("@@TR@@", HEAD$track, css, fixed = TRUE)

# ---------------------------------------------------------------------
# 4. USER INTERFACE
# ---------------------------------------------------------------------
page_head <- function(title, sub) tagList(h2(class = "page-title", title), p(class = "page-sub", sub))

ui <- page_navbar(
  title = brand_logo("fraunces"),
  id = "nav", theme = app_theme, bg = "#0B0D14", inverse = TRUE, fillable = FALSE,
  window_title = "BNPL risk lens",
  header = tags$head(tags$style(HTML(css))),
  
  # ---------------- OVERVIEW ----------------
  nav_panel("Overview",
            div(class = "page",
                page_head("Who defaults on Buy Now, Pay Later, and why?",
                          "Buy Now, Pay Later (BNPL) lets shoppers pay in instalments. This dashboard explores 10,000 synthetic shoppers to show who is most likely to default, meaning stop paying, and what sets them apart from everyone else."),
                uiOutput("kpi_row"),
                layout_columns(col_widths = c(7, 5), class = "mb-3",
                               div(class = "hero",
                                   div(class = "hero-head",
                                       div(class = "t", "100 shoppers, one dot each"),
                                       div(class = "pills", radioButtons("hero_emp", NULL, inline = TRUE,
                                                                         choices = c("Everyone" = "All", setNames(emp_choices, emp_choices))))),
                                   div(class = "hero-grid",
                                       uiOutput("hero_waffle"),
                                       div(uiOutput("hero_headline"), uiOutput("hero_legend")))),
                               card(card_header("Who makes up the High-risk group?"),
                                    plotlyOutput("p_tree", height = "330px"),
                                    p(class = "card-note", "Bar = the group's share of all High-risk shoppers. Tick = its share of all shoppers. A bar longer than its tick means the group is over-represented among High-risk shoppers."))
                ),
                layout_columns(col_widths = c(7, 5),
                               card(
                                 div(class = "d-flex justify-content-between align-items-center flex-wrap",
                                     card_header("Segment scorecard"),
                                     div(class = "pills pe-3 pt-2", radioButtons("score_by", NULL, inline = TRUE,
                                                                                 choices = c("By employment" = "emp", "By category" = "cat")))),
                                 uiOutput("scorecard"),
                                 p(class = "card-note", "Tier rule: Low = under 5% High risk, Medium = 5% to 15%, High = 15% or more. This is a display rule chosen for this dashboard, not an industry standard. * = fewer than 50 shoppers.")),
                               card(card_header("Shoppers by risk level"), plotlyOutput("p_risk", height = "290px"),
                                    p(class = "card-note", "The classes are very unbalanced, so every comparison here uses the percentage within a group."))
                ),
                uiOutput("overview_insight")
            )),
  
  # ---------------- SIMULATOR ----------------
  nav_panel("Simulator",
            div(class = "page",
                page_head("How would a shopper like this fare?",
                          "Set a profile on the left. We compare its debt-to-income with each risk group, and show how the most similar shoppers in the data actually turned out. Illustrative only, not a credit decision."),
                layout_sidebar(
                  sidebar = sidebar(title = "Shopper profile", width = 310, open = "always", uiOutput("sim_inputs")),
                  uiOutput("sim_kpis"),
                  uiOutput("sim_verdict"),
                  layout_columns(col_widths = c(7, 5),
                                 card(card_header("Outcomes of the most similar shoppers"), plotlyOutput("p_sim_out", height = "190px"),
                                      p(class = "card-note", "'Similar' means income within 30%, debt-to-income within a band, credit score within 40 points, and the same late-payment answer.")),
                                 card(card_header("Debt-to-income against the risk groups"), plotlyOutput("p_sim_dti", height = "270px"))
                  )
                ))),
  
  # ---------------- SEGMENTS ----------------
  nav_panel("Segments",
            div(class = "page",
                page_head("Who is more likely to be High risk?",
                          "Filter by employment and age. Groups with fewer than 50 shoppers are flagged, because their percentages swing a lot."),
                layout_sidebar(
                  sidebar = sidebar(title = "Filters", width = 290, open = "always",
                                    checkboxGroupInput("seg_emp", "Employment status", choices = emp_choices, selected = emp_choices),
                                    sliderInput("seg_age", "Age range", min = min(df$Age, na.rm = TRUE), max = max(df$Age, na.rm = TRUE),
                                                value = range(df$Age, na.rm = TRUE), step = 1, ticks = FALSE),
                                    p(class = "card-note", "Try Unemployed with ages 60 and over: only 27 shoppers match, and the dashboard says so.")),
                  uiOutput("seg_stats"),
                  uiOutput("seg_note"),
                  layout_columns(col_widths = c(6, 6),
                                 card(card_header("Risk mix by employment"), plotlyOutput("p_seg_emp", height = "300px")),
                                 card(card_header("High risk by age group"), plotlyOutput("p_seg_age", height = "300px"),
                                      p(class = "card-note", sprintf("Dotted line = all shoppers (%.1f%%). A grey bar marked * has fewer than 50 shoppers.", PCT_HIGH)))),
                  br(),
                  card(card_header("Where High-risk shoppers sit: debt-to-income and credit score"), plotlyOutput("p_seg_scatter", height = "420px"),
                       p(class = "card-note", "One dot per shopper (a random sample of up to 2,500). Read upward: red dots climb with debt-to-income. Within each employment type the two axes are unrelated (correlation about 0), so each adds its own information. Credit score matters mostly when debt-to-income is already high. The vertical axis stops at the 99th percentile so a few extreme ratios do not flatten the rest."))
                ))),
  
  # ---------------- CATEGORIES ----------------
  nav_panel("Categories",
            div(class = "page",
                page_head("Does what people buy relate to risk?",
                          "Pick a shopping category and compare it with everyone else."),
                layout_sidebar(
                  sidebar = sidebar(title = "Category", width = 270, open = "always",
                                    radioButtons("cat_sel", NULL, choices = cat_choices,
                                                 selected = if ("Electronics" %in% cat_choices) "Electronics" else cat_choices[1])),
                  uiOutput("cat_stats"),
                  layout_columns(col_widths = c(7, 5),
                                 card(card_header("Risk mix: this category and the rest"), plotlyOutput("p_cat_risk", height = "320px")),
                                 card(card_header("Is this category different?"), uiOutput("cat_test"),
                                      p(class = "card-note", "A small category gives a less reliable percentage, so check the shopper count above before reading anything into a gap."))),
                  br(),
                  card(card_header("Debt, income and transaction size in this category"), plotlyOutput("p_cat_hist", height = "300px"))
                ))),
  
  # ---------------- RISK MAP ----------------
  nav_panel("Risk map",
            div(class = "page",
                page_head("Where does High risk concentrate?",
                          "Combining employment with shopping category and payment history shows pockets that single charts hide."),
                uiOutput("map_insight"),
                layout_columns(col_widths = c(7, 5),
                               card(card_header("High-risk share by employment and category"), plotlyOutput("p_heat", height = "380px"),
                                    p(class = "card-note", "Each tile shows the % of that group that is High risk, and the number of shoppers (n). An asterisk marks tiles with fewer than 50 shoppers.")),
                               card(card_header("A late payment changes the picture"), plotlyOutput("p_lolli", height = "380px"),
                                    p(class = "card-note", "% High risk within each employment group, split by whether the shopper has paid late before."))),
                br(),
                layout_columns(col_widths = c(7, 5),
                               card(card_header("What moves together"), plotlyOutput("p_corr", height = "430px")),
                               card(card_header("How to read this"),
                                    p("We use rank (Spearman) correlation because income and debt are skewed. Values near +1 or -1 mean two measures rise together or move in opposite directions. Values near 0 mean no steady link."),
                                    p("Risk_Level codes Default_Risk as Low = 1, Medium = 2, High = 3, so its row shows what is most associated with risk."),
                                    p("Correlation describes this dataset. It does not show cause."),
                                    uiOutput("corr_top")))
            )),
  
  # ---------------- DATA ----------------
  nav_panel("Data",
            div(class = "page",
                page_head("Browse the shopper records", "Filter the 10,000 rows, then download what you see."),
                card(
                  layout_columns(col_widths = c(4, 4, 4),
                                 selectInput("dt_risk", "Default risk", choices = c("All", risk_levels), selectize = FALSE),
                                 selectInput("dt_emp", "Employment", choices = c("All", emp_choices), selectize = FALSE),
                                 selectInput("dt_cat", "Category", choices = c("All", cat_choices), selectize = FALSE)),
                  div(style = "margin:.75rem 0 1rem;", downloadButton("dl_data", "Download filtered rows", class = "btn-primary btn-sm")),
                  DTOutput("tbl")))),
  
  # ---------------- NOTES ----------------
  nav_panel("Notes",
            div(class = "page", style = "max-width:820px;",
                page_head("About the data and this dashboard", "What the numbers are, and what to be careful about."),
                h4("The data"),
                tags$ul(
                  tags$li("10,000 synthetic shoppers and 11 variables (a Kaggle Buy-Now-Pay-Later default-risk dataset)."),
                  tags$li("The dataset page says Default_Risk (Low, Medium, High) was modelled from debt-to-income, credit score and late-payment history, so strong links between those and risk are built into the data. Employment, age and shopping category were not named in that rule."),
                  tags$li("About 3% of Income_USD and Credit_Score values are missing. The dataset author added these gaps on purpose. They are left as missing and skipped chart by chart. Nothing is filled in."),
                  tags$li("Debt-to-income = Total_BNPL_Debt_USD divided by Income_USD, calculated for this project.")),
                h4("Reading the charts"),
                tags$ul(
                  tags$li("Comparisons use the percentage within a group, because the risk classes are unbalanced."),
                  tags$li("Groups under 50 shoppers are flagged as unreliable."),
                  tags$li("Colours never change meaning: teal is Low, amber is Medium, vermilion is High."),
                  tags$li("Use the moon/sun switch at the top right to change between dark and light.")),
                h4("Source"),
                p("Data: ", tags$a("Buy Now Pay Later (BNPL) Default Risk", href = "https://www.kaggle.com/datasets/itzzomkar/buy-now-pay-later-bnpl-default-risk", target = "_blank", rel = "noopener"),
                  " by Omkar Kadam, on Kaggle."),
                h4("About this project"),
                p("Built by Theertha T for the Visualization course project, Chennai Mathematical Institute. Made with R, Shiny, bslib and plotly."),
                h4("Limits"),
                p("Synthetic data, one snapshot, no cause-and-effect claims. The simulator shows how similar shoppers fared in this dataset. It is not a lending model.")
            )),
  
  nav_spacer(),
  nav_item(input_dark_mode(id = "mode", mode = "dark"))
)

# ---------------------------------------------------------------------
# 5. SERVER
# ---------------------------------------------------------------------
server <- function(input, output, session) {
  
  # Active chart theme (dark until the user switches)
  K <- reactive(if (identical(input$mode, "light")) pal_light else pal_dark)
  
  # ============ OVERVIEW ============
  output$kpi_row <- renderUI({
    late_high <- mean(df$is_high[df$is_late == 1]) * 100
    div(class = "kpis",
        kpi("Shoppers analysed", comma(N_TOTAL), NULL, "11 variables, 4 employment types", bar = 100),
        kpi("High risk", sprintf("%.1f", PCT_HIGH), "%", sprintf("%s High and %s Medium shoppers", comma(N_RISK[["High"]]), comma(N_RISK[["Medium"]])), bar = PCT_HIGH, col = "var(--high)"),
        kpi("Median debt-to-income", sprintf("%.3f", DTI_MED_ALL), NULL, sprintf("%.3f for High-risk shoppers", dti_med_risk[["High"]]), bar = DTI_MED_ALL / dti_med_risk[["High"]] * 100),
        kpi("Have paid late before", sprintf("%.1f", PCT_LATE), "%", sprintf("%.1f%% of them are High risk", late_high), bar = PCT_LATE))
  })
  
  hero_data <- reactive({
    req(input$hero_emp)
    if (input$hero_emp == "All") df else df %>% filter(Employment_Status == input$hero_emp)
  })
  hero_counts <- reactive({
    n <- as.numeric(table(factor(hero_data()$Default_Risk, levels = risk_levels)))
    setNames(alloc100(n), risk_levels)
  })
  
  output$hero_headline <- renderUI({
    d <- hero_data(); cn <- hero_counts()
    grp <- if (input$hero_emp == "All") "shoppers" else paste(tolower(input$hero_emp), "shoppers")
    hi <- cn[["High"]]; p_hi <- mean(d$is_high) * 100
    head <- if (hi == 0) sprintf("Out of every 100 %s, <b>fewer than 1</b> is High risk.", grp)
    else if (hi == 1) sprintf("Out of every 100 %s, <b>1</b> is High risk.", grp)
    else sprintf("Out of every 100 %s, <b>%d</b> are High risk.", grp, hi)
    tagList(h2(HTML(head)),
            p(class = "sub", sprintf("Exactly %s of the %s %s in the data are High risk.", pct(p_hi), comma(nrow(d)),
                                     if (input$hero_emp == "All") "shoppers" else paste(tolower(input$hero_emp), "shoppers"))))
  })
  
  output$hero_waffle <- renderUI({
    cn <- hero_counts()
    kinds <- rep(names(cn), cn)
    div(class = "waffle", lapply(kinds, function(k) tags$span(class = paste("dot", tolower(k)), title = paste(k, "risk"))))
  })
  
  output$hero_legend <- renderUI({
    cn <- hero_counts()
    div(class = "legend", lapply(risk_levels, function(k)
      tags$span(tags$i(style = paste0("background:", risk_cols[[k]])), sprintf("%d %s", cn[[k]], k))))
  })
  
  output$p_tree <- renderPlotly({
    k <- K()
    d <- df %>% group_by(Employment_Status) %>%
      summarise(n = n(), hi = sum(is_high), .groups = "drop") %>%
      mutate(share_hi = hi / sum(hi) * 100, share_all = n / sum(n) * 100) %>% arrange(share_hi)
    d$e <- factor(as.character(d$Employment_Status), levels = as.character(d$Employment_Status))
    plot_ly(d, y = ~e, x = ~share_hi, type = "bar", orientation = "h", name = "Share of High-risk shoppers",
            marker = list(color = unname(risk_cols["High"])),
            text = ~sprintf("%.0f%%", share_hi), textposition = "outside", cliponaxis = FALSE,
            textfont = list(color = k$ink, size = 12),
            hovertemplate = "%{y}: %{x:.1f}% of all High-risk shoppers<extra></extra>") %>%
      add_trace(x = d$share_all, y = d$e, type = "scatter", mode = "markers", name = "Share of all shoppers",
                marker = list(symbol = "line-ns", size = 22, color = k$ink, line = list(color = k$ink, width = 3)),
                hovertemplate = "%{y}: %{x:.1f}% of all shoppers<extra></extra>", inherit = FALSE) %>%
      pl(k, xaxis = ax(k, "% of group", range = c(0, 80), ticksuffix = "%"), yaxis = ax0(k),
         legend = list(orientation = "h", x = 0, y = 1.18, font = list(color = k$muted)), bargap = 0.45,
         margin = list(l = 10, r = 10, t = 45, b = 10))
  })
  
  output$scorecard <- renderUI({
    by <- input$score_by %||% "emp"
    g <- if (by == "emp") "Employment_Status" else "Shopping_Category_Most_Frequent"
    d <- df %>% group_by(.data[[g]]) %>%
      summarise(n = n(), p = mean(is_high) * 100, dti = median(Debt_to_Income, na.rm = TRUE), late = mean(is_late) * 100, .groups = "drop") %>%
      arrange(desc(p))
    rows <- lapply(seq_len(nrow(d)), function(i) {
      t <- tier_of(d$p[i])
      tags$tr(
        tags$td(class = "grp", as.character(d[[g]][i])),
        tags$td(class = "num", paste0(comma(d$n[i]), if (d$n[i] < MIN_N) " *" else "")),
        tags$td(div(class = "barcell", div(class = "bar", tags$i(style = sprintf("width:%.1f%%;background:var(--%s)", min(d$p[i] / 40 * 100, 100), c(Low = "low", Medium = "mid", High = "high")[[t]]))),
                    span(class = "v", pct(d$p[i])))),
        tags$td(class = "num", sprintf("%.3f", d$dti[i])),
        tags$td(class = "num", pct(d$late[i])),
        tags$td(span(class = paste("pill", tolower(t)), t)))
    })
    tags$table(class = "score",
               tags$thead(tags$tr(tags$th(if (by == "emp") "Employment" else "Category"), tags$th(class = "num", "Shoppers"),
                                  tags$th("High risk"), tags$th(class = "num", "Median DTI"), tags$th(class = "num", "Paid late"), tags$th("Tier"))),
               tags$tbody(rows),
               tags$tfoot(tags$tr(tags$td("TOTAL"), tags$td(class = "num", comma(N_TOTAL)),
                                  tags$td(div(class = "barcell", div(class = "bar", tags$i(style = sprintf("width:%.1f%%;background:var(--accent)", PCT_HIGH / 40 * 100))), span(class = "v", pct(PCT_HIGH)))),
                                  tags$td(class = "num", sprintf("%.3f", DTI_MED_ALL)), tags$td(class = "num", pct(PCT_LATE)), tags$td(""))))
  })
  
  output$overview_insight <- renderUI({
    hi <- df %>% group_by(Employment_Status) %>% summarise(p = mean(is_high) * 100, .groups = "drop") %>% arrange(desc(p))
    lt <- df %>% group_by(Late_Payment_History) %>% summarise(p = mean(is_high) * 100, .groups = "drop")
    div(class = "callout", sprintf(
      "Risk is very uneven. %s shoppers are High risk %s of the time, against %s for %s shoppers. Shoppers who have paid late before are High risk %s of the time, against %s for those who never have.",
      hi$Employment_Status[1], pct(hi$p[1]), pct(hi$p[nrow(hi)]), hi$Employment_Status[nrow(hi)],
      pct(lt$p[lt$Late_Payment_History == "Yes"]), pct(lt$p[lt$Late_Payment_History == "No"])))
  })
  
  output$p_risk <- renderPlotly({
    k <- K()
    d <- df %>% count(Default_Risk) %>% mutate(p = n / sum(n) * 100)
    plot_ly(d, x = ~Default_Risk, y = ~p, type = "bar",
            marker = list(color = unname(risk_cols[as.character(d$Default_Risk)])),
            text = ~sprintf("%.1f%%<br>%s shoppers", p, comma(n)), textposition = "outside", cliponaxis = FALSE,
            textfont = list(color = k$ink, size = 11, family = MONO),
            hovertemplate = "%{x}: %{y:.1f}% of shoppers<extra></extra>") %>%
      pl(k, xaxis = ax0(k), yaxis = ax(k, "% of shoppers", range = c(0, 112), ticksuffix = "%"), showlegend = FALSE, bargap = 0.5)
  })
  
  # ============ SIMULATOR ============
  inc_rng <- range(df$Income_USD, na.rm = TRUE)
  dbt_rng <- range(df$Total_BNPL_Debt_USD, na.rm = TRUE)
  crd_rng <- range(df$Credit_Score, na.rm = TRUE)
  
  output$sim_inputs <- renderUI(tagList(
    sliderInput("sim_income", "Annual income (USD)", min = floor(inc_rng[1] / 500) * 500, max = ceiling(inc_rng[2] / 500) * 500,
                value = round(median(df$Income_USD, na.rm = TRUE) / 500) * 500, step = 500, pre = "$", sep = ",", ticks = FALSE),
    sliderInput("sim_debt", "Total BNPL debt (USD)", min = 0, max = ceiling(dbt_rng[2] / 50) * 50,
                value = round(median(df$Total_BNPL_Debt_USD, na.rm = TRUE) / 50) * 50, step = 50, pre = "$", sep = ",", ticks = FALSE),
    sliderInput("sim_credit", "Credit score", min = floor(crd_rng[1]), max = ceiling(crd_rng[2]),
                value = round(median(df$Credit_Score, na.rm = TRUE)), step = 1, ticks = FALSE),
    div(class = "pills", radioButtons("sim_late", "Has this shopper paid late before?", choices = c("No", "Yes"), selected = "No", inline = TRUE))
  ))
  
  sim_dti <- reactive({ req(input$sim_income, !is.null(input$sim_debt)); input$sim_debt / input$sim_income })
  
  sim_similar <- reactive({
    req(input$sim_credit, input$sim_late)
    d <- sim_dti(); band <- max(0.005, 0.5 * d)
    df %>% filter(!is.na(Income_USD), !is.na(Credit_Score), !is.na(Debt_to_Income),
                  abs(Income_USD - input$sim_income) <= 0.30 * input$sim_income,
                  abs(Debt_to_Income - d) <= band,
                  abs(Credit_Score - input$sim_credit) <= 40,
                  Late_Payment_History == input$sim_late)
  })
  
  output$sim_kpis <- renderUI({
    d <- sim_dti(); s <- sim_similar(); n <- nrow(s)
    hi <- if (n > 0) mean(s$is_high) * 100 else NA
    div(class = "kpis three",
        kpi("Debt-to-income of this profile", sprintf("%.3f", d), NULL, sprintf("%s of annual income", pct(d * 100)), bar = d / dti_med_risk[["High"]] * 100,
            col = "var(--accent)"),
        kpi("Similar shoppers found", comma(n), NULL, "in the dataset", bar = min(n / 20, 100)),
        kpi("High risk among them", if (is.na(hi)) "-" else sprintf("%.1f", hi), if (is.na(hi)) NULL else "%", NULL,
            bar = if (is.na(hi)) 0 else hi, col = "var(--high)"))
  })
  
  output$sim_verdict <- renderUI({
    d <- sim_dti(); n <- nrow(sim_similar())
    where <- if (d >= dti_med_risk[["High"]]) "above the typical High-risk shopper"
    else if (d >= dti_med_risk[["Medium"]]) "between the typical Medium- and High-risk shopper"
    else if (d >= dti_med_risk[["Low"]]) "between the typical Low- and Medium-risk shopper"
    else "below the typical Low-risk shopper"
    tail <- if (n == 0) "No shoppers in the data look like this profile, so there is no outcome to show."
    else if (n < 30) sprintf("Only %d similar shoppers exist, so treat the outcome as very uncertain.", n)
    else "The outcome below shows how those shoppers were classed."
    div(class = paste("callout", if (n < 30) "warn" else ""),
        div(class = "verdict", sprintf("This profile's debt-to-income is %s.", where)), tail)
  })
  
  output$p_sim_out <- renderPlotly({
    k <- K(); s <- sim_similar(); n <- nrow(s)
    validate(need(n > 0, "No similar shoppers. Try moving a slider."))
    d <- s %>% count(Default_Risk, .drop = FALSE) %>% mutate(p = n / sum(n) * 100)
    p <- plot_ly()
    for (lv in risk_levels) {
      r <- d[d$Default_Risk == lv, ]
      p <- add_trace(p, x = r$p, y = "Similar shoppers", type = "bar", orientation = "h", name = lv,
                     marker = list(color = unname(risk_cols[lv]), line = list(color = k$card, width = 2)),
                     text = if (r$p >= 6) sprintf("%s %.0f%%", lv, r$p) else "", textposition = "inside", insidetextanchor = "middle",
                     textfont = list(color = if (lv == "Medium") k$med_text else "white", size = 13),
                     hovertemplate = sprintf("%s: %.1f%% (%s shoppers)<extra></extra>", lv, r$p, comma(r$n)))
    }
    p %>% pl(k, barmode = "stack", showlegend = FALSE,
             xaxis = ax(k, "% of similar shoppers", range = c(0, 100), ticksuffix = "%"),
             yaxis = list(visible = FALSE), margin = list(l = 10, r = 10, t = 10, b = 40))
  })
  
  output$p_sim_dti <- renderPlotly({
    k <- K(); d <- max(sim_dti(), 1e-4)
    ref <- data.frame(g = factor(risk_levels, levels = risk_levels), v = as.numeric(dti_med_risk[risk_levels]))
    plot_ly(ref, x = ~v, y = ~g, type = "scatter", mode = "markers+text",
            marker = list(size = 16, color = unname(risk_cols[risk_levels]), line = list(color = k$card, width = 2)),
            text = ~sprintf("%.3f", v), textposition = "top center", textfont = list(size = 12, color = k$ink),
            hovertemplate = "%{y} risk: median debt-to-income %{x:.3f}<extra></extra>") %>%
      pl(k, xaxis = ax(k, "Debt-to-income (log scale)", type = "log", tickvals = c(0.003, 0.01, 0.03, 0.1), ticktext = c("0.003", "0.01", "0.03", "0.1")),
         yaxis = ax0(k, range = c(2.5, -0.9)),
         showlegend = FALSE, margin = list(l = 10, r = 20, t = 10, b = 40),
         shapes = list(list(type = "line", x0 = d, x1 = d, y0 = 0, y1 = 1, yref = "paper",
                            line = list(color = k$accent, width = 2.5, dash = "dash"))),
         annotations = list(list(x = log10(d), y = 1, yref = "paper", xref = "x", text = "<b>this profile</b>", xshift = 6,
                                 showarrow = FALSE, xanchor = "left", yanchor = "top", font = list(color = k$accent, size = 13))))
  })
  
  # ============ SEGMENTS ============
  seg_data <- reactive({
    req(input$seg_emp, input$seg_age)
    df %>% filter(Employment_Status %in% input$seg_emp, Age >= input$seg_age[1], Age <= input$seg_age[2])
  })
  
  output$seg_stats <- renderUI({
    d <- seg_data(); n <- nrow(d)
    m <- median(d$Debt_to_Income, na.rm = TRUE)
    div(class = "kpis three",
        kpi("Shoppers selected", comma(n), NULL, sprintf("%s of all shoppers", pct(n / N_TOTAL * 100)), bar = n / N_TOTAL * 100),
        kpi("High risk", if (n) sprintf("%.1f", mean(d$is_high) * 100) else "-", if (n) "%" else NULL, sprintf("%.1f%% across all shoppers", PCT_HIGH),
            bar = if (n) mean(d$is_high) * 100 else 0, col = "var(--high)"),
        kpi("Median debt-to-income", if (is.finite(m)) sprintf("%.3f", m) else "-", NULL, sprintf("%.3f across all shoppers", DTI_MED_ALL),
            bar = if (is.finite(m)) m / dti_med_risk[["High"]] * 100 else 0))
  })
  
  output$seg_note <- renderUI({
    n <- nrow(seg_data())
    if (n == 0) div(class = "callout warn", "No shoppers match these filters. Widen the age range or add an employment status.")
    else if (n < MIN_N) div(class = "callout warn", sprintf("Only %d shoppers are selected. Percentages from groups this small are unreliable.", n))
    else NULL
  })
  
  output$p_seg_emp <- renderPlotly({
    k <- K(); d <- seg_data(); validate(need(nrow(d) > 0, "No shoppers match these filters."))
    s <- d %>% count(Employment_Status, Default_Risk, .drop = FALSE) %>% group_by(Employment_Status) %>%
      mutate(tot = sum(n), p = ifelse(tot > 0, n / tot * 100, 0)) %>% ungroup() %>% filter(tot > 0)
    s$lab <- sprintf("%s<br>n = %s", s$Employment_Status, comma(s$tot))
    s$txt <- ifelse(s$p >= 5, sprintf("%.0f%%", s$p), "")
    s$hov <- sprintf("%s, %s risk: %.1f%% (%s shoppers)", s$Employment_Status, s$Default_Risk, s$p, comma(s$n))
    plot_ly() %>% add_risk_bars(k, s, "lab", "p", text = "txt", hover = "hov") %>%
      pl(k, barmode = "stack", xaxis = ax0(k), yaxis = ax(k, "% of shoppers in group", range = c(0, 100), ticksuffix = "%"),
         legend = list(orientation = "h", x = 0, y = 1.1, traceorder = "normal", font = list(color = k$muted)),
         bargap = 0.35, margin = list(l = 10, r = 10, t = 30, b = 10))
  })
  
  output$p_seg_age <- renderPlotly({
    k <- K(); d <- seg_data(); validate(need(nrow(d) > 0, "No shoppers match these filters."))
    s <- d %>% group_by(Age_Group) %>% summarise(n = n(), p = mean(is_high) * 100, .groups = "drop") %>% filter(n > 0)
    s$col <- ifelse(s$n < MIN_N, k$neutral2, unname(risk_cols["High"]))
    s$lab <- sprintf("%s<br>n = %s%s", s$Age_Group, comma(s$n), ifelse(s$n < MIN_N, " *", ""))
    plot_ly(s, x = ~lab, y = ~p, type = "bar", marker = list(color = s$col),
            text = ~sprintf("%.1f%%", p), textposition = "inside", insidetextanchor = "end", textangle = 0,
            textfont = list(size = 13, color = ifelse(s$n < MIN_N, k$ink, "white")),
            hovertemplate = "%{x}: %{y:.1f}% High risk<extra></extra>") %>%
      pl(k, xaxis = ax0(k, categoryorder = "array", categoryarray = s$lab),
         yaxis = ax(k, "% High risk", range = c(0, max(s$p, PCT_HIGH) * 1.4), ticksuffix = "%"),
         showlegend = FALSE, bargap = 0.4,
         shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = PCT_HIGH, y1 = PCT_HIGH,
                            line = list(color = k$muted, width = 1.5, dash = "dot"))),
         margin = list(l = 10, r = 10, t = 10, b = 10))
  })
  
  output$p_seg_scatter <- renderPlotly({
    k <- K()
    d <- seg_data() %>% filter(!is.na(Credit_Score), !is.na(Debt_to_Income))
    validate(need(nrow(d) > 0, "No shoppers match these filters."))
    set.seed(1)
    if (nrow(d) > 2500) d <- d[sample(nrow(d), 2500), ]
    ymax <- as.numeric(quantile(d$Debt_to_Income, 0.99))
    emps <- levels(droplevels(d$Employment_Status))
    plots <- lapply(seq_along(emps), function(i) {
      e <- emps[i]; s <- d[d$Employment_Status == e, ]
      p <- plot_ly()
      for (lv in risk_levels) {
        r <- s[s$Default_Risk == lv, ]
        if (!nrow(r)) next
        p <- add_trace(p, x = r$Credit_Score, y = r$Debt_to_Income, type = "scatter", mode = "markers", name = lv,
                       legendgroup = lv, showlegend = (i == 1),
                       marker = list(color = unname(risk_cols[lv]), size = 6, opacity = 0.7, line = list(width = 0)),
                       hovertemplate = sprintf("%s, %s risk<br>credit score %%{x}, debt-to-income %%{y:.3f}<extra></extra>", e, lv))
      }
      p %>% layout(xaxis = ax(k, "Credit score"), yaxis = ax(k, "Debt-to-income", range = c(0, ymax)),
                   annotations = list(list(text = paste0("<b>", e, "</b>"), x = 0.02, y = 1, xref = "paper", yref = "paper",
                                           xanchor = "left", yanchor = "bottom", showarrow = FALSE, font = list(color = k$ink))))
    })
    subplot(plots, nrows = ceiling(length(plots) / 2), shareX = TRUE, shareY = TRUE, margin = 0.05, titleX = TRUE, titleY = TRUE) %>%
      pl(k, legend = list(orientation = "h", x = 0, y = 1.13, font = list(color = k$muted)), margin = list(l = 10, r = 10, t = 60, b = 10))
  })
  
  # ============ CATEGORIES ============
  cat_in  <- reactive({ req(input$cat_sel); df %>% filter(Shopping_Category_Most_Frequent == input$cat_sel) })
  cat_out <- reactive({ req(input$cat_sel); df %>% filter(Shopping_Category_Most_Frequent != input$cat_sel) })
  
  output$cat_stats <- renderUI({
    a <- cat_in(); b <- cat_out()
    div(class = "kpis three",
        kpi(sprintf("Shoppers in %s", input$cat_sel), comma(nrow(a)), NULL, sprintf("%s of all shoppers", pct(nrow(a) / N_TOTAL * 100)), bar = nrow(a) / N_TOTAL * 100),
        kpi("High risk here", sprintf("%.1f", mean(a$is_high) * 100), "%", sprintf("%.1f%% in all other categories", mean(b$is_high) * 100),
            bar = mean(a$is_high) * 100, col = "var(--high)"),
        kpi("Median debt-to-income", sprintf("%.3f", median(a$Debt_to_Income, na.rm = TRUE)), NULL,
            sprintf("%.3f in all other categories", median(b$Debt_to_Income, na.rm = TRUE)),
            bar = median(a$Debt_to_Income, na.rm = TRUE) / dti_med_risk[["High"]] * 100))
  })
  
  output$cat_test <- renderUI({
    a <- cat_in()$Debt_to_Income; b <- cat_out()$Debt_to_Income
    a <- a[is.finite(a)]; b <- b[is.finite(b)]
    if (length(a) < 2 || length(b) < 2) return(NULL)
    tt <- t.test(a, b)
    verdict <- if (tt$p.value < 0.05) "a detectable difference" else "no detectable difference"
    div(class = "callout", sprintf(
      "Mean debt-to-income is %.4f in %s and %.4f elsewhere (Welch t-test, p = %s): %s. With 10,000 rows, judge the size of the gap as well as the p-value.",
      mean(a), input$cat_sel, mean(b), format.pval(tt$p.value, digits = 3, eps = 0.001), verdict))
  })
  
  output$p_cat_risk <- renderPlotly({
    k <- K()
    a <- cat_in() %>% count(Default_Risk, .drop = FALSE) %>% mutate(p = n / sum(n) * 100)
    b <- cat_out() %>% count(Default_Risk, .drop = FALSE) %>% mutate(p = n / sum(n) * 100)
    plot_ly() %>%
      add_trace(x = a$Default_Risk, y = a$p, type = "bar", name = input$cat_sel, marker = list(color = k$neutral),
                text = sprintf("%.1f%%", a$p), textposition = "outside", cliponaxis = FALSE, textfont = list(size = 11, color = k$ink),
                hovertemplate = paste0(input$cat_sel, ", %{x}: %{y:.1f}%<extra></extra>")) %>%
      add_trace(x = b$Default_Risk, y = b$p, type = "bar", name = "All other categories", marker = list(color = k$neutral2),
                text = sprintf("%.1f%%", b$p), textposition = "outside", cliponaxis = FALSE, textfont = list(size = 11, color = k$ink),
                hovertemplate = "Others, %{x}: %{y:.1f}%<extra></extra>") %>%
      pl(k, barmode = "group", xaxis = ax0(k, categoryorder = "array", categoryarray = risk_levels),
         yaxis = ax(k, "% of shoppers", range = c(0, 105), ticksuffix = "%"),
         legend = list(orientation = "h", x = 0, y = 1.12, font = list(color = k$muted)), bargap = 0.3, margin = list(l = 10, r = 10, t = 30, b = 10))
  })
  
  output$p_cat_hist <- renderPlotly({
    k <- K(); d <- cat_in()
    vars <- list(c("Total_BNPL_Debt_USD", "Debt ($)"), c("Income_USD", "Income ($)"),
                 c("Average_Transaction_Value_USD", "Avg transaction ($)"))
    plots <- lapply(vars, function(v) {
      x <- d[[v[1]]]; x <- x[!is.na(x)]
      plot_ly(x = x, type = "histogram", nbinsx = 28, marker = list(color = k$neutral, line = list(color = k$card, width = 1)),
              hovertemplate = paste0(v[2], " %{x}: %{y} shoppers<extra></extra>")) %>%
        layout(xaxis = ax(k, v[2], nticks = 5, tickformat = "~s"), yaxis = ax(k, "Shoppers"), showlegend = FALSE)
    })
    subplot(plots, nrows = 1, margin = 0.05, titleX = TRUE, titleY = TRUE) %>% pl(k, margin = list(l = 10, r = 10, t = 10, b = 40))
  })
  
  # ============ RISK MAP ============
  output$p_heat <- renderPlotly({
    k <- K()
    d <- df %>% group_by(Employment_Status, Shopping_Category_Most_Frequent) %>%
      summarise(n = n(), p = mean(is_high) * 100, .groups = "drop")
    d$e <- as.character(d$Employment_Status); d$c <- as.character(d$Shopping_Category_Most_Frequent)
    e_ord <- names(sort(tapply(d$p, d$e, mean)))          # lowest at bottom, highest at top
    c_ord <- names(sort(tapply(d$p, d$c, mean), decreasing = TRUE))
    mid <- max(d$p) * 0.4
    notes <- lapply(seq_len(nrow(d)), function(i)
      list(x = d$c[i], y = d$e[i], showarrow = FALSE, align = "center",
           text = sprintf("%.1f%%<br><span style='font-size:11px'>n = %s%s</span>", d$p[i], comma(d$n[i]), ifelse(d$n[i] < MIN_N, " *", "")),
           font = list(color = if (d$p[i] > mid || k$dark) "white" else k$ink, size = 11.5, family = MONO)))
    plot_ly(d, x = ~c, y = ~e, z = ~p, type = "heatmap", xgap = 4, ygap = 4,
            colorscale = list(c(0, k$seq_lo), c(1, k$seq_hi)),
            colorbar = list(title = list(text = "% High", font = list(color = k$muted)), thickness = 12, len = 0.8, ticksuffix = "%",
                            tickfont = list(color = k$muted), outlinewidth = 0),
            hovertemplate = "%{y}, %{x}: %{z:.1f}% High risk<extra></extra>") %>%
      pl(k, xaxis = ax0(k, categoryorder = "array", categoryarray = c_ord, side = "top", tickangle = 0), yaxis = ax0(k, categoryorder = "array", categoryarray = e_ord), annotations = notes, margin = list(l = 10, r = 10, t = 30, b = 10))
  })
  
  output$map_insight <- renderUI({
    d <- df %>% group_by(Employment_Status, Shopping_Category_Most_Frequent) %>%
      summarise(n = n(), p = mean(is_high) * 100, .groups = "drop") %>% filter(n >= MIN_N) %>% arrange(desc(p))
    top <- d[1, ]
    late <- df %>% group_by(Late_Payment_History) %>% summarise(p = mean(is_high) * 100, .groups = "drop")
    lo <- d[nrow(d), ]
    div(class = "kpis three",
        kpi("Highest-risk pocket", pct(top$p), NULL, sprintf("%s + %s (n = %s)", top$Employment_Status, top$Shopping_Category_Most_Frequent, comma(top$n)), top$p, "var(--high)"),
        kpi("Paid late before", pct(late$p[late$Late_Payment_History == "Yes"]), NULL, sprintf("vs %s for never late", pct(late$p[late$Late_Payment_History == "No"])), late$p[late$Late_Payment_History == "Yes"], "var(--high)"),
        kpi("Lowest-risk pocket", pct(lo$p), NULL, sprintf("%s + %s (n = %s)", lo$Employment_Status, lo$Shopping_Category_Most_Frequent, comma(lo$n)), lo$p, "var(--low)"))
  })
  
  output$p_lolli <- renderPlotly({
    k <- K()
    d <- df %>% group_by(Employment_Status, Late_Payment_History) %>% summarise(n = n(), p = mean(is_high) * 100, .groups = "drop")
    emps <- levels(df$Employment_Status)
    d$y <- match(d$Employment_Status, emps) + ifelse(d$Late_Payment_History == "Yes", 0.17, -0.17)
    cols <- c(No = k$late_no, Yes = k$late_yes)
    p <- plot_ly()
    for (lt in c("No", "Yes")) {
      s <- d[d$Late_Payment_History == lt, ]
      p <- p %>% add_segments(x = 0, xend = s$p, y = s$y, yend = s$y, line = list(color = cols[[lt]], width = 2),
                              showlegend = FALSE, hoverinfo = "skip") %>%
        add_trace(x = s$p, y = s$y, type = "scatter", mode = "markers+text", name = if (lt == "Yes") "Paid late before" else "Never paid late",
                  marker = list(color = cols[[lt]], size = 10), text = sprintf("%.1f%%", s$p), textposition = "middle right",
                  textfont = list(color = k$ink, size = 11),
                  hovertemplate = sprintf("%s, %s: %%{x:.1f}%% High risk<extra></extra>", s$Employment_Status,
                                          if (lt == "Yes") "paid late" else "never late"))
    }
    p %>% pl(k, xaxis = ax(k, "% High risk", range = c(0, max(d$p) * 1.25), ticksuffix = "%"),
             yaxis = ax0(k, tickvals = seq_along(emps), ticktext = emps, range = c(0.4, length(emps) + 0.6)),
             legend = list(orientation = "h", x = 0, y = 1.1, font = list(color = k$muted)), margin = list(l = 10, r = 10, t = 30, b = 10))
  })
  
  corr_mat <- reactive({
    m <- df %>% transmute(Age, Income = Income_USD, Credit_Score, Active_Loans = Total_BNPL_Active_Loans,
                          Debt = Total_BNPL_Debt_USD, Avg_Txn = Average_Transaction_Value_USD,
                          DTI = Debt_to_Income, Risk_Level = as.integer(Default_Risk))
    cor(m, use = "pairwise.complete.obs", method = "spearman")
  })
  
  output$p_corr <- renderPlotly({
    k <- K(); cm <- corr_mat(); nm <- colnames(cm)
    g <- expand.grid(i = seq_along(nm), j = seq_along(nm))
    notes <- lapply(seq_len(nrow(g)), function(q) {
      r <- cm[g$i[q], g$j[q]]
      list(x = nm[g$j[q]], y = nm[g$i[q]], text = sprintf("%.2f", r), showarrow = FALSE,
           font = list(color = if (abs(r) > 0.6 || k$dark) "white" else k$ink, size = 10.5, family = MONO))
    })
    plot_ly(x = nm, y = nm, z = cm, type = "heatmap", zmin = -1, zmax = 1, xgap = 2, ygap = 2,
            colorscale = list(c(0, k$div_lo), c(0.5, k$div_mid), c(1, k$seq_hi)),
            colorbar = list(title = list(text = "r", font = list(color = k$muted)), thickness = 12, len = 0.8,
                            tickfont = list(color = k$muted), outlinewidth = 0),
            hovertemplate = "%{y} and %{x}: r = %{z:.2f}<extra></extra>") %>%
      pl(k, xaxis = ax0(k, categoryorder = "array", categoryarray = nm), yaxis = ax0(k, autorange = "reversed"),
         annotations = notes, margin = list(l = 10, r = 10, t = 10, b = 40))
  })
  
  output$corr_top <- renderUI({
    r <- corr_mat()[, "Risk_Level"]; r <- r[names(r) != "Risk_Level"]
    r <- r[order(-abs(r))][1:3]
    div(class = "callout", tags$b("Strongest links to Risk_Level"), tags$br(),
        HTML(paste(sprintf("%s (r = %.2f)", names(r), r), collapse = "<br>")))
  })
  
  # ============ DATA ============
  tbl_data <- reactive({
    d <- df
    if (input$dt_risk != "All") d <- d %>% filter(Default_Risk == input$dt_risk)
    if (input$dt_emp != "All")  d <- d %>% filter(Employment_Status == input$dt_emp)
    if (input$dt_cat != "All")  d <- d %>% filter(Shopping_Category_Most_Frequent == input$dt_cat)
    d %>% select(-is_high, -is_late, -Age_Group) %>% mutate(Debt_to_Income = round(Debt_to_Income, 4))
  })
  output$tbl <- renderDT(datatable(tbl_data(), filter = "none", rownames = FALSE, class = "compact hover",
                                   options = list(dom = "tip", pageLength = 12, scrollX = TRUE)))
  output$dl_data <- downloadHandler(
    filename = function() "bnpl_filtered.csv",
    content  = function(file) write.csv(tbl_data(), file, row.names = FALSE)
  )
}

shinyApp(ui, server)