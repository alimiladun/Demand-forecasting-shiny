
####################################################################
# Install and Load Required Packages
####################################################################

required_packages <- c(
  "shiny", "shinydashboard", "shinyWidgets",
  "DBI", "RMariaDB",
  "forecast", "ggplot2", "plotly",
  "dplyr", "lubridate", "tseries",
  "shinyjs", "shinycssloaders"
)

new_packages <- required_packages[!required_packages %in% rownames(installed.packages())]
if (length(new_packages)) install.packages(new_packages)

library(shiny);           library(shinydashboard);  library(shinyWidgets)
library(DBI);             library(RMariaDB)
library(forecast);        library(ggplot2);         library(plotly)
library(dplyr);           library(lubridate);       library(tseries)
library(shinyjs);         library(shinycssloaders)


####################################################################
# Step 1: Database Loader — Read Culottes Data from MySQL
####################################################################

load_culottes_data <- function() {
  tryCatch({
    
    # Connect to MySQL database
    db_connection <- dbConnect(
      RMariaDB::MariaDB(),
      dbname   = "gtrends",
      host     = "127.0.0.1",
      user     = "root",
      password = "",
      port     = 3306
    )
    
    # Query: COL 1 = date, COL 3 = culottes search index
    # Skip the first row as it contains column header text, not data
    raw_data <- dbGetQuery(db_connection,
                           "SELECT `COL 1` AS date, `COL 3` AS culottes
       FROM   gtrends
       WHERE  `COL 1` != 'date'"
    )
    
    dbDisconnect(db_connection)
    
    # Clean and format the data
    raw_data$date     <- as.Date(mdy(raw_data$date))    # parse date strings
    raw_data$culottes <- as.numeric(raw_data$culottes)  # ensure numeric
    raw_data          <- raw_data[!is.na(raw_data$culottes), ]  # drop NAs
    raw_data          <- raw_data[order(raw_data$date), ]        # sort by date
    
    # Convert to weekly time series object (frequency = 52 weeks/year)
    culottes_ts_object <- ts(
      raw_data$culottes,
      start     = c(year(min(raw_data$date)), week(min(raw_data$date))),
      frequency = 52
    )
    
    list(
      df     = raw_data,
      vec    = raw_data$culottes,
      ts_obj = culottes_ts_object,
      status = paste0("MySQL OK — ", nrow(raw_data), " rows"),
      ok     = TRUE
    )
    
  }, error = function(e) {
    list(df=NULL, vec=NULL, ts_obj=NULL,
         status=paste("DB Error:", e$message), ok=FALSE)
  })
}


####################################################################
# Step 2: Helper Functions — Moving Average Forecast & MSFE
####################################################################

# Forecast h steps ahead using a simple Moving Average of order k
moving_average_forecast <- function(history_vec, window_k, horizon_h) {
  history       <- as.numeric(history_vec)
  future_values <- numeric(horizon_h)
  
  for (step in seq_len(horizon_h)) {
    future_values[step] <- mean(tail(history, window_k))
    history <- c(history, future_values[step])   # append forecast to history
  }
  future_values
}

# Compute MSFE for Moving Average using rolling 1-step-ahead predictions
moving_average_msfe <- function(train_vec, test_vec, window_k) {
  history   <- as.numeric(train_vec)
  h         <- length(test_vec)
  predicted <- numeric(h)
  
  for (step in seq_len(h)) {
    predicted[step] <- mean(tail(history, window_k))
    history <- c(history, as.numeric(test_vec)[step])  # update with actual
  }
  
  round(mean((as.numeric(test_vec) - predicted)^2), 3)
}


####################################################################
# Step 3: Dashboard CSS — Purple Theme Styling
####################################################################

dashboard_css <- "
@import url('https://fonts.googleapis.com/css2?family=Poppins:wght@300;400;500;600;700&display=swap');
* { font-family:'Poppins',sans-serif !important; }

/* ── Sidebar ── */
.main-sidebar { background:#1a1a2e !important; }
.sidebar-menu > li > a {
  color:#ccc !important; font-size:13px;
  border-left:3px solid transparent; transition:all .25s;
}

.sidebar-menu > li.active > a,
.sidebar-menu > li > a:hover {
  background:#9b59b6 !important;
  color:#fff !important;
  border-left:3px solid #d7bde2 !important;
}
.sidebar-menu > li > a > .fa { color:#c39bd3 !important; }
.sec-lbl {
  color:#c39bd3; font-size:10px; font-weight:700;
  letter-spacing:2px; padding:14px 18px 4px; text-transform:uppercase;
}
.user-panel {
  background:rgba(155,89,182,.2); margin:10px;
  border-radius:10px; padding:12px;
  border:1px solid rgba(255,255,255,.1);
}
.user-panel .info a { color:#d7bde2 !important; font-weight:600; font-size:13px; }
.user-panel .info p { color:#c39bd3 !important; font-size:11px; margin:0; }

/* ── Header ── */
.skin-purple .main-header .logo {
  background:linear-gradient(135deg,#5b2c6f,#6c3483) !important;
  color:#f0e6ff !important; font-weight:700; font-size:15px;
}
.skin-purple .main-header .navbar {
  background:linear-gradient(90deg,#6c3483,#9b59b6) !important;
  border:none !important;
}
/* ── Hamburger sidebar toggle ──  <-- ADD RIGHT HERE */
  color: #d7bde2 !important;
  padding: 15px 18px !important;
  font-size: 18px !important;
  transition: background .25s;
}
.sidebar-toggle:hover {
  background: rgba(155,89,182,0.35) !important;
  color: #fff !important;
}
.sidebar-toggle .icon-bar {
  background-color: #d7bde2 !important;
  display: block;
  width: 22px;
  height: 2px;
  border-radius: 2px;
  margin: 5px 0;
  transition: all .25s;
}

/* ── Content ── */
.content-wrapper, .right-side { background:#f4f6fb !important; }
.content { padding:20px !important; }

/* ── Info / Value Boxes ── */
.info-box       { border-radius:12px !important; box-shadow:0 4px 15px rgba(0,0,0,.1) !important; }
.info-box-icon  { border-radius:12px 0 0 12px !important; }
.small-box { border-radius:14px !important; box-shadow:0 6px 20px rgba(0,0,0,.12) !important;
  overflow:hidden; transition:transform .25s,box-shadow .25s; }
.small-box:hover { transform:translateY(-5px);
  box-shadow:0 14px 30px rgba(0,0,0,.18) !important; }
.small-box h3 { font-weight:700 !important; font-size:30px !important; }
.small-box .icon { opacity:.22; }

/* ── Boxes ── */
.box { border-radius:14px !important; border:none !important;
  box-shadow:0 4px 16px rgba(0,0,0,.08) !important; }
.box-header { border-bottom:2px solid #e9eef5 !important;
  border-radius:14px 14px 0 0 !important; }
.box-title { font-weight:600 !important; color:#2c3e50 !important; font-size:14px !important; }
.box.box-primary { border-top:3px solid #9b59b6 !important; }
.box.box-success { border-top:3px solid #27ae60 !important; }
.box.box-warning { border-top:3px solid #f39c12 !important; }
.box.box-danger  { border-top:3px solid #e74c3c !important; }
.box.box-info    { border-top:3px solid #2980b9 !important; }

/* ── Metric Cards ── */
.metric-card {
  background:#fff; border-radius:14px; padding:20px;
  box-shadow:0 4px 15px rgba(0,0,0,.08); margin-bottom:15px;
  border-left:5px solid #9b59b6; transition:transform .2s;
}
.metric-card:hover { transform:translateY(-4px); }
.metric-card h2   { color:#6c3483; font-size:32px; font-weight:700; margin:6px 0 2px; }
.metric-card p    { color:#7f8c8d; font-size:12px; margin:0;
  text-transform:uppercase; letter-spacing:1px; font-weight:600; }

/* ── Insight Card ── */
.insight-card {
  background:linear-gradient(135deg,#6c3483,#9b59b6);
  color:#fff; border-radius:14px; padding:24px 28px;
  margin-bottom:15px; box-shadow:0 8px 25px rgba(108,52,131,.35);
}
.insight-card h2 { font-weight:700; margin-top:0; font-size:22px; }
.insight-card p  { color:rgba(255,255,255,.85); margin:4px 0 0; font-size:14px; }

/* ── Best badge ── */
.best-badge {
  background:linear-gradient(135deg,#27ae60,#2ecc71);
  color:#fff; padding:5px 14px; border-radius:20px;
  font-size:13px; font-weight:700; display:inline-block;
  box-shadow:0 4px 12px rgba(39,174,96,.35);
}

/* ── Buttons ── */
.btn-primary {
  background:linear-gradient(135deg,#6c3483,#9b59b6) !important;
  border:none !important; border-radius:8px !important;
  font-weight:600 !important; color:#fff !important; transition:all .25s;
}
.btn-primary:hover { transform:translateY(-2px);
  box-shadow:0 6px 16px rgba(108,52,131,.45) !important; }
.btn-warning {
  background:linear-gradient(135deg,#e67e22,#f39c12) !important;
  border:none !important; border-radius:8px !important;
  color:#fff !important; font-weight:600 !important; transition:all .25s;
}
.btn-warning:hover { transform:translateY(-2px);
  box-shadow:0 6px 16px rgba(230,81,0,.4) !important; }

/* ── Tables ── */
.table thead th {
  background:#5b2c6f !important; color:#fff !important;
  font-weight:600; font-size:12px; border:none !important;
}
.table-striped>tbody>tr:nth-of-type(odd) { background:#f5eeff; }
.table-hover>tbody>tr:hover { background:#e8d5f5 !important; }

/* ── Formula Box ── */
.fbox {
  background:#f5eeff; border-radius:10px; padding:12px 16px;
  border-left:4px solid #9b59b6; margin:8px 0;
  font-size:14px; color:#2c3e50;
}

/* ── DB Status Badges ── */
.db-ok  { background:#e8f5e9; color:#1b5e20; border:1px solid #a5d6a7;
  border-radius:20px; padding:4px 12px; font-size:12px;
  font-weight:600; display:inline-block; }
.db-err { background:#ffebee; color:#b71c1c; border:1px solid #ef9a9a;
  border-radius:20px; padding:4px 12px; font-size:12px;
  font-weight:600; display:inline-block; }

/* ── DB Info Strip ── */
.db-info-box {
  background:#f5eeff; border-radius:12px;
  padding:14px 18px; border-left:4px solid #9b59b6;
  margin-bottom:12px; font-size:13px;
}
.db-info-box code { background:#fff; border-radius:4px;
  padding:2px 6px; font-size:12px; color:#9b59b6; }

/* ── Inline Cards ── */
.ic { border-radius:12px; padding:16px; margin:4px; }

/* ── Input Controls ── */
.selectize-input { border-radius:8px !important;
  border:1.5px solid #c39bd3 !important; font-size:13px !important; }
.selectize-input.focus { border-color:#9b59b6 !important;
  box-shadow:0 0 0 3px rgba(155,89,182,.2) !important; }
.irs-bar,.irs-bar-edge { background:#9b59b6 !important; }
.irs-single,.irs-from,.irs-to { background:#9b59b6 !important; }

/* ── Spinner ── */
.shiny-spinner-output-container .sk-circle .sk-child:before { background-color:#9b59b6; }
"


####################################################################
# Step 4: UI Layout — Dashboard Pages and Controls
####################################################################

ui <- dashboardPage(
  skin = "purple",
  
  # ── Header ────────────────────────────────────────────────────
  dashboardHeader(
    title      = tags$span(tags$b("Culottes"), " | BI Forecast"),
    titleWidth = 255,
    tags$li(class = "dropdown",
            tags$li(style = "padding:10px 16px;color:#d7bde2;font-size:12px;", "MIS410"))
  ),
  
  # ── Sidebar: Navigation + Forecast Controls ───────────────────
  dashboardSidebar(
    width = 255,
    tags$head(tags$style(HTML(dashboard_css))),
    useShinyjs(),
    
    # User info panel
    div(class = "user-panel",
        div(class = "info",
            tags$a(href = "#", "Dr. Atikur R. Khan"),
            tags$p("Business Intelligence | NSU")
        )
    ),
    
    # Database connection status badge
    div(style = "padding:6px 16px;", uiOutput("ui_db_status_badge")),
    
    # Navigation menu
    sidebarMenu(
      menuItem("🏠 Overview",          tabName = "tab_overview",   icon = icon("home")),
      menuItem("🔍 Data Analysis",     tabName = "tab_analysis",   icon = icon("chart-line")),
      menuItem("🤖 Forecast",          tabName = "tab_forecast",   icon = icon("rocket")),
      menuItem("🏆 Model Comparison",  tabName = "tab_comparison", icon = icon("trophy")),
      menuItem("📦 Inventory",         tabName = "tab_inventory",  icon = icon("boxes-stacked")),
      menuItem("💡 Business Insights", tabName = "tab_insights",   icon = icon("lightbulb"))
    ),
    
    # ── Forecast Settings ──────────────────────────────────────
    div(class = "sec-lbl", "⚙ Forecast Settings"),
    div(style = "padding:0 14px;",
        
        # Model selection dropdown
        selectInput("selected_model", "Model:",
                    choices = c(
                      "── Classical ──"            = "",
                      "Simple Moving Average"      = "ma",
                      "Exponential Smoothing(SES)" = "ses",
                      "Holt Linear Trend"          = "holt",
                      "── Seasonal ──"             = "",
                      "Holt-Winters (STL+ETS)"     = "hw",
                      "── Statistical ──"          = "",
                      "Auto ARIMA / SARIMA"        = "arima"
                    ),
                    selected = "arima"
        ),
        
        # MA order slider — only shown when MA is selected
        conditionalPanel("input.selected_model == 'ma'",
                         sliderInput("ma_order_k", "MA Order k:",
                                     min=2, max=10, value=4, step=2)),
        
        # SES alpha slider — only shown when SES is selected
        conditionalPanel("input.selected_model == 'ses'",
                         sliderInput("ses_alpha", "Smoothing α:",
                                     min=0.1, max=0.9, value=0.6, step=0.1)),
        
        # Number of weeks to forecast ahead
        sliderInput("forecast_horizon", "Forecast Weeks:", min=1, max=12, value=6),
        
        # ── Inventory Parameters ────────────────────────────────
        div(class="sec-lbl", style="padding:10px 0 4px;", "📦 Inventory"),
        sliderInput("lead_time_weeks",   "Lead Time (weeks):", min=1, max=8,  value=3),
        sliderInput("service_level_pct", "Service Level %:",   min=80, max=99, value=95),
        
        br(),
        
        # Action buttons
        actionButton("btn_run_forecast",
                     " ▶ Run Forecast",
                     class="btn btn-primary btn-block",
                     icon=icon("play"), width="100%"),
        br(), br(),
        actionButton("btn_compare_models",
                     " ⚡  Compare All Models",
                     class="btn btn-warning btn-block",
                     icon=icon("bolt"), width="100%"),
        br()
    )
  ),
  
  # ── Body: Tab Pages ───────────────────────────────────────────
  dashboardBody(tabItems(
    
    # ════════════════════════════════════════════════════════════
    # Tab 1: Overview — KPIs, Raw Series, Summary
    # ════════════════════════════════════════════════════════════
    tabItem("tab_overview",
            
            # Hero banner
            fluidRow(column(12,
                            div(style = "background:linear-gradient(135deg,#6c3483,#9b59b6);
                     border-radius:15px; padding:25px 30px; margin-bottom:20px;
                     box-shadow:0 8px 25px rgba(108,52,131,.4);",
                                h2("📊 Culottes Google Trends Forecasting",
                                   style = "color:#fff;margin:0;font-weight:700;"),
                                p("MIS410 Business Intelligence — Time Series Analysis & Demand Forecasting",
                                  style = "color:rgba(255,255,255,.8);margin:5px 0 0;")
                            )
            )),
            
            # Database connection info strip
            fluidRow(column(12,
                            div(class = "db-info-box",
                                tags$b("📡 Connected: "),
                                tags$code("Database: gtrends"), " → ",
                                tags$code("Table: gtrends"), " → ",
                                tags$code("COL 1 = date"), ", ",
                                tags$code("COL 3 = culottes"),
                                tags$span(" (first row skipped — it contains header text)",
                                          style = "color:#666;font-size:12px;")
                            )
            )),
            
            # KPI Value Boxes
            fluidRow(
              valueBoxOutput("valuebox_num_weeks",    width = 3),
              valueBoxOutput("valuebox_avg_index",    width = 3),
              valueBoxOutput("valuebox_safety_stock", width = 3),
              valueBoxOutput("valuebox_reorder_pt",   width = 3)
            ),
            
            fluidRow(
              box(title  = "📈 Culottes — Weekly Google Search Index (2015–2019)",
                  width  = 8, status = "primary",
                  plotlyOutput("plot_raw_series", height = "330px") %>%
                    withSpinner(color = "#9b59b6")),
              box(title  = "📋 Dataset Summary",
                  width  = 4, status = "success",
                  uiOutput("ui_data_summary"))
            ),
            
            fluidRow(
              box(title  = "💡 Business Insights at a Glance",
                  width  = 12, status = "warning",
                  uiOutput("ui_overview_insights"))
            )
    ),
    
    # ════════════════════════════════════════════════════════════
    # Tab 2: Data Analysis — ACF, PACF, STL, ADF Test
    # ════════════════════════════════════════════════════════════
    tabItem("tab_analysis",
            
            fluidRow(
              box(title  = "📉 Culottes — Time Series",
                  width  = 12, status = "primary",
                  plotlyOutput("plot_time_series", height = "270px") %>%
                    withSpinner(color = "#9b59b6"))
            ),
            
            # ACF and PACF — check for autocorrelation and stationarity
            fluidRow(
              box(title  = "📊 ACF (Autocorrelation Function)",
                  width  = 6, status = "info",
                  plotOutput("plot_acf",  height = "230px")),
              box(title  = "📊 PACF (Partial Autocorrelation Function)",
                  width  = 6, status = "info",
                  plotOutput("plot_pacf", height = "230px"))
            ),
            
            # STL decomposition and ADF stationarity test
            fluidRow(
              box(title  = "🔬 STL Decomposition (Trend + Seasonal + Remainder)",
                  width  = 8, status = "success",
                  plotOutput("plot_decomposition", height = "360px") %>%
                    withSpinner(color = "#9b59b6")),
              box(title  = "🧪 ADF Stationarity Test",
                  width  = 4, status = "warning",
                  uiOutput("ui_adf_test_result"))
            )
    ),
    
    # ════════════════════════════════════════════════════════════
    # Tab 3: Forecast — Selected Model Output
    # ════════════════════════════════════════════════════════════
    tabItem("tab_forecast",
            
            fluidRow(
              box(title  = uiOutput("ui_forecast_chart_title"),
                  width  = 12, status = "primary",
                  plotlyOutput("plot_forecast_chart", height = "420px") %>%
                    withSpinner(color = "#9b59b6"))
            ),
            
            fluidRow(
              box(title  = "📋 Forecast Table",
                  width  = 7, status = "success",
                  div(style = "overflow-x:auto;",
                      tableOutput("table_forecast_values"))),
              box(title  = "📖 Model Description",
                  width  = 5, status = "info",
                  uiOutput("ui_model_description"))
            )
    ),
    
    # ════════════════════════════════════════════════════════════
    # Tab 4: Model Comparison — MSFE Ranking
    # ════════════════════════════════════════════════════════════
    tabItem("tab_comparison",
            
            fluidRow(
              box(title  = "🏆 MSFE — Hold-out Last 10 Weeks as Test Set",
                  width  = 12, status = "warning",
                  uiOutput("ui_comparison_hint"),
                  conditionalPanel("output.comparison_is_ready",
                                   plotlyOutput("plot_msfe_bar_chart", height = "380px") %>%
                                     withSpinner(color = "#9b59b6"))
              )
            ),
            
            fluidRow(
              conditionalPanel("output.comparison_is_ready",
                               box(title  = "📊 MSFE Rankings — Lower MSFE = Better Model",
                                   width  = 12, status = "primary",
                                   div(style = "overflow-x:auto;",
                                       tableOutput("table_msfe_rankings")))
              )
            )
    ),
    
    # ════════════════════════════════════════════════════════════
    # Tab 5: Inventory — Safety Stock & Reorder Point
    # ════════════════════════════════════════════════════════════
    tabItem("tab_inventory",
            
            fluidRow(
              # Left column: demand statistics (μ, σ, z-score)
              column(4,
                     div(class = "metric-card",
                         div(style = "font-size:11px;color:#9b59b6;text-transform:uppercase;
                           letter-spacing:1.2px;font-weight:700;",
                             "📊 Avg Weekly Demand (μ)"),
                         h2(textOutput("metric_avg_demand")),
                         tags$p("Google Search Index")
                     ),
                     div(class = "metric-card", style = "border-left-color:#00695c;",
                         div(style = "font-size:11px;color:#00695c;text-transform:uppercase;
                           letter-spacing:1.2px;font-weight:700;",
                             "📐 Std Deviation (σ)"),
                         h2(textOutput("metric_std_dev"), style = "color:#00695c;"),
                         tags$p("Demand variability")
                     ),
                     div(class = "metric-card", style = "border-left-color:#2980b9;",
                         div(style = "font-size:11px;color:#2980b9;text-transform:uppercase;
                           letter-spacing:1.2px;font-weight:700;",
                             "📏 Z-Score (Service Level)"),
                         h2(textOutput("metric_z_score"), style = "color:#2980b9;"),
                         uiOutput("ui_service_level_label")
                     )
              ),
              
              # Middle column: Safety Stock and Reorder Point
              column(4,
                     div(class = "metric-card", style = "border-left-color:#e67e22;",
                         div(style = "font-size:11px;color:#e67e22;text-transform:uppercase;
                           letter-spacing:1.2px;font-weight:700;",
                             " ⚠️ Safety Stock (SS)"),
                         h2(textOutput("metric_safety_stock"),
                            style = "font-size:48px;color:#e67e22;"),
                         tags$p("SS = z × √(Lead Time) × σ")
                     ),
                     br(),
                     div(class = "metric-card", style = "border-left-color:#e74c3c;",
                         div(style = "font-size:11px;color:#e74c3c;text-transform:uppercase;
                           letter-spacing:1.2px;font-weight:700;",
                             " 🔁 Reorder Point (ROP)"),
                         h2(textOutput("metric_reorder_point"),
                            style = "font-size:48px;color:#e74c3c;"),
                         tags$p("ROP = μ × Lead Time + SS")
                     )
              ),
              
              # Right column: Formula reference box
              column(4,
                     box(title  = "📖 Inventory Formulas & Parameters",
                         width  = NULL, status = "primary",
                         div(style = "padding:8px;",
                             div(class = "fbox",
                                 tags$b("Safety Stock:"), tags$br(),
                                 tags$code("SS = z × √(Lead Time) × σ")),
                             div(class = "fbox",
                                 tags$b("Reorder Point:"), tags$br(),
                                 tags$code("ROP = μ × Lead Time + SS")),
                             hr(style = "border-color:#9b59b6;"),
                             tags$b("Current Parameters:"),
                             tags$ul(style = "font-size:13px;margin-top:6px;",
                                     tags$li(textOutput("text_lead_time_param",    inline = TRUE)),
                                     tags$li(textOutput("text_service_level_param", inline = TRUE)),
                                     tags$li("Demand ~ Normal distribution")
                             )
                         )
                     )
              )
            ),
            
            # Inventory chart with demand thresholds
            fluidRow(
              box(title  = "📈 Demand History with Inventory Thresholds",
                  width  = 12, status = "primary",
                  plotlyOutput("plot_inventory_chart", height = "360px") %>%
                    withSpinner(color = "#9b59b6"))
            )
    ),
    
    # ════════════════════════════════════════════════════════════
    # Tab 6: Business Insights — Strategic Recommendations
    # ════════════════════════════════════════════════════════════
    tabItem("tab_insights",
            
            fluidRow(column(12,
                            div(class = "insight-card",
                                h2("💡 Key Business Insights from Culottes Google Trends Analysis"),
                                p("Based on weekly Google Trends data (Oct 2015 – Dec 2019)")
                            )
            )),
            
            fluidRow(
              column(6,
                     div(class = "metric-card", style = "border-left-color:#e74c3c;",
                         tags$span(style = "font-size:30px;", "📈"),
                         h4("Trend Pattern", style = "color:#e74c3c;font-weight:700;"),
                         tags$p(style = "font-size:13px;color:#555;",
                                "Search interest in culottes shows a clear upward trend from 2016 to mid-2017,
                      peaking around 85-100, followed by a gradual decline. This indicates the peak
                      of the fashion trend around Spring/Summer 2017.")
                     )
              ),
              column(6,
                     div(class = "metric-card", style = "border-left-color:#f39c12;",
                         tags$span(style = "font-size:30px;", "❄️"),
                         h4("Seasonal Pattern", style = "color:#f39c12;font-weight:700;"),
                         tags$p(style = "font-size:13px;color:#555;",
                                "Strong seasonal pattern detected — search interest peaks in Spring/Summer
                      (April-August) and drops during Winter months. Retailers should stock up
                      before the peak season (March-April).")
                     )
              )
            ),
            
            fluidRow(
              column(6,
                     div(class = "metric-card", style = "border-left-color:#27ae60;",
                         tags$span(style = "font-size:30px;", "📦"),
                         h4("Inventory Recommendation", style = "color:#27ae60;font-weight:700;"),
                         uiOutput("ui_inventory_insight_text")
                     )
              ),
              column(6,
                     div(class = "metric-card", style = "border-left-color:#9b59b6;",
                         tags$span(style = "font-size:30px;", "🎯"),
                         h4("Marketing & Forecasting Strategy", style = "color:#9b59b6;font-weight:700;"),
                         tags$p(style = "font-size:13px;color:#555;",
                                "Launch marketing campaigns 4-6 weeks before the Spring peak (Feb-March).
                      Use ARIMA for best MSFE. Align procurement with seasonal demand peaks
                      and refresh models quarterly as fashion cycles evolve.")
                     )
              )
            ),
            
            # Monthly average demand bar chart — visualise seasonal pattern
            fluidRow(
              box(title  = "📊 Average Monthly Demand (Seasonal Pattern)",
                  width  = 12, status = "primary",
                  plotlyOutput("plot_seasonal_pattern", height = "300px") %>%
                    withSpinner(color = "#9b59b6"))
            )
    )
    
  )) # end tabItems / dashboardBody
)   # end dashboardPage


####################################################################
# Step 5: Server Logic
####################################################################

server <- function(input, output, session) {
  
  ####################################################################
  # 5a. Load Data on App Startup
  ####################################################################
  
  culottes_data <- reactiveVal(NULL)
  observe({ culottes_data(load_culottes_data()) })
  
  # Reactive accessors — separate reactive for each format needed
  culottes_ts  <- reactive({ req(culottes_data()$ok); culottes_data()$ts_obj })
  culottes_vec <- reactive({ req(culottes_data()$ok); culottes_data()$vec    })
  culottes_df  <- reactive({ req(culottes_data()$ok); culottes_data()$df     })
  
  
  ####################################################################
  # 5b. Database Status Badge (Sidebar)
  ####################################################################
  
  output$ui_db_status_badge <- renderUI({
    d <- culottes_data()
    if (is.null(d))
      return(tags$span("Connecting...", style = "color:#c39bd3;font-size:12px;"))
    if (d$ok) div(class = "db-ok",  paste("●", d$status))
    else      div(class = "db-err", paste("●", d$status))
  })
  
  
  ####################################################################
  # 5c. Inventory Parameter Calculations
  #     SS  = z × sqrt(Lead Time) × σ
  #     ROP = μ × Lead Time + SS
  ####################################################################
  
  inventory_params <- reactive({
    req(culottes_vec())
    
    z_score       <- qnorm(input$service_level_pct / 100)  # z for chosen CSL
    lead_time     <- input$lead_time_weeks
    avg_demand    <- mean(culottes_vec(), na.rm = TRUE)     # μ (mean demand)
    demand_sd     <- sd(culottes_vec(),   na.rm = TRUE)     # σ (std deviation)
    
    safety_stock  <- z_score * sqrt(lead_time) * demand_sd  # SS formula
    reorder_point <- avg_demand * lead_time + safety_stock   # ROP formula
    
    list(
      avg = avg_demand,
      sd  = demand_sd,
      z   = z_score,
      lt  = lead_time,
      ss  = safety_stock,
      rop = reorder_point
    )
  })
  
  
  ####################################################################
  # 5d. Run Forecast (triggered by Run Forecast button)
  ####################################################################
  
  forecast_result <- eventReactive(input$btn_run_forecast, {
    req(culottes_ts())
    
    selected_model   <- input$selected_model
    forecast_h       <- input$forecast_horizon
    culottes_ts_data <- culottes_ts()
    
    withProgress(message = paste("Fitting", selected_model, "..."), value = 0.5, {
      tryCatch({
        
        # Moving Average — computed manually (produces no forecast object)
        if (selected_model == "ma") {
          list(
            type = "ma",
            vals = moving_average_forecast(culottes_vec(), input$ma_order_k, forecast_h),
            h    = forecast_h,
            obj  = NULL
          )
          
        } else {
          # Fit the selected model and produce a standard forecast object
          model_fit <- switch(selected_model,
                              ses   = ses(culottes_ts_data, h = forecast_h, alpha = input$ses_alpha),
                              holt  = holt(culottes_ts_data, h = forecast_h),
                              hw    = stlf(culottes_ts_data, h = forecast_h),          # STL+ETS safe for freq=52
                              arima = forecast(auto.arima(culottes_ts_data), h = forecast_h)
          )
          
          list(
            type = "obj",
            vals = as.numeric(model_fit$mean),
            h    = forecast_h,
            obj  = model_fit
          )
        }
        
      }, error = function(e) {
        showNotification(paste("Forecast Error:", e$message), type = "error", duration = 8)
        NULL
      })
    })
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  
  
  ####################################################################
  # 5e. Compare All Models (triggered by Compare All Models button)
  #     Hold-out last 10 weeks as test set; compute MSFE for each model
  ####################################################################
  
  comparison_result <- eventReactive(input$btn_compare_models, {
    req(culottes_ts())
    
    culottes_ts_full <- culottes_ts()
    num_obs          <- length(culottes_ts_full)
    holdout_h        <- 10                                      # hold-out 10 weeks
    
    train_ts <- head(culottes_ts_full, num_obs - holdout_h)    # training portion
    test_ts  <- tail(culottes_ts_full, holdout_h)              # test portion
    
    # MSFE helper: mean squared forecast error against actual test values
    compute_msfe <- function(forecast_means) {
      round(mean((as.numeric(test_ts) - as.numeric(forecast_means))^2), 3)
    }
    
    withProgress(message = "Comparing all models...", value = 0, {
      model_results <- list(
        
        # Moving Average — three window sizes
        data.frame(Model="MA (k=2)", MSFE=tryCatch(moving_average_msfe(train_ts, test_ts, 2), error=function(e) NA)),
        data.frame(Model="MA (k=4)", MSFE=tryCatch(moving_average_msfe(train_ts, test_ts, 4), error=function(e) NA)),
        data.frame(Model="MA (k=6)", MSFE=tryCatch(moving_average_msfe(train_ts, test_ts, 6), error=function(e) NA)),
        
        # Simple Exponential Smoothing — two alpha values
        { setProgress(0.20, "Fitting SES alpha=0.3")
          data.frame(Model="SES (alpha=0.3)",
                     MSFE=tryCatch(compute_msfe(ses(train_ts, h=holdout_h, alpha=0.3)$mean), error=function(e) NA)) },
        
        { setProgress(0.40, "Fitting SES alpha=0.6")
          data.frame(Model="SES (alpha=0.6)",
                     MSFE=tryCatch(compute_msfe(ses(train_ts, h=holdout_h, alpha=0.6)$mean), error=function(e) NA)) },
        
        # Holt Linear Trend
        { setProgress(0.58, "Fitting Holt Linear Trend")
          data.frame(Model="Holt Linear Trend",
                     MSFE=tryCatch(compute_msfe(holt(train_ts, h=holdout_h)$mean), error=function(e) NA)) },
        
        # Holt-Winters via STL+ETS
        { setProgress(0.76, "Fitting Holt-Winters STL+ETS")
          data.frame(Model="Holt-Winters (STL+ETS)",
                     MSFE=tryCatch(compute_msfe(stlf(train_ts, h=holdout_h)$mean), error=function(e) NA)) },
        
        # Auto ARIMA / SARIMA
        { setProgress(0.92, "Fitting Auto ARIMA")
          data.frame(Model="Auto ARIMA / SARIMA",
                     MSFE=tryCatch(compute_msfe(forecast(auto.arima(train_ts), h=holdout_h)$mean), error=function(e) NA)) }
      )
      
      # Combine rows, remove failed models, rank by MSFE (lowest = best)
      bind_rows(model_results) %>%
        filter(!is.na(MSFE)) %>%
        arrange(MSFE) %>%
        mutate(
          Rank = paste0("#", row_number()),
          MSFE = round(MSFE, 3),
          Best = ifelse(row_number() == 1, "BEST", "")
        )
    })
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  
  # Flag used by conditionalPanel to show comparison outputs only when ready
  output$comparison_is_ready <- reactive({
    !is.null(comparison_result()) && nrow(comparison_result()) > 0
  })
  outputOptions(output, "comparison_is_ready", suspendWhenHidden = FALSE)
  
  
  ####################################################################
  # 5f. Tab 1 — Overview Outputs
  ####################################################################
  
  # KPI Value Boxes
  output$valuebox_num_weeks <- renderValueBox(valueBox(
    length(culottes_vec()), "Weeks of Data",
    icon = icon("calendar-week"), color = "purple"))
  
  output$valuebox_avg_index <- renderValueBox(valueBox(
    round(mean(culottes_vec()), 1), "Avg Search Index",
    icon = icon("chart-bar"), color = "green"))
  
  output$valuebox_safety_stock <- renderValueBox(valueBox(
    round(inventory_params()$ss, 1), "Safety Stock",
    icon = icon("shield"), color = "orange"))
  
  output$valuebox_reorder_pt <- renderValueBox(valueBox(
    round(inventory_params()$rop, 1), "Reorder Point",
    icon = icon("rotate"), color = "red"))
  
  # Raw time series chart with 4-week moving average overlay
  output$plot_raw_series <- renderPlotly({
    req(culottes_df())
    df <- culottes_df()
    
    # Compute 4-week MA for visual trend reference line
    df$ma4_overlay <- stats::filter(df$culottes, rep(1/4, 4), sides = 1)
    
    plot_ly(df, x = ~date) %>%
      add_trace(y = ~culottes, type = "scatter", mode = "lines",
                line = list(color = "#9b59b6", width = 2),
                fill = "tozeroy", fillcolor = "rgba(155,89,182,0.10)",
                name = "Search Index",
                hovertemplate = "<b>%{x}</b><br>Index: %{y}<extra></extra>") %>%
      add_trace(y = ~ma4_overlay, type = "scatter", mode = "lines",
                line = list(color = "#e74c3c", width = 2, dash = "dash"),
                name = "4-Week MA Overlay") %>%
      layout(paper_bgcolor = "white", plot_bgcolor = "white",
             xaxis = list(title = "Date", showgrid = TRUE, gridcolor = "#eef2f7"),
             yaxis = list(title = "Search Index (0-100)",
                          showgrid = TRUE, gridcolor = "#eef2f7", range = c(0, 105)),
             legend = list(orientation = "h", x = 0, y = 1.1),
             margin = list(t = 10, b = 40))
  })
  
  # Dataset summary statistics panel
  output$ui_data_summary <- renderUI({
    req(culottes_vec())
    v  <- culottes_vec()
    df <- culottes_df()
    
    tagList(
      div(style = "padding:7px 0;border-bottom:1px solid #f0e6ff;",
          tags$b("📅 Period: "),
          paste(format(min(df$date), "%b %Y"), "to", format(max(df$date), "%b %Y"))),
      div(style = "padding:7px 0;border-bottom:1px solid #f0e6ff;",
          tags$b("🔢 Observations: "), length(v), " weeks"),
      div(style = "padding:7px 0;border-bottom:1px solid #f0e6ff;",
          tags$b("Min: "), round(min(v), 1),
          "  |  ", tags$b("Max: "), round(max(v), 1)),
      div(style = "padding:7px 0;border-bottom:1px solid #f0e6ff;",
          tags$b("Mean (μ): "), round(mean(v), 2),
          "  |  ", tags$b("SD (σ): "), round(sd(v), 2)),
      div(style = "padding:7px 0;border-bottom:1px solid #f0e6ff;",
          tags$b("📡 Source: "),
          tags$code("gtrends.gtrends"),
          tags$span(" (COL 1=date, COL 3=culottes)", style = "font-size:11px;color:#888;")),
      div(style = "padding:7px 0;",
          tags$b("Frequency: "), "52 (Weekly)")
    )
  })
  
  # Quick-glance insight cards (computed from data)
  output$ui_overview_insights <- renderUI({
    req(culottes_vec())
    v           <- culottes_vec()
    num_obs     <- length(v)
    
    # Fit a simple linear model to extract the overall trend slope
    trend_model <- lm(v ~ seq_len(num_obs))
    trend_slope <- round(coef(trend_model)[2], 4)
    
    fluidRow(
      column(3, div(class="ic", style="background:#f5eeff;border-radius:12px;",
                    tags$b("📈 Trend"), br(), br(),
                    tags$p(style="font-size:13px;",
                           paste0(if(trend_slope > 0) "Upward" else "Downward",
                                  " trend (slope=", trend_slope, "). Culottes search interest ",
                                  if(trend_slope > 0) "grew" else "fell", " from 2015-2019.")))),
      column(3, div(class="ic", style="background:#fdf3f8;border-radius:12px;",
                    tags$b("🌊 Seasonality"), br(), br(),
                    tags$p(style="font-size:13px;",
                           "Annual cycles detected. Fashion peaks in Spring/Summer (Apr-Jul), dips in Winter."))),
      column(3, div(class="ic", style="background:#eafaf1;border-radius:12px;",
                    tags$b("📦 Inventory"), br(), br(),
                    tags$p(style="font-size:13px;",
                           paste0("SS = ", round(inventory_params()$ss, 1),
                                  ".  ROP = ", round(inventory_params()$rop, 1),
                                  ".  Reorder before demand hits ROP.")))),
      column(3, div(class="ic", style="background:#fff8e1;border-radius:12px;",
                    tags$b("🎯 Strategy"), br(), br(),
                    tags$p(style="font-size:13px;",
                           "Use ARIMA for best MSFE. Align procurement with seasonal demand peaks.")))
    )
  })
  
  
  ####################################################################
  # 5g. Tab 2 — Data Analysis Outputs
  ####################################################################
  
  # Full time series interactive line chart
  output$plot_time_series <- renderPlotly({
    req(culottes_df())
    df <- culottes_df()
    
    plot_ly(df, x = ~date, y = ~culottes,
            type = "scatter", mode = "lines+markers",
            line   = list(color = "#6c3483", width = 1.5),
            marker = list(color = "#9b59b6", size  = 4),
            hovertemplate = "<b>%{x}</b><br>%{y:.1f}<extra></extra>") %>%
      layout(paper_bgcolor = "white", plot_bgcolor = "white",
             xaxis = list(title = "Date"),
             yaxis = list(title = "Search Index"),
             margin = list(t = 10))
  })
  
  # ACF plot — check for autocorrelation structure and lag patterns
  output$plot_acf <- renderPlot({
    req(culottes_ts())
    par(bg = "white", col.main = "#2c3e50", font.main = 2, mar = c(4, 4, 3, 1))
    acf(culottes_ts(), lag.max = 52,
        col = "#9b59b6", lwd = 2, ci.col = "#e74c3c",
        main = "ACF — Culottes (Weekly)", ylab = "ACF")
  })
  
  # PACF plot — identify AR order for ARIMA
  output$plot_pacf <- renderPlot({
    req(culottes_ts())
    par(bg = "white", col.main = "#2c3e50", font.main = 2, mar = c(4, 4, 3, 1))
    pacf(culottes_ts(), lag.max = 52,
         col = "#6c3483", lwd = 2, ci.col = "#e74c3c",
         main = "PACF — Culottes (Weekly)", ylab = "PACF")
  })
  
  # STL decomposition — separates trend, seasonality, and remainder
  output$plot_decomposition <- renderPlot({
    req(culottes_ts())
    
    stl_decomp <- tryCatch(
      stl(culottes_ts(), s.window = "periodic"),
      error = function(e) NULL
    )
    req(stl_decomp)
    
    autoplot(stl_decomp) +
      theme_minimal(base_size = 12) +
      theme(plot.background  = element_rect(fill = "white", color = NA),
            panel.background = element_rect(fill = "white", color = NA),
            strip.text       = element_text(color = "#6c3483", face = "bold"),
            panel.grid.major = element_line(color = "#f0e6ff"))
  })
  
  # ADF stationarity test — p-value <= 0.05 indicates stationary
  output$ui_adf_test_result <- renderUI({
    req(culottes_ts())
    
    adf_result    <- tryCatch(adf.test(culottes_ts()), error = function(e) NULL)
    req(adf_result)
    
    is_stationary <- adf_result$p.value <= 0.05
    
    tagList(div(style = "padding:16px;",
                div(style = paste0("padding:14px;border-radius:10px;margin-bottom:12px;",
                                   if(is_stationary) "background:#e8f5e9;border-left:4px solid #27ae60;"
                                   else              "background:#fff3e0;border-left:4px solid #f39c12;"),
                    tags$h4(if(is_stationary) "Stationary" else "Non-Stationary",
                            style = paste0("margin:0 0 8px;color:",
                                           if(is_stationary) "#1b5e20" else "#e65100")),
                    tags$p(paste0("ADF stat : ", round(adf_result$statistic, 4)),
                           style = "font-size:13px;margin:2px 0;"),
                    tags$p(paste0("p-value  : ", round(adf_result$p.value,   4)),
                           style = "font-size:13px;margin:2px 0;"),
                    tags$p(paste0("Lag order: ", adf_result$parameter),
                           style = "font-size:13px;margin:2px 0;")
                ),
                tags$p(style = "font-size:12px;color:#666;",
                       if(!is_stationary)
                         "p > 0.05: Non-stationary. Differencing needed. Auto ARIMA handles this automatically."
                       else
                         "p <= 0.05: Stationary. All models can be applied directly.")
    ))
  })
  
  
  ####################################################################
  # 5h. Tab 3 — Forecast Outputs
  ####################################################################
  
  # Human-readable model name lookup table
  model_name_labels <- c(
    ma    = "Simple Moving Average",
    ses   = "Exponential Smoothing (SES)",
    holt  = "Holt Linear Trend",
    hw    = "Holt-Winters (STL+ETS)",
    arima = "Auto ARIMA / SARIMA"
  )
  
  # Dynamic forecast chart title
  output$ui_forecast_chart_title <- renderUI({
    model_display_name <- model_name_labels[input$selected_model]
    if (is.na(model_display_name)) model_display_name <- "—"
    span(paste0("Forecast: ", model_display_name,
                " | Horizon: ", input$forecast_horizon,
                " weeks    — Press Run Forecast to update"))
  })
  
  # Main forecast chart — historical + point forecast + CI + inventory lines
  output$plot_forecast_chart <- renderPlotly({
    req(culottes_df())
    df           <- culottes_df()
    horizon_h    <- input$forecast_horizon
    last_date    <- max(df$date)
    future_dates <- seq.Date(last_date + 7, by = "week", length.out = horizon_h)
    fc           <- forecast_result()
    inv          <- inventory_params()
    
    # Start plot with historical demand series
    p <- plot_ly() %>%
      add_trace(x = df$date, y = df$culottes,
                type = "scatter", mode = "lines",
                line = list(color = "#6c3483", width = 2),
                fill = "tozeroy", fillcolor = "rgba(155,89,182,0.08)",
                name = "Historical Demand",
                hovertemplate = "<b>%{x}</b><br>%{y:.1f}<extra></extra>")
    
    # Add forecast trace and 95% confidence interval ribbon if available
    if (!is.null(fc)) {
      forecast_values <- fc$vals[seq_len(horizon_h)]
      
      if (!is.null(fc$obj) && !is.null(fc$obj$lower)) {
        ci_lower_95 <- as.numeric(fc$obj$lower[, 2])[seq_len(horizon_h)]
        ci_upper_95 <- as.numeric(fc$obj$upper[, 2])[seq_len(horizon_h)]
        
        p <- p %>% add_ribbons(
          x = future_dates,
          ymin = ci_lower_95, ymax = ci_upper_95,
          fillcolor = "rgba(155,89,182,0.18)",
          line = list(color = "transparent"),
          name = "95% Confidence Interval"
        )
      }
      
      p <- p %>% add_trace(
        x = future_dates, y = round(forecast_values, 2),
        type = "scatter", mode = "lines+markers",
        line   = list(color = "#e74c3c", width = 2.5, dash = "dash"),
        marker = list(color = "#e74c3c", size = 9, symbol = "diamond"),
        name   = paste0("Forecast — ", model_name_labels[input$selected_model]),
        hovertemplate = "<b>%{x}</b><br>Forecast: %{y:.2f}<extra></extra>"
      )
    }
    
    # Add horizontal inventory reference lines
    x_end <- last_date + 7 * horizon_h
    
    p <- p %>%
      add_trace(x = c(min(df$date), x_end),
                y = c(inv$rop, inv$rop),
                type = "scatter", mode = "lines",
                line = list(color = "#e74c3c", width = 1.8, dash = "dot"),
                name = paste0("Reorder Point = ", round(inv$rop, 1))) %>%
      add_trace(x = c(min(df$date), x_end),
                y = c(inv$ss, inv$ss),
                type = "scatter", mode = "lines",
                line = list(color = "#f39c12", width = 1.8, dash = "dot"),
                name = paste0("Safety Stock = ", round(inv$ss, 1))) %>%
      layout(paper_bgcolor = "white", plot_bgcolor = "white",
             xaxis = list(title = "Date", showgrid = TRUE, gridcolor = "#f0e6ff"),
             yaxis = list(title = "Google Search Index",
                          showgrid = TRUE, gridcolor = "#f0e6ff"),
             legend = list(orientation = "h", x = 0, y = -0.22),
             hovermode = "x unified", margin = list(t = 10))
    p
  })
  
  # Forecast values table with optional confidence interval columns
  output$table_forecast_values <- renderTable({
    req(forecast_result(), culottes_df())
    
    fc            <- forecast_result()
    horizon_h     <- fc$h
    last_date     <- max(culottes_df()$date)
    future_dates  <- seq.Date(last_date + 7, by = "week", length.out = horizon_h)
    point_forecasts <- round(fc$vals[seq_len(horizon_h)], 2)
    
    # Include 80% and 95% CI columns if the model supports them
    if (!is.null(fc$obj) && !is.null(fc$obj$lower)) {
      data.frame(
        Week       = paste0("Week +", seq_len(horizon_h)),
        Date       = as.character(future_dates),
        Forecast   = point_forecasts,
        `Lo 80%`   = round(as.numeric(fc$obj$lower[, 1])[seq_len(horizon_h)], 2),
        `Hi 80%`   = round(as.numeric(fc$obj$upper[, 1])[seq_len(horizon_h)], 2),
        `Lo 95%`   = round(as.numeric(fc$obj$lower[, 2])[seq_len(horizon_h)], 2),
        `Hi 95%`   = round(as.numeric(fc$obj$upper[, 2])[seq_len(horizon_h)], 2),
        check.names = FALSE
      )
    } else {
      data.frame(
        Week     = paste0("Week +", seq_len(horizon_h)),
        Date     = as.character(future_dates),
        Forecast = point_forecasts
      )
    }
  }, striped=TRUE, hover=TRUE, bordered=TRUE, width="100%")
  
  # Model description card — explains selected model strengths and limitations
  output$ui_model_description <- renderUI({
    
    model_info_list <- list(
      ma    = list(
        title       = "Simple Moving Average",
        description = "Averages the last k observed values to predict the next period.",
        strength    = "Simple; no training needed; easy to interpret.",
        limitation  = "Lags behind trend; no confidence intervals."
      ),
      ses   = list(
        title       = "Exponential Smoothing (SES)",
        description = "Applies exponentially decreasing weights to past observations via alpha.",
        strength    = "Adapts quickly to level changes.",
        limitation  = "Cannot capture trend or seasonality."
      ),
      holt  = list(
        title       = "Holt's Linear Trend",
        description = "Extends SES by also tracking trend with a beta smoothing parameter.",
        strength    = "Handles upward/downward linear trend.",
        limitation  = "No seasonality support."
      ),
      hw    = list(
        title       = "Holt-Winters (STL+ETS)",
        description = "STL decomposes the weekly series; ETS forecasts each component. Safe for frequency=52.",
        strength    = "Captures both trend and seasonality.",
        limitation  = "Slightly slower than simpler models."
      ),
      arima = list(
        title       = "Auto ARIMA / SARIMA",
        description = "Auto-selects ARIMA(p,d,q)(P,D,Q)[52] by minimising AIC/BIC.",
        strength    = "Statistically rigorous; handles non-stationarity automatically.",
        limitation  = "Black-box selection; slower to fit."
      )
    )[[input$selected_model]]
    
    if (is.null(model_info_list))
      return(div("Select a model and press Run Forecast."))
    
    tagList(div(style = "padding:14px;",
                tags$h4(style = "color:#6c3483;margin-bottom:10px;font-weight:700;",
                        model_info_list$title),
                tags$p(style = "font-size:13px;color:#555;",
                       model_info_list$description),
                div(class = "fbox",
                    tags$b("Strength: "),
                    tags$span(model_info_list$strength, style = "font-size:13px;")),
                div(style = "background:#fff3e0;border-radius:10px;padding:12px 16px;
                   border-left:4px solid #f39c12;margin:8px 0;",
                    tags$b("Limitation: "),
                    tags$span(model_info_list$limitation, style = "font-size:13px;"))
    ))
  })
  
  
  ####################################################################
  # 5i. Tab 4 — Model Comparison Outputs
  ####################################################################
  
  # Placeholder hint shown before the comparison is triggered
  output$ui_comparison_hint <- renderUI({
    if (is.null(comparison_result()) || nrow(comparison_result()) == 0)
      div(style = "text-align:center;padding:50px;",
          tags$i(class = "fa fa-trophy fa-4x", style = "color:#c39bd3;"),
          br(), br(),
          tags$p("Click  Compare All Models  in the sidebar",
                 style = "font-size:16px;font-weight:600;color:#9b59b6;"),
          tags$p("Fits 8 model variants; ranks by MSFE using last 10 weeks as test set.",
                 style = "font-size:13px;color:#aaa;"))
  })
  
  # MSFE bar chart — green bar highlights the best (lowest MSFE) model
  output$plot_msfe_bar_chart <- renderPlotly({
    req(comparison_result())
    df_msfe <- comparison_result()
    
    # Colour bars: green for best model, purple for all others
    bar_colours <- ifelse(df_msfe$Rank == "#1", "#27ae60", "#9b59b6")
    
    plot_ly(df_msfe,
            x = ~reorder(Model, MSFE), y = ~MSFE,
            type = "bar", marker = list(color = bar_colours),
            text = ~round(MSFE, 2), textposition = "outside",
            hovertemplate = "<b>%{x}</b><br>MSFE: %{y:.3f}<extra></extra>") %>%
      layout(paper_bgcolor = "white", plot_bgcolor = "white",
             title = list(text = "MSFE by Model  |  Green bar = Best Model",
                          font = list(size = 14, color = "#2c3e50")),
             xaxis = list(title = "", tickangle = -30, showgrid = FALSE),
             yaxis = list(title = "MSFE (lower is better)",
                          showgrid = TRUE, gridcolor = "#f0e6ff"),
             margin = list(t = 50, b = 120))
  })
  
  # MSFE rankings table
  output$table_msfe_rankings <- renderTable({
    req(comparison_result())
    comparison_result()[, c("Rank", "Model", "MSFE", "Best")]
  }, striped=TRUE, hover=TRUE, bordered=TRUE, width="100%")
  
  
  ####################################################################
  # 5j. Tab 5 — Inventory Metric Outputs
  ####################################################################
  
  output$metric_avg_demand    <- renderText({ round(inventory_params()$avg, 2) })
  output$metric_std_dev       <- renderText({ round(inventory_params()$sd,  2) })
  output$metric_z_score       <- renderText({ round(inventory_params()$z,   4) })
  output$metric_safety_stock  <- renderText({ round(inventory_params()$ss,  2) })
  output$metric_reorder_point <- renderText({ round(inventory_params()$rop, 2) })
  
  output$text_lead_time_param     <- renderText({ paste0("Lead Time: ",    input$lead_time_weeks,   " weeks") })
  output$text_service_level_param <- renderText({ paste0("Service Level: ", input$service_level_pct, "%") })
  
  output$ui_service_level_label <- renderUI({
    tags$p(paste0("For ", input$service_level_pct, "% Cycle Service Level"),
           style = "color:#aaa;margin:0;")
  })
  
  # Inventory chart — demand history with SS, ROP, and average demand lines
  output$plot_inventory_chart <- renderPlotly({
    req(culottes_df())
    df  <- culottes_df()
    inv <- inventory_params()
    
    plot_ly() %>%
      add_trace(x = df$date, y = df$culottes,
                type = "scatter", mode = "lines",
                line = list(color = "#6c3483", width = 2),
                fill = "tozeroy", fillcolor = "rgba(155,89,182,0.08)",
                name = "Weekly Demand") %>%
      add_trace(x = c(min(df$date), max(df$date)),
                y = c(inv$rop, inv$rop),
                type = "scatter", mode = "lines",
                line = list(color = "#e74c3c", width = 2, dash = "dash"),
                name = paste0("Reorder Point = ", round(inv$rop, 1))) %>%
      add_trace(x = c(min(df$date), max(df$date)),
                y = c(inv$ss, inv$ss),
                type = "scatter", mode = "lines",
                line = list(color = "#f39c12", width = 2, dash = "dot"),
                name = paste0("Safety Stock = ", round(inv$ss, 1))) %>%
      add_trace(x = c(min(df$date), max(df$date)),
                y = c(inv$avg, inv$avg),
                type = "scatter", mode = "lines",
                line = list(color = "#27ae60", width = 1.5, dash = "dashdot"),
                name = paste0("Avg Demand = ", round(inv$avg, 1))) %>%
      layout(paper_bgcolor = "white", plot_bgcolor = "white",
             xaxis = list(title = "Date", showgrid = TRUE, gridcolor = "#f0e6ff"),
             yaxis = list(title = "Search Index", showgrid = TRUE, gridcolor = "#f0e6ff"),
             legend = list(orientation = "h", x = 0, y = -0.2),
             hovermode = "x unified", margin = list(t = 10))
  })
  
  
  ####################################################################
  # 5k. Tab 6 — Business Insights Outputs
  ####################################################################
  
  # Dynamic inventory recommendation paragraph
  output$ui_inventory_insight_text <- renderUI({
    tags$p(style = "font-size:13px;color:#555;",
           paste0("With a lead time of ", input$lead_time_weeks,
                  " weeks and ", input$service_level_pct,
                  "% service level, maintain Safety Stock = ",
                  round(inventory_params()$ss, 1),
                  " and place orders when inventory hits ROP = ",
                  round(inventory_params()$rop, 1), "."))
  })
  
  # Monthly average demand chart — highlights which months are above the mean
  output$plot_seasonal_pattern <- renderPlotly({
    req(culottes_df())
    df <- culottes_df()
    
    # Group by month to find average search interest per month
    df$month_label <- factor(format(df$date, "%b"),
                             levels = c("Jan","Feb","Mar","Apr","May","Jun",
                                        "Jul","Aug","Sep","Oct","Nov","Dec"))
    
    monthly_avg <- df %>%
      group_by(month_label) %>%
      summarise(avg_index = mean(culottes, na.rm = TRUE), .groups = "drop")
    
    overall_mean <- mean(monthly_avg$avg_index)
    
    # Colour bars purple if above overall mean, grey if below
    bar_colours <- ifelse(monthly_avg$avg_index >= overall_mean, "#9b59b6", "#bdc3c7")
    
    plot_ly(monthly_avg, x = ~month_label, y = ~avg_index,
            type = "bar", marker = list(color = bar_colours),
            name = "Monthly Avg") %>%
      add_lines(y = rep(overall_mean, 12),
                name = "Overall Mean",
                line = list(color = "#e74c3c", dash = "dash", width = 2)) %>%
      layout(xaxis = list(title = "Month"),
             yaxis = list(title = "Avg Search Interest"),
             paper_bgcolor = "white", plot_bgcolor = "white",
             legend = list(orientation = "h", x = 0, y = 1.1))
  })
  
} # end server


####################################################################
# Step 6: Launch the Shiny App
####################################################################

shinyApp(ui = ui, server = server)
