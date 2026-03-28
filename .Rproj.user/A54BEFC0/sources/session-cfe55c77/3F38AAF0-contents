# =============================================================================
# app.R
# Unified Market Builder & Risk Dashboard — Shiny Application
# Four tabs: Market Builder | QA Checks | Risk Monitor | Export
# =============================================================================

library(shiny)
library(bslib)
library(tidyverse)
library(DT)
library(plotly)
library(scales)
library(lubridate)

# --- Source pipeline functions -----------------------------------------------
root <- "C:/Users/eogha/OneDrive/Desktop/unified-market-builder"
source(file.path(root, "R/prob_to_odds.R"))
source(file.path(root, "R/apply_margin.R"))
source(file.path(root, "R/generate_markets.R"))
source(file.path(root, "R/quality_gate_checks.R"))
source(file.path(root, "R/exposure_metrics.R"))
source(file.path(root, "R/export_csv.R"))

# --- Load data ---------------------------------------------------------------
fixtures      <- read_csv(file.path(root, "data/raw/fixtures.csv"),      show_col_types = FALSE)
probabilities <- read_csv(file.path(root, "data/raw/probabilities.csv"), show_col_types = FALSE)

# =============================================================================
# UI
# =============================================================================

ui <- page_navbar(
  title = "Unified Market Builder & Risk Dashboard",
  theme = bs_theme(bootswatch = "flatly", primary = "#2C3E50"),
  
  # --- Tab 1: Market Builder -------------------------------------------------
  nav_panel("Market Builder",
            layout_sidebar(
              sidebar = sidebar(
                title = "Configuration",
                width = 280,
                
                selectInput("brands", "Brands to include",
                            choices  = c("Betfair", "Paddy Power", "Sky Bet"),
                            selected = c("Betfair", "Paddy Power", "Sky Bet"),
                            multiple = TRUE
                ),
                
                sliderInput("margin_betfair",     "Betfair margin",     0.01, 0.20, 0.05, 0.01, post = "%"),
                sliderInput("margin_paddypower",  "Paddy Power margin", 0.01, 0.20, 0.06, 0.01, post = "%"),
                sliderInput("margin_skybet",      "Sky Bet margin",     0.01, 0.20, 0.07, 0.01, post = "%"),
                
                checkboxGroupInput("leagues", "Leagues",
                                   choices  = c("Premier League", "La Liga", 
                                                "Bundesliga", "Ligue 1", "Serie A"),
                                   selected = c("Premier League", "La Liga", 
                                                "Bundesliga", "Ligue 1", "Serie A")
                ),
                actionButton("run_pipeline", "Generate Markets",
                             class = "btn-primary w-100",
                             icon  = icon("play")
                ),
                
                hr(),
                helpText("Margins are configurable per brand. In production these would 
                  be pulled from a central config store.")
              ),
              
              # Main panel
              layout_columns(
                col_widths = c(4, 4, 4),
                
                value_box(
                  title = "Markets Generated",
                  value = textOutput("n_markets"),
                  showcase = icon("table"),
                  theme = "primary"
                ),
                value_box(
                  title = "Fixtures Loaded",
                  value = textOutput("n_fixtures"),
                  showcase = icon("futbol"),
                  theme = "secondary"
                ),
                value_box(
                  title = "Brands",
                  value = textOutput("n_brands"),
                  showcase = icon("building"),
                  theme = "info"
                )
              ),
              
              br(),
              
              DTOutput("markets_table")
            )
  ),
  
  # --- Tab 2: QA Checks ------------------------------------------------------
  nav_panel("QA Checks",
            layout_columns(
              col_widths = c(5, 7),
              
              card(
                card_header("QA Flag Summary"),
                plotlyOutput("qa_bar_chart", height = "300px"),
                hr(),
                tableOutput("qa_summary_table")
              ),
              
              card(
                card_header("Flagged Markets — Trader Review Required"),
                DTOutput("qa_flagged_table")
              )
            )
  ),
  
  # --- Tab 3: Risk Monitor ---------------------------------------------------
  nav_panel("Risk Monitor",
            layout_columns(
              col_widths = c(6, 6),
              
              card(
                card_header("Top 15 Highest Liability Selections"),
                plotlyOutput("liability_bar", height = "420px")
              ),
              
              card(
                card_header("Liability Heatmap — Fixture × Market Type"),
                plotlyOutput("liability_heatmap", height = "420px")
              )
            ),
            
            br(),
            
            card(
              card_header("Full Risk Table"),
              DTOutput("risk_table")
            )
  ),
  
  # --- Tab 4: Export ---------------------------------------------------------
  nav_panel("Export",
            card(
              card_header("Export Markets to CSV"),
              p("Downloads the full pipeline output in the agreed schema. 
         In production this step would push directly to each brand's trading API."),
              br(),
              layout_columns(
                col_widths = c(3, 9),
                downloadButton("download_csv", "Download CSV", class = "btn-success btn-lg"),
                verbatimTextOutput("export_preview")
              )
            )
  )
)

# =============================================================================
# SERVER
# =============================================================================

server <- function(input, output, session) {
  
  # --- Reactive: run pipeline when button clicked ----------------------------
  pipeline_data <- eventReactive(input$run_pipeline, {
    
    req(input$brands, input$leagues)
    
    margins <- c(
      "Betfair"     = input$margin_betfair,
      "Paddy Power" = input$margin_paddypower,
      "Sky Bet"     = input$margin_skybet
    )
    
    fix_filtered <- fixtures %>%
      filter(brand %in% input$brands, league %in% input$leagues)
    
    markets_raw   <- generate_markets(fix_filtered, probabilities, margins)
    markets_qa    <- quality_gate_checks(markets_raw)
    markets_final <- exposure_metrics(markets_qa, simulate = TRUE)
    markets_final <- markets_final %>%
      mutate(implied_prob = round(1 / final_odds, 4))
    
    markets_final
    
  }, ignoreNULL = FALSE)  # run once on load with defaults
  
  # --- Value boxes -----------------------------------------------------------
  output$n_markets  <- renderText({ nrow(pipeline_data()) })
  output$n_fixtures <- renderText({ n_distinct(pipeline_data()$fixture_id) })
  output$n_brands   <- renderText({ n_distinct(pipeline_data()$brand) })
  
  # --- Tab 1: Markets table --------------------------------------------------
  output$markets_table <- renderDT({
    pipeline_data() %>%
      select(brand, fixture_label, league, market_type, selection,
             true_prob, fair_odds, final_odds, qa_flag) %>%
      datatable(
        filter   = "top",
        rownames = FALSE,
        options  = list(pageLength = 15, scrollX = TRUE)
      ) %>%
      formatStyle("qa_flag",
                  backgroundColor = styleEqual(
                    c("OK", "WARN", "FAIL"),
                    c("#d4edda", "#fff3cd", "#f8d7da")
                  )
      ) %>%
      formatRound(c("true_prob","fair_odds","final_odds"), 2)
  })
  
  # --- Tab 2: QA charts ------------------------------------------------------
  output$qa_bar_chart <- renderPlotly({
    df <- pipeline_data() %>%
      count(market_type, qa_flag) %>%
      mutate(qa_flag = factor(qa_flag, levels = c("FAIL","WARN","OK")))
    
    colours <- c("OK" = "#28a745", "WARN" = "#ffc107", "FAIL" = "#dc3545")
    
    plot_ly(df, x = ~market_type, y = ~n, color = ~qa_flag,
            colors = colours, type = "bar") %>%
      layout(
        barmode = "stack",
        xaxis   = list(title = "Market Type"),
        yaxis   = list(title = "Count"),
        legend  = list(title = list(text = "QA Flag"))
      )
  })
  
  output$qa_summary_table <- renderTable({
    pipeline_data() %>%
      count(qa_flag) %>%
      mutate(pct = paste0(round(n / sum(n) * 100, 1), "%")) %>%
      rename(Flag = qa_flag, Count = n, `% of Total` = pct)
  })
  
  output$qa_flagged_table <- renderDT({
    pipeline_data() %>%
      filter(qa_flag != "OK") %>%
      select(fixture_label, brand, market_type, selection,
             final_odds, qa_flag, qa_note) %>%
      datatable(rownames = FALSE, options = list(pageLength = 10)) %>%
      formatStyle("qa_flag",
                  backgroundColor = styleEqual(
                    c("WARN","FAIL"),
                    c("#fff3cd","#f8d7da")
                  )
      )
  })
  
  # --- Tab 3: Risk charts ----------------------------------------------------
  output$liability_bar <- renderPlotly({
    df <- pipeline_data() %>%
      arrange(desc(liability)) %>%
      head(15) %>%
      mutate(
        label      = paste(fixture_label, selection, sep = " — "),
        rag_colour = case_when(
          rag_status == "RED"   ~ "#dc3545",
          rag_status == "AMBER" ~ "#fd7e14",
          TRUE                  ~ "#28a745"
        )
      )
    
    plot_ly(df,
            x           = ~liability,
            y           = ~reorder(label, liability),
            type        = "bar",
            orientation = "h",
            marker      = list(color = ~rag_colour)
    ) %>%
      layout(
        xaxis = list(title = "Liability (£)"),
        yaxis = list(title = ""),
        margin = list(l = 250)
      )
  })
  
  output$liability_heatmap <- renderPlotly({
    df <- pipeline_data() %>%
      group_by(fixture_label, market_type) %>%
      summarise(total_liability = sum(liability), .groups = "drop")
    
    plot_ly(df,
            x    = ~market_type,
            y    = ~fixture_label,
            z    = ~total_liability,
            type = "heatmap",
            colorscale = list(
              c(0,   "rgb(40,167,69)"),
              c(0.5, "rgb(255,193,7)"),
              c(1,   "rgb(220,53,69)")
            )
    ) %>%
      layout(
        xaxis  = list(title = "Market Type"),
        yaxis  = list(title = ""),
        margin = list(l = 200)
      )
  })
  
  output$risk_table <- renderDT({
    pipeline_data() %>%
      select(brand, fixture_label, market_type, selection,
             final_odds, simulated_stake, liability, rag_status) %>%
      arrange(desc(liability)) %>%
      datatable(rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE)) %>%
      formatStyle("rag_status",
                  backgroundColor = styleEqual(
                    c("RED","AMBER","GREEN"),
                    c("#f8d7da","#fff3cd","#d4edda")
                  )
      ) %>%
      formatCurrency(c("simulated_stake","liability"), currency = "€", digits = 0)
  })
  
  # --- Tab 4: Export ---------------------------------------------------------
  output$download_csv <- downloadHandler(
    filename = function() {
      paste0("market_export_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
    },
    content = function(file) {
      pipeline_data() %>%
        select(brand, fixture_id, fixture_label, league, kick_off_utc,
               market_type, selection, true_prob, fair_odds, margin_applied,
               final_odds, implied_prob, qa_flag, qa_note,
               simulated_stake, liability, rag_status, generated_at) %>%
        write_csv(file)
    }
  )
  
  output$export_preview <- renderPrint({
    df <- pipeline_data()
    cat(sprintf("Rows ready to export: %d\n", nrow(df)))
    cat(sprintf("Fixtures: %d | Brands: %d | Markets: 3 per fixture\n",
                n_distinct(df$fixture_id), n_distinct(df$brand)))
    cat(sprintf("QA flags: %d OK | %d WARN | %d FAIL\n",
                sum(df$qa_flag == "OK"),
                sum(df$qa_flag == "WARN"),
                sum(df$qa_flag == "FAIL", na.rm = TRUE)
    ))
    cat(sprintf("Total liability: £%s\n",
                comma(sum(df$liability))))
    cat(sprintf("Generated at: %s\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
  })
}

# =============================================================================
# RUN
# =============================================================================
shinyApp(ui = ui, server = server)

