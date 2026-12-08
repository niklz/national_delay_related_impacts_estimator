# ==========================================
# UI FUNCTION
# ==========================================
glanceUI <- function(id,
                     min_date,
                     max_date,
                     SPINNER_TYPE,
                     title) {
  ns <- NS(id)
  
  nav_panel(
    title = title,
    icon = icon("table"),
    
    # Custom CSS for sticky headers and layout adapters
    tags$style(
      HTML(
        "
        /* Keep only the styling for the header stickiness fallback */
        .my-sticky-table .rt-thead {
          position: sticky !important;
          top: 0 !important;
          z-index: 10 !important;
          background-color: #ffffff !important;
          box-shadow: 0 2px 2px -1px rgba(0, 0, 0, 0.1) !important;
        }

        /* Bridge the shinycssloaders wrapper container with bslib's flexbox engine */
        .shiny-spinner-output-container {
          height: 100% !important;
          flex-grow: 1 !important;
        }

        /* Standard card header styling */
        .card-header { background-color: #ffffff !important; border-bottom: none !important; padding-top: 4px !important; padding-bottom: 0px !important; }
        .card-header .nav-tabs { border-bottom: none !important; gap: 16px; }
        .card-header .nav-tabs .nav-link { border: none !important; border-radius: 0 !important; color: #64748b !important; font-weight: 600 !important; font-size: 15px !important; padding: 12px 4px !important; transition: color 0.2s ease; position: relative; background: transparent !important; }
        .card-header .nav-tabs .nav-link:hover { color: #003087 !important; }
        .card-header .nav-tabs .nav-link.active { color: #003087 !important; }
        .card-header .nav-tabs .nav-link.active::after { content: ''; position: absolute; bottom: 0; left: 0; right: 0; height: 3px; background-color: #003087; border-radius: 3px 3px 0 0; }
        
        /* Make the reactable footer sticky at the bottom */
        .my-sticky-table .rt-tfoot {
          position: sticky !important;
          bottom: 0 !important;
          z-index: 10 !important;
          background-color: #e2e8f0 !important;
          box-shadow: 0 -2px 4px -1px rgba(0, 0, 0, 0.1) !important;
        }
        
        /* Add a clean border to separate it from scrolling data */
        .my-sticky-table .rt-tfoot .rt-td {
          border-top: 2px solid #cbd5e1 !important;
        }
        /* ==============================================================================
           REACTABLE HEADER & FILTER COMPRESSION
           ============================================================================== */
        
        /* 1. Restore Central Vertical & Horizontal Justification */
        .my-sticky-table .rt-th-inner {
          display: flex !important;
          flex-direction: column !important;
          justify-content: center !important; 
          align-items: center !important;
          text-align: center !important;
          height: 100% !important;
        }

        /* Keep the Provider column left-aligned to match the data */
        .my-sticky-table .rt-th:nth-child(1) .rt-th-inner {
          align-items: flex-start !important;
          text-align: left !important;
        }

        /* 2. Aggressively Compress the Filter Input Boxes (The 'Extra Row') */
        .my-sticky-table .rt-search {
          margin-top: 4px !important;
          margin-bottom: 0px !important;
          width: 90% !important;
        }
        
        .my-sticky-table .rt-search input {
          height: 22px !important; 
          padding: 2px 6px !important;
          font-size: 11px !important;
          border-radius: 3px !important;
        }

        /* 3. Tighten padding across all top-level and grouped headers */
        .my-sticky-table .rt-thead .rt-th, 
        .my-sticky-table .rt-thead .rt-th-group {
          padding-top: 4px !important;
          padding-bottom: 4px !important;
          line-height: 1.1 !important;
          vertical-align: middle !important;
          border-bottom: 1px solid #cbd5e1 !important;
        }
        
        "
      )
    ),
    
    # 1. Description Card (fill = FALSE: it occupies only its natural height)
    card(
      fill = FALSE,
      style = "background-color: #F4F6F9; box-shadow: none;",
      card_body(
        fill = FALSE,
        style = "padding: 0.75rem 1rem;",
        
        
        tags$div(
          style = "margin: 0; font-size: 16px; color: #334155; line-height: 1.2;",
          tags$p(
            "Type 1 A&E admissions and delays (measured from the Decision to Admit to the ultimate admission), from NHS England data. Estimated clinical impacts of these delays, specifically delay-related deaths (30-day mortality risk) and excess bed utilisation associated with delays exceeding 4 hours, are also displayed, based on research published in the Emergency Medicine Journal (BMJ).",
            "See the 'About' tab for more information on the paper and source data."
          ),
          tags$div(
            style = "margin-top: 8px; line-height: 1.3;",
            # Describes the trend rule in excess_impacts_national's classify_trends()
            tags$sup("†"), "The trend of delay-related deaths per 1,000 admissions, last 12 months, seasonally adjusted. ▲/▼: a steady rise or fall of at least 1 per 1,000 a year, beyond the usual range of earlier years; ■: no such change."
          ),
          tags$div(
            style = "margin-top: 4px; line-height: 1.3;",
            tags$sup("*"), "Excess bed utilisation is the average number of acute beds utilised at any time as a result of A&E admission delays (e.g., a value of 50 means an average of 50 acute beds were occupied over the last month that wouldn't have been needed without delays)."
          )
        )
      )
    ),
    
    # 2. Main Card containing the table (fill = TRUE: stretches to grab remaining space)
    card(
      card_header(tags$span(
        style = "margin: 0; font-size: 18px; color: #334155; line-height: 1.5;",
        str_c("For the latest month: ", format(report_date, "%B %Y"))
        )
        
      ),
      full_screen = TRUE,
      fill = TRUE,
      card_body(
        fill = TRUE,
        class = "pt-5",
        padding = "1.25rem", # restored framing padding for a sleek look!
        withSpinner(
          reactableOutput(ns("overview_table"), height = "100%"), 
          type = SPINNER_TYPE,
          color = "#003087",
          size = 0.7
        )
      )
    )
  )
}

# ==========================================
# SERVER FUNCTION
# ==========================================
glanceServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    output$overview_table <- renderReactable({
      req(table_data)
      
      
      display_df <- select(
        table_data,
        `Trust`,
        `Total admissions`,
        `Proportion DTA > 4 hours`,
        `Number of DTA > 4 hours`,
        `Number of DTA > 12 hours`,
        net_delay,
        `Estimated Delay-Related Deaths`,
        `Estimated deaths per thousand admissions`,
        `Trend`,
        `Estimated excess bed utilisation`
      )
      
      # 1. Separate the data and find the Total row index
      valid_rows <- display_df %>% filter(Trust != "Total")
      total_idx <- which(display_df$Trust == "Total")[1]
      
      max_admissions <- max(valid_rows$`Total admissions`, na.rm = TRUE)
      max_dtagt4 <- max(valid_rows$`Number of DTA > 4 hours`, na.rm = TRUE)
      max_dtagt12 <- max(valid_rows$`Number of DTA > 12 hours`, na.rm = TRUE)
      max_drd_rate <- max(valid_rows$`Estimated deaths per thousand admissions`, na.rm = TRUE)
      max_beds <- max(valid_rows$`Estimated excess bed utilisation`, na.rm = TRUE)
      
      clean_pcts <- valid_rows$`Proportion DTA > 4 hours`
      clean_pcts <- clean_pcts[!is.na(clean_pcts) & !is.nan(clean_pcts)]
      max_pct <- max(abs(clean_pcts), na.rm = TRUE)
      
      # 2. Render reactable using ONLY valid_rows
      reactable(
        valid_rows,
        class = "my-sticky-table",
        pagination = FALSE,
        filterable = TRUE,
        highlight = TRUE,
        fullWidth = TRUE,
        height = "100%",
        
  
        
        theme = reactableTheme(
          headerStyle = list(
            paddingTop = "4px",
            paddingBottom = "4px",
            fontSize = "13px",
            lineHeight = "1.2"
          )
        ),
        
        defaultColDef = colDef(
          align = "center"
        ),
        
        rowStyle = function(index) {
          if (index %% 2 == 0) return(list(background = "#f8fafc"))
          return(list(background = "#ffffff"))
        },
        
        columns = list(
          Trust = colDef(
            name = "Trust",
            align = "left",
            minWidth = 200,
            footer = tags$strong("Total")
          ),
          
          `Total admissions` = colDef(
            header = 
              tags$span(
                "Total admissions ",
                # Secondary Subtitle Line (Bracketed Context)
                tags$span(
                  style = list(
                    color = "#991b1b", # Outer parentheses match the main text color
                    whiteSpace = "nowrap" # Prevents brackets from breaking onto separate lines
                  ),
                  "(",
                  tags$span(
                    style = list(
                      fontStyle = "italic" # Only the text inside is italicized
                    ),
                    "delayed over 4 hours"
                  ),
                  ")"
                )
              ),
            
            
            minWidth = 150, # Widened slightly to accommodate the bracketed string
            cell = reactable_bar_formatter(
              max_val = max_admissions, 
              df = valid_rows, 
              # delayed_col = "Number of DTA > 4 hours"
            ),
            footer = function() {
              fmt <- reactable_bar_formatter(
                max_val = max_admissions, 
                df = display_df, 
                delayed_col = "Number of DTA > 4 hours"
              )
              fmt(display_df$`Total admissions`[total_idx], total_idx)
            }
          ),
          
          `Proportion DTA > 4 hours` = colDef(
            name = "Proportion of admissions delayed over 4 hours",
            minWidth = 180,
            headerStyle = list(whiteSpace = "normal", wordBreak = "normal", lineHeight = "1.2", paddingBottom = "4px"),
            cell = reactable_divergent_bullet_formatter(
              max_val = max_pct,
              df = valid_rows,
              benchmark_df = display_df,
              value_col = "Proportion DTA > 4 hours"
            ),
            footer = function() {
              fmt <- reactable_divergent_bullet_formatter(
                max_val = max_pct, 
                df = display_df, 
                benchmark_df = display_df, 
                value_col = "Proportion DTA > 4 hours"
              )
              fmt(display_df$`Proportion DTA > 4 hours`[total_idx], total_idx)
            }
          ),
          
          
          `Estimated Delay-Related Deaths` = colDef(show = FALSE),
          `Number of DTA > 4 hours` = colDef(show = FALSE),
          `Number of DTA > 12 hours` = colDef(show = FALSE),
          
          `Estimated deaths per thousand admissions` = colDef(
            header = tags$span(#style = list(color = "#000000"),
              "Estimated delay-related deaths per 1,000 admissions ",
              # Secondary Subtitle Line (Bracketed Context)
              tags$span(
                style = list(
                  color = "#0D2C4B" # Outer parentheses match the main text color
                  # whiteSpace = "nowrap" # Prevents brackets from breaking onto separate lines
                ),
                "(",
                tags$span(
                  style = list(
                    fontStyle = "italic" # Only the text inside is italicized
                  ),
                  "estimated total deaths"
                ),
                ")"
              )
            ),
            
            
            minWidth = 160,
            headerStyle = list(whiteSpace = "normal", wordBreak = "normal", lineHeight = "1.2", paddingBottom = "4px"),
            cell = reactable_rate_gradient_bar_formatter(
              max_val = max_drd_rate,
              df = valid_rows,
              drd_col = "Estimated Delay-Related Deaths"
            ),
            footer = function() {
              fmt <- reactable_rate_gradient_bar_formatter(max_val = max_drd_rate, df = display_df, drd_col = "Estimated Delay-Related Deaths")
              fmt(display_df$`Estimated deaths per thousand admissions`[total_idx], total_idx)
            }
          ),
          
          Trend = colDef(
            header = function(value) tags$span("Trend", tags$sup("†")),
            # Dropdown of the trend labels instead of a free-text filter
            filterInput = function(values, name) {
              trend_order <- c("Growth", "Decline", "Stable", "High Volatility", "Insufficient Data", "Low Baseline")
              present <- unique(na.omit(values))
              present <- present[order(match(sub("^\\S+\\s+", "", present), trend_order))]
              # Colour each option, and the box itself, as the table colours the label
              tags$select(
                onchange = sprintf(
                  "this.style.color = this.options[this.selectedIndex].style.color;
                   Reactable.setFilter('%s', '%s', event.target.value || undefined)",
                  session$ns("overview_table"), name
                ),
                "aria-label" = "Filter Trend",
                class = "rt-filter", # same look as the other filter boxes
                style = paste0("width: 100%; color: ", trend_colour(""), ";"),
                tags$option(value = "", style = paste0("color: ", trend_colour(""), ";"), "All"),
                lapply(present, function(v) tags$option(style = paste0("color: ", trend_colour(v), ";"), v))
              )
            },
            filterMethod = JS("function(rows, columnId, filterValue) {
              return rows.filter(function(row) { return row.values[columnId] === filterValue })
            }"),
            minWidth = 100,
            headerStyle = list(whiteSpace = "normal", wordBreak = "normal", lineHeight = "1.2"),
            cell = function(value, index) {
              if (is.na(value)) return("-")
              tags$span(style = list(color = trend_colour(value), fontWeight = "normal"), value)
            },
            footer = function() {
              value <- display_df$Trend[total_idx]
              if (is.na(value)) return("-")
              tags$span(style = list(color = trend_colour(value), fontWeight = "bold"), value)
            }
          ),
          
          `Estimated excess bed utilisation` = colDef(
            header = tags$span("Estimated excess bed utilisation", tags$sup("*")),
            minWidth = 160,
            headerStyle = list(whiteSpace = "normal", wordBreak = "normal", lineHeight = "1.2", paddingBottom = "4px"),
            cell = reactable_gradient_bar_formatter(
              max_val = max_beds,
              df = valid_rows,
              column_name = "Estimated excess bed utilisation"
            ),
            footer = function() {
              tags$strong(round(display_df$`Estimated excess bed utilisation`[total_idx]))
            }
          ),
          expected_dta = colDef(show = FALSE),
          
          net_delay = colDef(
            show = FALSE,
            header = function(value) tags$span("Additional delayed admissions", tags$sup("§"), " (vs national performance)"),
            minWidth = 200,
            headerStyle = list(whiteSpace = "normal", wordBreak = "normal", lineHeight = "1.2", paddingBottom = "4px"),
            cell = function(value, index) {
              if (is.na(value)) return("-")
              
              rounded_val <- round(value)
              sign_char <- if (rounded_val > 0) "+" else ""
              formatted_val <- paste0(sign_char, scales::comma(rounded_val, accuracy = 1))
              
              color <- if (rounded_val > 0) NEG_CLR_LGT2 else if (rounded_val < 0) POS_CLR_LGT2 else "#64748b"
              div(style = list(color = color, fontWeight = "bold"), formatted_val)
            },
            footer = "—"
          )
        )
      )
    }) %>%
      # Same table for every visitor while this process runs (the data is read
      # once at startup), so build it once and reuse it: about 2.8 s a visitor.
      bindCache(report_date, session$ns("overview_table"))
  })
}
