library(shiny)
library(bslib)
library(reactable)
library(htmltools)
library(dplyr)
library(lubridate)
library(scales)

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
    
    # Custom CSS to transform folder tabs into modern, sleek underline indicators
    tags$style(HTML(
      paste0(
        "
      /* Remove the bulky background and bottom lines from the tab container header */
      .card-header {
        background-color: #ffffff !important;
        border-bottom: none !important; /* Removed horizontal rule to let active indicator float cleanly */
        padding-top: 4px !important;
        padding-bottom: 0px !important;
      }
      .card-header .nav-tabs {
        border-bottom: none !important;
        gap: 16px;
      }
      /* Reset standard tab buttons to be flat/clean */
      .card-header .nav-tabs .nav-link {
        border: none !important;
        border-radius: 0 !important;
        color: #64748b !important;
        font-weight: 600 !important;
        font-size: 15px !important;
        padding: 12px 4px !important;
        transition: color 0.2s ease;
        position: relative;
        background: transparent !important;
      }
      /* Hover states */
      .card-header .nav-tabs .nav-link:hover {
        color: #003087 !important;
      }
      /* Active tab overrides: no card borders, custom bottom highlight line */
      .card-header .nav-tabs .nav-link.active {
        color: #003087 !important;
      }
      .card-header .nav-tabs .nav-link.active::after {
        content: '';
        position: absolute;
        bottom: 0;
        left: 0;
        right: 0;
        height: 3px;
        background-color: #003087;
        border-radius: 3px 3px 0 0;
      }
/* 1. Force the Reactable header to the top */
      .my-sticky-table .rt-thead {
        position: sticky !important;
        top: 0 !important;
        z-index: 9999 !important; 
        background-color: #ffffff !important;
        box-shadow: 0 4px 6px -1px rgba(0, 0, 0, 0.05) !important; 
      }

      /* 2. Target the invisible wrapper of the FIRST row (Total) */
      .my-sticky-table .rt-tbody .rt-tr-group:first-child {
        position: sticky !important;
        /* THIS NUMBER MUST MATCH THE HEIGHT OF YOUR HEADER */
        top: 65px !important; 
        z-index: 9998 !important;
      }
      
      /* 3. Style the actual Total row inside that wrapper */
      .my-sticky-table .rt-tbody .rt-tr-group:first-child .rt-tr {
        background-color: #e2e8f0 !important;
        font-weight: bold !important;
        box-shadow: inset 0 -1px 0 rgba(0,0,0,0.1), inset 0 1px 0 rgba(0,0,0,0.1) !important;
      }

      /* 4. Ensure standard rows alternate colors nicely */
      .my-sticky-table .rt-tbody .rt-tr-group:nth-child(even):not(:first-child) .rt-tr {
         background-color: #f8fafc !important;
      }
    "
      )
    )),
    
    card(
      fill = FALSE,
      style = "background-color: #F4F6F9; box-shadow: none;",
      
      card_body(
        fill = FALSE,
        style = "padding: 0.75rem 1rem;",
        # Snug padding
        
        tags$p(
          style = "margin: 0; font-size: 16px; color: #334155; line-height: 1.5;",
          "This section displays the total monthly acute emergency admissions via type-1 A&E departments per provider for the latest reporting period (",
          tags$strong(format(report_date, "%B %Y")),
          "), alongside an analysis of timely admission performance. It estimates the impact of these delays on the admitted cohort using ",
          tags$strong("Delay-Related Deaths"),
          ", expressed both as a ",
          tags$strong("rate per 1,000 admissions"),
          tags$sup("*"),
          " and as a total monthly count. Additionally, the ",
          tags$strong("3-month trend"),
          tags$sup("†"),
          " of the ",
          tags$strong("Delay-Related Death rate"),
          tags$sup("*"),
          " is modeled using regression on seasonally adjusted data."
        ),
        tags$p(
          style = "margin: 10px 0 0 0; font-size: 16px; color: #334155; line-height: 1.5;",
          "On a second tab, the 3-month admission performance is displayed. Instead of traditional breach counts, we evaluate performance relative to the national benchmark using ",
          tags$strong("Additional Timely Admissions"),
          tags$sup("§"),
          ". This metric calculates the net number of patients admitted within 4 hours compared to what would be expected under average national performance (where positive values indicate additional timely admissions / delays prevented, and negative values indicate excess delays)."
        )
      )
    ),
    
    # ==========================================
    # SINGLE CARD LAYOUT WITH SLEEK HOVER TABS
    card(
      full_screen = TRUE,
      fill = FALSE,
      card_body(
        class = "content-card-body",
        div(
          class = "content-table-scroll",
          withSpinner(
            reactableOutput(ns("overview_table")),
            type = SPINNER_TYPE,
            color = "#003087",
            size = 0.7
          )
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
    # ==========================================================================
    # OVERVIEW TABLE (Reactable Implementation)
    # ==========================================================================
    output$overview_table <- renderReactable({
      req(table_data)
      
      display_df <- select(
        table_data,
        `Trust`,
        `Total admissions`,
        `Proportion DTA > 4 hours`,
        `Estimated Delay-Related Deaths`,
        `Estimated deaths per thousand admissions`,
        `Trend`,
        net_timely
      )
      
      valid_rows <- display_df %>% filter(Trust != "Total")
      max_admissions <- max(valid_rows$`Total admissions`, na.rm = TRUE)
      max_drd_rate <- max(valid_rows$`Estimated deaths per thousand admissions`, na.rm = TRUE)
      
      
      clean_pcts <- valid_rows$`Proportion DTA > 4 hours`
      clean_pcts <- clean_pcts[!is.na(clean_pcts) &
                                 !is.nan(clean_pcts)]
      max_pct <- max(abs(clean_pcts), na.rm = TRUE)
      
      reactable(
        display_df,
        class = "my-sticky-table",
        pagination = FALSE,
        filterable = TRUE,
        highlight = TRUE,
        fullWidth = TRUE,
        
        style = list(
          width = "100%", 
          # maxHeight = "1440px",
          # height = "1440px",
          height = "calc(100vh - 375px)",
          overflowY = "auto", 
          overflowX = "hidden"
        ),
        
        theme = reactableTheme(
          headerStyle = list(
            position = "sticky",
            top = 0,
            zIndex = 99,           # Keeps headers above the scrolling rows
            backgroundColor = "#ffffff", # Prevents text from bleeding through as you scroll
            boxShadow = "inset 0 -1px 0 rgba(0, 0, 0, 0.1)" # Preserves the header's bottom border
          )
        ),
        
        defaultColDef = colDef(
          align = "center",
          filterMethod = JS(
            "function(rows, columnId, filterValue) {
              return rows.filter(function(row) {
                // Always keep the Total row visible
                if (row.values['Trust'] === 'Total') {
                  return true;
                }
                // Perform standard text filtering for all other rows
                const val = row.values[columnId];
                if (val === null || val === undefined) {
                  return false;
                }
                return String(val).toLowerCase().includes(String(filterValue).toLowerCase());
              });
            }"
          )
        ),
        
        rowStyle = function(index) {
          if (display_df$Trust[index] == "Total") {
            return(list(
              fontWeight = "bold",
              background = "#e2e8f0"
            ))
          }
          if (index %% 2 == 0) {
            return(list(background = "#f8fafc"))
          }
          return(list(background = "#ffffff"))
        },
        
        columns = list(
          Trust = colDef(
            name = "Provider",
            align = "left",
            minWidth = 200
          ),
          
          `Total admissions` = colDef(
            name = "Total admissions",
            minWidth = 100,
            cell = reactable_bar_formatter(max_admissions, df = display_df)
          ),
          
          `Proportion DTA > 4 hours` = colDef(
            name = "% Waiting > 4 hrs for admission",
            minWidth = 180,
            headerStyle = list(
              whiteSpace = "normal",
              wordBreak = "normal",
              lineHeight = "1.2",
              paddingBottom = "4px"
            ),
            cell = reactable_divergent_bullet_formatter(
              max_val = max_pct,
              df = display_df,
              value_col = "Proportion DTA > 4 hours"
            )
          ),
          
          `Estimated Delay-Related Deaths` = colDef(show = FALSE),
          
          `Estimated deaths per thousand admissions` = colDef(
            name = "Estimated Delay-Related Deaths: Rate* (Total)",
            minWidth = 160,
            headerStyle = list(
              whiteSpace = "normal",
              wordBreak = "normal",
              lineHeight = "1.2",
              paddingBottom = "4px"
            ),
            cell = reactable_rate_bar_formatter(
              max_val = max_death_rate,
              df = display_df,
              drd_col = "Estimated Delay-Related Deaths",
              bar_color = "#e2e8f0" # Soft grey fill (or customize to match your theme)
            )
          ),
          
          Trend = colDef(
            header = function(value)
              tags$span("Trend", tags$sup("†")),
            minWidth = 100,
            headerStyle = list(
              whiteSpace = "normal",
              wordBreak = "normal",
              lineHeight = "1.2"
            ),
            cell = function(value, index) {
              is_total <- display_df$Trust[index] == "Total"
              
              if (is.na(value)) {
                return("-")
              }
              
              text_color <- case_when(
                grepl("Decline", value) ~ "#166534",
                grepl("Growth|Increase", value) ~ "#991b1b",
                TRUE ~ "#475569"
              )
              tags$span(style = list(
                color = text_color,
                fontWeight = if (is_total)
                  "bold"
                else
                  "normal"
              ),
              value)
            }
          ),
          expected_dta = colDef(show =FALSE),
          net_timely = colDef(
            header = function(value)
              tags$span(
                "Additional timely admissions",
                tags$sup("§"),
                " (vs national performance)"
              ),
            minWidth = 200,
            headerStyle = list(
              whiteSpace = "normal",
              wordBreak = "normal",
              lineHeight = "1.2",
              paddingBottom = "4px"
            ),
            cell = function(value, index) {
              if (display_df$Trust[index] == "Total")
                return("—")
              if (is.na(value))
                return("-")
              
              rounded_val <- round(value)
              sign_char <- if (rounded_val > 0)
                "+"
              else
                ""
              
              # Using accuracy = 1 safely to avoid division-by-zero crashes
              formatted_val <- paste0(sign_char, scales::comma(rounded_val, accuracy = 1))
              
              color <- if (rounded_val > 0)
                POS_CLR_LGT2
              else if (rounded_val < 0)
                NEG_CLR_LGT2
              else
                "#64748b"
              
              div(style = list(color = color, fontWeight = "bold"),
                  formatted_val)
            }
          )
        )
      )
      
    })
    
  })
}