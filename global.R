library(shiny)
library(bslib)
library(dplyr)
library(readr)
library(stringr)
library(lubridate)
library(ggplot2)
library(patchwork)
library(scales)
library(ggiraph)
library(sf)
library(shinycssloaders)
library(shinyWidgets)
library(ggrepel) # needed by ggiraph::geom_text_repel_interactive
library(geomtextpath)
library(reactable)
library(htmltools)
library(ggtext)



# UI params
PLOT_TITLE_WRAP <- 65
BASE_FONT_SIZE <- 11
SPINNER_TYPE <- 8
NEG_CLR <- "#991b1b"
POS_CLR <- "#166534"
NEG_CLR_LGT <- monochromeR::generate_palette(NEG_CLR, modification = "go_lighter", 2)[2]
POS_CLR_LGT <- monochromeR::generate_palette(POS_CLR, modification = "go_lighter", 2)[2]
NEG_CLR_LGT2 <- monochromeR::generate_palette(NEG_CLR, modification = "go_lighter", 4)[2]
POS_CLR_LGT2 <- monochromeR::generate_palette(POS_CLR, modification = "go_lighter", 4)[2]

PANEL_TITLE_1 <- "At a glance"
PANEL_TITLE_2 <- "Region/ICB/Trust breakdown"
PANEL_TITLE_3 <- "Select & compare"

# Chart fonts. girafe() draws text in Liberation Sans by default and serves
# that font to the browser itself, so charts keep real (selectable,
# screen-readable) SVG text and nothing is downloaded at startup.
theme_set(theme_minimal())

# The bed icon is a FontAwesome 4 glyph. Register the font file so girafe can
# measure it; www/style.css serves the same file to the browser.
ICON_FONT <- "fontawesome-webfont"
BED_ICON <- "" # fa-bed
if (!ICON_FONT %in% systemfonts::registry_fonts()$family) {
  systemfonts::register_font(ICON_FONT, plain = "www/fonts/fontawesome-webfont.ttf")
}

# ggiraph tooltip
tooltip_css <- "background-color:white;color:black;padding:8px 12px;border-radius:4px;font-family:Inter,sans-serif;font-size:1rem;box-shadow:0 2px 8px rgba(0,0,0,0.15);border:1px solid #e9ecef;"


# Utils
source("utils.R")
# Source modules
source("modules/mod_main.R")
source("modules/mod_glance.R")
source("modules/mod_syscomp.R")
source("modules/mod_about.R")

# Read data. Set AE_IMPACTS_CSV to a local file (e.g. a pipeline run's
# output/ae_impacts.csv) to try the app on data that isn't published.
ae_impacts <- read_csv(
  Sys.getenv(
    "AE_IMPACTS_CSV",
    "https://raw.githubusercontent.com/niklz/excess_impacts_national/refs/heads/main/data/ae_impacts.csv"
  )
) %>%
  filter(!all(tot_ae_adm[period >= max(.$period, na.rm = TRUE) - months(11)] == 0), .by = org)

# long data for time series
ae_impacts_long <- prep_historical_data(ae_impacts)
# Pre-compile the selection lists upfront (Global environment)
geo_choices <- list(
  region  = sort(unique(ae_impacts_long$Group_Name[ae_impacts_long$Level == "region"])),
  cluster = sort(unique(ae_impacts_long$Group_Name[ae_impacts_long$Level == "cluster"])),
  trust   = sort(unique(ae_impacts_long$Group_Name[ae_impacts_long$Level == "trust"]))
)

report_date <- ae_impacts$period %>% max()

region_plot <- readRDS("data/region_plot.RDS")
cluster_shp <- readRDS("data/cluster_shp_simple.RDS")

ae_impacts$period <- as.Date(ae_impacts$period)
available_dates <- sort(unique(ae_impacts$period))
min_date <- min(available_dates, na.rm = TRUE)
max_date <- max(available_dates, na.rm = TRUE)

# Funnel plot control limits. funnel_limits() in utils.R draws them around the
# selected month's national rate, the same rate as the plot's centre line.
FUNNEL_OVERDISPERSION <- 3
FUNNEL_SIGMAS <- 1:4
# ==============================================================================
# AT A GLANCE TABLE DATA
# ==============================================================================

table_data <- local({
  processed_data <- ae_impacts %>%
    filter(period == max(period)) %>%
    select(
      Trust = org,
      # Region = parent_org,
      `Total admissions` = tot_ae_adm,
      `Number of DTA > 4 hours` = dta_gt4,
      `Number of DTA > 12 hours` = dta_gt12,
      `Estimated Delay-Related Deaths` = excess_mort,
      `Estimated excess bed utilisation` = excess_beds,
      `Percent change (Delay-Related Deaths)` = trend_velocity_pct,
      Trend = status_arrow
    ) %>%
    mutate(`Proportion DTA > 4 hours` = (`Number of DTA > 4 hours`/`Total admissions`)) %>%
    mutate(`Estimated deaths per thousand admissions` = case_when(
      (`Estimated Delay-Related Deaths` != 0 & `Total admissions` != 0) ~ 1000*(`Estimated Delay-Related Deaths`/`Total admissions`),
      (`Estimated Delay-Related Deaths` == 0 | `Total admissions` ==0) ~ 0,
      .default = 0)
    )%>%
    # FIX: Round the big volume metrics to whole numbers, but keep precision for the percentage!
    mutate(
      across(
        c(`Total admissions`, `Number of DTA > 4 hours`, `Estimated Delay-Related Deaths`),
        ~ round(.x, 0)
      ),
      across(
      c(`Percent change (Delay-Related Deaths)`, `Proportion DTA > 4 hours`),  ~ round(.x, 3)
    ))
  
  global_rate <- processed_data$`Number of DTA > 4 hours`[processed_data$Trust == "Total"] / pmax(1, processed_data$`Total admissions`[processed_data$Trust == "Total"])
  # global_rate <- processed_data[processed_data$Trust == "Total", ]$`Proportion DTA > 4 hours`
  processed_data$expected_dta <- processed_data$`Total admissions` * global_rate
  processed_data$net_delay <- processed_data$`Number of DTA > 4 hours` - processed_data$expected_dta
  
  
  

  total_row <- processed_data %>% filter(Trust == "Total")
  main_data <- processed_data %>%
    filter(Trust != "Total") %>%
    arrange(desc(`Estimated deaths per thousand admissions`))

  bind_rows(total_row, main_data) 
})
