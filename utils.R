library(ggplot2)
library(dplyr)
library(stringr)
library(purrr)
library(ggiraph)
library(ggrepel)
library(patchwork)


# ==========================================
# HELPERS
# ==========================================
# ------------------------------------------
# RATE WORDING
# One wording for the delay-related death rate on every panel:
#   "Delay-related death rate: 4.8 per 1,000 admissions (1 in 210)"
# 1 decimal place; "1 in N" only for a positive rate, never for a difference
# between two rates. Rates passed in are deaths per admission.
# ------------------------------------------

# "4.8", or "+1.2" / "-0.3" when signed
fmt_per_k <- function(rate, signed = FALSE, accuracy = 0.1) {
  scales::number(
    1000 * rate,
    accuracy = accuracy, big.mark = ",",
    style_positive = if (signed) "plus" else "none"
  )
}

# "1 in 210": to the nearest 10 from 100 up; NA unless the rate is positive
fmt_one_in <- function(rate) {
  n <- suppressWarnings(1 / rate)
  n <- ifelse(n >= 100, round(n, -1), round(n))
  ifelse(!is.na(rate) & rate > 0, paste0("1 in ", scales::comma(n, accuracy = 1)), NA_character_)
}

# Estimated deaths: 1 decimal place under 10, so a small trust's 0.4 does not
# show as 0; whole numbers above
fmt_deaths <- function(x) {
  ifelse(
    is.na(x), "-",
    ifelse(abs(x) < 9.95, scales::number(x, accuracy = 0.1), scales::comma(x, accuracy = 1))
  )
}

# Colour-scale labels: "5 (1 in 200)"; the legend title carries the unit
legend_rate_labeller <- function(rate) {
  per_k <- scales::number(1000 * rate, accuracy = 0.1, drop0trailing = TRUE)
  one_in <- fmt_one_in(rate)
  ifelse(is.na(one_in), per_k, paste0(per_k, "\n(", one_in, ")"))
}

LEGEND_RATE_TITLE <- "Delay-related deaths per 1,000 admissions"

# Hover tooltips share one layout: bold name, grey date, then one line per
# figure with its value in bold. ggiraph renders tooltips as HTML.
tooltip_header <- function(name, period) {
  paste0(
    "<b>", htmltools::htmlEscape(name), "</b><br>",
    "<span style='color:#64748b;'>", format(period, "%B %Y"), "</span>"
  )
}

tooltip_line <- function(label, value, after = "") {
  paste0("<br>", label, ": <b>", value, "</b>", after)
}

tooltip_rate_line <- function(rate) {
  one_in <- fmt_one_in(rate)
  tooltip_line(
    "Delay-related death rate",
    paste0(fmt_per_k(rate), " per 1,000 admissions"),
    ifelse(is.na(one_in), "", paste0(" (", one_in, ")"))
  )
}

# The standard tooltip for a place and month
rate_tooltip <- function(name, period, deaths, admissions) {
  paste0(
    tooltip_header(name, period),
    tooltip_rate_line(deaths / admissions),
    tooltip_line("Estimated delay-related deaths", fmt_deaths(deaths)),
    tooltip_line("Type 1 admissions", scales::comma(admissions, accuracy = 1))
  )
}

round_denom <- function(val, round = 25) {
  if (is.na(val) || val == 0) {
    return("0")
  }
  denom <- 1 / val
  rounded_denom <- round(denom / round) * round
  return(rounded_denom)
}


auto_map_breaks <- function(max_groups = 5) {
  function(limits) {
    # Auto-detect if raw values are small decimals (e.g., 0.0012 instead of 1.2)
    is_decimal <- max(limits, na.rm = TRUE) < 1
    mult <- if (is_decimal) 1000 else 1
    
    lims <- limits * mult
    span <- diff(lims)
    
    # Minimum step size to stay under max_groups
    min_step <- span / max_groups
    
    # Candidate steps on per-thousand scale (halves & integers)
    candidate_steps <- c(0.5, 1, 2, 2.5, 5, 10, 20, 50)
    valid_steps <- candidate_steps[candidate_steps >= min_step]
    step <- if (length(valid_steps) > 0) min(valid_steps) else ceiling(min_step)
    
    # Snap OUTWARD so data is 100% enclosed (e.g., 0 to 10)
    start_val <- floor(lims[1] / step) * step
    end_val   <- ceiling(lims[2] / step) * step
    
    brks <- seq(start_val, end_val, by = step)
    
    # Return breaks in raw ggplot units
    return(brks / mult)
  }
}

# ==========================================
# PLOT FUNCTIONS
# ==========================================

time_series_plot <- function(data, plot_region, base = 11, wrap = 40) {
  
  # Fast Vectorized Pipeline
  plot_data <- data %>%
    filter(parent_org != "Total") %>%
    mutate(
      parent_org = str_wrap(
        str_to_title(str_trim(str_remove_all(parent_org, "NHS England"))),
        width = 15
      )
    ) %>%
    summarise(
      across(c(excess_mort, tot_ae_adm), sum),
      .by = c(period, parent_org)
    ) %>%
    mutate(
      rate = excess_mort / tot_ae_adm,
      denom = ifelse(is.na(rate) | rate == 0, 0, round((1 / rate) / 10) * 10),
      precise_denom = round(1 / rate),
      tooltip_text = rate_tooltip(str_replace_all(parent_org, "\n", " "), period, excess_mort, tot_ae_adm)
    )
  
  label_data <- plot_data %>% filter(period == max(period))
  
  # Establish date boundaries and overall span
  min_date <- min(plot_data$period, na.rm = TRUE)
  max_date <- max(plot_data$period, na.rm = TRUE)
  date_range_days <- as.numeric(max_date - min_date)
  
  # FIX 1: Dynamic Date Breaks & Label Formatter based on data span
  if (date_range_days <= 370) {
    # 1 year or less: Show every month
    x_breaks <- seq(from = min_date, to = max_date, by = "1 month")
    x_labels_fn <- function(x) ifelse(lubridate::month(x) == 1, format(x, "%b\n%Y"), format(x, "%b"))
  } else if (date_range_days <= 3 * 365) {
    # 1 to 3 years: Show every 3 months (quarterly)
    x_breaks <- seq(from = min_date, to = max_date, by = "3 months")
    x_labels_fn <- function(x) format(x, "%b\n%Y")
  } else if (date_range_days <= 5 * 365) {
    # 3 to 5 years: Show every 6 months
    x_breaks <- seq(from = min_date, to = max_date, by = "6 months")
    x_labels_fn <- function(x) format(x, "%b\n%Y")
  } else {
    # Over 5 years: Show every year
    x_breaks <- seq(from = min_date, to = max_date, by = "1 year")
    x_labels_fn <- function(x) format(x, "%Y")
  }
  
  # Pre-calculate horizontal breaks
  y_vals <- plot_data$rate * 1000
  y_breaks <- pretty(y_vals, n = 5)
  grid_y_df <- data.frame(y = y_breaks)
  
  # FIX 2: Establish label anchor limits PROPORTIONALLY to the date range
  right_expand <- 0.25 # Matches the x-axis expansion on the right (25% of total width)
  label_x_anchor <- max_date + lubridate::days(max(1, round(date_range_days * 0.01)))
  label_x_max    <- max_date + lubridate::days(max(2, round(date_range_days * (right_expand - 0.01))))
  
  ts_plot <- ggplot(
    plot_data,
    aes(x = period, y = rate * 1000, col = parent_org, group = parent_org, data_id = parent_org)
  ) +
    
    # CUSTOM BOUNDED HORIZONTAL GRID LINES
    geom_segment(
      data = grid_y_df,
      aes(x = min_date, xend = max_date, y = y, yend = y),
      color = "grey91",
      linewidth = 0.5,
      inherit.aes = FALSE
    ) +
    
    # FIX 3: CUSTOM VERTICAL GRID LINES (Only drawn at visible breaks now!)
    geom_segment(
      data = data.frame(x = x_breaks), 
      aes(x = x, xend = x, y = -Inf, yend = Inf),
      color = "#ced4da",
      linewidth = 0.5,
      inherit.aes = FALSE
    ) +
    
    # Line and Point Layers
    geom_line(linewidth = 2.5, col = "white") +
    geom_line_interactive(linewidth = 1.2) +
    geom_point_interactive(aes(tooltip = tooltip_text), size = 2.5, hover_nearest = TRUE) +
    
    # INTERACTIVE REPEL LABELS (Limits scale fluidly with range now!)
    geom_text_repel_interactive(
      data = label_data,
      aes(
        x = period,
        y = rate * 1000,
        color = parent_org, 
        data_id = parent_org, 
        label = str_wrap(parent_org, 15)
      ),
      fontface = "bold",
      size = base * 0.85 / 2.83464,
      direction = "y",                      
      hjust = 0,                            
      xlim = c(label_x_anchor, label_x_max), 
      force = 3,
      force_pull = 0.2,
      max.overlaps = Inf,                   
      lineheight = 0.9,
      segment.size = 0.5,
      segment.alpha = 0.5,
      segment.linetype = "dotted",
      box.padding = 0.5,
      point.padding = 0.3
    ) +
    
    # Applied Dynamic Breaks and Labels
    scale_x_date(
      breaks = x_breaks,    
      expand = expansion(mult = c(0.02, right_expand)),  
      labels = x_labels_fn
    ) +
    scale_y_continuous(
      breaks = y_breaks,                    
      labels = \(x) str_c(x)
    ) +
    scale_color_manual(values = c(
      "#A82203FF",
      "#208CC0FF",
      "#F1AF3AFF",
      "#946795",
      "#637B31FF",
      "#003967FF",
      "#e66c25"
    )) +
    coord_cartesian(clip = "off") + 
    labs(title = str_wrap("Region-level delay-related deaths per 1,000 admissions", wrap), x = NULL, y = NULL) +
    
    theme_minimal(base_size = base) +
    theme(
      legend.position = "none",
      plot.title = element_text(hjust = 0.5, vjust = 5),
      plot.margin = margin(8, 5, 5, 5), 
      
      # Suppress built-in grids
      panel.grid.major.x = element_blank(),
      panel.grid.minor.x = element_blank(),
      panel.grid.major.y = element_blank(),
      panel.grid.minor.y = element_blank()
    )
  
  ts_plot +
    inset_element(plot_region, on_top = FALSE, left = -0.05, bottom = 0, right = 0.9, top = 1)
}


#' Funnel plot control limits around a national rate
#'
#' @param mu National rate (deaths per admission) the limits are centred on.
#' @param x_max Largest admissions count to draw the limits to.
#' @return list(lines, ribbons): upper limits per sigma, and zebra stripes.
funnel_limits <- function(
  mu,
  x_max,
  sigmas = FUNNEL_SIGMAS,
  over_dispersion = FUNNEL_OVERDISPERSION,
  n = 1000
) {
  # Log-spaced: denser at small volumes, where the limits curve most
  x <- 10^seq(0, log10(x_max), length.out = n)
  se <- sqrt(over_dispersion) * sqrt(mu * (1 - mu) / x)
  limit <- function(z) pmin(1, pmax(0, mu + z * se))

  lines <- purrr::map_df(sigmas, function(z) {
    tibble(tot_ae_adm = x, upper = limit(z), sigma = as.character(z), z_val = z)
  })
  stripes <- if (length(sigmas) >= 2) seq(1, length(sigmas) - 1, by = 2) else integer()
  ribbons <- purrr::map_df(stripes, function(i) {
    tibble(
      tot_ae_adm = x,
      ymin = limit(sigmas[i]),
      ymax = limit(sigmas[i + 1]),
      group_id = paste0(sigmas[i], "-", sigmas[i + 1])
    )
  })
  list(lines = lines, ribbons = ribbons)
}

funnel_plot <- function(
  data,
  base = 11,
  wrap = 40,
  log_x = FALSE,
  zebra = FALSE,
  selected_trusts = NULL 
) {

  # 1. High-speed Vectorized Data Preparation
  plot_data <- data %>%
    dplyr::filter(
      ae_type == "Type 1 (Major)", 
      org != "Total",
      !is.na(tot_ae_adm),
      tot_ae_adm > 0,              
      !is.na(excess_mort)
    )

  if (nrow(plot_data) == 0) {
    return(ggplot2::ggplot() + ggplot2::theme_minimal())
  }

  sum_excess <- sum(plot_data$excess_mort)
  sum_adm <- sum(plot_data$tot_ae_adm)
  mu <- sum_excess / sum_adm

  # Flag selected rows and map explicit aesthetic overrides
  plot_data <- plot_data %>%
    dplyr::mutate(
      rate = excess_mort / tot_ae_adm,
      z_score = (rate - mu) / sqrt(mu * (1 - mu) / tot_ae_adm),
      precise_denom = round(1 / rate),
      is_highlighted = org %in% selected_trusts, 
      
      point_stroke = ifelse(is_highlighted, 1.8, 0.2),
      point_size   = ifelse(is_highlighted, 3.5, 2.5),
      point_alpha  = ifelse(is_highlighted, 1.0, 0.8),
      
      tooltip = rate_tooltip(org, period, excess_mort, tot_ae_adm)
    )

  # 2. Derive Coordinate Anchors
  x_min <- max(1, min(plot_data$tot_ae_adm, na.rm = TRUE)) 
  x_max <- max(plot_data$tot_ae_adm, na.rm = TRUE)
  y_limit <- max(max(plot_data$rate, na.rm = TRUE) * 1.2, 0.02)
  x_limit_extended <- x_max * 1.02

  # Control limits centred on this month's national rate, mu
  limits <- funnel_limits(mu, x_limit_extended)
  limit_lines <- limits$lines
  limit_ribbons <- limits$ribbons

  # 3. Canvas Assembly Pipeline
  # base_colors <- paletteer::paletteer_d("beyonce::X41", direction = -1)
  base_colors <- monochromeR::generate_palette(colour = "#991b1b", 5, modification = "go_lighter") %>% rev()
  p <- ggplot2::ggplot(plot_data, ggplot2::aes(x = tot_ae_adm, y = rate))

  # Zebra stripes between control limits (off by default)
  if (zebra && !is.null(limit_ribbons) && nrow(limit_ribbons) > 0) {
    p <- p +
      ggplot2::geom_ribbon(
        data = limit_ribbons,
        ggplot2::aes(x = tot_ae_adm, ymin = ymin, ymax = ymax, group = group_id),
        inherit.aes = FALSE, fill = "grey40", alpha = 0.05
      )
  }

  # 4. Background lines (half sigmas)
  if (!is.null(limit_lines)) {
    p <- p +
      ggplot2::geom_line(
        data = dplyr::filter(limit_lines, z_val %% 1 != 0), 
        ggplot2::aes(x = tot_ae_adm, y = upper, group = sigma),
        color = "grey50", linetype = "dashed", alpha = 0.4, inherit.aes = FALSE
      )
  }
  
  p <- p + ggplot2::geom_hline(yintercept = mu, color = "steelblue", alpha = 0.5)

  # 5. Labelled control limits (whole sigmas)
  if (requireNamespace("geomtextpath", quietly = TRUE) && !is.null(limit_lines)) {
    p <- p + 
      geomtextpath::geom_textline(
        data = dplyr::filter(limit_lines, z_val %% 1 == 0), 
        ggplot2::aes(x = tot_ae_adm, y = upper, group = sigma, label = paste0(z_val, "σ")),
        color = "grey50", linetype = "dashed", alpha = 0.4, textcolour = "black",
        size = base * 0.75 / 2.83464, linewidth = 0.5, 
        vjust = 0.5, hjust = 0.92, inherit.aes = FALSE
      )
  }
  
  p <- p + 
    ggplot2::annotate(
      "text", x = x_max, y = mu, colour = "steelblue",
      label = paste0("National average\n", fmt_per_k(mu), " (", fmt_one_in(mu), ")"),
      hjust = 1.05, vjust = 0.5, size = base * 0.8 / 2.83464, fontface = "italic"
    ) +
    ggplot2::annotate(
      "text", x = Inf, y = Inf, colour = "grey60",
      label = str_wrap("Dashed lines represent control limits, which define the range of expected variation with hospital volume.", wrap * 0.6),
      hjust = 1.05, vjust = 1.5, size = base * 0.8 / 2.83464, fontface = "italic"
    ) +
    
    ggiraph::geom_point_interactive(
      ggplot2::aes(
        tooltip = tooltip, fill = rate, colour = is_highlighted,      
        size = point_size, stroke = point_stroke, alpha = point_alpha
      ),
      shape = 21                      
    ) +
    
    ggplot2::scale_colour_manual(values = c("FALSE" = "transparent", "TRUE" = "#111111"), guide = "none") +
    ggplot2::scale_size_identity(guide = "none") +
    ggplot2::scale_alpha_identity(guide = "none") +
    
    ggplot2::labs(
      title = str_wrap("Trust-level delay-related deaths per 1,000 admissions", wrap),
      x = "Total type-1 A&E admissions",
      y = NULL,
      fill = LEGEND_RATE_TITLE
    ) +
    
    ggplot2::scale_fill_stepsn(
      breaks = auto_map_breaks(max_groups = 5),
      limits = function(l) range(auto_map_breaks(max_groups = 5)(l)),
      colors = as.character(base_colors),
      oob = scales::squish,
      labels = legend_rate_labeller,
      # limits = c(0, y_limit), 
      guide = ggplot2::guide_colorsteps(
        title.position = "top", even.steps = TRUE, show.limits = FALSE,
        barheight = unit(0.04, 'npc'),
        barwidth = unit(0.8, 'npc')
      )
    ) +
    ggplot2::theme_minimal(base_size = base) +
    ggplot2::theme(
      plot.title = element_text(vjust = 5, hjust = 0.5),
      plot.margin = margin(12, 5, 5, 12),
      axis.title.y = element_text(vjust = 2.5, margin = margin(r = 10)),
      legend.position = "bottom",
      legend.title = element_text(hjust = 0.5, size = base * 0.9),
      legend.text = element_text(size = base * 0.8),
      legend.key.width = unit(1, "npc"),
      legend.margin = margin(t = 0, r = 0, b = 0, l = 0),
      legend.box.margin = margin(t = 5, r = 0, b = 0, l = 0)
    )

  # 6. Axis Configurations
  if (log_x) {
    p <- p + 
      ggplot2::scale_x_log10(labels = scales::comma, limits = c(x_min * 0.85, x_limit_extended), expand = c(0, 0)) +
      ggplot2::scale_y_continuous(limits = c(0, y_limit), labels = \(x) str_c(1000 * x), expand = c(0, 0))
  } else {
    p <- p + 
      ggplot2::scale_x_continuous(labels = scales::comma, limits = c(x_min * 0.95, x_limit_extended), expand = c(0, 0)) +
      ggplot2::scale_y_continuous(limits = c(0, y_limit), labels = \(x) str_c(1000 * x), expand = c(0, 0))
  }

  return(p)
}

choropleth_plot <- function(data, shp, base = 11, wrap = 40) {
  cluster_impacts <- data %>%
    filter(
      period == max(period, na.rm = TRUE),
      org != "Total",
      icb_name != ""
    ) %>%
    summarise(across(c(excess_mort, tot_ae_adm), sum), .by = c(period, cluster))

  plot_data <- shp %>%
    left_join(cluster_impacts, by = join_by(cluster == cluster)) %>%
    mutate(
      rate = excess_mort / tot_ae_adm,
      denom = sapply(rate, round_denom, round = 10),
      rate_bin = str_c("1 in ", denom),
      bin_numeric = 1 / as.numeric(str_extract(rate_bin, "\\d+")),
      precise_denom = round(1 / rate),
      tooltip_text = rate_tooltip(cluster, period, excess_mort, tot_ae_adm)
    )


  unique_bins <- plot_data %>% arrange(denom) %>% pull(rate_bin) %>% unique()
  breaks <- plot_data %>% arrange(denom) %>% pull(denom) %>% unique()

  # base_colors <- paletteer::paletteer_d("beyonce::X41")
  # pal_func <- colorRampPalette(as.character(base_colors))
  # pal <- pal_func(length(unique_bins))

  # base_colors <- paletteer::paletteer_d("beyonce::X41", direction = -1)
  base_colors <- monochromeR::generate_palette(colour = "#991b1b", 5, modification = "go_lighter") %>% rev()
  # rate_breaks <- c(1 / 400, 1 / 200, 1 / 150, 1 / 100, 1 / 75, 1 / 50)
  
  data_range <- range(1 / plot_data$denom, na.rm = TRUE)


  p <- ggplot(plot_data, aes(fill = 1 / denom)) +
    geom_sf_interactive(
      aes(tooltip = tooltip_text, data_id = cluster),
      col = "white",
      linewidth = 0.3
    ) +
    scale_fill_stepsn(
      breaks = auto_map_breaks(max_groups = 5),
      limits = function(l) range(auto_map_breaks(max_groups = 5)(l)),
      colors = as.character(base_colors),
      # breaks = rate_breaks,
      # values = scales::rescale(rate_breaks),
      labels = legend_rate_labeller,
      oob = scales::squish,
      # limits = range(rate_breaks),
      guide = guide_colorsteps(
        even.steps = FALSE,
        show.limits = FALSE,
        title.position = "top",
        barheight = unit(0.04, 'npc'),
        barwidth = unit(0.8, 'npc')
      )
    ) +
    labs(
      title = str_wrap("ICB-level delay-related deaths per 1,000 admissions", wrap),
      fill = LEGEND_RATE_TITLE
    ) +
    theme_void(base_size = base) +
    theme(
      plot.margin = margin(8, 5, 5, 5), # Removed unneeded padding bounding the maps
      plot.title = element_text(vjust = 5, hjust = 0.5),
      legend.position = "bottom",
      legend.title = element_text(
        hjust = 0.5,
        # face = "bold",
        size = base * 0.9
      ),
      legend.text = element_text(size = base * 0.8),
      legend.key.width = unit(1, "npc"),
      legend.margin = margin(t = 0, r = 0, b = 0, l = 0),
      legend.box.margin = margin(t = 5, r = 0, b = 0, l = 0)
    )
  p
}


#' Create a reusable percent bar formatter for reactable side cards
#' Now safely handles environment context and disables background bars for Total rows.
#' 
#' @param max_val The maximum value used to scale the width of the background bar.
#' @param df The dataframe context being evaluated (helps resolve Shiny module scoping issues).
#' @param column_name The column to check for identifying row roles. Defaults to "Trust".
#' @param bar_color Optional override for the visual bar background.
reactable_percent_bar_formatter <- function(max_val, df, column_name = "Trust", bar_color = NULL, pos_clr = POS_CLR_LGT, neg_clr = NEG_CLR_LGT) {
  function(value, index) {
    
    # Handle NA and NaN cleanly
    if (is.na(value) || is.nan(value)) {
      return("-") 
    }
    
    # Safely evaluate if this is the Total row based on the passed dataframe context
    is_total_row <- df[[column_name]][index] == "Total"
    
    if (is_total_row) {
      # If the value is a string "Total", return it as is. Otherwise format numeric total text.
      display_text <- if (is.character(value) || value == "Total") value else paste0(sprintf("%.1f", value), "%")
      
      # Return a bold element with NO background bar gradient
      return(
        tags$div(
          style = list(
            color = "#1e293b",
            fontWeight = "bold",
            padding = "2px 4px",
            width = "100%",
            textAlign = "center"
          ),
          display_text
        )
      )
    }
    
    # --- Standard Row Rendering (With Progress Bar) ---
    pct <- min(round((abs(value) / max_val) * 100, 1), 100)
    
    # Color fallback logic
    final_bar_color <- if (!is.null(bar_color)) {
      bar_color
    } else if (value > 0) {
      neg_clr # Soft orange
    } else {
      pos_clr# Soft green
    }
    
    tags$div(
      style = list(
        background = sprintf("linear-gradient(90deg, %s %f%%, #f1f5f9 %f%%)", final_bar_color, pct, pct),
        color = "#1e293b",
        fontWeight = 500,
        borderRadius = "4px",
        padding = "2px 4px",
        width = "100%",
        textAlign = "center"
      ),
      paste0(sprintf("%.1f", value), "%")
    )
  }
}


#' Create a modular bullet-style percent bar formatter with a national benchmark
#'
#' @param max_val Maximum value in the domain (used to scale 0-100% position across the bar width).
#' @param df Dataframe context evaluated.
#' @param column_name Column name used to identify the "Total" row. Defaults to "Trust".
#' @param value_col Column containing row-level proportion/percentage values (0 to 1 scale).
#' @param pos_clr Color used when value <= national benchmark (better performance).
#' @param neg_clr Color used when value > national benchmark (worse performance).
reactable_bullet_bar_formatter <- function(
    max_val,
    df,
    column_name = "Trust",
    value_col = "Proportion DTA > 4 hours",
    pos_clr = "#86efac", # Soft Green
    neg_clr = "#fca5a5"  # Soft Red
) {
  
  # Calculate national benchmark percentage (0-100 scale)
  total_row <- df[df[[column_name]] == "Total", ]
  global_val <- if (nrow(total_row) > 0) total_row[[value_col]][1] else NA
  
  # Convert to percentage relative to max_val
  max_val_pct <- if (!is.null(max_val) && max_val > 0) max_val else 1
  
  function(value, index) {
    if (is.na(value) || is.nan(value)) return("-")
    
    is_total <- df[[column_name]][index] == "Total"
    
    # Format raw proportions to 0-100 scale percentages
    est_pct_raw <- value * 100
    global_pct_raw <- if (!is.na(global_val)) global_val * 100 else NA
    
    # Position calculations relative to max_val scale (0-100% container width)
    bar_fill_width <- min(100, max(0, (value / max_val_pct) * 100))
    dot_pos <- bar_fill_width
    tick_pos <- if (!is.na(global_val)) min(100, max(0, (global_val / max_val_pct) * 100)) else NULL
    
    # Conditional coloring logic (Lower delays = positive performance)
    bar_color <- if (!is.na(global_val) && value <= global_val) pos_clr else neg_clr
    
    htmltools::div(
      style = "padding: 0 16px; width: 100%;",
      htmltools::div(
        style = "position: relative; width: 100%; height: 20px; display: flex; align-items: center; margin-top: 12px; margin-bottom: 12px;",
        
        # 1. Axis Line (Background Track)
        htmltools::div(
          style = "position: absolute; left: 0; right: 0; height: 1px; background-color: #cbd5e1; z-index: 1;"
        ),
        
        # 2. Main Progress Bar (Grows from 0% to row value)
        if (!is_total) {
          htmltools::div(
            style = sprintf(
              "position: absolute; left: 0; width: %s%%; height: 6px; background-color: %s; border-radius: 3px; z-index: 3;",
              bar_fill_width,
              bar_color
            )
          )
        },
        
        # 3. Dot Marker
        htmltools::div(
          style = sprintf(
            "position: absolute; left: %s%%; width: 12px; height: 12px; background-color: #2563eb; border-radius: 50%%; transform: translateX(-50%%); z-index: 5; box-shadow: 0 0 0 2px #fff;",
            dot_pos
          )
        ),
        
        # 4. Dot Value Label (Above)
        htmltools::div(
          style = sprintf(
            "position: absolute; left: %s%%; top: -16px; transform: translateX(-50%%); font-size: 12px; font-weight: 700; color: #1e3a8a; z-index: 5; white-space: nowrap;",
            dot_pos
          ),
          if (is_total) sprintf("National average %.0f%%", global_pct_raw) else sprintf("%.0f%%", est_pct_raw)
        ),
        
        # 5. National Benchmark Tick Line
        if (!is_total && !is.null(tick_pos)) {
          htmltools::div(
            style = sprintf(
              "position: absolute; left: %s%%; width: 2px; height: 16px; background-color: #475569; transform: translateX(-50%%); z-index: 4;",
              tick_pos
            )
          )
        },
        
        # 6. National Benchmark Label (Below)
        if (!is_total && !is.null(tick_pos)) {
          htmltools::div(
            style = sprintf(
              "position: absolute; left: %s%%; bottom: -14px; transform: translateX(-50%%); font-size: 11px; font-weight: 600; color: #475569; z-index: 4; white-space: nowrap;",
              tick_pos
            ),
            sprintf("National (%.0f%%)", global_pct_raw)
          )
        }
      )
    )
  }
}

#' Create a reusable standard numeric bar formatter for reactable cards
#' Migrated to use safe dataframe contextual matching for robust rendering inside modules.
#' 
#' @param max_val The maximum value used to scale the width of the background bar.
#' @param df The dataframe context being evaluated.
#' @param column_name The column to check for identifying row roles. Defaults to "Trust".
#' @param delayed_col The name of the column containing the delayed volumes to show in brackets.
#' @param color The hex code for the standard total admissions bar color.
#' @param delayed_text_color The hex code for the bracketed text (strong red).
#' @param track_color The hex code for the empty background track color.
reactable_bar_formatter <- function(max_val, 
                                    df, 
                                    column_name = "Trust", 
                                    delayed_col = "Number of DTA > 4 hours", 
                                    color = "#cbd5e1", 
                                    delayed_text_color = "#991b1b", 
                                    track_color = "#f1f5f9") {
  
  function(value, index) {
    
    # Handle NA and NaN cleanly
    if (is.na(value) || is.nan(value)) return("-") 
    
    is_total_row <- df[[column_name]][index] == "Total"
    delayed_val <- if (!is.null(delayed_col) && delayed_col %in% colnames(df)) df[[delayed_col]][index] else NA
    
    # --- Generate the Inner Text HTML ---
    # Formats as: "Total (Delayed)"
    if (!is.na(delayed_val)) {
      cell_text <- tags$span(
        scales::comma(value, accuracy = 1),
        tags$span(style = list(color = delayed_text_color, marginLeft = "4px"),
                  "(",
        tags$span(
          style = list(fontStyle = "italic"),
          paste0(scales::comma(delayed_val, accuracy = 1))
          ),
          ")"
        )
        )
    } else {
      cell_text <- tags$span(scales::comma(value, accuracy = 1))
    }
    
    # --- Output Total Row (No Bar) ---
    if (is_total_row) {
      return(
        tags$div(
          style = list(
            color = "#1e293b",
            fontWeight = "bold",
            padding = "2px 4px",
            width = "100%",
            textAlign = "center"
          ),
          cell_text
        )
      )
    }
    
    # --- Standard Row Rendering (Single Progress Bar) ---
    pct_total <- min(round((abs(value) / max_val) * 100), 100)
    
    # Standard 2-stop gradient
    bg_style <- sprintf("linear-gradient(90deg, %s %d%%, %s %d%%)", color, pct_total, track_color, pct_total)
    
    tags$div(
      style = list(
        background = bg_style,
        color = "#1e293b",
        fontWeight = 500,
        borderRadius = "4px",
        padding = "2px 4px",
        width = "100%",
        textAlign = "center"
      ),
      cell_text
    )
  }
}

#' Create a reusable standard numeric bar formatter for reactable cards with gradient shading
#' Migrated to use safe dataframe contextual matching for robust rendering inside modules.
#' 
#' @param max_val The maximum value used to scale the width of the background bar.
#' @param df The dataframe context being evaluated (resolves Shiny module scoping issues).
#' @param column_name The column to check for identifying row roles. Defaults to "Trust".
#' @param colors A vector of hex codes representing the gradient palette.
#' @param track_color The hex code for the empty background track color.
reactable_gradient_bar_formatter <- function(max_val, df, column_name = "Trust", 
                                             colors = c("#e8cec9", "#ddaca3", "#cf8a7e", "#bf685b", "#ad453a"), 
                                             track_color = "#f1f5f9") {
  
  # Create a color mapping function based on the provided palette (0 to 100 range)
  color_picker <- scales::col_numeric(palette = colors, domain = c(0, 100))
  
  function(value, index) {
    
    # Handle NA and NaN cleanly
    if (is.na(value) || is.nan(value)) {
      return("-") 
    }
    
    # Evaluate row lookups based on the passed df context
    is_total_row <- df[[column_name]][index] == "Total"
    
    if (is_total_row) {
      return(
        tags$div(
          style = list(
            color = "#1e293b",
            fontWeight = "600",
            padding = "2px 4px",
            width = "100%",
            textAlign = "center"
          ),
          scales::comma(value, accuracy = 1)
        )
      )
    }
    
    # --- Standard Row Rendering (With Gradient Progress Bar) ---
    pct <- min(round((abs(value) / max_val) * 100), 100)
    
    # Dynamically pick the color based on the current percentage
    dynamic_color <- color_picker(pct)
    
    tags$div(
      style = list(
        # The gradient hard-stops at 'pct' to act as a progress bar, using the dynamic color
        background = sprintf("linear-gradient(90deg, %s %d%%, %s %d%%)", dynamic_color, pct, track_color, pct),
        color = "#1e293b",
        fontWeight = 500,
        borderRadius = "4px",
        padding = "2px 4px",
        width = "100%",
        textAlign = "center"
      ),
      scales::comma(value, accuracy = 1)
    )
  }
}

#' Create a bullet-style percent bar formatter with dynamic divergent coloring
#'
#' @param max_val Maximum value in the domain (used to scale bar width 0-100%).
#' @param df Dataframe context evaluated.
#' @param column_name Column name used to identify the "Total" row. Defaults to "Trust".
#' @param value_col Column containing row-level values.
reactable_divergent_bullet_formatter <- function(
    max_val,
    df,
    benchmark_df = df, # <-- Added: dataset used to look up the benchmark
    column_name = "Trust",
    value_col = "Proportion DTA > 4 hours"
) {
  
  # Define your custom 13-step divergent hex palette
  divergent_colors <- c(
    "#166534", "#417b51", "#64926e", "#86a98d", "#a9c1ad", "#cdd9cf", # Green side
    "#f1f1f1",                                                       # Neutral (Total/National Line)
    "#e8cec9", "#ddaca3", "#cf8a7e", "#bf685b", "#ad453a", "#991b1b"  # Red side
  )
  
  # Create a continuous color interpolation function (0 = Deep Green, 0.5 = Neutral, 1 = Deep Red)
  color_ramp <- colorRampPalette(divergent_colors)
  
  # Fetch national benchmark from benchmark_df (not df)
  total_row <- benchmark_df[benchmark_df[[column_name]] == "Total", ]
  global_val <- if (nrow(total_row) > 0) total_row[[value_col]][1] else NA
  
  # Set max scale limit
  max_val_pct <- if (!is.null(max_val) && max_val > 0) max_val else 1
  
  function(value, index) {
    if (is.na(value) || is.nan(value)) return("-")
    
    is_total <- df[[column_name]][index] == "Total"
    
    est_pct_raw <- value * 100
    global_pct_raw <- if (!is.na(global_val)) global_val * 100 else NA
    
    # Position scaling relative to max_val
    bar_fill_width <- min(100, max(0, (value / max_val_pct) * 100))
    dot_pos <- bar_fill_width
    tick_pos <- if (!is.na(global_val)) min(100, max(0, (global_val / max_val_pct) * 100)) else NULL
    
    # Dynamic Divergent Color Mapping
    bar_color <- if (!is.na(global_val)) {
      # Compute the maximum distance to normalize delta across both directions
      max_delta <- max(abs(max_val_pct - global_val), abs(0 - global_val), na.rm = TRUE)
      
      # Calculate distance from benchmark (-1 to +1 range)
      delta <- (value - global_val) / max_delta
      
      # Map delta (-1..+1) onto the color ramp scale (0..1)
      scaled_position <- min(1, max(0, (delta + 1) / 2))
      
      # Extract exact interpolated hex code
      color_ramp(100)[round(scaled_position * 99) + 1]
    } else {
      "#cbd5e1" # Default fallback line color if no total exists
    }
    
    htmltools::div(
      style = "padding: 0 16px; width: 100%;",
      htmltools::div(
        style = "position: relative; width: 100%; height: 20px; display: flex; align-items: center; margin-top: 12px; margin-bottom: 12px;",
        
        # 1. Axis Line
        htmltools::div(
          style = "position: absolute; left: 0; right: 0; height: 1px; background-color: #cbd5e1; z-index: 1;"
        ),
        
        # 2. Progress Bar (Colored using dynamic divergent palette)
        if (!is_total) {
          htmltools::div(
            style = sprintf(
              "position: absolute; left: 0; width: %s%%; height: 6px; background-color: %s; border-radius: 3px; z-index: 3;",
              bar_fill_width,
              bar_color
            )
          )
        },
        
        # 3. Trust Marker Dot
        htmltools::div(
          style = sprintf(
            "position: absolute; left: %s%%; width: 12px; height: 12px; background-color: #2563eb; border-radius: 50%%; transform: translateX(-50%%); z-index: 5; box-shadow: 0 0 0 2px #fff;",
            dot_pos
          )
        ),
        
        # 4. Dot Value Label (Top)
        htmltools::div(
          style = sprintf(
            "position: absolute; left: %s%%; top: -16px; transform: translateX(-50%%); font-size: 12px; font-weight: 700; color: #1e3a8a; z-index: 5; white-space: nowrap;",
            dot_pos
          ),
          if (is_total) sprintf("National average: %.1f%%", global_pct_raw) else sprintf("%.0f%%", est_pct_raw)
        ),
        
        # 5. National Tick Line
        if (!is_total && !is.null(tick_pos)) {
          htmltools::div(
            style = sprintf(
              "position: absolute; left: %s%%; width: 2px; height: 16px; background-color: #475569; transform: translateX(-50%%); z-index: 4;",
              tick_pos
            )
          )
        },
        
        # 6. National Label (Bottom)
        if (!is_total && !is.null(tick_pos)) {
          htmltools::div(
            style = sprintf(
              "position: absolute; left: %s%%; bottom: -14px; transform: translateX(-50%%); font-size: 11px; font-weight: 600; color: #475569; z-index: 4; white-space: nowrap;",
              tick_pos
            ),
            sprintf("National (%.1f%%)", global_pct_raw)
          )
        }
      )
    )
  }
}

#' Bar formatter that preserves custom text formatting (Rate + Total count)
#'
#' @param max_val Maximum value used to scale the background bar width.
#' @param df The dataframe context being evaluated.
#' @param column_name The column used to check row roles ("Trust").
#' @param drd_col The column name containing raw delay-related death totals.
#' @param bar_color Fill color for the background bar.
reactable_rate_bar_formatter <- function(
    max_val,
    df,
    column_name = "Trust",
    drd_col = "Estimated Delay-Related Deaths",
    bar_color = "#e2e8f0"
) {
  function(value, index) {
    # 1. NA/NaN handling
    if (is.na(value) || is.nan(value)) return("-")
    
    is_total <- df[[column_name]][index] == "Total"
    drd_value <- df[[drd_col]][index]
    
    # 2. Replicate text string formatting logic
    display_text <- if (is.na(drd_value)) {
      as.character(value)
    } else {
      paste0(sprintf("%.1f", value), " (", scales::comma(round(drd_value)), ")")
    }
    
    # Do not render background bar for Total row
    if (is_total) {
      return(
        tags$div(
          style = list(
            fontWeight = "bold",
            padding = "2px 6px",
            textAlign = "center"
          ),
          display_text
        )
      )
    }
    
    # 3. Calculate percentage width for the bar
    bar_pct <- if (!is.na(max_val) && max_val > 0) {
      min(100, max(0, (value / max_val) * 100))
    } else {
      0
    }
    
    # 4. Render bar with text overlay
    tags$div(
      style = list(
        position = "relative",
        background = sprintf("linear-gradient(90deg, %s %.1f%%, #f8fafc %.1f%%)", bar_color, bar_pct, bar_pct),
        borderRadius = "4px",
        padding = "2px 6px",
        width = "100%",
        textAlign = "center",
        fontWeight = "normal",
        color = "#1e293b"
      ),
      display_text
    )
  }
}


#' Bar formatter that preserves custom text formatting (Rate + Total count) with gradient shading
#'
#' @param max_val Maximum value used to scale the background bar width.
#' @param df The dataframe context being evaluated.
#' @param column_name The column used to check row roles ("Trust").
#' @param drd_col The column name containing raw delay-related death totals.
#' @param colors A vector of hex codes representing the gradient palette.
#' @param track_color The hex code for the empty background track color.
#' @param bracket_italic Logical; whether to italicize the bracketed text. Defaults to TRUE.
#' @param bracket_weight Font weight for the bracketed text. Defaults to "normal".
#' @param bracket_opacity Opacity of the bracketed text (0 to 1) for softer contrast. Defaults to 0.75.
reactable_rate_gradient_bar_formatter <- function(
    max_val,
    df,
    column_name = "Trust",
    drd_col = "Estimated Delay-Related Deaths",
    colors = c("#e8cec9", "#ddaca3", "#cf8a7e", "#bf685b"),
    track_color = "#f8fafc",
    bracket_italic = TRUE,
    bracket_weight = "600"
) {
  
  # Create a color mapping function based on the provided palette (0 to 100 range)
  color_picker <- scales::col_numeric(palette = colors, domain = c(0, 100))
  
  function(value, index) {
    # 1. NA/NaN handling
    if (is.na(value) || is.nan(value)) return("-")
    
    is_total <- df[[column_name]][index] == "Total"
    drd_value <- df[[drd_col]][index]
    
    # 2. Replicate text string formatting logic using HTML tags for selective styling
    formatted_rate <- sprintf("%.1f", value)
    
    display_text <- if (is.na(drd_value)) {
      tags$span(style = list(color = "#000000"), formatted_rate)
    } else {
      formatted_bracket <- scales::comma(round(drd_value))
      
      tags$span(
        tags$span(formatted_rate),
        tags$span(style = list (color = "#0D2C4B"),
        " (",
        tags$span(
          style = list(
            fontStyle = if (bracket_italic) "italic" else "normal",
            fontWeight = bracket_weight
          ),
          formatted_bracket
        ),
        ")"
      )
      )
    }
    
    # Do not render background bar for Total row
    if (is_total) {
      return(
        tags$div(
          style = list(
            fontWeight = "bold",
            padding = "2px 6px",
            textAlign = "center",
            color = "#0A2540"
          ),
          display_text
        )
      )
    }
    
    # 3. Calculate percentage width for the bar
    bar_pct <- if (!is.na(max_val) && max_val > 0) {
      min(100, max(0, (value / max_val) * 100))
    } else {
      0
    }
    
    # Dynamically pick the color shade based on the current percentage
    dynamic_bar_color <- color_picker(bar_pct)
    
    # 4. Render bar with text overlay and dynamic gradient color
    tags$div(
      style = list(
        position = "relative",
        background = sprintf("linear-gradient(90deg, %s %.1f%%, %s %.1f%%)", dynamic_bar_color, bar_pct, track_color, bar_pct),
        borderRadius = "4px",
        padding = "2px 6px",
        width = "100%",
        textAlign = "center",
        fontWeight = "600",
        color = "#1e293b"
      ),
      display_text
    )
  }
}

# Text colour for a trend label in the At a glance table (cells, footer and
# the Trend filter dropdown): red for Growth, green for Decline, else grey.
trend_colour <- function(label) {
  dplyr::case_when(
    grepl("Decline", label) ~ "#166534",
    grepl("Growth|Increase", label) ~ "#991b1b",
    TRUE ~ "#475569"
  )
}

reactable_text_formatter <- function(positive_color = "#991b1b", negative_color = "#166534", total_color = "#0f172a") {
  function(value, index, name) {
    is_total <- table_data$Trust[index] == "Total"
    text_color <- if (is_total) total_color else if (value > 0) positive_color else negative_color
    
    tags$span(
      style = list(
        color = text_color, 
        fontWeight = "bold",
        display = "block",
        textAlign = "center"
      ),
      comma(value, accuracy = 1) # FIX: Swap digits = 0 for accuracy = 1
    )
  }
}


prep_historical_data <- function(df) {
  
  # --- 1. REGION LEVEL AGGREGATION ---
  df_region <- df %>%
    filter(!is.na(parent_org)) %>%
    group_by(Month_Date = period, Group_Name = parent_org) %>%
    summarise(
      across(c(tot_ae_adm, dta_gt4, excess_mort, excess_beds), sum),
      .groups = "drop"
    ) %>%
    mutate(
      Level = "region",
      `Estimated DRD` = excess_mort, 
      `Estimated excess bed utilisation` = excess_beds 
    )

  # --- 2. CLUSTER LEVEL AGGREGATION ---
  df_cluster <- df %>%
    filter(!is.na(cluster)) %>%
    group_by(Month_Date = period, Group_Name = cluster) %>%
    summarise(
      across(c(tot_ae_adm, dta_gt4, excess_mort, excess_beds), sum),
      .groups = "drop"
    ) %>%
    mutate(
      Level = "cluster",
      `Estimated DRD` = excess_mort,
      `Estimated excess bed utilisation` = excess_beds 
    )

  # --- 3. TRUST (ORG) LEVEL AGGREGATION ---
  df_trust <- df %>%
    filter(!is.na(org)) %>%
    group_by(Month_Date = period, Group_Name = org) %>%
    summarise(
      across(c(tot_ae_adm, dta_gt4, excess_mort, excess_beds), sum),
      .groups = "drop"
    ) %>%
    mutate(
      Level = "trust",
      `Estimated DRD` = excess_mort,
      `Estimated excess bed utilisation` = excess_beds  
    )

  # --- 4. BIND TOGETHER INTO LONG-FORMAT ---
  processed_ts_data <- bind_rows(df_region, df_cluster, df_trust) %>%
    select(Level, Group_Name, Month_Date, `Estimated DRD`, `Total Admissions` = tot_ae_adm, `Estimated excess bed utilisation`)

  return(processed_ts_data)
}
