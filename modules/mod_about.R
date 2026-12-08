# The effect sizes quoted on this page (NNH 69 as published in the paper,
# mortality 5.3% -> 6.7%, odds ratio 1.29, +27.2 hours) are impact_constants in
# excess_impacts_national's R/estimate.R. If those change, update this page to match.

about_text_style <- "font-size: 1.1rem; line-height: 1.6; margin-bottom: 16px;"
about_link_style <- "color: #003087; text-decoration: underline;"

about_p <- function(...) tags$p(style = about_text_style, ...)

about_h3 <- function(...) tags$h3(style = "font-weight: bold; margin-bottom: 15px;", ...)

about_h4 <- function(...) tags$h4(style = "font-weight: bold; font-size: 1.15rem; margin: 26px 0 10px;", ...)

# A calculation shown on its own line
about_formula <- function(...) {
  tags$div(
    style = "background: #f1f5f9; border-radius: 6px; padding: 10px 16px; margin: 0 0 16px; font-size: 1.05rem; font-weight: 600;",
    ...
  )
}

#' @export
aboutUI <- function(id, title_1, title_2, title_3) {
  ns <- NS(id)

  nav_panel(
    title = "About",
    icon = icon("info-circle"),
    div(
      class = "about-page",

      # Estimates warning: first thing on the page
      tags$div(
        style = "background: #fff7ed; border-left: 6px solid #c2410c; border-radius: 6px; padding: 18px 22px; margin-bottom: 30px;",
        tags$h3(
          style = "font-weight: bold; color: #9a3412; margin: 0 0 10px;",
          icon("triangle-exclamation", style = "margin-right: 8px;"),
          "These figures are estimates, not counts"
        ),
        tags$div(
          class = "about-points",
          tags$p(
            tags$strong("Nobody has counted these deaths or beds."),
            " NHS England publishes how many patients waited more than 4 hours to be admitted. The dashboard combines those numbers with effect sizes from published research to estimate the additional deaths and bed use that would be expected, on average, from delays on that scale."
          ),
          tags$div(
            tags$p(
              "The estimates cannot say whether any individual patient was harmed. A trust's figures depend only on how many of its patients waited over 4 hours."
            ),
            tags$p(
              "They are designed to be conservative: where the data leave a choice, the dashboard takes the one that gives the lower number. Each calculation is set out in the ",
              tags$a(href = "#about-appendix", "Appendix", style = about_link_style),
              " at the bottom of this page."
            )
          )
        )
      ),

      tags$div(
        class = "about-cols",
        tags$div(
          # Section 1: the research
          about_h3("About the dashboard"),
          about_p(
            "Studies have indicated that delays to the admission of patients from A&E departments ('boarding') are associated with patient harm and inefficient healthcare operation."
          ),
          about_p(
            "This dashboard estimates the delay/boarding-related impacts using the findings of ",
            tags$a(href = "https://doi.org/10.1136/emermed-2025-214983", target = "_blank", "Howlett et al.", style = about_link_style, .noWS = "after"),
            ", which used robust statistical modelling controlling for patient demographics, arrival times, and other sources of delays to emergency admissions. This study found that ",
            tags$strong("each additional 4 hours of boarding time was associated with an extra 8.6 hours of inpatient length of stay and an 8.4% increase in the odds of 30-day mortality."),
            " While the original study focused exclusively on medical admissions, further analysis has demonstrated the associations are at least as strong across non-medical admissions. This dashboard accounts for medical and non-medical ED admissions."
          )
        ),

        tags$div(
          # Section 2: the data
          about_h3("Data sources"),
          about_p(
            "Waiting times and admission volumes come from ",
            tags$a(
              href = "https://www.england.nhs.uk/statistics/statistical-work-areas/ae-waiting-times-and-activity/",
              target = "_blank",
              tags$strong("NHS England Statistics"),
              style = about_link_style
            ),
            ". For each provider and month, the data include:"
          ),
          tags$ul(
            style = about_text_style,
            tags$li("attendances and admissions via A&E, separately for Type 1 (major), Type 2 (single specialty) and Type 3 (minor injury and other) departments;"),
            tags$li("the number of attendances under and over 4 hours in the department, not split into admitted and non-admitted patients;"),
            tags$li("the number of patients admitted more than 4 hours, and more than 12 hours, after the decision to admit, for all of a provider's department types combined.")
          ),
          about_p(
            "The data do not include how long each patient waited beyond those thresholds, or the total time admitted patients spent in A&E. The calculations are built around these limits, as the Appendix explains."
          ),
          about_p(
            tags$strong(
              "All the data-processing and calculation steps for these metrics can be found on ",
              tags$a(href = "https://github.com/niklz/excess_impacts_national", target = "_blank", "GitHub", style = about_link_style, .noWS = "after"),
              "."
            )
          )
        )
      ),

      tags$hr(style = "margin: 30px 0;"),

      # Section 3: Author & Contact
      tags$div(
        style = "display: flex; flex-direction: row; flex-wrap: wrap; gap: 40px; margin-top: 20px;",

        # Author Sub-section
        tags$div(
          style = "flex: 1; min-width: 300px;",
          about_h3("Author"),
          tags$div(
            style = "display: flex; align-items: center; gap: 20px;",
            tags$img(
              src = "headshot.jpg",
              style = "border-radius: 50%; width: 100px; height: 100px; object-fit: cover; border: 2px solid #003087;"
            ),
            tags$div(
              tags$p(
                style = "font-size: 1.1rem; font-weight: bold; margin-bottom: 5px;",
                "Nick Howlett"
              ),
              tags$p(
                style = "font-size: 1rem; color: #555; margin-bottom: 10px;",
                "Senior Data Scientist"
              ),
              tags$a(
                href = "https://www.linkedin.com/in/nick-howlett-879179a3/",
                target = "_blank",
                icon("linkedin"),
                style = "font-size: 1.2rem; color: #0077b5; margin-right: 10px; text-decoration: none;"
              ),
              tags$a(
                href = "https://github.com/niklz",
                target = "_blank",
                icon("github"),
                style = "font-size: 1.2rem; color: #333; text-decoration: none;"
              )
            )
          )
        ),

        # Contact Sub-section
        tags$div(
          style = "flex: 1; min-width: 300px;",
          about_h3("Contact & Support"),
          tags$p(
            style = "font-size: 1.1rem; line-height: 1.6; margin-bottom: 15px;",
            "If you have any questions regarding the methodology, data sources, or would like to report an issue with the dashboard, please reach out to the team."
          ),

          # Author 1: Original / Lead Analyst
          tags$p(
            style = "font-size: 1.1rem; margin-bottom: 8px;",
            icon("envelope", style = "margin-right: 10px; color: #003087;"),
            tags$strong("Dr. Nick Howlett"), " (Lead Analyst): ",
            tags$a(href = "mailto:nick.howlett5@nhs.net", "nick.howlett5@nhs.net", style = about_link_style)
          ),

          # Author 2: Additional Stats Analyst
          tags$p(
            style = "font-size: 1.1rem; margin-bottom: 8px;",
            icon("envelope", style = "margin-right: 10px; color: #003087;"),
            tags$strong("Dr. Rich Wood"), " (Analytical Supervisor): ",
            tags$a(href = "mailto:richard.wood16@nhs.net", "richard.wood16@nhs.net", style = about_link_style)
          ),

          # Author 3: Clinical Lead
          tags$p(
            style = "font-size: 1.1rem; margin-bottom: 15px;",
            icon("envelope", style = "margin-right: 10px; color: #003087;"),
            tags$strong("Dr. James Cameron"), " (Emergency Medicine Consultant): ",
            tags$a(href = "mailto:James.Cameron@nbt.nhs.uk", "James.Cameron@nbt.nhs.uk", style = about_link_style)
          ),

          # GitHub Link
          tags$p(
            style = "font-size: 1.1rem;",
            icon("bug", style = "margin-right: 10px; color: #003087;"),
            tags$a(
              href = "https://github.com/niklz/excess_impacts_national/issues",
              target = "_blank",
              "Report an issue on GitHub",
              style = about_link_style
            )
          )
        )
      ),

      tags$hr(style = "margin: 30px 0;"),

      # Section 4: Appendix
      tags$div(
        id = "about-appendix",
        about_h3("Appendix: how the numbers are calculated"),
        about_p(
          "The research's headline figures describe each extra 4 hours of waiting. NHS England only reports whether a patient waited more than 4 (or 12) hours, not exactly how long, so the dashboard uses the research model's comparison of patients who waited more than 4 hours from the decision to admit with patients admitted within 4 hours."
        ),

        tags$div(
          class = "about-steps",
          tags$div(
            about_h4("1. Which patients are counted"),
            about_p(
              "For each trust and month, NHS England reports the number of Type 1, 2 and 3 admissions, and how many of those admissions (all types combined) waited 4 to 12 hours, and over 12 hours, after the decision to admit."
            ),
            about_p(
              "The research these estimates are based on applies to Type 1 departments. So all of the provider's Type 2 and 3 admissions (typically 1 to 2% of admissions) are subtracted from the total count of admissions delayed over 4 hours, as if every one of them had waited over 4 hours. If that takes the number below zero, it is set to zero."
            ),

          ),
          tags$div(
            about_h4("2. Delay-related deaths"),
            about_p(
              "In the research, waiting more than 4 hours was associated with 29% higher odds of death within 30 days (an odds ratio of 1.29). Combined with the baseline rate (5.3% of patients admitted within 4 hours of the decision to admit died within 30 days), that effect size means one additional death for every 69 patients who waited over 4 hours (the 'number needed to harm', as published in the research). So:"
            ),
            about_formula("Delay-related deaths = patients delayed over 4 hours ÷ 69"),

          ),
          tags$div(
            about_h4("3. Excess bed use"),
            about_p(
              "Waiting more than 4 hours was associated with a stay in hospital 27.2 hours longer on average. Adding those extra hours up across all delayed patients in a month, and dividing by the number of hours in the month, gives the average number of beds occupied at any one time by the longer stays:"
            ),
            about_formula("Excess beds = patients delayed over 4 hours × 27.2 ÷ (days in month × 24)"),
            about_p(
              tags$em("Example: "),
              "a trust with 1,000 patients delayed over 4 hours in a 30-day month has an estimated 1,000 ÷ 69 ≈ 14 delay-related deaths, and 1,000 × 27.2 ÷ 720 ≈ 38 excess beds."
            ),

          ),
          tags$div(
            about_h4("4. Rates, regions and England"),
            about_p(
              "Rates per 1,000 admissions are the estimated delay-related deaths divided by the trust's Type 1 admissions via A&E, multiplied by 1,000. Region and ICB figures add up their trusts. The England figure is NHS England's own national total, so it can differ slightly from the sum of the trusts shown."
            ),

          ),
          tags$div(
            about_h4("5. Trend"),
            about_p(
              "The trend uses each trust's delay-related deaths per 1,000 admissions. The trust's typical seasonal pattern is removed, then the last 12 months are tested for a steady rise or fall, using a method robust to outliers. A trust is labelled as growing or declining only if the change is consistent and statistically significant, amounts to at least 2.5% of its rate a month and at least 1 per 1,000 admissions a year, and has taken its rate outside its usual range from earlier years. Otherwise it is deemed stable."
            ),
            about_p(
              "No trend is given for trusts with fewer than 50 patients delayed over 4 hours a month (Low Baseline), 48 months of data or fewer (Insufficient Data), or very erratic monthly figures (High Volatility)."
            ),

          ),
          tags$div(
            about_h4("6. How conservative are the estimates?"),
            about_p("These choices all make the figures lower than they would otherwise be:"),
            tags$ul(
              style = about_text_style,
              tags$li("every Type 2 and 3 admission is subtracted as if it had been delayed;"),
              tags$li("a wait of over 12 hours counts the same as a wait of just over 4 hours, although the research found harm increases with longer waits;"),
              tags$li("waits of under 4 hours are counted as causing no harm;"),
              tags$li("only Type 1 A&E admissions are counted.")
            ),
            about_p(
              "The effect sizes themselves (69 and 27.2 hours) are the research's central estimates, and each has a margin of uncertainty. So the figures are best read as conservative estimates of the scale of harm, not exact counts."
            )
          )
        )
      )
    )
  )
}
