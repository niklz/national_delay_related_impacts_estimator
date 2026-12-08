#' @export
aboutUI <- function(id, title_1, title_2, title_3) {
  ns <- NS(id)
  
  nav_panel(
    title = "About",
    icon = icon("info-circle"),
    div(
      style = "max-width: 900px; margin: 0 auto; padding: 40px 20px;",
      
      # Section 1: Methodology
      tags$h3(
        "About the dashboard",
        style = "font-weight: bold; margin-bottom: 15px;"
      ),
      tags$p(
        style = "font-size: 1.1rem; line-height: 1.6; margin-bottom: 20px;",
        "Studies have indicated that delays to the admission of patients from A&E departments ('boarding') are associated with patient harm and inefficient healthcare operation."
      ),
      tags$p(
        style = "font-size: 1.1rem; line-height: 1.6; margin-bottom: 20px;",
        "This dashboard estimates the delay/boarding-related impacts using the findings of  ",
        HTML('<a href="https://doi.org/10.1136/emermed-2025-214983" target="_blank" style="color: #003087; text-decoration: underline;">Howlett et al.</a>,'),
        " which used robust statistical modelling controlling for patient demographics, arrival times, and other sources of delays to emergency admissions. This study found that  ",
        tags$strong("each additional 4 hours of boarding time was associated with an extra 8.6 hours of inpatient length of stay and an 8.4% increase in the odds of 30-day mortality."),
        " While the original study focused exclusively on medical admissions, further analysis has demonstrated the associations are at least as strong across non-medical admissions. This dashboard accounts for medical and non-medical ED admissions."
      ),
      
      tags$hr(style = "margin: 30px 0;"),
      
      # Section 2: Data & Metrics
      tags$h3(
        "Data sources",
        style = "font-weight: bold; margin-bottom: 15px;"
      ),
      tags$p(
        style = "font-size: 1.1rem; line-height: 1.6; margin-bottom: 20px;",
        "The impact metrics are computed based on waiting times and admission volumes which are sourced directly from ",
        tags$a(
          href = "https://www.england.nhs.uk/statistics/statistical-work-areas/ae-waiting-times-and-activity/",
          target = "_blank",
          tags$strong("NHS England Statistics"),
          style = "color: #003087; text-decoration: underline;"
        )
      ),
      
      tags$p(
        style = "font-size: 1.1rem; line-height: 1.6; margin-bottom: 20px;",
        tags$strong("All the data-processing and calculation steps for these metrics can be found on ",
                    tags$a(
                      href = "https://github.com/niklz/excess_impacts_national",
                      target = "_blank",
                      "GitHub",
                      style = "color: #003087; text-decoration: underline;"
                    ),
                    ".")
      ),
      
      tags$hr(style = "margin: 30px 0;"),
      
      
      # Section 4: Author & Contact
      tags$div(
        style = "display: flex; flex-direction: row; flex-wrap: wrap; gap: 40px; margin-top: 20px;",
        
        # Author Sub-section
        tags$div(
          style = "flex: 1; min-width: 300px;",
          tags$h3(
            "Author",
            style = "font-weight: bold; margin-bottom: 15px;"
          ),
          tags$div(
            style = "display: flex; align-items: center; gap: 20px;",
            # Optional: Add an image here. If no image, you can delete the img tag.
            tags$img(
              src = "headshot.jpg", # Replace with your image path (e.g., "headshot.png" if in www folder)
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
          tags$h3(
            "Contact & Support",
            style = "font-weight: bold; margin-bottom: 15px;"
          ),
          tags$p(
            style = "font-size: 1.1rem; line-height: 1.6; margin-bottom: 15px;",
            "If you have any questions regarding the methodology, data sources, or would like to report an issue with the dashboard, please reach out to the team."
          ),
          
          # Author 1: Original / Lead Analyst
          tags$p(
            style = "font-size: 1.1rem; margin-bottom: 8px;",
            icon("envelope", style = "margin-right: 10px; color: #003087;"),
            tags$strong("Dr. Nick Howlett"), " (Lead Analyst): ",
            tags$a(
              href = "mailto:nick.howlett5@nhs.net",
              "nick.howlett5@nhs.net",
              style = "color: #003087; text-decoration: underline;"
            )
          ),
          
          # Author 2: Additional Stats Analyst
          tags$p(
            style = "font-size: 1.1rem; margin-bottom: 8px;",
            icon("envelope", style = "margin-right: 10px; color: #003087;"),
            tags$strong("Dr. Rich Wood"), " (Analytical Supervisor): ",
            tags$a(
              href = "mailto:richard.wood16@nhs.net",
              "richard.wood16@nhs.net",
              style = "color: #003087; text-decoration: underline;"
            )
          ),
          
          # Author 3: Clinical Lead
          tags$p(
            style = "font-size: 1.1rem; margin-bottom: 15px;",
            icon("envelope", style = "margin-right: 10px; color: #003087;"),
            tags$strong("Dr. James Cameron"), " (Emergency Medicine Consultant): ",
            tags$a(
              href = "mailto:James.Cameron@nbt.nhs.uk",
              "James.Cameron@nbt.nhs.uk",
              style = "color: #003087; text-decoration: underline;"
            )
          ),
          
          # GitHub Link
          tags$p(
            style = "font-size: 1.1rem;",
            icon("bug", style = "margin-right: 10px; color: #003087;"),
            tags$a(
              href = "https://github.com/niklz/excess_impacts_national/issues",
              target = "_blank",
              "Report an issue on GitHub",
              style = "color: #003087; text-decoration: underline;"
            )
          )
        )
      )
    )
  )
}