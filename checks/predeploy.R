# Pre-deploy check: run before rsconnect::deployApp().
#
#   Rscript checks/predeploy.R        (from the app folder)
#
# shinyapps.io installs only the packages in renv.lock. A package that is
# installed here but missing from the lockfile works locally and fails once
# deployed. That happened with paletteer, which a saved ggplot in
# data/region_plot.RDS loaded behind the scenes. So this script:
#   1. checks renv.lock matches the packages the code uses (renv::status);
#   2. renders every output of every module with shiny::testServer;
#   3. lists any package that got loaded but isn't in renv.lock.
# It exits with status 1 if anything fails, and 0 if all is well.

failures <- character()
fail <- function(msg) failures <<- c(failures, msg)

cat("1. renv.lock vs the code\n")
status <- renv::status()
if (!isTRUE(status$synchronized)) {
  fail("renv.lock is out of sync: run renv::status(), then renv::snapshot()")
} else {
  cat("   in sync\n")
}

cat("2. Rendering every output\n")
suppressMessages(suppressWarnings(source("global.R")))

render <- function(label, expr) {
  result <- tryCatch(
    {
      force(expr)
      "ok"
    },
    error = function(e) conditionMessage(e)
  )
  # To stderr, because the app's own print() calls are hidden below
  cat(sprintf("   %-38s %s\n", label, result), file = stderr())
  if (result != "ok") fail(paste0(label, ": ", result))
}

invisible(suppressMessages(suppressWarnings(capture.output({
  shiny::testServer(glanceServer, args = list(id = "glance"), {
    render("At a glance: table", output$overview_table)
  })

  shiny::testServer(dashboardServer, args = list(id = "main", max_date = max_date), {
    session$setInputs(
      ts_date_slider = c(min_date, max_date),
      cluster_date = max_date,
      trust_date = max_date,
      log_x = FALSE
    )
    render("Breakdown: region time series", output$time_series_plot)
    render("Breakdown: ICB map", output$choropleth)
    render("Breakdown: funnel (latest month)", output$funnel_plot)
    session$setInputs(
      log_x = TRUE,
      trust_date = min_date,
      highlighted_trusts = geo_choices$trust[1:2]
    )
    render("Breakdown: funnel (log, first month)", output$funnel_plot)
  })

  shiny::testServer(
    sysCompServer,
    args = list(id = "sys_comp", ts_data = shiny::reactive(ae_impacts_long), choices_list = geo_choices),
    {
      for (level in c("region", "cluster", "trust")) {
        for (mode in c("Raw", "Relative")) {
          session$setInputs(
            geo_level = level,
            selected_entities = head(setdiff(geo_choices[[level]], "Total"), 3),
            resid = mode
          )
          render(paste("Compare: deaths,", level, mode), output$drd_plot)
        }
        render(paste("Compare: beds,", level), output$bed_plot)
      }
    }
  )
}, type = "output"))))

cat("3. Packages loaded but not in renv.lock\n")
locked <- names(renv::lockfile_read("renv.lock")$Packages)
base_pkgs <- rownames(installed.packages(priority = "base"))
missing <- setdiff(loadedNamespaces(), c(locked, base_pkgs))
if (length(missing) > 0) {
  fail(paste(
    "loaded but not in renv.lock (will be missing on shinyapps.io):",
    paste(missing, collapse = ", ")
  ))
} else {
  cat("   none\n")
}

if (length(failures) > 0) {
  cat("\nNOT READY TO DEPLOY\n", paste0("- ", failures, "\n"), sep = "")
  quit(status = 1)
}
cat("\nReady to deploy\n")
