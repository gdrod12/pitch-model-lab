# ============================================================================
# 08  REPORTS: the HTML pages, rebuilt from saved runs (nothing retrains)
# ============================================================================
# Every page is written to the reports/ folder:
#
#   build_reports()     the two main reports:
#                         reports/fangraphs_comparison.html  our grades vs. Stuff+,
#                           Pitching+ and PitchingBot, plus the leak tests
#                         reports/diagnose_components.html   what each piece of the
#                           grade is worth (reliability, weights, leak checks)
#   build_dashboard()   reports/dashboard.html, the general leaderboard of every run
#
# Each report reads the saved runs, so rebuilding takes minutes, not hours.

render_report <- function(file, params = list(), output_file = NULL) {
  output <- rmarkdown::render(
    file,
    params      = params,
    output_file = output_file,
    output_dir  = lab$reports_folder,
    envir       = new.env(parent = globalenv())   # uses the lab's functions
  )
  message("Written: ", output)
  invisible(output)
}

build_reports <- function(open = TRUE) {
  pages <- c(
    tryCatch(render_report("fangraphs_comparison.Rmd"),
             error = function(e) message("!! fangraphs_comparison.Rmd didn't render: ", conditionMessage(e))),
    tryCatch(render_report("diagnose_components.Rmd",
                           params = list(mode = "full", in_sample_mode = "full")),
             error = function(e) message("!! diagnose_components.Rmd didn't render: ", conditionMessage(e)))
  )
  if (open) walk(pages, browseURL)
  invisible(pages)
}

build_dashboard <- function(open = TRUE) {
  if (length(all_run_ids()) == 0) {
    message("No runs yet. Try run_pending(\"quick\") first.")
    return(invisible(NULL))
  }
  output <- render_report("dashboard.Rmd")
  if (open) browseURL(output)
  invisible(output)
}
