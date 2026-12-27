# In-sample versions of our main models, in full mode, then the report.
# Each is one training pass (no folds), so these are much faster than a
# 20-fold run. all_seasons_in_sample (the full model) already exists and is skipped.
#
# From a Terminal in the pitch_lab folder:  caffeinate -i Rscript run_in_sample.R
# or in RStudio: open this file, then "Source as Background Job".

source("lab.R")

for (name in c("all_seasons_in_sample_direct_blind",   # vs Stuff+: our closest stuff model
               "all_seasons_in_sample_blind",
               "all_seasons_in_sample_direct",
               "all_seasons_in_sample")) {
  started <- Sys.time()
  tryCatch(run_experiment(name, mode = "full"),
           error = function(e) message("\n!! ", name, " failed: ", conditionMessage(e), "\n"))
  message(sprintf("== %s finished at %s (%.0f min) ==", name, format(Sys.time(), "%a %H:%M"),
                  as.numeric(difftime(Sys.time(), started, units = "mins"))))
}

rmarkdown::render("fangraphs_comparison.Rmd", envir = new.env(parent = globalenv()))
message("Done. Open fangraphs_comparison.html, section 8 (Leak profile).")
