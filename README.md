# Pitch Quality Model

*Gavin Rodriguez · 2026*

A pitch quality model built from Statcast data, and an investigation into why FanGraphs' Stuff+ and Pitching+ are so hard to beat. They behave like models that grade the same pitches they were trained on.

**This repo is the lab: every experiment, test and training log behind the model.** The finished model lives in its own package, [GavinStuffGrades](https://github.com/gdrod12/GavinStuffGrades). It grades every pitch, condenses grades to any timeframe, and grades new pitches daily.

**Start with `pitch_lab/README.md`.** It tells the whole story with the real numbers, then explains how to use the lab. The finished write-up is `pitch_lab/reports/stuff_plus_leak_report.html`.

## What's in this folder

```
Pitch Quality Model/
  README.md                you are here
  Pitch Quality Model.Rproj  open this in RStudio

  pitch_lab/               THE PROJECT: models, experiments, reports
    README.md                the story + how to use it
    reports/                 finished HTML pages (open these in a browser)

  data_download/           step 0: downloading Statcast
    loadstatcast.R           downloads every pitch from Baseball Savant, one day at a time
    statcast_days/           the raw daily files it saves (about 680 MB)

  early_work/              the first experiment, before the lab existed
    expectedbreakmodel.R     expected movement from arm angle (became "break vs. expected break")

  xgboost_textbook/        a walkthrough of XGBoost on pitch data, for learning the method
    xgboost_pitch_models_textbook.html   open in a browser
```

## The order things happened

1. **`data_download/`**: download every pitch from 2015 to 2026 and build one file per season (`statcast_2015.rds` ... `statcast_2026.rds`). Those season files now live in `pitch_lab/data/`.
2. **`xgboost_textbook/`**: learn how XGBoost behaves on pitch data.
3. **`early_work/`**: a first model of expected pitch movement from arm angle.
4. **`pitch_lab/`**: the real project. Build the pitch model, test it honestly, compare it with FanGraphs, and find out why it couldn't catch Stuff+.

## What's on GitHub and what isn't

The code, the experiment recipes, the reports and a log of every training run are here. Each run keeps its recipe (`config.rds`), timings (`info.rds`), feature importance, run values and test results in `pitch_lab/runs/<run>/`. Left out:
- the 21 GB of trained models and predictions
- the Statcast season files, which are MLB's data
- my FanGraphs export, which is FanGraphs' data

`data_download/loadstatcast.R` rebuilds the Statcast files. With them, any run can be re-trained from its recipe with `run_experiment()`.

## Running things in RStudio

The project opens in this top folder, but each part runs from its own folder:

```r
setwd("pitch_lab")       # then:
source("lab.R")          # loads the lab and prints where things stand
```

To download more Statcast data, `setwd("data_download")` and run `loadstatcast.R`. It writes `statcast_<year>.rds` there, so move new season files into `pitch_lab/data/` afterwards.
