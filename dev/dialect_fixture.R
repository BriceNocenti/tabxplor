# PURPOSE: writes the reference tables of the tab_md() Markdown dialect, target "slides".
# ROLE: the fixture txtheme's `tableaux.lua` tests read (mdbooks dev/presentation/tableaux.md § 6),
#   regenerated from the package rather than typed, so the filter is tested on what tabxplor writes.
# USAGE: Rscript dev/dialect_fixture.R ~/github/txtheme/tests/testthat/fixtures/dialecte.md
#   (from the package root; loads the live source). Rerun it when the dialect changes.
# KEY CONSTRAINTS:
#   - forcats::gss_cat, year 2014 only, French: the shapes the filter must read (one row x one
#     column variable, two column variables, two row variables, a tab_var, a diff with intervals,
#     a spread that kept one level, a regression with its base estimates).
#   - Run with the source loaded (devtools::load_all), so the fixture follows the working tree.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1L) stop("usage: Rscript dev/dialect_fixture.R <output.md>")
out <- args[[1L]]

suppressMessages(devtools::load_all(".", quiet = TRUE))

d14 <- forcats::gss_cat |>
  dplyr::filter(year == 2014) |>
  dplyr::mutate(dplyr::across(where(is.factor), forcats::fct_drop))
dtv <- forcats::gss_cat |>
  dplyr::filter(year == 2014) |>
  dplyr::mutate(age_grp = cut(age, c(17, 44, 89), labels = c("18-44 ans", "45-89 ans"))) |>
  dplyr::filter(!is.na(age_grp))

md <- function(t) as.character(tab_md(t, target = "slides", lang = "fr", clipboard = FALSE,
                                      print = FALSE))

cases <- list(
  "1. Une variable de ligne, une variable de colonne (diff)" =
    tab(d14, race, marital, pct = "row", color = "diff"),
  "2. Deux variables de colonne" =
    tab(d14, marital, c(race, partyid), pct = "row", color = "diff"),
  "3. Deux variables de ligne" =
    tab(d14, c(race, partyid), marital, pct = "row", color = "diff"),
  "4. Une variable de groupe (tab_vars)" =
    tab(dtv, race, marital, age_grp, pct = "row", color = "diff"),
  "5. Ecarts avec intervalles de confiance" =
    tab(d14, race, marital, pct = "row", color = "diff", display = "est_ci"),
  "6. Un etalement (spread_vars) qui garde une modalite" =
    tab(dtv, race, marital, age_grp, pct = "row", color = "diff", spread_vars = age_grp,
        totaltab = "table", n = "no") |>
    dplyr::select(race, dplyr::starts_with("Married")),
  "7. Une regression" =
    tab_reg(dtv, tvhours ~ race + marital + age_grp)
)

txt <- unlist(lapply(names(cases), function(h) c(paste0("## ", h), "", md(cases[[h]]), "")))
writeLines(txt, out, useBytes = TRUE)
message("wrote ", out)
