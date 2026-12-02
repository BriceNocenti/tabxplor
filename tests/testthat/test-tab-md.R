# PURPOSE: the markdown exporter, and that pandoc reads what it writes.
# ROLE: the shipped CONTRACT for R/tab_md.R -- a failure here is a user-visible change.
#   The exhaustive sweep around it lives in dev/tests/testthat/.
# See: CLAUDE.md section "Testing" (what belongs in which suite).

# === SECTION: the markdown exporter ===============================================================

withr::local_options(lifecycle_verbosity = "quiet", .local_envir = testthat::teardown_env())



gss <- fx_gss()


# === SECTION: Basic output ====================================================

tabs <- tab(gss, race, marital, pct = "row")

md <- tab_md(tabs, print = FALSE)


testthat::test_that("tab_md returns a character string with print=FALSE", {
  testthat::expect_type(md, "character")
  testthat::expect_length(md, 1)
  testthat::expect_gt(nchar(md), 0)
})


# === SECTION: the markdown object =================================================================
# `tabxplor_md` is the twin of tab_html()'s `tabxplor_kable`: a rendered string that knows how to
# present itself in either medium. It is what makes options(tabxplor.print = "md") branch-free.

testthat::test_that("tab_md() returns a tabxplor_md that stays an ordinary character", {
  testthat::expect_s3_class(md, "tabxplor_md")
  testthat::expect_true(is.character(md))
  testthat::expect_type(md, "character")
  # every ordinary use of the string is untouched
  testthat::expect_gt(nchar(md), 0)
  testthat::expect_length(strsplit(md, "\n")[[1]], length(strsplit(unclass(md), "\n")[[1]]))
  testthat::expect_type(tab_pipe(tabs), "character")
})

testthat::test_that("print = NULL cats at the console and hands the object over while knitting", {
  # outside a render: cat(), invisibly
  out <- utils::capture.output(res <- tab_md(tabs, css = FALSE))
  testthat::expect_gt(length(out), 3L)
  testthat::expect_s3_class(res, "tabxplor_md")
  # while knitting: nothing cat, the OBJECT -- a cat() would land in a verbatim block
  withr::local_options(knitr.in.progress = TRUE)
  out2 <- utils::capture.output(res2 <- tab_md(tabs, css = FALSE))
  testthat::expect_length(out2, 0L)
  testthat::expect_s3_class(res2, "tabxplor_md")
  testthat::expect_true(isTRUE(all.equal(unclass(res), unclass(res2))))
})

testthat::test_that("knit_print.tabxplor_md hands the markdown over raw", {
  testthat::skip_if_not_installed("knitr")
  out <- knitr::knit_print(tab_md(tabs, print = FALSE, css = FALSE))
  testthat::expect_s3_class(out, "knit_asis")
  testthat::expect_true(grepl("|--", out, fixed = TRUE))
})

# *The option's own doc, and EXPORT_ARGS$css, both name tab_md() -- but its `css` was a hard TRUE.*
testthat::test_that("css takes its default from tabxplor.tab_kable_css, as tab_html() does", {
  testthat::expect_true(grepl("<style>", tab_md(tabs, print = FALSE), fixed = TRUE))
  withr::with_options(list(tabxplor.tab_kable_css = FALSE),
    testthat::expect_false(grepl("<style>", tab_md(tabs, print = FALSE), fixed = TRUE)))
  # ...and the alias is read first, exactly as tx_option() promises
  withr::with_options(list(tabxplor.kable_css = FALSE),
    testthat::expect_false(grepl("<style>", tab_md(tabs, print = FALSE), fixed = TRUE)))
  # an explicit argument still wins over both
  withr::with_options(list(tabxplor.tab_kable_css = FALSE),
    testthat::expect_true(grepl("<style>", tab_md(tabs, print = FALSE, css = TRUE), fixed = TRUE)))
})

testthat::test_that("a chunk's tab.cap is the caption when the call gives none", {
  testthat::skip_if_not_installed("knitr")
  withr::local_options(knitr.in.progress = TRUE)
  oc <- knitr::opts_current$get()
  withr::defer(knitr::opts_current$restore(oc))
  knitr::opts_current$set(tab.cap = "From the chunk")
  testthat::expect_true(grepl(": From the chunk",
                              tab_md(tabs, print = FALSE, css = FALSE), fixed = TRUE))
  # an explicit caption wins
  testthat::expect_true(grepl(": Mine",
                              tab_md(tabs, print = FALSE, css = FALSE, caption = "Mine"),
                              fixed = TRUE))
})


testthat::test_that("tab_md output contains pipe-delimited markdown table", {
  lines <- strsplit(md, "\n")[[1]]

  # Must have pipe-delimited lines
  pipe_lines <- lines[grepl("\\|", lines)]
  testthat::expect_gt(length(pipe_lines), 2)  # header + separator + data

  # Must have a separator line with dashes and colons
  separator <- lines[grepl("^\\|[-:| ]+\\|$", lines)]
  testthat::expect_gte(length(separator), 1)
})


# === SECTION: Bold references =================================================

md_bold <- tab_md(tabs, bold_references = TRUE, print = FALSE)


md_no <- tab_md(tabs, bold_references = FALSE, print = FALSE)


# === SECTION: Grouped tables ==================================================
gss_sub <- gss |> dplyr::filter(year %in% c(2000, 2014))

tabs_sub <- tab(gss_sub, race, marital, year, pct = "row")


testthat::test_that("tab_md works with tab_vars (grouped tables)", {
  md <- tab_md(tabs_sub, print = FALSE)

  testthat::expect_type(md, "character")
  testthat::expect_gt(nchar(md), 0)
  # Should contain separator lines between groups
  lines <- strsplit(md, "\n")[[1]]
  testthat::expect_gt(length(lines), nrow(tabs_sub) + 2)
})


# === SECTION: File output =====================================================

testthat::test_that("tab_md writes to file when file argument provided", {
  
  tmp <- tempfile(fileext = ".md")
  on.exit(unlink(tmp))

  tab_md(tabs, file = tmp, print = FALSE)
  testthat::expect_true(file.exists(tmp))
  content <- readLines(tmp)
  testthat::expect_gt(length(content), 0)
  testthat::expect_true(any(grepl("\\|", content)))
})


# Phase 20h: the prepared starwars fixture, built ONCE at top level -- where the file-level
# lifecycle line above actually bites (testthat re-enables the warning inside every
# test_that()). It was written verbatim in each block below.
sw_prepared <- dplyr::starwars |>
  tab_prepare("sex", "hair_color", "eye_color", "mass", "gender",
              other_if_less_than = 5)


# === SECTION: Alignment and structure =========================================

testthat::test_that("tab_md alignment: numbers right (---:), labels default (no colon)", {
  md <- tab_md(tabs, print = FALSE, css = FALSE)
  lines <- strsplit(md, "\n")[[1]]
  sep_idx <- which(grepl("^\\|[-:| ]+\\|$", lines) & grepl("-", lines))
  testthat::expect_length(sep_idx, 1)
  testthat::expect_true(grepl("-:", lines[sep_idx]))
  testthat::expect_match(lines[sep_idx], "^[|]-+[|]")        # the levels column: no colon
})


testthat::test_that("tab_md pipe grid lines have same number of pipes", {

  md <- tab_md(tabs, bold_references = FALSE, print = FALSE)
  lines <- strsplit(md, "\n")[[1]]
  pipe_lines <- lines[grepl("^\\|", lines)]

  # Phase 13c-iii: the col_var spanning-NAME header row (above the level header) is a visual title that
  # merges cells, so it has fewer pipes by design. Check the pipe GRID -- the level header + alignment
  # separator + data rows (from the separator's preceding line onward) -- which stays equal-width.
  sep  <- which(grepl("^\\|[-: |]+$", pipe_lines))[1]
  grid <- pipe_lines[seq.int(sep - 1L, length(pipe_lines))]
  pipe_counts <- purrr::map_int(grid, ~ lengths(regmatches(., gregexpr("\\|", ., perl = TRUE))))
  testthat::expect_true(length(unique(pipe_counts)) == 1,
                        label = "all grid pipe lines have same number of pipes")
})


# === SECTION: colour spans (Phase 10f) ========================================

tabs_col <- tab(gss, race, marital, pct = "row", color = "diff")
# a COMPOSITE display is what puts an aside beside the primary token -- the shape the span must not
# swallow, and the one every width case below is measured on.
tabs_comp <- dplyr::mutate(tabs_col,
                           dplyr::across(dplyr::where(is_fmt), ~ set_display(., "{pct} ({n})")))


testthat::test_that("coloured table emits pandoc bracketed spans with slot classes", {
  md <- tab_md(tabs_col, print = FALSE)
  testthat::expect_true(grepl("]{.", md, fixed = TRUE))          # a span exists
  testthat::expect_true(grepl("[{ ]\\.(p|m)[1-4][} ]", md))      # a text-channel slot class
  # Phase 13d: classes name a palette SLOT (1-4 over / 1-4 under), never a break value, so the
  # stylesheet is table-independent. Nothing may reintroduce a break-derived name.
  testthat::expect_false(grepl("[{ ]\\.(p|m)[0-9]{2}", md))      # no .p20 / .m10
  testthat::expect_false(grepl("[{ ]\\.(sd|x|d|b)", md))         # no .sd0_2 / .x2 / .d2 / .b1
  # Phase 13d: an uncoloured cell gets NO span (the `.n` neutral is gone) -- alignment is padding's job.
  testthat::expect_false(grepl("[{ ]\\.n[}]", md))
})


testthat::test_that("color = FALSE yields plain markdown (no spans)", {
  md <- tab_md(tabs_col, color = FALSE, print = FALSE)
  testthat::expect_false(grepl("]{.", md, fixed = TRUE))
})


testthat::test_that("the colour span stops at the primary token, and the aside stays plain", {
  # THE CELL'S RENDERING STOPS AT ITS PRIMARY TOKEN -- the rule html states and md now applies.
  md <- tab_md(tabs_comp, print = FALSE)
  # the span CLOSES before the aside (the separator is a nbsp, so html cannot break the pair)
  testthat::expect_match(md, "\\]\\{\\.[pm][0-9][^}]*\\}[ \u00a0]\\(")
  testthat::expect_false(grepl("\\[[^]]*\\([^)]*\\)[^]]*\\]\\{", md))  # no aside inside a span

  # the stars FOLLOW the span, bare: they say how sure, the colour says how big
  st <- tab_md(tab(gss, race, marital, pct = "row", color = "diff", stars = TRUE), print = FALSE,
               css = FALSE)
  cells <- grep("^[|]", strsplit(unclass(st), "\n")[[1]], value = TRUE)
  testthat::expect_true(any(grepl("\\]\\{\\.[pm][0-9][^}]*\\}[*]+", cells)))
  testthat::expect_false(any(grepl("[*]\\]\\{", cells)))                   # never inside a span
  testthat::expect_false(any(grepl("\\\\[*]", cells)))                    # bare in the cells
  testthat::expect_match(st, "\\\\[*]")                                  # escaped in the footer

  # the documented opt-out reaches md too
  withr::with_options(list(tabxplor.color_whole_cell = TRUE), {
    whole <- tab_md(tabs_comp, print = FALSE)
    testthat::expect_match(whole, "\\([^)]*\\)[ ]*\\]\\{\\.[pm][0-9]")
  })
})


testthat::test_that("every pipe line has its pipes at the same raw columns", {
  # the dialect pads each cell WHOLE to its column's width: what lines up in the raw file is the
  # pipes, coloured or not, composite or not.
  for (tb in list(tabs_col, tabs_comp, tab(gss, c(race, marital), relig, pct = "row", color = "diff"))) {
    ln <- grep("^[|]", strsplit(unclass(tab_md(tb, print = FALSE)), "\n")[[1]], value = TRUE)
    pos <- lapply(ln, function(l) gregexpr("(?<!\\\\)[|]", l, perl = TRUE)[[1]])
    testthat::expect_length(unique(vapply(pos, paste, character(1), collapse = ",")), 1L)
  }
})


testthat::test_that("caption renders a pandoc caption line", {
  md <- tab_md(tabs_col, caption = "My caption", print = FALSE)
  testthat::expect_true(grepl("\n: My caption", md, fixed = TRUE))
})



# === SECTION: Phase 14f -- the output must be VALID PANDOC ==============================

# THE test this file was missing. Every assertion here was green while pandoc rejected the table
# outright: tabxplor emitted the col_var name as a SECOND HEADER ROW, which pipe tables do not have,
# so pandoc gave up and rendered a line-block plus a paragraph of pipes. Nothing looked at the render.
md_pandoc_html <- function(md) {
  f <- withr::local_tempfile(fileext = ".md")
  writeLines(md, f)
  out <- suppressWarnings(system2("pandoc", c(shQuote(f), "-t", "html"),
                                  stdout = TRUE, stderr = FALSE))
  paste(out, collapse = "\n")
}


testthat::test_that("tab_md() output is valid pandoc: it renders as a real <table>", {
  testthat::skip_if(Sys.which("pandoc") == "", "pandoc not on PATH")
  cases <- list(
    "one col_var"    = tab(gss, marital, race, pct = "row"),
    "two col_vars"   = tab(gss, marital, c(race, relig), pct = "row"),
    "coloured"       = tab(gss, marital, c(race, relig), pct = "row", color = "diff"),
    "tab_vars"       = tab(gss, marital, race, year, pct = "row"),
    "numeric col_var"= tab(gss, marital, c(race, tvhours), pct = "row"),
    "no col_var name"= tab(gss, marital, race, pct = "row")
  )
  for (nm in names(cases)) {
    md <- tab_md(cases[[nm]], print = FALSE,
                 var_names = if (identical(nm, "no col_var name")) "rows" else "both")
    h  <- md_pandoc_html(md)
    testthat::expect_match(h, "<table", label = nm)
    # the two symptoms of a table pandoc refused. ⚠ the marker is pandoc's own ELEMENT, not the bare
    # word: `h` carries our inlined stylesheet, where "line-block" is a substring of `display:inline-block`.
    testthat::expect_false(grepl('class="line-block"', h, fixed = TRUE), label = nm)
    testthat::expect_false(grepl("|:--", h, fixed = TRUE), label = nm)
    # every data cell really became a cell
    testthat::expect_gt(lengths(regmatches(h, gregexpr("<td", h)))[[1]], nrow(cases[[nm]]))
  }
})


testthat::test_that("a pipe in a label is escaped, not a spurious cell", {
  d <- gss; levels(d$marital)[1] <- "yes | no"
  # css = FALSE: the plain grammar with ASCII spaces (the styled default makes label spaces
  # non-breaking, tested separately).
  md <- tab_md(tab(d, marital, race, pct = "row"), print = FALSE, color = FALSE, css = FALSE)
  testthat::expect_match(md, "yes \\| no", fixed = TRUE)
  # every body row still has the same number of cells as the header
  lines <- strsplit(md, "\n")[[1]]
  ncell <- function(l) lengths(regmatches(l, gregexpr("(?<!\\\\)[|]", l, perl = TRUE)))
  testthat::expect_true(all(ncell(lines[grepl("^[|]", lines)]) == ncell(lines[1])))
})


# === SECTION: the label columns -- name once, italic, not bold (Phase 14i) ===

testthat::test_that("a merged table names each row-variable ONCE, italic, not bold", {
  # Phase 14i regression: 14d made tab_compact() correctly record tab_vars = character(0), which
  # SILENCED md's tab_vars-gated blanking loop -- so the row-variable name printed on every row.
  md <- tab_md(tab(gss, c(race, marital), relig, pct = "row"), print = FALSE, color = FALSE)
  lines <- strsplit(md, "\n")[[1]]
  testthat::expect_length(grep("*race*", lines, fixed = TRUE), 1L)
  testthat::expect_length(grep("*marital*", lines, fixed = TRUE), 1L)
  # italic (it marks a NAME, like the col_var row), never bold -- even on a bold reference row
  testthat::expect_no_match(md, "**race**", fixed = TRUE)
  testthat::expect_no_match(md, "**marital**", fixed = TRUE)
  # the literal "row_var" header is gone
  testthat::expect_no_match(lines[[1]], "row_var", fixed = TRUE)
})


testthat::test_that("var_names = 'cols' / 'none' drops the row-variable name column", {
  merged <- tab(gss, c(race, marital), relig, pct = "row")
  for (vn in c("cols", "none")) {
    # css = FALSE: plain labels keep ASCII spaces ("Never married"); the styled default makes them
    # non-breaking.
    md <- tab_md(merged, print = FALSE, color = FALSE, var_names = vn, css = FALSE)
    testthat::expect_no_match(md, "*race*", fixed = TRUE, label = vn)
    testthat::expect_no_match(md, "*marital*", fixed = TRUE, label = vn)
    testthat::expect_match(md, "Never married", fixed = TRUE, label = vn)   # the levels stay
  }
  testthat::expect_match(tab_md(merged, print = FALSE, color = FALSE, var_names = "rows", css = FALSE),
                         "*race*", fixed = TRUE)
})


# === SECTION: Phase 14m-iii -- taming the host in rendered markdown ============
# Findings 9/10: in a Bootstrap/Quarto host the host draws a black line under every row and md's dash
# separators / spacer columns leak as ugly cells. A STYLED table (coloured, or css = TRUE) now carries
# the fenced div + blank-row separators tab_css() collapses to 1px rules; a plain table stays byte-clean.

# A fully-blank pipe row: only pipes, spaces and the col_var spacer. It is what pandoc renders as a
# <tr> of :empty <td>s, the hook the css collapse keys on.
md_blank_rows <- function(md) {
  lines <- strsplit(md, "\n")[[1]]
  body  <- grep("^[|]", lines, value = TRUE)              # pipe rows only (skip legend / :::)
  body[grepl("^[| ]+$", body) & !grepl("[-:]", body)]     # all-space cells, not the delimiter
}


testthat::test_that("format = \"html\" carries the host reset + the md-only rules; \"md\" omits them", {
  css <- tab_css(style_tag = FALSE)                              # format = "html"
  # THE HOST RESET is medium-agnostic: it must reach the html engine, where `.tabxplor-tab` IS the
  # <table> and a `.tabxplor-tab table ...` selector never matches. That asymmetry is what left a
  # Bootstrap border under every row of a pkgdown-rendered table.
  reset <- ".tabxplor-tab th,.tabxplor-tab td{border-width:0;}"
  testthat::expect_match(css, reset, fixed = TRUE)
  testthat::expect_no_match(css, ".tabxplor-tab table td,.tabxplor-tab table th{border-width",
                            fixed = TRUE)
  testthat::expect_match(css, "tr:not(:has(td:not(:empty)))", fixed = TRUE)     # blank-row rule
  testthat::expect_match(css, ".tabxplor-tab table td:empty", fixed = TRUE)     # spacer collapse
  # the reset reads first, before every rule that redraws over it (it loses on specificity anyway)
  testthat::expect_lt(regexpr(reset, css, fixed = TRUE),
                      regexpr(".tabxplor-tab thead th{", css, fixed = TRUE))
  # the chrome-free flavour omits all three
  bare <- tab_css(format = "md", style_tag = FALSE)
  testthat::expect_no_match(bare, reset, fixed = TRUE)
  testthat::expect_no_match(bare, "tr:not(:has", fixed = TRUE)
})


# === SECTION: the dialect (mdbooks dev/presentation/tableaux.md section 6) ======================
# The contract txtheme's filter and mdbooks' grammar read. Each test names one reading rule.

md_pipe_lines <- function(md) grep("^[|]", strsplit(unclass(md), "\n")[[1]], value = TRUE)
md_cells <- function(l) trimws(strsplit(sub("^[|]", "", sub("[|]$", "", l)), "(?<!\\\\)[|]",
                                        perl = TRUE)[[1]])
md_is_blank <- function(l) all(!nzchar(md_cells(l)))
gss14 <- gss |> dplyr::filter(year == 2014)

testthat::test_that("no no-break or figure space anywhere, in either target", {
  bad <- "[\u00a0\u2007\u202f]"
  shapes <- list(tab(gss14, race, marital, pct = "row", color = "diff"),
                 tab(gss14, c(race, relig), marital, pct = "row", color = "diff"),
                 tab(gss14, marital, c(race, relig), pct = "row", color = "diff"),
                 tab(gss |> dplyr::filter(year %in% c(2000, 2014)), race, marital, year,
                     pct = "row", color = "diff"),
                 dplyr::mutate(tabs_comp))
  for (t in shapes) for (tg in c("page", "slides")) {
    md <- tab_md(t, target = tg, print = FALSE, clipboard = FALSE, lang = "fr")
    testthat::expect_false(grepl(bad, md, perl = TRUE), label = tg)
  }
})

testthat::test_that("the column-variable names sit on the header line, the modalities below", {
  md <- tab_md(tab(gss14, marital, c(race, relig), pct = "row"), print = FALSE, css = FALSE,
               var_names = "both")
  ln <- md_pipe_lines(md)
  hd <- md_cells(ln[[1]])
  testthat::expect_true(all(c("*race*", "*relig*") %in% hd))
  testthat::expect_true(all(hd[nzchar(hd)] %in% c("*race*", "*relig*")))   # only names there
  body1 <- md_cells(ln[[3]])
  testthat::expect_identical(body1[[1]], "marital")                        # the corner
  testthat::expect_true(all(c("Other", "Black", "**Total**") %in% body1))
  testthat::expect_true(md_is_blank(ln[[4]]))                              # closes the header
  # without names, the header line holds the modalities and nothing closes it
  sl <- md_pipe_lines(tab_md(tab(gss14, race, marital, pct = "row"), target = "slides",
                             print = FALSE, clipboard = FALSE, lang = "en"))
  testthat::expect_identical(md_cells(sl[[1]])[[1]], "race")
  testthat::expect_true("Married" %in% md_cells(sl[[1]]))
  testthat::expect_false(md_is_blank(sl[[3]]))
})

testthat::test_that("several row variables: a right-aligned label column, one group each", {
  md <- tab_md(tab(gss14, c(race, relig), marital, pct = "row"), print = FALSE, css = FALSE)
  ln <- md_pipe_lines(md)
  testthat::expect_match(ln[[2]], "^[|]-+:[|]-+[|]")                       # `--:`, then the levels
  testthat::expect_identical(md_cells(ln[[1]])[1:2], c("", ""))           # no "levels" header
  lab <- unname(vapply(ln[-(1:2)], function(l) md_cells(l)[[1]], character(1)))
  testthat::expect_identical(lab[nzchar(lab)], c("*race*", "*relig*"))
  # the empty row closing the header, one between the groups, one before the shared reference row
  blanks <- which(vapply(ln, md_is_blank, logical(1)))
  testthat::expect_length(blanks, 3L)
  last <- md_cells(ln[[length(ln)]])
  testthat::expect_identical(last[1:2], c("", "**Total**"))
  testthat::expect_length(grep("**Total**", ln, fixed = TRUE), 2L)        # its row + the column
})

testthat::test_that("a tab_var level names its group, each group keeps its reference row", {
  g <- gss |> dplyr::filter(year %in% c(2000, 2014))
  ln <- md_pipe_lines(tab_md(tab(g, race, marital, year, pct = "row"), print = FALSE, css = FALSE,
                             lang = "fr"))
  lab <- unname(vapply(ln[-(1:2)], function(l) md_cells(l)[[1]], character(1)))
  testthat::expect_identical(lab[nzchar(lab)], c("*2000*", "*2014*"))
  # each total keeps the build's own label, whatever the language: the reader takes "Total ..."
  ref <- unname(vapply(ln[-(1:2)], function(l) md_cells(l)[[2]], character(1)))
  testthat::expect_identical(ref[grepl("**", ref, fixed = TRUE)],
                             c("**Total 2000**", "**Total 2014**", "**Total Ensemble**"))
})

testthat::test_that("bold is on the reference LABELS only, never in a cell", {
  md <- tab_md(tab(gss14, race, marital, pct = "row", color = "diff"), print = FALSE, css = FALSE,
               lang = "fr")
  ln <- md_pipe_lines(md)
  cells <- unlist(lapply(ln[-2], function(l) md_cells(l)[-1]))
  bold  <- cells[grepl("**", cells, fixed = TRUE)]
  testthat::expect_identical(bold, "**Total**")                            # the column header
  testthat::expect_identical(md_cells(ln[[length(ln)]])[[1]], "**Total**")
})

testthat::test_that("in a fixed-width font, a column's digits end together, and so do its counts", {
  for (tg in c("page", "slides")) {
    ln <- md_pipe_lines(tab_md(tabs_comp, target = tg, print = FALSE, css = FALSE, clipboard = FALSE,
                               lang = "fr"))
    body <- ln[-(1:2)]
    body <- body[!vapply(body, md_is_blank, logical(1))]
    raw <- lapply(body, function(l) strsplit(l, "(?<!\\\\)[|]", perl = TRUE)[[1]][-1])
    for (j in 2:length(raw[[1]])) {
      col <- vapply(raw, `[[`, character(1), j)
      if (!any(grepl("%", col))) next
      pct <- vapply(gregexpr("%", col), `[[`, integer(1), 1L)   # the primary's %
      testthat::expect_length(unique(pct[pct > 0]), 1L)
      cls <- regexpr(")", col, fixed = TRUE)                     # the count, right-aligned
      testthat::expect_length(unique(cls[cls > 0]), 1L)
    }
  }
})

testthat::test_that("an ungraded cell of a coloured column is grey ({.g1}), never an anchor", {
  ln <- md_pipe_lines(tab_md(tabs_col, target = "slides", print = FALSE, clipboard = FALSE,
                             lang = "fr"))
  body <- ln[-(1:2)]
  testthat::expect_true(any(grepl("]{.g1}", body, fixed = TRUE)))
  tot <- body[grepl("**Total**", body, fixed = TRUE)]
  testthat::expect_false(grepl("]{.", tot, fixed = TRUE))                  # the total row: anchors
  plain <- md_pipe_lines(tab_md(tabs_col, color = FALSE, print = FALSE, clipboard = FALSE))
  testthat::expect_false(any(grepl("{.g1}", plain, fixed = TRUE)))
  nocol <- md_pipe_lines(tab_md(tab(gss14, race, marital, pct = "row"), print = FALSE,
                                clipboard = FALSE))
  testthat::expect_false(any(grepl("{.g", nocol, fixed = TRUE)))          # no colour, no grey
})

testthat::test_that("a spread keeps a level's sub-populations together, a spacer before its total", {
  g <- gss |> dplyr::filter(year %in% c(2000, 2014))
  sp <- tab(g, race, marital, year, pct = "row", color = "diff", spread_vars = year,
            totaltab = "table", n = "no")
  one <- md_pipe_lines(tab_md(dplyr::select(sp, race, dplyr::starts_with("Married")),
                              target = "slides", print = FALSE, clipboard = FALSE, lang = "fr"))
  testthat::expect_length(gregexpr("|-|", one[[2]], fixed = TRUE)[[1]], 1L)  # before Ensemble only
  testthat::expect_identical(utils::tail(md_cells(one[[1]]), 1L), "**Ensemble**")
  all <- md_pipe_lines(tab_md(sp, target = "slides", print = FALSE, clipboard = FALSE, lang = "fr"))
  hd <- md_cells(all[[1]])
  testthat::expect_true(any(grepl("Married", hd[nzchar(hd)])))              # the levels' names line
})

testthat::test_that("a thin spacer column between blocks and before the reference, none after labels", {
  ln <- md_pipe_lines(tab_md(tab(gss14, marital, c(race, relig), pct = "row"), print = FALSE,
                             css = FALSE))
  testthat::expect_length(gregexpr("|-|", ln[[2]], fixed = TRUE)[[1]], 2L)
  testthat::expect_true(all(lengths(regmatches(ln[-2], gregexpr("| |", ln[-2], fixed = TRUE))) >= 2L))
  one <- md_pipe_lines(tab_md(tab(gss14, race, marital, pct = "row"), print = FALSE, css = FALSE))
  testthat::expect_length(gregexpr("|-|", one[[2]], fixed = TRUE)[[1]], 1L)  # before Total only
  testthat::expect_no_match(one[[2]], "^[|]-+[|]-[|]")                        # not after the labels
})

testthat::test_that("the slides footer: plain labelled lines, one paragraph, placeholders to fill", {
  t  <- tab(gss14, race, marital, pct = "row", color = "diff")
  md <- unclass(tab_md(t, target = "slides", lang = "fr", print = FALSE, clipboard = FALSE,
                       reading = TRUE))
  testthat::expect_false(grepl(":::", md, fixed = TRUE))                    # no div
  testthat::expect_false(grepl("<style>", md, fixed = TRUE))
  foot <- strsplit(md, "\n")[[1]]
  foot <- foot[seq(max(grep("^[|]", foot)) + 2L, length(foot))]
  testthat::expect_identical(sub(" : .*$", "", foot),
                             c("Lecture", "Champ", "Source", "Note", "Rep\u00e8res de couleur"))
  testthat::expect_false(any(grepl("**", foot, fixed = TRUE)))               # labels never bold
  testthat::expect_false(any(grepl("\\\\$", foot)))                          # no hard break
  testthat::expect_match(foot[[4]], "pourcentages en ligne", fixed = TRUE)
  testthat::expect_match(foot[[5]], "[+5]{.p1}", fixed = TRUE)
  testthat::expect_match(foot[[5]], "[-5]{.m1}", fixed = TRUE)
  # Champ and Source come from the table's own notes when it has them
  t2 <- tab(gss14, race, marital, pct = "row", subtext = c("Champ : adultes.", "Source : GSS."))
  f2 <- unclass(tab_md(t2, target = "slides", lang = "fr", print = FALSE, clipboard = FALSE))
  testthat::expect_match(f2, "\nChamp : adultes.\nSource : GSS.\nNote : ", fixed = TRUE)
  testthat::expect_false(grepl("\u2026", f2, fixed = TRUE))
})

testthat::test_that("French numbers; the chi2 rows become a Note sentence", {
  t  <- tab(gss14, race, marital, pct = "row", test = TRUE)
  fr <- unclass(tab_md(t, print = FALSE, css = FALSE, lang = "fr"))
  testthat::expect_match(fr, "[|] +43 % [|]")
  testthat::expect_match(fr, "100 % (2 538)", fixed = TRUE)
  testthat::expect_false(grepl("pvalue", fr, fixed = TRUE))                # no test row
  testthat::expect_match(fr, "Chi2[^:]* : p < 0,001, V de Cram", perl = TRUE)
  en <- unclass(tab_md(t, print = FALSE, css = FALSE, lang = "en"))
  testthat::expect_match(en, "[|] +43% [|]")
  m  <- unclass(tab_md(tab(gss14, race, tvhours), print = FALSE, css = FALSE, lang = "fr"))
  testthat::expect_match(m, "[0-9],[0-9]")
})

testthat::test_that("Quarto's pandoc reads each of the five dialect shapes as a Table", {
  pandoc <- "/opt/quarto/bin/tools/x86_64/pandoc"
  testthat::skip_if_not(file.exists(pandoc), "Quarto's pandoc not installed")
  g <- gss |> dplyr::filter(year %in% c(2000, 2014))
  shapes <- list(tab(gss14, race, marital, pct = "row", color = "diff"),
                 tab(gss14, marital, c(race, relig), pct = "row", color = "diff"),
                 tab(gss14, c(race, relig), marital, pct = "row", color = "diff"),
                 tab(g, race, marital, year, pct = "row", color = "diff"),
                 tab(gss14, race, marital, pct = "row", color = "diff", display = "est_ci"),
                 tab(gss14, race, marital, pct = "row", color = "diff", stars = TRUE),
                 tab_reg(gss14 |> dplyr::filter(!is.na(tvhours)), tvhours, c(marital, race)))
  for (k in seq_along(shapes)) {
    md  <- tab_md(shapes[[k]], target = "slides", lang = "fr", print = FALSE, clipboard = FALSE)
    nat <- system2(pandoc, c("-f", "markdown-smart", "-t", "native"), input = unclass(md),
                   stdout = TRUE)
    testthat::expect_match(nat[[1]], "^\\[ Table", label = paste("shape", k))
    testthat::expect_true(any(grepl("^, Para", nat)), label = paste("footer", k))
    # the bare stars after a value stay text in every reader: each one comes back in a Str (the
    # dialect's own `*name*` and `**Total**` are emphasis by design, and leave no star behind)
    body <- md_pipe_lines(md)
    marks <- gsub("(?<=[|] )\\s*[*]{1,2}[^*|]*[^*|\\s][*]{1,2}(?=\\s*[|])", "", body, perl = TRUE)
    runs <- regmatches(marks, gregexpr("(?<=[0-9%}\\])])[*]+(?=\\s|$)", marks, perl = TRUE))
    n_md <- sum(nchar(unlist(runs)))
    for (fmt in c("markdown-smart", "commonmark_x", "gfm")) {
      tb  <- system2(pandoc, c("-f", fmt, "-t", "native"), input = body, stdout = TRUE)
      str <- unlist(regmatches(tb, gregexpr('Str "[^"]*"', tb)))
      testthat::expect_identical(sum(nchar(gsub("[^*]", "", str))), n_md, label = paste(fmt, k))
    }
  }
  reg <- md_pipe_lines(tab_md(shapes[[length(shapes)]], target = "slides", print = FALSE,
                              clipboard = FALSE))
  testthat::expect_true(any(grepl("[}][*]+", reg)))              # the regression's stars, by default
})

testthat::test_that("the page's div keeps a blank line inside each fence", {
  md <- strsplit(unclass(tab_md(tab(gss14, race, marital, pct = "row", color = "diff"),
                                print = FALSE, css = FALSE, clipboard = FALSE)), "\n")[[1]]
  open <- grep("^::: [{]", md); close <- grep("^:::$", md)
  testthat::expect_identical(md[[open + 1L]], "")
  testthat::expect_identical(md[[close - 1L]], "")
})

testthat::test_that("tab_css(format = 'cells'): the cell classes alone, light and dark", {
  css <- tab_css(theme = "auto", format = "cells", style_tag = FALSE)
  testthat::expect_false(grepl("tabxplor-tab", css, fixed = TRUE))
  for (cl in c(".p1", ".m4", ".o1", ".u4", ".g1", ".g2"))
    testthat::expect_match(css, paste0(cl, "{"), fixed = TRUE)
  testthat::expect_match(css, "{font-weight:bold;}", fixed = TRUE)          # the bold baseline
  testthat::expect_match(css, "prefers-color-scheme: dark", fixed = TRUE)
  testthat::expect_match(css, "body.quarto-dark .p1", fixed = TRUE)
  testthat::expect_false(grepl("@media print", css, fixed = TRUE))          # slides print in colour
  testthat::expect_match(tab_css(format = "cells", style_tag = FALSE, print_rules = TRUE),
                         "@media print", fixed = TRUE)
})

testthat::test_that("a multi-line subtext keeps every line, in every medium", {
  for (st in c("Champ : un.\nSource : deux.", "Champ : un.\r\nSource : deux.")) {
    t <- tab(gss14, race, marital, pct = "row", subtext = st)
    testthat::expect_identical(tabxplor:::footer_label_split("Champ : un.\nSource : deux.")[[2]],
                               " : un.\nSource : deux.")
    md <- unclass(tab_md(t, print = FALSE, css = FALSE))
    testthat::expect_match(md, "**Champ** : un.\\\n**Source** : deux.", fixed = TRUE)
    html <- unclass(tab_html(t))
    testthat::expect_match(html, "<b>Source</b>", fixed = TRUE)
    txt <- tab_footer_text(t)
    testthat::expect_true(all(c("Champ : un.", "Source : deux.") %in% txt))
  }
  # a block placeholder on its own line of a `\n` string still claims the layout
  testthat::expect_true(tabxplor:::footer_claims_layout("Note.\n<legend>"))
})

testthat::test_that("on a slide, a regression's automatic title is not written: the slide names it", {
  d <- gss14 |> dplyr::filter(!is.na(tvhours))
  t <- suppressMessages(tab_reg(d, tvhours ~ race))
  caption_lines <- function(md) grep("^: ", strsplit(unclass(md), "\n")[[1]], value = TRUE)
  testthat::expect_length(caption_lines(tab_md(t, target = "slides", print = FALSE, clipboard = FALSE)), 0L)
  testthat::expect_length(caption_lines(tab_md(t, target = "page", print = FALSE, clipboard = FALSE)), 1L)
  own <- tab_md(t, target = "slides", caption = "Mon titre", print = FALSE, clipboard = FALSE)
  testthat::expect_identical(caption_lines(own), ": Mon titre")
})
