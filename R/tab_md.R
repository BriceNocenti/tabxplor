# PURPOSE: the Markdown exporter -- a pipe table written in a small DIALECT, colours as pandoc spans.
# ROLE: a backend over tab_export_prep(), beside the html engine and tab_xl(). Its output is read by
#   pandoc, by tab_css()'s `:has()` rules (target "page"), by txtheme's `tableaux.lua` filter and by
#   mdbooks' presentation grammar (target "slides"): the dialect is a CONTRACT with all four.
# THE DIALECT (mdbooks dev/presentation/tableaux.md section 6), four reading rules:
#   - `*Italic*` on the HEADER LINE = the column variables' names, each in the first cell of its
#     block; the first BODY row then holds the modalities (the row variable in its corner, the
#     reference column's label), and one empty row closes the header. Without names, the header line
#     holds the modalities directly and no row closes it.
#   - `*Italic*` in a first column with an empty header and a `--:` delimiter = the LABEL column: a
#     row variable's name (merged row_vars) or a tab_vars level, on the first row of its group.
#   - `**Bold**` on a LABEL (never in a cell) = the reference row / column, labelled as the table
#     labels it ("Total", "Total 2000"; the reader also takes "Ensemble").
#   - An entirely empty row = a horizontal rule; an empty `| |` column (`|-|`) = a vertical rule,
#     between column blocks (different variables, or a spread's levels) and before a total column.
# KEY CONSTRAINTS:
#   - WARNING: ASCII SPACES ONLY, everywhere -- no U+00A0, no U+2007, no U+202F. An empty cell must be
#     `:empty` for tab_css() and empty for the filter, and mdbooks refuses a no-break space in a `.md`.
#     A single sanitising pass at the end (md_ascii_spaces) catches what a shared builder still writes.
#   - Padding aligns the pipes AND, inside a value column, every TOKEN (the primary value, each aside
#     in brackets before or after it): read in a fixed-width font, the digits of a column end on one
#     character column and so do its counts in brackets, a span's markup counting as spaces in a cell
#     without one (md_align_tokens). Pandoc folds the spaces, so nothing that renders reads it.
#   - A COLOURED cell wraps its PRIMARY TOKEN in `[...]{.class}` (the marks it wears inside, an aside
#     after it plain), the rule html states. Significance stars follow the span, uncoloured and
#     UNESCAPED (`[+1,0]{.p2}***`): a run of `*` glued to a value and followed by a space or the end
#     of the cell can only close an emphasis, and a pipe table's cells are parsed one by one, so
#     Pandoc, CommonMark and GFM all keep it literal (checked); the footer's star key is escaped.
#     In a coloured column, an ungraded cell
#     that is no anchor wraps it in `{.g1}`, the grey tab_html() gives it. The class names are
#     palette- and theme-INDEPENDENT slots, which tab_css() maps.
#   - The two targets write the SAME table; only what surrounds it differs: "page" keeps the
#     `::: {.tabxplor-tab}` div and its stylesheet, "slides" writes the bare table, then its footer
#     as plain `Label : ...` lines (Lecture, Champ, Source, Note, Repères de couleur) that mdbooks
#     recognises.
#   - A crosstab's chi2 rows never enter the grid (tab_export_prep(test_rows = FALSE)): they are a
#     `Note:` sentence. A regression's fit block is part of its table and stays.
#   - tab_md() RETURNS A `tabxplor_md`, the twin of tab_html()'s `tabxplor_kable`: a string that knows
#     how to present itself in either medium (print() cats it, knit_print() hands it over raw).
# See: CLAUDE.md section "tabxplor architecture" (exports and rendering); R/tab-css.R (the classes).

#' Render a table as Markdown
#'
#' @description
#' The Markdown exporter behind \code{\link{tab_export}}: `tab_export(x, format = "md")` calls this.
#' It writes a pipe table that reads as text: the column variables' names in italics on the header
#' line, the reference row and column labelled in bold, an empty row or a thin empty column where a
#' rule falls, and each coloured value in a pandoc span (`[40 %]{.m1}`); in a coloured column, a
#' value with no difference to show is grey (`[22 %]{.g1}`), as in \code{\link{tab_html}}. Read in a
#' fixed-width font, the digits of a column end together, and so do its counts or intervals.
#'
#' A table spread over a variable (`spread_vars`) carries a block of counts: `tab(..., n = "no")`
#' leaves it out. Too small a sub-population is best left out before the table is made
#' (`dplyr::filter()` before \code{\link{tab}}).
#'
#' @eval tab_args_rd("tab_md")
#' @param bold_references Set the label of the reference/total row and column in bold
#'   (`**Total**`, as the table labels it). The cells themselves are never bold.
#' @param special_formatting Passed to \code{\link[=format.tabxplor_fmt]{format()}}.
#'   When `TRUE`, shows "ref:" prefix on diff reference cells, "mean:" on ctr
#'   totals, sigma on means.
#' @param subtext Print the footer lines below the table (`FALSE` writes the table alone).
#' @param theme Colour palette selector (as in \code{\link{tab_html}}); it only affects the CSS
#'   emitted by `css = TRUE` / \code{\link{tab_css}}, since the span *class names* are palette- and
#'   theme-independent. Accepts `"auto"` (follow the reader's colour scheme).
#' @param caption Optional table caption, rendered as a pandoc caption line `: caption` (captions only
#'   the first table of a list).
#' @param title `r lifecycle::badge("deprecated")` Renamed to `caption`.
#' @param col_var_names `r lifecycle::badge("deprecated")` Replaced by `var_names`:
#'   `col_var_names = FALSE` is `var_names = "rows"` (or `"none"`).
#' @param css Prepend an inline `<style>` block so the exported markdown is self-contained and
#'   renders coloured and compact on its own (default, from
#'   \code{getOption("tabxplor.tab_kable_css")}). Set `FALSE` inside an `.Rmd`/`.qmd` document once
#'   the host page brings the stylesheet (or call \code{\link{tab_css}} once at the top for the
#'   whole document) -- otherwise the `<style>` block is duplicated per table. Ignored when
#'   `target = "slides"`.
#' @param target What the table is written for. `"page"` (the default, from
#'   \code{getOption("tabxplor.md_target")}) wraps a styled table in a `::: {.tabxplor-tab}` div
#'   with its stylesheet, its footer lines joined by hard breaks. `"slides"` writes the bare table,
#'   to paste into a presentation's notes: no div, no stylesheet, the column-variable names only
#'   where there are several column variables (or several levels of a spread), no automatic
#'   regression title, and a footer of plain `Label : ...` lines --
#'   `Champ`, `Source` (from `subtext`, else a `...` placeholder to fill), `Note`, and the colour key
#'   (`Colours`, translated).
#' @param stars Show the significance stars the table carries (a regression's, by default), after
#'   the colour span, uncoloured. `NULL` (default) is `TRUE`; `FALSE` drops them.
#' @param reading Add a `Lecture : ...` (reading) placeholder line to the footer of a `"slides"`
#'   table, to fill by hand.
#' @param clipboard Copy output to clipboard via \code{clipr::write_clip()} (requires \pkg{clipr}).
#'   `NULL` (default): only for `target = "slides"` in an interactive session.
#' @param file Path to write the markdown to a file. `NULL` (default) skips.
#' @param print By default (`NULL`), `cat()` the markdown and return it invisibly -- except while a
#'   document is being knitted, where the object is returned instead, so the chunk emits raw markdown
#'   rather than a verbatim block. `TRUE` or `FALSE` forces either.
#' @param ... Retired arguments, accepted and ignored with a deprecation message since 2.0.0
#'   (`color_type`, `html_24_bit`): colour is a CSS class, and exports are always 24-bit.
#'   Anything else is an error naming the argument you meant, as it already was in [tab()].
#'
#' @return A \code{tabxplor_md}: the markdown as a character string, which prints as the text it is
#'   and reaches a knitted document raw.
#' @export
#'
#' @examples
#' \donttest{
#' tab(forcats::gss_cat, race, marital, pct = "row") |> tab_md()
#' tab(forcats::gss_cat, race, marital, pct = "row", color = "difference") |> tab_md()
#' tab(forcats::gss_cat, race, marital, pct = "row", color = "difference") |>
#'   tab_md(target = "slides", lang = "fr", clipboard = FALSE)
#' }
# === SECTION: the entry point ======================================================================

tab_md <- function(tabs,
                   bold_references = TRUE,
                   special_formatting = TRUE,
                   wrap_rows = NULL,
                   subtext = TRUE,
                   color = TRUE,
                   color_legend = TRUE,
                   lang = NULL,
                   theme = NULL,
                   caption = NULL,
                   transpose = FALSE,
                   var_names = NULL,
                   css = NULL,
                   target = NULL,
                   stars = NULL,
                   reading = FALSE,
                   clipboard = NULL,
                   file = NULL,
                   print = NULL,
                   title = lifecycle::deprecated(),
                   col_var_names = lifecycle::deprecated(),
                   ...) {
  tx_export_dots(rlang::list2(...), "tab_md", rlang::caller_env())
  .cb <- push_color_breaks(tabs); on.exit(pop_color_breaks(.cb), add = TRUE)
  target <- rlang::arg_match0(as.character(target %||% tx_option("md_target"))[1],
                              c("page", "slides"), "target")
  slides <- identical(target, "slides")
  css    <- !slides && (if (is.null(css)) isTRUE(tx_option("tab_kable_css")) else isTRUE(css))
  stars  <- if (is.null(stars)) TRUE else isTRUE(stars)
  # cat() is a console convenience; while knitting, the OBJECT is the answer -- knit_print() emits it
  # raw, where a cat() would land in a verbatim block.
  print <- if (is.null(print)) !tx_knitting() else isTRUE(print)
  clipboard <- if (is.null(clipboard)) slides && interactive() && !tx_knitting() else isTRUE(clipboard)
  # A knitr chunk's `tab.cap` is the caption when the call gives none -- read here rather than as a
  # default argument, so knitr can stay a Suggest (tx_knitr_opt() answers NULL outside a render).
  caption <- caption %||% tx_knitr_opt("tab.cap")
  if (lifecycle::is_present(title)) {
    lifecycle::deprecate_soft("2.0.0", "tab_md(title)", "tab_md(caption)")
    caption <- title
  }
  # DESIGN: on a slide the title already says the question, so the column-variable names line is
  # written only where it tells two blocks apart (several column variables).
  if (slides && is.null(var_names)) var_names <- md_slides_var_names(tabs)
  # `col_var_names` (md-only) generalised to the shared `var_names`, which also governs the row-variable
  # name and is honoured by every exporter. FALSE drops the col side of whatever `var_names` asks for,
  # so the two compose rather than fight.
  if (lifecycle::is_present(col_var_names)) {
    lifecycle::deprecate_soft("2.0.0", "tab_md(col_var_names)", "tab_md(var_names)")
    if (!isTRUE(col_var_names)) {
      var_names <- resolve_export_opts(var_names = var_names)$var_names
      var_names <- if (identical(var_names, "cols")) "none" else
                   if (identical(var_names, "both")) "rows" else var_names
    }
  }
  # `allow_auto`: markdown carries a stylesheet (css = TRUE / tab_css()), so it can follow the reader's
  # colour scheme -- the spans themselves are theme-independent (only the CSS differs).
  o <- resolve_export_opts(theme = theme, color = color, color_legend = color_legend,
                           transpose = transpose,
                           var_names = var_names, allow_auto = TRUE, tabs = tabs)
  theme <- o$theme; color <- o$color; color_legend <- o$color_legend

  # a single tab (or a mergeable list) renders as ONE table; a non-mergeable list renders each table
  # one-after-another (list_method = TRUE), keeping its own tab_vars sub-tables (drop_tab_vars = FALSE).
  # "colors" in `compute` fills the per-cell slots fmt_col_ann() carries -> md_render_one() renders them.
  compute <- "refs"
  if (bold_references) compute <- c(compute, "bold")
  if (color) compute <- c(compute, "colors")
  # a table carrying subordinate tables (meta$footer_tabs) enters as the LIST it means, so the same
  # list path renders them under it -- one pipe table after another (tx_with_footer_tabs).
  tabs_x    <- tx_with_footer_tabs(tabs)
  tabs_list <- if (is.data.frame(tabs_x) || !is.list(tabs_x)) list(tabs_x) else tabs_x
  prep <- tab_export_prep(tabs_x, backend = "md", drop_tab_vars = FALSE, wrap = NULL,
                          compute = compute, transpose = o$transpose,
                          theme = theme, var_names = o$var_names, list_method = TRUE,
                          color_legend = color_legend, lang = lang, what = "tab_md()",
                          test_rows = FALSE)

  # WARNING: the POSITION, never imap()'s `i` -- a NAMED list makes `i` the name and `i == 1` silently
  # FALSE on every table, so the caption is dropped with no error. Same trap as xl_check_images().
  parts   <- purrr::map_chr(seq_along(prep$tables), function(i) {
    rd  <- prep$tables[[i]]
    # user caption= applies to the FIRST table. DESIGN: on a slide the slide's title names the table,
    # so a regression's automatic title ("Linear regression: y by x") is not written: it doubled
    # the slide's title (the model is said in the Note line).
    user_cap <- if (i == 1L) caption else NULL
    cap <- if (slides) user_cap %||% rd$caption else rd_caption(rd, user_cap)
    txt <- md_render_one(rd, special_formatting = special_formatting, wrap_rows = wrap_rows,
                         subtext = subtext, color = color, lang = lang, title = cap,
                         theme = theme, target = target, stars = stars, reading = reading,
                         bold_references = bold_references)
    # the NOTES this table carries -- a character grid, and the regression's observed curves where the
    # base-count cell cannot hold them -- as pipe tables of their own below its footer.
    for (nt in footer_notes(tabs_list[[i]], "md"))
      txt <- paste(c(txt, "", note_md(nt)), collapse = "\n")
    txt
  })
  md_text <- md_ascii_spaces(paste(parts, collapse = "\n\n"))

  # a STYLED page table is wrapped in a pandoc fenced div: pandoc emits a BARE `<table>` for a pipe
  # table, which none of tab_css()'s `.tabxplor-tab ...` rules can reach, so `::: {.tabxplor-tab}` is
  # the hook every selector needs. The div is DECOUPLED from `<style>`: a table is styled when it is
  # coloured OR `css = TRUE`, so the "one tab_css() per document" workflow reaches a coloured
  # `tab_md(css = FALSE)` too. A plain uncoloured table gets no div, and a slide never does.
  any_color <- any(vapply(prep$tables, function(x) isTRUE(x$roles$has_color), logical(1)))
  if (!slides && (any_color || isTRUE(css)))
    # a blank line inside each fence: a table glued to one is what markdownlint flags (MD058)
    md_text <- paste0("::: {", paste0(".", c("tabxplor-tab", tx_palette_class(theme)),
                                      collapse = " "), "}\n\n", md_text, "\n\n:::")
  if (isTRUE(css)) {
    md_text <- paste0(tab_css(theme = theme, format = "html", style_tag = TRUE), "\n\n", md_text)
  }

  if (!is.null(file)) writeLines(md_text, file)
  if (clipboard) {
    if (isTRUE(tx_need_pkg("clipr", "Copying to the clipboard", severity = "inform")) &&
        clipr::clipr_available()) {
      clipr::write_clip(md_text)
      if (slides) cli::cli_inform(c("v" = "Table copied to the clipboard."))
    }
  }
  md_text <- new_tabxplor_md(md_text)
  if (print) {
    print(md_text)
    return(invisible(md_text))
  }
  md_text
}

# "rows" (the row variable in the corner) unless the table has several column variables, or a spread
# that kept several levels of one, whose blocks only their names tell apart -- then "both".
md_slides_var_names <- function(tabs) {
  t1 <- if (is.data.frame(tabs) || !is.list(tabs) || !length(tabs)) tabs else tabs[[1L]]
  cv <- tryCatch(as.character(tab_get_vars(t1, "col_vars")$col_vars),
                 error = function(e) character(0))
  lv <- tryCatch(md_spread_levels(t1), error = function(e) NULL)
  if (sum(is_real_col_var(cv)) > 1L || length(unique(lv[nzchar(lv)])) > 1L) "both" else "rows"
}

# After a spread, the level each column belongs to, its sub-population suffix ("_2014") removed;
# NULL when the table is no spread. A spread names a column by its sub-population, so the level is
# what groups its columns into blocks.
md_spread_levels <- function(tab) {
  if (!is.data.frame(tab)) return(NULL)
  is_lvl <- vapply(tab, function(col) is_fmt(col) && nzchar(get_col_group(col)), logical(1))
  grp <- vapply(tab, function(col) if (is_fmt(col)) get_col_group(col) else "", character(1))
  if (length(unique(grp[is_lvl])) < 2L) return(NULL)
  nms <- names(tab)
  ifelse(is_lvl & endsWith(nms, paste0("_", grp)),
         substr(nms, 1L, nchar(nms) - nchar(grp) - 1L), ifelse(is_lvl, nms, ""))
}


# === SECTION: the markdown object ==================================================================
# The twin of `tabxplor_kable` (R/tab-render-html.R): a rendered string that knows how to present
# itself in either medium. Its two methods are the whole of what `options(tabxplor.print = "md")`
# needs -- see the router in R/tab_classes.R.

#' @keywords internal
#' @noRd
new_tabxplor_md <- function(x) structure(x, class = c("tabxplor_md", "character"))

#' Printing method for a markdown table
#' @param x A \code{tabxplor_md}, as returned by \code{\link{tab_md}}.
#' @param ... Unused.
#' @return \code{x}, invisibly.
#' @export
#' @keywords internal
print.tabxplor_md <- function(x, ...) {
  cat(unclass(x), "\n")
  invisible(x)
}

# No `meta =`: markdown carries no html dependency (there are no tooltips), and the `<style>` block
# of `css = TRUE` is part of the text itself.
#' @exportS3Method knitr::knit_print
knit_print.tabxplor_md <- function(x, ...) {
  knitr::asis_output(paste0(as.character(x), "\n\n"))
}


# === SECTION: the pipe-table renderer ==============================================================

# a frame that cannot be read as a tabxplor table still has to come out as markdown, so it comes out
# as a plain pipe table -- numbers right, everything else left, the only alignment a pipe table has.
md_plain_pipe <- function(df) {
  df   <- as.data.frame(df, stringsAsFactors = FALSE)
  num  <- vapply(df, is.numeric, logical(1))
  body <- lapply(df, function(x) format(x, trim = TRUE, justify = "none"))
  w    <- pmax(nchar(names(df), type = "width"),
               vapply(body, function(x) max(0L, nchar(x, type = "width")), integer(1)))
  pad  <- function(x, i) tx_pad(x, w[i], side = if (num[i]) "left" else "right")
  row  <- function(cells) paste0("|", paste(cells, collapse = "|"), "|")
  rule <- vapply(seq_along(df), function(i)
    if (num[i]) paste0(strrep("-", w[i] - 1L), ":") else paste0(":", strrep("-", w[i] - 1L)),
    character(1))
  lines <- c(row(vapply(seq_along(df), function(i) pad(names(df)[i], i), character(1))), row(rule))
  if (nrow(df))
    lines <- c(lines, vapply(seq_len(nrow(df)), function(r)
      row(vapply(seq_along(df), function(i) pad(body[[i]][r], i), character(1))), character(1)))
  paste(lines, collapse = "\n")
}

# Renders ONE prepared table (`rd`, from tab_export_prep) to a markdown string in the dialect (see the
# file header) -- tab_md() joins the parts and handles the div, file, clipboard and print.
md_render_one <- function(rd, special_formatting = TRUE, wrap_rows = NULL, subtext = TRUE,
                          color = TRUE, lang = NULL, title = NULL, theme = NULL,
                          target = "page", stars = TRUE, reading = FALSE,
                          bold_references = TRUE) {
  if (isTRUE(rd$vars$degrade)) {
    if (isTRUE(rd$vars$notify)) tab_degrade_inform(rd$vars)
    return(md_plain_pipe(rd$tab))
  }
  slides <- identical(target, "slides")
  lg     <- legend_resolve_lang(lang)
  tabs   <- rd$tab
  nr     <- nrow(tabs); nc <- ncol(tabs); nms <- names(tabs)
  src    <- if (is.null(rd$color_src)) tabs else rd$color_src
  is_reg <- isTRUE(tryCatch(tab_is_reg(src), error = function(e) FALSE))

  num <- unname(rd$roles$fmt_mask) | nms %in% names(rd$ann)       # a transposed grid has no fmt
  label_cols <- unname(rd$roles$label_cols)
  label_cols <- label_cols[!is.na(label_cols) & label_cols <= nc]
  label_runs <- rd$roles$label_runs[!is.na(unname(rd$roles$label_cols)) &
                                      unname(rd$roles$label_cols) <= nc]
  totrows <- rd$roles$totrows %||% integer(0)
  totcols <- unname(rd$roles$totcols %||% integer(0))
  lvl_col <- rd$roles$row_var_col %||% integer(0)
  # a label is text: escape what pandoc would read as a cell edge, emphasis or math. Its "1-" codes
  # go with the `tabxplor.cleannames` option, as in every other output.
  lbl <- function(x) {
    x <- as.character(x); x[is.na(x)] <- ""
    md_escape_text(x)
  }

  # --- the cells ----------------------------------------------------------------------------------
  cells <- matrix("", nr, nc)
  dash_used <- FALSE
  fr <- identical(lg, "fr")
  for (j in seq_len(nc)) {
    col <- tabs[[j]]
    if (j %in% label_cols) next
    if (is_fmt(col)) {
      # WARNING: an empty cell IS a rule in the dialect, so a missing value is written as a dash --
      # on a crosstab's graded rows only (a regression grid is sparse by construction).
      v <- md_fmt_cells(col, rd$ann[[nms[j]]], stars = stars,
                        special_formatting = special_formatting,
                        theme = if (isTRUE(color)) theme else NULL, fr = fr, grey = isTRUE(color),
                        dash_rows = if (!is_reg) get_row_kind(col) %in% c("data", "total"))
      if (isTRUE(attr(v, "dash_used"))) dash_used <- TRUE
      cells[, j] <- v
    } else if (num[j]) {
      cells[, j] <- md_char_cells(col, rd$ann[[nms[j]]], fr = fr)
    } else {
      v <- lbl(col)
      if (!is.null(wrap_rows)) v <- tx_str_trunc(v, wrap_rows)
      cells[, j] <- v
    }
  }
  # the reference label is the build's own -- "Total", "Total 2000", "Total Ensemble" -- (the user's
  # `tabxplor.total_names` included): the reader takes a label opening on Total or Ensemble, and
  # every reference row is bold.
  if (length(lvl_col) == 1L) {
    unnamed <- totrows[!nzchar(cells[totrows, lvl_col])]
    cells[unnamed, lvl_col] <- lbl(tab_total_names()[["row"]])
    bold_rows <- if (bold_references) union(rd$bold_rows %||% integer(0), totrows) else integer(0)
    bold_rows <- bold_rows[nzchar(cells[bold_rows, lvl_col])]
    cells[bold_rows, lvl_col] <- paste0("**", cells[bold_rows, lvl_col], "**")
  }

  # --- rows: groups, the shared total, the rules ------------------------------------------------
  new_group <- rd$roles$new_group %||% nr
  grp  <- vapply(seq_len(nr), function(i) sum(new_group < i) + 1L, integer(1))
  keep <- rep(TRUE, nr)
  # DESIGN: merged row variables describe ONE population, so their identical Total rows are said once,
  # at the end, in a group of their own. Totals that differ (a variable's own missing values) stay
  # with their block.
  if (isTRUE(rd$vars$compacted) && !length(rd$vars$tab_vars) && length(totrows) >= 2L) {
    sig <- apply(cells[totrows, num, drop = FALSE], 1L, paste, collapse = "\r")
    if (length(unique(sig)) == 1L) {
      keep[utils::head(totrows, -1L)] <- FALSE
      grp[utils::tail(totrows, 1L)] <- max(grp) + 1L
    }
  }
  # a group made only of totals (the shared Total, the tab_vars' total table) names no variable.
  tot_only <- vapply(split(seq_len(nr), grp), function(r) all(r[keep[r]] %in% totrows), logical(1))

  # the LABEL column: each variable's name / tab_var level, italic, on its group's first row.
  lab <- NULL
  if (length(label_cols)) {
    lab <- character(nr)
    for (k in seq_along(label_cols)) {
      show <- label_runs[[k]]$show
      v    <- lbl(tabs[[label_cols[k]]])
      on   <- show & nzchar(v)
      lab[on] <- ifelse(nzchar(lab[on]), paste(lab[on], paste0("*", v[on], "*")), paste0("*", v[on], "*"))
    }
    lab[tot_only[as.character(grp)]] <- ""
    # the name moves to the group's first KEPT row
    for (g in unique(grp)) {
      r <- which(grp == g)
      first_named <- r[nzchar(lab[r])][1L]
      first_kept  <- r[keep[r]][1L]
      if (!is.na(first_named) && !is.na(first_kept) && first_named != first_kept) {
        lab[first_kept] <- lab[first_named]; lab[first_named] <- ""
      }
    }
  }

  # --- columns: the label column, then the grid, a thin spacer between blocks -------------------
  grid_cols <- setdiff(seq_len(nc), label_cols)
  blocks    <- rd$roles$col_blocks
  if (length(blocks) != nc) blocks <- seq_len(nc)
  # DESIGN: a rule separates VARIABLES. After a spread every column is a block of its own (its
  # sub-population), so the blocks are re-cut by level: the columns of one level, side by side, are
  # that level's sub-populations and take no rule between them; the total sub-population
  # ("Ensemble") takes one before it, as a total column does.
  spread_lv <- md_spread_levels(tabs)
  spread_tot <- integer(0)
  if (!is.null(spread_lv)) {
    cv_of  <- vapply(tabs, function(col) if (is_fmt(col)) paste(get_col_var(col), collapse = "\r")
                     else "", character(1))
    blocks <- cumsum(c(TRUE, utils::head(paste(cv_of, spread_lv), -1L) !=
                            utils::tail(paste(cv_of, spread_lv), -1L)))
    spread_tot <- which(vapply(tabs, function(col) is_fmt(col) && identical(get_col_group(col),
                                 tab_total_names()[["tab"]]), logical(1)))
  }
  spacer_after <- vapply(seq_along(grid_cols), function(k) {
    j <- grid_cols[k]; nx <- grid_cols[k + 1L]
    !is.na(nx) && num[j] && num[nx] &&
      (blocks[j] != blocks[nx] || nx %in% totcols || nx %in% spread_tot)
  }, logical(1))

  # --- the header -------------------------------------------------------------------------------
  cvh <- rd$col_var_header
  modal <- rep("", nc)
  bold_hdr <- if (bold_references)
    union(c(totcols, spread_tot), which(nms %in% (rd$bold_cols %||% character(0)))) else integer(0)
  for (j in grid_cols) {
    if (num[j]) {
      h <- lbl(cvh$clean[j] %||% nms[j])
      if (j %in% bold_hdr && nzchar(h)) h <- paste0("**", h, "**")
      modal[j] <- h
    } else if (length(lvl_col) == 1L && j == lvl_col && isTRUE(rd$vars$compacted)) {
      modal[j] <- ""                                         # merged row_vars: no single name
    } else {
      modal[j] <- md_escape_text(cvh$clean[j] %||% "")
    }
  }
  names_line <- rep("", nc)
  if (!is.null(cvh$label) && any(nzchar(cvh$label[num]))) {
    runs <- tab_header_runs(cvh$label, cvh$group)
    at <- 1L
    for (r in seq_along(runs$labels)) {
      if (nzchar(runs$labels[r]) && num[at])
        names_line[at] <- paste0("*", md_escape_text(fmt_col_block(runs$labels[r],
                                                                    runs$groups[r])$label), "*")
      at <- at + runs$spans[r]
    }
  }
  has_names <- any(nzchar(names_line))

  # --- assemble the logical rows ----------------------------------------------------------------
  row_cells <- function(v, l = "") c(if (!is.null(lab)) l, v[grid_cols])
  blank     <- row_cells(rep("", nc))
  header    <- if (has_names) row_cells(names_line) else row_cells(modal)
  body <- list()
  if (has_names) body <- c(body, list(row_cells(modal)), list(blank))
  tb_top <- rd$roles$totblock_top %||% integer(0)
  if (is.logical(tb_top)) tb_top <- which(tb_top)
  prev <- NA_integer_
  for (i in which(keep)) {
    rule <- !is.na(prev) && (grp[i] != grp[prev] || (is.null(lab) && i %in% tb_top))
    if (rule) body <- c(body, list(blank))
    body <- c(body, list(row_cells(cells[i, ], if (!is.null(lab)) lab[i] else "")))
    prev <- i
  }

  # --- widths, alignment, lines -----------------------------------------------------------------
  align <- c(if (!is.null(lab)) "label", ifelse(num[grid_cols], "right", "left"))
  spacer <- c(if (!is.null(lab)) FALSE, spacer_after)
  all_rows <- c(list(header), body)
  w <- vapply(seq_along(align), function(k)
    max(1L, vapply(all_rows, function(r) nchar(r[k], type = "width"), integer(1))), integer(1))
  line <- function(r) {
    out <- character(0)
    for (k in seq_along(r)) {
      out <- c(out, paste0(" ", tx_pad(r[k], w[k], if (align[k] == "left") "right" else "left"), " "))
      if (spacer[k]) out <- c(out, " ")
    }
    paste0("|", paste(out, collapse = "|"), "|")
  }
  delim <- character(0)
  for (k in seq_along(align)) {
    d <- strrep("-", w[k] + 2L)
    if (align[k] != "left") d <- paste0(substr(d, 1L, w[k] + 1L), ":")
    delim <- c(delim, d, if (spacer[k]) "-")
  }
  all_lines <- c(line(header), paste0("|", paste(delim, collapse = "|"), "|"),
                 vapply(body, line, character(1)))

  # Optional caption -- a pandoc table caption line (numbered/cross-referenceable in Quarto).
  if (!is.null(title)) all_lines <- c(all_lines, "", paste0(": ", title))

  foot <- if (isTRUE(subtext))
    md_footer(rd, src, slides = slides, lang = lg, theme = theme, stars = stars,
              reading = reading, dash_used = dash_used, is_reg = is_reg) else character(0)
  if (length(foot)) {
    # WARNING: pandoc joins consecutive lines into ONE paragraph. A page keeps one line per note with
    # a `\` hard break; a slide's lines stay glued on purpose -- mdbooks splits them at each label.
    if (!slides && length(foot) > 1L) foot[-length(foot)] <- paste0(foot[-length(foot)], "\\")
    all_lines <- c(all_lines, "", foot)
  }
  paste(all_lines, collapse = "\n")
}


# === SECTION: one cell =============================================================================

# The cells of one fmt column, with their colour spans, aligned token by token. `format()` records
# where the PRIMARY token sits (`primary_from` / `primary_nchar`) and how long its stars or marks run
# (`suffix_nchar`): the span wraps the primary, with its marks (a publication palette's signal,
# `mark_nchar`); the stars follow it, uncoloured, and the asides before and after stay plain.
# `grey`: in a coloured column, a cell with no colour that is no anchor (a total, a reference, a row
# that states rather than grades: fmt_row_look()) wraps its primary token in `{.g1}`, tab_html()'s
# rule (R/tab-render-html.R), so every reader greys it. `dash_rows`: the rows whose empty cell is a
# missing value, written as a dash (an empty cell is a rule in the dialect).
md_fmt_cells <- function(col, a, stars, special_formatting, theme, fr, grey = FALSE,
                         dash_rows = NULL) {
  raw <- format(col, special_formatting = special_formatting, na = "", stars = stars,
                theme = theme, bold_split = TRUE, pad = " ", .ref = ann_ref(a))
  pn  <- attr(raw, "primary_nchar")
  pf  <- attr(raw, "primary_from")
  sfx <- attr(raw, "suffix_nchar") %||% 0L
  marks <- !is.null(attr(raw, "mark_nchar"))
  txt <- as.character(raw); txt[is.na(txt)] <- ""
  n   <- nchar(txt)
  lead <- n - nchar(sub("^\\s+", "", txt))
  if (is.null(pn)) {
    s <- lead + 1L; e <- n
  } else {
    s <- pf; e <- pmin(n, pf + pn - 1L + if (marks) sfx else 0L)
    none <- is.na(pn) | pn == 0L
    s[none] <- NA_integer_; e[none] <- NA_integer_
    if (color_whole_cell_opt()) { s[!none] <- lead[!none] + 1L; e[!none] <- n[!none] }
  }
  attr <- md_span_attrs(a, length(txt))
  if (isTRUE(grey) && !is.null(a) && (isTRUE(a$has_color) || isTRUE(a$has_bgc))) {
    anchor <- a$anchor %||% a$ref_alltot %||% logical(length(txt))
    attr[!nzchar(attr) & !anchor & nzchar(trimws(txt))] <- "{.g1}"
  }
  st   <- if (marks) 0L else sfx
  toks <- lapply(seq_along(txt), function(i) md_cell_tokens(txt[i], attr[i], s[i], e[i], fr, st))
  miss <- vapply(toks, is.null, logical(1)) & (dash_rows %||% FALSE)
  toks[miss] <- list(list(pre = character(0), L = "", V = "\u2014", R = "", S = "",
                          post = character(0)))
  structure(md_align_tokens(toks), dash_used = any(miss))
}

# a transposed grid's cells are already strings: the span, where there is one, wraps the whole value.
md_char_cells <- function(col, a, fr) {
  txt  <- as.character(col); txt[is.na(txt)] <- ""
  attr <- md_span_attrs(a, length(txt))
  md_align_tokens(lapply(seq_along(txt), function(i)
    md_cell_tokens(txt[i], attr[i], 1L, nchar(txt[i]), fr)))
}

# the "{.p3 .o2}" attribute of every cell of a column ("" = no span), from the prep's palette slots.
md_span_attrs <- function(a, n) {
  slot <- function(v) {
    if (is.null(v)) return(integer(n))
    stopifnot(length(v) == n)        # a wrong length would silently uncolour, so it is asserted
    v
  }
  ts <- slot(a$text_slot); bs <- slot(a$bg_slot)
  vapply(seq_len(n), function(i) md_span_attr(ts[i], bs[i]), character(1))
}

# The pandoc bracketed-span attribute for ONE cell: "{.p3 .o2}" / "{.p3}" / "{.o2}" / "" (uncoloured).
# The class names come from the shared slot vocabulary (tx_slot_class, R/tab-css.R), so a markdown
# span and an html <td> name the same class and ONE stylesheet (tab_css()) styles both.
md_span_attr <- function(text_slot, bg_slot) {
  parts <- c(tx_slot_class("text", text_slot), tx_slot_class("bg", bg_slot))
  parts <- parts[nzchar(parts)]
  if (length(parts) == 0L) return("")
  paste0("{", paste0(".", parts, collapse = " "), "}")
}

# ONE cell as tokens: the asides before the primary (`pre`), the primary's text `V` with the span's
# opening `L` and closing `R` ("[" and "]{.p1}", or ""), its significance stars `S`, the asides after
# it (`post`), each piece escaped and (French) respelled. NULL for an empty cell. `st`: the width
# format() reserved for the stars after the primary. Without a recorded primary, the primary is the
# first piece that is no bracketed aside, and a run of stars closing it is its `S`.
md_cell_tokens <- function(txt, attr, s, e, fr, st = 0L) {
  if (!nzchar(trimws(txt))) return(NULL)
  if (is.na(s)) {
    pieces <- md_split_asides(txt)
    k <- which(!grepl("^[\\[(]", pieces, perl = TRUE))[1L]
    if (is.na(k)) k <- 1L
    pre <- pieces[seq_len(k - 1L)]; core <- pieces[[k]]; post <- pieces[-seq_len(k)]
  } else {
    core <- md_squeeze(substr(txt, s, e))
    pre  <- md_split_asides(substr(txt, 1L, s - 1L))
    post <- md_split_asides(substring(txt, e + 1L))
  }
  # DESIGN: the stars leave the span (they say how sure, not how big) and stay bare: glued to the
  # value's span and followed by a space or the cell's end, a `*` run can only close an emphasis,
  # and nothing in a cell opens one (file header).
  S <- ""
  if (st > 0L && !is.na(s)) {
    S    <- trimws(substr(txt, e + 1L, e + st))
    post <- md_split_asides(substring(txt, e + st + 1L))
  } else if (grepl("[^*\\s]\\*+$", core, perl = TRUE)) {
    S    <- sub("^.*?(\\*+)$", "\\1", core, perl = TRUE)
    core <- sub("\\*+$", "", core)
  }
  span <- nzchar(attr) && !is.na(s)
  list(pre = md_num_text(pre, fr), V = md_num_text(core, fr), L = if (span) "[" else "",
       R = if (span) paste0("]", attr) else "", S = S, post = md_num_text(post, fr))
}

# A run of text cut into its tokens: a bracketed aside, "(262)" or "[37;49]%", stands alone, and
# `format()`'s padding inside brackets ("(  262)", "(2-  4)") goes, since md_align_tokens() aligns.
md_split_asides <- function(x) {
  x <- md_squeeze(x)
  if (!nzchar(x)) return(character(0))
  strsplit(x, "(?<=[])])\\s+|\\s+(?=[[(])", perl = TRUE)[[1L]]
}
md_squeeze <- function(x) {
  x <- trimws(gsub("\\s{2,}", " ", x))
  x <- gsub("([\\[(]) +", "\\1", x, perl = TRUE)
  x <- gsub(" +([\\])])", "\\1", x, perl = TRUE)
  x <- gsub("; +", ";", x)
  gsub("([0-9])- +([0-9])", "\\1-\\2", x)                         # a padded count range "(2-  4)"
}

# The cells of one column, from their tokens, aligned for a reader in a fixed-width font: every token
# slot right-aligned to the column's widest -- the asides before the primary counted from it
# outwards, those after it from it onwards -- and the primary's span markup padded to the widest
# markup, so that a value without a span ends where the spanned values' digits end; the stars
# left-aligned after it, so they start on one column. The cells of a column then share one width,
# and line() pads them whole without moving a digit.
md_align_tokens <- function(toks) {
  have <- !vapply(toks, is.null, logical(1))
  out  <- rep("", length(toks))
  if (!any(have)) return(out)
  tk <- toks[have]
  w  <- function(x) if (length(x)) nchar(x, type = "width") else 0L
  npre  <- max(lengths(lapply(tk, `[[`, "pre")))
  npost <- max(lengths(lapply(tk, `[[`, "post")))
  pre_at  <- function(t, k) { n <- length(t$pre); if (n >= k) t$pre[[n - k + 1L]] else "" }
  post_at <- function(t, k) if (length(t$post) >= k) t$post[[k]] else ""
  wpre  <- vapply(seq_len(npre),  function(k) max(vapply(tk, function(t) w(pre_at(t, k)), 1L)), 1L)
  wpost <- vapply(seq_len(npost), function(k) max(vapply(tk, function(t) w(post_at(t, k)), 1L)), 1L)
  wLV <- max(vapply(tk, function(t) w(t$L) + w(t$V), 1L))
  wR  <- max(vapply(tk, function(t) w(t$R), 1L))
  wS  <- max(vapply(tk, function(t) w(t$S %||% ""), 1L))
  out[have] <- vapply(tk, function(t) {
    pre  <- vapply(rev(seq_len(npre)), function(k) tx_pad(pre_at(t, k), wpre[k], "left"), "")
    prim <- paste0(tx_pad(paste0(t$L, t$V), wLV, "left"), tx_pad(t$R, wR, "right"),
                   tx_pad(t$S %||% "", wS, "right"))
    post <- vapply(seq_len(npost), function(k) tx_pad(post_at(t, k), wpost[k], "left"), "")
    paste(c(pre, prim, post), collapse = " ")
  }, character(1))
  out
}

# a value's text as markdown: what pandoc would read as a cell edge, emphasis or math escaped (the
# stars are no longer in it: md_cell_tokens() set them apart), and in French the decimal comma and a
# space before `%` ("40 %", "12,5").
md_num_text <- function(x, fr) {
  x <- gsub("([*$|])", "\\\\\\1", x)
  if (isTRUE(fr)) {
    x <- gsub("([0-9])\\.([0-9])", "\\1,\\2", x)
    x <- gsub("([0-9\\]])%", "\\1 %", x, perl = TRUE)
  }
  x
}

# a label's text as markdown: what pandoc would read as a cell edge, emphasis or inline math.
md_escape_text <- function(x) gsub("([*$|])", "\\\\\\1", x)

# WARNING: the last line of defence of the ASCII-spaces rule (see the file header) -- a shared
# builder (a legend's name list, a figure-space pad) may still hand over a no-break or figure space.
md_ascii_spaces <- function(x) gsub("[\u00a0\u2007\u202f]", " ", x)

# === SECTION: the footer ===========================================================================

# The lines under the table, in reading order: Lecture (slides, on request), the table's own notes
# (Champ, Source, ...; on a slide a missing Champ / Source is a placeholder), Note (what the
# percentages are, the weighting, the model, the tests, what a dash means), Repères de couleur (the short
# legend). The template machinery of R/tab-footer.R builds every generated piece, so a table that
# lost its metadata loses the matching piece and nothing else.
md_footer <- function(rd, src, slides, lang, theme, stars, reading, dash_used, is_reg) {
  with_legend_lang(lang, function(lg) {
    colon <- if (identical(lg, "fr")) " : " else ": "
    label <- function(w) if (slides) paste0(w, colon) else paste0("**", w, "**", colon)
    # the user's own labels are bold on a page, plain on a slide (mdbooks reads `^Label :`).
    old <- options(tabxplor.subtext_bold_label = !slides); on.exit(options(old), add = TRUE)
    streams <- suppressWarnings(tab_footer_streams(
      src, style = "chips", lang = lg, subtext = rd$subtext,
      legend = isTRUE(rd$want_legend), theme = tx_palette_theme(theme),
      host = !isTRUE(rd$subordinate)))
    md   <- function(s) render_streams(list(s$tokens), "md", theme, TRUE)
    role <- vapply(streams, function(s) s$role, character(1))

    user <- vapply(streams[role == "subtext"], md, character(1))
    note <- if (is_reg) character(0) else md_pct_note(src)
    for (s in streams[role %in% c("weight", "reg", if (stars) "stars")]) note <- c(note, md(s))
    if (!is_reg) note <- c(note, md_test_note(src, lg))
    if (dash_used) note <- c(note, gettextf("%s: no observation", "\u2014"))

    # on a slide, a note with no label of its own joins the Note sentence.
    plain  <- vapply(user, function(l) gsub("\\*\\*", "", l), character(1))
    labs   <- vapply(plain, function(l) {
      sp <- footer_label_split(l)
      if (is.null(sp)) NA_character_ else tolower(trimws(sub("[ :]+$", "", sp[[1L]])))
    }, character(1))
    if (slides) { note <- c(user[is.na(labs)], note); user <- user[!is.na(labs)]; labs <- labs[!is.na(labs)] }

    out <- character(0)
    if (slides && isTRUE(reading)) out <- c(out, paste0(label(gettext("Reading")), "\u2026"))
    out <- c(out, user)
    if (slides) {
      if (!any(labs %in% c("champ", "field", "scope")))
        out <- c(out, paste0(label(gettext("Field")), "\u2026"))
      if (!any(labs %in% c("source", "sources")))
        out <- c(out, paste0(label(gettext("Source")), "\u2026"))
    }
    note <- sub("[.]\\s*$", "", trimws(note[nzchar(trimws(note))]))
    if (length(note)) out <- c(out, paste0(label(gettext("Note")), paste(note, collapse = ". "), "."))
    for (s in streams[role == "legend"]) {
      l <- md(s)
      # the chips are the classes alone: the palette's bold is the stylesheet's to draw.
      l <- gsub("\\*\\*(\\[[^]]*\\]\\{[^}]*\\})\\*\\*", "\\1", l)
      l <- gsub("\\*(\\[[^]]*\\]\\{[^}]*\\})\\*", "\\1", l)
      out <- c(out, paste0(label(gettext("Colours")), sub("[.]?$", ".", l)))
    }
    out
  })
}

# "row percentages" -- what the unit row used to say, now one Note sentence. Only where every
# percentage column agrees.
md_pct_note <- function(x) {
  pt <- unique(unlist(lapply(Filter(is_fmt, as.list(x)), function(col)
    tryCatch(get_pct_type(col), error = function(e) NA_character_))))
  pt <- pt[!is.na(pt) & pt != "none"]
  if (length(pt) != 1L) return(character(0))
  switch(pt,
         row      = gettext("row percentages"),
         col      = gettext("column percentages"),
         all      = ,
         all_tabs = gettext("percentages of the whole table"),
         character(0))
}

# The chi2 / ANOVA rows, as one sentence each: "Chi2: p < 0.001, Cramer's V = 0.18" -- with the
# column variable and the sub-population in brackets where there are several.
md_test_note <- function(x, lang) {
  tt <- tryCatch(get_test(x), error = function(e) NULL)
  if (is.null(tt) || !nrow(tt)) return(character(0))
  disp <- test_display_rows(tt, tab_anova(x))
  disp <- disp[!is.na(disp$pvalue), , drop = FALSE]
  if (!nrow(disp)) return(character(0))
  colon <- if (identical(lang, "fr")) " : " else ": "
  num   <- function(v, d) { s <- formatC(v, format = "f", digits = d)
                            if (identical(lang, "fr")) gsub(".", ",", s, fixed = TRUE) else s }
  gcols <- test_group_cols(disp)
  multi_var <- "var" %in% names(disp) && length(unique(stats::na.omit(disp$var))) > 1L
  multi_col <- length(unique(disp$col)) > 1L
  vapply(seq_len(nrow(disp)), function(i) {
    r     <- disp[i, , drop = FALSE]
    exact <- !is.null(r[["pvalue_exact"]]) && !is.na(r$pvalue_exact)
    word  <- if (exact) gettext("Fisher")
             else test_cell_label_weak(r$test, if (is.null(r[["min_e"]])) NA_real_ else r$min_e)
    scope <- c(if (multi_var) as.character(r$var), if (multi_col) as.character(r$col),
               vapply(gcols, function(g) as.character(r[[g]]), character(1)))
    scope <- scope[!is.na(scope) & nzchar(scope)]
    p     <- if (exact) r$pvalue_exact else r$pvalue
    ptxt  <- if (p < 0.001) paste0("p < ", num(0.001, 3)) else paste0("p = ", num(p, 3))
    es    <- if (!is.null(r[["effect_size"]]) && !is.na(r$effect_size))
      paste0(", ", test_es_measure(r$es_type), " = ", num(r$effect_size, 2)) else ""
    paste0(word %|NA|% "", if (length(scope)) paste0(" (", paste(scope, collapse = ", "), ")"),
           colon, ptxt, es)
  }, character(1))
}

`%|NA|%` <- function(a, b) if (is.null(a) || is.na(a)) b else a


#' Render a table as a plain pipe table
#'
#' @description
#' The markdown grid without the markup: one GFM pipe table, no colour spans, no footer and no
#' stylesheet. It is what the console prints under a table for each of its subordinate tables
#' (\code{\link{set_footer_tabs}}), the same shape a regression's \emph{shape table} takes there ---
#' a grid one can read as text and paste anywhere.
#'
#' It is \code{\link{tab_md}} with three arguments fixed, not a second renderer: a pipe table that
#' drifted from the markdown export would be a second answer to one question.
#'
#' @param tabs A \code{tabxplor_tab}, or a list of them.
#' @param ... Passed to \code{\link{tab_md}} --- `color = TRUE` brings the colour spans back,
#'   `subtext = TRUE` the footer.
#' @return A character vector, one element per line.
#' @seealso [tab_md()], [set_footer_tabs()].
#' @export
#' @examples
#' cat(tab_pipe(tab(forcats::gss_cat, race, marital, pct = "row")), sep = "\n")
tab_pipe <- function(tabs, ...) {
  # `...` OVERRIDES the three defaults rather than colliding with them: they are a starting point,
  # not a contract, and `tab_pipe(t, color = TRUE)` must reach tab_md() once.
  args <- utils::modifyList(list(css = FALSE, color = FALSE, subtext = FALSE, target = "page",
                                 clipboard = FALSE),
                            rlang::list2(...))
  txt  <- do.call(tab_md, c(list(tabs), args, list(print = FALSE)))
  strsplit(txt, "\n", fixed = TRUE)[[1L]]
}
