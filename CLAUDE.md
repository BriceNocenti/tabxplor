# tabxplor — AI Assistant Guide

## What tabxplor is, and why

`tabxplor` is a public CRAN R package (v2.0.0). it builds **colour-coded cross-tables and regression tables for data exploration** then a **publication-ready black and white version**. The one idea behind everything: colour or typography lets you *read a table at a glance*. Over-represented cells turn blue (or bold), under-represented ones red (or italics), deeper colour (or underlines) means a stronger deviation — and a cell is only coloured/typoed when the difference is statistically solid, so structure jumps out instead of being scanned number by number.

It sits at the intersection of three things most tools keep separate, and its architecture exists to unify them:

- a **display engine** — colour and typography that encode statistics (effect size *and* significance at once), the same visual language across console, HTML, Excel, Markdown/Quarto and plots;
- a **rich cell data-model** — every cell is a `vctrs` record carrying all the numbers behind the one it shows, so tables stay ordinary `dplyr`-manipulable tibbles and the display can switch losslessly;
- a **statistical-inference layer** — exact survey/design-effect variance (reproducing the `survey` package), named CI methods (Wilson, Newcombe, Katz, Woolf, Welch), Haberman adjusted residuals. **regression tables** get the same language plus the observed-vs-modelled comparison.

The target users are : 1. a "literary" social sciences student, not good at math, learning to read equiped crosstables and regression models using colors ; 2. a serious quantitative analyst — survey researcher, sociologist — often working with **weighted or complex-survey data**. That is why the inference layer is unusually deep for an exploration tool, and why `tab_reg()` pairs a model's adjusted effect with its **observed (crude) counterpart**, so "what did holding the other variables equal actually change" is visible in one table.

Two design principles underpin the whole package:

1. **Every cell carries all its statistical data.** A numeric cell is a `tabxplor_fmt` record (count, weighted count, percentage, difference, ratio, contribution, CI bounds, odds ratio, p-value, …). Changing what is displayed never recomputes or loses anything.
2. **Tables are tibbles.** Results inherit from `tibble` (`tabxplor_tab` / `tabxplor_grouped_tab`), so every `dplyr` verb works while table metadata and formatting survive.

**Performance:** aggregation runs on `data.table` internally; the user only ever sees tibbles of `fmt` columns.

**Dependencies are pay-as-you-go:** table building and core inference are always available (15 non-base Imports, including `data.table` and the stats engines `survey`/`nnet`/`MASS`); exporters, plotting, parallelism, jamovi and advanced regression backends are all Suggests, guarded at their entry points by `tx_need_pkg()`. The CRAN ceiling is 20 Imports and the headroom is deliberate; nothing is promoted from Suggests. See `dev/dependencies.md` for the inventory, the vendored code and its credits, and the costed options not taken.

---

## Repository Map

R files (`R/`) are grouped into seven subsystems. Every file carries a header comment with fuller design detail: read it for more details.

**Core type system** — the `fmt` record, the table classes, the row/table identity.

- `fmt_class.R` — the `tabxplor_fmt` vctrs record (the rich cell): fields, attributes, arithmetic, colour engine; the `MEASURES` / `EST_SCALES` fact tables.
- `tab_classes.R` — `tabxplor_tab`/`grouped_tab` S3 classes, dplyr methods, print, `tab_compact()`; the table attributes (`TAB_ATTRS`) and the palette/breaks API (`COLOR_SCALES`).
- `row-model.R` — the row axis: `row_kind` field + `tabxplor_lvl` factor subclass; `ROW_KINDS`; level operations.
- `table-spec.R` — the table identity `meta$spec` (kind / vars / call).
- `tab-structure.R` — `tab_structure()`/`tab_supports()`/`tab_columns()`: which reshape ops accept which table structure; `TAB_OPS`.
- `var-shape.R` — `shape`: the numeric-variable vocabulary, the cutters and their labels, shared by both producers; `VAR_SHAPES`, `shape_numeric_var()`.

**Crosstab API and pipeline** — building a table from microdata.

- `tab.R` — `tab()` and the `tab_build()` staged pipeline; `tab_prepare`, `tab_spread`, `tab_transpose`, the settings spine, `new_ctx()`.
- `tab-leaf.R` — the aggregate core: `tab_plain`/`tab_num`, `plain_core`/`num_core`, the leaves' CI/chi2, total rows.
- `tab-agg.R` — sufficient-statistic aggregation + the CI engine; `CI_METHODS` / `CI_GEOMS`.
- `tab-chi2.R` — the whole-table chi²/ANOVA test and the per-cell contribution writer.
- `tab-display.R` — the `{}` display grammar, its named layouts, the display-time base count, and the `?tabxplor-display` user page they fill; `DISPLAY_TOKENS` / `DISPLAY_PRESETS`.
- `tab-resolve.R` — the crosstab argument boundary (validation + the colour/settings cascade).
- `tab-counts.R` — `tab_counts()`, the from-aggregated-counts constructor.
- `tab-cross.R` — the `a*b` entries of `col_vars`: what each arm makes as COLUMNS, and where.
- `tab-parallel.R` — serial/parallel row-axis dispatch (mirai, Suggests-only).
- `tab-deprecate.R` — the 1.x → 2.0 translation shims + the superseded `tab_many()`.
- `tab-steps-legacy.R` — the superseded dplyr-era step API (`tab_pct`/`tab_ci`/`tab_chi2`/…), sharing arithmetic with the leaves.

**Arguments, options, integrity** — the surface as data.

- `aaa-grid.R` — how a declared table is WRITTEN (the grid rule) and `tx_grid()`, the fold every one of them uses; sorts first.
- `tab-args.R` — the argument surface: `TAB_ARGS` / `EXPORT_ARGS` drive signatures, value lists and `@param` prose.
- `tab-options.R` — the option subsystem: `TAB_OPTIONS` + the generated `?tabxplor-options` page.
- `zzz-fact-keys.R` — `TAB_FOREIGN_KEYS`: cross-table foreign-key checks run at load.
- `utils.R` — `.onLoad()` (seeds options), factor/list/string utilities (padding, wrapping, HTML escaping), deprecation and message helpers.
- `data.R` — the four example data sets and their source credits (built by `data-raw/DATASETS.R`).
- `tabxplor-package.R` — the `?tabxplor` landing topic (roxygen `_PACKAGE`; internal, so off the reference index).

**Regression** — `tab_reg()` and its model machinery.

- `tab_reg.R` — `tab_reg()`: fits per column, renders each estimand as cells, the staged `reg_build()`.
- `reg-resolve.R` — the `tab_reg()` argument boundary (`reg_resolve_args`, six stages + the tidy-select one).
- `reg-estimand.R` — the estimand cascade (family → link → measure → effect) and the library it composes; `REG_FAMILIES` / `REG_ESTIMANDS` / `REG_WORDS`; `reg_measures()`.
- `reg-digest.R` — `tabxplor_fitdigest`, the fit-free record of a fit; `REG_FIT_KINDS` / `REG_DIGEST_PARTS`.
- `reg-empirical.R` — the observed (crude) companion columns; `REG_EMPIRICAL` / `REG_EMP_BY_LINK`.
- `reg-influence.R` — the marginal engine (g-computation over `REG_LINK_FUNS`) + the gap-SE influence functions.
- `reg-assumptions.R` — model checks + `shape=` cures; `REG_CHECKS`; the plot primitives; the observed curves and their shape table.
- `reg-cross.R` — interactions, the shared surface for both producers: the peel, the validation, the autocut, `REG_CROSS_ARMS`.
- `reg-spec-build.R` — the per-model product builder (`reg_spec_build`).

**Survey** — design-based inference.

- `survey-design.R` — the design boundary/unwrap, constructors, robust omnibus tests, the inference basis.
- `survey-variance.R` — design-based cell variance → the `n_eff` field; the flat closed form.

**Exporters and rendering** — one visual language, every medium.

- `tab-export.R` — the `tab_export()` dispatch facade.
- `tab-export-prep.R` — the shared exporter prep + ephemeral render model.
- `tab-render-html.R` — `tab_html()` + the dependency-free HTML `<table>` engine.
- `tab-tooltip.R` — the hover tooltip: `TOOLTIP_LINES`, its shared gates, the one builder.
- `tab-legend.R` — the colour legend's SENTENCE: the spec, the two assemblers, the per-medium renderer.
- `tab-footer.R` — the REGION under a table: `FOOTER_BLOCKS`, the `subtext` template, the three kinds and their emitters, `tab_note()`.
- `tab_md.R` — the Markdown exporter: a pipe-table dialect (names in italics, reference in bold, blanks as rules), targets `page` / `slides`.
- `tab_xl.R` — the Excel exporter (openxlsx2, colours/bold, numFmt from `format(syntax = "excel")`).
- `tab-xl-backend.R` — openxlsx2 wrappers + the range coalescer.
- `tab-css.R` — the one CSS generator (`tab_css`); light/dark/print themes.
- `tab-palettes.R` — every palette: the OKLCH colour ramps, the chrome, the publication grids (`PRINT_PALETTES`, `PRINT_READY`), the store.
- `tab-test-display.R` — the shared `test`-attribute renderer (console + export footers); `TEST_ROWS`.
- `tab-transpose-render.R` — the render-level transpose seam.
- `tab-theme-detect.R` — best-effort console light/dark detection.
- `plots.R` — `forest_plot()`, `reg_check_plots()`, and the `tab_estimates()` chart model.

**Jamovi** — the point-and-click modules.

- `jmvtab.b.R` / `jmvtab.h.R` — Crosstables backend (R6) + generated options.
- `jmvtab-cache.R` — the crosstab live-UI cache + the engine-free build core.
- `jmvtab-export.R` — jamovi export helpers + the shared `jmv_backend_*` R6 helpers.
- `jmvtabreg.b.R` / `jmvtabreg.h.R` — Regressions backend + generated options.
- `jmvtabreg-cache.R` — the regression fit-digest cache + `jmvtab_reg_build()`.

**Cross-cutting** (touch with care): `fmt_class.R` is the foundation of every column; `.onLoad()` in `utils.R` seeds every option; `format.tabxplor_fmt()` and `fmt_color_channels()` are the shared display/colour sources of truth across all backends.

**Other directories:** `vignettes/` (introduction, *Reading a regression*, regression, weights, programming; `vignettes/articles/` is pkgdown-only and holds the five French twins) · `tests/testthat/` (testthat v3, subsystem-named: the package's contract) · `man/` (roxygen-generated, never edit) · `data/` + `data-raw/` (the four example data sets and the script that builds them) · `inst/i18n/` + `po/` (translations) · `jamovi/` (module definition) · `dev/` (seven technical guides, the dev scripts and perf harness, `dev/tests/` — the second test suite — `dev/readme-jamovi.Rmd` — the jamovi install procedure both home pages include — `dev/revdep_ggfacto.R`, and `dev/archive_2.0.0/`, the 2.0.0 evidence base; all `.Rbuildignore`'d) · `.github/` (CI: `R CMD check`, pkgdown, coverage, rhub, and `jmo.yaml` + `scripts/jmo-verify.R`, which build and verify the seven jamovi modules).

---

## tabxplor architecture

### How a table is built

Three kinds of input converge on one output through one pipeline:

```text
 data source           build                     result              render
 ───────────           ─────                     ──────              ──────
 microdata     ┐
 aggregated    ┼──►  aggregate core  ──►  fmt cells  ──►  tabxplor_tab  ──►  colour engine  ──►  console
 counts        │     (sufficient          (rich vctrs      (tibble +          (per cell)          html · xlsx
 a fitted model┘      statistics)           records)         metadata)                             markdown · plot
```

There are **two producers, one output type**. `tab()` builds crosstabs from microdata, `tab_reg()` regression tables from a model, and both emit a `tabxplor_tab` of `fmt` columns — so the colour engine, the accessors, the reshape operations and every exporter treat them identically, one visual language and one export path. `tab_counts()` starts "from the middle", building the same object from already-aggregated counts.

### The declarative architecture

The codebase is organised around **declared fact tables**: each fact — a colour measure, an option, an argument, an estimand, a display token, a kind of row — is stated **once, in one table** and read through named accessors, instead of being scattered across literals and `switch` statements. The single rule a future change must respect: *every fact is stated once, in one declared table; a key one table reads out of another is a foreign key, checked at load* — `zzz-fact-keys.R` validates every edge at namespace load, so a rename that breaks a reference fails the install, not a user's table.

The payoff to internalise: **adding a measure, an option, an argument, an estimand is one new row — not N scattered edits.** Do not re-introduce ad-hoc branches; extend the table.

**A declared table is written as a grid** (`R/aaa-grid.R`, which states the rule and sorts first because a grid is folded at source time): one row per fact, fields in one fixed order, aligned in columns, a column dictionary immediately above, and nothing about a row stated anywhere else — a row may run long, being read unwrapped. Where every field is a scalar the grid is a `tibble::tribble()`, folded by `tx_grid()` into the named list of named lists every accessor, roxygen generator and foreign-key check already reads (a `NULL` cell means "this row has no such field"); where a field is a closure or a paragraph of `doc` it stays a `list()` of one aligned block per row, the fixed field order being what makes it a grid. `TAB_ARGS` and `EXPORT_ARGS`, too ragged and too prose-heavy for a tribble, declare that order as `TAB_ARG_ORDER` and assert it at load. A tribble takes comment lines between rows, so a threshold's justification still sits on its own row.

The main fact tables:

| Fact table         | Home                 | Declares                                                                                   |
|--------------------|----------------------|--------------------------------------------------------------------------------------------|
| `MEASURES`         | `fmt_class.R`        | The colour measures (raw field, scale keys, significance source, legend, requirements)     |
| `EST_SCALES`       | `fmt_class.R`        | What a column estimates (field, null, geometry, colour ladder, SD source, precision)       |
| `MEASURE_ACRONYMS` | `fmt_class.R`        | The discipline's acronyms: one spelling vocabulary for every argument naming a measure     |
| `DISPLAY_TOKENS`   | `tab-display.R`      | The `{}` display grammar (field source, geometry, aliases, placement)                      |
| `DISPLAY_PRESETS`  | `tab-display.R`      | The named cell layouts both producers resolve (`est` / `est_ci` / `est_base` / …)          |
| `CI_METHODS`       | `tab-agg.R`          | The confidence-interval methods and geometries (with `CI_GEOMS`)                           |
| `COLOR_SCALES`     | `tab_classes.R`      | The break scales and palettes                                                              |
| `COLOR_RAMPS`      | `tab-palettes.R`     | Every colour rung: channel x theme x direction x rung, its hex and its OKLCH coordinate    |
| `PRINT_PALETTES`   | `tab-palettes.R`     | The black-and-white publication palettes: a row per break slot (ink, face, mark)           |
| `TAB_ARGS`         | `tab-args.R`         | The argument surface (signatures, values, option twins, prose; + `EXPORT_ARGS`)            |
| `TAB_OPTIONS`      | `tab-options.R`      | The package options and their defaults                                                     |
| `ROW_KINDS`        | `row-model.R`        | The row-kind vocabulary, and whether a kind's cells are graded (so how the row reads)      |
| `TEST_ROWS`        | `tab-test-display.R` | The footer / statistical-row catalogue                                                     |
| `TOOLTIP_LINES`    | `tab-tooltip.R`      | The hover tooltip's lines: which token each renders, its label, its gates, their order     |
| `FOOTER_BLOCKS`    | `tab-footer.R`       | The region under a table: one row per member, its `<placeholder>`, kind, and what it reads |
| `TAB_ATTRS`        | `tab_classes.R`      | The table attributes: gloss, bind rule, setter, and whether a subordinate keeps them       |
| `TAB_OPS`          | `tab-structure.R`    | Which reshape operations accept which table structure                                      |
| `VAR_SHAPES`       | `var-shape.R`        | How a numeric variable may enter a table or a model, and which producer may ask for it     |
| `REG_FAMILIES`     | `reg-estimand.R`     | Per family: the level kind, the links it fits, its names — the estimand library derives    |
| `REG_ESTIMANDS`    | `reg-estimand.R`     | Composed from it: one row per buildable (link, effect, measure)                            |
| `REG_WORDS`        | `reg-estimand.R`     | The header acronyms' expansions (with `REG_CONTRASTS`, the contrast markers)               |
| `REG_FIT_KINDS`    | `reg-digest.R`       | One row per fitting backend: its classes, its influence engine, the parts it carries       |
| `REG_DIGEST_PARTS` | `reg-digest.R`       | One row per stored part of a fit digest, and the consumer that reads it                    |
| `REG_LINK_FUNS`    | `reg-influence.R`    | Per link: its transform and derivative — all a marginal contrast needs of one              |
| `REG_EMPIRICAL`    | `reg-empirical.R`    | The observed-companion column shapes per family                                            |
| `REG_CROSS_ARMS`   | `reg-cross.R`        | The two interaction shapes: a combined factor, or slopes nested in a moderator             |
| `REG_CHECKS`       | `reg-assumptions.R`  | The model-check / assumption catalogue                                                     |
| `TAB_FOREIGN_KEYS` | `zzz-fact-keys.R`    | The cross-table foreign-key edges, checked at load                                         |

Three supporting mechanisms carry the same spirit: **typed contexts** (`new_ctx()`, `new_reg_ctx()`) declare every value a pipeline threads, so a stage cannot read an undeclared field; **single argument boundaries** (`tab_resolve_common_args()`, `reg_resolve_args()`) normalise each producer's arguments in one place; and **one table identity**, `meta$spec` (`kind` / `vars` / `call`), read through `tab_kind()` / `tab_is_reg()`.

### The type system

#### tabxplor_fmt — the rich cell

`tabxplor_fmt` (`R/fmt_class.R`) is a `vctrs::new_rcrd()` record and the foundation of the package: every numeric column is an `fmt` vector, with **21 per-cell fields** and **16 per-column attributes**.

**Fields** (per-cell, via `vctrs::field()`):

| Field       | Type | Meaning                                                                             |
|-------------|------|-------------------------------------------------------------------------------------|
| `n`         | int  | Unweighted count                                                                    |
| `wn`        | dbl  | Weighted count                                                                      |
| `pct`       | dbl  | Percentage, stored 0–1 (×100 only in `format()`)                                    |
| `mean`      | dbl  | Cell mean (numeric column variables; `NA` on pct columns)                           |
| `tot_n`     | dbl  | The cell's own unweighted percentage base (row/col/grand total per `pct`)           |
| `diff`      | dbl  | Difference from the reference                                                       |
| `ratio`     | dbl  | Ratio to the reference (the "×2" comparison the colour engine reads)                |
| `or`        | dbl  | Odds ratio / relative-risk ratio                                                    |
| `obs`       | dbl  | The observed value a `tab_reg` estimate is compared to (`NA` elsewhere)             |
| `gap_se`    | dbl  | SE of the gap between the estimate and `obs` (drives `color_signif` on adjustments) |
| `ctr`       | dbl  | Contribution to chi-squared variance                                                |
| `var`       | dbl  | Variance (CI / effect size)                                                         |
| `ci_inf`    | dbl  | Lower confidence-interval bound                                                     |
| `ci_sup`    | dbl  | Upper confidence-interval bound                                                     |
| `pvalue`    | dbl  | Per-cell significance p-value (CI-inversion; drives stars)                          |
| `n_eff`     | dbl  | Effective sample size for the CI (design-based; `NA` → raw base)                    |
| `display`   | chr  | Which field(s) to show — a `{}` template resolves to this                           |
| `digits`    | int  | Decimal places                                                                      |
| `row_kind`  | chr  | Kind of row: data / total / n / pct / pvalue / gof / blank                          |
| `in_tottab` | lgl  | Cell belongs to the total table                                                     |
| `in_refrow` | lgl  | Cell belongs to the reference row                                                   |

**Attributes** (per-column, via `attr()`):

| Attribute      | Type | Meaning                                                                                         |
|----------------|------|-------------------------------------------------------------------------------------------------|
| `scale`        | chr  | What the column estimates — a key into `EST_SCALES` (`level_pct`/`mean_diff`/`odds_ratio`/…)    |
| `pct_type`     | chr  | Which kind of percentage (`row`/`col`/`all`/`all_tabs`/`none`) — the axis its reference lies on |
| `ci_method`    | chr  | Which interval engine built the bounds (`wilson`, `newcombe`, `welch`, `katz`, …; `""` = none)  |
| `conf_level`   | dbl  | The confidence level the interval and thresholds were computed at                               |
| `degf`         | dbl  | Degrees of freedom the interval refers to (`NA` → refer to z)                                   |
| `basis`        | chr  | How the interval was computed: `n` / `weights` / `design` / `design_partial`                    |
| `col_var`      | chr  | Name of the column variable                                                                     |
| `col_group`    | chr  | The sub-population a block belongs to (a spread level or `tab_vars` group; `""` otherwise)      |
| `ref`          | chr  | Reference type (`tot` / `first`)                                                                |
| `comp_all`     | lgl  | Compare against the total table (TRUE) or the subtable (FALSE)                                  |
| `totcol`       | lgl  | This column is a total column                                                                   |
| `refcol`       | lgl  | This column is a reference column                                                               |
| `color`        | chr  | Colour measure (length 1, or 2 for a text+background channel pair)                              |
| `color_signif` | chr  | Significance policy: `ignore` / `grey_non_signif` / `guaranteed_effect`                         |
| `model_family` | chr  | A regression column's own family (`""` on crosstabs)                                            |
| `role`         | chr  | A regression column's role: `model` / `emp` / `n` (`""` on crosstabs)                           |

**The critical distinction:** fields vary per cell, attributes over a whole column. The record is deliberately **dense** — every column carries all 21 fields, an inapplicable one stored as `NA` — so the colour engine and the tooltip builder read any field on any column and simply find `NA` where it does not apply.

The attribute list is **derived** from `new_fmt()`'s formals (attributes = formals that are not fields), and how each is carried through casts, arithmetic and binds is itself a declared table (`fmt_attr_rules`); adding one is a formal plus one rule row, and a build-time assertion refuses an attribute with no rule. Read or write any attribute by name with `fmt_attr()` (the programmatic surface); the `get_*`/`set_*` accessors are the taught one. Constructor chain: `fmt()` (public, validates) → `new_fmt()`.

**Adding a field** touches ~9 sites in `fmt_class.R` (the field list, `fmt()`, `new_fmt()`, the accessors, the four reconstructors) plus, for a *displayed* field, `get_num()`/`set_num()`, `format()`, `tab_xl` and a `DISPLAY_TOKENS` row — follow the `/vctrs-field` skill.

#### tabxplor_tab — the table

`tabxplor_tab` is a `tibble` subclass; `tabxplor_grouped_tab` extends `grouped_df` when `tab_vars` split the table into sub-tables. Class and metadata survive `dplyr` through ~30 S3 methods, anchored by the `dplyr_row_slice()` / `dplyr_col_modify()` / `dplyr_reconstruct()` trio (a missing method silently downgrades to a plain tibble). A table carries three **optional, NULL-safe** attributes: `subtext` (legend text), `test` (chi²/ANOVA/model-footer rows) and `meta` (`spec`, the variable model, CI settings, render intent, any regression records). Every getter tolerates absence — a stripped table still prints, dropping only what it powered — while cell fields and column attributes stay required, so an extracted `fmt` column formats and colours on its own.

#### The row model

Rows describe themselves the way columns do. The `row_kind` field (`ROW_KINDS`: `data`/`total`/`n`/`pct`/`pvalue`/`gof`/`blank`) says what kind of row a cell sits in — `is_totrow()` being the derived read, and `graded` the declared one that decides how the row READS, since a summary row states a number where a data row grades a deviation; the index columns are a `tabxplor_lvl` factor subclass carrying each level's `role` and originating `var`, so variable detection and rendering read stored facts rather than guessing from labels.

### The calculation pipeline

Both crosstab entry points are thin wrappers over `tab_build()`, a staged pipeline over a typed `ctx`:

```text
tab() / tab_many()                          [public; differ only in default output shape]
  └─ tab_build(ctx)
       ├─ tab_setup           resolve arguments → the settings spine (rows / cols / pairs)
       ├─ tab_prepare_pop     prepare the population once (filter, NA, lump, relabel, weights)
       ├─ tab_aggregate       sufficient-statistic aggregation (data.table)
       ├─ tab_build_tables    per row_var: tab_transform (cells + interval + test) → tab_assemble_tables
       └─ tab_assemble_output output shape (merge / spread / compact / unwrap)
```

**The settings spine** (`ctx$settings` = a `rows` / `cols` / `pairs` star schema) is where the row and column axes meet exactly once, so parallel argument vectors cannot recycle against each other. Each stage projects it into the bare names its resolution block reads, so a pre-resolution value cannot leak into a computation.

**How a number enters a table** is `shape` (`var-shape.R`), one vocabulary both producers read: cut it into quantile groups or into bands at the mean and one SD either side — it becomes an ordinary factor, and nothing downstream special-cases it — or transform it and keep it a number (`col_vars` only, and the column is renamed, because the mean of a logarithm is not the logarithm of a mean). It is **resolved** in `tab_setup()`, where the variable classification must already know what a column will be, and **applied once** in `tab_prepare_pop()`, after the filter and the NA policy and before any split, so the breaks describe the population tabulated and every sub-table is cut at the same places. On the row and tab axes a number always gets one — `"auto"` keeps one level per value for a counted number or a short scale and bands a continuous one — because one row per distinct value is a table nobody reads.

**An interaction is a variable, on both producers.** `col_vars = a*b` is spelt exactly as `tab_reg(predictors =)` spells it and reuses the whole surface (`reg-cross.R`: the peel before tidyselect, the validation, the autocut of two continuous parents, `REG_CROSS_ARMS`); `tab-cross.R` says only what each arm makes as COLUMNS — two factors give one column per observed **cell** of the pair, a number crossed with a factor one **mean column per level** beside the factor's own block. It is refused on every other axis, where it could not mean anything. The pipeline's own division of labour carries it: the arms are decided at the boundary, on what `shape` says a parent WILL be, and the columns are materialised in `tab_prepare_pop()` — the first point a cut moderator has levels — which **completes** the settings spine with them exactly as it already completes it with `lv1` and `na`. The typed key is the block's display identity (`col_var`), so the exporters need nothing.

**The aggregate core** (`tab-leaf.R` + `tab-agg.R`) is the single place microdata becomes cells: the leaves `plain_core()` (factors) and `num_core()` (numeric column variables) turn sufficient statistics into `fmt` fields, their confidence interval and the whole-table test in one pass. The superseded dplyr-era steps (`tab_pct` → `tab_ci` → `tab_chi2` → …) are quarantined in `tab-steps-legacy.R`: still exported, they share the *arithmetic* (`ci_dispatch()`, `chi2_compute_test()`) with the leaves, so a step and a build cannot compute two different answers.

**The reference system:** `ref` picks the baseline a deviation is measured from (`tot` / `first` / an index / a regex), reinterpreted by `pct` (a reference *row* under row%/means, a reference *column* under col%); `ref2` names the second level for odds ratios; `comp` compares within each sub-table or against the total table — and `comp = "all"` reads the total table's reference **of the row's own row_var**, the first one at or after it, since the total table closes each variable's run of sub-tables. **Significance:** a cell is significant when its confidence interval excludes the **neutral value** — 0 for a difference, 1 for a ratio — and the displayed p-value and stars come from inverting that same interval, so colour, greying and stars cannot disagree. Interval geometry is declared in `CI_GEOMS`, its method in `CI_METHODS`.

### The inference layer

**The survey-design boundary** (`survey-design.R`) is one unwrap point: a `survey` design passed as `data` becomes the microdata every engine already reads, plus its sampling weights and design metadata — so the observed columns, the marginal effects, the tests and the footer are all design-weighted, and a `svyrepdesign`/`twophase` is refused rather than approximated.

**The inference basis** is the layer's central idea: how the *estimate* is computed (`wt`) and how the *interval and test* are computed (the basis) are **orthogonal**. The basis is one of `n` / `weights` / `design` / `design_partial` and — with `conf_level`, `degf` and `ci_method` — is stored **on each column, not on the table**, because `dplyr` drops table attributes and a number must never depend on one. A bind reconciles them by the weakest-claim rule.

**Design-based cell variance** (`survey-variance.R`) feeds the existing `n_eff` field, so the ordinary CI machinery becomes design-aware with no new field. A plain weight column is a survey design at `ids = ~1`, where the general formula collapses to a per-cell closed form computed from the aggregate alone (Kish is its degenerate limit); a real design goes through `survey::svyrecvar`, which owns the variance algebra throughout. **`dev/inference.md`** derives that closed form and the chi2 cell residual, and states what a weights-only design effect can and cannot see.

### The display grammar

What a cell prints is a `{}` template over declared tokens (`DISPLAY_TOKENS`), resolved by one boundary `tab()`, `tab_reg()` and `set_display()` share, so a layout learnt on a crosstab means the same on a regression. `{est}` and `{base}` are **scale-relative** — the deviation a column estimates, and the level it sits on — which is what lets one named preset (`DISPLAY_PRESETS`) render an odds ratio, a mean difference and a percentage alike. A composite has a **primary** token, the first outside brackets: it carries the stars, it is what `get_num()` and Excel return, and it is the only part the colour paints — and its converse, a template with no token outside brackets, has no primary at all and renders whole as an aside. A token may also carry **its own precision** (`{base:1}`), which beats every declared default — digits are a display property, and the cell's one `digits` field cannot say that an estimate reads at three decimals and its aside at one. **A layout arms what it prints** — a token declares what its number needs (`DISPLAY_TOKENS$arms`), and the boundary turns it on exactly as it already reads the comparison off the display, so `display = "base_ci"` needs no `ci =` beside it and `"ctr"` no `color = "contrib"`; an explicit `ci = "no"` stands. What no argument can turn on is structural — a weight, a numeric column variable, a percentage base — and is declared too (`DISPLAY_TOKENS$needs` → `DISPLAY_NEEDS`), which is what lets the jamovi panel offer only the choices a table could show. **Afterwards a display is post-hoc**: `set_display()` changes no number, names the argument that would have filled an empty field, and a token may be **derived** rather than stored (`resid`, `gap`, `sd`, `cv`, `odds`). A numeric column's default layout is `mean_cv` — the spread as a percentage of the level, comparable between columns measured in different units — chosen per column and falling back to the bare mean where a mean is not positive. The **base count** is the display-time fact both producers share: folded into the Total cell when the table rests on one population, given one `n` column per block at the right when it rests on several (a spread, a regression's groups) — and the per-block Total columns then go, holding nothing but a repeated 100 %.

### The colour system

Colour has three orthogonal axes: a **measure** (which deviation to grade — `difference` / `ratio` / `odds_ratio` / `contrib`, or the two gap measures `adjustment` / `between_groups`), a **channel** (text and/or background), and a **significance policy** (`color_signif`: `ignore` / `grey_non_signif` / `guaranteed_effect`). The engine has three layers:

1. **Palettes** (`tab-palettes.R`, which holds every one of them) — OKLCH colour ramps, hand-tuned so intensity levels stay distinguishable, in light, dark and 8-bit variants, set via `set_color_palette()`; the **chrome** beside them (`tx_chrome_hex()`: the table's own ink, the greyed-out cell, the aside — of which the *ground* is the one a rendered table does not paint, following the page instead unless `tabxplor.background` says otherwise); and, where a page has no colour, three **publication palettes** (`PRINT_PALETTES`) saying the same thing typographically — one declared grid each, a row per break slot carrying its ink, face and mark, `theme = "print_ready"` choosing between them from what the table IS. A palette is always hex **and** face: a backend must never derive "is this bold" from "does this have a hex".
2. **Breaks** — per-scale thresholds (`COLOR_SCALES`). Every ladder is the SAME ladder written in another measure at one reference cell of 50 %, so a shade means the same size of deviation whichever measure a table is read on; each declares its `quantity`, its `anchor`, whether its two `sides` mirror (only where the quantity is unbounded above), and how many loud rungs it keeps on the background channel (`bg_keep` — a fill is the corrective voice). The shape rule is checked at load.
3. **Selection** — a vectorised `findInterval` engine (`fmt_color_plan` → `fmt_color_slots` → `fmt_color_channels`) that folds each cell per side and picks the strongest matching threshold.

A **test cell is a warning, not a graded effect**, and so is scoped by CHANNEL rather than by measure: a non-significant p-value row (`p > 1 - conf_level`, read per column) takes the deepest under-rung, a flagged model check the faintest, both in INK on the text channel only — a fill is the corrective voice a ladder rations, and significance does not depend on which geometry the table happens to report.

The measure's behaviour — raw getter, scale keys, significance source, gating — lives in its `MEASURES` row, which drives both the plan and the legend with no per-measure branches; every backend then consumes the one artifact `fmt_color_channels` produces, which is why console, HTML, Excel, Markdown and plots colour identically. **`dev/colors.md`** derives where each ladder's anchor comes from, what colour-vision deficiency requires of a palette, and why a page with no colour needs a different palette rather than a desaturated one.

**The footer legend states the measure, not the palette.** One line is `[<columns> — ]<measure named in words>: <subject> ≥ <reference> <thresholds>; <subject> ≤ …`, then one clause saying what an *uncoloured* cell means — the reverse being a tautology the cells already show. The name is a per-(measure × ladder scale) fact on the same `MEASURES` row, in two registers (`word` for the console, `word_long` for the exports), because a difference of proportions, of means and of log odds are three quantities. A colour palette names no direction — its break-words *are* blue and red — while a publication palette, whose greyscale has no diverging ramp, keeps its two face words and its two sentences. **A table may re-state those words** (`set_legend_words()`, `meta$legend_words`): the same fold `measure_facts()` already applies for the significance policy and the ladder, one layer further out, so a package grading the same ladder on another quantity — a contribution to an axis's variance rather than to a chi-squared — keeps the whole grammar and says its own nouns. ⚠ Naming only (`MEASURE_WORD_FIELDS`): never an engine fact nor a ladder glyph, because a table attribute must not change a number and an extracted `fmt` column must colour identically on its own.

### The footer

**Everything printed under a table is one region, and its TEXT is a template the table carries.** `FOOTER_BLOCKS` (`tab-footer.R`) declares it — one row per member, row order the reading order, each naming its `<placeholder>`, its `kind` (`line` / `note` / `tab` / `inline`), and *what it reads*. `tab()` writes the default template into `subtext`, so a reader sees what the footer is made of and can re-order it, interleave prose, or delete `<legend>` — which is the only per-table legend switch there is, and the only one the console can obey. A `subtext` naming no placeholder is appended to the default instead, which is what a note has always done. **The `reads` column is the load-checked edge** to `TAB_ATTRS` and the `fmt` attributes, and it *generates* `?tabxplor-footer`'s "how to change this" from `TAB_ATTRS$setter` rather than restating it — so adding a placeholder is one row, and a row is **gated on what it reads**, which is also the degradation contract: a table stripped of its metadata keeps the column-derived half of its footer (the legend, the stars key) and drops the rest, with no exception handling anywhere. **A stored template names only what THIS table can say** — the `default` column, the region's second gate and a different question from `reads`: a member built from `meta` is named where its fact exists, one built from the columns always, since `set_color()` can colour an uncoloured table afterwards; a predicate may over-name but never under-name, and the template is therefore written at each producer's tail, on the finished object. What a legend calls things is the third knob, `set_legend_words()`, and its own pieces — `<measure>`, `<ref>`, `<method>`, `<breaks>` — are inline placeholders, so the generated terse legend is itself expressible in the template language. Everything generated is composed at RENDER — the theme changes the ladder's length and the note's words, the medium chooses terse or prose, and a post-build `select()` or `set_display()` changes what there is to say — while a person's own line is frozen in the language they wrote it; the default template holds no prose, so nothing mixes unless it is written.

### The regression subsystem

`tab_reg()` gives models the same visual language: one model per column, each estimand rendered as `fmt` cells in the same `tabxplor_tab`. It reuses the 21 fields unchanged; `obs` and `gap_se` carry the regression-specific facts.

**A model column holds the crosstab's own pair.** It stores an adjusted level and its reference level, and derives both readings of that pair — additive (`diff`) and multiplicative (`ratio`); the observed column derives the same two from the counted pair. `measure` says which geometry is **promoted to the estimate** — the one carrying the interval, the stars and the colour — the others riding as asides exactly as in `tab()`. That is the round trip the package exists for: from an observed percentage out to a model and back to a percentage.

**The estimand is a cascade** (`reg-estimand.R`). **A link is a measure**: the one a model estimates directly — `difference` ↔ identity, `ratio` ↔ log, `odds_ratio` ↔ logit; the fourth reported measure, `raw_coefficient`, is not a peer but the model's own coefficient un-transformed, and it is TOTAL — where the link is already additive there is nothing to un-exponentiate, so it resolves to the additive row itself — and, being the fit's OWN number, it is conditional-only — so the argument naming the model takes the same words as the argument naming the report, and the statistician's vocabulary never surfaces. Four arguments, `family` → `link` → `measure` → `effect`, where `"auto"` means *follow from the left*, and one rule decides the rest: **a coefficient exists only where the reported measure IS the model's**; any other measure is applied to the model's predictions, averaged over the sample (`marginal`) or read at one constructed profile (`at_reference`, the ideal type). One clause qualifies it: `"auto"` never resolves to a *predicted* odds ratio, a specialist quantity asked for by name. Which model is fitted and which deviation is reported are two axes — `reg_formulas()` says what reached `glm()`, `reg_measures()` what an outcome can be asked. That lister **states the factorisation** rather than the product: a conditional row per fittable link (one model, one measure in its coefficients), then the prediction-based measures once, at no link in particular, because averaging fitted probabilities does not care which link produced them — with a block per family the outcome's kind offers, the detected one first.

`REG_ESTIMANDS` is **composed, not written**: `reg_compose_library()` emits one row per buildable `(link, effect, measure)` from four facts a family declares in `REG_FAMILIES` — its `level` kind (`pct` / `mean` / `count`), the `fits` it offers (the value set of `link`, first entry = its own), any header-word override and its footer qualifier — plus two shared maps: link ↔ measure, and what each kind of level can be compared by. A refusal is not a row but a derivation from the clause that failed, so a hole and its reason cannot drift apart. The family is auto-detected from the outcome (binary → logistic, unordered → multinomial, ordered → cumulative-OR ordinal) while a *number* is the user's call; one table can mix families, each column storing its own `model_family`. Hence the extension rule: **a new model is a row in a declared table, never a new argument or a word a user must learn** — a link is one map entry plus one `REG_LINK_FUNS` row (its transform and derivative — all a marginal contrast needs of a link, which is why the engine has no per-measure arm); a family is one `REG_FAMILIES` row, its footer statistics and model checks the only per-family work.

**One name per quantity** (`REG_WORDS` + `REG_CONTRASTS`). A header names the **measure**, the **contrast** is a marker on it and a log wraps the result, so the word is *composed* — `marker ∘ log-wrap ∘ acronym` gives `OR`, `mRR`, `refRD`, `log(cumOR)` — which stops two estimands sharing a header, or one estimand being named twice. The observed column and the colour legend take the measure **without** the marker — a univariable effect has no adjustment to be marginal over — so the observed/model pair stays one legend block.

**The observed companion — the distinctive feature** (`reg-empirical.R` + `reg-influence.R`). It is **on by default**, and one value decides where it goes: `column` (a crude column beside the model one), `cell` (the `est_obs` layout, inside it), `tooltip` (computed, printed nowhere) or `no` — `TRUE` resolving to `column` except where that would double a table already wide (`tab_vars` groups, a per-category outcome), which take `tooltip`. In every mode but `no` the value is stored in `obs` and read by `color = "adjustment"`, by `forest_plot()` and by the hover, so the mode is a layout decision and no arithmetic branches on it. Each modelled effect sits beside the **observed (crude)** one: the same estimand, on the same people, with one predictor instead of all of them — so *what did adjustment change* is read across the table. One column shape built twice, and the observed shape is composed rather than declared (`REG_EMP_BY_LINK` indexes `REG_EMPIRICAL` by the measure's link), so a model row and its twin cannot state two estimands; its value is a closed form on the per-cell grid where the univariable model is saturated, otherwise a refit through the very fitter the table came from. `reg-influence.R` computes the **standard error of the gap**: both estimators are fitted on the same rows, so only the difference of their influence functions carries the covariance — and that gap SE is what makes `color = "adjustment"` a test rather than a description. On a non-collapsible measure the movement is coloured but never tested: an odds ratio moves when any strong predictor is added, which is arithmetic, not confounding.

**A parametrisation is decided while the data is prepared.** An `a*b` entry in `predictors` is *a predictor whose levels are combinations, and whose univariable model is its own saturated fit*, so it is materialised as a column before the fit and every subsystem keeps reading an ordinary predictor; `REG_CROSS_ARMS` (`reg-cross.R`) declares its two shapes — a combined factor against one common reference, or slopes nested in a moderator. `shape` recodes a continuous predictor the same way, and `ref` shifts one to its anchor so the fit's own intercept is already the baseline the Constant row shows. Two more decisions are made there for the same reason: `family = "binomial"` on a 3+ level outcome collapses it to one level against the rest, and `na = "keep_for_predictors"` turns each predictor's missing values into a level — cutting a numeric one, since a number has no level to hold them. One rule covers all five: **the boundary defines the model's variables, then fixes their origin** — and the fit's own output is already the table. Whatever it recodes, `reg_prepare_replay()` redoes, or a diagnostic refits a different model on the same rows. Its converse names what does NOT belong there: **a predictor's level order decides the reference and nothing else**, because every factor predictor is fitted under treatment contrasts (`reg_fit_frame()` strips `ordered`, whose polynomial contrasts no per-level row could align). So the order of the remaining levels is display, applied to the row skeleton (`reg_skeleton_reorder()`) — which is why reordering them moves no number, in any family.

**A fit is distilled, not kept** (`reg-digest.R`). Everything the table goes on to compute — a marginal effect, a baseline, an influence function, a coefficient at any confidence level — needs a model's `coef`, `vcov`, `terms` and `family`, never the fitted object; so `reg_fit()` returns a **`tabxplor_fitdigest`** beside it, and every engine reads that. Which parts a digest holds is declared, one row per fitting backend (`REG_FIT_KINDS`) and one per stored part (`REG_DIGEST_PARTS`), so **a new model backend is a row**. Nothing length-`n` is stored: the model frame is rebuilt from the live data through the *same* `reg_fit_frame()` the fitter used, and the IRLS working weights and residuals are reconstructed from the parameters. What only a fitted object can answer — the model-fit statistics, the global tests, the assumption checks, each crossed pair's test — is computed **eagerly, while it lives**, and rides on the record; what a digest genuinely cannot serve buys its fit back through `reg_digest_revive()`. Hence the record's one estimand-dependent member is `tidy`, written per `(measure, conf_level)` by `reg_tidy_finalize()` from a native-scale estimate — which is what lets the jamovi cache key on the **model alone** and serve every estimand from one fit.

**The boundary and the build** (`reg-resolve.R`, `tab_reg.R` + `reg-spec-build.R`). `reg_resolve_args()` is the crosstab boundary's twin, with `data` *inside* it — `family = "auto"`, `multiplier = "sd"` and `shape` are answered by the data — and one grammar per axis: the four estimand arguments per outcome, `multiplier` / `shape` / `ref` per predictor (unnamed = the fallback, named = that variable). `reg_build()` then runs over a typed `new_reg_ctx`, its per-model half a declared product (`reg_spec_build()`), the three nesting axes — `tab_vars` groups × models × outcomes — dispatching through the shared parallel seam. **A model comparison is a default too**: several `predictors` sets are tested against each other without being asked, sequential where every model nests in the next and against the first otherwise, decided in `reg_compare_rows()` where the fits exist. ⚠ `compare != "none"` is what makes a build serial and makes it keep its fits, so the boundary degrades the automatic one to `"none"` wherever a comparison has no meaning.

**Effects and model checks.** A marginal quantity comes from tabxplor's own analytic g-computation, or from `marginaleffects` at a reference profile — derived from the contrast, never declared per row. `REG_CHECKS` catalogues the checks (linearity, dispersion, influence, proportionality, collinearity), each with the `shape =` cure that fixes what it flags — the check and its cure are one object — each priced (`cost`) and each declaring whether it runs by default (`footer_default`), because what a table must say and what it costs are two questions. The **observed shape** of a numeric predictor is the free half of the linearity check: one curve per outcome, binned with no fit at all, drawn in a window floored by the data's own sampling noise and by the first colour rung — so a flat run means flat. It goes in a small **shape table** below the footer, beside the range it is a picture of. **`dev/regression.md`** derives the gap SE, the one-column ordinal effect, when a risk ratio beats an odds ratio, why `predictors` is not R's formula language, and the specs of both chart families.

### Exports and rendering

`tab_export(x, format =)` (`tab-export.R`) is the facade over four backends: HTML (the default), Markdown, Excel and plot, sharing one preparation step — `tab_export_prep()` (`tab-export-prep.R`) builds an ephemeral render model (roles, references, faces, header spans, variable-name blocks) that every backend consumes. A spread swaps the two header bands, since after a spread a **column** is identified by its sub-population and a **block** by its variable: the column header takes the `col_group`, the span takes the `col_var` and, above it, the level only where that variable gives several columns per group. **Several `row_vars` stack row_var-major** — two row_vars are two tables over the same population, the `tab_vars` the sub-populations inside each — and **row order IS column order**, since label nesting is read off physical column position; a tab_var column is then dropped only where the level column alone is a complete row index, which one row_var is and a stacked pair is not.

**A bare table auto-prints in a medium, and `options(tabxplor.print)` names it** — `console`, `html` (`kable` being its pre-2.0.0 name) or `md`. A medium is a renderer plus an **object that knows how to present itself**: `tab_html()` returns a `tabxplor_kable` and `tab_md()` a `tabxplor_md`, each carrying its own `print()` (the Viewer, a `cat()`) and `knit_print()` (an `asis_output`), so the six `print` / `knit_print` methods hand the rendered object over and carry no per-medium branch — adding a medium is one arm of `tx_auto_render()` plus those two S3 methods. Each exporter is called **bare**, so `tabxplor.theme` and `tabxplor.tab_kable_css` govern an auto-print exactly as they govern an explicit call. Neither `xl` nor `forest` is a value: one writes a file, the other is a chart.

Display values reach the backends by one source of truth: `format.tabxplor_fmt()` renders the text for console, Markdown and HTML, and `tab_xl()` writes a number with format codes from that *same* `format(syntax = "excel")`, so a display change never needs mirroring. **Excel keeps the cell a number and puts everything else in the code**: an aside becomes a column carrying its own segment (`(n={n})`), and every literal a template writes — the stars, the brackets, a sigma, a test label — folds into the numFmt, per section. A multiplicative cell holds its **reading value**, the signed fold, so `1/2.11` reaches the workbook without becoming text; text stays a property of a *cell*, not of a column. The html and Excel **unit row** is the console's own type tag (`<row%>`, `<n>`), written once per **block** (Markdown has none: its `Note:` line says what the percentages are) — `tab_col_block_ids()`, the one definition of a block, which also decides where a vertical rule falls. Colour is single-sourced too — every backend reads `fmt_color_channels`. HTML colour is a slot **class**, never inline hex, the theme living in a `<style>` block from the one CSS generator (`tab-css.R`), so light/dark and the publication palettes work by stylesheet — a colour theme is the page's and a publication palette the table's, scoped to the `tx-<palette>` class it wears, so one page mixes both — except `print_marks`, whose signal is cell text and so comes from `format()` like the stars. **Every html table is wrapped in a `.tx-scrollbox`** (`tx_scrollbox()`), so a table wider than the space it has scrolls instead of widening the page — one wrapper and one rule for a document, a pkgdown site, the Viewer and jamovi, which restates only its pixel cap. **A table's title is one text with three placements, decided by the host**: a `<div>` sibling, the only shape that cannot size the table; a real `<caption>` under bookdown, which numbers a table only by scanning for one; and nothing at all under Quarto when the cell already wrote `tbl-cap` — and every `<table>` tabxplor opens carries `data-quarto-disable-processing`, since Quarto would otherwise restyle a table it did not build. **A table may carry subordinate tables and notes** (`meta$footer_tabs`, written by `set_footer_tabs()`) — a fact that belongs to the table without being a row of it, such as the eigenvalues beside a factorial-analysis summary. A `tabxplor_tab` renders as a table (`tx_with_footer_tabs()` hands each exporter the LIST the table means, so the `list_method = TRUE` path renders it, a named one captioned by its name); **any other data.frame renders as a NOTE** — a grid of already-rendered character columns in the aside ink, which is what the regression's shape table now is, so its four hand-written emitters became everybody's (`tab_note()` overrides the headers, the alignment, a greyed row, a footnote or a sparkline column). **A subordinate is not a peer**: it renders what it carries and nothing generated, so a host and its subordinate show ONE colour legend, and it inherits the host's render options with no opt-out. ⚠ **In the console both print ABOVE the table** — the last thing printed is the R object you can go on to pipe — and below the footer in every export; a subordinate table takes the pipe-table shape there (`tab_pipe()`, which is `tab_md()` with three arguments fixed so the two cannot drift). **A column may be drawn as data bars** (`meta$bars`, `set_bars()`): a bar chart inside the table, in html and in Excel. **One reference per column**, or two bars could not be compared — the ceiling `max =` states, and the column's own largest data cell where it states none; the prep resolves it once and both media read that one number, Excel pinning it as its `cfvo` bounds rather than auto-scaling over rows the bar excludes. It is drawn as two stacked pseudo-elements, a **groove** saying how far a full bar would reach and the **bar** over it, because an element has one background and a short bar needs the reference. ⚠ Its LENGTH is the one inline `style` the html engine writes — a length is not a look, its ink is a stylesheet custom property (the cell's own slot colour where it has one, the chrome's `accent` where it has none, over the chrome's alpha `track`), and a class per percent would be a hundred rules. `tab-transpose-render.R` flips a finished render model (a transposed column is heterogeneous and cannot be an `fmt` column), and `tab-theme-detect.R` best-effort-detects the console's scheme — a subsystem that must never error, because a wrong guess only mis-tints.

**How wide a thing is, and where it breaks, are measured from the rendered content — and an export never renames.** Wrapping a header is a *label* in the render model, not a rename of the tibble, so `names(tab)` stays raw from prep to backend and nothing keyed by a column name can go stale; a label column is identified by its **position**, `label_cols` / `label_runs` / `vname_plans` being parallel vectors a consumer walks by index. A column name and a variable name are compound words, not prose, so they break at the seams a name is built from (`_`, `.`, `*`, camelCase) rather than at whitespace alone. A **col_var span** gets exactly the width its own columns leave it: past that it wraps at those seams, past what wrapping can do it is shown from the prefix it shares with the block before it (`MUS_CONCERT_CLASSIQUE`, then `_ROCK`, the full name returning whenever that prefix changes), and in the last resort it is held to `wrap_cols` like every other header — one name is not entitled to widen the table on its own. None of that happens while there is room for the whole name, which is what keeps the elision readable. ⚠ An elided name cannot say where the previous one was cut, so html hands the full one over in a `title=` and no other medium can. A *variable* name is written vertically only where the rotation actually saves width — a turned line costs about one character, so a name turns when it needs fewer turned lines than the width it would otherwise force, weighed against the names that cannot turn (a one-row block like `Constant`), which set the floor; turned, it wraps soft and unindented, an overrun there costing a little row height where a horizontal one would widen the table. How many turned characters a block of rows actually holds is *measured per medium* and the two differ — a 5-row block takes about 14 in html and 10 in Excel — so the plan is computed against the backend being exported, once, and the backend never re-derives it. Excel then has no fixed widths at all: each column is as wide as the widest thing in it that cannot wrap (a figure), while a header, a unit tag or a long label contributes its width divided by the lines it may use — measured per **sheet**, since a column index belongs to the sheet and not to the table sitting on it.

The **hover tooltip** (`tab-tooltip.R`) is that same rule read line by line: `TOOLTIP_LINES` declares one row per line — the token it renders, where its name comes from, which of the shared gates apply — and row order IS the reading order, so a line is named by its `DISPLAY_TOKENS$label`, exactly as the exports' unit row is, and one gate (non-empty · comparable · not the reference · not already shown · not already emitted) decides every one of them. It has **two rows**, declared the same way (`group`): the cell's own numbers, then the observed comparison — `obs` and the gap to it, a statement about another column — joined by a newline the stylesheet honours. It is **not translated**, deliberately: like the pillar type tags its words are the `fmt` field names, so the hover teaches the fields a user reads with `$`.

### jamovi

Two point-and-click analyses mirror the two producers: `jmvtab` (Crosstables) and `jmvtabreg` (Regressions). Each is a thin `R6` backend (`*.b.R`) over an engine-free build core (`jmvtab_build()` / `jmvtab_reg_build()`) driving `tab()` / `tab_reg()` through a content-addressed **live-UI cache** (`*-cache.R`), so an interactive tweak re-paints instead of recomputing. Each option is named after the argument it drives, so the backend is a pass-through, not a translation table — and where the panel asks a *simpler* question than the argument takes (a tick-box for `empirical`, two of `theme`'s seven values), R resolves the rest. An argument applied at RENDER (`theme`, `wrap_*`) is read straight off the options and deliberately kept out of `.opts()`, which is the crosstab cache key's complement. The regression store holds **distilled fit records** (kilobytes) keyed on the model alone — the model's own and each observed (crude) univariable one, one record shape told apart by its key — so every estimand change is a hit and nothing heavy crosses jamovi's `$state`. A table is built under jamovi's **results language**, which the backend reads through supported API alone — one sentinel msgid whose translation is the language code (`jmv_results_lang()`), since jamovi keeps the language itself private — so the panel and the table can never speak two languages. The generated `*.h.R` option headers are never hand-edited. **`dev/jamovi_module.md`** is the guide to the app itself — its runtime, its file formats, and the width chain that decides how much of a table a user actually sees.

### Cross-cutting invariants

Rules that span subsystems — do not undo them without reading why:

- **A number must not depend on a table attribute.** Inference facts (`conf_level`/`degf`/`basis`/`ci_method`) live on columns; `dplyr` drops table attributes.
- **A merge claims only what its weakest part carried** — the `vec_ptype2` reconcile applies the weakest-claim rule to inference attributes so a bind cannot over-claim.
- **Public API is stable; internals are free.** Soft-deprecate public arguments, and never break the `fmt` fields users read with `$`/`mutate()`.
- **Facts live in one table.** Add a row and read it through its accessor; the foreign keys checked at load keep cross-table references honest.
- **The `fmt` record is dense.** Every column carries all fields; "not applicable" is `NA`, never an absent field.
- **`format()` is the one display source of truth** — text backends and the Excel numFmt codes both come from it.
- **An uncoloured cell recedes only in a GRADED row.** There "no colour" says "no deviation worth reading"; in a row that states a number — a base count, a share, a test — it says nothing, so the cell keeps the table's own ink and structure never bolds it. One rule (`fmt_row_look()`), read by the exporters and by the console.
- **Levels drop after the tests.** Non-first levels (`levels = "first"`) are removed only after chi²/CI, so tests see the full level set.
- **Theme detection must never error** — it rests on no supported API; anything unknown resolves to "light".
- **A variable list is a list of SYMBOLS**: read it with `vars_chr()`, never `as.character()`, which deparses a non-syntactic name back into backticks.
- **A message is addressed to the person writing the call.** It says what is wrong, or what was decided for them, and the argument that changes it, written as code — one headline, at most one `x` and one `i`. It never explains the package's own reasoning, never names an internal, and never confirms what the user asked for or what the table already shows. An automatic decision goes through `tx_inform_once()`, whose id carries its *subject*, so it is said once per session per variable; a missing Suggests package goes through `tx_need_pkg()`, which names them all at once.

### Key Dependency APIs to read up on

Before working on the `fmt` type system, arithmetic or display, fetch these help pages via the `r-btw` MCP **docs** tools (or `?`) — recall of their exact contracts is the weakest link:

- `vctrs::new_rcrd`, `vctrs::field` — record type and per-cell field access
- `vctrs::vec_arith`, `vctrs::vec_cast`, `vctrs::vec_ptype2` — arithmetic and casting S3 contracts
- `pillar::pillar_shaft` — console display method
- `data.table` reference semantics (`:=`, `.SD`, `.N`) — internal aggregation
- `DescTools::BinomCI`, `DescTools::BinomDiffCI` — **Suggests-only**, for test parity: the CI math is the closed-form engine in `R/tab-agg.R` (`ci_pivot`/`ci_wilson`/`ci_newcombe`), which is what to read before touching CI.

### Documentation ecosystem

The docs form one hierarchy, general to specific. **Each fact is stated at exactly one layer, referenced (never duplicated) across the others, and always written present-tense** — the current design is the reference point, never how it got there. The one place dev history is allowed is the roadmap "DONE" summaries. In R scripts, **the comments/code ratio should stay under 0.2**.

- **`## tabxplor architecture`** (this file) — the cross-subsystem big picture: goals, data-flow, the declarative pattern, the type system, each subsystem's role and its meaningful "why". Rewritten only when the maintainer asks, by targeted cuts and replacements rather than accretion.
- **`## Repository Map`** (this file) — the file index: one role line per R file. *Cut, don’t accrete.*
- **R file-header comments** — per-file subsystem design: current architecture, key constraints, a pointer up to this file.
- **Inline `# DESIGN:` / `# WARNING:` tags** — the non-obvious "why" at the exact line, caveats to avoid, etc.
- **Vignettes** (`vignette("tabxplor")`, regression, programming) — usage and teaching, for users.
- **`vignettes/tabxplor-reading-a-regression.Rmd`** — the most precise account of what tabxplor's *philosophy*, *vocabulary*, *usage* and *real-world regression use cases* really are; its words (deviation, observed vs adjusted, the base, the round trip) are the package's own.
- **Roxygen man pages** (`?tab`, `?tabxplor-display`, `?tabxplor-vctrs`, `?tabxplor-options`, `?tabxplor-data.table`) — user-facing reference: *usage* and the main use cases, never build/internals/history. A `@param` states what the argument is, its values, and at most one sentence of when to change it; the rest is a link to the vignette that owns it. ⚠ The manual is LaTeX, so an Rd file is ASCII but for the few glyphs it can set (`— … × ÷`); `test-non-ascii.R` locks it.
- **`dev/*.md`** (`.Rbuildignore`'d) — transversal or expert technical guides only, and there are seven: `dependencies.md` (the dependency policy), `release_checklist.md`, `french_glossary.md`, `jamovi_module.md`, `colors.md`, `inference.md`, `regression.md`. Each holds what an `R/` header is too short to derive — a foreign system, a cross-file policy, a statistical derivation — and the header that needs it points at it by section. ⚠ The 2.0.0 evidence base is `dev/archive_2.0.0/` (indexed by its own `README.md`): a `dev/<name>.md` named in a DONE summary lives there, unchanged.
- **Roadmap "DONE" summaries → `dev/tabxplor_roadmap_DONE_PHASES.md`** — the ONLY place dev history lives.

Inspect a built table at runtime through the accessors: `tab_structure()`, `tab_columns()`, `reg_measures()`, `reg_formulas()`, `fmt_attr()`, and the `get_*` / `set_*` family.


---

## Deprecation and retro-compatibility

### For main user-facing functions and arguments
- This package have a small but existing users base : **soft deprecate main user-facing functions and arguments carefully** to ensure retro-compatibility.
- **It’s always possible to modify the main API for user-friendliness and integration** by **routing old arguments to new ones** and do *ad hoc* back-compat *after* having found a new more user-friendly API.
- Some user code rely on `tabxplor_fmt` vctrs fields extracted with `$` or calculated with `mutate()` method for `tabxplor_fmt` (see readme), so **the vctrs fields should not break**: even when the fields are changed internally, the old accessor and setter must still work.

### For internal code and internal functions
- **Do not hesitate to propose radical redesign of internal code and internal workflows** for quality, simplicity, structure, performance and future-proofing, specially when they are too convoluted or have grown organically.
- **Always try to simplify, integrate and create smart shared subfunctions** instead of adding a new layer of confusion and ad-hoc solutions inside the code: your main aim is to simplify, to remove traces of old implementations altogether when they have become useless, to clarify, to help me make relevant architectural choices instead of piling up ad-hoc solutions, to integrate the new features in the current code seamlessly.

---

## Testing

`tests/testthat/` is the package's **contract**: it must fail when a user-visible fact changes, must not fail when an internal is redesigned, and must stay fast enough to run on every edit. Everything else lives in `dev/tests/`, which must *not* be run at the end of each session.

```bash
# The shipped suite. In a temp .R file (outside tests/), then: OMP_NUM_THREADS=1 Rscript that_file.R
#   Sys.setenv(TESTTHAT_CPUS = "6", NOT_CRAN = "true"); devtools::test("~/github/tabxplor")
#   devtools::test("~/github/tabxplor", filter = "tab-reg")   # one/few files while iterating

# The second suite -- only run it at release, or when the maintainer asks:
#   OMP_NUM_THREADS=1 Rscript dev/run_dev_tests.R
```

**Measured here:** shipped suite **~40 s** (46 files, 4 316 assertions, 6 workers; ~136 s serial).

### What belongs in which suite

A test earns its place in `tests/testthat/` when it would fail if a **user-visible fact** changed and would not fail when an internal is redesigned. Four kinds qualify: the **output goldens**; the **type and class contract** (`fmt` fields and attributes, the dplyr wall, degraded tables); the **public surface** (argument boundaries, declared fact tables and their foreign keys, options, exports); and **one canonical parity block per statistical engine** — `stats::lm`/`glm`, `nnet::multinom`, `MASS::polr`, `survey::svyglm`/`svyolr`, `svyVGAM`, `marginaleffects`, `brant` — because that is the only standing assurance the numbers are right.

Five kinds go to `dev/tests/`: **source-tree lint** (reads `R/`, `jamovi/`, so it can only skip under `R CMD check`); **phase-defect suites** (one historical 2.0.0 bug each); **internal-seam parity** (`carve`/`fuse`/`carrier` — the goldens already lock what those seams produce); the **secondary arm** of each engine's parity; and **exhaustive sweeps**, where the shipped file keeps a representative slice. `dev/verify_reg_invariants.R` is the older precedent for the last one.

⚠ **The shipped suite is subsystem-shaped**: a file is named for the subsystem it guards (`test-reg-estimand.R` ↔ `R/reg-estimand.R`), so a new test's home is derivable from the Repository Map. The exceptions are deliberate: `test-golden.R` / `test-color-golden.R` (the output tripwires), `test-edge-cases.R` (degenerate inputs across everything), `test-i18n.R`, `test-non-ascii.R`, `test-utils.R` and `test-plots.R`.

### One population, and when to leave it

`helper-fixtures.R` holds the suite's fixtures, memoised — testthat sources helpers **once per worker**, so a cached value is shared by every file that worker runs.

⚠ **There are two populations, and the reason is cost, not taste.** A crosstab aggregates on data.table and does not care how many rows it reads — measured, `tab()` and `tab_html()` take the same time on 3 000 rows as on 21 483. A model fit does care: `tab_reg()` is 5.3× faster on the sample, `nnet::multinom()` 14×. So the crosstab side reads the whole frame (`fx_gss()` / `fx_gss_fmt()`, which IS `forcats::gss_cat` — the goldens never had to move) and only the regression side reads the sample (`fx_reg_df()` / `fx_reg_fmt()`). **Moving a crosstab test onto the sample buys nothing and costs it its statistical power**; a regression test that genuinely needs power (a violated proportional-odds assumption, an O(1/n) agreement) takes the whole frame back.

### Threads and workers

✅ The suite **self-pins**: `tests/testthat/setup.R` pins data.table and BLAS/OpenMP per worker, and `tests/testthat.R` sets `OMP_NUM_THREADS=1` before they spawn. Keep the `OMP_NUM_THREADS=1` prefix anyway (grandchild processes, RhpcBLASctl-less setups).

⚠ **The trap this guards against**: `Config/testthat/parallel: true` runs each file in its own PROCESS, and each then multi-threads on its own — measured, 8 workers × (data.table ~6 + OpenBLAS ~10) = 165 threads on 12 logical cores, and a ~1 min suite ran >26 min.

⚠ **`detectCores()` counts SMT siblings.** This CPU reports 12 and has **6** real cores (`/sys/devices/system/cpu/cpu*/topology/thread_siblings_list` shows two siblings each); `parallelly::availableCores(logical = FALSE)` cannot tell either under WSL2. 8 workers beat 6 by ~6 % while oversubscribing a shared machine, so `tests/testthat.R` sizes the pool from the kernel topology. ⚠ **`devtools::test()` does not read `tests/testthat.R`** — set `TESTTHAT_CPUS` yourself there, which is what the recipe above does.

⚠ **`setDTthreads()` must never be called in a per-file loop**: it tears down and rebuilds data.table's OpenMP pool, which inflated a per-file timing harness ~2× and produced the misleading "before" figures in `dev/benchmarks/results_2.0.0/`.

**Never run anything else while the suite runs.** Before blaming the code for a slow run, check whether YOU are the cause: another R of yours running, then `ps -eLo pid,args | grep -c "[-]-no-readline --slave"` (thread count ≫ cores?), then orphans.

### Locale, sandbox, orphans

⚠ **A green local suite does NOT mean a green CI — this box is `fr_FR.UTF-8`.** GNU gettext ignores `LANGUAGE` when `LC_MESSAGES` is `C`/`POSIX`, which is the state under `R CMD check` on Linux and on the CRAN farm. So every French assertion passes here and fails there. French output is guarded by `skip_if_no_gettext()` (`tests/testthat/helper-i18n.R`), and each i18n feature is tested twice — an UNGUARDED English block plus a GUARDED French one. **Never simulate CI unless the maintainer asks**: `LC_ALL=C.UTF-8 LANGUAGE=en OMP_NUM_THREADS=1 Rscript <runner>.R` (use `C.UTF-8`, not `C`, which is harsher than any real runner).

⚠ **Two steps need `dangerouslyDisableSandbox`** — bwrap runs `--unshare-net` and `--ro-bind`s `NAMESPACE`/`man/`: `dev/tests/testthat/test-tab-parallel.R` (mirai's dispatcher needs sockets) and `devtools::document()`.

⛔ **NEVER kill a test run by killing its parent — you orphan the workers, and they do NOT stop.** Measured: two killed suites left 6 R processes alive for 52 minutes at ~860 % CPU, silently starving every later run.

- **Diagnose AND kill unsandboxed** — bwrap runs `--unshare-pid`, so each Bash call gets its own PID namespace: `ps aux` cannot see the orphans, and a sandboxed `kill <host-pid>` would hit the wrong process. Identify yours by the parent's `--file=/tmp/claude-…/<session-id>/scratchpad/…`, never by name alone (Positron runs its own R).
- **Never `pkill -f <pattern>`** — measured, `pkill -f testthat` killed the calling shell, and `pkill -f t9.R` is what orphaned the workers. Read `ps` first, then `kill` explicit PIDs.
- **Never pipe a long run through `tail`/`head`** — they buffer until EOF, so the log looks empty and the run looks hung. Write to a file and read that.
- ⚠ Killing PIDs needs the maintainer: surface the `ps` evidence and hand over the exact `kill -9 <pids>`.

## Jamovi module development

tabxplor's module targets both lines jamovi builds for: `jamovi/0000.yaml` declares `minApp: 2.4.0`, and the two dev machines cover the two channels — **Windows on *solid*** (2.6.44 verified, then 2.7.37 ✓ / 2.7.38), **WSL2 on *current*** (28.x). See the build-and-test policy below.

✅ **jamovi IS installed on BOTH dev machines** — flatpak `org.jamovi.jamovi`, launched with **`jamovi`** (the `~/.local/bin/jamovi` wrapper — never bare `flatpak run`, see below). The module builds with `jmvtools::install(home = "flatpak")` in ~2 min (~33 s once jamovi's R has the dep tree), and Crosstables is verified running on real data.

⚠ **This desktop WSL2 box runs jamovi 28.2, NOT 2.7.36 — measured 2026-08-30.** `jamovi --version` → **28.2.0.0**, `jamovi --r-version` → **4.6.0-x64**, commit `3cced0e1…` dated 2026-08-13, runtime and Sdk **25.08**. The installed `~/.jamovi/modules/tabxplor/jamovi.yaml` agrees (`rVersion: 4.6.0-x64`, rebuilt 2026-08-29), and `jmvtools` is **28.2**. This matches the decided policy — **Windows tests *solid*, WSL2 tests *current*** — because jamovi renumbered after 2.7.38 (the series is 28.x, not 2.8.x) and **Linux has no solid channel at all**. The series fixes the R version (2.7 → R 4.5.0, 28.x → R 4.6.0) and the frozen CRAN snapshot, so pin `jmvtools` to the app on each machine.

⚠ **Nothing is masked here any more, and the version FIELD lies.** `flatpak list` / `flatpak info` report `Version: 2.7.27` — upstream stopped updating the appstream `<releases>` block after the renumbering — while `/app/lib/jamovi/version` and `jamovi --version` both say `28.2.0.0`. `flatpak mask` prints nothing and `flatpak remote-info flathub org.jamovi.jamovi` returns the installed commit, so the app is simply current. **Verify by mechanism, never by the version field**: `jamovi --version`, `jamovi --r-version`, and `--r-version` must equal the module's `rVersion`.

⚠ **`flatpak run --devel` needs the freedesktop *Sdk*, not just the Platform**, and an update pulls only the Platform. jamovi 28.2 moved to the **25.08** runtime, so `jmvtools::install(home = "flatpak")` dies with `runtime/org.freedesktop.Sdk/x86_64/25.08 not installed` until you run `flatpak install -y flathub org.freedesktop.Sdk//25.08`. Check with `flatpak info org.jamovi.jamovi | grep -i runtime` after any jamovi update.

✅ **The six "OPEN — maintainer step: regenerate `jmvtab.h.R`" items (Phases 7a, 7e, 7g-i, 7g-ii, 7g-iii, 7h) are CLOSED** — one `jmvtools::prepare()` covered all of them, and the compiled **`uijs` blob** means those UI changes are live in a running app for the first time.

✅ **A second `prepare()` ran on 2026-08-13** (as part of `jmvtools::install()` on the laptop) and closed every `.h.R` item accumulated since — z13's `jmvtabreg.a.yaml` (`na`'s three values), z16's `jmvtab.a.yaml` (`test_robust` → the `design_effect` checkbox) and z16-iiiii's (`method_ratio` removed). **Measured against HEAD**: `design_effect` went **0 → 11** occurrences in `jmvtab.h.R` (the checkbox was declared in the YAML but absent from the stale `.h.R`, so `isTRUE(NULL)` made it **inert** — every claim in its help text was untrue in the running module), and the dead options went to zero (`test_robust` 10→0, `method_ratio` 10→0, `na = "drop_all_models"` 1→0, `ids` 13→0, `strata` 13→0, `fpc` 12→0). `inst/i18n/fr.json` is regenerated from `jamovi/i18n/fr.po` at the same time: translated strings **72 → 159**; the ~21 that disappear are stale msgids for labels renamed across phases (`chi2 = <i>(Chi2 test)</i>`, `after_ci <i>(…)</i>`), and most of the 44 still untranslated are argument **values** (`all`, `auto`, `ci`, `at`) that stay English on purpose.

⚠ **`prepare()` proved the hand-edited `.h.R` had a latent bug**, so do not hand-edit it again. `R/jmvtab.h.R` was hand-mirrored to the YAML across ~7 commits; the compiler reproduced 778 of its 780 lines but corrected `exportExcel` (`type: Action`) from `NULL` → `FALSE` **and gave it a default it lacked** — without which `tabxplor::jmvtab()` called from R throws. The never-edit rule earned its keep.

⚠⚠ **`ELECTRON_RUN_AS_NODE` — do not debug jamovi without knowing this.** Claude Code/Positron export `ELECTRON_RUN_AS_NODE=1`; flatpak passes it into the sandbox and jamovi's Electron runs as **plain node** → **exit 0, no window, no error**, and `jmvtools::install()` dies `"bad option: --install"` (rc=9). `flatpak run --unset-env=` is NOT enough (zypak re-spawns children via the host); only `env -u` on the host works — which is what the `jamovi` wrapper does. In R: `Sys.unsetenv("ELECTRON_RUN_AS_NODE")` before `jmvtools::install()`. ⚠ `jmvtools::check()` passes regardless — it never reaches Electron — so a green `check()` proves nothing here.

⚠⚠ **`R_LIBS_USER` — jamovi's R reads your library, and the old fix no longer separates them.** jamovi's flatpak bundles **its own R** and, having `filesystems=home`, it reads your `~/.Renviron` and R's default `R_LIBS_USER`. The 2026-08-13 fix was to make the path version-generic —

```sh
R_LIBS_USER=${HOME}/.local/lib/R/%p-library/%v   # since 2026-12-21 (was R's default ~/R/…): %p = platform, %v = major.minor
```

— which worked while jamovi was on R **4.5.0** and the system on **4.6**. ⚠ **jamovi 28.x is on R 4.6.0 and system R is 4.6.1, so `%v` is `4.6` for BOTH and they now share one library.** Measured 2026-08-30 from inside the sandbox: jamovi's `.libPaths()` is `/home/dev1/R/x86_64-pc-linux-gnu-library/4.6` **before** `/app/lib/R/library`, and it resolves `jmvcore` **2.7.35** (system) in place of its own bundled **2.7.38**, plus system `data.table` and `Rcpp`. The old crash signature (`data_table.so: undefined symbol: R_duplicateAsResizable`) will not recur — both are 4.6, so the ABI matches — but **version skew is silent**: building this study's probes, a script that let the system `jmvcore` win failed with `could not find function "RProtoBuf_new"` and succeeded once the path was pinned to `/app` — mechanism not pinned down, but the fix is the pin. There is no env-var cure (the assignment is unconditional, so `withr::with_envvar()` does not help): to get a clean read, pin the path in the call itself —

```r
.libPaths(c("/home/dev1/.jamovi/modules/tabxplor/R", "/app/lib/R/library"))
```

Diagnose in one line: `flatpak run --command=/app/bin/Rscript org.jamovi.jamovi -e '.libPaths()'` — anything outside `/app` is contamination. ⚠ This bites on **any** second R sharing a minor version.

⚠ **WSLg is in COPY MODE** (known WSL 2.7.x bug [microsoft/WSL#40618](https://github.com/microsoft/WSL/issues/40618)): windows can be slow or render blank (taskbar entry + penguin icon, `[WARN:COPY MODE]` in the title). **Not a jamovi problem** — plain `xmessage` fails identically. One-time fix, persists across reboots: `sudo mkdir -p /mnt/shared_memory && sudo mount -t tmpfs tmpfs /mnt/shared_memory`. ⚠ The bug is *unstable* — it sometimes renders fine without the mount, then regresses; a working window is not evidence the mount is unneeded.

⚠ **There are THREE build paths, and they are not interchangeable — `.jmo` bundles are platform-specific.** CI is the release path; the two local ones are development tools:

| Target                                  | jamovi                                           | Checkout                                                                    | Recipe                                                                                                                                                                           |
|-----------------------------------------|--------------------------------------------------|-----------------------------------------------------------------------------|----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| **All seven files** (the RELEASE path)  | downloaded per job, both lines                   | the tag, on GitHub                                                          | `.github/workflows/jmo.yaml` — macOS arm64/Intel, Windows, Linux × solid/current, verified in jamovi's own R, into a draft release (`dev/jamovi_library_vs_sideloading.md` §3.4) |
| **Linux `.jmo`** (WSL, the dev loop)    | flatpak `org.jamovi.jamovi` **28.2 ✅ installed** | `~/github/tabxplor` — **authoritative for source**                          | `jmvtools::install(home = 'flatpak')` (setup doc §7.4; the SDK `org.freedesktop.Sdk//25.08` is REQUIRED — `flatpak run --devel` is how the compiler reaches R)                   |
| **Windows `.jmo`** (solid-line testing) | Windows jamovi, **kept forever**                 | `D:\Statistiques\github\tabxplor` — **build-only: pull, build, never edit** | `options(jamovi_home='C:/Program Files/jamovi 2.6.44.0'); devtools::load_all(); jmvtools::install(); devtools::load_all()`                                                       |

The Windows checkout survives because only a real Windows app can *test* a solid-line build. The rule that matters: **never edit tabxplor in both places.** Edit in WSL, pull on Windows, build there.

⚠ **Any build rewrites the source tree**: `R/*.h.R` and `jamovi/0000.yaml` are regenerated, and `inst/i18n/` is EMPTIED and refilled from `jamovi/i18n/*.po`. Harmless in CI's throwaway checkout — and CI hands the regenerated files back as its `generated-files` artefact, which is how they are refreshed without a local jamovi.

✅ **`jmvtools` is pinned per machine, to the app it builds for** — **28.2** on this WSL2 box (measured), **2.7.26** on Windows. ⚠ Never `install.packages("jmvtools", repos = "https://repo.jamovi.org")` — that index serves 2.7.26 **and** 28.0-28.3 at once, so a bare install silently takes the newest. Use the explicit tarball, e.g. `install.packages("https://repo.jamovi.org/src/contrib/jmvtools_2.7.26.tar.gz", repos = NULL, type = "source")` (install `node` from that repo first — `repos = NULL` resolves no deps). The two toolchains do **not** conflict: the bundled `jamovi-compiler` in 2.7.26 and in 28.2 both hard-pin `jms: '1.0'` and both accept `jas` in `(1.1, 1.2]`, so the git-tracked `jamovi/*.yaml` stay valid for both.

⛔ **Flathub keeps only ~5 commits, so old jamovis cannot be reinstalled.** 2.6.44 is long pruned, and 2.7.36 has since gone the same way — this box was updated to 28.2 on 2026-08-13. **2.6- and 2.7-solid compatibility is verified on Windows only**, via the build-only Windows checkout, which is kept forever for exactly that reason. Check `flatpak remote-info --log flathub org.jamovi.jamovi` before assuming any given version is still installable.

To know the real structure of the final .html and .js, check at this live capture done from dev console (for a basic table) :
- `dev/jamovi/dev_console_live_capture/Jamovi_tabxplor_1_3_1_basic_table.html` : the live html from tabxplor 1.3.1 jamovi module
- `dev/jamovi/dev_console_live_capture/127.0.0.1_56680_MAIN_ELECTRON/` : the exported main election scripts
- `dev/jamovi/dev_console_live_capture/127.0.0.1_56683_tabxplor_jmvtab_analysis_UI/` : the exported tabxplor jmvtab analysis UI scripts
- `dev/jamovi/dev_console_live_capture/127.0.0.1_56684_results/` : the exported jamovi "results" panel scripts (where the actual table appears)

To **capture new html** in the dev console, **ask the maintainer whenever you need**.

Look at `dev/jamovi_module.md` and `@dev/jamovi/` for detailed informations.

---

## tabxplor github repo

Branches :
- `dev` is the branch where development happens
- `release/<version number>` is the version stripped of dev only files
- `master` is the public user-facing branch

Commits :
- **The maintainer makes the commits.** Do not commit unless explicitly asked.
- The maintainer authors and signs every commit and is solely responsible for it; the assistant does not co-sign.
- The release procedure is `dev/release_checklist.md` — read it before touching a release branch.

---







## tabxplor development roadmap

Currently implementing tabxplor 2.0.2. **Update the sections below at the end of every work session.**

#### Verification (every phase)

- **Byte-identity**: `devtools::test("~/github/tabxplor")` after each phase; `test-golden.R` + `test-export-parity.R` + `test-fmt-contract.R` + `test-fuse-parity.R` stay green. Intentional output changes → rerun `dev/make_golden.R`, review the `_golden/`/`_snaps/` diff consciously, `testthat::snapshot_accept()`.
- **Release gate**: `devtools::check()` (~3 min, run manually by maintainer) before CRAN.

---

#### v2.0.2 — Phase 18 — un jeton d'affichage pour l'écart garanti (TODO)

**Le besoin.** `color_signif = "guaranteed_effect"` calcule déjà, case par case, la borne de
l'intervalle la plus proche de zéro — `fmt_color_plan()`, `floor_q <- case_when(sig_pos ~ bd$lo,
sig_neg ~ bd$hi, TRUE ~ NA_real_)` — mais seulement comme **score de couleur** : rien ne la rend, et
aucune fonction exportée ne la donne. Or c'est le nombre qu'une phrase de commentaire cite (« l'écart
atteint au moins *x* points »), et c'est celui que les étudiant·es du M1 doivent lire dans une case.
Faute de jeton, `formations_stat` le recalcule à la main (`ecarts_garantis()`, dans son `R/setup.R`),
et une séance a publié « au moins 41 points » là où l'intervalle `[-41 ; -13]` n'en garantit que
treize : lire la borne basse sans regarder le signe est l'erreur que ce jeton supprimerait.

**À faire.**
- Un jeton d'affichage **dérivé**, sur le modèle de `display = "odds"` (phase 1) : pas de 22e champ
  dans `fmt`, une valeur calculée depuis `ci_inf` / `ci_sup` et le neutre de l'échelle
  (`EST_SCALES[[scale]]$neutral` : 0 en additif, 1 en multiplicatif). Nom à choisir — `gua`, `floor`,
  `ci_gua` —, ajouté à `DISPLAY_TOKENS` et documenté dans `?tabxplor-display`.
- Un gabarit nommé qui s'écrive d'un mot, par exemple `display = "base_gua"` (`{base} {gua}`), pour
  que Jamovi l'offre dans sa liste déroulante comme `base_ci`.
- **Rien quand l'intervalle contient le neutre** : la case affiche le pourcentage seul, comme elle
  est déjà grise sous `grey_non_signif`. Un zéro y serait faux.
- La légende dit ce que la borne veut dire, une fois par tableau, comme celle de `guaranteed_effect`.
- Tests : les trois cas (deux bornes positives, deux négatives, l'intervalle qui contient le neutre),
  sur un pourcentage et sur une moyenne ; et le passage diff ↔ ratio, qui a déjà son `rescale_bound()`.

**Ce que cela ferme, en aval** : `ecarts_garantis()` devient un appel `tab(display = "base_gua")`,
et la règle « la borne la plus proche de zéro » cesse d'être une consigne écrite dans un cours.


---

#### v2.0.2 — Phase 1 — `get_data` dit la nature de chaque ligne **DONE**

`tab_html(get_data = TRUE)` rendait des chaînes, et perdait ce que le rendu sait : quelles lignes il a ajoutées. Sous plusieurs `row_vars`, les lignes de test (`pvalue`, taille d'effet) et la ligne `n` de `pct = "col"` sont **intercalées après chaque bloc**, et un consommateur qui apparie le rendu à l'objet par position (le `tx_grid()` de `formations_stat`) tombait sur une ligne de pied. Le cadre porte désormais `attr(, "row_kind")`, une valeur de `ROW_KINDS` par ligne (`tab_row_roles()`), sauf pour un modèle transposé ; l'aller-retour `cells = get_data` est inchangé. Test dans `test-tab-render-html.R`.

#### v2.0.2 — Phase 2 — `tab_reg(ref = c(var = 3))` : une référence par son rang **DONE**

Demandé par le M2S1 de `formations_stat`, qui enseigne `ref =` par le rang de la modalité, comme `ref = 1` dans `tab()` : le nom d'une modalité est à recopier lettre pour lettre, préfixe compris (`"3-45 à 54 ans"`), alors que le tableau l'affiche sans. `reg_ref_level()` lit désormais un entier comme le rang parmi les modalités substantielles (celle des valeurs manquantes exclue, comme `"first"` et `"last"`) ; une modalité littéralement nommée `"2"` garde la priorité, un rang hors bornes s'arrête en nommant les modalités, et un nombre nu reste une ancre pour les prédicteurs continus. Doc de `ref` et un test dans `test-reg-resolve.R`. Reste hors de portée : le champ `ref` par prédicteur de l'interface jamovi.

**Suite (2026-09)** : le M2S1 n'enseigne plus le rang. `tab_reg()` range la référence en tête de son bloc, si bien qu'une modalité prise au milieu d'une ordinale en casse l'échelle ; le cours écrit donc le nom recopié de `levels()`, garde les ordinales dans leur ordre et les retourne par `fct_rev()`. Le rang reste lu, et seul le `# DESIGN:` de `reg_ref_level()` a changé.

#### v2.0.2 — Phase 5 — `cleannames` ne coupe plus un nom composé **DONE**

`cleannames_condition()` retirait tout mot suivi d'un tiret et d'une majuscule : « Gevrey-Chambertin » s'affichait « Chambertin » dans Jamovi (base du recensement de la L3 de formations_stat), et « Saint-Julien », « Nuits-Saint-Georges », « Sud-Est », « Dupont-Aignan » de même, plus le « [- » d'un quartile négatif (relevé M2S1, séance 2). Un préfixe est désormais un code : il porte un chiffre (« 1- », « 1a- »), ou ne finit pas par une minuscule (« A- », « NA- »), et ne commence jamais par `[` ou `(`. Mesuré sur 126 607 libellés et noms de variables des bases de formations_stat : ces douze cas sont les seuls qui changent. Un test dans `test-utils.R` ; suite livrée verte (5 038). Le module jamovi le prendra à sa prochaine construction.

#### v2.0.2 — Phase 2 — une valeur d'option écrite sans guillemets (TODO)

**Le besoin.** L'erreur la plus fréquente d'une première séance de R est d'oublier les guillemets autour de la valeur d'une option. `tab()` y répond aujourd'hui de trois façons, dont deux illisibles pour qui débute (mesuré sur la base HCMST du M1S1, 2026-09) :
- `pct = row`, `levels = first`, `na = drop` : « cannot coerce type 'closure' to vector of type 'character' », parce que `row`, `first` et `drop` sont des fonctions de R ;
- `color = difference`, `color_signif = grey_non_signif` : « objet 'difference' introuvable » ;
- `pct = "rows"` : déjà un bon message (« Unknown `pct` value "rows". ℹ Valid: … »), qui liste les valeurs possibles.

**À faire.** Pour chaque option à valeurs textuelles (`pct`, `na`, `levels`, `color`, `color_signif`, `display`, `ci`, `comp`, `ref` quand il n'est pas numérique…), capturer l'argument **avant** son évaluation (`rlang::enexpr()` ou `substitute()`) : si c'est un symbole nu, ou si l'évaluation rend une fonction, s'arrêter sur « `pct` attend un texte entre guillemets : écrire `pct = "row"` », avec le nom du symbole remis entre guillemets, puis la liste des valeurs valides comme pour `"rows"`. Le message est en français sous `tabxplor.lang = "fr"`. Tests : les cinq formes ci-dessus, et qu'une valeur passée par un objet (`p <- "row"; tab(..., pct = p)`) reste acceptée.

**Ce que cela ferme, en aval** : le tableau des erreurs de `cours/M1S1_quanti/M1S1_aide-memoire.qmd` (formations_stat) perd sa ligne « closure », et la séance 2 du M1S1 enseigne le message clair — à condition que la bibliothèque de la salle informatique ait cette version.

#### v2.0.2 — Phase 3 — des messages d'erreur pour qui débute (TODO)

**Le besoin.** La séance 2 du M1S1 de `formations_stat` (première séance de R, pour une classe qui n'a jamais programmé) a mesuré ce que `tab()` répond aux fautes les plus probables d'un copier-modifier, sur la base HCMST (2026-09). La phase 21 traite les guillemets oubliés ; restent cinq cas, où le message est absent, en anglais, ou ne dit pas quoi faire. Une première séance de code se joue sur la première erreur rencontrée seul·e : un message qui nomme la faute et sa réparation vaut plus qu'une page de cours.
- **`c()` oublié, sans aucun message.** `tab(row_vars = PERIODE_RENCONTRE, col_vars = RENC_EN_LIGNE, RENC_AMIS, …)` : la seconde variable part par position dans `tab_vars`, et le tableau sort en sous-tableaux (« Par des amis » / « Pas par des amis » / « Ensemble »), la colonne voulue disparue. La séance l'enseigne comme erreur silencieuse ; un avertissement la ferait voir.
- **Une variable mal écrite** : « Can't select columns that don't exist. ✖ Column `TYPE_COUPLE` doesn't exist. » — juste, mais sans la variable voulue ni le rappel des majuscules.
- **`test = "TRUE"`** : « `test` must be `TRUE` or `FALSE`. ✖ Got "TRUE". » — le message dit la règle, pas la réparation (retirer les guillemets).
- **La base introuvable** (`hcmts |> tab(…)`) : « objet 'hcmts' introuvable », message de R de base, qui ne dit ni où regarder ni quoi relancer.
- **La langue** : sous une session R en français, les messages de base R sont traduits, ceux de `tab()` (rlang / cli) restent en anglais ; la classe lit donc deux langues dans la même console.

**À faire.**
- **`tab_vars` rempli par position, alors que `row_vars` ou `col_vars` sont nommés** : avertir (pas s'arrêter : l'appel tout positionnel `tab(d, a, b, c)` reste légitime), en nommant la variable et la réparation : « `RENC_AMIS` a été pris pour `tab_vars` (un sous-tableau par modalité). Pour plusieurs variables de colonne : `col_vars = c(RENC_EN_LIGNE, RENC_AMIS)`. » Détection par `match.call()` ou `rlang::call_match()` : `tab_vars` absent des noms de l'appel mais présent dans l'appel apparié.
- **Une variable introuvable** : ajouter au message de sélection les noms les plus proches (`utils::adist()` ou `agrep()`, casse ignorée), et « les majuscules comptent ; `names(base)` liste les variables ».
- **Un booléen écrit en texte** (`test`, et tout argument logique de `TAB_ARGS`) : « écrire `test = TRUE`, sans guillemets », quand la chaîne vaut `"TRUE"` ou `"FALSE"`. Ne pas l'accepter en silence : c'est la distinction texte / `TRUE` que la séance enseigne.
- **La base** : forcer `data` dans un `tryCatch()` au début de `tab()`, et sur une erreur d'objet introuvable relancer « La base `hcmts` n'existe pas dans la session : vérifier son nom dans l'onglet Environment, ou relancer la ligne `readRDS()` du bloc de démarrage. »
- **La langue** : ces messages, et ceux de la phase 21, en français quand `tabxplor.lang = "fr"` (ou quand `Sys.getenv("LANGUAGE")` commence par `fr`, à trancher), par la table des libellés que la légende emploie déjà.
- Tests : les cinq formes ci-dessus, un appel tout positionnel qui n'avertit pas, une valeur passée par un objet (`b <- TRUE; tab(…, test = b)`) acceptée.

**Ce que cela ferme, en aval** : le tableau « Lire un message d'erreur » de `cours/M1S1_quanti/M1S1_aide-memoire.qmd` et l'exercice `#exr-messages-erreur` de `cours/M1S1_quanti/M1S1_02.qmd` (formations_stat) se réécrivent sur les nouveaux messages, et l'erreur silencieuse du `c()` oublié devient un avertissement qu'on lit — une fois la bibliothèque de la salle informatique mise à jour.

#### v2.0.2 — Phase 10 — les couleurs des graphiques en propriétés CSS, `tab_plot_vars()` **DONE**

Pour les figures SVG de txtheme qui suivent le mode de la page. `tab_css(theme = "auto")` (html et cells, pas md) déclare `--tabxplor-p1`…`p4`, `m1`…`m4`, `o1`…`o4`, `u1`…`u4` (rampes des canaux texte et fond de `fmt_point_palette()`) et `--tabxplor-plot-{text,grey,grey2,bg,subtle,accent,point}` (`tx_plot_colors()`), clair sous `:root` et les crochets clairs, sombre sous le média et les crochets sombres ; `tab_plot_vars(theme)` exporte la carte hex clair en majuscules → propriété, issue de la même table (`tx_plot_var_table()`, `R/tab-css.R`) ; deux propriétés au même hex clair mais au sombre différent : erreur. `test-plot-vars.R` : chaque couleur peinte en SVG par `forest_plot()` et `reg_check_plots()` (clair) est dans la carte. Suite : 5 298 réussis, 0 échec. Les deux articles français (`vignettes/articles/*-fr.Rmd`, pkgdown seul) appellent `txtheme::tx_knitr_figures(theme = FALSE)` si txtheme est là : leurs graphiques sortent en SVG, que `txtheme-figures.js` met dans la page, où ils suivent l'interrupteur ; les vignettes anglaises, qui partent sur le CRAN, ne nomment pas txtheme (absent du CRAN : une note à `R CMD check`).

#### v2.0.2 — Phase 6 — une note `subtext` de plusieurs lignes perd tout sauf la première **DONE**

Fait avec la Phase 8 (2026-11-10). `footer_lines()` (`R/tab-footer.R`) découpe chaque élément de `subtext` sur `\r?\n` à l'entrée du pied (`new_footer_ctx()`, `footer_plan()`, `footer_claims_layout()`), lignes vides retirées : html, md, console et Excel voient les mêmes lignes, chacune avec son libellé en gras, et un `<legend>` seul sur sa ligne d'une chaîne à `\n` réclame toujours la mise en page. `footer_label_split()` est en `(?s)` et ne tronque plus rien. L'objet garde la chaîne telle quelle (`get_subtext()`). Test : `test-tab-md.R` (« a multi-line subtext keeps every line »).

#### v2.0.2 — Phase 8 — `tab_md()` écrit le dialecte Markdown des présentations ; `target = "slides"` ; `tab_css(format = "cells")` **DONE**

Contrat : `mdbooks/dev/presentation/tableaux.md` § 6-9 (lu par le filtre `tableaux.lua` de txtheme et la grammaire de mdbooks). Le nouveau format est le défaut de toute sortie Markdown (décision de l'utilisateur, 2026-11-10).

- **Le corps, pour les deux cibles** (`md_render_one()` réécrit) : noms des variables de colonne en italique sur la ligne d'en-tête, modalités sur la première ligne du corps, une ligne vide ferme l'en-tête (sans noms : modalités sur l'en-tête). Plusieurs variables de ligne ou `tab_vars` : une colonne d'intitulés à gauche, en-tête vide, `--:`, nom (ou niveau) en italique sur la première ligne du groupe, une ligne vide entre groupes. Colonne espaceur `| |`/`|-|` entre blocs (`col_blocks`) et avant la référence, plus après les intitulés. Gras sur l'intitulé de référence seulement (`**Ensemble**` en français, `**Total**` sinon, ou `tabxplor.total_names` s'il est réglé), jamais dans une case. Plus de ligne d'unité ni d'espaceur en tête. Espaces ASCII seulement (`md_ascii_spaces()` en dernier filet) ; cellules alignées en entier sur la largeur de colonne. Français : « 40 % », virgule décimale. Une valeur manquante d'un tableau croisé s'écrit « — » (le vide est un filet), expliqué en `Note`.
- **Les Totaux identiques de variables de ligne fusionnées** ne sont écrits qu'une fois, à la fin, dans leur propre groupe ; des Totaux différents restent dans leur bloc.
- **Les lignes chi2 / V de Cramér** ne sont plus des lignes du tableau (`tab_export_prep(test_rows = FALSE)`, qui garde le bloc d'ajustement d'une régression) : une phrase `Note` (`md_test_note()`).
- **Le pied** (`md_footer()`), dans l'ordre : `Lecture` (slides, `reading = TRUE`), les lignes de l'utilisateur, `Champ`/`Source` à compléter (`…`, slides), `Note` (sens des pourcentages, pondération, modèle, étoiles si affichées, tests, tiret), `Couleurs` (nouvelle légende courte, style `"chips"` de `legend_streams()` : mesure, référence, les seuils en pastilles, `;` entre les deux côtés). Page : libellés en gras et sauts `\` comme avant ; slides : libellés nus, lignes collées.
- **`target = c("page", "slides")`** (option `tabxplor.md_target`, ligne `target` dans `EXPORT_ARGS`). Slides : ni div ni `<style>`, `cleannames` (sauf une plage « 18-44 ans », `md_cleannames()`), pas d'étoiles sauf `stars = TRUE`, `var_names` = noms de colonne seulement à partir de deux variables de colonne, presse-papiers par défaut en session interactive (aperçu console gardé).
- **`tab_css(format = "cells")`** : `.p1`–`.m4`, `.o1`–`.u4`, `.g1`, `.g2`, gras de base, encre sur fond, mêmes couches clair/sombre et crochets qu'avec `"md"`, sans aucun `.tabxplor-tab`, sans palettes d'impression scopées et, par défaut, sans `@media print` (le PDF des diapos garde ses couleurs).
- **Repli `:has()`** vérifié dans Chromium (pandoc de Quarto, `tab_css()`) : lignes vides en filets, espaceurs en filets verticaux. Deux retouches du CSS md : la règle de filet vertical ne vise plus les `th` vides (la ligne des noms en a), et `td{white-space:nowrap}` remplace l'insécable. Reste : la case d'angle vide d'un tableau à intitulés reçoit un filet gauche.
- `po/` : neuf msgid (Lecture, Champ, Source, Note, Couleurs, sens des pourcentages, « aucune observation »), `.mo` recompilé (368 messages).
- `dev/dialect_fixture.R` écrit les cinq tableaux de référence (gss_cat 2014, `target = "slides"`, français) pour les tests de txtheme : `Rscript dev/dialect_fixture.R <sortie.md>` depuis la racine du paquet.

Vérifié : suite livrée **5 112 réussis, 0 échec, 3 sautés** ; `_snaps/golden.md` relu puis accepté ; les cinq formes lues comme `Table` par le Pandoc 3.10 de Quarto (test). Non relancé : `dev/tests/testthat/test-tab-md-sweep.R`, écrit pour l'ancien format (`:-`, ligne d'unité, U+00A0), à réécrire à la prochaine passe de la seconde suite.

#### v2.0.2 — Phase 9 — `tab_md()` : « Total » gardé, champs alignés, cases grises, étalements **DONE**

D'après la revue de la planche des tableaux par l'utilisateur (2026-11-11 ; mdbooks `dev/presentation/tableaux.md` § 0, 6.4, 6.5, 6.11, 7).

- **« Total » gardé** : `md_total_word()` a disparu. Chaque total garde l'étiquette de la construction (« Total », « Total 2000 », « Total Ensemble » d'une `tab_vars`, ou `tabxplor.total_names`). Le total général d'une `tab_vars` n'est plus vidé. La légende dit « la ligne Total ». Avant, trois lignes `**Ensemble**` identiques sortaient d'une `tab_vars`.
- **Champs alignés** (`md_cell_tokens()`, `md_split_asides()`, `md_align_tokens()`, qui remplacent `md_cell_text()`) : une case devient ses jetons (apartés avant, primaire et balises de span, apartés après). Chaque rang de jeton est aligné à droite à la largeur de la colonne, les balises d'un span comptant comme des espaces dans une case sans span. Le remplissage va entre les champs, plus dans les parenthèses. En chasse fixe : `100 %   (262)` sur `100 % (1 890)`, intervalles et régressions (`(4,0) [+1,0]{.p2}`) compris.
- **Cases grises** : dans une colonne colorée, une case ni colorée ni ancre (`a$anchor`, la règle de `tab_html()`) s'écrit `[22 %]{.g1}` ; pas de `.g2`. Le tiret d'une valeur manquante passe par les jetons (`dash_rows`), aligné sur les chiffres.
- **Étalements** (`md_spread_levels()`) : après un `spread_vars`, les blocs sont recoupés par niveau. Pas d'espaceur entre les sous-populations d'un même niveau, un avant la sous-population totale (`total_names["tab"]`, en gras). La ligne des noms est écrite dès que plusieurs niveaux sont gardés (`md_slides_var_names()`). `n = "no"` retire le bloc d'effectifs ; pas d'option `n_min` (décision de l'utilisateur : `filter()` avant `tab()`).
- **Seconde suite** : `dev/tests/testthat/test-tab-md-sweep.R` remis au dialecte (blancs au lieu de tirets, étiquettes de `tab_vars`, aucune espace de chiffre, toutes les lignes d'un tableau d'une même largeur) ; `test-tab-md.R` +3 (alignement, gris, étalement).
- **`dev/dialect_fixture.R`** écrit aussi un étalement et une régression, dans `~/github/txtheme/tests/testthat/fixtures/dialecte.md`, que `test-tableaux.R` de txtheme lit.

- **La ligne de couleurs s'appelle « Repères de couleur »** en français (`msgstr` de « Colours », `.mo` recompilé ; demande de l'utilisateur) ; l'anglais garde `Colours`.
- **Sur une diapo, pas de titre automatique de régression** : `target = "slides"` n'écrit que la légende donnée (`caption =`, ou celle de la table), jamais `reg_title`, qui doublait le titre de la diapo ; la page garde son titre.

Vérifié : suite livrée **5 146 réussis, 0 échec, 3 sautés** ; `_snaps/golden.md` relu (seuls l'espacement, `{.g1}` et les étiquettes « Total … » changent) puis accepté ; seconde suite `tab-md-sweep` **85 réussis**. `test-tab-md.R` +1 (la légende d'une régression).

Après une troisième relecture (même jour) :

- **Les étoiles sortent du span** : `[+1,0]{.p2}***`, sans couleur et sans échappement (elles disent la certitude, la couleur dit l'écart). Seules les marques d'une palette de publication restent dans le span (`mark_nchar`). Un jeton `S`, aligné à gauche juste après le span, les fait commencer sur une même colonne. Pandoc (`markdown`, `commonmark_x`, `gfm`) et markdown-it les lisent comme du texte : une suite d'étoiles collée à un nombre et suivie d'une espace ou de la fin de la case ne peut que fermer une emphase, et aucune case n'en ouvre (test sur sept formes, régression comprise). La clé des étoiles du pied reste échappée.
- **Les étoiles par défaut dans les deux cibles** (`stars = NULL` → `TRUE`) : il n'y en a que là où le tableau en porte, une régression.
- **Plus de nettoyage propre aux diapos** (`md_cleannames()` supprimé) : les intitulés suivent `tabxplor.cleannames`, comme partout (décision de l'utilisateur ; le skill `presentation` l'enseigne).
- **La div `.tabxplor-tab` garde une ligne vide dans chaque clôture** (markdownlint MD058).

Vérifié : suite livrée **5 186 réussis, 0 échec, 3 sautés** ; `_snaps/golden.md` relu (seules les étoiles nues et alignées, et les lignes vides de la div, changent) puis accepté ; `tab-md-sweep` **85 réussis**. Tests : `test-tab-md.R` (étoiles hors du span et lues comme du texte par trois lecteurs, lignes vides de la div).

#### v2.0.2 — Phase 11 — `cleannames` : un nombre suivi d'un tiret reste un code **DONE**

La Phase 9 avait fait lire ensemble les intitulés d'une variable (`clean_level_names()`) pour qu'une plage « 18-44 ans » garde son « 18- » : un tiret suivi d'un chiffre n'était un code que si un intitulé de la variable le prouvait. Les variables numérotées dont **tous** les intitulés ont un chiffre après le tiret gardaient alors leur code : « 1-0 à 14 ans » … « 7-80 ans ou plus » (`rp_numeroter()` de formations_stat), « 1-1 personne », « 1-2012 », « 3-65 ans et + » à rebours. Mesuré sur les 137 bases de `data_mf` et de formations_stat (11 644 jeux d'intitulés) : 96 variables touchées, l'ancienne règle juste sur les 96, et aucune plage écrite avec un tiret. Décision de l'utilisateur : retour à `cleannames_condition()` seul (`git apply -R` des quatre fichiers), et une plage s'écrit avec un mot (« 18 à 44 ans »), règle dite dans `?tab`, `?tab_reg`, NEWS et le `# DESIGN:` de `cleannames_condition()`, et appliquée à la source dans `data_mf`. Test : `test-utils.R` (codes réels nettoyés, « 18 à 44 ans » gardé, « 18-44 ans » → « 44 ans » verrouillé, un prédicteur de `tab_reg()`). Vérifié : suite livrée **5 298 réussis, 0 échec, 3 sautés**, goldens inchangés.

#### v2.0.2 — Phase 12 — `tab.wrap_rows` et `tab.wrap_cols` en options de chunk **DONE**

Demandé par le *maintainer* de `formations_stat` (5 décembre 2026) : les tableaux d'`interpret()` de ggfacto (deux ou trois colonnes de libellés côte à côte) défilaient dans la colonne de texte des cours, et un tableau affiché par son nom ne reçoit aucun argument. `tab_html()` prend `wrap_rows = NULL, wrap_cols = NULL`, résolus par l'argument, puis l'option de chunk, puis 35 et 15, comme `tab.cap` (`# DESIGN:` à l'endroit) ; doc dans `TX_ARGS` (`doc_for$tab_html`), NEWS. Mesuré sur les pilotes d'AGD de formations_stat : à `tab.wrap_rows: 25`, aucun des cinq tableaux qui débordaient ne déborde plus ; `wrap_cols` ne gagnait rien. Test : `test-tab-render-html.R` (l'option coupe, un argument l'emporte). Vérifié : suite livrée **5 303, 0 échec, 3 sautés**.

#### v2.0.2 — Phase 13 — les noms courts des classes d'annotation **DONE**

Le 19 décembre 2026, avec txtheme, mdbooks, formations_stat et pandoc-span-highlight : un texte neuf écrit `[x]{.terr}`, `.ref`, `.prec`…, les noms longs restent lus partout (table `TX_ANNOTATIONS` de txtheme, `inst/annotations.json`). Ici, les 9 spans de `dev/site_theme_preview_elements.md` passent aux noms courts ; aucun code de tabxplor ne lit ces classes, et sa feuille de style n'en a aucune.

#### v2.0.2 — Phase 7 — `outcome_level` par son rang, et trois défauts relevés par formations_stat (M2S1, séance 2, V2) (TODO)

Demandé par le *maintainer* de `formations_stat`. Rien n'est changé dans le code ; chaque point est mesuré sur la version de développement (2026-09-29).
- **`outcome_level = 2` ne fonctionne pas** : `tab_reg(d, AVION, URBAIN_5, outcome_level = 2)`, `c(AVION = 2)` et `"2"` s'arrêtent tous sur « `outcome_level` "2" is not a level of "AVION" » ; seul le nom complet, préfixe compris, passe (`c(AVION = "2-N'a pas pris l'avion")`). La séance 2 du M2S1 l'enseigne pour expliquer la réponse rare d'une variable fréquente à plus de 80 % : un rang serait plus simple à écrire, comme `ref = c(var = 3)` (phase 2). À faire : lire un entier comme le rang parmi les modalités substantielles, par la même fonction que `reg_ref_level()` (une modalité littéralement nommée `"2"` garde la priorité ; un rang hors bornes s'arrête en nommant les modalités) ; accepter aussi un nombre nu quand il n'y a qu'une variable à expliquer ; et le libellé nettoyé (« N'a pas pris l'avion »), comme le menu de Jamovi l'affiche. Doc de `outcome_level` et tests.
- **Une variable recodée emboîtée dans une autre fait disparaître la ligne « Colinéarité » sans un message** : ajouter au modèle `DIPLOM_3` à côté de `DIPLOM_5`, ou `INSEE_TUU2014` à côté de `URBAIN_5` (SVEN 2017), donne des lignes « +0 % » sans intervalle, et le bilan perd sa ligne `Colinéarité (max VIF)`. À faire : avertir quand un coefficient est inestimable (colinéarité parfaite), en nommant les deux variables, et garder la ligne du bilan (valeur infinie, ou « colinéarité parfaite »).
- **Le max VIF s'écarte de `car::vif()`** sur le même modèle pondéré : 11,2 contre 14,6 (GVIF^(1/(2·Df)) au carré) en ajoutant l'Île-de-France à côté de l'agglomération parisienne, 9,0 contre 7,6 pour un score numérique à côté de ses quartiles. À expliquer dans la doc de `stats`, ou à aligner.
- **Le commentaire de `jamovi/js/jmvtabreg.js:1050-1052`** dit que `"sd"` est le défaut de `multiplier` ; le panneau et R prennent `"2sd"`.


**DONE — documentation jamovi de `tab_vars`** : le module accepte `tab_vars` avec plusieurs `row_vars` (vérifié dans Jamovi par le *maintainer*). Les descriptions de `row_vars` et `tab_vars` dans `jamovi/jmvtab.a.yaml` disaient le contraire ; elles sont corrigées. `R/jmvtab.h.R` et `man/jmvtab.Rd` suivront au prochain `jmvtools::prepare()`.

**DONE — le pourcentage ajusté se définit par la composition** (vignettes seules, aucun code) : `tabxplor-reading-a-regression` et son article français le définissent d'abord comme le pourcentage estimé de la ligne **si ses membres avaient la composition de tout l'échantillon** sur les autres prédicteurs (toutes combinaisons comprises), puis brièvement par la lecture contrefactuelle (« tout le fichier compté comme si tout le monde était… ») ; `tabxplor-reg` et `tabxplor-reg-fr` alignent leur phrase sur `gss`. Mesuré avant d'écrire (HCMST, `car_arrests`) : les deux lectures donnent le même nombre, le modèle moyenné sur la composition propre d'un groupe redonne exactement son pourcentage observé, et une repondération réelle du groupe vers la composition de l'échantillon concorde à un point près sauf là où le groupe manque de certaines combinaisons — d'où la phrase sur l'extrapolation. Sources : Graubard et Korn (1999), Hernán et Robins ch. 13, Afsa (Insee, 2016).

**DONE — le rapport de cotes se dit « x fois plus de chances de … plutôt que … »** (articles français seuls, aucun code) : `tabxplor-reading-a-regression-fr` en fait la forme à employer, « une cote x fois plus forte » restant la forme juste mais peu claire, et réserve « x fois plus souvent » au ratio ; deux ratios dits en « chances » (l.479, et `tabxplor-reg-fr` sur `gss`) passent en « fois plus souvent » ; la cote du turf se lit désormais dans le bon sens (« à 3 contre 1 » : trois chances de perdre), et son exemple retombe sur 2,11 (2,86/6,04). Comme dans les cours de formations_stat (M2S1, séance 1).

**DONE — les issues de l'ajustement renommées en français** (article `tabxplor-reading-a-regression-fr` seul) : « l'écart tient bon » devient « l'écart se confirme », « l'écart se réduit » devient « l'écart se réduit mais tient », comme dans les cours de formations_stat. La vignette anglaise garde *holds* / *shrinks*.


## future 2.1.0 : 2027

Jamovi UX
- si on peut faire comme "figer les volets" sur Excel, faire en sorte que la colonne levels et la ligne  suivent et restent visible quand les on scrolle verticalement ou horizontalement,
- l’UX fusionner et réordonner n’est pas user-friendly, car réordonner supprime les fusions dès qu’on bouge les lignes. Il n’est pas intuitif de comprendre qu’il faut fcocher la case d’une modalité pour fusionner avec celle d’avant. J’ai aussi noté plusieurs cas où le nom donné à une modalité fusionnée disparaissait, quand on ne faisant que décliquer et recliquer une case. Il faudrait que, dès qu’une fusion est faite, des bordures indiquent visuellement le périmètre de la nouvelle catégorie ; que les cases soient alignées verticalement au milieu pour signaler ce qu’on fusionne ; et que la sélection se fasse sur les nouvelles modalités et pas les anciennes, donc que les flèche bougent tout le bloc une ois la fusion faite. De manière plus générale, à repenser complètement pour la lisibilité et la practicité.
- **croiser les variables de ligne** (demande de formations_stat, L3 séance 9, 11 décembre 2026) : une case à cocher qui croise les modalités de plusieurs `row_vars` en une seule variable (diplôme × revenu en quatre groupes, sexe × âge…), au lieu d'un tableau par variable. Dans les petites enquêtes (l'enquête de village de la L3), un sous-tableau tombe vite sous trente personnes par ligne ; regrouper chaque variable en deux postes puis les croiser en une variable à quatre groupes (comme `CAPITAUX` de la séance 8) garde des lignes lisibles et montre ce qu'une variable cache. Aujourd'hui, la classe doit créer la variable dans `Données` › `Calcul`, ou la demander à l'enseignant.
- pouvoir garder les valeurs manquantes **et renommer** la ligne ou la colonne `NA` dans le tableau « Choisir les catégories de référence, fusionner/trier… ». Aujourd'hui `NA` n'y figure pas (ce n'est pas une modalité pour Jamovi), et une case de nom n'existe que pour une fusion de deux modalités ou plus. En attendant, la L3 de `formations_stat` (séance 3) renomme la ligne dans Excel, après l'export.


Infobulle (`tab-tooltip.R`)
- **Le pourcentage cumulé pour une variable `ordered`** (demande de formations_stat, L3 séance 7, 1er décembre 2026) : dans l'infobulle d'une case dont la variable qui porte les 100 % est ordonnée (une ordinale en colonne en `pct = "row"`, une structure en `pct = "col"`), deux lignes de plus, le cumul jusqu'à cette modalité et depuis elle (`cum: ≤ 42% ; ≥ 71%`), pour la case et pour la référence. Rédiger en regroupant les catégories extrêmes, là où l'écart se voit le mieux, se fait aujourd'hui de tête : « au moins un bac+2 : 42 % à Talant contre 28 % en banlieue populaire » dit plus fort que la seule catégorie extrême. Seules des modalités qui partagent le même 100 % s'additionnent : jamais entre lignes d'un tableau en pourcentages en ligne.

Survol d'une case (html) — **à étudier** (demande du maintainer, 5 décembre 2026)
- **Montrer la case de référence au survol d'une case** : la case survolée et sa référence (la ligne ou la colonne `Total`, ou la modalité `ref` que l'écart compare) reçoivent ensemble une marque qui apparaît ou pulse doucement — un soulignement, un contour —, pour que l'étudiant·e voie d'un coup à quoi la case est comparée. Le précédent est ggfacto 0.5.1 (`pulse_on_hover()`, `R/render.R`) : une règle CSS par lien, `:has()`, montre la marque tant que l'élément lié est survolé, une animation lente et peu contrastée, coupée par `prefers-reduced-motion` ; le texte ne pulse jamais, la marque seule. À trancher : la référence de chaque case est connue au rendu (`comp`, `ref`, `pct`), mais une règle par case alourdit une grande table — un attribut `data-ref` par case et un petit script au survol coûteraient moins ; le rendu de jamovi, qui n'est pas un navigateur ordinaire, est à vérifier.

Exports d'une table d'un autre paquet — **à étudier** (relevé par ggfacto 0.5.1, 5 décembre 2026)
- **Ce qu'un export direct montre d'une sous-classe.** `interpret(res) |> tab_md()` (et `tab_xl()`, `tab_html()`) montre les noms de colonnes d'un résumé ggfacto (`Positive_levels`, `eigenvalue`, `Benzecri's modified rate`), là où son `print()` les montre en mots (« Pôle positif », « valeur propre »). Un nom de colonne ne se traduit jamais, pour qu'un script l'indexe dans toutes les langues ; ggfacto ne pose donc ses mots qu'à l'impression (`gda_plain()`), avec son `var_names = "rows"`. Comme `tab_md()` n'est pas générique, ggfacto ne peut pas y mettre de méthode. Deux voies possibles :
  + faire de `tab_md()`, `tab_html()` et `tab_xl()` des génériques S3 (le corps actuel devenant la méthode `.default`) : un paquet enregistre sa méthode, et ggfacto ne le ferait dans son `.onLoad()` que si `tab_md` est générique, pour rester compatible avec la 2.0.1 ;
  + des libellés d'affichage de colonnes et un `var_names` portés par la table (`render_extras`), lus par chaque exportateur, console comprise : plus propre, mais un canal à faire traverser tous les médias, et ggfacto devrait garder `gda_plain()` tant que la 2.0.1 circule.
  Mettre en regard le coût (trois génériques et leur documentation, ou un canal de plus) et ce que cela sert : surtout l'export Excel d'un `interpret()` par un·e étudiant·e, et la lecture d'un tableau par un modèle de langue.
- **Un nom de `col_var` élidé casse l'italique du markdown.** `tx_elide_prefix()` (`R/utils.R`) garde le séparateur en tête du nom raccourci : après « Pôle positif », « Pôle négatif » devient `" négatif"`, espace de tête comprise, et `tab_md()` écrit `* négatif*`, qui n'est pas une italique (mesuré sur `interpret(lang = "fr")` de ggfacto, avant que sa 0.5.1 cache ces en-têtes). Pistes : retirer le séparateur de tête, marquer l'élision (`…négatif`), ou rogner l'intérieur de l'emphase dans le seul markdown. Vérifier que le html et Excel ne changent pas.

Largeur des tableaux html — **à étudier** (relevé par formations_stat, M2S1 séance 4, 6 décembre 2026)
- **Des libellés que le navigateur coupe, pour qu'un tableau remplisse son conteneur quelle que soit sa largeur.** `wrap_rows` coupe les libellés à un nombre de caractères, sur des espaces insécables, et la largeur du tableau avance par paliers : aucun réglage ne remplit une colonne donnée. Mesuré sur un tableau d'`interpret()` (ggfacto) dans un exercice de formations_stat, colonne de 711 px, fenêtre de 1 400 px : `wrap_rows = 20` donne 606 à 641 px (70 à 105 px libres), 21 donne 682 px sans gagner de hauteur, 22 déborde de 17 px, 25 de 62 px. Piste : des espaces sécables dans les colonnes de libellés et une largeur maximale en caractères par colonne (`max-width: <n>ch`, `white-space: normal`), le navigateur coupant au mot ; `wrap_rows` resterait le plafond pour Excel et le markdown. À mesurer sur les tableaux colorés (le `td{white-space:nowrap}` de la phase 8 vaut pour les cases de nombres, pas pour les libellés).

`tab_reg()`
- `ref = c(AGE_5 = -1)`, ou peut-être `ref = c(AGE_5 = "rev")`, pour inverser l’ordre des modalités (typiquement, d’une ordinale ; ou d’une binaire).
- Plusieurs modèles imbriqués en multinomial sortent en seize colonnes, illisibles. Une option de `tab_reg()` pour ne suivre qu'une modalité d'un modèle à l'autre aiderait ; ou une présentation par sous-tableaux verticaux plutôt qu’hozirontaux. À travailler.

#### à corriger, relevé par ggfacto 0.5.1 (5 décembre 2026)

Rien n'est changé dans le code ; mesuré sur la 2.0.1 du CRAN et sur la version de développement.
- **Une variable nommée `k` fausse les pourcentages pondérés, sans erreur.** Dans `leaf_wide_pct()` (`R/tab-leaf.R`), `dt[, (nm) := lapply(seq_len(k), function(j) M2[, j])]` évalue `k` dans la portée de data.table : une colonne `k` de la table masque la variable locale. `tab(mtcars_w, k, gear, wt = w, pct = "row")` imprime 62 % dans les trois colonnes au lieu de 62 / 25 / 12 %, avec un seul avertissement « first element used of 'length.out' argument ». Une colonne `M2` ferait de même. Correctif : sortir le calcul de la portée de data.table (`data.table::set()` en boucle, ou `..k`), puis chercher les autres `dt[...]` qui lisent une variable locale. Ajouter un test sur une variable nommée `k`. ggfacto contourne le bug : `clust_tab()` tabule ses classes sous un nom interne.

#### à corriger, relevé par formations_stat (M2S1, séance 1)

Rien n'est changé dans le code ; chaque point est mesuré sur tabxplor 2.0.1.
- **Deux orthographes de `ref`** : `tab(ref = "2-Pas en ligne")` ne désigne rien (un avertissement, et tous les intervalles disparaissent), parce que `tab()` compare `ref` aux libellés nettoyés ; `tab_reg(ref = c(VAR = "Pas en ligne"))` s'arrête, parce qu'il exige le libellé préfixé. Accepter les deux formes dans les deux fonctions. Mesuré aussi (M1S1, séance 3) : ce que `tab()` compare dépend de `tabxplor.cleannames` — `"1-Homme"` marche sous `FALSE` et ne désigne rien sous `TRUE`, l'option des blocs de démarrage du cours ; un rang (`ref = c(SEXE = 1, AGE_4 = 4)`), même dans un vecteur mixte avec `"tot"`, marche partout. En attendant, le M1S1 enseigne `ref` au rang.
- **La légende d'une liste de modèles** : « Régression logistiques (comparaison de modèles) », l'accord.
- **Le pied d'une régression pondérée** dit « les intervalles de confiance et les tests utilisent l'effectif non pondéré », alors que l'intervalle de `Obs_RD` est exactement celui de `tab(ci_method = c(diff = "wald"), design_effect = TRUE)`, qui tient compte de la pondération.
- **Un nom de variable long est coupé après ses `_`** dans la colonne `var` d'une régression (`RENC_<br>EN_<br>LIGNE`), même sous `tab_html(wrap_rows = Inf)`.
- **Les pourcentages ajustés** s'affichent d'office sous un modèle seul, et seulement avec `display = "est_base"` sous une liste de modèles : à rendre cohérent, ou à dire dans l'aide.
- **Le titre automatique** se retire par `caption = ""` (ou `tab.cap: ""` dans knitr) : à documenter.
- **La vignette `tabxplor-reading-a-regression-fr.Rmd`** :
  + l.437 : ÷1,16 est le ratio de la remise en liberté ; celui de la garde à vue est ×1,82 ;
  + l.436 : « 3 points à 95 % » alors que le tableau s'arrête à 90 → 95 % (+5 points) ;
  + l.557 : l'âge sur le cinéma (« −16,8 → −17,1 ») ne se reproduit pas (−28,8 → −29,3 par deux écarts-types) ;
  + l.740 : « +1,9* », alors que la case n'a pas d'étoile.

#### à corriger, relevé par formations_stat (M2S1, séance 3)

Rien n'est changé dans le code ; mesuré sur tabxplor 2.0.1, sur un multinomial non pondéré (vote de 2022 en trois et quatre postes).
- **La bulle d'une case de régression est en anglais** (`diff: [..]%, p = … ; ratio: … / obs: … ; gap: … ; obs.%: …`), sous une légende en français : la séance en fait lire `obs` et `obs.%` en disant qu'ils sont en anglais. La traduire comme la légende (`tabxplor.lang`).
- **L'intervalle de `gap` est coupé à zéro** dans certaines cases (`gap: +2.2% [+0.0;+6.6]%, p = 32.8%`) : il se lit comme une borne de significativité alors que la p-valeur est grande.
- **La case `Proportionnalité (Brant)` d'un ordinal est colorée** (`.m4` pour une p-valeur de 12,3 %, l'hypothèse non rejetée) : une couleur de sous-représentation sur une ligne du bilan, que la classe lit comme un écart ; la séance dit de ne pas la lire.
- **`get_reg(col = "observe", quoi = "niveau")`** (`formations_stat`, `R/setup.R`) s'arrête au défaut d'un multinomial, alors que la bulle porte `obs.%` : la séance lit le niveau observé sur le même modèle en `empirical = "column"`. À lire dans la bulle, côté `formations_stat`.
- **`display = "est_obs"` dans Jamovi**, pour la rentrée 2027 (décision du maintainer). Le préréglage existe dans R (`DISPLAY_PRESETS`, `R/tab-display.R`) et marche sur un multinomial : chaque case porte `(écart observé) écart ajusté`, la bonne façon de lire un grand multinomial sans passer par la bulle ni par `color = "adjustment"`. Mais la liste `display` de `jmvtabreg.a.yaml` ne le propose pas, et le contrat du M2S1 veut que tout geste de séance se fasse aussi dans Jamovi : l'ajouter à la liste (et à `fr.po`), puis vérifier que la case cochée `empirical` ne place pas l'observé une seconde fois dans la bulle. La séance 3 du M2S1 enseigne `color = "adjustment"` en attendant, avec un commentaire qui dit de passer à `est_obs`.

#### à corriger, relevé par formations_stat (L3, examen blanc)

Rien n'est changé dans le code ; mesuré sur la version de développement (6 octobre 2026), sur un tableau mixte `pct = "row"`, `color = "auto"`, `display = "base"`, dont une colonne est une moyenne pondérée (`REVENU_MENSUEL_2022`, `R/bases/rp_village.R` de `formations_stat`).
- **L'infobulle d'une case de moyenne dit « ratio : ×1 » dans toutes les cases** (`sd: 0 ; diff: +293 ; ratio: ×1 ; std diff: +1.28sd ; n: 1`), alors que le ratio de moyennes qui la colore vaut ×1,20 (1 757 contre 1 464) : il est arrondi à l'entier. L'écrire avec deux décimales, comme le ratio d'une case de pourcentage (`ratio: ×1.39`).

#### à corriger, relevé par formations_stat (L3, séance 9)

Rien n'est changé dans le code ; mesuré sur la version de développement (16 décembre 2026), sur un tableau à neuf `row_vars` portant chacune un attribut `label`, rendu par `tab_html(var_names = "rows")` sous `options(tabxplor.var_labels = TRUE)`.
- **Le nom d'un bloc pivote d'après le nom de la variable, puis s'affiche par son étiquette.** `tab_vname_plan()` (`R/tab-export-prep.R`) décide sur les noms bruts (`LIEU`, `CSP`) ; `var_label_display()` ne les remplace qu'ensuite. Un nom de quatre caractères ou moins (`TX_VNAME_MIN`) n'est pas pivoté, la colonne reste étroite, et l'étiquette plus longue s'y casse (« Prof / ess / ion », « Lieu / de / vie ») ; appelée sur les étiquettes, la même fonction les pivote toutes. Correctif : faire le remplacement avant la décision, comme le commentaire de la l. 434 le dit déjà (« before wrap »). Ajouter un test : un nom court, une étiquette longue. `formations_stat` contourne le défaut par des noms plus longs (`LIEU_DE_VIE`, `PROFESSION`, `R/bases/l3s1_09.R`).

#### v2.0.2 — Phase 4 — le bilan d'une régression pondérée hors du logit, et quatre défauts relevés par formations_stat (M2S1, séance 2) (TODO)

Décision du maintainer : à corriger dans une version future ; les étudiant·es gardent la version CRAN, et la séance contourne (`stats = "n"` sur son seul tableau Poisson). Rien n'est changé dans le code ; chaque point est mesuré sur tabxplor 2.0.1.
- **Le bilan par défaut d'un modèle pondéré** (`reg_footer_stats()`, branche `weighted` : `n`, `wald_null`, `nagelkerke_r2`, `aic`, quelle que soit la famille) : un **Poisson** pondéré affiche un « R2 de Nagelkerke » absurde (0,963 pour un nombre de livres lus, 0,711 pour des séances de cinéma, Pratiques culturelles 2018) ; un **linéaire** pondéré n'affiche aucun R². Donner à chaque famille son bilan pondéré : pas de Nagelkerke hors du logit, un R² (pondéré) pour le linéaire.
- **La légende d'un Poisson** porte « intervalle de robust correspondant » : un mot manque.
- **`stats = "linearity"` remplace tout le bilan** au lieu de s'y ajouter, contrairement à l'aide ; `stats = c("n", "linearity")` fonctionne.
- **L'aide de `shape`** décrit encore une courbe dans la case `n` ; elle est désormais un petit tableau sous le modèle.

#### des effets marginaux sur un multinomial pondéré ? (question ouverte)

**Le besoin.** Un multinomial pondéré (`svy_vglm()`) ne se lit aujourd'hui que sur ses coefficients : `measure = "difference"` s'arrête (« can only be read on its coefficients », `reg-resolve.R`). Or les enquêtes par panel (ELIPSS, tout le corpus électoral de `formations_stat`) ne se lisent pas sans leur poids, et le M2S1 enseigne le multinomial en points. En attendant, la séance 3 du M2S1 fait le vote de 2022 non pondéré, et le dit.

**La question, avant tout code** : peut-on le faire *solidement* ? Les proportions ajustées sont une moyenne pondérée des probabilités prédites par `svy_vglm()`, ce qui est simple. La difficulté est l'intervalle : méthode delta sur `fit$var` (la matrice de variance du plan), ou poids répliqués. Il faut vérifier que l'une des deux voies redonne, sur un cas binomial où les deux chemins existent, l'intervalle de l'effet marginal pondéré que `tab_reg()` calcule déjà. Si aucune ne tient, le refus reste, et son message dit pourquoi.



#### l'intervalle de confiance du V de Cramér, par défaut ?

**Le besoin.** Un Chi2 non significatif sur un grand échantillon est un résultat — « le lien est
faible ou nul » —, et sur un petit échantillon une ignorance. À `pvalue` égale (75 %), 3 400
personnes bornent le V à 0,04, 300 personnes seulement à 0,13. Aujourd'hui, rien dans le tableau ne
distingue les deux cas : la ligne de test affiche `V = 0.01` sans sa précision. L'intervalle du V
les sépare d'un coup d'œil, et il dit aussi, quand le test passe, si le lien peut être négligeable.
C'est la pratique que l'APA recommande (une taille d'effet et son intervalle). Demande de
`formations_stat` (M1S1, lecture du Chi2 selon les effectifs).

**Le rendu visé.** Sur la ligne de taille d'effet, `0.03 [0.01-0.07]` : l'intervalle est un
**jeton secondaire** du V, jamais un nombre primaire. `get_num()` et la cellule Excel numérique
gardent le V seul. L'export Excel porte le texte composite, en cellule texte, comme les autres
composites. Le calcul est **par défaut** dès que `test = TRUE` (le V l'est déjà).

**La méthode, sans dépendance nouvelle.** L'inversion du Chi2 non central (méthode du *pivot* ou
du paramètre de non-centralité, NCP) :
- chercher `lambda_lo` et `lambda_hi` tels que `pchisq(stat, df, ncp = lambda)` vaille
  `1 - alpha/2` et `alpha/2` (`stats::uniroot`, base R) ;
- convertir : `V = sqrt(lambda / (n * kdim))` ;
- borner à `[0, 1]` ; quand `pchisq(stat, df, ncp = 0) < 1 - alpha/2`, la borne basse vaut 0.

Tout ce qu'il faut est déjà calculé dans `R/tab-agg.R`, au même endroit que le V : `df_`, `n_`,
`kdim`, et le Chi2 **non corrigé**, `sum(contrib_unc)`. C'est lui qu'il faut inverser, pas le
`statistic` corrigé de Yates, sans quoi l'intervalle ne contiendrait pas le V qu'il accompagne.

**Crédits.** Trois paquets implémentent cette méthode : `effectsize` (`cramers_v()`,
`chisq_to_cramers_v()` ; Ben-Shachar, Lüdecke & Makowski), `confintr` (`ci_cramersv()` ; Mayer) et
`statpsych` (`ci.cramer()` ; Bonett). Avant de reprendre une ligne de code, **vérifier leurs
licences et leurs auteurs sur CRAN** (aucun des trois n'est installé ici) : elles doivent être
compatibles avec celle de tabxplor, GPL (>= 3). Si leur code est repris, le dire dans l'en-tête du fichier R et
dans `@references` de la page d'aide (plus `inst/COPYRIGHTS` si des lignes sont recopiées telles
quelles). Citer aussi la méthode : Steiger & Fouladi 1997 ; Smithson 2003, *Confidence Intervals*.

**Questions à trancher avant l'analyse complète.**
- **Bilatéral ou unilatéral.** `effectsize` rend par défaut un intervalle **unilatéral**
  `[x ; 1]` (`alternative = "greater"`), cohérent avec un Chi2 qui ne teste que « plus de lien ».
  Pour la lecture « le lien est au plus… », c'est la borne **haute** qui sert : un bilatéral à 95 %,
  ou un unilatéral « `less` ». Proposition : bilatéral à `conf_level` (le même que les intervalles
  des cases), à confirmer.
- **Quel `n`.** Le tableau pondéré : l'intervalle doit se calculer sur l'effectif **réellement
  interrogé** (règle déjà suivie par les tests), à vérifier dans `R/tab-agg.R` (`o` pondéré ou non).
  Le chemin plan de sondage (`R/survey-design.R`, Chi2 de Rao-Scott) : inverser la statistique
  corrigée, ou ne rien afficher. À décider.
- **eta² (tableaux de moyennes).** Même méthode, sur le F non central (`pf(..., ncp)`). Dans cette
  phase, ou plus tard ?
- **Le nom du jeton et la syntaxe.** Un jeton d'affichage de la ligne de test, dans la table des
  faits de `R/tab-test-display.R`, ou une option (`tabxplor.test_es_ci = TRUE`) ? Et comment
  l'éteindre.
- **La forme `[0.01-0.07]`**, ou `[0.01 ; 0.07]` comme les intervalles des cases : un seul format
  d'intervalle dans tout le tableau.
- **Jamovi** : afficher l'intervalle dans la ligne de test, dans les deux langues.
- **La légende** : une ligne qui dit ce que l'intervalle veut dire, une fois par tableau, ou rien
  (la forme `[a-b]` est déjà lue ailleurs).
- **Le w de Cohen, en option (à décider plus tard)** : `w = sqrt(chi2 / n) = V × sqrt(kdim)`, avec
  son intervalle par la même inversion du NCP (`w = sqrt(lambda / n)`). Ses repères (0,10 / 0,30 /
  0,50) ne dépendent pas de la taille du tableau, alors que ceux du V baissent avec
  `sqrt(min(r, c) - 1)` : c'est ce qui pourrait le rendre plus lisible pour comparer des tableaux de
  formes différentes. Il reste à trancher s'il remplace le V, s'il s'y ajoute par un argument
  (`effect_size = "cramer_v" | "cohen_w"`), et comment Jamovi l'offre.

**Tests à prévoir.** Égalité avec `effectsize::cramers_v(..., alternative = "two.sided")` et
`confintr::ci_cramersv()` à 1e-6 près, sur quelques tableaux (2×2, 4×3, un tableau où la borne
basse vaut 0) : en `dev/tests/`, puisque ces paquets ne sont pas des dépendances. Dans la suite
livrée : le V toujours dans son intervalle, la borne basse à 0 quand `p > alpha`, et la cellule
Excel en texte. Les tests golden et de parité d'export bougeront : les accepter consciemment.

#### an argument to have a `levels="first"`-like behaviour for binary row variables ?

Avec des batteries de réponses binaires en variables thématiques, il faudrait une sorte de Burt table de variables binaires qui montre les pratiques qui sont corrélées ensemble, de manière exploratoire. C’est possible dans R (`vir |> tab(all_of(starts_with("VS")), all_of(starts_with("VS")), pct = "row", color = "auto", levels = "first", na = "drop") |> filter(!levels %in% c("Non", "Total"))`), mais pas dans jamovi, du fait du sélecteur de variables : réfléchir à cette question. Une manière de passer `levels = "first_cols_rows"`, qui supprime également les lignes totales quand il n’y a plus qu’une ligne par variable de ligne ? Un autre alias ? Quelque chose de plus *user-friendly*, quoi ?.
La difficulté est la lisibilité : ce sont des pourcentages en ligne (ou en colonne), et seule la pillar abbreviation l’indique.


## The last step of every implementation: update the documentation

**You should always start updating docs and writing the "DONE" summary while the final test suite runs**, since it’s now quite long (if a fix follows a failure, correct the affected docs once it passes).
- Keep everything **present-tense and concise**. Never clutter the docs with dev history (the ONLY place dev history is allowed is the "DONE" summary).
- Always respect the **documentation ecosystem** hierarchy (top of this file).
- Edit the files yourself (never hand the maintainer lines to paste).
- If you use a plan, do a real **documentation planning work** : define what goes where, avoid duplication, state what level of details and what focus the lines written in each document should have.

1. **File-header + inline comments** of every module you touched — make them state the CURRENT design, caveats and "why", never how it got there; add or adjust `# DESIGN:` / `# WARNING:` tags next to changed logic. *Cut, don't accrete.*
2. **Phase "DONE" summary** — under its own `#### v2.<x.x> — Phase <x> — <title>` header in the roadmap. This is the ONE place dev-history detail belongs (what changed, why, measurements). CLAUDE.md is the ONLY place it goes; the maintainer moves finished phases to `dev/tabxplor_roadmap_DONE_PHASES.md` once the roadmap gets cluttered.
3. (**Repository Map** in this file — refresh a file's role line only if you added, removed or repurposed a file; keep it absolutely and utterly brief, *never* add clutter here, *cut, don’t accrete*; otherwise skip.)
4. (**`NEWS.md`** — user-facing / CRAN-facing only, new or changed functions/arguments, deprecations, important user-facing fixes; radically minimalistic, usually skipped.)
5. (**`README.Rmd`** — only before a CRAN release.)
