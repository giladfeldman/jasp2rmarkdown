# R/rmd_generator.R \u2014 Generate RMarkdown content from JASP files
# Uses jmv + BayesFactor + standard R packages (NOT JASP internal packages)

# === s2r table-rendering helpers (Part 2: real HTML tables, no mojibake) =====
# Defined here and injected verbatim into each generated .Rmd via deparse() in
# .s2r_helpers_chunk(), so the rendered document is self-contained (no package
# dependency at knit time) and works whether this file is sourced or installed.
# Canonical reference: stat2rmarkdown::render_jmv_tables. Keep the four
# converter copies (spss/stata/jamovi/jasp) in sync.

.s2r_table_to_html <- function(s) {
  if (is.null(s) || !nzchar(s)) return(NULL)
  lines <- strsplit(s, "\n", fixed = TRUE)[[1]]
  is_sep <- function(l) nchar(gsub("[[:space:]\u2500-\u257f]", "", l, perl = TRUE)) == 0L
  content <- lines[!vapply(lines, is_sep, logical(1))]
  content <- content[nchar(trimws(content)) > 0]
  if (length(content) < 2L) return(NULL)
  title <- trimws(content[[1]])
  header_line <- content[[2]]
  row_lines <- if (length(content) >= 3L) content[3:length(content)] else character(0)
  split_cols <- function(l) {
    parts <- strsplit(sub("^\\s+", "", l), "\\s{2,}", perl = TRUE)[[1]]
    parts[nchar(parts) > 0]
  }
  header <- split_cols(header_line)
  rows <- lapply(row_lines, split_cols)
  ncol_max <- max(c(length(header), vapply(rows, length, integer(1))), 0L)
  if (ncol_max < 1L) return(NULL)
  if (length(header) < ncol_max) header <- c(rep("", ncol_max - length(header)), header)
  esc <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
  }
  th <- paste0("<th>", esc(header), "</th>", collapse = "")
  body <- vapply(rows, function(r) {
    r <- c(r, rep("", ncol_max - length(r)))
    paste0("<tr>", paste0("<td>", esc(r), "</td>", collapse = ""), "</tr>")
  }, character(1))
  cap <- if (nzchar(title)) paste0("<caption>", esc(title), "</caption>") else ""
  paste0("<table class=\"s2r-table\">", cap, "<thead><tr>", th,
         "</tr></thead><tbody>", paste(body, collapse = ""), "</tbody></table>")
}

s2r_render_tables <- function(x, heading_level = 4, .depth = 0L, skip = character(0)) {
  if (.depth > 8L) return(invisible())
  # s2r_rm_extra wraps a jmv anovaRM result plus JASP-only tables (an augmented
  # sphericity table and/or simple main effects) that jmv::anovaRM cannot produce.
  # Render the jmv result first (skipping jmv's own 5-column sphericity table so it
  # is not duplicated by the augmented one), then the extras.
  if (inherits(x, "s2r_rm_extra")) {
    s2r_render_tables(x$res, heading_level, .depth,
                      skip = if (isTRUE(x$replace_spher)) "Tests of Sphericity" else character(0))
    if (!is.null(x$rm_levels)) .s2r_rm_sphericity(x$res, x$rm_levels, x$n_subj)
    if (!is.null(x$simple)) {
      .s2r_rm_simple_effects(x$simple$data, x$simple$groups,
                             x$simple$effect_name, x$simple$moderator_name)
    }
    return(invisible())
  }
  if (inherits(x, "Table")) {
    # jmv includes structural tables (Levene's, Shapiro-Wilk, itemReliability,
    # etc.) in the results object even when the corresponding option was not
    # requested; it flags them `visible = FALSE` and its own UI hides them.
    # Rendering them anyway emits shells full of "." placeholder cells that
    # have no counterpart in the source app's output. Honour `$visible`: skip a
    # table only when it is *definitively* not visible (never on NA/error, to
    # stay conservative for Table-likes without the property).
    vis <- tryCatch(x$visible, error = function(e) NULL)
    if (is.logical(vis) && length(vis) == 1L && !is.na(vis) && !isTRUE(vis)) {
      return(invisible())
    }
    s <- tryCatch(x$asString(), error = function(e) NULL)
    # Skip a table whose title matches a requested skip token (e.g. jmv's raw
    # sphericity table, replaced by the augmented JASP-style one).
    if (length(skip) && !is.null(s) &&
        any(vapply(skip, function(k) grepl(k, s, fixed = TRUE), logical(1)))) {
      return(invisible())
    }
    h <- .s2r_table_to_html(s)
    if (is.null(h)) {
      if (!is.null(s) && nzchar(s)) cat("\n\n```\n", s, "\n```\n\n", sep = "")
      return(invisible())
    }
    cat("\n\n", h, "\n\n", sep = "")
    return(invisible())
  }
  if (inherits(x, "Group") || inherits(x, "Array")) {
    nms <- tryCatch(names(x), error = function(e) NULL)
    if (!is.null(nms)) for (nm in nms) {
      child <- tryCatch(x[[nm]], error = function(e) NULL)
      if (!is.null(child)) s2r_render_tables(child, heading_level, .depth + 1L, skip = skip)
    }
    return(invisible())
  }
  if (is.data.frame(x)) {
    cat("\n\n", knitr::kable(x, format = "html", escape = FALSE,
        table.attr = "class=\"s2r-table\""), "\n\n", sep = "")
  }
  invisible()
}

# Augmented "Test of Sphericity" table. jmv's spherTable reports only Mauchly's W,
# p, Greenhouse-Geisser \u03b5 and Huynh-Feldt \u03b5; JASP additionally shows the Mauchly
# Approx. Chi-Square, its df, and the Lower-Bound \u03b5. These are exact functions of
# W and the contrast dimension p (= product over the effect's factors of
# levels-1), so they are computed here with base R (no extra package):
#   Mauchly \u03c7\u00b2 = -(n - 1 - (2p\u00b2 + p + 2)/(6p)) \u00b7 ln(W);  df = p(p+1)/2 - 1;
#   Lower-Bound \u03b5 = 1/p.  n = number of complete subjects.
.s2r_rm_sphericity <- function(res, rm_levels, n_subj) {
  sp <- tryCatch(res$assump$spherTable$asDF, error = function(e) NULL)
  if (is.null(sp) || nrow(sp) == 0L) return(invisible())
  if (is.null(n_subj) || !is.finite(n_subj)) n_subj <- NA_real_
  fmt  <- function(x, d = 3) formatC(round(x, d), format = "f", digits = d)
  fmtp <- function(p) ifelse(is.na(p), "",
            ifelse(p < .001, "< .001",
                   sub("^0", "", formatC(round(p, 3), format = "f", digits = 3))))
  rows <- lapply(seq_len(nrow(sp)), function(i) {
    nm <- sp$name[i]; W <- sp$mauch[i]
    comps <- trimws(strsplit(gsub('[\\["\\]]', "", nm), ":|,")[[1]])
    comps <- comps[nzchar(comps)]
    p <- if (all(comps %in% names(rm_levels))) prod(rm_levels[comps] - 1) else NA_real_
    # An effect with contrast dimension p < 2 (e.g. a 2-level within factor) has
    # only one df of freedom, so sphericity is trivially met and JASP OMITS the
    # row entirely. Skip it here to match (jmv still returns a W = 1 stub row).
    if (!is.finite(p) || p < 2) return(NULL)
    mauch_df <- p * (p + 1) / 2 - 1
    chi2 <- if (is.finite(n_subj) && is.finite(W) && W > 0)
              -(n_subj - 1 - (2 * p^2 + p + 2) / (6 * p)) * log(W) else NA_real_
    c(Effect = gsub(",", " \u2715 ", gsub('[\\["\\]]', "", nm)),
      `Mauchly's W`          = fmt(W),
      `Approx. Chi-Square`    = if (is.finite(chi2)) fmt(chi2) else "",
      df                      = as.character(mauch_df),
      `p-value`               = fmtp(sp$p[i]),
      # Quoted (not backtick-quoted) so the epsilon can be a \u escape: R does
      # NOT allow \uXXXX inside backticks, and a literal non-ASCII byte here
      # fails R CMD check's portability rule. The rendered header is identical.
      "Greenhouse-Geisser \u03b5" = fmt(sp$gg[i]),
      "Huynh-Feldt \u03b5"        = fmt(sp$hf[i]),
      "Lower Bound \u03b5"        = fmt(1 / p))
  })
  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0L) return(invisible())    # all 2-level -> no table (as JASP)
  df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE, check.names = FALSE)
  cat("\n\n", knitr::kable(df, format = "html", escape = FALSE, row.names = FALSE,
      caption = "Test of Sphericity", table.attr = "class=\"s2r-table\""), "\n\n", sep = "")
  invisible(df)
}

# Simple Main Effects: the effect factor tested within each level of the
# moderator. jmv::anovaRM has no simple-effects feature, so each cell is a
# separate one-way repeated-measures ANOVA (separate error term per moderator
# level, matching JASP's default simpleMainEffectErrorTermPooled = FALSE),
# computed from the cell columns with base R. `groups` is a named list mapping
# each moderator level to the effect's measure columns (in effect-level order).
.s2r_rm_simple_effects <- function(data, groups, effect_name = "Effect",
                                   moderator_name = "Moderator") {
  if (is.null(groups) || length(groups) == 0L) return(invisible())
  fmt  <- function(x, d = 3) formatC(round(x, d), format = "f", digits = d)
  fmtp <- function(p) ifelse(p < .001, "< .001",
                             sub("^0", "", formatC(round(p, 3), format = "f", digits = 3)))
  out <- list()
  for (lvl in names(groups)) {
    cols <- groups[[lvl]]; cols <- cols[cols %in% names(data)]
    if (length(cols) < 2L) next
    mat <- as.matrix(data[, cols, drop = FALSE])
    mat <- mat[stats::complete.cases(mat), , drop = FALSE]
    n <- nrow(mat); k <- ncol(mat)
    if (n < 2L || k < 2L) next
    grand <- mean(mat)
    SS_cond <- n * sum((colMeans(mat) - grand)^2)
    SS_subj <- k * sum((rowMeans(mat) - grand)^2)
    SS_err  <- sum((mat - grand)^2) - SS_cond - SS_subj
    df_cond <- k - 1; df_err <- (k - 1) * (n - 1)
    if (df_err <= 0 || SS_err <= 0) next
    MS_cond <- SS_cond / df_cond; MS_err <- SS_err / df_err
    Fval <- MS_cond / MS_err
    out[[length(out) + 1]] <- c(
      Level = lvl, `Sum of Squares` = fmt(SS_cond), df = as.character(df_cond),
      `Mean Square` = fmt(MS_cond), F = fmt(Fval),
      p = fmtp(stats::pf(Fval, df_cond, df_err, lower.tail = FALSE)))
  }
  if (length(out) == 0L) return(invisible())
  df <- as.data.frame(do.call(rbind, out), stringsAsFactors = FALSE, check.names = FALSE)
  names(df)[1] <- paste0("Level of ", moderator_name)
  cat("\n\n", knitr::kable(df, format = "html", escape = FALSE, row.names = FALSE,
      caption = paste0("Simple Main Effects - ", effect_name),
      table.attr = "class=\"s2r-table\""), "\n\n", sep = "")
  invisible(df)
}

s2r_render_model <- function(model) {
  if (requireNamespace("modelsummary", quietly = TRUE)) {
    out <- tryCatch(as.character(modelsummary::msummary(model, output = "html")),
                    error = function(e) NULL)
    if (!is.null(out)) { cat("\n\n", out, "\n\n", sep = ""); return(invisible()) }
  }
  if (requireNamespace("broom", quietly = TRUE)) {
    td <- tryCatch(broom::tidy(model), error = function(e) NULL)
    if (!is.null(td) && nrow(td) > 0L) {
      cat("\n\n", knitr::kable(td, format = "html", escape = FALSE,
          table.attr = "class=\"s2r-table\""), "\n\n", sep = "")
      return(invisible())
    }
  }
  print(summary(model)); invisible()
}

# Emit an object's console print() output inside a fenced code block. Used for
# metafor/lavaan/lm summaries whose raw text (e.g. a bare "---" Signif-codes
# separator, or "Q(df=12) = ...") would otherwise be mis-parsed by pandoc as a
# YAML metadata block when written into a results='asis' chunk \u2014 the cause of
# the "pandoc error 64 / PandocParseError" crash on meta-analysis items. The
# fence neutralizes ALL markdown-significant content (---, #, *, <) at once.
s2r_console <- function(x) {
  out <- tryCatch(paste(utils::capture.output(print(x)), collapse = "\n"),
                  error = function(e) paste("(print failed:", conditionMessage(e), ")"))
  cat("\n\n```\n", out, "\n```\n\n", sep = "")
  invisible(x)
}

.s2r_helpers_chunk <- function() {
  defs <- vapply(
    c(".s2r_table_to_html", "s2r_render_tables", "s2r_render_model", "s2r_console",
      ".s2r_rm_sphericity", ".s2r_rm_simple_effects"),
    function(nm) paste0(nm, " <- ", paste(deparse(get(nm)), collapse = "\n")),
    character(1)
  )
  paste0("```{r s2r-helpers, include=FALSE}\n",
         paste(defs, collapse = "\n"), "\n```\n")
}

# Raw inline CSS for readable fonts + styled .s2r-table tables. Returned as one
# string (embedded raw HTML; self_contained keeps it inline).
.s2r_style_block <- function() {
  paste0(
    "<style>\n",
    "body, .main-container { font-family: -apple-system, BlinkMacSystemFont, ",
    "'Segoe UI', Roboto, Helvetica, Arial, sans-serif; font-size: 15px; ",
    "line-height: 1.6; color: #1f2933; }\n",
    ".main-container { max-width: 960px; }\n",
    "h1,h2,h3,h4 { font-weight: 600; line-height: 1.25; margin-top: 1.6em; }\n",
    "h1 { font-size: 1.7em; } h2 { font-size: 1.4em; } h3 { font-size: 1.18em; } ",
    "h4 { font-size: 1.02em; color: #3e4c59; }\n",
    "table.s2r-table { border-collapse: collapse; margin: 0.6em 0 1.4em; ",
    "font-size: 0.92em; width: auto; }\n",
    "table.s2r-table caption { caption-side: top; text-align: left; ",
    "font-weight: 600; padding: 4px 0; color: #243b53; }\n",
    "table.s2r-table th, table.s2r-table td { padding: 6px 12px; ",
    "border: 1px solid #e4e7eb; text-align: right; }\n",
    "table.s2r-table th { background: #f5f7fa; font-weight: 600; text-align: left; }\n",
    "table.s2r-table td:first-child, table.s2r-table th:first-child { text-align: left; }\n",
    "table.s2r-table tbody tr:nth-child(even) { background: #fafbfc; }\n",
    "pre { white-space: pre-wrap; word-break: break-word; font-size: 0.85em; ",
    "background: #f5f7fa; border-radius: 6px; padding: 12px; }\n",
    "</style>\n"
  )
}

#' Generate RMarkdown content from a JASP file
#'
#' Parses a .jasp file, extracts data and analysis configurations,
#' maps analyses to jmv/BayesFactor/standard R code, and generates
#' a formatted R Markdown document that can be knitted to HTML.
#'
#' @param jasp_path Path to the .jasp file
#' @return Character vector of RMarkdown lines
#' @export
generate_rmd <- function(jasp_path) {
  # 1. Parse
  temp_dir <- extract_jasp(jasp_path)
  analyses <- read_analyses(temp_dir)
  data <- read_jasp_data(temp_dir)

  if (!is.null(analyses$error)) {
    warning("Could not parse analyses: ", analyses$error)
    analyses <- list()
  }

  # Detect which package categories are needed
  analysis_names <- vapply(analyses, function(a) a$name %||% "", character(1))
  needs_bf <- any(grepl("Bayesian|Bain", analysis_names))
  needs_metafor <- any(grepl("Meta|Funnel|PetPeese|Selection|EffectSize", analysis_names))
  needs_lavaan <- any(grepl("SEM|LatentGrowth", analysis_names))
  needs_lme4 <- any(grepl("MixedModel", analysis_names))
  needs_psych <- any(grepl("intraclass|reliabilityBayesian|standardError", analysis_names))

  # 2. Header
  rmd <- c(
    "---",
    paste0('title: "JASP to R Conversion: ', basename(jasp_path), '"'),
    'author: "Generated by jasp2rmarkdown (jmv-based)"',
    'date: "`r format(Sys.Date(), \'%B %d, %Y\')`"',
    "output:",
    "  html_document:",
    "    theme: lumen",
    "    highlight: tango",
    "    toc: true",
    "    toc_depth: 4",
    "    toc_float:",
    "      collapsed: true",
    "      smooth_scroll: true",
    "    code_folding: hide",
    "    self_contained: true",
    "    df_print: paged",
    "---",
    "",
    .s2r_style_block(),
    "```{r setup, include=FALSE}",
    "knitr::opts_chunk$set(",
    "  echo = TRUE,",
    "  message = FALSE,",
    "  warning = FALSE,",
    "  error = TRUE,",
    "  fig.width = 10,",
    "  fig.height = 7",
    ")",
    "",
    "suppressWarnings(library(jmv))",
    if (needs_bf) "library(BayesFactor)" else NULL,
    if (needs_metafor) 'if (requireNamespace("metafor", quietly=TRUE)) library(metafor)' else NULL,
    if (needs_lavaan) 'if (requireNamespace("lavaan", quietly=TRUE)) library(lavaan)' else NULL,
    if (needs_lme4) 'if (requireNamespace("lme4", quietly=TRUE)) library(lme4)' else NULL,
    if (needs_psych) 'if (requireNamespace("psych", quietly=TRUE)) library(psych)' else NULL,
    "",
    "options(jmv.progress = FALSE)",
    "",
    "# R-0010: downgrade known jmv/R compatibility errors to info notes so a single",
    "# incompatible analysis doesn't make the whole report look broken. Unknown",
    "# errors still surface. Ported from JAMOVItoRmarkdown.",
    "knitr::knit_hooks$set(error = function(x, options) {",
    "  known_patterns <- c(",
    "    \"attr\\\\(data, attributeName\\\\)\", \"var\\\\(x\\\\) on a factor\",",
    "    \"not present in the dataset\", \"does not exist in the data\", \"is not valid\",",
    "    \"which are not present\", \"loadNamespace\", \"there is no package called\"",
    "  )",
    "  is_known <- any(vapply(known_patterns, function(p) grepl(p, x, ignore.case = TRUE), logical(1)))",
    "  if (is_known) {",
    "    clean <- trimws(gsub(\"##\\\\s*\", \"\", x))",
    "    paste0(\"\\n<div class=\\\"alert alert-info\\\"><strong>Note:</strong> \", clean, \"</div>\\n\")",
    "  } else {",
    "    paste0(\"\\n<pre><code>\", x, \"</code></pre>\\n\")",
    "  }",
    "})",
    "```",
    "",
    .s2r_helpers_chunk(),
    ""
  )
  # Remove NULLs from conditional library lines
  rmd <- rmd[!sapply(rmd, is.null)]

  # 3. Data Overview
  rmd <- c(rmd,
    "## Data Overview",
    "",
    "```{r load-data}",
    "# Load dataset",
    'data <- read.csv("data.csv", stringsAsFactors = TRUE, check.names = FALSE)',
    "",
    'cat("**Variables:**", ncol(data), "\\n\\n")',
    'cat("**Observations:**", nrow(data), "\\n\\n")',
    "",
    "# Convert columns for jmv compatibility",
    "# JASP SQLite extraction often stores numeric data as factors",
    "for (col in names(data)) {",
    "  if (is.logical(data[[col]])) {",
    "    data[[col]] <- as.numeric(data[[col]])",
    "  } else if (is.factor(data[[col]]) || is.character(data[[col]])) {",
    "    # Try to convert to numeric; keep as factor if it fails",
    "    num_vals <- suppressWarnings(as.numeric(as.character(data[[col]])))",
    "    if (sum(!is.na(num_vals)) > sum(!is.na(data[[col]])) * 0.5) {",
    "      data[[col]] <- num_vals",
    "    } else if (is.character(data[[col]])) {",
    "      data[[col]] <- as.factor(data[[col]])",
    "    }",
    "  }",
    "}",
    "",
    "# Helper: ensure numeric for regression/ANOVA dependent variables",
    "ensure_numeric <- function(d, vars) {",
    "  for (v in vars) {",
    "    if (v %in% names(d) && !is.numeric(d[[v]])) {",
    "      d[[v]] <- as.numeric(as.character(d[[v]]))",
    "    }",
    "  }",
    "  d",
    "}",
    "",
    "head(data)",
    "```",
    ""
  )

  # 4. Analysis Chunks
  if (length(analyses) == 0) {
    rmd <- c(rmd,
      "## No Analyses Found",
      "",
      "No analysis configurations were found in this JASP file.",
      ""
    )
  } else {
    rmd <- c(rmd,
      "# Analyses",
      "",
      paste0("This report contains **", length(analyses), "** analyses ",
             "converted from the original JASP file."),
      ""
    )

    for (i in seq_along(analyses)) {
      analysis <- analyses[[i]]
      title <- analysis$title
      if (is.null(title)) title <- analysis$name

      rmd <- c(rmd, paste0("## ", i, ". ", title), "")

      chunk_code <- tryCatch(
        map_analysis(analysis),
        error = function(e) {
          paste0("# Error mapping analysis: ", e$message)
        }
      )

      rmd <- c(rmd,
        paste0("```{r analysis-", i, ", results='asis', error=TRUE}"),
        "tryCatch({",
        "  .res <- local({",
        chunk_code,
        "  })",
        "  s2r_render_tables(.res)",
        "}, error = function(e) {",
        '  cat("\\n\\n**Analysis error:**", e$message, "\\n\\n")',
        "})",
        "```",
        "",
        "---",
        ""
      )
    }
  }

  return(rmd)
}
