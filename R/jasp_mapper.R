# R/jasp_mapper.R \u2014 Maps JASP analyses to jmv / BayesFactor / standard R code
# Replaces the old JASP-internal-package mapper that segfaulted outside JASP Desktop.
# Uses jmv (Tier 1), BayesFactor (Tier 2), metafor/lavaan/lme4 (Tier 3).

# =============================================================================
# HELPERS
# =============================================================================

#' Safely extract an option value, returning default if missing/NULL/empty
#' @keywords internal
safe_opt <- function(options, name, default = NULL) {
  val <- options[[name]]
  if (is.null(val)) return(default)
  # JASP wraps values in {types, value} \u2014 fix_options should unwrap,
  # but handle stray wrappers
  if (is.list(val) && !is.null(val$value)) val <- val$value
  if (length(val) == 0) return(default)
  if (is.character(val) && all(nchar(trimws(val)) == 0)) return(default)
  val
}

#' Build c("a", "b") string for jmv arguments
#' @keywords internal
make_jmv_vars <- function(var_names) {
  if (is.null(var_names) || length(var_names) == 0) return("NULL")
  paste0("c(", paste0('"', var_names, '"', collapse = ", "), ")")
}

#' Build a formula string dep ~ x1 + x2
#' @keywords internal
build_formula_str <- function(dep, predictors) {
  if (length(predictors) == 0) return(paste0(dep, " ~ 1"))
  paste0(dep, " ~ ", paste(predictors, collapse = " + "))
}

#' Translate JASP hypothesis to jmv hypothesis
#' @keywords internal
translate_hypothesis <- function(jasp_hyp) {
  switch(as.character(jasp_hyp),
    "groupOneGreater" = , "greater" = , "plusSided" = "oneGreater",
    "groupTwoGreater" = , "less" = , "minSided" = "twoGreater",
    "groupsNotEqual" = , "twoSided" = , "notEqual" = "different",
    "different"
  )
}

#' Validate a generated R identifier (cross-project rec R-0009)
#'
#' Ported from STATA2Rmarkdown's `is_valid_r_ident()`. Used by [q()] to decide
#' whether a variable name must be backtick-quoted before it is emitted as a
#' bare identifier (formula term, `data$var`). A name is valid only if it is a
#' single, non-empty, syntactically-legal R name.
#' @keywords internal
is_valid_r_ident <- function(x) {
  !is.null(x) && length(x) == 1 && nzchar(x) && grepl("^[A-Za-z_][A-Za-z0-9_.]*$", x)
}

#' Quote a variable name for use in data$var or formulas
#'
#' Backtick-quotes any name that is not a valid R identifier (R-0009). This now
#' covers numeric-leading (`1abc`) and dot-digit (`.5`) names, not just names
#' containing special characters, so they are never emitted as a broken bare
#' identifier in a generated formula.
#' @keywords internal
q <- function(varname) {
  if (!is_valid_r_ident(varname)) {
    paste0("`", varname, "`")
  } else {
    varname
  }
}

#' Generate fallback for unmapped analyses -- show data summary instead of dead comment
#' @keywords internal
fallback_comment <- function(analysis_obj, error_msg = NULL) {
  name <- analysis_obj$name %||% "Unknown"
  title <- analysis_obj$title %||% name
  err_line <- if (!is.null(error_msg)) paste0("\n# Mapping error: ", error_msg) else ""
  paste0('# Analysis: "', title, '" (', name, ')', err_line, '\n',
         '# This analysis type is not yet mapped to a jmv/R equivalent.\n',
         'cat("Analysis \\"', gsub('"', '\\\\"', title), '\\" - showing data summary:\\n")\n',
         'str(data)')
}

#' Find standard error column from JASP options (different keys across versions)
#' @keywords internal
find_se_column <- function(options) {
  # Q3c/d: JASP's ClassicalMetaAnalysis stores the SE column under the
  # "wlsWeights" key (despite the misleading name; the column it points to
  # contains standard errors, not variances or weights). Check it first
  # before the more "obvious" keys so we don't pick up a stray dataset
  # column with a clashing name.
  for (key in c("wlsWeights", "effectSizeSe", "effectSizeStandardError", "standardError",
                "seVariable", "sei", "samplingVariance")) {
    val <- safe_opt(options, key)
    if (!is.null(val) && nchar(val) > 0) return(val)
  }
  NULL
}

#' Find effect size column from JASP options
#' @keywords internal
find_es_column <- function(options) {
  for (key in c("effectSize", "dependent", "yi", "effectSizeVariable")) {
    val <- safe_opt(options, key)
    if (!is.null(val) && nchar(val) > 0) return(val)
  }
  NULL
}

#' Load the bundled JASP function map (Package, Function)
#'
#' Reads `inst/extdata/jasp_function_map.csv`, the catalogue of every known JASP
#' analysis function and the JASP-internal package it lives in. The jmv-based
#' mapper no longer dispatches through this table (it segfaulted to call those
#' packages outside JASP Desktop), but the catalogue is still a bundled reference
#' asset -- e.g. for cross-checking which JASP analyses exist and confirming a
#' name is a genuine JASP analysis rather than a typo. Kept as an internal
#' accessor so the asset stays reachable and validated.
#' @return A data.frame with columns `Package` and `Function` (empty if the CSV
#'   is unavailable, e.g. during development before the package is installed).
#' @keywords internal
load_function_map <- function() {
  csv_path <- system.file("extdata", "jasp_function_map.csv", package = "jasp2rmarkdown")
  if (csv_path == "") {
    # Fallback for development: look relative to project root
    csv_path <- file.path("..", "..", "jasp_function_map.csv")
  }
  if (file.exists(csv_path)) {
    return(utils::read.csv(csv_path, stringsAsFactors = FALSE))
  }
  data.frame(Package = character(), Function = character())
}

`%||%` <- function(x, y) if (is.null(x)) y else x

# =============================================================================
# TIER 1: jmv MAPPERS
# =============================================================================

map_descriptives <- function(options, ds) {
  vars <- safe_opt(options, "variables")
  if (is.null(vars)) return("# Descriptives: no variables specified")
  paste0("jmv::descriptives(\n",
         "  data = ", ds, ",\n",
         "  vars = ", make_jmv_vars(vars), ",\n",
         "  freq = ", ifelse(isTRUE(options$frequencyTables), "TRUE", "FALSE"), ",\n",
         "  mean = TRUE, median = TRUE, sd = TRUE, min = TRUE, max = TRUE,\n",
         "  skew = ", ifelse(isTRUE(options$skewness), "TRUE", "FALSE"), ",\n",
         "  kurt = ", ifelse(isTRUE(options$kurtosis), "TRUE", "FALSE"), ",\n",
         "  sw = ", ifelse(isTRUE(options$shapiroWilkTest), "TRUE", "FALSE"), ",\n",
         "  missing = TRUE, n = TRUE\n",
         ")")
}

map_ttest_is <- function(options, ds) {
  vars <- safe_opt(options, "dependent") %||% safe_opt(options, "variables")
  group <- safe_opt(options, "group") %||% safe_opt(options, "groupingVariable")
  if (is.null(vars) || is.null(group)) return("# T-Test IS: missing variables or group")
  hyp <- translate_hypothesis(safe_opt(options, "hypothesis", "groupsNotEqual"))
  bf <- isTRUE(options$bayesFactor) || grepl("Bayesian", deparse(sys.call()))
  paste0("jmv::ttestIS(\n",
         "  data = ", ds, ",\n",
         "  vars = ", make_jmv_vars(vars), ",\n",
         '  group = "', group, '",\n',
         '  hypothesis = "', hyp, '",\n',
         "  students = TRUE, welchs = TRUE, mann = TRUE,\n",
         "  meanDiff = TRUE, effectSize = TRUE, desc = TRUE\n",
         ")")
}

map_ttest_bayesian_is <- function(options, ds) {
  vars <- safe_opt(options, "dependent") %||% safe_opt(options, "variables")
  group <- safe_opt(options, "group") %||% safe_opt(options, "groupingVariable")
  if (is.null(vars) || is.null(group)) return("# Bayesian T-Test IS: missing variables or group")
  hyp <- translate_hypothesis(safe_opt(options, "hypothesis", "groupsNotEqual"))
  prior <- safe_opt(options, "priorWidth", 0.707)
  paste0("jmv::ttestIS(\n",
         "  data = ", ds, ",\n",
         "  vars = ", make_jmv_vars(vars), ",\n",
         '  group = "', group, '",\n',
         '  hypothesis = "', hyp, '",\n',
         "  students = TRUE, bf = TRUE, bfPrior = ", prior, ",\n",
         "  meanDiff = TRUE, effectSize = TRUE, desc = TRUE\n",
         ")")
}

map_ttest_ps <- function(options, ds) {
  pairs_raw <- safe_opt(options, "pairs")
  if (is.null(pairs_raw) || length(pairs_raw) == 0) return("# Paired T-Test: no pairs specified")
  # Build jmv pairs list
  pairs_code <- vapply(pairs_raw, function(p) {
    if (is.list(p) && length(p) >= 2) {
      paste0('list(i1 = "', p[[1]], '", i2 = "', p[[2]], '")')
    } else if (is.character(p) && length(p) >= 2) {
      paste0('list(i1 = "', p[1], '", i2 = "', p[2], '")')
    } else ""
  }, character(1))
  pairs_code <- pairs_code[nchar(pairs_code) > 0]
  if (length(pairs_code) == 0) return("# Paired T-Test: could not parse pairs")
  paste0("jmv::ttestPS(\n",
         "  data = ", ds, ",\n",
         "  pairs = list(", paste(pairs_code, collapse = ", "), "),\n",
         "  students = TRUE, wilcoxon = TRUE,\n",
         "  meanDiff = TRUE, effectSize = TRUE, desc = TRUE\n",
         ")")
}

map_ttest_bayesian_ps <- function(options, ds) {
  pairs_raw <- safe_opt(options, "pairs")
  if (is.null(pairs_raw) || length(pairs_raw) == 0) return("# Bayesian Paired T-Test: no pairs specified")
  pairs_code <- vapply(pairs_raw, function(p) {
    if (is.list(p) && length(p) >= 2) {
      paste0('list(i1 = "', p[[1]], '", i2 = "', p[[2]], '")')
    } else if (is.character(p) && length(p) >= 2) {
      paste0('list(i1 = "', p[1], '", i2 = "', p[2], '")')
    } else ""
  }, character(1))
  pairs_code <- pairs_code[nchar(pairs_code) > 0]
  if (length(pairs_code) == 0) return("# Bayesian Paired T-Test: could not parse pairs")
  prior <- safe_opt(options, "priorWidth", 0.707)
  paste0("jmv::ttestPS(\n",
         "  data = ", ds, ",\n",
         "  pairs = list(", paste(pairs_code, collapse = ", "), "),\n",
         "  students = TRUE, bf = TRUE, bfPrior = ", prior, ",\n",
         "  meanDiff = TRUE, effectSize = TRUE, desc = TRUE\n",
         ")")
}

map_ttest_ones <- function(options, ds) {
  vars <- safe_opt(options, "variables")
  if (is.null(vars)) return("# One-Sample T-Test: no variables specified")
  test_val <- safe_opt(options, "testValue", 0)
  paste0("jmv::ttestOneS(\n",
         "  data = ", ds, ",\n",
         "  vars = ", make_jmv_vars(vars), ",\n",
         "  testValue = ", test_val, ",\n",
         "  students = TRUE, wilcoxon = TRUE,\n",
         "  meanDiff = TRUE, effectSize = TRUE, desc = TRUE\n",
         ")")
}

map_ttest_bayesian_ones <- function(options, ds) {
  vars <- safe_opt(options, "variables")
  if (is.null(vars)) return("# Bayesian One-Sample T-Test: no variables specified")
  test_val <- safe_opt(options, "testValue", 0)
  prior <- safe_opt(options, "priorWidth", 0.707)
  paste0("jmv::ttestOneS(\n",
         "  data = ", ds, ",\n",
         "  vars = ", make_jmv_vars(vars), ",\n",
         "  testValue = ", test_val, ",\n",
         "  students = TRUE, bf = TRUE, bfPrior = ", prior, ",\n",
         "  meanDiff = TRUE, effectSize = TRUE, desc = TRUE\n",
         ")")
}

map_anova <- function(options, ds) {
  dep <- safe_opt(options, "dependent")
  factors <- safe_opt(options, "fixedFactors")
  if (is.null(dep)) return("# ANOVA: no dependent variable specified")
  if (is.null(factors)) return("# ANOVA: no factors specified")
  paste0(ds, ' <- ensure_numeric(', ds, ', "', dep, '")\n',
         "jmv::ANOVA(\n",
         "  data = ", ds, ",\n",
         '  dep = "', dep, '",\n',
         "  factors = ", make_jmv_vars(factors), ",\n",
         '  effectSize = c("eta", "partEta"),\n',
         "  homo = TRUE,\n",
         "  postHoc = ", make_jmv_vars(factors), ",\n",
         '  postHocCorr = c("tukey"),\n',
         "  emMeans = ~ ", paste(factors, collapse = " + "), ",\n",
         "  emmPlots = TRUE\n",
         ")")
}

# Internal helper: extract (label, levels) pairs from JASP repeatedMeasuresFactors.
# Tolerates both dict-of-dicts and dict-with-vector-levels shapes.
#' @keywords internal
extract_rm_factor_specs <- function(rm_factors) {
  out <- list()
  for (f in rm_factors) {
    if (is.list(f)) {
      label_val <- f[["name"]]
      if (is.null(label_val)) label_val <- f[["label"]]
      if (is.null(label_val)) label_val <- "RM_Factor"
      raw_levels <- f[["levels"]]
      if (is.null(raw_levels)) raw_levels <- f[["values"]]
      level_strs <- character()
      if (!is.null(raw_levels)) {
        if (is.list(raw_levels)) {
          for (l in raw_levels) {
            if (is.list(l)) {
              v <- l[["label"]]
              if (is.null(v)) v <- l[["name"]]
              if (is.null(v) && length(l) >= 1) v <- as.character(l[[1]])
              level_strs <- c(level_strs, as.character(v))
            } else {
              level_strs <- c(level_strs, as.character(l))
            }
          }
        } else {
          level_strs <- as.character(raw_levels)
        }
      }
      if (length(level_strs) == 0) level_strs <- c("Level1", "Level2")
      out[[length(out) + 1]] <- list(label = as.character(label_val), levels = level_strs)
    } else {
      out[[length(out) + 1]] <- list(label = as.character(f), levels = c("Level1", "Level2"))
    }
  }
  out
}

# Internal helper: build jmv rmCells code from JASP repeatedMeasuresCells.
# Accepts:
#   (a) list of dicts: list(list(measure="col", cell=list("L1","L2")), ...)
#   (b) character vector of column names: c("Congruent-Stroop", "Incongruent-Stroop", ...)
# In case (b), parse the column name by dash and align with factor levels.
#' @keywords internal
build_rm_cells_code <- function(rm_cells, factor_specs) {
  if (is.null(rm_cells) || length(rm_cells) == 0) return("")
  parts <- character()

  # Case (a): list of dicts
  any_dict <- FALSE
  if (is.list(rm_cells)) {
    for (cell in rm_cells) {
      if (is.list(cell) && (!is.null(cell[["measure"]]) || !is.null(cell[["variable"]]))) {
        any_dict <- TRUE; break
      }
    }
  }
  if (any_dict) {
    for (cell in rm_cells) {
      if (!is.list(cell)) next
      measure <- cell[["measure"]]
      if (is.null(measure)) measure <- cell[["variable"]]
      if (is.null(measure)) measure <- ""
      raw <- cell[["cell"]]
      if (is.null(raw)) raw <- cell[["levels"]]
      level_vals <- character()
      if (is.list(raw)) {
        level_vals <- vapply(raw, function(l) {
          if (is.list(l) && length(l) >= 1) as.character(l[[1]]) else as.character(l)
        }, character(1))
      } else if (!is.null(raw)) {
        level_vals <- as.character(raw)
      }
      parts <- c(parts,
                 paste0('list(measure = "', measure, '", cell = c(',
                        paste0('"', level_vals, '"', collapse = ", "), '))'))
    }
  } else {
    # Case (b): flat character vector of column names. We need to align each cell
    # with the cross-product of factor levels. JASP convention: cells are listed
    # so the LAST factor cycles fastest. expand.grid varies the FIRST arg fastest,
    # so we reverse the level lists, build the grid, then re-order columns back.
    cell_names <- as.character(unlist(rm_cells))
    if (length(factor_specs) >= 1) {
      level_lists <- lapply(factor_specs, function(s) s$levels)
      rev_levels <- rev(level_lists)
      grid_df <- do.call(expand.grid, c(rev_levels, list(stringsAsFactors = FALSE)))
      # grid_df columns are in reversed-factor order; reverse back to factor order
      grid_df <- grid_df[, rev(seq_len(ncol(grid_df))), drop = FALSE]
      n <- min(nrow(grid_df), length(cell_names))
      for (i in seq_len(n)) {
        levs <- as.character(unlist(grid_df[i, , drop = TRUE]))
        parts <- c(parts,
                   paste0('list(measure = "', cell_names[i],
                          '", cell = c(',
                          paste0('"', levs, '"', collapse = ", "), '))'))
      }
    } else {
      # No factor specs \u2014 just list each measure with no cell info
      for (cn in cell_names) {
        parts <- c(parts, paste0('list(measure = "', cn, '")'))
      }
    }
  }

  if (length(parts) == 0) return("")
  paste0(",\n  rmCells = list(\n    ", paste(parts, collapse = ",\n    "), "\n  )")
}

map_anova_rm <- function(options, ds) {
  rm_factors <- safe_opt(options, "repeatedMeasuresFactors")
  rm_cells   <- safe_opt(options, "repeatedMeasuresCells")
  bs_factors <- safe_opt(options, "betweenSubjectFactors")

  if (is.null(rm_factors) || length(rm_factors) == 0) {
    return("# Repeated Measures ANOVA: no repeated measures factors specified")
  }

  factor_specs <- extract_rm_factor_specs(rm_factors)

  rm_parts <- vapply(factor_specs, function(s) {
    paste0('list(label = "', s$label, '", levels = c(',
           paste0('"', s$levels, '"', collapse = ", "), '))')
  }, character(1))
  rm_code <- paste0("list(\n    ", paste(rm_parts, collapse = ",\n    "), "\n  )")

  rmcells_code <- build_rm_cells_code(rm_cells, factor_specs)

  bs_code <- if (!is.null(bs_factors) && length(bs_factors) > 0) {
    paste0(",\n  bs = ", make_jmv_vars(bs_factors))
  } else ""

  # Post-hoc tests: JASP requests them via postHocTerms (each term is
  # list(variable=list(x)) for a main effect or list(components=list(a,b)) for an
  # interaction) + a postHocCorrection* boolean flag. jmv::anovaRM's postHoc takes
  # a list of terms (character vectors) and postHocCorr the correction family.
  # Without this the "Post Hoc Tests" table JASP shows was simply absent.
  ph_code <- build_rm_posthoc_code(options)

  # Sphericity corrections: psych RM-ANOVA reports the Greenhouse-Geisser and
  # Huynh-Feldt corrected rows alongside the uncorrected ("None") row. JASP has
  # sphericityCorrection{GreenhouseGeisser,HuynhFeldt,None}; jmv::anovaRM exposes
  # spherCorr = c("none","GG","HF"). Without GG/HF the corrected df/MS/p rows JASP
  # shows for each within-subjects effect were missing -- the load-bearing gap for
  # a within-subjects design where sphericity is typically violated.
  spher_code <- build_rm_spher_code(options)

  # Estimated marginal means: only request emMeans/emmTables when JASP actually
  # asked for a marginal-means table (marginalMeanTerms non-empty). JASP's
  # RM-ANOVA "Descriptives" toggle is separate and, when off, produces no cell
  # table -- emitting emMeans then would add a table the source output does not
  # contain. Mirrors JASP fidelity: reproduce what JASP showed, no more.
  emm_code <- build_rm_emmeans_code(options, factor_specs, bs_factors)

  anova_call <- paste0("jmv::anovaRM(\n",
         "  data = ", ds, ",\n",
         "  rm = ", rm_code,
         rmcells_code,
         bs_code, ",\n",
         '  effectSize = c("eta", "partEta"),\n',
         "  spherTests = TRUE",
         spher_code,
         ph_code,
         emm_code, "\n",
         ")")

  # jmv::anovaRM cannot produce two tables JASP shows: the sphericity table's
  # Approx-Chi-Square / df / Lower-Bound-\u03b5 columns, and the Simple Main Effects
  # table. Compute both with base R at render time by wrapping the jmv result in
  # an `s2r_rm_extra` object (rendered specially by s2r_render_tables): it carries
  # the RM factor levels (for the sphericity augmentation) and, when JASP asked
  # for simple effects, the per-moderator-level cell groups. When there is no
  # augmentation to add, fall back to the bare jmv call (unchanged behaviour).
  rm_levels_code <- build_rm_levels_code(factor_specs)
  simple_code    <- build_rm_simple_effects_spec(options, factor_specs, rm_cells, ds)
  if (is.null(rm_levels_code) && is.null(simple_code)) return(anova_call)

  paste0(
    "structure(list(\n",
    "  res = ", anova_call, ",\n",
    if (!is.null(rm_levels_code)) paste0("  rm_levels = ", rm_levels_code, ",\n") else "",
    "  n_subj = tryCatch(sum(stats::complete.cases(", ds,
      "[, unique(unlist(", .rm_measures_vec_code(rm_cells), ")), drop = FALSE])), error = function(e) nrow(", ds, ")),\n",
    "  replace_spher = ", if (!is.null(rm_levels_code)) "TRUE" else "FALSE", ",\n",
    if (!is.null(simple_code)) paste0("  simple = ", simple_code, "\n") else "  simple = NULL\n",
    "), class = \"s2r_rm_extra\")")
}

# Emit a named integer vector `c(Factor = nLevels, ...)` for the RM factors, used
# by .s2r_rm_sphericity() to derive the contrast dimension p per effect. Returns
# NULL when there are no within factors.
#' @keywords internal
build_rm_levels_code <- function(factor_specs) {
  if (is.null(factor_specs) || length(factor_specs) == 0) return(NULL)
  parts <- vapply(factor_specs, function(s) {
    paste0("`", s$label, "` = ", length(s$levels))
  }, character(1))
  paste0("c(", paste(parts, collapse = ", "), ")")
}

# Emit a character vector of every RM-cell measure column, so n_subj can be
# computed over complete cases of exactly the cells the ANOVA uses.
#' @keywords internal
.rm_measures_vec_code <- function(rm_cells) {
  measures <- .rm_cell_measures(rm_cells)
  if (length(measures) == 0) return("character(0)")
  paste0("c(", paste0('"', measures, '"', collapse = ", "), ")")
}

# Pull the flat list of measure column names from a JASP repeatedMeasuresCells
# structure (dict-of-dicts or flat character vector).
#' @keywords internal
.rm_cell_measures <- function(rm_cells) {
  if (is.null(rm_cells) || length(rm_cells) == 0) return(character(0))
  ms <- character(0)
  any_dict <- is.list(rm_cells) && any(vapply(rm_cells, function(c)
    is.list(c) && (!is.null(c[["measure"]]) || !is.null(c[["variable"]])), logical(1)))
  if (any_dict) {
    for (c in rm_cells) {
      if (!is.list(c)) next
      m <- c[["measure"]]; if (is.null(m)) m <- c[["variable"]]
      if (!is.null(m)) ms <- c(ms, as.character(m))
    }
  } else {
    ms <- as.character(unlist(rm_cells))
  }
  ms[nzchar(ms)]
}

# Build the `simple = list(...)` spec for .s2r_rm_simple_effects() from JASP's
# simpleMainEffect* options. JASP tests `simpleMainEffectFactor` within each level
# of `simpleMainEffectModeratorFactorOne` (a single moderator; the two-moderator
# case is not yet handled). We resolve, per moderator level, the effect's measure
# columns in effect-level order from the parsed cell -> (factor levels) mapping.
# Returns NULL when JASP requested no simple effects, or when the design is not a
# clean 2-factor within design we can map.
#' @keywords internal
build_rm_simple_effects_spec <- function(options, factor_specs, rm_cells, ds) {
  eff <- safe_opt(options, "simpleMainEffectFactor")
  mod <- safe_opt(options, "simpleMainEffectModeratorFactorOne")
  mod2 <- safe_opt(options, "simpleMainEffectModeratorFactorTwo")
  if (is.null(eff) || !nzchar(eff) || is.null(mod) || !nzchar(mod)) return(NULL)
  if (!is.null(mod2) && nzchar(mod2)) return(NULL)   # 2-moderator not supported yet
  # Need the cell -> factor-levels mapping. Only the dict form carries it.
  cells <- .rm_cells_as_map(rm_cells, factor_specs)
  if (length(cells) == 0) return(NULL)
  fac_labels <- vapply(factor_specs, function(s) s$label, character(1))
  if (!(eff %in% fac_labels) || !(mod %in% fac_labels)) return(NULL)
  eff_levels <- factor_specs[[which(fac_labels == eff)]]$levels
  mod_levels <- factor_specs[[which(fac_labels == mod)]]$levels
  # For each moderator level, collect the measure per effect level (ordered).
  group_parts <- character(0)
  for (ml in mod_levels) {
    cols <- character(length(eff_levels))
    ok <- TRUE
    for (j in seq_along(eff_levels)) {
      el <- eff_levels[j]
      hit <- NULL
      for (cm in cells) {
        if (identical(unname(cm$levels[[mod]]), ml) &&
            identical(unname(cm$levels[[eff]]), el)) { hit <- cm$measure; break }
      }
      if (is.null(hit)) { ok <- FALSE; break }
      cols[j] <- hit
    }
    if (!ok) return(NULL)
    group_parts <- c(group_parts,
      paste0('`', ml, '` = c(', paste0('"', cols, '"', collapse = ", "), ')'))
  }
  if (length(group_parts) == 0) return(NULL)
  paste0("list(\n",
         "    data = ", ds, ",\n",
         "    groups = list(", paste(group_parts, collapse = ", "), "),\n",
         '    effect_name = "', eff, '",\n',
         '    moderator_name = "', mod, '"\n',
         "  )")
}

# Parse repeatedMeasuresCells into a list of
# list(measure=, levels=named-by-factor-label). Handles BOTH the dict form
# (list(measure=, cell=list(...))) and the flat character-vector form, where the
# cell -> factor-level mapping is reconstructed from the cross-product of factor
# levels using the SAME convention as build_rm_cells_code() case (b): cells are
# listed with the LAST factor cycling fastest. Returns list() when it cannot map.
#' @keywords internal
.rm_cells_as_map <- function(rm_cells, factor_specs) {
  if (is.null(rm_cells) || length(rm_cells) == 0) return(list())
  fac_labels <- vapply(factor_specs, function(s) s$label, character(1))

  any_dict <- is.list(rm_cells) && any(vapply(rm_cells, function(c)
    is.list(c) && (!is.null(c[["measure"]]) || !is.null(c[["variable"]])), logical(1)))

  out <- list()
  if (any_dict) {
    for (cell in rm_cells) {
      if (!is.list(cell)) next
      m <- cell[["measure"]]; if (is.null(m)) m <- cell[["variable"]]
      raw <- cell[["cell"]]; if (is.null(raw)) raw <- cell[["levels"]]
      if (is.null(m) || is.null(raw)) return(list())
      lv <- if (is.list(raw)) vapply(raw, function(l)
              if (is.list(l) && length(l) >= 1) as.character(l[[1]]) else as.character(l),
              character(1)) else as.character(raw)
      if (length(lv) != length(fac_labels)) return(list())
      names(lv) <- fac_labels
      out[[length(out) + 1]] <- list(measure = as.character(m), levels = as.list(lv))
    }
    return(out)
  }

  # Flat character vector: align with the factor-level cross-product (last factor
  # fastest). expand.grid varies its FIRST arg fastest, so reverse the level lists,
  # build the grid, then reverse the columns back to factor order.
  cell_names <- as.character(unlist(rm_cells))
  if (length(fac_labels) == 0) return(list())
  level_lists <- lapply(factor_specs, function(s) s$levels)
  grid_df <- do.call(expand.grid, c(rev(level_lists), list(stringsAsFactors = FALSE)))
  grid_df <- grid_df[, rev(seq_len(ncol(grid_df))), drop = FALSE]
  n <- min(nrow(grid_df), length(cell_names))
  if (n == 0) return(list())
  for (i in seq_len(n)) {
    lv <- as.character(unlist(grid_df[i, , drop = TRUE]))
    names(lv) <- fac_labels
    out[[length(out) + 1]] <- list(measure = cell_names[i], levels = as.list(lv))
  }
  out
}

# Build the spherCorr argument for jmv::anovaRM from JASP sphericityCorrection*
# flags. "none" is always included (the uncorrected row); GG/HF are added when
# JASP requested them (default TRUE in JASP's RM-ANOVA). Returns a leading-comma
# snippet, or "" if \u2014 improbably \u2014 no correction is selected.
#' @keywords internal
build_rm_spher_code <- function(options) {
  corrs <- c("none")
  if (!isFALSE(safe_opt(options, "sphericityCorrectionGreenhouseGeisser", TRUE))) corrs <- c(corrs, "GG")
  if (!isFALSE(safe_opt(options, "sphericityCorrectionHuynhFeldt", TRUE)))        corrs <- c(corrs, "HF")
  if (length(corrs) <= 1) return("")
  paste0(",\n  spherCorr = c(", paste0('"', corrs, '"', collapse = ", "), ")")
}

# Build the emMeans / emmTables arguments for jmv::anovaRM. JASP requests
# marginal-means tables via marginalMeanTerms (a list of term component sets);
# only when it is non-empty does JASP display an "Estimated Marginal Means"
# table, so we mirror exactly those terms. Returns a leading-comma snippet, or
# "" when JASP asked for none. (The RM-ANOVA "Descriptives" toggle is a separate
# JASP feature that jmv::anovaRM has no equivalent for; we do not synthesize it.)
#' @keywords internal
build_rm_emmeans_code <- function(options, factor_specs, bs_factors) {
  mm_terms <- safe_opt(options, "marginalMeanTerms")
  if (is.null(mm_terms) || length(mm_terms) == 0) return("")
  # Each term is list(components = list("Drink", ...)) or a bare character vector.
  parts <- lapply(mm_terms, function(t) {
    v <- if (!is.null(t$components)) unlist(t$components)
         else if (!is.null(t$variable)) unlist(t$variable)
         else unlist(t)
    v <- v[nzchar(v)]
    if (length(v) == 0) NULL else paste(v, collapse = ":")
  })
  parts <- Filter(Negate(is.null), parts)
  if (length(parts) == 0) return("")
  paste0(",\n  emMeans = ~ ", paste(unlist(parts), collapse = " + "),
         ",\n  emmTables = TRUE")
}

# Build the postHoc/postHocCorr arguments for jmv::anovaRM from JASP options.
# Returns "" when no post-hoc terms are requested, else a leading-comma snippet.
#' @keywords internal
build_rm_posthoc_code <- function(options) {
  ph_terms <- safe_opt(options, "postHocTerms")
  if (is.null(ph_terms) || length(ph_terms) == 0) return("")
  parts <- vapply(ph_terms, function(t) {
    v <- if (!is.null(t$components)) unlist(t$components)
         else if (!is.null(t$variable)) unlist(t$variable)
         else unlist(t)
    v <- v[nzchar(v)]
    if (length(v) == 0) return("")
    if (length(v) == 1) paste0('"', v, '"')
    else paste0('c(', paste0('"', v, '"', collapse = ", "), ')')
  }, character(1))
  parts <- parts[nzchar(parts)]
  if (length(parts) == 0) return("")
  corr <- if (isTRUE(safe_opt(options, "postHocCorrectionBonferroni", FALSE))) "bonf"
          else if (isTRUE(safe_opt(options, "postHocCorrectionHolm", FALSE))) "holm"
          else if (isTRUE(safe_opt(options, "postHocCorrectionScheffe", FALSE))) "scheffe"
          else if (isTRUE(safe_opt(options, "postHocCorrectionTukey", FALSE))) "tukey"
          else "none"
  paste0(",\n  postHoc = list(", paste(parts, collapse = ", "), "),\n",
         '  postHocCorr = c("', corr, '")')
}

map_ancova <- function(options, ds) {
  dep <- safe_opt(options, "dependent")
  factors <- safe_opt(options, "fixedFactors")
  covs <- safe_opt(options, "covariates")
  if (is.null(dep)) return("# ANCOVA: no dependent variable specified")
  args <- paste0("jmv::ancova(\n",
                  "  data = ", ds, ",\n",
                  '  dep = "', dep, '"')
  if (!is.null(factors)) args <- paste0(args, ",\n  factors = ", make_jmv_vars(factors))
  if (!is.null(covs)) args <- paste0(args, ",\n  covs = ", make_jmv_vars(covs))
  args <- paste0(args, ',\n  effectSize = c("eta", "partEta"),\n  homo = TRUE\n)')
  args
}

map_manova <- function(options, ds) {
  deps <- safe_opt(options, "dependentVariables") %||% safe_opt(options, "dependent")
  factors <- safe_opt(options, "fixedFactors")
  if (is.null(deps) || is.null(factors)) return("# MANOVA: missing variables")
  paste0("jmv::mancova(\n",
         "  data = ", ds, ",\n",
         "  deps = ", make_jmv_vars(deps), ",\n",
         "  factors = ", make_jmv_vars(factors), "\n",
         ")")
}

map_contingency <- function(options, ds) {
  rows <- safe_opt(options, "rows")
  cols <- safe_opt(options, "columns")
  if (is.null(rows) || is.null(cols)) return("# Contingency Tables: missing rows or columns")
  row_var <- if (is.list(rows)) rows[[1]] else rows[1]
  col_var <- if (is.list(cols)) cols[[1]] else cols[1]
  paste0("jmv::contTables(\n",
         "  data = ", ds, ",\n",
         '  rows = "', row_var, '",\n',
         '  cols = "', col_var, '",\n',
         "  chiSq = TRUE, chiSqCorr = TRUE, fisher = TRUE,\n",
         "  phiCra = TRUE, obs = TRUE, exp = TRUE,\n",
         "  pcRow = TRUE, pcCol = TRUE\n",
         ")")
}

map_correlation <- function(options, ds) {
  vars <- safe_opt(options, "variables")
  if (is.null(vars)) return("# Correlation: no variables specified")
  paste0("jmv::corrMatrix(\n",
         "  data = ", ds, ",\n",
         "  vars = ", make_jmv_vars(vars), ",\n",
         "  pearson = TRUE, spearman = TRUE, kendall = TRUE,\n",
         "  sig = TRUE, flag = TRUE, n = TRUE,\n",
         "  ci = TRUE\n",
         ")")
}

map_regression_linear <- function(options, ds) {
  dep     <- safe_opt(options, "dependent")
  covs    <- safe_opt(options, "covariates")
  factors <- safe_opt(options, "factors") %||% safe_opt(options, "fixedFactors")
  if (is.null(dep)) return("# Linear Regression: no dependent variable specified")

  # Extract covariates from modelTerms if covariates is empty
  if (is.null(covs)) {
    mt <- safe_opt(options, "modelTerms")
    if (is.list(mt)) {
      all_comps <- unlist(lapply(mt, function(m) {
        comps <- m$components
        if (is.list(comps) && !is.null(comps$value)) comps <- comps$value
        if (is.character(comps)) comps else unlist(comps)
      }))
      covs <- unique(all_comps[nchar(all_comps) > 0])
    }
  }

  # Build blocks for jmv::linReg (REQUIRED \u2014 without blocks, tables are empty)
  all_predictors <- c(covs, factors)
  all_predictors <- all_predictors[!is.null(all_predictors) & nchar(all_predictors) > 0]
  if (length(all_predictors) == 0) {
    return("# Linear Regression: no predictors found in options")
  }
  blocks_code <- paste0("list(list(", paste0('"', all_predictors, '"', collapse = ", "), "))")

  # Ensure covariates are numeric
  coerce_line <- ""
  if (!is.null(covs) && length(covs) > 0) {
    coerce_line <- paste0(ds, " <- ensure_numeric(", ds, ", ", make_jmv_vars(covs), ")\n")
  }

  args <- paste0(coerce_line,
                  "jmv::linReg(\n",
                  "  data = ", ds, ",\n",
                  '  dep = "', dep, '"')
  if (!is.null(covs) && length(covs) > 0) {
    args <- paste0(args, ",\n  covs = ", make_jmv_vars(covs))
  }
  if (!is.null(factors) && length(factors) > 0) {
    args <- paste0(args, ",\n  factors = ", make_jmv_vars(factors))
  }
  args <- paste0(args, ",\n  blocks = ", blocks_code)
  # modelTest = TRUE emits jmv's "Model Fit Measures" omnibus F-test (Model R, R\u00b2,
  # F, df1, df2, p) \u2014 this is the hierarchical Regression-vs-Residual model test
  # JASP reports for linear regression. Without it, only the per-predictor `anova`
  # Type-III decomposition renders and JASP's overall model F is absent.
  args <- paste0(args, ",\n  r = TRUE, r2 = TRUE, r2Adj = TRUE,\n",
                  "  modelTest = TRUE, anova = TRUE, ci = TRUE, stdEst = TRUE,\n",
                  "  norm = TRUE, durbin = TRUE, collin = TRUE\n",
                  ")")
  args
}

map_regression_logistic <- function(options, ds) {
  dep  <- safe_opt(options, "dependent")
  covs <- safe_opt(options, "covariates")
  factors <- safe_opt(options, "factors") %||% safe_opt(options, "fixedFactors")
  if (is.null(dep)) return("# Logistic Regression: no dependent variable specified")

  # Extract covariates from modelTerms if needed
  if (is.null(covs)) {
    mt <- safe_opt(options, "modelTerms")
    if (is.list(mt)) {
      all_comps <- unlist(lapply(mt, function(m) {
        comps <- m$components
        if (is.list(comps) && !is.null(comps$value)) comps <- comps$value
        if (is.character(comps)) comps else unlist(comps)
      }))
      covs <- unique(all_comps[nchar(all_comps) > 0])
    }
  }

  all_predictors <- c(covs, factors)
  all_predictors <- all_predictors[!is.null(all_predictors) & nchar(all_predictors) > 0]
  blocks_code <- if (length(all_predictors) > 0) {
    paste0(",\n  blocks = list(list(", paste0('"', all_predictors, '"', collapse = ", "), "))")
  } else ""

  args <- paste0("jmv::logRegBin(\n",
                  "  data = ", ds, ",\n",
                  '  dep = "', dep, '"')
  if (!is.null(covs) && length(covs) > 0) {
    args <- paste0(args, ",\n  covs = ", make_jmv_vars(covs))
  }
  if (!is.null(factors) && length(factors) > 0) {
    args <- paste0(args, ",\n  factors = ", make_jmv_vars(factors))
  }
  args <- paste0(args, blocks_code)
  args <- paste0(args, ",\n  modelTest = TRUE, ci = TRUE, OR = TRUE,\n",
                  "  acc = TRUE, auc = TRUE\n",
                  ")")
  args
}

map_binomial <- function(options, ds) {
  vars <- safe_opt(options, "variables")
  if (is.null(vars)) return("# Binomial Test: no variables specified")
  test_val <- safe_opt(options, "testValue", 0.5)
  paste0("jmv::propTest2(\n",
         "  data = ", ds, ",\n",
         "  vars = ", make_jmv_vars(vars), ",\n",
         "  testValue = ", test_val, ",\n",
         "  ci = TRUE\n",
         ")")
}

map_binomial_bayesian <- function(options, ds) {
  vars <- safe_opt(options, "variables")
  if (is.null(vars)) return("# Bayesian Binomial Test: no variables specified")
  test_val <- safe_opt(options, "testValue", 0.5)
  paste0("jmv::propTest2(\n",
         "  data = ", ds, ",\n",
         "  vars = ", make_jmv_vars(vars), ",\n",
         "  testValue = ", test_val, ",\n",
         "  bf = TRUE, ci = TRUE\n",
         ")")
}

map_multinomial <- function(options, ds) {
  var <- safe_opt(options, "variable") %||% safe_opt(options, "factor")
  if (is.null(var)) return("# Multinomial Test: no variable specified")
  paste0("jmv::propTestN(\n",
         "  data = ", ds, ",\n",
         '  var = "', var, '"\n',
         ")")
}

map_reliability <- function(options, ds) {
  vars <- safe_opt(options, "variables")
  if (is.null(vars)) return("# Reliability: no variables specified")
  paste0("jmv::reliability(\n",
         "  data = ", ds, ",\n",
         "  vars = ", make_jmv_vars(vars), ",\n",
         "  alphaScale = TRUE, omegaScale = TRUE,\n",
         "  meanScale = TRUE, sdScale = TRUE,\n",
         "  itemRestCor = TRUE\n",
         ")")
}

map_efa <- function(options, ds) {
  vars <- safe_opt(options, "variables")
  if (is.null(vars)) return("# EFA: no variables specified")
  paste0("jmv::efa(\n",
         "  data = ", ds, ",\n",
         "  vars = ", make_jmv_vars(vars), "\n",
         ")")
}

map_pca <- function(options, ds) {
  vars <- safe_opt(options, "variables")
  if (is.null(vars)) return("# PCA: no variables specified")
  paste0("jmv::pca(\n",
         "  data = ", ds, ",\n",
         "  vars = ", make_jmv_vars(vars), "\n",
         ")")
}

map_cfa <- function(options, ds) {
  # CFA needs a factor structure \u2014 try to extract from JASP options
  factors <- safe_opt(options, "factors")
  vars <- safe_opt(options, "variables")
  if (is.null(vars) && is.null(factors)) return("# CFA: no variables or factors specified")
  if (!is.null(vars)) {
    paste0("jmv::cfa(\n",
           "  data = ", ds, ",\n",
           '  factors = list(list(label = "Factor1", vars = ', make_jmv_vars(vars), "))\n",
           ")")
  } else {
    "# CFA: factor structure requires manual specification\n# Use jmv::cfa() with factors argument"
  }
}

map_log_linear <- function(options, ds) {
  factors <- safe_opt(options, "factors")
  if (is.null(factors)) return("# Log-Linear Regression: no factors specified")
  paste0("jmv::logLinear(\n",
         "  data = ", ds, ",\n",
         "  factors = ", make_jmv_vars(factors), "\n",
         ")")
}

# =============================================================================
# TIER 2: BayesFactor MAPPERS
# =============================================================================

map_correlation_bayesian <- function(options, ds) {
  vars <- safe_opt(options, "variables")
  if (is.null(vars) || length(vars) < 2) return("# Bayesian Correlation: need at least 2 variables")
  # JASP's default Bayesian Pearson correlation uses a stretched-beta prior with
  # width kappa = 1, which equals BayesFactor's rscale "ultrawide" (1).
  # BayesFactor's OWN default is "medium" (1/3), which yields a different,
  # too-small BF (e.g. Anscombe x1~y1: 11.60 vs JASP's 22.90). Honour the JASP
  # prior if stored, else default to 1 so the BF reproduces JASP. JASP also
  # reports the Pearson r alongside the BF, so emit both.
  kappa <- safe_opt(options, "priorWidth") %||% safe_opt(options, "kappa") %||%
           safe_opt(options, "betaPriorWidth") %||% 1
  pairs <- list()
  for (i in 1:(length(vars)-1)) {
    for (j in (i+1):length(vars)) {
      pairs <- c(pairs, list(c(vars[i], vars[j])))
    }
  }
  code <- 'cat("## Bayesian Correlation Matrix\\n\\n")\n'
  for (p in pairs) {
    code <- paste0(code,
      "tryCatch({\n",
      "  .x <- ", ds, '$`', p[1], '`; .y <- ', ds, '$`', p[2], '`\n',
      "  bf <- BayesFactor::correlationBF(.x, .y, rscale = ", kappa, ")\n",
      "  .r <- stats::cor(.x, .y, use = 'complete.obs')\n",
      '  cat("', p[1], " vs ", p[2], ': Pearson r =", round(.r, 4), " BF10 =", round(exp(bf@bayesFactor$bf), 4), "\\n")\n',
      "}, error = function(e) cat('Correlation failed:', e$message, '\\n'))\n")
  }
  code
}

map_anova_bayesian <- function(options, ds) {
  dep <- safe_opt(options, "dependent")
  factors <- safe_opt(options, "fixedFactors")
  if (is.null(dep) || is.null(factors)) return("# Bayesian ANOVA: missing dependent or factors")
  formula <- build_formula_str(q(dep), sapply(factors, q))
  # BayesFactor::anovaBF requires every independent variable to be a factor,
  # else it aborts: "anovaBF() cannot be used with nonfactor independent
  # variables." JASP treats fixedFactors as grouping variables, but our SQLite
  # extraction may have stored them as numeric/character \u2014 coerce each to factor
  # on a plain data.frame copy before the call. (anovaBF also dislikes tibbles,
  # so as.data.frame() too.)
  # NOTE: index bf_data by the factor name as a STRING literal (deparse adds the
  # quotes), NOT q() \u2014 q() returns a bare identifier suitable for formula terms,
  # so `bf_data[[site]]` would look up a nonexistent object `site`.
  coerce_lines <- paste0(
    vapply(factors, function(f) {
      key <- deparse(as.character(f))
      paste0("bf_data[[", key, "]] <- as.factor(bf_data[[", key, "]])")
    }, character(1)),
    collapse = "\n")
  paste0("bf_data <- as.data.frame(", ds, ")\n",
         coerce_lines, "\n",
         "bf_model <- BayesFactor::anovaBF(", formula, ",\n",
         "  data = bf_data)\n",
         "print(bf_model)")
}

map_anova_rm_bayesian <- function(options, ds) {
  rm_factors <- safe_opt(options, "repeatedMeasuresFactors")
  rm_cells   <- safe_opt(options, "repeatedMeasuresCells")
  bs_factors <- safe_opt(options, "betweenSubjectFactors")

  if (is.null(rm_factors) || length(rm_factors) == 0 ||
      is.null(rm_cells) || length(rm_cells) == 0) {
    return("# Bayesian Repeated Measures ANOVA: missing factors or cells")
  }

  factor_specs <- extract_rm_factor_specs(rm_factors)
  cell_names <- if (is.list(rm_cells) && any(vapply(rm_cells, is.list, logical(1)))) {
    vapply(rm_cells, function(c) {
      m <- if (is.list(c)) (c[["measure"]] %||% c[["variable"]] %||% "") else as.character(c)
      as.character(m)
    }, character(1))
  } else {
    as.character(unlist(rm_cells))
  }

  factor_names <- vapply(factor_specs, function(s) s$label, character(1))

  # P4 fix: BayesFactor::anovaBF (specifically model.spmatrix) errors with
  #   "fnames == names(mf) is not TRUE"
  # whenever a factor column name contains a space or a dash and is used in
  # a backtick-quoted formula. Sanitise to a safe identifier for the formula
  # while keeping the original label available for reporting via the
  # whichModels printout. We map original -> safe deterministically.
  .safe_id <- function(x) {
    s <- gsub("[^A-Za-z0-9_]", "_", x)
    if (!grepl("^[A-Za-z]", s)) s <- paste0("F_", s)
    s
  }
  safe_names <- vapply(factor_names, .safe_id, character(1))
  # Disambiguate collisions
  if (anyDuplicated(safe_names)) {
    safe_names <- make.unique(safe_names, sep = "_")
  }

  # Reshape wide \u2192 long. JASP cell convention: LAST factor cycles fastest, so
  # reverse, build expand.grid (first arg fastest), then reverse columns back.
  level_lists <- lapply(factor_specs, function(s) s$levels)
  rev_levels <- rev(level_lists)
  grid_df <- do.call(expand.grid, c(rev_levels, list(stringsAsFactors = FALSE)))
  grid_df <- grid_df[, rev(seq_len(ncol(grid_df))), drop = FALSE]
  names(grid_df) <- factor_names

  # P4: random-slopes detection. JASP differentiates "Legacy" vs "With Random
  # Slopes" via legacyResults / enforcePrincipleOfMarginalityRandomSlopes /
  # samplingMethodMCMC. The key one is `legacyResults`: TRUE = legacy
  # (no within-subject random slopes); FALSE = modern with within-subject
  # random slopes for all RM factors.
  legacy <- safe_opt(options, "legacyResults")
  legacy <- if (is.null(legacy)) TRUE else isTRUE(legacy)
  with_random_slopes <- !legacy

  # whichRandom: subject is always random.
  # Q3b fix: marking each RM factor as random in BayesFactor::anovaBF causes
  # the model-comparison table to collapse to a single saturated model
  # (because all factors then participate as nuisance, no fixed effects to
  # compare). JASP's "With Random Slopes" mode does NOT do this; it keeps
  # the factors as fixed in the model-comparison table and uses a separate
  # prior structure for the random slopes. The closest faithful reproduction
  # within BayesFactor is to keep whichRandom = "subject" in both legacy and
  # random-slopes modes so we still emit a 5-model comparison table.
  whichRandom_vec <- "subject"
  whichRandom_lit <- paste0("c(",
    paste0('"', whichRandom_vec, '"', collapse = ", "), ")")

  # Emit a long-format reshape and a BayesFactor::anovaBF call.
  setup_lines <- c(
    "if (requireNamespace('BayesFactor', quietly=TRUE)) {",
    paste0("  cell_cols <- c(", paste0('"', cell_names, '"', collapse = ", "), ")"),
    paste0("  rm_long <- data.frame(",
           "subject = factor(rep(seq_len(nrow(", ds, ")), length(cell_cols))),",
           " value = unlist(lapply(cell_cols, function(c) ", ds, "[[c]])),",
           " stringsAsFactors = FALSE)")
  )
  # Add factor columns to long df, using the SAFE name (no spaces/dashes) so
  # BayesFactor's model.spmatrix doesn't choke on backtick-quoted identifiers.
  for (k in seq_along(safe_names)) {
    levs <- grid_df[[factor_names[k]]]
    setup_lines <- c(setup_lines,
      paste0('  rm_long$', safe_names[k], ' <- factor(rep(c(',
             paste0('"', levs, '"', collapse = ", "), '), each = nrow(', ds, ')))'))
  }
  # Formula: full factorial of RM factors plus subject. anovaBF builds all
  # sub-models (main effects + interactions) automatically when given the
  # full factorial.
  if (length(safe_names) >= 2) {
    fixed_rhs <- paste(safe_names, collapse = " * ")
  } else {
    fixed_rhs <- safe_names[[1]]
  }
  formula_rhs <- paste(c(fixed_rhs, "subject"), collapse = " + ")
  formula_str <- paste0("value ~ ", formula_rhs)
  setup_lines <- c(setup_lines,
    paste0("  # Q3b: JASP's Bayesian RM ANOVA defaults: rscaleFixed = 0.5 (medium),"),
    paste0("  # rscaleRandom = 1 (nuisance). These are also BayesFactor defaults but"),
    paste0("  # we set them explicitly so output is stable across BayesFactor versions."),
    paste0("  bf_model <- BayesFactor::anovaBF(", formula_str,
           ", data = rm_long, whichRandom = ", whichRandom_lit,
           ", rscaleFixed = 0.5, rscaleRandom = 1)"),
    "  print(bf_model)",
    "  # JASP also displays a model-comparison table normalized to the BEST",
    "  # model (BF10 relative to the winner). Emit that view too.",
    "  .bfs <- exp(bf_model@bayesFactor$bf)",
    "  if (length(.bfs) > 1) {",
    "    .best <- max(.bfs)",
    "    .rel  <- .bfs / .best",
    "    .tbl  <- data.frame(model = rownames(bf_model@bayesFactor),",
    "                        BF10_vs_null = .bfs,",
    "                        BF10_vs_best = .rel)",
    "    cat('\\nModel comparison (BF10 vs best model):\\n')",
    "    print(.tbl, row.names = FALSE)",
    "  }",
    "  # Analysis of Effects (BFincl) \u2014 model-averaged inclusion BF",
    "  if (exists('bf_model') && length(bf_model@bayesFactor$bf) > 1) {",
    "    bf_inclusion <- tryCatch(",
    "      bayestestR::bf_inclusion(bf_model, match_models = TRUE),",
    "      error = function(e) NULL)",
    "    if (!is.null(bf_inclusion)) { cat('\\nAnalysis of Effects (BFincl):\\n'); print(bf_inclusion) }",
    "  }",
    "} else {",
    "  message('Install BayesFactor for Bayesian RM ANOVA: install.packages(\"BayesFactor\")')",
    "}"
  )
  paste(setup_lines, collapse = "\n")
}

map_regression_bayesian <- function(options, ds) {
  dep <- safe_opt(options, "dependent")
  covs <- safe_opt(options, "covariates")
  if (is.null(dep)) return("# Bayesian Regression: no dependent variable specified")
  if (is.null(covs) || length(covs) == 0) return("# Bayesian Regression: no covariates specified")
  formula <- build_formula_str(q(dep), sapply(covs, q))
  paste0("bf_model <- BayesFactor::regressionBF(", formula, ",\n",
         "  data = ", ds, ")\n",
         "print(bf_model)\n",
         "summary(bf_model)")
}

map_contingency_bayesian <- function(options, ds) {
  rows <- safe_opt(options, "rows")
  cols <- safe_opt(options, "columns")
  if (is.null(rows) || is.null(cols)) return("# Bayesian Contingency: missing rows or columns")
  row_var <- if (is.list(rows)) rows[[1]] else rows[1]
  col_var <- if (is.list(cols)) cols[[1]] else cols[1]
  paste0("# Frequentist contingency table\n",
         "jmv::contTables(\n",
         "  data = ", ds, ",\n",
         '  rows = "', row_var, '",\n',
         '  cols = "', col_var, '",\n',
         "  chiSq = TRUE, obs = TRUE, exp = TRUE\n",
         ")\n\n",
         "# Bayesian test\n",
         "ct <- table(", ds, '$`', row_var, '`, ', ds, '$`', col_var, '`)\n',
         "bf <- BayesFactor::contingencyTableBF(ct, sampleType = \"jointMulti\")\n",
         "print(bf)")
}

map_ancova_bayesian <- function(options, ds) {
  dep <- safe_opt(options, "dependent")
  factors <- safe_opt(options, "fixedFactors")
  covs <- safe_opt(options, "covariates")
  if (is.null(dep)) return("# Bayesian ANCOVA: no dependent variable")
  preds <- c(sapply(factors %||% character(), q), sapply(covs %||% character(), q))
  formula <- build_formula_str(q(dep), preds)
  # BayesFactor::lmBF aborts on nonfactor grouping variables exactly as anovaBF
  # does (see map_anova_bayesian). JASP fixedFactors may have been stored as
  # numeric/character by the SQLite extraction, so coerce each to a factor on a
  # plain data.frame copy before the call. Covariates are intentionally NOT
  # coerced \u2014 an ANCOVA covariate must stay numeric. (lmBF also dislikes tibbles,
  # so as.data.frame() too.) Index bf_data by the factor name as a STRING literal
  # (deparse adds the quotes), NOT q(), so the lookup is bf_data[["site"]].
  factor_names <- factors %||% character()
  if (length(factor_names) > 0) {
    coerce_lines <- paste0(
      vapply(factor_names, function(f) {
        key <- deparse(as.character(f))
        paste0("bf_data[[", key, "]] <- as.factor(bf_data[[", key, "]])")
      }, character(1)),
      collapse = "\n")
    paste0("bf_data <- as.data.frame(", ds, ")\n",
           coerce_lines, "\n",
           "bf_model <- BayesFactor::lmBF(", formula, ",\n",
           "  data = bf_data)\n",
           "print(bf_model)")
  } else {
    paste0("bf_model <- BayesFactor::lmBF(", formula, ",\n",
           "  data = as.data.frame(", ds, "))\n",
           "print(bf_model)")
  }
}

# =============================================================================
# TIER 3: STANDARD R PACKAGES
# =============================================================================

map_meta_classical <- function(options, ds) {
  es <- find_es_column(options)
  se <- find_se_column(options)
  if (is.null(es)) return("# Meta-Analysis: no effect size variable found in options")

  # Q3d: JASP's "method" option corresponds to metafor's tau\u00b2 estimator.
  # Map JASP labels to metafor codes; default to REML (JASP's default).
  jasp_method <- safe_opt(options, "method", "Restricted ML")
  metafor_method <- switch(jasp_method,
    "Restricted ML"   = "REML",
    "Maximum Likelihood" = "ML",
    "DerSimonian-Laird"  = "DL",
    "Hedges"          = "HE",
    "Hunter-Schmidt"  = "HS",
    "Sidik-Jonkman"   = "SJ",
    "Empirical Bayes" = "EB",
    "Fixed Effects"   = "FE",
    "Equal Effects"   = "EE",
    "REML")

  # Q3c: JASP's wlsWeights column is interpreted as STANDARD ERROR (sei),
  # NOT variance. Even when the column is named 'vi' in the user's CSV,
  # JASP feeds it to metafor as sei. Match that convention.
  # P5 fix: avoid passing chained `if (...) data$x else if (...) data$y else ...`
  # expressions directly as arguments to metafor::rma(). metafor uses NSE
  # (match.call / eval) on its arguments, which re-evaluates the AST in a
  # way that R then interprets the COLUMN VECTOR `data$xxx` as the condition
  # of an `if`, raising "the condition has length > 1". Pre-compute the
  # selection into local variables BEFORE the rma() call so each argument is
  # a single, atomic value (NULL or a numeric vector).
  if (!is.null(se)) {
    pre_lines <- c(
      paste0('  .sei <- ', ds, '$`', se, '`'),
      '  .vi  <- NULL'
    )
  } else {
    pre_lines <- c(
      '  .sei <- NULL; .vi <- NULL',
      paste0('  .nm  <- names(', ds, ')'),
      '  .se_candidates <- c("sei","se","SE","standard_error","standardError","computed standard error","computed_standard_error")',
      '  .vi_candidates <- c("variance","Variance","VAR","var")',
      paste0('  for (.k in .se_candidates) if (.k %in% .nm) { .sei <- ', ds, '[[.k]]; break }'),
      paste0('  if (is.null(.sei)) for (.k in .vi_candidates) if (.k %in% .nm) { .vi <- ', ds, '[[.k]]; break }')
    )
  }

  # Q3c additions: detect whether user requested Egger's regression (funnel
  # plot asymmetry) and/or a funnel plot. JASP keys: funnelPlotAsymmetryTest,
  # funnelPlot. Either alone implies the meta-analysis is run with proper
  # SE \u2014 both are emitted when requested.
  want_egger  <- isTRUE(safe_opt(options, "funnelPlotAsymmetryTest", FALSE))
  want_funnel <- isTRUE(safe_opt(options, "funnelPlot", FALSE))

  body <- c(
    "if (requireNamespace('metafor', quietly=TRUE)) {",
    paste(pre_lines, collapse = "\n"),
    paste0('  rma_args <- list(yi = ', ds, '$`', es, '`, data = ', ds,
           ', method = "', metafor_method, '")'),
    '  if (!is.null(.sei)) rma_args$sei <- .sei else if (!is.null(.vi)) rma_args$vi <- .vi',
    '  rma_model <- do.call(metafor::rma, rma_args)',
    '  s2r_console(rma_model)',
    '  metafor::forest(rma_model)'
  )
  if (want_egger) {
    body <- c(body,
      "  cat('\\n## Regression test for Funnel plot asymmetry (Egger\\'s test)\\n')",
      "  egger_result <- tryCatch(metafor::regtest(rma_model),",
      "    error = function(e) { cat('Egger regtest failed:', e$message, '\\n'); NULL })",
      "  if (!is.null(egger_result)) s2r_console(egger_result)"
    )
  }
  if (want_funnel) {
    body <- c(body,
      "  cat('\\n## Funnel Plot\\n')",
      "  tryCatch(metafor::funnel(rma_model),",
      "    error = function(e) cat('Funnel plot failed:', e$message, '\\n'))"
    )
  }
  body <- c(body,
    "} else {",
    "  message('Install metafor for meta-analysis: install.packages(\"metafor\")')",
    "}"
  )
  paste(body, collapse = "\n")
}

# -----------------------------------------------------------------------------
# PET-PEESE (jaspMetaAnalysis::PetPeese) \u2014 distinct from ClassicalMetaAnalysis
# -----------------------------------------------------------------------------
# JASP's PetPeese analysis runs TWO publication-bias regressions:
#   PET   = metafor::rma(yi=yi, sei=sei, mods=~sei, method="REML")
#           - intercept => bias-corrected effect size estimate
#           - slope on sei => "Test of Publication Bias"
#   PEESE = metafor::rma(yi=yi, sei=sei, mods=~vi,  method="REML")  (vi=sei^2)
#           - intercept => bias-corrected effect size estimate
#           - slope on vi => publication bias slope
#
# JASP options seen on `Acculturation Mismatch.jasp`:
#   measures               = "correlation"
#   transformCorrelationsTo= "fishersZ"     (=> yi=atanh(r), sei=sqrt(1/(n-3)))
#   effectSize             = "r"
#   sampleSize             = "n"
#   effectSizeSe           = ""              (not user-supplied; computed from n)
# Other corpora may instead supply effectSize + effectSizeSe directly (no
# transform). We support both code paths.
#' @keywords internal
map_pet_peese <- function(options, ds) {
  es <- find_es_column(options)
  if (is.null(es)) return("# PET-PEESE: no effect size variable found in options")

  se     <- find_se_column(options)
  n_col  <- safe_opt(options, "sampleSize", NULL)
  measure   <- safe_opt(options, "measures", "")
  transform <- safe_opt(options, "transformCorrelationsTo", "")

  jasp_method <- safe_opt(options, "method", "Restricted ML")
  metafor_method <- switch(jasp_method,
    "Restricted ML"      = "REML",
    "Maximum Likelihood" = "ML",
    "DerSimonian-Laird"  = "DL",
    "Hedges"             = "HE",
    "Hunter-Schmidt"     = "HS",
    "Sidik-Jonkman"      = "SJ",
    "Empirical Bayes"    = "EB",
    "Fixed Effects"      = "FE",
    "Equal Effects"      = "EE",
    "REML")

  # Step 1: build the (yi, sei) pair as local R variables `.yi` and `.sei`.
  # Three input modes, in priority order:
  #   (a) explicit SE column was provided                 => yi = ES, sei = SE
  #   (b) measure=correlation + sampleSize given           => yi = atanh(r),
  #                                                          sei = sqrt(1/(n-3))
  #   (c) fall back to scanning the dataset for sei/vi cols (matches
  #       map_meta_classical fallback so any sane corpus still runs)
  if (!is.null(se) && nzchar(se)) {
    pre_lines <- c(
      paste0('  .yi  <- ', ds, '$`', es, '`'),
      paste0('  .sei <- ', ds, '$`', se, '`')
    )
  } else if (tolower(measure) == "correlation" && !is.null(n_col) && nzchar(n_col)) {
    # Fisher z transform \u2014 JASP default for correlation effect sizes
    pre_lines <- c(
      paste0('  .ri <- ', ds, '$`', es, '`'),
      paste0('  .ni <- ', ds, '$`', n_col, '`'),
      '  .yi  <- atanh(.ri)',
      '  .sei <- sqrt(1 / (.ni - 3))'
    )
  } else {
    pre_lines <- c(
      paste0('  .yi  <- ', ds, '$`', es, '`'),
      '  .sei <- NULL; .vi <- NULL',
      paste0('  .nm  <- names(', ds, ')'),
      '  .se_candidates <- c("sei","se","SE","standard_error","standardError","computed standard error","computed_standard_error")',
      '  .vi_candidates <- c("variance","Variance","VAR","var")',
      paste0('  for (.k in .se_candidates) if (.k %in% .nm) { .sei <- ', ds, '[[.k]]; break }'),
      paste0('  if (is.null(.sei)) for (.k in .vi_candidates) if (.k %in% .nm) { .vi <- ', ds, '[[.k]]; break }'),
      '  if (is.null(.sei) && !is.null(.vi)) .sei <- sqrt(.vi)'
    )
  }

  body <- c(
    "if (requireNamespace('metafor', quietly=TRUE)) {",
    paste(pre_lines, collapse = "\n"),
    '  .vi <- .sei^2',
    '',
    # Plain random-effects MA for context (matches JASP "Mean Estimates" table)
    "  cat('\\n## Plain random-effects meta-analysis (no bias correction)\\n')",
    paste0('  rma_plain <- metafor::rma(yi = .yi, sei = .sei, method = "', metafor_method, '")'),
    '  s2r_console(rma_plain)',
    '',
    # PET = weighted lm(yi ~ sei, weights=1/vi). This is the canonical
    # Egger-style PET formulation used by JASP and gives EXACT JASP numbers
    # for both:
    #   - intercept = "Test of Effect" (bias-corrected estimate; t-test, df=k-2)
    #   - slope on sei = "Test of Publication Bias" (Egger's classical t-test)
    "  cat('\\n## PET regression: weighted lm(yi ~ sei, weights = 1/vi)\\n')",
    "  cat('Intercept = Test of Effect (bias-corrected estimate); slope on sei = Test of Publication Bias.\\n')",
    "  pet_model <- tryCatch(stats::lm(.yi ~ .sei, weights = 1/.vi),",
    "    error = function(e) { cat('PET fit failed:', e$message, '\\n'); NULL })",
    "  if (!is.null(pet_model)) s2r_console(summary(pet_model))",
    '',
    # PEESE = weighted lm(yi ~ vi, weights=1/vi) \u2014 same convention
    "  cat('\\n## PEESE regression: weighted lm(yi ~ vi, weights = 1/vi)\\n')",
    "  cat('Intercept = bias-corrected estimate; slope on vi = publication bias slope.\\n')",
    "  peese_model <- tryCatch(stats::lm(.yi ~ .vi, weights = 1/.vi),",
    "    error = function(e) { cat('PEESE fit failed:', e$message, '\\n'); NULL })",
    "  if (!is.null(peese_model)) s2r_console(summary(peese_model))",
    "} else {",
    "  message('Install metafor for PET-PEESE: install.packages(\"metafor\")')",
    "}"
  )
  paste(body, collapse = "\n")
}

# Translate JASP "hypothesis" key to BayesFactor::ttest.tstat nullInterval / argument.
# JASP values: groupsNotEqual / groupOneGreater / groupTwoGreater / notEqualToTestValue / ...
#' @keywords internal
jasp_hypothesis_to_bf <- function(hyp) {
  hyp <- as.character(hyp)
  switch(hyp,
    "groupOneGreater" = ,
    "greater" = ,
    "plusSided"   = "c(0, Inf)",
    "groupTwoGreater" = ,
    "less" = ,
    "minSided"    = "c(-Inf, 0)",
    # default (two-sided)
    "NULL"
  )
}

map_summary_ttest_bayesian <- function(options, ds, paired = FALSE) {
  t_stat <- safe_opt(options, "tStatistic")
  n1     <- safe_opt(options, "n1Size") %||% safe_opt(options, "sampleSize")
  n2     <- safe_opt(options, "n2Size")
  rscale <- safe_opt(options, "priorWidth", 0.707)
  hyp    <- safe_opt(options, "hypothesis", "groupsNotEqual")

  if (is.null(t_stat) || is.null(n1)) {
    return("# Summary Stats Bayesian T-Test: missing tStatistic or n1Size in options")
  }

  null_interval <- jasp_hypothesis_to_bf(hyp)
  ni_arg <- if (null_interval == "NULL") "" else paste0(", nullInterval = ", null_interval)

  if (paired || is.null(n2)) {
    # Paired: BayesFactor::ttest.tstat(t = ..., n1 = ..., rscale = ...)
    paste0(
      "if (requireNamespace('BayesFactor', quietly=TRUE)) {\n",
      "  bf_result <- BayesFactor::ttest.tstat(\n",
      "    t = ", t_stat, ",\n",
      "    n1 = ", n1, ",\n",
      "    rscale = ", rscale, ",\n",
      "    simple = FALSE", ni_arg, "\n",
      "  )\n",
      "  cat('Bayes factor (BF10):', exp(bf_result$bf), '\\n')\n",
      "  cat('Log-BF10:', bf_result$bf, '\\n')\n",
      "  cat('Properror:', bf_result$properror, '\\n')\n",
      "  print(bf_result)\n",
      "} else {\n",
      "  message('Install BayesFactor: install.packages(\"BayesFactor\")')\n",
      "}"
    )
  } else {
    # Independent: BayesFactor::ttest.tstat(t, n1, n2, rscale)
    paste0(
      "if (requireNamespace('BayesFactor', quietly=TRUE)) {\n",
      "  bf_result <- BayesFactor::ttest.tstat(\n",
      "    t = ", t_stat, ",\n",
      "    n1 = ", n1, ",\n",
      "    n2 = ", n2, ",\n",
      "    rscale = ", rscale, ",\n",
      "    simple = FALSE", ni_arg, "\n",
      "  )\n",
      "  cat('Bayes factor (BF10):', exp(bf_result$bf), '\\n')\n",
      "  cat('Log-BF10:', bf_result$bf, '\\n')\n",
      "  cat('Properror:', bf_result$properror, '\\n')\n",
      "  print(bf_result)\n",
      "} else {\n",
      "  message('Install BayesFactor: install.packages(\"BayesFactor\")')\n",
      "}"
    )
  }
}

map_summary_ttest_bayesian_paired <- function(options, ds) {
  map_summary_ttest_bayesian(options, ds, paired = TRUE)
}

map_summary_ttest_bayesian_is <- function(options, ds) {
  map_summary_ttest_bayesian(options, ds, paired = FALSE)
}

map_summary_binomial_bayesian <- function(options, ds) {
  # P11 fix: JASP's "Bayesian Binomial Test" uses an exact
  # beta-binomial Bayes factor with a Beta(a, b) prior on theta under H1
  # vs a point null at p=test_val under H0. BayesFactor::proportionBF
  # uses a logit-transformed Cauchy prior with rscale='medium', which
  # gives a SUBSTANTIALLY DIFFERENT BF (e.g. 3.464 vs JASP's 1.945 on
  # ReanalysesAll analysis 25 \u2014 a ~78% mismatch).
  #
  # Switch to the analytical Savage-Dickey / beta-binomial form:
  #   m1 = Beta(a + y, b + N - y) / Beta(a, b)   (marginal lik under H1)
  #   m0 = p^y * (1-p)^(N-y)                     (point-null lik under H0)
  #   BF10 = m1 / m0
  # JASP reads the Beta prior parameters from `betaPriorParamA` and
  # `betaPriorParamB` (default both 1 = uniform Beta(1,1) prior).
  #
  # For one-sided hypotheses we restrict the integral to either
  # (test_val, 1] or [0, test_val) using the regularised incomplete beta
  # `pbeta` and divide by the prior mass on that interval.
  successes <- safe_opt(options, "successes")
  failures  <- safe_opt(options, "failures")
  test_val  <- safe_opt(options, "testValue", 0.5)
  hyp       <- safe_opt(options, "hypothesis", "notEqualToTestValue")
  prior_a   <- safe_opt(options, "betaPriorParamA", 1)
  prior_b   <- safe_opt(options, "betaPriorParamB", 1)
  if (is.null(successes) || is.null(failures)) {
    return("# Summary Stats Bayesian Binomial: missing successes or failures in options")
  }

  side <- switch(as.character(hyp),
    "greaterThanTestValue" = ,
    "greater"              = "greater",
    "lessThanTestValue"    = ,
    "less"                 = "less",
    "two.sided"
  )

  paste0(
    "  .y <- ", successes, "\n",
    "  .N <- ", successes, " + ", failures, "\n",
    "  .p0 <- ", test_val, "\n",
    "  .a <- ", prior_a, "\n",
    "  .b <- ", prior_b, "\n",
    "  # Exact beta-binomial Bayes factor (matches JASP).\n",
    "  .log_m1 <- lbeta(.a + .y, .b + .N - .y) - lbeta(.a, .b)\n",
    "  .log_m0 <- .y * log(.p0) + (.N - .y) * log(1 - .p0)\n",
    "  .bf10_2sided <- exp(.log_m1 - .log_m0)\n",
    if (side == "greater") paste0(
      "  # One-sided 'theta > p0' restriction (regularised incomplete beta).\n",
      "  .post_above <- pbeta(.p0, .a + .y, .b + .N - .y, lower.tail = FALSE)\n",
      "  .prior_above <- pbeta(.p0, .a, .b, lower.tail = FALSE)\n",
      "  .bf_one <- .bf10_2sided * (.post_above / .prior_above)\n",
      "  cat('Bayes factor (BF10, one-sided theta > ', .p0, '): ', .bf_one, '\\n', sep = '')\n",
      "  cat('Bayes factor (BF10, two-sided): ', .bf10_2sided, '\\n', sep = '')\n"
    ) else if (side == "less") paste0(
      "  .post_below <- pbeta(.p0, .a + .y, .b + .N - .y, lower.tail = TRUE)\n",
      "  .prior_below <- pbeta(.p0, .a, .b, lower.tail = TRUE)\n",
      "  .bf_one <- .bf10_2sided * (.post_below / .prior_below)\n",
      "  cat('Bayes factor (BF10, one-sided theta < ', .p0, '): ', .bf_one, '\\n', sep = '')\n",
      "  cat('Bayes factor (BF10, two-sided): ', .bf10_2sided, '\\n', sep = '')\n"
    ) else paste0(
      "  cat('Bayes factor (BF10, two-sided): ', .bf10_2sided, '\\n', sep = '')\n"
    ),
    "  cat('Observed proportion: ', .y / .N, '\\n', sep = '')\n",
    "  cat('Successes: ', .y, '   N: ', .N, '   Test value: ', .p0,\n",
    "      '   Prior: Beta(', .a, ', ', .b, ')\\n', sep = '')\n"
  )
}

map_robust_bayesian_meta <- function(options, ds) {
  # JASP "Robust Bayesian Meta-Analysis" -> RoBMA::RoBMA().
  # Required inputs: effect-size column, standard-error column, and an effect-size
  # family (Fisher's z, Cohen's d, log OR, ...). JASP uses different keys across
  # versions; we tolerate the common shapes.
  es_col <- safe_opt(options, "effectSize") %||% safe_opt(options, "inputES") %||%
            find_es_column(options)
  se_col <- safe_opt(options, "effectSizeStandardError") %||%
            safe_opt(options, "effectSizeSe") %||% safe_opt(options, "inputSE") %||%
            safe_opt(options, "standardError") %||% find_se_column(options)
  measure <- safe_opt(options, "effectSizeMeasure") %||%
             safe_opt(options, "measures") %||% "fishersZ"
  if (is.list(measure) && length(measure) >= 1) measure <- as.character(measure[[1]])
  measure <- as.character(measure)

  if (is.null(es_col) || is.null(se_col)) {
    return(paste0("# Robust Bayesian Meta-Analysis: missing effect-size or standard-error\n",
                  "# column in JASP options (effectSize='", es_col,
                  "', se='", se_col, "'). Check the .jasp options."))
  }

  # Map JASP measure to a RoBMA prior_scale family.
  measure_arg <- switch(tolower(measure),
    "fisherszt" = ,
    "fishersz" = ,
    "zcor"     = "fishers_z",
    "correlation" = ,
    "cor"      = "correlation",
    "cohensd"  = ,
    "smd"      = "cohens_d",
    "logoddsratio" = ,
    "logor"    = "log_odds_ratio",
    "logriskratio" = ,
    "logrr"    = "log_risk_ratio",
    "fishers_z"
  )

  # RoBMA defaults reproduce the "RoBMA-PSMA" preset (see ?RoBMA::RoBMA):
  #   priors_effect      = list(default normal(0,1), null spike(0))
  #   priors_heterogeneity = list(default invgamma(1,0.15), null spike(0))
  #   priors_bias        = list(weightfunction(steps=c(.05),alt=greater), PET, PEESE)
  # This matches JASP's "Robust Bayesian Meta-Analysis" PSMA defaults.
  # We additionally try to detect a runtime JAGS-load failure: requireNamespace
  # already returns FALSE when .onLoad fails, but we wrap the actual fit in a
  # tryCatch so a JAGS sampler error still falls through to metaBMA.
  paste0(
    "robma_ok <- FALSE\n",
    "if (requireNamespace('RoBMA', quietly=TRUE)) {\n",
    "  .y_col <- ", ds, "[[\"", es_col, "\"]]\n",
    "  .se_col <- ", ds, "[[\"", se_col, "\"]]\n",
    "  if (is.null(.y_col) || is.null(.se_col)) {\n",
    "    message('Robust Bayesian Meta-Analysis: required columns not found in data.')\n",
    "  } else {\n",
    "    robma_fit <- tryCatch(\n",
    "      RoBMA::RoBMA(\n",
    "        d  = .y_col,\n",
    "        se = .se_col,\n",
    "        prior_scale = '", measure_arg, "',\n",
    "        seed = 1,\n",
    "        parallel = FALSE\n",
    "      ),\n",
    "      error = function(e) { message('RoBMA fit failed: ', conditionMessage(e)); NULL }\n",
    "    )\n",
    "    if (!is.null(robma_fit)) {\n",
    "      robma_ok <- TRUE\n",
    "      cat('## Robust Bayesian Meta-Analysis (RoBMA-PSMA)\\n')\n",
    "      s2r_console(summary(robma_fit))\n",
    "      cat('\\n## Inclusion Bayes factors:\\n')\n",
    "      print(robma_fit$inference)\n",
    "    }\n",
    "  }\n",
    "}\n",
    "if (!robma_ok && requireNamespace('metaBMA', quietly=TRUE)) {\n",
    "  # Fallback: metaBMA::meta_bma is a related (but simpler) Bayesian model average.\n",
    "  # NOTE: this is NOT equivalent to RoBMA-PSMA \u2014 it lacks PET-PEESE / selection-model\n",
    "  # bias components \u2014 but produces a comparable averaged effect estimate.\n",
    "  message('RoBMA unavailable or failed at runtime; falling back to metaBMA::meta_bma() approximation.')\n",
    # The substituted engine must be named IN THE REPORT. message() is
    # swallowed by the generated setup chunk (message = FALSE), so before this
    # the page showed a 'Robust Bayesian Meta-Analysis' section carrying
    # metaBMA numbers with no indication a different method produced them
    # (2026-08-04 Sonnet canary audit on the Acculturation item).
    "  cat('## Bayesian Model Averaging (metaBMA fallback \u2014 NOT RoBMA-PSMA)\\n\\n')\n",
    "  cat('> **Engine substituted.** RoBMA was unavailable or its fit failed, so these\\n')\n",
    "  cat('> results come from `metaBMA::meta_bma()`, a plain Bayesian model average\\n')\n",
    "  cat('> **without** the PET-PEESE / selection-model publication-bias components of\\n')\n",
    "  cat('> RoBMA-PSMA. The pooled estimate and Bayes factors are therefore NOT\\n')\n",
    "  cat(\"> comparable to JASP's RoBMA output. Install RoBMA to reproduce it.\\n\\n\")\n",
    "  .y_col <- ", ds, "[[\"", es_col, "\"]]\n",
    "  .se_col <- ", ds, "[[\"", se_col, "\"]]\n",
    "  bma_fit <- metaBMA::meta_bma(y = .y_col, SE = .se_col, silent_stan = TRUE)\n",
    "  s2r_console(bma_fit)\n",
    "} else if (!robma_ok) {\n",
    "  message('Install RoBMA for Robust Bayesian Meta-Analysis: install.packages(\"RoBMA\")')\n",
    "  cat('## Robust Bayesian Meta-Analysis \u2014 not run\\n\\n')\n",
    "  cat('> The RoBMA package is not installed, so this analysis produced no results.\\n\\n')\n",
    "}"
  )
}

map_selection_models <- function(options, ds) {
  # JASP "Selection Models" (publication bias), fitted through
  # weightr::weightfunct -- the engine JASP itself uses. The table layout,
  # the joining of sparse p-value intervals, and the observed-information SEs
  # are all handled by s2r_selection_models() in rmd_generator.R; see the long
  # comment there for the four conventions that must ALL be right, and why an
  # earlier metafor/Fisher-z/REML rendering reported an adjusted random-effects
  # p of .100 where JASP reports .055.
  measures <- safe_opt(options, "measures", "correlation")
  if (is.list(measures) && length(measures) >= 1) measures <- as.character(measures[[1]])
  measure <- as.character(measures)

  # Tolerate both old (inputES/inputSE/inputN/cutoffsPVal/selectionTwosided) and
  # newer (effectSize/effectSizeSe/sampleSize/modelPValueCutoffs/modelTwoSidedSelection)
  # JASP option-name conventions.
  es_col <- safe_opt(options, "inputES") %||% safe_opt(options, "effectSize") %||% find_es_column(options)
  se_col <- safe_opt(options, "inputSE") %||% safe_opt(options, "effectSizeSe") %||%
            safe_opt(options, "standardError") %||% find_se_column(options)
  n_col  <- safe_opt(options, "inputN") %||% safe_opt(options, "sampleSize")
  cutoffs_str <- safe_opt(options, "cutoffsPVal") %||%
                 safe_opt(options, "modelPValueCutoffs", "(.025)")

  # Parse "(.05, .10)" -> c(0.05, 0.10).
  nums <- regmatches(as.character(cutoffs_str),
                     gregexpr("0?\\.[0-9]+|[0-9]*\\.?[0-9]+", as.character(cutoffs_str)))[[1]]
  if (length(nums) == 0) nums <- c("0.025")
  num_vals <- suppressWarnings(as.numeric(nums))
  num_vals <- num_vals[!is.na(num_vals)]
  if (length(num_vals) == 0) num_vals <- c(0.025)

  twosided <- isTRUE(safe_opt(options, "selectionTwosided") %||%
                     safe_opt(options, "modelTwoSidedSelection", TRUE))

  # JASP convention: when "two-sided selection" is checked (the default), the
  # user-entered p-value cutoffs are treated as TWO-SIDED, but the underlying
  # weightr/metafor selection model expects ONE-SIDED p-cutoffs. JASP halves
  # the user-entered value internally (see jaspMetaAnalysis SelectionModels.R),
  # so e.g. "(.05, .10)" with twoSided=TRUE -> one-sided c(0.025, 0.05).
  # Mirror that here.
  if (twosided) {
    one_sided <- num_vals / 2
  } else {
    one_sided <- num_vals
  }
  one_sided <- sort(unique(one_sided))
  # Format each cutoff independently: format() on a vector pads to a common
  # width, which would emit c(0.025, 0.050).
  cutoffs_code <- paste0("c(", paste(vapply(one_sided, format, character(1),
                                            scientific = FALSE),
                                     collapse = ", "), ")")

  # JASP joins p-value intervals holding too few effect sizes before fitting;
  # which cutoffs survive depends on the DATA, so the join happens at render
  # time inside s2r_selection_models().
  auto_join <- isTRUE(safe_opt(options, "modelAutomaticallyJoinPValueIntervals", TRUE))

  # transformCorrelationsTo drives the ANALYSIS SCALE, not just the display.
  # "cohensD" (JASP's default for correlations) means the weight-function model
  # is fitted on Cohen's d and only the printed table is back-transformed to rho.
  transform_to <- tolower(as.character(
    safe_opt(options, "transformCorrelationsTo", "cohensD")))

  # Build effect/variance derivation. We support correlation->Fisher's z and
  # generic yi/vi (already-converted) cases.
  back_tf <- "none"
  derive_block <- if (tolower(measure) %in% c("correlation", "cor", "zcor", "fisher")) {
    if (!is.null(es_col) && !is.null(n_col)) {
      if (transform_to %in% c("cohensd", "cohens_d", "d")) {
        # JASP fits the weight-function model on Cohen's d and back-transforms
        # only for display. `n` is TOTAL N and the variance below assumes two
        # equal-sized groups -- the convention JASP uses for correlations.
        back_tf <- "cohensD_to_r"
        paste0(
          "  # transformCorrelationsTo = 'cohensD': fit on d, report rho.\n",
          "  # d = 2r/sqrt(1-r^2);  v = 4/n + d^2/(2n)   (n = total N)\n",
          "  .ri <- ", ds, "[[\"", es_col, "\"]]\n",
          "  .ni <- ", ds, "[[\"", n_col, "\"]]\n",
          "  .di <- 2 * .ri / sqrt(1 - .ri^2)\n",
          "  .yi <- .di\n",
          "  .vi <- 4 / .ni + .di^2 / (2 * .ni)\n"
        )
      } else {
        paste0(
          "  # Convert correlations to Fisher's z (variance = 1/(n-3))\n",
          "  .ri <- ", ds, "[[\"", es_col, "\"]]\n",
          "  .ni <- ", ds, "[[\"", n_col, "\"]]\n",
          "  .yi <- atanh(.ri)\n",
          "  .vi <- 1 / (.ni - 3)\n"
        )
      }
    } else if (!is.null(es_col) && !is.null(se_col)) {
      paste0(
        "  .yi <- ", ds, "[[\"", es_col, "\"]]\n",
        "  .se <- ", ds, "[[\"", se_col, "\"]]\n",
        "  .vi <- .se^2\n"
      )
    } else {
      return("# Selection Models: could not determine effect/sample-size columns from JASP options")
    }
  } else {
    # Default: assume es_col is a yi-like column and se_col is either SE or variance
    if (is.null(es_col)) {
      return("# Selection Models: no effect-size column found in JASP options")
    }
    se_block <- if (!is.null(se_col)) {
      paste0(
        "  .se_raw <- ", ds, "[[\"", se_col, "\"]]\n",
        "  .vi <- if (tolower(\"", se_col, "\") %in% c(\"vi\",\"var\",\"variance\",\"v\")) .se_raw else .se_raw^2\n"
      )
    } else {
      paste0(
        "  .vi <- if (\"vi\" %in% names(", ds, ")) ", ds, "$vi",
        " else if (\"sei\" %in% names(", ds, ")) ", ds, "$sei^2",
        " else if (\"se\" %in% names(", ds, ")) ", ds, "$se^2",
        " else NA\n"
      )
    }
    paste0("  .yi <- ", ds, "[[\"", es_col, "\"]]\n", se_block)
  }

  # JASP shows BOTH a Fixed-Effects and a Random-Effects estimates table by
  # default (inferenceFixedEffectsMeanEstimatesTable /
  # inferenceRandomEffectsMeanEstimatesTable). s2r_selection_models() emits both,
  # the Test of Publication Bias, and JASP's "cutoffs actually used" footnote.
  #
  # The one-sided ('greater') direction is implicit: the two-sided cutoffs were
  # halved above, so the step function runs on one-sided p-values.
  paste0(
    derive_block,
    "s2r_selection_models(.yi, .vi, cutoffs = ", cutoffs_code,
    ", auto_join = ", if (auto_join) "TRUE" else "FALSE",
    ", back_transform = \"", back_tf, "\")\n"
  )
}

map_meta_bayesian <- function(options, ds) {
  # JASP "Bayesian Meta-Analysis" \u2014 fits a Bayesian model with default priors.
  # Use metaBMA::meta_bma() (model-averaged across 4 models: H0/H1 x FE/RE) as the
  # primary backend; falls back to bayesmeta if metaBMA isn't available.
  es <- safe_opt(options, "effectSize")
  se_or_var <- safe_opt(options, "standardError")
  if (is.null(es)) es <- find_es_column(options)
  if (is.null(se_or_var)) se_or_var <- find_se_column(options)
  if (is.null(es)) {
    return("# Bayesian Meta-Analysis: no effect size column found in JASP options")
  }

  # JASP often stores variance (column literally named 'vi'), not SE. We can't
  # reliably tell from the option alone \u2014 sniff the data at runtime.
  se_resolution <- if (!is.null(se_or_var)) {
    paste0(
      "  # Try the named column as SE; if its values look like variances ",
      "(the JASP data\n",
      "  # often uses 'vi'), convert to SE = sqrt(var).\n",
      "  .se_raw <- ", ds, "[[\"", se_or_var, "\"]]\n",
      "  .se_col <- if (!is.null(.se_raw) && all(.se_raw < 0.5, na.rm=TRUE) && ",
      "tolower(\"", se_or_var, "\") %in% c(\"vi\",\"var\",\"variance\",\"v\")) ",
      "sqrt(.se_raw) else .se_raw\n"
    )
  } else {
    paste0(
      "  # Auto-detect SE/variance column\n",
      "  .se_col <- if (\"sei\" %in% names(", ds, ")) ", ds, "$sei",
      " else if (\"se\" %in% names(", ds, ")) ", ds, "$se",
      " else if (\"SE\" %in% names(", ds, ")) ", ds, "$SE",
      " else if (\"vi\" %in% names(", ds, ")) sqrt(", ds, "$vi)",
      " else NULL\n"
    )
  }

  paste0(
    "if (requireNamespace('metaBMA', quietly=TRUE)) {\n",
    se_resolution,
    "  .y_col <- ", ds, "[[\"", es, "\"]]\n",
    "  bma_fit <- metaBMA::meta_bma(\n",
    "    y = .y_col,\n",
    "    SE = .se_col,\n",
    "    d = metaBMA::prior('cauchy', c(location = 0, scale = 0.707)),\n",
    "    silent_stan = TRUE\n",
    "  )\n",
    "  s2r_console(bma_fit)\n",
    "  cat('\\n## Inclusion Bayes factors:\\n')\n",
    "  print(bma_fit$inclusion)\n",
    "} else if (requireNamespace('bayesmeta', quietly=TRUE)) {\n",
    se_resolution,
    "  .y_col <- ", ds, "[[\"", es, "\"]]\n",
    "  bm_fit <- bayesmeta::bayesmeta(y = .y_col, sigma = .se_col,\n",
    "    labels = if (\"study\" %in% names(", ds, ")) as.character(", ds, "$study) else NULL)\n",
    "  s2r_console(summary(bm_fit))\n",
    "} else {\n",
    "  message('Install metaBMA for Bayesian meta-analysis: install.packages(\"metaBMA\")')\n",
    "}"
  )
}

map_effect_size <- function(options, ds) {
  # JASP's "Effect Size Computation" maps directly onto metafor::escalc().
  # Extract the chosen measure from effectSizeType[[1]]$effectSize, then read the
  # column-name fields out of variables[[1]] (each variable is a per-row spec).
  esc_type <- safe_opt(options, "effectSizeType")
  measure <- "ZCOR"  # default \u2014 Fisher's z is the most common JASP default
  if (is.list(esc_type) && length(esc_type) >= 1) {
    e1 <- esc_type[[1]]
    if (is.list(e1) && !is.null(e1[["effectSize"]])) {
      m <- e1[["effectSize"]]
      if (is.list(m) && !is.null(m[["value"]])) m <- m[["value"]]
      if (length(m) >= 1) measure <- as.character(m[[1]])
    }
  }

  vars <- safe_opt(options, "variables")
  v1 <- if (is.list(vars) && length(vars) >= 1) vars[[1]] else list()

  get_col <- function(key) {
    val <- v1[[key]]
    if (is.list(val) && !is.null(val[["value"]])) val <- val[["value"]]
    if (is.null(val) || length(val) == 0) return(NULL)
    s <- as.character(val[[1]])
    if (!nzchar(s) || s == "#") return(NULL)
    s
  }

  # Build escalc args based on the selected measure family.
  # We cover the common JASP cases; for niche cases we emit a generic fallback.
  cols <- list()
  m_upper <- toupper(measure)
  if (m_upper %in% c("ZCOR", "COR", "UCOR")) {
    ri <- get_col("correlation"); ni <- get_col("sampleSize")
    if (!is.null(ri) && !is.null(ni)) {
      cols <- list(ri = ri, ni = ni)
    }
  } else if (m_upper %in% c("SMD", "SMDH", "ROM", "MD", "CVR", "VR", "SMCR", "SMCC")) {
    m1 <- get_col("meanGroup1"); m2 <- get_col("meanGroup2")
    sd1 <- get_col("sdGroup1"); sd2 <- get_col("sdGroup2")
    n1 <- get_col("sampleSizeGroup1"); n2 <- get_col("sampleSizeGroup2")
    if (!is.null(m1) && !is.null(m2) && !is.null(sd1) && !is.null(sd2) &&
        !is.null(n1) && !is.null(n2)) {
      cols <- list(m1i = m1, m2i = m2, sd1i = sd1, sd2i = sd2, n1i = n1, n2i = n2)
    }
  } else if (m_upper %in% c("RR", "OR", "RD", "AS", "PETO")) {
    e1c <- get_col("eventsGroup1"); e2c <- get_col("eventsGroup2")
    n1 <- get_col("sampleSizeGroup1"); n2 <- get_col("sampleSizeGroup2")
    if (!is.null(e1c) && !is.null(e2c) && !is.null(n1) && !is.null(n2)) {
      cols <- list(ai = e1c, n1i = n1, ci = e2c, n2i = n2)
    }
  } else if (m_upper %in% c("PR", "PLN", "PLO", "PAS", "PFT", "PROP")) {
    xi <- get_col("events"); ni <- get_col("sampleSize")
    if (!is.null(xi) && !is.null(ni)) {
      cols <- list(xi = xi, ni = ni)
    }
  }

  if (length(cols) == 0) {
    return(paste0("# Effect Size Computation: could not infer column mapping for measure '",
                  measure, "' from JASP options.\n",
                  "# Use metafor::escalc() manually with the appropriate yi/sei columns.\n",
                  "if (requireNamespace('metafor', quietly=TRUE)) {\n",
                  "  message('Effect size measure: ", measure, "')\n",
                  "}"))
  }

  arg_lines <- vapply(names(cols), function(k) {
    paste0("    ", k, " = ", ds, "[[\"", cols[[k]], "\"]]")
  }, character(1))

  paste0(
    "if (requireNamespace('metafor', quietly=TRUE)) {\n",
    "  esc <- metafor::escalc(\n",
    "    measure = \"", measure, "\",\n",
    paste(arg_lines, collapse = ",\n"), ",\n",
    "    data = ", ds, ")\n",
    "  print(esc)\n",
    "  cat('\\n## Summary of computed effect sizes:\\n')\n",
    "  print(summary(esc))\n",
    "} else {\n",
    "  message('Install metafor for effect size computation: install.packages(\"metafor\")')\n",
    "}"
  )
}

map_funnel_plot <- function(options, ds) {
  es <- find_es_column(options)
  se <- find_se_column(options)
  if (is.null(es)) return("# Funnel Plot: no effect size variable found")

  # P5 fix: same NSE-in-rma() issue as map_meta_classical \u2014 pre-compute.
  if (!is.null(se)) {
    pre_lines <- c(
      paste0('  .sei <- ', ds, '$`', se, '`'),
      '  .vi  <- NULL'
    )
  } else {
    pre_lines <- c(
      '  .sei <- NULL; .vi <- NULL',
      paste0('  .nm  <- names(', ds, ')'),
      '  .se_candidates <- c("sei","se","SE","standard_error","standardError","computed standard error","computed_standard_error")',
      '  .vi_candidates <- c("vi","variance","Variance","VAR","var")',
      paste0('  for (.k in .se_candidates) if (.k %in% .nm) { .sei <- ', ds, '[[.k]]; break }'),
      paste0('  if (is.null(.sei)) for (.k in .vi_candidates) if (.k %in% .nm) { .vi <- ', ds, '[[.k]]; break }')
    )
  }

  paste0("if (requireNamespace('metafor', quietly=TRUE)) {\n",
         paste(pre_lines, collapse = "\n"), "\n",
         '  rma_args <- list(yi = ', ds, '$`', es, '`, data = ', ds, ')\n',
         '  if (!is.null(.sei)) rma_args$sei <- .sei else if (!is.null(.vi)) rma_args$vi <- .vi\n',
         '  rma_model <- do.call(metafor::rma, rma_args)\n',
         "  metafor::funnel(rma_model)\n",
         "} else {\n",
         "  message('Install metafor for funnel plots')\n",
         "}")
}

map_sem <- function(options, ds) {
  "if (requireNamespace('lavaan', quietly=TRUE)) {\n  # SEM model \u2014 requires manual model specification\n  # model <- ' factor1 =~ x1 + x2 + x3 '\n  # fit <- lavaan::sem(model, data = data)\n  # summary(fit, fit.measures = TRUE)\n  message('SEM: specify model syntax in lavaan format')\n} else {\n  message('Install lavaan for SEM: install.packages(\"lavaan\")')\n}"
}

map_mixed_lmm <- function(options, ds) {
  dep <- safe_opt(options, "dependent")
  if (is.null(dep)) return("# Mixed Model: no dependent variable")
  paste0("if (requireNamespace('lme4', quietly=TRUE)) {\n",
         "  # Mixed-effects linear model\n",
         '  # model <- lme4::lmer(', dep, ' ~ fixed_effects + (1 | random_factor), data = ', ds, ')\n',
         "  # summary(model)\n",
         "  message('Mixed Model: specify formula with fixed and random effects')\n",
         "} else {\n",
         "  message('Install lme4: install.packages(\"lme4\")')\n",
         "}")
}

map_icc <- function(options, ds) {
  vars <- safe_opt(options, "variables")
  if (is.null(vars)) return("# ICC: no variables specified")
  paste0("if (requireNamespace('psych', quietly=TRUE)) {\n",
         "  icc_result <- psych::ICC(", ds, "[, ", make_jmv_vars(vars), "])\n",
         "  print(icc_result)\n",
         "} else {\n",
         "  message('Install psych for ICC: install.packages(\"psych\")')\n",
         "}")
}

map_reliability_bayesian <- function(options, ds) {
  vars <- safe_opt(options, "variables")
  if (is.null(vars)) return("# Bayesian Reliability: no variables specified")
  paste0("# Frequentist reliability as approximation\n",
         "jmv::reliability(\n",
         "  data = ", ds, ",\n",
         "  vars = ", make_jmv_vars(vars), ",\n",
         "  alphaScale = TRUE, omegaScale = TRUE\n",
         ")\n",
         "if (requireNamespace('psych', quietly=TRUE)) {\n",
         "  cat('\\nMcDonald omega (psych):\\n')\n",
         "  psych::omega(", ds, "[, c(", paste0('"', vars, '"', collapse = ", "), ")])\n",
         "}")
}

map_sem_reliability <- function(options, ds) {
  vars <- safe_opt(options, "variables")
  if (is.null(vars)) return("# SEM Reliability: no variables specified")
  paste0("if (requireNamespace('psych', quietly=TRUE)) {\n",
         "  cat('Standard Error of Measurement:\\n')\n",
         "  alpha_result <- psych::alpha(", ds, "[, c(", paste0('"', vars, '"', collapse = ", "), ")])\n",
         "  print(alpha_result)\n",
         "} else {\n",
         "  message('Install psych for reliability analysis')\n",
         "}")
}

# =============================================================================
# BAIN MAPPERS (Bayesian Informative Testing \u2014 use BayesFactor equivalents)
# =============================================================================

map_bain_ttest_is <- function(options, ds) {
  vars <- safe_opt(options, "variables")
  group <- safe_opt(options, "groupingVariable")
  if (is.null(vars) || is.null(group)) return("# Bain T-Test IS: missing variables or group")
  paste0("# Bayesian Informative T-Test (Bain approach \u2014 using BayesFactor)\n",
         map_ttest_bayesian_is(options, ds))
}

map_bain_anova <- function(options, ds) {
  dep <- safe_opt(options, "dependent")
  factors <- safe_opt(options, "fixedFactors")
  if (is.null(dep) || is.null(factors)) return("# Bain ANOVA: missing variables")
  paste0("# Bayesian Informative ANOVA (Bain approach \u2014 using jmv ANOVA + BayesFactor)\n",
         map_anova(options, ds), "\n\n",
         "# Bayesian test\n",
         map_anova_bayesian(options, ds))
}

map_bain_regression <- function(options, ds) {
  paste0("# Bayesian Informative Regression (Bain approach \u2014 using BayesFactor)\n",
         map_regression_bayesian(options, ds))
}

map_bain_ancova <- function(options, ds) {
  paste0("# Bayesian Informative ANCOVA (Bain approach \u2014 using BayesFactor)\n",
         map_ancova_bayesian(options, ds))
}

# =============================================================================
# TIER 4: NEWLY ADDED MAPPERS (Network, Process, QC, Plots, Audit)
# =============================================================================

map_network_analysis <- function(options, ds) {
  vars <- safe_opt(options, "variables")
  if (is.null(vars)) return("# Network Analysis: no variables specified")
  paste0("if (requireNamespace('qgraph', quietly=TRUE)) {\n",
         "  # Estimate network using EBICglasso\n",
         "  net_data <- ", ds, "[, ", make_jmv_vars(vars), "]\n",
         "  net_data <- net_data[complete.cases(net_data), ]\n",
         "  cor_mat <- cor(net_data, use = 'pairwise.complete.obs')\n",
         "  network <- qgraph::EBICglasso(cor_mat, n = nrow(net_data))\n",
         "  qgraph::qgraph(network, layout = 'spring',\n",
         "    labels = colnames(cor_mat), vsize = 6)\n",
         "  # Centrality measures\n",
         "  cent <- qgraph::centrality_auto(qgraph::qgraph(network, DoNotPlot=TRUE))\n",
         "  cat('\\nCentrality Measures:\\n')\n",
         "  print(round(cent$node.centrality, 3))\n",
         "} else {\n",
         "  message('Install qgraph for network analysis: install.packages(\"qgraph\")')\n",
         "}")
}

map_process_mediation <- function(options, ds) {
  dep <- safe_opt(options, "dependent")
  covs <- safe_opt(options, "covariates")
  mediators <- safe_opt(options, "mediators")
  if (is.null(dep)) return("# Process/Mediation: no dependent variable")
  # Build lavaan mediation model
  code <- "if (requireNamespace('lavaan', quietly=TRUE)) {\n"
  if (!is.null(mediators) && !is.null(covs) && length(covs) > 0) {
    iv <- covs[1]
    med <- if (!is.null(mediators) && length(mediators) > 0) mediators[1] else "mediator"
    code <- paste0(code,
      "  model <- '\n",
      "    # Direct effect\n",
      "    ", dep, " ~ c*", iv, "\n",
      "    # Mediation path\n",
      "    ", med, " ~ a*", iv, "\n",
      "    ", dep, " ~ b*", med, "\n",
      "    # Indirect effect\n",
      "    indirect := a*b\n",
      "    total := c + a*b\n",
      "  '\n",
      "  fit <- lavaan::sem(model, data = ", ds, ")\n",
      "  summary(fit, standardized = TRUE, ci = TRUE)\n")
  } else {
    code <- paste0(code,
      "  message('Mediation model: specify predictor, mediator, and outcome variables')\n")
  }
  code <- paste0(code,
    "} else {\n",
    "  message('Install lavaan for mediation: install.packages(\"lavaan\")')\n",
    "}")
  code
}

map_quality_control <- function(options, ds) {
  "if (requireNamespace('qcc', quietly=TRUE)) {\n  # Quality control chart\n  # Specify measurement and grouping variables\n  message('Quality control analysis: use qcc::qcc(data, type=\"xbar\") or type=\"R\"')\n} else {\n  message('Install qcc for quality control: install.packages(\"qcc\")')\n}"
}

map_plot_builder <- function(options, ds) {
  vars <- safe_opt(options, "variables") %||% safe_opt(options, "xAxis")
  paste0("# JASP Plot Builder \u2014 generating ggplot2 equivalent\n",
         "library(ggplot2)\n",
         "if (ncol(", ds, ") >= 2) {\n",
         "  p <- ggplot(", ds, ", aes(x = ", ds, "[[1]], y = ", ds, "[[2]])) +\n",
         "    geom_point() + theme_minimal() +\n",
         "    labs(x = names(", ds, ")[1], y = names(", ds, ")[2])\n",
         "  print(p)\n",
         "}")
}

map_audit <- function(options, ds) {
  "# Audit/Evaluation analysis\n# For basic Bayesian evaluation, using BayesFactor:\nif (requireNamespace('BayesFactor', quietly=TRUE)) {\n  message('Audit evaluation: use BayesFactor::proportionBF() for proportion testing')\n} else {\n  message('Install BayesFactor for audit evaluation')\n}"
}

map_bain_sem <- function(options, ds) {
  # JASP "Bain SEM" \u2014 fit a lavaan model from $syntax$modelOriginal, then test
  # informative hypotheses (in $model) with bain::bain().
  # Access syntax directly without safe_opt (which unwraps {types,value}) \u2014 the
  # syntax field is a complex object whose modelOriginal/value entries we want.
  syntax <- options[["syntax"]]
  lavaan_model <- NULL
  if (is.list(syntax)) {
    lavaan_model <- syntax[["modelOriginal"]]
    if (is.null(lavaan_model)) lavaan_model <- syntax[["model"]]
  }
  if (is.null(lavaan_model) || !nzchar(lavaan_model)) {
    return("# Bain SEM: no lavaan model syntax found in JASP options")
  }
  bain_hypotheses <- safe_opt(options, "model", "")
  if (is.null(bain_hypotheses)) bain_hypotheses <- ""
  bain_hypotheses <- as.character(bain_hypotheses)

  fixed_factors <- safe_opt(options, "fixedFactors")
  group_var <- NULL
  if (is.list(fixed_factors) && !is.null(fixed_factors[["value"]])) {
    val <- fixed_factors[["value"]]
    if (length(val) > 0 && nzchar(val[[1]])) group_var <- as.character(val[[1]])
  } else if (is.character(fixed_factors) && length(fixed_factors) > 0 &&
             nzchar(fixed_factors[1])) {
    group_var <- fixed_factors[1]
  }

  # Decide CFA vs SEM vs multi-group SEM.
  has_factor   <- grepl("=~", lavaan_model, fixed = TRUE)
  has_regress  <- grepl("(?<!=)~", lavaan_model, perl = TRUE)
  # P9 fix: for CFA we use std.lv = TRUE so the first indicator is NOT
  # auto-fixed to 1; this makes ALL loadings free parameters that bain can
  # see \u2014 matching JASP's hypothesis like "A=~Ab > .6".
  fit_call <- if (!is.null(group_var)) {
    paste0("lavaan::sem(.lavaan_model, data = ", ds,
           ", group = \"", group_var, "\", std.lv = TRUE)")
  } else if (has_factor && !has_regress) {
    paste0("lavaan::cfa(.lavaan_model, data = ", ds, ", std.lv = TRUE)")
  } else if (has_factor) {
    paste0("lavaan::sem(.lavaan_model, data = ", ds, ", std.lv = TRUE)")
  } else {
    paste0("lavaan::sem(.lavaan_model, data = ", ds, ")")
  }

  # Escape model syntax for embedding in R string literal.
  esc_model <- gsub("\\\\", "\\\\\\\\", lavaan_model)
  esc_model <- gsub("\"", "\\\\\"", esc_model)
  esc_model <- gsub("\n", "\\\\n", esc_model)

  esc_hyp <- gsub("\\\\", "\\\\\\\\", bain_hypotheses)
  esc_hyp <- gsub("\"", "\\\\\"", esc_hyp)
  esc_hyp <- gsub("\n", "\\\\n", esc_hyp)

  # P9 fix: emit a runtime hypothesis-name rewriter that maps JASP's
  # hypothesis tokens to lavaan's actual parameter names. JASP uses
  # operator notation like `A=~Ab`, `A~B`, `postnumb~prenumb.1`, while
  # lavaan exposes parameters with no suffix (single-group) or with
  # group-specific labels in parTable. The rewriter:
  #   1. Pulls free-parameter labels from parTable(fit) (lhs op rhs).
  #   2. For multi-group fits, also builds {label}.1, {label}.2 forms
  #      that JASP uses, mapped to lavaan's per-group labels.
  #   3. Walks the JASP hypothesis string, finds tokens with =~ / ~~ / ~,
  #      and rewrites tokens that don't appear in lavaan's labels but
  #      DO appear after stripping a `.N` suffix, mapping them to the
  #      group-N variant lavaan actually uses.
  paste0(
    "if (requireNamespace('lavaan', quietly=TRUE)) {\n",
    "  .lavaan_model <- \"", esc_model, "\"\n",
    "  cat('## lavaan model:\\n', .lavaan_model, '\\n\\n', sep='')\n",
    "  fit <- ", fit_call, "\n",
    "  s2r_console(summary(fit, standardized = TRUE, fit.measures = TRUE))\n",
    if (nzchar(bain_hypotheses)) paste0(
      "  if (requireNamespace('bain', quietly=TRUE)) {\n",
      "    .hypotheses <- \"", esc_hyp, "\"\n",
      "    # Build a JASP -> lavaan parameter-name lookup from parTable(fit).\n",
      "    # bain on lavaan uses these conventions:\n",
      "    #   single-group: token is `lhs op rhs` (e.g. A=~Al)\n",
      "    #   multi-group : token is `lhs op rhs .G` (e.g. postnumb~prenumb.1)\n",
      "    # JASP already uses both forms, so the rewrite only kicks in when a\n",
      "    # token is missing \u2014 typically because the first indicator was\n",
      "    # auto-fixed by lavaan (we work around that by setting std.lv=TRUE\n",
      "    # above). This block remains as a defensive fallback.\n",
      "    .pt <- lavaan::parTable(fit)\n",
      "    .pt <- .pt[.pt$free > 0, , drop = FALSE]\n",
      "    .has_group <- !is.null(.pt$group) && length(unique(.pt$group)) > 1\n",
      "    .lav_names <- if (.has_group) {\n",
      "      paste0(.pt$lhs, .pt$op, .pt$rhs, '.', .pt$group)\n",
      "    } else {\n",
      "      paste0(.pt$lhs, .pt$op, .pt$rhs)\n",
      "    }\n",
      "    .rewrite_token <- function(tok) {\n",
      "      # Already valid for the current lavaan fit? leave it.\n",
      "      if (tok %in% .lav_names) return(tok)\n",
      "      # Single-group hypothesis carries a stray .N suffix \u2014 strip it.\n",
      "      if (!.has_group) {\n",
      "        .stripped <- sub('\\\\.[0-9]+$', '', tok)\n",
      "        if (.stripped != tok && .stripped %in% .lav_names) return(.stripped)\n",
      "      }\n",
      "      tok\n",
      "    }\n",
      "    # JASP uses NEWLINES to separate hypotheses, but bain uses ';'.\n",
      "    # Translate before any further work; also collapse blank lines.\n",
      "    .hyp_pre <- gsub('\\\\s*\\n\\\\s*', '; ', .hypotheses)\n",
      "    .hyp_pre <- gsub(';\\\\s*$', '', trimws(.hyp_pre))\n",
      "    .matches <- gregexpr('([A-Za-z_][A-Za-z0-9_.]*)(=~|~~|~)([A-Za-z_][A-Za-z0-9_]*)(\\\\.[0-9]+)?', .hyp_pre)\n",
      "    .toks <- regmatches(.hyp_pre, .matches)[[1]]\n",
      "    .new_toks <- vapply(.toks, .rewrite_token, character(1), USE.NAMES = FALSE)\n",
      "    .hyp_rewritten <- .hyp_pre\n",
      "    if (length(.toks) > 0 && length(.new_toks) == length(.toks) && any(.new_toks != .toks)) {\n",
      "      regmatches(.hyp_rewritten, .matches) <- list(.new_toks)\n",
      "    }\n",
      "    if (.hyp_rewritten != .hypotheses) {\n",
      "      cat('## Hypothesis after JASP->lavaan rewrite:\\n', .hyp_rewritten, '\\n\\n', sep='')\n",
      "    } else {\n",
      "      cat('## Bain informative hypotheses:\\n', .hyp_rewritten, '\\n', sep='')\n",
      "    }\n",
      "    # Q3a fix: JASP's bain SEM displays standardized parameter estimates\n",
      "    # ('The displayed coefficients are standardized.') and bain() tests\n",
      "    # hypotheses against those standardized values. Pass standardize=TRUE\n",
      "    # so BF.u/BF.c match JASP's reported numbers.\n",
      "    bain_result <- bain::bain(fit, hypothesis = .hyp_rewritten, standardize = TRUE)\n",
      "    s2r_console(bain_result)\n",
      "    # JASP also displays the pairwise Bayes Factor Matrix, which\n",
      "    # print.bain() never emits (2026-08-04 Sonnet canary audit finding).\n",
      "    .bfm <- bain_result$BFmatrix\n",
      "    if (!is.null(.bfm)) {\n",
      "      cat('\\n#### Bayes Factor Matrix\\n\\n')\n",
      "      s2r_render_tables(data.frame(Hypothesis = rownames(.bfm),\n",
      "                                   as.data.frame(.bfm), check.names = FALSE))\n",
      "    }\n",
      "    # JASP's Coefficients-for-Parameters table shows N | Mean | SE |\n",
      "    # Lower | Upper. summary.bain() returns Parameter/n/Estimate/lb/ub\n",
      "    # with no SE field, but bain's credible interval is the normal\n",
      "    # approximation Estimate +/- z*SE, so SE recovers exactly from the\n",
      "    # bounds (verified against the JASP gold: derived 0.0344 vs displayed\n",
      "    # .034). Render as a real table, not a console dump.\n",
      "    .bain_sum <- summary(bain_result, ci = 0.95)\n",
      "    if (is.data.frame(.bain_sum) && all(c(\"lb\", \"ub\") %in% names(.bain_sum))) {\n",
      "      .bain_sum$SE <- (.bain_sum$ub - .bain_sum$lb) / (2 * stats::qnorm(0.975))\n",
      "      .ord <- c(setdiff(names(.bain_sum), c(\"SE\", \"lb\", \"ub\")), \"SE\", \"lb\", \"ub\")\n",
      "      .bain_sum <- .bain_sum[, .ord, drop = FALSE]\n",
      "    }\n",
      "    cat('\\n#### Coefficients for Parameters\\n\\n')\n",
      "    s2r_render_tables(.bain_sum)\n",
      "    # Without this NULL the last value flows into .res and\n",
      "    # s2r_render_tables(.res) renders the coefficients table a SECOND\n",
      "    # time (2026-08-04 audit finding).\n",
      "    invisible(NULL)\n",
      "  } else {\n",
      "    message('Install bain for informative-hypothesis tests: install.packages(\"bain\")')\n",
      "  }\n"
    ) else "",
    "} else {\n",
    "  message('Install lavaan for SEM: install.packages(\"lavaan\")')\n",
    "}"
  )
}

# =============================================================================
# DISPATCH TABLE
# =============================================================================

ANALYSIS_MAPPERS <- list(
  # Tier 1: jmv
  "Descriptives"                    = map_descriptives,
  "TTestIndependentSamples"         = map_ttest_is,
  "TTestBayesianIndependentSamples" = map_ttest_bayesian_is,
  "TTestPairedSamples"              = map_ttest_ps,
  "TTestBayesianPairedSamples"      = map_ttest_bayesian_ps,
  "TTestOneSample"                  = map_ttest_ones,
  "TTestBayesianOneSample"          = map_ttest_bayesian_ones,
  "Anova"                           = map_anova,
  "AnovaRepeatedMeasures"           = map_anova_rm,
  "Ancova"                          = map_ancova,
  "Manova"                          = map_manova,
  "ContingencyTables"               = map_contingency,
  "Correlation"                     = map_correlation,
  "RegressionLinear"                = map_regression_linear,
  "RegressionLogistic"              = map_regression_logistic,
  "BinomialTest"                    = map_binomial,
  "BinomialTestBayesian"            = map_binomial_bayesian,
  "MultinomialTest"                 = map_multinomial,
  "exploratoryFactorAnalysis"       = map_efa,
  "principalComponentAnalysis"      = map_pca,
  "confirmatoryFactorAnalysis"      = map_cfa,
  "RegressionLogLinear"             = map_log_linear,
  "unidimensionalReliabilityFrequentist" = map_reliability,

  # Tier 2: BayesFactor
  "CorrelationBayesian"             = map_correlation_bayesian,
  "AnovaBayesian"                   = map_anova_bayesian,
  "AnovaRepeatedMeasuresBayesian"   = map_anova_rm_bayesian,
  "RegressionLinearBayesian"        = map_regression_bayesian,
  "ContingencyTablesBayesian"       = map_contingency_bayesian,
  "AncovaBayesian"                  = map_ancova_bayesian,
  "RegressionLogLinearBayesian"     = map_contingency_bayesian,

  # Summary-stats Bayesian (analyses that take t / n / proportions as INPUT)
  "SummaryStatsTTestBayesianPairedSamples"      = map_summary_ttest_bayesian_paired,
  "SummaryStatsTTestBayesianIndependentSamples" = map_summary_ttest_bayesian_is,
  "SummaryStatsTTestBayesianOneSample"          = map_summary_ttest_bayesian_paired,
  "SummaryStatsBinomialTestBayesian"            = map_summary_binomial_bayesian,

  # Bain (Bayesian Informative) \u2014 map to BayesFactor equivalents
  "BainTTestBayesianIndependentSamples" = map_bain_ttest_is,
  "BainTTestBayesianOneSample"      = map_ttest_bayesian_ones,
  "BainTTestBayesianPairedSamples"  = map_ttest_bayesian_ps,
  "BainAnovaBayesian"               = map_bain_anova,
  "BainAncovaBayesian"              = map_bain_ancova,
  "BainRegressionLinearBayesian"    = map_bain_regression,
  "BainSemBayesian"                 = map_bain_sem,

  # Tier 3: Standard R packages
  "ClassicalMetaAnalysis"           = map_meta_classical,
  "ClassicalMetaAnalysisMultilevelMultivariate" = map_meta_classical,
  "BayesianMetaAnalysis"            = map_meta_bayesian,
  "RobustBayesianMetaAnalysis"      = map_robust_bayesian_meta,
  "EffectSizeComputation"           = map_effect_size,
  "FunnelPlot"                      = map_funnel_plot,
  "PetPeese"                        = map_pet_peese,
  "SelectionModels"                 = map_selection_models,
  "SEM"                             = map_sem,
  "LatentGrowthCurve"               = map_sem,
  "MixedModelsLMM"                  = map_mixed_lmm,
  "MixedModelsGLMM"                 = map_mixed_lmm,
  "intraclassCorrelation"           = map_icc,
  "unidimensionalReliabilityBayesian" = map_reliability_bayesian,
  "standardErrorOfMeasurement"      = map_sem_reliability,

  # Tier 4: Newly added
  "NetworkAnalysis"                 = map_network_analysis,
  "ClassicProcess"                  = map_process_mediation,
  "BayesianProcess"                 = map_process_mediation,
  "msaAttribute"                    = map_quality_control,
  "msaGaugeRR"                      = map_quality_control,
  "msaGaugeRRnonrep"                = map_quality_control,
  "doeAnalysis"                     = map_quality_control,
  "variablesChartsIndividuals"      = map_quality_control,
  "jaspPlotBuilder"                 = map_plot_builder,
  "auditBayesianEvaluation"         = map_audit,
  "auditBayesianWorkflow"           = map_audit
)

# =============================================================================
# MAIN ENTRY POINT
# =============================================================================

#' Map JASP analysis object to R code (jmv / BayesFactor / standard R)
#'
#' Translates a JASP analysis definition (name + options) into executable R code
#' using jmv, BayesFactor, or standard R packages instead of JASP's internal
#' packages (which segfault outside JASP Desktop).
#'
#' @param analysis_obj Analysis object parsed from analyses.json
#' @param dataset_name Name of the dataset variable in the generated R code
#' @return A string containing the formatted R code
#' @export
map_analysis <- function(analysis_obj, dataset_name = "data") {
  func_name <- analysis_obj$name
  options <- analysis_obj$options %||% list()

  mapper <- ANALYSIS_MAPPERS[[func_name]]

  # Try case-insensitive match if exact match fails
  if (is.null(mapper)) {
    lc_name <- tolower(func_name)
    for (nm in names(ANALYSIS_MAPPERS)) {
      if (tolower(nm) == lc_name) { mapper <- ANALYSIS_MAPPERS[[nm]]; break }
    }
  }

  # Try stripping module prefix (e.g., "jaspDescriptives::Descriptives" -> "Descriptives")
  if (is.null(mapper) && grepl("::", func_name)) {
    stripped <- sub("^.*::", "", func_name)
    mapper <- ANALYSIS_MAPPERS[[stripped]]
  }

  if (is.null(mapper)) {
    return(fallback_comment(analysis_obj))
  }

  tryCatch(
    mapper(options, dataset_name),
    error = function(e) {
      fallback_comment(analysis_obj, e$message)
    }
  )
}

# Keep for backward compatibility (used by list_to_r_code)
#' @keywords internal
list_to_r_code <- function(l, indent = 0) {
  if (length(l) == 0) return("list()")
  padding <- strrep(" ", indent)
  inner_padding <- strrep(" ", indent + 2)
  items <- c()
  nms <- names(l)
  if (is.null(nms)) {
    for (val in l) {
      result <- val_to_r_code(val, indent + 2)
      items <- c(items, result)
    }
    if (all(sapply(l, is.atomic)) && length(l) > 0) {
      return(paste0("c(", paste(items, collapse = ", "), ")"))
    }
    return(paste0("list(\n", paste(paste0(inner_padding, items), collapse = ",\n"), "\n", padding, ")"))
  }
  for (nm in nms) {
    val <- l[[nm]]
    result <- val_to_r_code(val, indent + 4)
    items <- c(items, paste0(nm, " = ", result))
  }
  res <- paste0("list(\n")
  res <- paste0(res, paste0(inner_padding, items, collapse = ",\n"))
  res <- paste0(res, "\n", padding, ")")
  return(res)
}

#' @keywords internal
val_to_r_code <- function(val, indent) {
  if (is.list(val)) return(list_to_r_code(val, indent))
  if (is.character(val)) {
    val_esc <- gsub("\"", "\\\\\"", val)
    if (length(val) == 1) return(paste0("\"", val_esc, "\""))
    return(paste0("c(", paste0("\"", val_esc, "\"", collapse = ", "), ")"))
  }
  if (is.logical(val)) {
    if (length(val) == 1) return(ifelse(val, "TRUE", "FALSE"))
    return(paste0("c(", paste(ifelse(val, "TRUE", "FALSE"), collapse = ", "), ")"))
  }
  if (is.numeric(val)) {
    if (length(val) == 1) return(as.character(val))
    return(paste0("c(", paste(val, collapse = ", "), ")"))
  }
  if (is.null(val)) return("NULL")
  if (length(val) == 1) return(as.character(val))
  paste0("c(", paste(val, collapse = ", "), ")")
}
