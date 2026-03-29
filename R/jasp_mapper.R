# R/jasp_mapper.R — Maps JASP analysis names to R package::function calls
# Contains 80+ explicit mappings plus heuristic fallbacks

#' Map JASP analysis object to R function call
#'
#' Translates a JASP analysis definition (name + options) into executable R code.
#' Handles the complexity of JASP package organization, where functions often move
#' between packages (e.g., from jaspBase to jaspMetaAnalysis).
#'
#' @param analysis_obj Analysis object parsed from analyses.json. Contains `name` and `options`.
#' @param dataset_name Name of the dataset variable in the generated R code (default: "data").
#' @return A string containing the formatted R code.
#' @export
#' @examples
#' \dontrun{
#' temp_dir <- extract_jasp("my_analysis.jasp")
#' analyses <- read_analyses(temp_dir)
#' r_code <- map_analysis(analyses[[1]])
#' cat(r_code)
#' }
map_analysis <- function(analysis_obj, dataset_name = "data") {
    func_name <- analysis_obj$name
    options <- analysis_obj$options

    # --- 1. Determine Package ---
    pkg <- "jaspBase" # Default fallback

    # Specific function mappings (based on deep analysis)
    function_map <- list(
        # Bayes and Regression
        "Correlation" = "jaspRegression",
        "CorrelationBayesian" = "jaspRegression",
        "GeneralizedLinearModel" = "jaspRegression",
        "mlRegressionBoosting" = "jaspMachineLearning",

        # Meta Analysis
        "FunnelPlot" = "jaspMetaAnalysis",
        "PetPeese" = "jaspMetaAnalysis",
        "EffectSizeComputation" = "jaspMetaAnalysis",
        "SelectionModels" = "jaspMetaAnalysis",
        "MetaAnalysis" = "jaspMetaAnalysis",
        "ClassicalMetaAnalysis" = "jaspMetaAnalysis",
        "BayesianMetaAnalysis" = "jaspMetaAnalysis",
        "RobustBayesianMetaAnalysis" = "jaspMetaAnalysis",
        "ClassicalMetaAnalysisMultilevelMultivariate" = "jaspMetaAnalysis",
        "ClassicalPredictionPerformance" = "jaspMetaAnalysis",
        "BayesianPredictionPerformance" = "jaspMetaAnalysis",

        # Bain
        "BainAncovaBayesian" = "jaspBain",
        "BainAnovaBayesian" = "jaspBain",
        "BainRegressionLinearBayesian" = "jaspBain",
        "BainTTestBayesianIndependentSamples" = "jaspBain",
        "BainTTestBayesianOneSample" = "jaspBain",
        "BainTTestBayesianPairedSamples" = "jaspBain",
        "BainSemBayesian" = "jaspBain",

        # Factor
        "principalComponentAnalysis" = "jaspFactor",
        "confirmatoryFactorAnalysis" = "jaspFactor",
        "exploratoryFactorAnalysis" = "jaspFactor",

        # Reliability
        "Reliability" = "jaspReliability",
        "ReliabilityBayesian" = "jaspReliability",

        # Frequencies
        "RegressionLogLinear" = "jaspFrequencies",
        "RegressionLogLinearBayesian" = "jaspFrequencies",
        "MultinomialTest" = "jaspFrequencies",

        # Machine Learning
        "mlClusteringKMeans" = "jaspMachineLearning",
        "mlClassificationDecisionTree" = "jaspMachineLearning",
        "mlClassificationSvm" = "jaspMachineLearning",
        "mlClassificationKnn" = "jaspMachineLearning",
        "mlClusteringRandomForest" = "jaspMachineLearning",
        "mlRegressionRandomForest" = "jaspMachineLearning",
        "mlClassificationRandomForest" = "jaspMachineLearning",
        "mlRegressionLinear" = "jaspMachineLearning",
        "mlClassificationLogisticMultinomial" = "jaspMachineLearning",
        "mlClusteringDensityBased" = "jaspMachineLearning",
        "mlClusteringHierarchical" = "jaspMachineLearning",
        "mlClusteringFuzzyCMeans" = "jaspMachineLearning",
        "mlPrediction" = "jaspMachineLearning"
    )

    if (func_name %in% names(function_map)) {
        pkg <- function_map[[func_name]]
    } else {
        # Heuristics for standard modules
        if (grepl("Descriptives", func_name)) {
            pkg <- "jaspDescriptives"
        } else if (grepl("TTest", func_name)) {
            pkg <- "jaspTTests"
        } else if (grepl("Anova", func_name) || grepl("Ancova", func_name)) {
            pkg <- "jaspAnova"
        } else if (grepl("Regression", func_name) || grepl("Logistic", func_name)) {
            pkg <- "jaspRegression"
        } else if (grepl("Frequencies", func_name) || grepl("Binomial", func_name) || grepl("Contingency", func_name)) {
            pkg <- "jaspFrequencies"
        } else if (grepl("Factor", func_name) || grepl("PrincipalComponent", func_name)) {
            pkg <- "jaspFactor"
        } else if (grepl("Bain", func_name)) {
            pkg <- "jaspBain"
        } else if (grepl("Mixed", func_name)) {
            pkg <- "jaspMixedModels"
        } else if (grepl("Reliability", func_name) || grepl("unidimensionalReliability", func_name)) {
            pkg <- "jaspReliability"
        } else if (grepl("Sem", func_name)) {
            pkg <- "jaspSem"
        } else if (grepl("Prophet", func_name)) {
            pkg <- "jaspProphet"
        } else if (grepl("MachineLearning", func_name)) {
            pkg <- "jaspMachineLearning"
        } else if (grepl("Circular", func_name)) {
            pkg <- "jaspCircular"
        } else if (grepl("Audit", func_name)) {
            pkg <- "jaspAudit"
        } else if (grepl("TimeSeries", func_name)) {
            pkg <- "jaspTimeSeries"
        } else {
            pkg <- "jaspBase"
        }
    }

    # Specific Fixes for Meta Analysis
    if (func_name %in% c("ClassicalMetaAnalysis", "BayesianMetaAnalysis", "SelectionModels", "MetaAnalysis")) {
        pkg <- "jaspMetaAnalysis"
    }

    # 2. Construct function call
    full_func <- paste0(pkg, "::", func_name)

    # 3. Check if function exists and get valid arguments
    func_check_code <- paste0(
        "# Check if function exists\n",
        "if (!exists('", func_name, "', where = asNamespace('", pkg, "'), mode = 'function')) {\n",
        "  message('Function ", func_name, " not found in ", pkg, ". Skipping.')\n",
        "  NULL\n",
        "} else {\n",
        "  # Filter options to only include valid arguments\n",
        "  func_formals <- formals(", full_func, ")\n",
        "  valid_args <- names(func_formals)\n",
        "  valid_args <- valid_args[!valid_args %in% c('data', 'version', 'formula')]\n",
        "  \n",
        "  all_options <- "
    )

    # 4. Serialize options
    ops_code <- list_to_r_code(options, indent = 4)

    # 5. Complete the function call with filtering
    code <- paste0("## ", func_name, "\n")
    code <- paste0(code, func_check_code, ops_code, "\n  \n")
    code <- paste0(code, "  # Filter to valid arguments only\n")
    code <- paste0(code, "  filtered_options <- all_options[names(all_options) %in% valid_args]\n")
    code <- paste0(code, "  \n")
    code <- paste0(code, "  # Call function with filtered options\n")
    code <- paste0(code, "  tryCatch({\n")
    code <- paste0(code, "    result <- do.call(", full_func, ", c(list(data = ", dataset_name, "), filtered_options))\n")
    code <- paste0(code, "    if (!is.null(result)) print(result)\n")
    code <- paste0(code, "  }, error = function(e) {\n")
    code <- paste0(code, "    message('Analysis failed: ', e$message)\n")
    code <- paste0(code, "    NULL\n")
    code <- paste0(code, "  })\n")
    code <- paste0(code, "}\n")

    return(code)
}

#' Convert R list to R code string
#' @param l List to convert
#' @param indent Indentation level
#' @return Character string of R code
#' @keywords internal
list_to_r_code <- function(l, indent = 0) {
    if (length(l) == 0) {
        return("list()")
    }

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

#' Convert a single R value to R code string
#' @param val Value to convert
#' @param indent Indentation level
#' @return Character string of R code
#' @keywords internal
val_to_r_code <- function(val, indent) {
    if (is.list(val)) {
        return(list_to_r_code(val, indent))
    } else if (is.character(val)) {
        val_esc <- gsub("\"", "\\\\\"", val)
        if (length(val) == 1) {
            return(paste0("\"", val_esc, "\""))
        } else {
            return(paste0("c(", paste0("\"", val_esc, "\"", collapse = ", "), ")"))
        }
    } else if (is.logical(val)) {
        if (length(val) == 1) {
            return(ifelse(val, "TRUE", "FALSE"))
        } else {
            return(paste0("c(", paste(ifelse(val, "TRUE", "FALSE"), collapse = ", "), ")"))
        }
    } else if (is.numeric(val)) {
        if (length(val) == 1) {
            return(as.character(val))
        } else {
            return(paste0("c(", paste(val, collapse = ", "), ")"))
        }
    } else if (is.null(val)) {
        return("NULL")
    } else {
        if (length(val) == 1) {
            return(as.character(val))
        } else {
            return(paste0("c(", paste(val, collapse = ", "), ")"))
        }
    }
}

#' Load JASP function map from CSV
#'
#' Reads the jasp_function_map.csv from inst/extdata which contains
#' Package,Function mappings for all known JASP analysis functions.
#'
#' @return A data.frame with columns Package and Function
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
  return(data.frame(Package = character(), Function = character()))
}
