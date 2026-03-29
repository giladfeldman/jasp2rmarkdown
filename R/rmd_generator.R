# R/rmd_generator.R — Generate RMarkdown content from JASP files

#' Generate RMarkdown content from a JASP file
#'
#' Parses a .jasp file, extracts data and analysis configurations,
#' maps analyses to R code, and generates a formatted R Markdown document.
#'
#' @param jasp_path Path to the .jasp file
#' @return Character vector of RMarkdown lines
#' @export
#' @examples
#' \dontrun{
#' rmd_lines <- generate_rmd("my_analysis.jasp")
#' writeLines(rmd_lines, "my_analysis.Rmd")
#' }
generate_rmd <- function(jasp_path) {
  # 1. Parse
  temp_dir <- extract_jasp(jasp_path)
  analyses <- read_analyses(temp_dir)
  data <- read_jasp_data(temp_dir)

  # Handle parse errors or empty results
  if (!is.null(analyses$error)) {
    warning("Could not parse analyses: ", analyses$error)
    analyses <- list()
  }

  # 2. Header
  rmd <- c(
    "---",
    paste0("title: \"Analysis Report from ", basename(jasp_path), "\""),
    "date: \"`r Sys.Date()`\"",
    "output:",
    "  html_document:",
    "    toc: true",
    "    theme: united",
    "    code_folding: show",
    "    code_download: true",
    "---",
    "",
    "```{r setup, include=FALSE}",
    "knitr::opts_chunk$set(echo = TRUE, warning = FALSE, message = FALSE)",
    "# Install JASP packages if missing (commented out by default)",
    "# remotes::install_github('jasp-stats/jaspTools')",
    "# remotes::install_github('jasp-stats/jaspBase')",
    "# remotes::install_github('jasp-stats/jaspDescriptives')",
    "# remotes::install_github('jasp-stats/jaspTTests')",
    "# remotes::install_github('jasp-stats/jaspAnova')",
    "library(jaspBase)",
    "# Helper to load optional packages",
    "load_if_exists <- function(pkg) if(requireNamespace(pkg, quietly=TRUE)) library(pkg, character.only=TRUE)",
    "load_if_exists('jaspDescriptives')",
    "load_if_exists('jaspTTests')",
    "load_if_exists('jaspAnova')",
    "load_if_exists('jaspFrequencies')",
    "load_if_exists('jaspRegression')",
    "load_if_exists('jaspFactor')",
    "load_if_exists('jaspMixedModels')",
    "load_if_exists('jaspMetaAnalysis')",
    "load_if_exists('jaspBain')",
    "load_if_exists('jaspMachineLearning')",
    "",
    "# --- JASP Compatibility Patches ---",
    "if (requireNamespace(\"jaspBase\", quietly=TRUE)) {",
    "    library(jaspBase)",
    "    ",
    "    # Patch runWrappedAnalysis to handle missing jaspSyntax and 4-arg calls",
    "    ns_base <- asNamespace(\"jaspBase\")",
    "    if (bindingIsLocked(\"runWrappedAnalysis\", ns_base)) unlockBinding(\"runWrappedAnalysis\", ns_base)",
    "    orig_rwa <- ns_base$runWrappedAnalysis",
    "    ",
    "    assignInNamespace(\"runWrappedAnalysis\", function(moduleName, analysisName, qmlFileName, options, version, preloadData) {",
    "        if (grepl(\"::\", moduleName) && is.data.frame(analysisName)) {",
    "             parts <- strsplit(moduleName, \"::\")[[1]]",
    "             actual_options <- qmlFileName",
    "             actual_version <- options",
    "             ",
    "             qmlFileName <- paste0(parts[2], \".qml\")",
    "             options <- actual_options",
    "             version <- actual_version",
    "             analysisName <- parts[2]",
    "             moduleName <- parts[1]",
    "             preloadData <- TRUE",
    "        }",
    "        ",
    "        if (!requireNamespace(\"jaspSyntax\", quietly=TRUE)) {",
    "            options_json <- as.character(jsonlite::toJSON(options, auto_unbox=TRUE))",
    "            internalName <- paste0(moduleName, \"::\", analysisName, \"Internal\")",
    "            suppressWarnings({",
    "                result <- tryCatch({",
    "                    jaspBase:::runJaspResults(",
    "                        name = internalName, ",
    "                        title = analysisName, ",
    "                        dataKey = \"{}\", ",
    "                        options = options_json, ",
    "                        stateKey = \"{}\", ",
    "                        functionCall = internalName, ",
    "                        preloadData = preloadData",
    "                    )",
    "                }, error = function(e) {",
    "                    message(\"Note: JASP analysis could not run (jaspSyntax missing). Returning NULL.\")",
    "                    return(NULL)",
    "                })",
    "            })",
    "            return(result)",
    "        }",
    "        ",
    "        tryCatch({",
    "            orig_rwa(moduleName, analysisName, qmlFileName, options, version, preloadData)",
    "        }, error = function(e) {",
    "            if (grepl(\"jaspSyntax\", e$message, ignore.case=TRUE)) {",
    "                message(\"Note: jaspSyntax error caught. Analysis could not complete.\")",
    "                return(NULL)",
    "            } else {",
    "                stop(e)",
    "            }",
    "        })",
    "    }, ns_base)",
    "}",
    "# --- End Patches ---",
    "```",
    "",
    "# Original JASP Output (Benchmark)",
    "This section displays the original pre-rendered results from JASP for verification.",
    "```{r original-output, echo=FALSE, out.width='100%', out.height='800px'}",
    "if (file.exists('index.html')) {",
    "  knitr::include_url('index.html', height = '800px')",
    "} else {",
    "  cat('Original index.html not found in archive.')",
    "}",
    "```",
    ""
  )

  # 3. Data Loading
  rmd <- c(
    rmd,
    "## Data Loading",
    "```{r load-data}",
    "if (file.exists('data.csv')) {",
    "  data <- read.csv('data.csv', stringsAsFactors = TRUE)",
    "} else {",
    "  # Warning: No data.csv found in JASP file.",
    "  data <- NULL ",
    "}",
    "# JASP often treats strings as factors for analysis",
    "```",
    ""
  )

  # 4. Analysis Chunks
  for (i in seq_along(analyses)) {
    analysis <- analyses[[i]]
    title <- analysis$title
    if (is.null(title)) title <- analysis$name

    rmd <- c(rmd, paste0("## ", title))

    chunk_code <- tryCatch(
      {
        map_analysis(analysis)
      },
      error = function(e) {
        paste0("# Error mapping analysis: ", e$message)
      }
    )

    rmd <- c(rmd, paste0("```{r analysis-", i, ", error=TRUE}"))
    rmd <- c(rmd, "if (!is.null(data)) {")
    rmd <- c(rmd, chunk_code)
    rmd <- c(rmd, "} else {")
    rmd <- c(rmd, "  message('Skipping analysis execution because raw data could not be extracted. See Original JASP Output above.')")
    rmd <- c(rmd, "}")
    rmd <- c(rmd, "```", "")
  }

  return(rmd)
}
