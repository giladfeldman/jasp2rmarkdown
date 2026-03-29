# R/parse_jasp.R — JASP file parser
# Extracts data and analysis configurations from .jasp files
# (ZIP archives containing SQLite databases and JSON metadata)

#' Extract JASP archive to a temporary directory
#'
#' A .jasp file is a ZIP archive. This function extracts it to a temp directory
#' for further processing.
#'
#' @param jasp_path Path to the .jasp file
#' @return Path to the temporary directory containing extracted files
#' @export
#' @examples
#' \dontrun{
#' temp_dir <- extract_jasp("my_analysis.jasp")
#' list.files(temp_dir)
#' }
extract_jasp <- function(jasp_path) {
  if (!file.exists(jasp_path)) stop("File not found: ", jasp_path)
  temp_dir <- tempfile(pattern = "jasp_extract_")
  dir.create(temp_dir)
  tryCatch(
    {
      utils::unzip(jasp_path, exdir = temp_dir)
    },
    error = function(e) stop("Failed to unzip JASP file: ", e$message)
  )
  return(temp_dir)
}

#' Read analyses from extracted JASP directory
#'
#' Parses the analyses.json file from the extracted archive to retrieve
#' analysis configurations.
#'
#' @param extract_dir Path to the extracted JASP directory
#' @return List of analysis objects, each with name, title, and options
#' @export
#' @examples
#' \dontrun{
#' temp_dir <- extract_jasp("my_analysis.jasp")
#' analyses <- read_analyses(temp_dir)
#' length(analyses)
#' analyses[[1]]$name
#' }
read_analyses <- function(extract_dir) {
  analyses_file <- file.path(extract_dir, "analyses.json")
  if (!file.exists(analyses_file)) {
    files <- list.files(extract_dir, recursive = TRUE, full.names = TRUE)
    matches <- grep("analyses\\.json$", files)
    if (length(matches) > 0) {
      analyses_file <- files[matches[1]]
    } else {
      return(list(error = "analyses.json not found"))
    }
  }

  json_content <- tryCatch(
    {
      jsonlite::read_json(analyses_file, simplifyVector = FALSE)
    },
    error = function(e) {
      return(list(error = paste("Failed to parse JSON:", e$message)))
    }
  )

  # If parsing failed, return early with error
  if (!is.null(json_content$error)) {
    return(json_content)
  }

  # Normalize to a list of analysis objects regardless of JSON format
  raw_analyses <- normalize_analyses_json(json_content)

  if (length(raw_analyses) == 0) {
    warning("No analysis objects found in analyses.json")
    return(list())
  }

  # Clean options and filter to valid analysis objects
  analyses <- lapply(raw_analyses, function(a) {
    tryCatch(
      {
        if (!is.list(a)) return(NULL)
        if (!is.null(a$options)) a$options <- fix_options(a$options)
        a
      },
      error = function(e) {
        warning("Skipping malformed analysis object: ", e$message)
        NULL
      }
    )
  })

  # Remove NULLs and keep only objects with a name
  analyses <- Filter(function(a) !is.null(a) && is.list(a) && !is.null(a$name), analyses)

  if (length(analyses) == 0) {
    warning("analyses.json parsed but contained no valid analysis objects with a 'name' field")
  }

  return(analyses)
}

#' Normalize analyses.json content to a flat list of analysis objects
#'
#' Handles multiple JSON formats across different JASP versions:
#' \itemize{
#'   \item Object with "analyses" key: \code{\{analyses: [\{...\}, ...]\}}
#'   \item Top-level array: \code{[\{name: "X", ...\}, ...]}
#'   \item Numbered keys: \code{\{0: \{...\}, 1: \{...\}\}}
#'   \item Single analysis object: \code{\{name: "X", options: \{...\}\}}
#' }
#'
#' @param json_content Parsed JSON content (list)
#' @return A list of analysis objects (each a named list)
#' @keywords internal
normalize_analyses_json <- function(json_content) {
  if (!is.list(json_content)) {
    warning("analyses.json content is not a list (type: ", typeof(json_content), ")")
    return(list())
  }

  # Format 1: Object with "analyses" key (most common, JASP >= 0.15)
  if (!is.null(json_content$analyses) && is.list(json_content$analyses)) {
    return(json_content$analyses)
  }

  # Format 2: Top-level array of analysis objects (unnamed list)
  if (is.null(names(json_content)) && length(json_content) > 0) {
    # Check if first element looks like an analysis object
    first <- json_content[[1]]
    if (is.list(first) && !is.null(first$name)) {
      return(json_content)
    }
  }

  # Format 3: Numbered keys ("0", "1", "2", ...) — older JASP format
  nms <- names(json_content)
  if (!is.null(nms) && length(nms) > 0) {
    numeric_keys <- grepl("^\\d+$", nms)
    if (any(numeric_keys)) {
      candidates <- json_content[numeric_keys]
      # Verify they look like analysis objects
      valid <- vapply(candidates, function(x) is.list(x) && !is.null(x$name), logical(1))
      if (any(valid)) {
        return(unname(candidates[valid]))
      }
    }
  }

  # Format 4: Single analysis object at top level
  if (!is.null(json_content$name) && is.character(json_content$name)) {
    return(list(json_content))
  }

  # Unknown format — warn and return empty
  warning("Unrecognized analyses.json format (top-level keys: ",
          paste(head(names(json_content), 5), collapse = ", "),
          "). Please report this JASP file version.")
  return(list())
}

#' Read data from extracted JASP directory
#'
#' Attempts to read data from the extracted JASP archive, trying in order:
#' 1. internal.sqlite (modern JASP, 93% of files)
#' 2. xdata.json (legacy JSON format, 7% of files)
#' 3. data.csv fallback
#'
#' @param extract_dir Path to the extracted JASP directory
#' @return A data.frame, or NULL if no data could be extracted
#' @export
#' @examples
#' \dontrun{
#' temp_dir <- extract_jasp("my_analysis.jasp")
#' data <- read_jasp_data(temp_dir)
#' if (!is.null(data)) head(data)
#' }
read_jasp_data <- function(extract_dir) {
  # 1. Internal SQLite (Modern JASP)
  sqlite_path <- file.path(extract_dir, "internal.sqlite")
  if (file.exists(sqlite_path)) {
    if (!requireNamespace("DBI", quietly = TRUE) || !requireNamespace("RSQLite", quietly = TRUE)) {
      warning("DBI and RSQLite required for reading internal.sqlite")
    } else {
      tryCatch(
        {
          res <- read_sqlite_data(sqlite_path)
          if (!is.null(res)) {
            return(res)
          }
        },
        error = function(e) warning("Failed to read sqlite data: ", e$message)
      )
    }
  }

  # 2. xdata.json (Legacy JSON format)
  xdata_path <- file.path(extract_dir, "xdata.json")
  if (file.exists(xdata_path)) {
    tryCatch(
      {
        json_data <- jsonlite::read_json(xdata_path, simplifyVector = TRUE)

        if (is.data.frame(json_data)) {
          return(json_data)
        }

        if (is.list(json_data)) {
          col_names <- names(json_data)
          col_names <- col_names[col_names != "._meta"]

          if (length(col_names) > 0) {
            df_list <- list()
            rows_count <- 0

            for (col in col_names) {
              col_obj <- json_data[[col]]
              if (is.atomic(col_obj)) {
                df_list[[col]] <- col_obj
                rows_count <- max(rows_count, length(col_obj))
                next
              }
            }

            if (length(df_list) > 0) {
              try({
                return(as.data.frame(df_list))
              })
            }
          }
        }
      },
      error = function(e) warning("Failed to read xdata.json: ", e$message)
    )
  }

  # 3. CSV fallback
  files <- list.files(extract_dir, recursive = TRUE, full.names = TRUE)
  data_csv_exact <- files[grep("/data\\.csv$", files)]
  if (length(data_csv_exact) > 0) {
    return(utils::read.csv(data_csv_exact[1], check.names = FALSE, stringsAsFactors = TRUE))
  }

  csvs <- files[grep("\\.csv$", files)]
  csvs <- csvs[!grepl("manifest|metadata|results|table", csvs, ignore.case = TRUE)]

  if (length(csvs) > 0) {
    sizes <- file.info(csvs)$size
    data_file <- csvs[which.max(sizes)]
    tryCatch(
      {
        return(utils::read.csv(data_file, check.names = FALSE, stringsAsFactors = TRUE))
      },
      error = function(e) NULL
    )
  }

  # 4. Check for legacy data.bin (unsupported)
  if (file.exists(file.path(extract_dir, "data.bin"))) {
    warning("This JASP file uses a legacy binary data format ('data.bin') which is not supported. ",
            "Please open and re-save this file in a newer version of JASP (0.15+) to convert it to SQLite format.")
  }

  return(NULL)
}

#' Read data from JASP internal SQLite database
#'
#' @param sqlite_path Path to the internal.sqlite file
#' @return A data.frame, or NULL if no data found
#' @keywords internal
read_sqlite_data <- function(sqlite_path) {
  con <- DBI::dbConnect(RSQLite::SQLite(), sqlite_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  dataSetIndex <- 1

  columns <- DBI::dbGetQuery(con, sprintf(
    "SELECT id, name, columnType, colIdx FROM Columns WHERE dataSet = %d ORDER BY colIdx",
    dataSetIndex
  ))

  if (nrow(columns) == 0) {
    return(NULL)
  }
  labels <- DBI::dbGetQuery(con, "SELECT columnId, value, label FROM Labels ORDER BY columnId, value")

  dataTableName <- paste0("DataSet_", dataSetIndex)
  if (!dataTableName %in% DBI::dbListTables(con)) {
    return(NULL)
  }

  rawData <- DBI::dbReadTable(con, dataTableName)
  result <- data.frame(row.names = seq_len(nrow(rawData)))

  for (i in seq_len(nrow(columns))) {
    colName <- columns$name[i]
    colType <- columns$columnType[i]
    colIdx <- columns$colIdx[i] + 1
    colId <- columns$id[i]

    dblName <- paste0("Column_", colIdx, "_DBL")
    intName <- paste0("Column_", colIdx, "_INT")

    if (!dblName %in% names(rawData) && !intName %in% names(rawData)) next

    if (colType %in% c("nominal", "nominalText", "ordinal")) {
      vals <- rawData[[intName]]
      if (is.null(vals)) vals <- rawData[[dblName]]

      colLabels <- labels[labels$columnId == colId, ]

      if (nrow(colLabels) > 0) {
        map <- colLabels$label
        names(map) <- as.character(colLabels$value)
        resVals <- map[as.character(vals)]

        if (colType == "ordinal") {
          result[[colName]] <- factor(resVals, levels = unique(map), ordered = TRUE)
        } else {
          result[[colName]] <- factor(resVals, levels = unique(map))
        }
      } else {
        if (!is.null(vals)) result[[colName]] <- vals
      }
    } else {
      result[[colName]] <- rawData[[dblName]]
    }
  }
  return(result)
}

#' Clean JASP options by removing meta and flattening types/value wrappers
#'
#' @param options Raw options list from analyses.json
#' @return Cleaned options list
#' @keywords internal
fix_options <- function(options) {
  flatten_recursive <- function(obj) {
    if (!is.list(obj)) {
      return(obj)
    }
    if (all(c("types", "value") %in% names(obj))) {
      return(flatten_recursive(obj[["value"]]))
    }

    if (length(obj) > 0) {
      if (!is.null(names(obj))) {
        for (nm in names(obj)) {
          if (nm == ".meta") next
          obj[[nm]] <- flatten_recursive(obj[[nm]])
        }
      } else {
        for (i in seq_along(obj)) obj[[i]] <- flatten_recursive(obj[[i]])
      }
    }
    return(obj)
  }
  if (".meta" %in% names(options)) options[[".meta"]] <- NULL
  return(flatten_recursive(options))
}
