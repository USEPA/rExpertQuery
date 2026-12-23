#' Extract crosswalk for params and filter names for POST request for the specified query
#' (internal function)
#'
#' @param extract enter extract type. Options are: "actions", "act_docs",
#' "assessments", "aus", "au_mls", "catch_corr", "sources", and "tmdl".
#'
#' @return A df of the params for the selected extract.
#'
#' @keywords internal
#'
EQ_ExtractParams <- function(extract = NULL) {
  # select filter column
  extract.filter <- dplyr::case_when(
    extract == "actions" ~ extract,
    extract == "act_docs" ~ "action_documents",
    extract == "assessments" ~ extract,
    extract == "aus" ~ "assessment_units",
    extract == "au_mls" ~ "assessment_units_mls",
    extract == "catch_corr" ~ "catchment_correspondence",
    extract == "sources" ~ extract,
    extract == "tmdl" ~ extract
  )


  # import crosswalk ref file
  params.cw <- readr::read_csv(system.file("extdata", "EQParamsCrosswalk.csv",
    package = "rExpertQuery"
  ), show_col_types = FALSE) |>
    dplyr::filter(!!rlang::sym(extract.filter) == "yes") |>
    dplyr::select("param", "eq_name")

  # return the crosswalk
  return(params.cw)
}

#' Get default params from specified rExpertQuery function (internal function)
#'
#' @param func The Expert Query exported function to call parameters from
#'
#' @return A data frame of the default params for the selected function.
#'
#' @keywords internal
#'

EQ_DefaultParams <- function(func) {
  # create df of function formals
  params.df <- formals(func) |>
    as.list() |>
    tibble::enframe(name = "param", value = "value") |>
    as.data.frame()

  return(params.df)
}

#' Format user-supplied or default params from rExpertQuery functions to transform all
#' param values to character strings (internal function)
#'
#' @param .data The data frame of params and their values. The value column may contain character,
#' numeric, or language values.
#'
#' @return A data frame of the params and their values. All values are character strings.
#'
#' @importFrom rlang .data
#'
#' @keywords internal
#'

EQ_FormatParams <- function(.data) {
  # change language or numeric to character in value column
  params.df <- .data

  params.df$value <- sapply(params.df$value, function(x) {
    if (is.language(x)) {
      deparse(x)
    } else if (is.logical(x) || is.numeric(x)) {
      as.character(x)
    } else {
      x
    }
  })

  params.df <- params.df |>
    dplyr::mutate(value = as.character(value))

  return(params.df)
}


#' Compare user-supplied and default params in rExportQuery functions to create data frame
#' of all params for building the filters section of the POST request body (internal function)
#'
#' @param default The data frame of default params and their values. All values must be character
#' strings.
#' @param user The data frame of user-supplied params and their values. All values must be character
#' strings.
#'
#' @return A data frame of all params and values that should be used as filters in the body of  the
#' POST request.
#'
#' @keywords internal
#'

EQ_CompareParams <- function(default, user) {
  # filter out any default params that user entered a value for
  default.params <- default |>
    dplyr::filter(!param %in% user$param)

  # combine user supplied and default params
  all.params <- user |>
    dplyr::full_join(default.params, by = names(user))

  # remove intermediate objects
  rm(default.params, default, user)

  # return all params for use in filter for POST request body
  return(all.params)
}


#' Create character strings to use as the body for POST requests to return counts and retrieve
#' data in rExportQuery functions (internal function)
#'
#' @param comp.params A data frame of the EQ_CompareParams output for the query.
#' @param crosswalk The crosswalk between param names and Expert Query field names for the POST
#' request. This is imported from an internal rExpertQuery reference file.
#' @param extract The Expert Query Data extract type.
#'
#' @return A list containing two character strings. The first character string is for the body
#' of the count POST request. The second character string is for the body of the data POST request.
#'
#' @importFrom rlang .data
#'
#' @keywords internal
#'

EQ_CreateBody <- function(comp.params, crosswalk, extract) {
  # Normalize expected column names
  nm <- names(comp.params)
  pcol <- intersect(c("param", "parameter", "name"), nm)
  vcol <- intersect(c("value", "val"), nm)
  if (length(pcol) == 0 || length(vcol) == 0) {
    stop("EQ_CreateBody: comp.params must have columns named 'param' and 'value' (or equivalents).")
  }
  comp.params <- comp.params |>
    dplyr::rename(param = !!rlang::sym(pcol[1]), value = !!rlang::sym(vcol[1]))

  # Date and query params
  date.params <- c(
    "assess_date_end", "assess_date_start", "cd_cycle_end", "cd_cycle_start",
    "comp_date_end", "comp_date_start", "cycle_first_end", "cycle_first_start",
    "cycle_last_end", "cycle_last_start", "expect_attain_cycle_hi",
    "expect_attain_cycle_lo", "fisc_year_start", "fisc_year_end",
    "mon_end_date_hi", "mon_end_date_lo", "mon_start_date_hi", "mon_start_date_lo",
    "report_cycle", "seas_end_date_hi", "seas_end_date_lo", "seas_start_date_hi",
    "seas_start_date_lo", "tmdl_cycle_hi", "tmdl_cycle_lo", "tmdl_date_end",
    "tmdl_date_start"
  )
  query.params <- c("doc_query")

  # Prepare filter rows with eq_name mapping
  filt <- comp.params |>
    dplyr::filter(
      !is.na(value),
      !(value %in% c("NULL", "latest")),
      param != "api_key"
    ) |>
    dplyr::mutate(
      value = dplyr::case_when(
        param == "report_cycle" & value == "any" ~ "-1",
        param == "region" & !is.null(value) & value != "10" ~ paste0("0", value),
        param %in% c("au_status", "delisted", "pollutant_ind", "vis", "in_meas", "indian_country") &
          !is.null(value) ~ substr(value, 1, 1),
        param == "use_support" & value == "Fully Supporting" ~ "F",
        param == "use_support" & value == "Not Supporting" ~ "N",
        param == "use_support" & value == "Insufficient Information" ~ "I",
        param == "use_support" & value == "Not Assessed" ~ "X",
        TRUE ~ as.character(value)
      )
    ) |>
    dplyr::left_join(crosswalk, by = dplyr::join_by("param")) |>
    # Clean deparsed vectors like c("a","b")
    dplyr::mutate(value = gsub('c\\(|\\)|"', "", value)) |>
    # Split multi-value params into atomic tokens
    tidyr::separate_rows(value, sep = ",\\s*") |>
    dplyr::mutate(value = trimws(value)) |>
    # Convert only ISO YYYY-MM-DD strings for date params
    dplyr::mutate(
      value = dplyr::if_else(
        param %in% date.params & grepl("^\\d{4}-\\d{2}-\\d{2}$", value),
        format(as.Date(value, format = "%Y-%m-%d"), "%m-%d-%Y"),
        value
      )
    )

  # Build filters as a named list: non-date fields become vectors; date/query stay scalar
  filt_list <- filt |>
    dplyr::group_by(eq_name) |>
    dplyr::summarise(values = list(unique(value)), .groups = "drop")

  # Named list for JSON
  filters_obj <- rlang::set_names(filt_list$values, filt_list$eq_name)

  # Column list for the extract
  extract.filter <- dplyr::case_when(
    extract == "actions" ~ extract,
    extract == "act_docs" ~ "action_documents",
    extract == "assessments" ~ extract,
    extract == "aus" ~ "assessment_units",
    extract == "au_mls" ~ "assessment_units_monitoring_locations",
    extract == "catch_corr" ~ "catchment_correspondence",
    extract == "sources" ~ extract,
    extract == "tmdl" ~ extract
  )

  columns <- readr::read_csv(
    system.file("extdata", "EQColumnsForPOST.csv", package = "rExpertQuery"),
    show_col_types = FALSE
  ) |>
    dplyr::select("col.name", dplyr::all_of(extract.filter)) |>
    dplyr::filter(!is.na(.data[[extract.filter]])) |>
    dplyr::arrange(.data[[extract.filter]]) |>
    dplyr::pull(col.name) |>
    unique()

  # JSON bodies using jsonlite (no manual paste)
  count.setup <- jsonlite::toJSON(list(filters = filters_obj), auto_unbox = TRUE)

  body.setup <- jsonlite::toJSON(
    list(
      filters = filters_obj,
      options = list(format = "csv"),
      columns = columns
    ),
    auto_unbox = TRUE
  )

  list(count.setup, body.setup)
}


#' Create header for count and data POST requests (internal function)
#'
#' @param key Character string. The api key unique to the user.
#'
#' @return A character string for the POST header.
#'
#' @keywords internal
#'
EQ_CreateHeader <- function(key) { # create headers for POST

  headers.setup <- c(
    `X-Api-Key` = key,
    Accept = "application/json"
  )

  rm(key)

  return(headers.setup)
}

#' Create POST request and GET content from Expert Query via Expert Query web services (internal
#' function)
#'
#' @param headers Character string. Header for POST request created in EQ_CreateHeader.
#' @param body.list List of character strings for count and query POSTs created in EQ_CreateBody.
#' @param extract Character string. The Expert Query Data profile type.
#' @param max_retries Integer. The number of retry attempts.
#'
#' @return A data frame of the query result or a printed message if the query rows exceed one
#' million.
#'
#' @keywords internal
#'

EQ_PostAndContent <- function(headers, body.list, extract, max_retries = 3) {
  # base url to build requests
  base.url <- "https://api.epa.gov/expertquery/api/attains/"

  # extract name to add to url for request
  extract.url.name <- dplyr::case_when(
    extract == "actions" ~ extract,
    extract == "act_docs" ~ "actionDocuments",
    extract == "assessments" ~ extract,
    extract == "aus" ~ "assessmentUnits",
    extract == "au_mls" ~ "assessmentUnitsMonitoringLocations",
    extract == "catch_corr" ~ "catchmentCorrespondence",
    extract == "sources" ~ extract,
    extract == "tmdl" ~ extract
  )

  # extract name to add to print messages for user
  function.url.name <- dplyr::case_when(
    extract == "actions" ~ "EQ_Actions",
    extract == "act_docs" ~ "EQ_ActionDocuments",
    extract == "assessments" ~ "EQ_Assessments",
    extract == "aus" ~ "EQ_AssessmentUnits",
    extract == "au_mls" ~ "EQ_AUsMLs",
    extract == "catch_corr" ~ "EQ_CatchCorr",
    extract == "sources" ~ "EQ_Sources",
    extract == "tmdl" ~ "EQ_TMDL"
  )

  # create url for query
  query.url <- paste0(base.url, extract.url.name)

  # function to perform the request with retries
  request.retries <- function(url, body, headers, max_retries) {
    for (i in seq_len(max_retries)) {
      tryCatch(
        {
          response <- httr2::request(url) |>
            httr2::req_method("POST") |>
            httr2::req_headers(!!!headers) |>
            httr2::req_body_raw(body, type = "application/json") |>
            httr2::req_perform()

          return(response)
        },
        error = function(e) {
          if (i == max_retries) {
            stop(paste0("Failed to perform request after ", max_retries, " attempts. Error: ", e$message))
          } else {
            message(paste0("Attempt ", i, " failed: ", e$message, ". Retrying..."))
            Sys.sleep(5) # Optional: wait before retrying
          }
        }
      )
    }
  }

  # request to find number of results
  row.res <- request.retries(paste0(query.url, "/count"), body.list[[1]], headers, max_retries) |>
    httr2::resp_body_json()

  # stop function if row count exceeds one million
  if (isTRUE(row.res$count > row.res$maxCount)) {
    stop(paste0(
      function.url.name,
      ": The current query exceeds the maximum query size of ",
      format(row.res$maxCount, big.mark = ","), " rows.",
      "Please refine the search or use EQ_NationalExtract to import",
      " the Expert Query National Extract."
    ))
  }

  # if row count is less than one million, print message with row count and continue
  if (isTRUE(row.res$count < row.res$maxCount)) {
    message(paste0(
      function.url.name,
      ": The current query will return ",
      format(row.res$count, big.mark = ","), " rows."
    ))
  }

  # remove intermediate objects
  rm(row.res)

  # request to return query results
  query.res <- request.retries(query.url, body.list[[2]], headers, max_retries) |>
    httr2::resp_body_string() |>
    (\(txt) readr::read_csv(I(txt), show_col_types = FALSE))()

  # remove intermediate objects
  rm(headers, base.url, extract.url.name, function.url.name, query.url, body.list)

  return(query.res)
}

#' Format Plan Summary Links as URLs
#'
#' @param .data Data frame to convert planSummaryLink to functional URL links for use in data tables.
#' @param url.col Column name containing string for formatting. Default is "planSummaryLink".
#'
#' @return The .data data frame with planSummaryLink entries formatted as URL links.
#'
#' @export
#'

EQ_FormatPlanLinks <- function(.data, url.col = "planSummaryLink") {
  .data <- .data |>
    dplyr::mutate(!!url.col := paste0(
      "<a href='",
      .data[[url.col]],
      "' target='_blank'>",
      .data[[url.col]],
      "</a>"
    ))
  return(.data)
}

#' Set EQ_API_KEY for local and automated testing
#'
#' @return The .data data frame with planSummaryLink entries formatted as URL links.
#'
# check to see if key is stored in R session
# this allows developers to easily use their own key during local dev and testing
# per session: Sys.setenv(EQ_API_KEY = "your-api-key")


.setEQKey <- function() {
  opt <- getOption("EQ_API_KEY", "")
  if (nzchar(opt)) {
    return(opt)
  }

  # check to see if key is stored in system environment (primarily for use in checks)
  env <- Sys.getenv("EQ_API_KEY", unset = "")
  if (nzchar(env)) {
    return(env)
  }

  # if neither exist
  def <- NULL
  if (!nzchar(opt) & !nzchar(env)) {
    return(def)
  }
}

#' Helper function for downloading National Extracts
#'
#' @param url Character string.URL to download the national extract.
#' @param max_retries Integer, Number of times to rety the download before failing.
#'
#' @return Downloaded and unzipped national extract.
#'

.download_nat_extract <- function(url, max_retries) {
  temp <- tempfile(fileext = ".zip")

  for (attempt in seq_len(max_retries)) {
    tryCatch(
      {
        resp <- httr2::request(url) |>
          httr2::req_progress() |>
          httr2::req_timeout(3600) |>
          httr2::req_method("GET") |>
          httr2::req_perform(path = temp)

        zip_raw <- httr2::resp_body_raw(resp)
        writeBin(zip_raw, temp)

        unzipped.file <- utils::unzip(temp, exdir = tempdir())
        csv.file <- unzipped.file[grep("\\.csv$", unzipped.file, ignore.case = TRUE)]
        df <- data.table::fread(csv.file, check.names = FALSE)

        unlink(temp)
        unlink(unzipped.file)
        return(df)
      },
      error = function(e) {
        if (attempt == max_retries) {
          stop(
            paste0(
              "Failed to download and unzip file after ",
              max_retries,
              " attempts. Error: ", e$message
            )
          )
        } else {
          message(paste0("Attempt ", attempt, " failed: ", e$message, ". Retrying..."))
          Sys.sleep(1)
        }
      }
    )
  }

  stop("Download and unzip failed after maximum retries.")
}

folder_has_extract <- function(folder, extract) {
  base.url <- "https://cg-7343d0e5-571f-451f-971f-8aaaf971df7e.s3-us-gov-west-1.amazonaws.com/"
  nat.url  <- "national-downloads/"

  file <- switch(extract,
                 "actions" = "actions",
                 "assessments" = "assessments",
                 "aus" = "assessment_units",
                 "au_mls" = "assessment_units_monitoring_locations",
                 "catch_corr" = "catchment_correspondence",
                 "sources" = "sources",
                 "tmdl" = "tmdl",
                 stop("Unknown extract: ", extract, call. = FALSE)
  )

  url <- paste0(base.url, nat.url, folder, "/", file, ".csv.zip")

  resp <- tryCatch(
    httr2::request(url) |>
      httr2::req_method("HEAD") |>
      httr2::req_headers(
        `User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/158.0.0.0 Safari/537.36 Edg/158.0.0.0",
        `Accept` = "*/*",
        `Accept-Language` = "en-US,en;q=0.9",
        `Referer` = "https://owapps.epa.gov/"
      ) |>
      httr2::req_options(followlocation = TRUE) |>
      httr2::req_timeout(30) |>
      httr2::req_perform(),
    error = function(e) e
  )

  if (inherits(resp, "error")) return(FALSE)
  httr2::resp_status(resp) == 200
}

find_latest_available_folder_backwards <- function(extract,
                                                   start_folder = NULL,
                                                   max_days_back = 30,
                                                   day_step = 86400,
                                                   jitter_seconds = 30) {
  base.url <- "https://cg-7343d0e5-571f-451f-971f-8aaaf971df7e.s3-us-gov-west-1.amazonaws.com/"
  nat.url  <- "national-downloads/"

  if (is.null(start_folder)) {
    latest_url <- paste0(base.url, nat.url, "latest.json")
    latest_resp <- httr2::request(latest_url) |>
      httr2::req_headers(Accept = "application/json") |>
      httr2::req_timeout(30) |>
      httr2::req_perform()

    latest.json <- jsonlite::fromJSON(
      httr2::resp_body_string(latest_resp),
      simplifyVector = TRUE
    )

    if (is.null(latest.json$julian) || length(latest.json$julian) != 1) {
      stop("latest.json did not contain a valid julian value.", call. = FALSE)
    }

    start_folder <- as.integer(latest.json$julian)
  } else {
    start_folder <- as.integer(start_folder)
  }

  # Search day-by-day backward, but test the exact jitter window around each day anchor
  for (day_back in 0:max_days_back) {
    anchor <- start_folder - day_back * day_step

    # test exact seconds around the anchor, newest-ish first doesn't matter here
    offsets <- c(0, seq(1, jitter_seconds), -seq(1, jitter_seconds))
    candidates <- unique(anchor + offsets)

    for (f in candidates) {
      message("Testing folder: ", f)
      if (folder_has_extract(as.character(f), extract)) {
        dt_utc <- lubridate::as_datetime(as.numeric(f), tz = "UTC")
        dt_et <- lubridate::with_tz(dt_utc, "America/New_York")

        cat("\nFound available folder for ", extract, ": ", f, "\n", sep = "")
        cat("Approximate date UTC:", format(dt_utc, "%Y-%m-%d %H:%M:%S %Z"), "\n")
        cat("Approximate date ET :", format(dt_et, "%B %d, %Y at %I:%M %p %Z"), "\n")

        return(as.character(f))
      }
    }
  }

  stop(
    "No available folder found within ", max_days_back,
    " days back for extract: ", extract,
    call. = FALSE
  )
}
