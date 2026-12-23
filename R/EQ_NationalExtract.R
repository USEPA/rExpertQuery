#' Returns user-specified Expert Query National Extracts of ATTAINS data for use cases
#' where nationwide data is desired.
#'
#' This function is also useful in situations where the the desired query would
#' yield more than 1 million rows as the national extracts can be sorted and filtered after import.
#' The National Extracts are large files and can take several minutes to download and import.
#'
#' National extracts can and more information about Expert Query can be found here:
#' https://owapps.epa.gov/expertquery/national-downloads
#'
#' * If using VPN, suggest signing out of VPN before running this function as it can cause
#' 403 error and prevent download of national extracts.
#'
#' ** The National Extracts are large files. You must have enough memory available in order for
#' these functions to import them into R successfully.
#'
#' @param extract Character argument. Specifies which Expert Query National Extract should be
#' imported. Options are "actions" (Actions), "assessments" (Assessments), "au" (Assessment Units),
#' "au_mls" (Assessment Units with Monitoring Locations), "catch_corr" (Catchment Correspondence),
#' "sources" (Sources), and "tmdl" (TMDLs). There is no national extract option available for
#' Actions Documents. The default is NULL which means no extract will be returned.
#' @param max_retries Integer. The number of retry attempts.
#'
#' @return A data frame containing the user-specified national extract. The columns returned will
#' vary based on the extract selected and are as follows:
#'
#' "actions" (Actions): "objectId", "region", "state", "organizationType", "organizationId",
#' "organizationName", "waterType", "parameterGroup", "parameter", "actionType", "actionId",
#' "actionName", "actionAgency", "inIndianCountry", "includeInMeasure", "completionDate",
#' "assessmentUnitId", "assessmentUnitName", "fiscalYearEstablished", "locationDescription".
#' "waterSize", "waterSizeUnits", and "planSummaryLink".
#'
#' "assessments" (Assessments): "objectId", "region", "state", "organizationType", "organizationId",
#' "organizationName", "waterType", "reportingCycle", "cycleLastAssessed", "assessmentUnitId",
#' "assessmentUnitName", "assessmentUnitStatus", "overallStatus", "epaIrCategory",
#' "stateIrCategory", "useGroup", "useName", "useClassName", "useSupport", "useIrCategory",
#' "useStateIrCategory", "monitoringStartDate", "monitoringEndDate", "assessmentDate",
#' "assessmentTypes", assessmentMethods", "assessmentBasis", "parameterGroup", "parameterName",
#' "parameterStatus", "parameterAttainment", parameterIrCategory" "parameterStateIrCategory",
#' delisted", "delistedReason", "pollutantIndicator", "cycleFirstListed",
#' "alternateListingIdentifier", "vision303dPriority", "cwa303dPriorityRanking",
#' "cycleScheduledForTmdl", "cycleExpectedToAttain", "consentDecreeCycle", "cycleId",
#' "seasonStartDate", "seasonEndDate", "associatedActionId", "associatedActionName",
#' "associatedActionType", "associatedActionStatus", "associatedActionAgency",
#' "locationDescription", "sizeSource", "sourceScale", "waterSize", and "waterSizeUnits".
#'
#'
#' "aus" (Assessment Units): "objectId", "region", "state", "organizationType", "organizationId",
#' "organizationName", "useClassName", "assessmentUnitId", "assessmentUnitName",
#' "assessmentUnitStatus", "reportingCycle", "cycleId", "locationDescription", "sizeSource",
#' "sourceScale", "waterSize", and "waterSizeUnits".
#'
#' "au_mls" (Assessment Units with Monitoring Locations): "objectId", "region", "state",
#' "organizationType", "organizationId", "organizationName", "waterType", "useClassName",
#' "monitoringLocationId", "monitoringLocationOrgId", "assessmentUnitId", "assessmentUnitName",
#' "assessmentUnitStatus", "reportingCycle", "cycleId", locationDescription",
#' "monitoringLocationDataLink", "sizeSource", "sourceScale", "waterSize", and "waterSizeUnits"
#'
#' "catch_corr" (Catchment Correspondence): "objectId", "region", "state", organizationType",
#' "organizationId", "organizationName", "assessmentUnitId", "assessmentUnitName",
#' "catchmentNhdPlusId", "reportingCycle", and "cycleId".
#'
#' "sources" (Sources): "objectId", "region", "state", "organizationType", "organizationId",
#' "organizationName", "waterType", "assessmentUnitId", "assessmentUnitName", "reportingCycle",
#' "overallStatus", "epaIrCategory", "stateIrCategory", "parameterGroup", "causeName",
#' "sourceName", "confirmed", "cycleId", "locationDescription", "waterSize", and "waterSizeUnits".
#'
#' "tmdl" (TMDLs): "objectId", "region", "state", "organizationType", "organizationId",
#' "organizationName", "waterType", "pollutantGroup", "pollutant", "addressedParameterGroup",
#' "addressedParameter", "sourceType", "npdesIdentifier", "otherIdentifier", "actionId",
#' "actionName", "actionAgency", "inIndianCountry", "explicitMarginOfSafety",
#' implicitMarginOfSafety", "includeInMeasure", "completionDate", "tmdlDate",
#' "fiscalYearEstablished", "assessmentUnitId",  "assessmentUnitName", "loadAllocation",
#' "loadAllocationUnits", "locationDescription", "tmdlEndpoint", "waterSize", "waterSizeUnits",
#' "wasteLoadAllocation", and "planSummaryLink".
#'
#' @export
#'
#' @importFrom rlang .data
#'
#' @examples
#' \dontrun{
#' assessments <- EQ_NationalExtract(extract = "assessments")
#'
#' aus_monloc <- EQ_NationalExtract(extract = "au_mls")
#' }
#'
EQ_NationalExtract <- function(extract = NULL,
                               max_retries = 3) {
  if (is.null(extract) ||
      !extract %in% c(
        "actions", "assessments", "aus", "au_mls",
        "catch_corr", "sources", "tmdl"
      )) {
    stop("EQ_NationalExtract: Function requires user to select Expert Query Profile to return.")
  }

  base.url <- "https://cg-7343d0e5-571f-451f-971f-8aaaf971df7e.s3-us-gov-west-1.amazonaws.com/"
  nat.url  <- "national-downloads/"

  #  helper to read JSON safely
  .get_json_httr2 <- function(url, label = url, timeout_sec = 30) {
    req <- httr2::request(url) |>
      httr2::req_headers(Accept = "application/json") |>
      httr2::req_timeout(timeout_sec)

    resp <- tryCatch(
      httr2::req_perform(req),
      error = function(e) {
        stop("Request failed for ", label, " (", url, "): ", conditionMessage(e), call. = FALSE)
      }
    )

    body <- httr2::resp_body_string(resp)

    if (httr2::resp_status(resp) != 200) {
      stop(
        "Non-200 response for ", label, " (", url, ")\n",
        "HTTP status: ", httr2::resp_status(resp), "\n",
        "Body preview:\n", substr(body, 1, 500),
        call. = FALSE
      )
    }

    tryCatch(
      jsonlite::fromJSON(body, simplifyVector = TRUE),
      error = function(e) {
        stop(
          "Failed to parse JSON for ", label, " (", url, ")\n",
          "Parse error: ", conditionMessage(e), "\n",
          "Body preview:\n", substr(body, 1, 500),
          call. = FALSE
        )
      }
    )
  }

  # helper to check whether a folder has the requested extract
  folder_has_extract <- function(folder, extract) {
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
        httr2::req_headers(
          `User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/158.0.0.0 Safari/537.36 Edg/158.0.0.0",
          `Accept` = "*/*",
          `Accept-Language` = "en-US,en;q=0.9",
          `Referer` = "https://owapps.epa.gov/"
        ) |>
        httr2::req_options(followlocation = TRUE) |>
        httr2::req_timeout(30) |>
        httr2::req_method("HEAD") |>
        httr2::req_perform(),
      error = function(e) e
    )

    if (inherits(resp, "error")) return(FALSE)
    httr2::resp_status(resp) == 200
  }

  # find latest available folder by searching backward with jitter
  find_latest_available_folder_backwards <- function(extract,
                                                     start_folder,
                                                     max_days_back = 18,
                                                     day_step = 86400,
                                                     jitter_seconds = 30) {
    start_folder <- as.integer(start_folder)

    for (day_back in 0:max_days_back) {
      anchor <- start_folder - day_back * day_step

      offsets <- c(0, seq(1, jitter_seconds), -seq(1, jitter_seconds))
      candidates <- unique(anchor + offsets)

      for (f in candidates) {
        message("Testing folder: ", f)
        if (folder_has_extract(as.character(f), extract)) {
          dt_utc <- lubridate::as_datetime(as.numeric(f), tz = "UTC")
          dt_et <- lubridate::with_tz(dt_utc, "America/New_York")

          message("\nFound available folder for ", extract, ": ", f, "\n", sep = "")
          message("Approximate date UTC:", format(dt_utc, "%Y-%m-%d %H:%M:%S %Z"), "\n")
          message("Approximate date ET :", format(dt_et, "%B %d, %Y at %I:%M %p %Z"), "\n")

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

  # helper to download zip with httr2
  .download_nat_extract <- function(url, max_retries = 3) {
    tf <- tempfile(fileext = ".zip")
    on.exit(unlink(tf), add = TRUE)

    ua <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/158.0.0.0 Safari/537.36 Edg/158.0.0.0"
    ref <- "https://owapps.epa.gov/"

    last_err <- NULL

    for (i in seq_len(max_retries)) {
      ok <- tryCatch(
        {
          req <- httr2::request(url) |>
            httr2::req_headers(
              `User-Agent` = ua,
              `Accept` = "text/html,application/xhtml+xml,application/xml;q=0.9,image/avif,image/webp,image/apng,*/*;q=0.8,application/signed-exchange;v=b3;q=0.7",
              `Accept-Language` = "en-US,en;q=0.9",
              `Referer` = ref
            ) |>
            httr2::req_options(followlocation = TRUE) |>
            httr2::req_timeout(120)

          resp <- httr2::req_perform(req)

          writeBin(httr2::resp_body_raw(resp), tf)
          TRUE
        },
        error = function(e) {
          last_err <<- e
          FALSE
        }
      )

      if (isTRUE(ok) && file.exists(tf) && file.info(tf)$size > 0) {
        zfiles <- unzip(tf, list = TRUE)
        csv_name <- zfiles$Name[grepl("\\.csv$", zfiles$Name, ignore.case = TRUE)][1]

        if (is.na(csv_name) || length(csv_name) != 1) {
          stop("Could not find a CSV file inside the zip.", call. = FALSE)
        }

        csv_path <- unzip(tf, files = csv_name, exdir = tempdir())

        return(
          utils::read.csv(
            csv_path,
            stringsAsFactors = FALSE,
            check.names = FALSE
          )
        )
      }

      if (i < max_retries) Sys.sleep(min(2^i, 10))
    }

    stop(
      "Failed to download Expert Query extract from ", url,
      if (!is.null(last_err)) paste0("\nLast error: ", conditionMessage(last_err)) else "",
      call. = FALSE
    )
  }

  # get latest folder id, then find the latest usable one
  latest.json <- .get_json_httr2(paste0(base.url, nat.url, "latest.json"), "latest.json")

  if (is.null(latest.json$julian) || length(latest.json$julian) != 1) {
    stop("latest.json did not contain a valid 'julian' value.", call. = FALSE)
  }

  folder.num <- find_latest_available_folder_backwards(
    extract = extract,
    start_folder = latest.json$julian,
    max_days_back = 9,
    day_step = 86400,
    jitter_seconds = 30
  )

  file <- switch(extract,
                 "actions" = "actions",
                 "assessments" = "assessments",
                 "aus" = "assessment_units",
                 "au_mls" = "assessment_units_monitoring_locations",
                 "catch_corr" = "catchment_correspondence",
                 "sources" = "sources",
                 "tmdl" = "tmdl"
  )

  label <- switch(extract,
                  "actions" = "Actions Profile",
                  "assessments" = "Assessments Profile",
                  "aus" = "Assessment Units Profile",
                  "au_mls" = "Assessment Units with Monitoring Locations Profile",
                  "catch_corr" = "Catchment Correspondence Profile",
                  "sources" = "Sources Profile",
                  "tmdl" = "Total Maximum Daily Load Profile"
  )

  message("EQ_NationalExtract: downloading ", label, ".")

  url <- paste0(base.url, nat.url, folder.num, "/", file, ".csv.zip")

  # download and import
  df <- .download_nat_extract(url, max_retries)

  # crosswalk column names to match other rExpertQuery function output
  col.cw <- data.table::fread(
    system.file("extdata", "EQColumnsForPOST.csv", package = "rExpertQuery"),
    check.names = TRUE
  ) |>
    dplyr::select(col.name, nat_extract, position = dplyr::all_of(file)) |>
    dplyr::filter(!is.na(position)) |>
    dplyr::arrange(position)

  # combine the three TMDLENDPOINT columns
  if (extract == "tmdl") {
    df <- df |>
      dplyr::mutate(
        TMDLENDPOINT1 = ifelse(is.na(TMDLENDPOINT1), "", TMDLENDPOINT1),
        TMDLENDPOINT2 = ifelse(is.na(TMDLENDPOINT2), "", TMDLENDPOINT2),
        TMDLENDPOINT3 = ifelse(is.na(TMDLENDPOINT3), "", TMDLENDPOINT3)
      ) |>
      dplyr::mutate(TMDLENDPOINT = paste0(TMDLENDPOINT1, TMDLENDPOINT2, TMDLENDPOINT3)) |>
      dplyr::select(-"TMDLENDPOINT1", -"TMDLENDPOINT2", -"TMDLENDPOINT3")
  }

  # rename columns using crosswalk
  old_df_names <- names(df)
  match_idx <- match(tolower(col.cw$nat_extract), tolower(old_df_names))
  present <- !is.na(match_idx)

  if (any(present)) {
    data.table::setnames(
      df,
      old = old_df_names[match_idx[present]],
      new = as.character(col.cw$col.name)[present],
      skip_absent = TRUE
    )
  }

  # ensure expected columns exist
  expected_final <- as.character(col.cw$col.name)
  missing_final <- setdiff(expected_final, names(df))
  if (length(missing_final)) {
    for (nm in missing_final) df[[nm]] <- NA_character_
  }

  # reorder columns
  reorder <- c(expected_final, setdiff(names(df), expected_final))
  data.table::setcolorder(df, reorder)

  rm(
    url, latest.json, base.url, nat.url, folder.num, label,
    file, col.cw, reorder
  )

  return(df)
}
