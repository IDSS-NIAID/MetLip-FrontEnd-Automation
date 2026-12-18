# Data layer for the Home tab: fetching, parsing and summarising TAS requests.
# Everything here is plain functions so it can be tested without credentials.

# Requests approved before this date are treated as legacy: their MethodCounts
# are not reliable, so only the submitted sample count is used.
# PLACEHOLDER: replace with the confirmed cutoff date.
HOME_METHOD_DATA_START <- as.Date("2024-01-01")

#' Build the TAS client used by the Home tab
#'
#' Defaults to production. While developing against the TAS development server,
#' set `TAS_HOME_BASE_URL` and `TAS_HOME_AUDIENCE` (for example in `.Renviron`).
#' Remove them to go live; no code change is needed.
#'
#' @return A TAS client.
#' @noRd
home_tas_client <- function() {
  env_or <- function(name, default) {
    value <- Sys.getenv(name, unset = "")
    if (nzchar(value)) value else default
  }
  new_tas_client(
    base_url = env_or("TAS_HOME_BASE_URL", "https://rtb.nih.gov"),
    audience = env_or("TAS_HOME_AUDIENCE", "NiaidTasProduction")
  )
}

#' Federal fiscal year (October to September)
#'
#' @param date A Date, POSIXct, or something `as.Date()` accepts.
#' @return Integer fiscal year; `NA` where the date is `NA`.
#' @noRd
tas_fiscal_year <- function(date) {
  date <- as.Date(date)
  as.integer(lubridate::year(date) + (lubridate::month(date) >= 10))
}

# First non-NULL value among the candidate field names, else the default.
tas_field <- function(record, names, default = NA) {
  for (name in names) {
    value <- record[[name]]
    if (!is.null(value)) return(value)
  }
  default
}

parse_tas_datetime <- function(x) {
  lubridate::ymd_hms(as.character(x), tz = "UTC", quiet = TRUE)
}

empty_methods <- function() {
  tibble::tibble(
    request_id = character(), method = character(), sample_count = numeric()
  )
}

empty_requests <- function() {
  tibble::tibble(
    request_id = character(), internal_request_id = numeric(),
    status = character(), status_id = numeric(), sub_status = character(),
    approved_date = as.POSIXct(character(), tz = "UTC"),
    requester = character(), org_path = character(), ic = character(),
    submitted_samples = numeric(), method_entries = integer(),
    method_total = numeric(), approved_day = as.Date(character()),
    fiscal_year = integer(), is_legacy = logical(),
    acquired_samples = numeric(), is_billed = logical()
  )
}

# Plain values only: building one small table per request (and per method
# entry) is slow when older requests list hundreds of entries. The tables are
# built once, for all requests, in parse_tas_requests().
parse_tas_record <- function(record) {
  request_id <- as.character(tas_field(record, "RequestId", NA_character_))

  entries <- record$MethodCounts
  method <- vapply(entries, function(m) as.character(tas_field(m, "Method", NA_character_)),
                   character(1))
  sample_count <- vapply(entries, function(m) as.numeric(tas_field(m, "SampleCount", NA_real_)),
                         numeric(1))

  list(
    request = list(
      request_id = request_id,
      internal_request_id = as.numeric(tas_field(record, "InternalRequestId", NA_real_)),
      status = as.character(tas_field(record, "Status", NA_character_)),
      status_id = as.numeric(tas_field(record, "StatusId", NA_real_)),
      sub_status = as.character(tas_field(record, "SubStatus", NA_character_)),
      approved_date = as.character(tas_field(record, "ApprovedDate", NA_character_)),
      requester = as.character(tas_field(record, "Requester", NA_character_)),
      org_path = as.character(tas_field(record, "RequesterOrgPath", NA_character_)),
      # TAS spells this field "ReqesterIC"; accept the corrected spelling too.
      ic = as.character(tas_field(record, c("ReqesterIC", "RequesterIC"), NA_character_)),
      submitted_samples = as.numeric(tas_field(record, "SubmittedSampleCount", NA_real_)),
      method_entries = length(sample_count),
      method_total = sum(sample_count, na.rm = TRUE)
    ),
    methods = list(
      request_id = rep(request_id, length(method)),
      method = method,
      sample_count = sample_count
    )
  )
}

#' Parse the ExportPcsApiCaller response
#'
#' @param x JSON text, or the already-parsed list from
#'   `jsonlite::fromJSON(simplifyVector = FALSE)`.
#' @param method_data_start Requests approved before this date are legacy.
#'
#' @return A list with `requests` (one row per request) and `methods` (one row
#'   per request and method entry).
#'
#' `acquired_samples` is the sum of `MethodCounts` sample counts (one submitted
#' sample run on several methods gives several acquired samples). It is `NA` for
#' legacy requests. Never use it as a submitted sample total.
#' @noRd
parse_tas_requests <- function(x, method_data_start = HOME_METHOD_DATA_START) {
  records <- if (is.character(x)) {
    jsonlite::fromJSON(paste(x, collapse = "\n"), simplifyVector = FALSE)
  } else {
    x
  }
  # A single object rather than an array.
  if ("RequestId" %in% names(records)) records <- list(records)
  if (!length(records)) {
    return(list(requests = empty_requests(), methods = empty_methods()))
  }

  parsed <- lapply(records, parse_tas_record)
  field <- function(name, type) {
    vapply(parsed, function(p) p$request[[name]], type, USE.NAMES = FALSE)
  }
  requests <- tibble::tibble(
    request_id = field("request_id", character(1)),
    internal_request_id = field("internal_request_id", numeric(1)),
    status = field("status", character(1)),
    status_id = field("status_id", numeric(1)),
    sub_status = field("sub_status", character(1)),
    approved_date = parse_tas_datetime(field("approved_date", character(1))),
    requester = field("requester", character(1)),
    org_path = field("org_path", character(1)),
    ic = field("ic", character(1)),
    submitted_samples = field("submitted_samples", numeric(1)),
    method_entries = field("method_entries", integer(1)),
    method_total = field("method_total", numeric(1))
  )
  collect <- function(name, convert) {
    convert(unlist(lapply(parsed, function(p) p$methods[[name]]), use.names = FALSE))
  }
  methods <- tibble::tibble(
    request_id = collect("request_id", as.character),
    method = collect("method", as.character),
    sample_count = collect("sample_count", as.numeric)
  )

  requests$approved_day <- as.Date(requests$approved_date)
  requests$fiscal_year <- tas_fiscal_year(requests$approved_day)
  # Only requests with a known approval date before the cutoff are legacy.
  requests$is_legacy <- !is.na(requests$approved_day) &
    requests$approved_day < as.Date(method_data_start)
  requests$acquired_samples <- ifelse(requests$is_legacy, NA_real_, requests$method_total)
  requests$is_billed <- requests$status %in% "Complete" &
    requests$sub_status %in% "Billed"

  list(requests = requests, methods = methods)
}

#' Fetch and parse all requests from TAS
#'
#' @param client A TAS client.
#' @param method HTTP method passed to [tas_export_pcs_api_caller()].
#' @noRd
fetch_tas_requests <- function(client, method = "POST") {
  response <- tas_export_pcs_api_caller(client, method)
  text <- httr::content(response, "text", encoding = "UTF-8")
  if (response$status_code != 200) {
    stop(
      paste0("ExportPcsApiCaller failed HTTP ", response$status_code, ": ",
             substr(text, 1, 300)),
      call. = FALSE
    )
  }
  parse_tas_requests(text)
}

#' Find a request by ID (case-insensitive, whitespace ignored)
#' @noRd
find_request <- function(requests, request_id) {
  key <- tolower(trimws(request_id))
  if (length(key) != 1L || is.na(key) || !nzchar(key)) return(requests[0, ])
  requests[tolower(trimws(requests$request_id)) %in% key, , drop = FALSE]
}

#' Totals for requests approved within a window
#'
#' Each request is counted once, by its approval date, so a request moving
#' through Status values never changes a period's totals.
#'
#' @param requests The `requests` table from [parse_tas_requests()].
#' @param from,to Inclusive window bounds (anything `as.Date()` accepts).
#' @return A one-row tibble.
#' @noRd
summarise_window <- function(requests, from, to) {
  w <- requests_in_window(requests, from, to)
  tibble::tibble(
    requests = nrow(w),
    submitted_samples = sum(w$submitted_samples, na.rm = TRUE),
    acquired_samples = sum(w$acquired_samples, na.rm = TRUE),
    legacy_requests = sum(w$is_legacy),
    complete_requests = sum(w$status %in% "Complete")
  )
}

#' Requests approved within a window, one row per request
#' @noRd
requests_in_window <- function(requests, from, to) {
  requests <- requests[!duplicated(requests$request_id), , drop = FALSE]
  in_window <- !is.na(requests$approved_day) &
    requests$approved_day >= as.Date(from) &
    requests$approved_day <= as.Date(to)
  requests[in_window, , drop = FALSE]
}
