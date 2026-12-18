# Probe the TAS ExportPcsApiCaller endpoint (development script, not part of
# the package). Run from the repository root with the project open in RStudio.
#
# It makes ONE call and prints only counts and field names: no request data,
# requester names, or credentials are printed or saved.
#
# Required environment variables (put them in your user-level .Renviron):
#   TAS_PCS_API_KEY, TAS_PCS_UPN          credentials for the server you test
#   TAS_HOME_BASE_URL, TAS_HOME_AUDIENCE  only when testing tas-future

devtools::load_all(".")

client <- home_tas_client()
cat("Server:  ", sub("/api/ExportPcsApiCaller$", "", client$export_url), "\n")
cat("Audience:", client$audience, "\n")
cat("API key set:", nzchar(client$api_key), "| UPN set:", nzchar(client$upn), "\n\n")
stopifnot(
  "TAS_PCS_API_KEY and TAS_PCS_UPN must be set (restart R after editing .Renviron)." =
    nzchar(client$api_key) && nzchar(client$upn)
)

call_export <- function(method) {
  started <- Sys.time()
  res <- tryCatch(tas_export_pcs_api_caller(client, method), error = function(e) e)
  if (inherits(res, "error")) {
    cat(method, "-> error:", conditionMessage(res), "\n")
    return(NULL)
  }
  secs <- round(as.numeric(difftime(Sys.time(), started, units = "secs")), 1)
  cat(method, "-> HTTP", res$status_code, "|",
      format(length(res$content), big.mark = ","), "bytes |", secs, "seconds\n")
  res
}

# POST first (confirmed working on tas-future). Only try GET if the server says
# POST is not allowed (HTTP 405).
res <- call_export("POST")
if (!is.null(res) && res$status_code == 405) {
  cat("POST not allowed; trying GET.\n")
  res <- call_export("GET")
}
if (!is.null(res) && res$status_code == 401) {
  cat("HTTP 401: the token was rejected. Check that the key, UPN and audience are for this server.\n")
}
if (is.null(res) || res$status_code != 200) {
  stop("No successful response. See the messages above.", call. = FALSE)
}

content_type <- res$headers[["content-type"]] %||% ""
cat("\nContent-Type:", content_type, "\n")
if (!grepl("json", content_type, ignore.case = TRUE)) {
  cat("Final URL:", res$url, "\n")
  body <- httr::content(res, "text", encoding = "UTF-8")
  title <- regmatches(body, regexpr("(?<=<title>).*?(?=</title>)", body, perl = TRUE))
  cat("The response is not JSON. Page title:", if (length(title)) title else "(none)", "\n")
  stop("The server returned a page instead of JSON. See the text above.", call. = FALSE)
}
paging <- grep("page|total|count|link|next|limit", names(res$headers),
               ignore.case = TRUE, value = TRUE)
cat("Possible paging headers:", if (length(paging)) paste(paging, collapse = ", ") else "none", "\n")

raw <- jsonlite::fromJSON(httr::content(res, "text", encoding = "UTF-8"),
                          simplifyVector = FALSE)
is_single <- "RequestId" %in% names(raw)
if (!is.null(names(raw)) && !is_single) {
  cat("Top level is an object with fields:", paste(names(raw), collapse = ", "), "\n")
  stop("The records are wrapped in an object (maybe paging info). Tell Claude these field names.",
       call. = FALSE)
}
cat("Top level:", if (is_single) "a single record" else "an array of records", "\n")

first <- if (is_single) raw else raw[[1]]
known <- c("RequestId", "InternalRequestId", "Status", "StatusId", "SubStatus",
           "ApprovedDate", "Requester", "RequesterOrgPath", "ReqesterIC",
           "RequesterIC", "SubmittedSampleCount", "MethodCounts")
cat("Fields in first record:", paste(names(first), collapse = ", "), "\n")
cat("Fields we do not handle yet:",
    if (length(setdiff(names(first), known))) paste(setdiff(names(first), known), collapse = ", ") else "none",
    "\n")

parsed <- parse_tas_requests(raw)
r <- parsed$requests
cat("\nRecords:", nrow(r), "| distinct RequestIds:", length(unique(r$request_id)), "\n")
if (nrow(r) %in% c(10, 25, 50, 100, 200, 250, 500, 1000, 5000)) {
  cat("NOTE: this is a round number, so the response may be capped or paged.\n")
}
if (any(!is.na(r$approved_day))) {
  cat("Approved dates:", format(min(r$approved_day, na.rm = TRUE)), "to",
      format(max(r$approved_day, na.rm = TRUE)), "\n")
}
cat("Missing ApprovedDate:", sum(is.na(r$approved_day)),
    "| legacy (before", format(HOME_METHOD_DATA_START), "):", sum(r$is_legacy),
    "| no MethodCounts:", sum(r$method_entries == 0), "\n")

cat("\nStatus by SubStatus:\n")
print(table(r$status, r$sub_status, useNA = "ifany"))
cat("\nStatus and StatusId pairs:\n")
print(unique(r[order(r$status_id), c("status", "status_id")]))
cat("\nRequests with no MethodCounts, by Status and legacy flag:\n")
no_methods <- r$method_entries == 0
print(table(status = r$status[no_methods], legacy = r$is_legacy[no_methods], useNA = "ifany"))
cat("\nRequests by fiscal year:\n")
print(table(r$fiscal_year, useNA = "ifany"))
cat("\nTop requesting ICs:\n")
print(head(sort(table(r$ic, useNA = "ifany"), decreasing = TRUE), 10))
