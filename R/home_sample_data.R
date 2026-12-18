# Sample data for developing the Home tab before the live ExportPcsApiCaller
# endpoint is available. The records are shaped like the TAS API response and
# are parsed by the same code as live data. Request IDs, names, counts and
# dates are invented and do not correspond to real requests. Status and
# SubStatus labels come from the tas-future data; StatusIds other than 3
# (Approved) and 6 (Complete) are guesses.
#
# The data is deterministic (no random numbers) so tests are stable.

#' Invented TAS-shaped request records
#'
#' @param today Reference date; approvals are spread from September 2023 up to
#'   this date so that the current fiscal year always has data.
#' @return A list of records, as returned by `jsonlite::fromJSON(simplifyVector = FALSE)`.
#' @noRd
sample_tas_records <- function(today = Sys.Date()) {
  n <- 150L
  start <- as.Date("2023-09-01")
  span <- as.integer(today - start)

  ics <- c("NIAID", "NIAID", "NIAID", "NCI", "NHLBI", "NIDDK", "NINDS", "NICHD")
  orgs <- c("NIAID DIR LCIM", "NIAID DIR LISB SSS", "NIAID DIR LIG", "NCI CCR",
            "NHLBI DIR", "NIDDK DIR", "NINDS DIR", "NICHD DIR")
  method_sets <- list("LMs", "TBL", c("LMs", "TBL"), "TCM", c("TCM", "TBL"))
  sample_counts <- c(12, 24, 30, 48, 60, 96, 120, 8)

  lapply(seq_len(n), function(i) {
    approved <- min(today, start + floor(i * span / n) + (i * 7L) %% 5L)
    age <- as.integer(today - approved)
    awaiting_approval <- i %% 47L == 0L

    stage <- if (awaiting_approval) {
      list("Pending Estimate Acceptance", 2, "")
    } else if (i %% 29L == 0L) {
      list("Cancelled", 7, "Waiting for samples")
    } else if (i %% 37L == 0L) {
      list("In Progress", 4, "Pending Project Activation or Method Dev")
    } else if (age > 90 && i %% 11L == 0L) {
      list("Approved", 3, "Pending Project Activation or Method Dev")
    } else if (age > 90) {
      # Most finished requests are waiting for billing; a minority are billed.
      list("Complete", 6, if (i %% 7L == 0L) "Billed" else "Ready to Bill")
    } else if (age > 14 && i %% 6L == 0L) {
      list("Complete", 6, "Ready to Bill")
    } else if (age > 60) {
      list("Approved", 3, "Report to collaborator")
    } else if (age > 45) {
      list("Approved", 3, "Statistical analysis")
    } else if (age > 30) {
      list("Approved", 3, "Data acquired")
    } else if (age > 14) {
      list("Approved", 3, "Ready to inject")
    } else if (i %% 2L == 0L) {
      list("Approved", 3, "Samples received")
    } else {
      list("Approved", 3, "Waiting for samples")
    }

    submitted <- sample_counts[(i * 3L) %% length(sample_counts) + 1L]
    methods <- if (approved < HOME_METHOD_DATA_START) {
      # Older requests list one entry per sample, so MethodCounts is incomplete.
      lapply(1:3, function(k) list(Method = sprintf("A+18K-%d", k), SampleCount = 1))
    } else {
      lapply(method_sets[[(i * 5L) %% length(method_sets) + 1L]],
             function(m) list(Method = m, SampleCount = submitted))
    }

    list(
      RequestId = sprintf("sample%03d-%s-ML1", i, format(approved, "%Y%m%d")),
      InternalRequestId = 400L + i * 13L,
      Status = stage[[1]],
      StatusId = stage[[2]],
      SubStatus = stage[[3]],
      ApprovedDate = if (awaiting_approval) NULL else
        paste0(format(approved, "%Y-%m-%d"), "T", sprintf("%02d:%02d:00", 8 + i %% 9, (i * 11L) %% 60)),
      Requester = sprintf("Sample %s Requester %d", ics[i %% length(ics) + 1L], (i %/% 8L) %% 4L + 1L),
      RequesterOrgPath = orgs[i %% length(orgs) + 1L],
      ReqesterIC = ics[i %% length(ics) + 1L],
      SubmittedSampleCount = submitted,
      MethodCounts = methods
    )
  })
}

#' Parsed sample data, same structure as `fetch_tas_requests()`
#' @noRd
home_sample_requests <- function(today = Sys.Date()) {
  parse_tas_requests(sample_tas_records(today))
}
