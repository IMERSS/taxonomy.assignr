# The client of the IMERSS taxon service at api.imerss.org, for the work the dumps cannot do: looking up names through
# iNaturalist's API, and fetching the common names and images of taxa. The service rations requests to iNaturalist
# between its clients, at no more than one each 2 seconds, so a large job may take hours - it is submitted once,
# returning a job whose id is kept, and polled until done.
#
# The service's job API:
#   POST /jobs   body {"names": [{"name", "phylum", "rank"?, "refresh"?}, ...], "ids": ["<taxon id>", ...]}
#                   Names are looked up as given, already sanitized, with their phyla iNaturalist's - and asked of the
#                   API again, whatever the cache holds, where "refresh" is true: the client's dumps may show a cached
#                   answer to be out of date. Answered with 202 and {"job": <status>}.
#   GET /jobs/<id>  {"job": <status>}, with once the job is done, "names", in the order submitted, each holding
#                   "id", "name", "nameStatus" ("accepted", "unaccepted" or "invalid", for a fuzzy match) and
#                   "phylumMatch", or null where the API found nothing; and "taxa", the details of each taxon of "ids"
#                   and each taxon answered for a name, each holding "id", "name", "rank", "active", "ancestry" (ids
#                   from the root, separated by "/"), "commonName" and "iNaturalistTaxonImage".
#   A status holds "id", "status" ("queued", "running", "done" or "failed"), "total", "done", "apiRemaining", the
#   requests to iNaturalist the job still needs, "etaSeconds", when the service expects it to finish, given the jobs
#   ahead of it, and "error".
# A finished job is kept for an hour, or less if the service is busy.

#' The address of the taxon service
#'
#' The option `taxonomy.assignr.service` overrides the default, https://api.imerss.org.
#' @return The service's base URL.
#' @export
#' @examples
#' taxon_service()
taxon_service <- function() {
  getOption("taxonomy.assignr.service", "https://api.imerss.org")
}

# A request to the service
service_request <- function(service, path) {
  req <- httr2::req_url_path_append(httr2::request(service), path)
  req <- httr2::req_retry(user_agent(req), max_tries = 4, is_transient = function(resp) {
    httr2::resp_status(resp) %in% c(429, 502, 503, 504)
  })
  httr2::req_error(req, body = function(resp) {
    tryCatch(httr2::resp_body_json(resp)$error, error = function(e) NULL)
  })
}

#' Submit names and taxa to the taxon service
#'
#' @param names Data frame of the names to look up through iNaturalist's API, with columns `name`, `phylum` and
#'   optionally `rank` - already sanitized, with iNaturalist's phyla - and `refresh`, `TRUE` where the service's
#'   cached answer is to be ignored.
#' @param ids Character vector of the ids of taxa whose details are wanted.
#' @param service The service's base URL.
#' @return The job's status - see [job_status()].
#' @export
#' @examples
#' \dontrun{
#' job <- submit_job(data.frame(name = "Anemone nemorosa", phylum = "Tracheophyta"), ids = "47126")
#' answer <- wait_for_job(job)
#' answer$names
#' }
submit_job <- function(names, ids = character(), service = taxon_service()) {
  name_rows <- lapply(seq_len(nrow(names)), function(i) {
    row <- list(name = names$name[i], phylum = names$phylum[i])
    if (!is.null(names$rank) && !is.na(names$rank[i]) && names$rank[i] != "") {
      row$rank <- names$rank[i]
    }
    if (isTRUE(names$refresh[i])) {
      row$refresh <- TRUE
    }
    row
  })
  req <- httr2::req_body_json(service_request(service, "jobs"),
                              list(names = name_rows, ids = I(as.character(ids))), auto_unbox = TRUE)
  httr2::resp_body_json(httr2::req_perform(req))$job
}

#' Get the status of a job
#'
#' @param job The job, or its id.
#' @param service The service's base URL.
#' @return The service's answer: `job`, the job's status - `id`, `status`, `total`, `done`, `apiRemaining`,
#'   `etaSeconds` and `error` - and once it is done, `names` and `taxa`, its results.
#' @export
#' @examples
#' \dontrun{
#' job <- submit_job(data.frame(name = "Anemone nemorosa", phylum = "Tracheophyta"))
#' job_status(job)$job$etaSeconds
#' }
job_status <- function(job, service = taxon_service()) {
  id <- if (is.list(job)) job$id else job
  resp <- httr2::req_perform(httr2::req_error(service_request(service, paste0("jobs/", id)),
                                              is_error = function(resp) FALSE))
  if (httr2::resp_status(resp) == 404) {
    stop("The taxon service no longer holds job ", id, " - finished jobs are kept for an hour. Submit it again.")
  }
  httr2::resp_check_status(resp)
  httr2::resp_body_json(resp)
}

#' Wait for a job to finish
#'
#' Polls the job, by default once a minute, or sooner if the service expects it to finish sooner, reporting its
#' progress and expected time of completion.
#' @param job The job, or its id.
#' @param poll_seconds The longest interval between polls.
#' @param service The service's base URL.
#' @param quiet If `TRUE`, report nothing.
#' @return The service's final answer for the job - see [job_status()].
#' @export
#' @examples
#' \dontrun{
#' job <- submit_job(data.frame(name = "Anemone nemorosa", phylum = "Tracheophyta"))
#' answer <- wait_for_job(job, poll_seconds = 10)
#' answer$names[[1]]$name
#' }
wait_for_job <- function(job, poll_seconds = 60, service = taxon_service(), quiet = FALSE) {
  answer <- job_status(job, service)
  while (answer$job$status %in% c("queued", "running")) {
    status <- answer$job
    eta <- status$etaSeconds %||% (status$apiRemaining * 2)
    say(quiet, format(Sys.time(), "%H:%M:%S"), " job ", status$id, ": ", status$status, ", ", status$done, " of ",
        status$total, " done, ", status$apiRemaining, " requests to iNaturalist to go - expected to finish ",
        format(Sys.time() + eta, "%H:%M"))
    Sys.sleep(max(2, min(poll_seconds, eta + 1)))
    answer <- job_status(status$id, service)
  }
  if (answer$job$status == "failed") {
    stop("Taxon service job ", answer$job$id, " failed: ", answer$job$error %||% "unknown error")
  }
  answer
}

# The names of a finished job as a data frame, one row for each submitted, with NA where the API found nothing
job_names <- function(answer) {
  field <- function(name, field) {
    if (length(name[[field]]) == 0) NA else name[[field]]
  }
  names <- answer$names
  data.frame(
    apiId = vapply(names, function(name) as.character(field(name, "id")), character(1)),
    apiName = vapply(names, function(name) as.character(field(name, "name")), character(1)),
    apiStatus = vapply(names, function(name) as.character(field(name, "nameStatus")), character(1)),
    phylumMatch = vapply(names, function(name) isTRUE(field(name, "phylumMatch")), logical(1)),
    stringsAsFactors = FALSE
  )
}

# The taxa of a finished job as a data frame
job_taxa <- function(answer) {
  value <- function(taxon, field) {
    if (length(taxon[[field]]) == 0) NA_character_ else as.character(taxon[[field]])
  }
  taxa <- answer$taxa
  data.frame(
    id = vapply(taxa, value, character(1), "id"),
    name = vapply(taxa, value, character(1), "name"),
    rank = vapply(taxa, value, character(1), "rank"),
    active = vapply(taxa, function(taxon) !isFALSE(taxon$active), logical(1)),
    ancestry = vapply(taxa, value, character(1), "ancestry"),
    commonName = vapply(taxa, value, character(1), "commonName"),
    iNaturalistTaxonImage = vapply(taxa, value, character(1), "iNaturalistTaxonImage"),
    stringsAsFactors = FALSE
  )
}
