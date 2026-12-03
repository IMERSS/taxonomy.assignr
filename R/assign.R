# Assignment of the names of a data frame to the iNaturalist taxonomy - the R counterpart of imerss-bioinfo's
# src/assignBNames.js, whose strategies and outputs it follows. Names are resolved first against the dumps on this
# machine; those found exactly there are settled. The rest are sent to the taxon service, together with the taxa whose
# common names and images are wanted, as one job, whose results are merged with the dumps' as nameAssigner.js merges
# them: the API's answer prevails, unless it is a fuzzy match or none and the dumps resolved the name via COL.

common_ranks <- c("kingdom", "phylum", "class", "order", "infraorder", "superfamily", "family", "subfamily", "genus")

#' Strategies for reading names from rows
#'
#' The strategies of assignBNames.js, apart from "bees", which assigns two names in each row. Each names the column
#' holding the name to look up (`iNatName`, or failing a value there, `rawName`), the columns to be written
#' (`iNatId`, `assignedINatName`, `nameStatus`), the ranks to be written, and whether names are sanitized. A
#' strategy's phylum is taken from the column `phylumField`, or else is `phylum`, and its rank from the column
#' `rankField`, or else is `rank`.
#' @export
#' @examples
#' names(assign_strategies)
#' assign_strategies$DwCA$iNatName
assign_strategies <- list(
  DwC = list(iNatName = "verbatimScientificName", rawName = "verbatimScientificName", iNatId = "iNaturalistTaxonId",
             nameStatus = "nameStatus", assignedINatName = "iNaturalistTaxonName", assignRanks = common_ranks,
             sanitize = TRUE),
  DwCA = list(iNatName = "scientificName", rawName = "scientificName", iNatId = "iNaturalistTaxonId",
              nameStatus = "nameStatus", assignedINatName = "iNaturalistTaxonName",
              assignRanks = c("kingdom", "phylum", "subphylum", "class", "subclass", "superorder", "order", "infraorder",
                              "superfamily", "family", "subfamily", "tribe", "genus", "species", "subspecies",
                              "variety", "hybrid"),
              sanitize = TRUE, phylumField = "phylum"),
  DwCR = list(iNatName = "species", rawName = "species", iNatId = "iNaturalistTaxonId", nameStatus = "nameStatus",
              assignedINatName = "iNaturalistTaxonName", assignRanks = common_ranks, sanitize = TRUE),
  reintegrated = list(iNatName = "iNaturalist taxon name", rawName = "Taxon name", iNatId = "iNaturalist taxon ID",
                      nameStatus = "nameStatus", assignedINatName = "iNaturalist taxon name"),
  iNat = list(iNatName = "scientific_name", rawName = "scientific_name", iNatId = "taxon_id",
              nameStatus = "nameStatus", assignedINatName = "scientific_name", assignRanks = common_ranks),
  Saanich = list(iNatName = "iNaturalistTaxonName", rawName = "iNaturalistTaxonName", iNatId = "iNaturalistTaxonId",
                 nameStatus = "nameStatus", assignedINatName = "iNaturalistTaxonName", assignRanks = common_ranks,
                 sanitize = TRUE)
)

# A column's values, "" where the column is absent or a value missing
column <- function(data, field, n) {
  values <- if (!is.null(field) && field %in% names(data)) as.character(data[[field]]) else rep("", n)
  ifelse(is.na(values), "", values)
}

#' Start assigning the names of a data frame to the iNaturalist taxonomy
#'
#' Resolves the names against the dumps, and submits those the dumps do not settle exactly to the taxon service,
#' with the taxa whose details are wanted, returning at once. The result may be saved, e.g. with [saveRDS()], and
#' passed to [finish_assignment()] later, within an hour of the service finishing the job. [assign_taxa()] does both.
#' @param data A data frame with a row for each name.
#' @param strategy The name of one of [assign_strategies], or a strategy of the same form.
#' @param overrides Optional list overriding fields of the strategy, e.g. `list(phylum = "Tracheophyta")` or
#'   `list(phylumField = "Phylum")`.
#' @param swaps Optional data frame of names to swap before lookup, with columns `Supplied name` and `Preferred name`.
#' @param no_rank If `TRUE`, no rank is used to choose between taxa bearing the same name.
#' @param dumps The dumps, as opened by [open_dumps()]. Opened, and closed afterwards, if not given.
#' @param offline If `TRUE`, the service is not asked: names are assigned from the dumps alone, and the taxa table
#'   lacks common names and images.
#' @param service The taxon service's base URL.
#' @param quiet If `TRUE`, report nothing.
#' @return An object of class `taxonomy_assignment_pending`.
#' @export
#' @examples
#' dumps <- example_dumps()
#' data <- data.frame(scientificName = c("Typha latifolia", "Typha sp.", "Typha oldname"),
#'                    phylum = "Tracheophyta")
#' pending <- start_assignment(data, "DwCA", dumps = dumps, offline = TRUE)
#' pending
#' result <- finish_assignment(pending, dumps)
#' result$assigned
#' close_dumps(dumps)
#' \dontrun{
#' # Through the taxon service, keeping the pending assignment to collect in a later session
#' pending <- start_assignment(data, "DwCA")
#' saveRDS(pending, "pending.rds")
#' result <- finish_assignment(readRDS("pending.rds"))
#' }
start_assignment <- function(data, strategy = "DwCA", overrides = list(), swaps = NULL, no_rank = FALSE, dumps = NULL,
                             offline = FALSE, service = taxon_service(), quiet = FALSE) {
  s <- utils::modifyList(if (is.character(strategy)) assign_strategies[[strategy]] else strategy, overrides)
  if (is.null(s)) {
    stop("Unknown strategy ", strategy, " - choose one of ", paste(names(assign_strategies), collapse = ", "))
  }
  own_dumps <- is.null(dumps)
  if (own_dumps) {
    dumps <- open_dumps(quiet = quiet)
    on.exit(close_dumps(dumps))
  }
  n <- nrow(data)
  in_name <- column(data, s[["iNatName"]], n)
  raw <- ifelse(in_name != "", in_name, column(data, s[["rawName"]], n))
  if (!is.null(swaps)) {
    preferred <- swaps[["Preferred name"]][match(raw, swaps[["Supplied name"]])]
    raw <- ifelse(is.na(preferred) | preferred == "", raw, preferred)
  }
  phylum_values <- column(data, s[["phylumField"]], n)
  phylum <- adapt_phylum(ifelse(phylum_values != "", phylum_values, s[["phylum"]] %||% ""))
  rank_values <- column(data, s[["rankField"]], n)
  rank <- if (no_rank) rep(NA_character_, n) else ifelse(rank_values != "", rank_values, s[["rank"]] %||% NA_character_)
  queries <- data.frame(name = if (isTRUE(s[["sanitize"]])) sanitize_species_name(raw) else raw, phylum = phylum,
                        rank = rank, stringsAsFactors = FALSE)
  local <- timed(quiet, paste("Resolving", n, "names against the dumps"),
                 resolve_names(dumps, queries$name, queries$phylum, queries$rank))
  local$supplied <- raw
  keys <- paste(local$name, local$phylum, local$rank, sep = "|")
  to_api <- !local$final & !local$method %in% c("no-phylum", "unknown-phylum") & !duplicated(keys)
  api_queries <- local[to_api, c("name", "phylum", "rank")]
  # Details are asked for the taxa the dumps assign, and their ancestors - the service adds those the API assigns
  detail_ids <- taxa_table_ids(dumps, local$id)
  say(quiet, sum(local$final), " of ", n, " names settled by the dumps; ", nrow(api_queries),
      " distinct names to be looked up through the taxon service, with ", length(detail_ids), " taxa's details")
  job <- if (offline) NULL else submit_job(api_queries, detail_ids, service)
  if (!is.null(job)) {
    say(quiet, "Submitted job ", job$id, " to ", service)
  }
  structure(list(data = data, strategy = s, local = local, api_queries = api_queries, detail_ids = detail_ids,
                 job = job, service = service, dumps_file = dumps$file, dumps_meta = dumps$meta,
                 submitted_at = Sys.time()),
            class = "taxonomy_assignment_pending")
}

#' @export
print.taxonomy_assignment_pending <- function(x, ...) {
  cat("Assignment of ", nrow(x$data), " names, ", nrow(x$api_queries), " awaiting ",
      if (is.null(x$job)) "nothing (offline)" else paste0("job ", x$job$id, " at ", x$service), "\n", sep = "")
  invisible(x)
}

# Register taxa from the service which the dumps do not hold, so that their lineages and ranks may be found
register_taxa <- function(dumps, taxa) {
  for (i in seq_len(nrow(taxa))) {
    if (is.null(taxon_record(dumps, taxa$id[i]))) {
      ancestry <- if (is.na(taxa$ancestry[i]) || taxa$ancestry[i] == "") character() else
        strsplit(taxa$ancestry[i], "/", fixed = TRUE)[[1]]
      assign(taxa$id[i], list(id = taxa$id[i], name = taxa$name[i], rank = taxa$rank[i], rank_level = NA_real_,
                              active = taxa$active[i], phylum = NA_character_, ancestry = ancestry),
             envir = dumps$records)
    }
  }
}

# Merge the dumps' resolutions with the API's, as nameAssigner.js's resolveOne does
merge_resolutions <- function(local, api, offline) {
  merged <- local
  merged$assignedId <- ifelse(local$final, local$id, NA_character_)
  merged$assignedName <- ifelse(local$final, local$iNaturalistTaxonName, NA_character_)
  merged$assignedStatus <- ifelse(local$final, local$nameStatus, NA_character_)
  merged$assignedMethod <- local$method
  review <- list()
  for (i in which(!local$final & !local$method %in% c("no-phylum", "unknown-phylum"))) {
    a <- api[i, ]
    usable <- !is.na(a$apiId) && a$phylumMatch
    if (usable && a$apiStatus != "invalid") {
      merged[i, c("assignedId", "assignedName", "assignedStatus", "assignedMethod")] <-
        list(a$apiId, a$apiName, a$apiStatus, "api")
    } else if (!is.na(local$id[i])) {
      merged[i, c("assignedId", "assignedName", "assignedStatus")] <-
        list(local$id[i], local$iNaturalistTaxonName[i], "unaccepted")
    } else if (usable) {
      merged[i, c("assignedId", "assignedName", "assignedStatus", "assignedMethod")] <-
        list(a$apiId, a$apiName, a$apiStatus, "api")
    }
    review[[length(review) + 1]] <- data.frame(
      name = local$supplied[i], queried = local$name[i], phylum = local$phylum[i], dumpMethod = local$method[i],
      dumpId = local$id[i] %|NA|% "", dumpName = local$iNaturalistTaxonName[i] %|NA|% "",
      dumpCandidates = local$candidates[i], apiId = a$apiId %|NA|% "", apiName = a$apiName %|NA|% "",
      apiStatus = if (offline) "offline" else if (is.na(a$apiId)) "none" else if (a$phylumMatch) a$apiStatus else
        "wrong phylum",
      assignedId = merged$assignedId[i] %|NA|% "", assignedName = merged$assignedName[i] %|NA|% "",
      agree = if (!is.na(local$id[i]) && !is.na(a$apiId)) as.character(local$id[i] == a$apiId) else "",
      stringsAsFactors = FALSE)
  }
  review <- do.call(rbind, review)
  list(merged = merged, review = if (is.null(review)) NULL else review[!duplicated(review$queried), ])
}

# The left side unless it is NA
`%|NA|%` <- function(x, y) {
  ifelse(is.na(x), y, x)
}

#' Finish assigning names to the iNaturalist taxonomy
#'
#' Waits for the taxon service's job, polling it once a minute, merges its answers with the dumps', and assembles the
#' outputs assignBNames.js writes.
#' @param pending The assignment, as returned by [start_assignment()].
#' @param dumps The dumps, as opened by [open_dumps()] - the database the assignment was started with. Opened, and
#'   closed afterwards, if not given.
#' @param poll_seconds The longest interval between polls of the service.
#' @param quiet If `TRUE`, report nothing.
#' @return An object of class `taxonomy_assignment`: a list of `assigned`, the rows with the taxon's id, name and name
#'   status and its higher ranks; `taxa`, the taxa table; `mismatches`, the names which could not be assigned;
#'   `review`, every name the dumps did not settle exactly, with the answers of both routes; `methods`, the count
#'   of rows resolved by each method; and `rows_assigned`, the number of rows assigned a taxon.
#' @export
#' @examples
#' dumps <- example_dumps()
#' data <- data.frame(scientificName = c("Typha latifolia", "Typha oldname"), phylum = "Tracheophyta")
#' result <- finish_assignment(start_assignment(data, dumps = dumps, offline = TRUE), dumps)
#' result$taxa
#' result$review
#' close_dumps(dumps)
finish_assignment <- function(pending, dumps = NULL, poll_seconds = 60, quiet = FALSE) {
  if (is.null(dumps)) {
    dumps <- open_dumps(pending$dumps_file, check_days = Inf, quiet = quiet)
    on.exit(close_dumps(dumps))
  }
  if (!identical(dumps$meta$loadedAt, pending$dumps_meta$loadedAt)) {
    warning("The dumps at ", dumps$file, " have been rebuilt since the assignment was started")
  }
  local <- pending$local
  keys <- paste(local$name, local$phylum, local$rank, sep = "|")
  api_queries <- pending$api_queries
  api_keys <- paste(api_queries$name, api_queries$phylum, api_queries$rank, sep = "|")
  offline <- is.null(pending$job)
  details <- NULL
  # The API's answer for each distinct query
  n_api <- nrow(api_queries)
  api <- data.frame(apiId = rep(NA_character_, n_api), apiName = rep(NA_character_, n_api),
                    apiStatus = rep(NA_character_, n_api), phylumMatch = rep(FALSE, n_api), stringsAsFactors = FALSE)
  job <- pending$job
  # The queries the current job asks, and those already asked again
  asked <- seq_len(n_api)
  refreshed <- rep(FALSE, n_api)
  # Up to three rounds: the job submitted, then one asking again for names whose cached answers the dumps show to be
  # out of date, with the details of further taxa assigned, and then one for the details of any further taxa still
  round <- 1
  while (!is.null(job)) {
    answer <- wait_for_job(job, poll_seconds, pending$service, quiet)
    api[asked, ] <- job_names(answer)
    more <- job_taxa(answer)
    register_taxa(dumps, more)
    details <- rbind(details, more)
    # An answer is out of date if the dumps show its taxon to have gone inactive or been renamed
    stale <- vapply(seq_len(n_api), function(i) {
      record <- if (is.na(api$apiId[i])) NULL else taxon_record(dumps, api$apiId[i])
      !refreshed[i] && !is.null(record) && !is.na(record$rank_level) && (!record$active || record$name != api$apiName[i])
    }, logical(1))
    merged <- merge_resolutions(local, api[match(keys, api_keys), ], offline)$merged
    missing <- setdiff(taxa_table_ids(dumps, merged$assignedId), details$id)
    job <- NULL
    if (round < 3 && (any(stale) || length(missing) > 0)) {
      say(quiet, "Asking the taxon service again for ", sum(stale), " names whose cached answers are out of date, ",
          "and for the details of ", length(missing), " further taxa")
      refreshed <- refreshed | stale
      asked <- which(stale)
      job <- submit_job(cbind(api_queries[stale, , drop = FALSE], refresh = rep(TRUE, sum(stale))), missing,
                        pending$service)
      round <- round + 1
    }
  }
  merging <- merge_resolutions(local, api[match(keys, api_keys), ], offline)
  merged <- merging$merged
  s <- pending$strategy
  assigned <- pending$data
  has_id <- !is.na(merged$assignedId)
  assigned[[s[["iNatId"]]]] <- ifelse(has_id, merged$assignedId, "0")
  assigned[[s[["assignedINatName"]]]] <- ifelse(has_id, merged$assignedName, "")
  assigned[[s[["nameStatus"]]]] <- ifelse(has_id, merged$assignedStatus, "unknown")
  if (!is.null(s[["assignRanks"]])) {
    rank_rows <- lapply(seq_len(nrow(merged)), function(i) {
      if (has_id[i]) lineage_ranks(dumps, merged$assignedId[i], s[["assignRanks"]]) else NULL
    })
    for (rank in ranks[ranks %in% s[["assignRanks"]]]) {
      values <- vapply(rank_rows, function(row) if (is.null(row)) NA_character_ else row[[rank]], character(1))
      existing <- if (rank %in% names(assigned)) as.character(assigned[[rank]]) else rep(NA_character_, nrow(merged))
      assigned[[rank]] <- ifelse(has_id, values, existing)
    }
  }
  mismatches <- unique(data.frame(taxonName = local$supplied[!has_id],
                                  originalName = column(pending$data, s[["rawName"]], nrow(merged))[!has_id],
                                  stringsAsFactors = FALSE))
  structure(list(
    assigned = assigned,
    taxa = taxa_table(dumps, merged$assignedId, details),
    mismatches = mismatches,
    review = merging$review,
    methods = table(merged$assignedMethod),
    rows_assigned = sum(has_id)
  ), class = "taxonomy_assignment")
}

#' Assign the names of a data frame to the iNaturalist taxonomy
#'
#' [start_assignment()] followed by [finish_assignment()] - see those for the arguments and result.
#' @param data A data frame with a row for each name.
#' @param strategy The name of one of [assign_strategies], or a strategy of the same form.
#' @param ... Further arguments to [start_assignment()].
#' @param dumps The dumps, as opened by [open_dumps()]. Opened, and closed afterwards, if not given - which the first
#'   time fetches the dumps and builds their database.
#' @param poll_seconds The longest interval between polls of the service.
#' @param quiet If `TRUE`, report nothing.
#' @return An object of class `taxonomy_assignment` - see [finish_assignment()].
#' @export
#' @examples
#' dumps <- example_dumps()
#' data <- data.frame(scientificName = c("Typha latifolia L.", "Typha x glauca", "Typha oldname"),
#'                    phylum = "Anthophyta")
#' result <- assign_taxa(data, "DwCA", dumps = dumps, offline = TRUE)
#' result
#' result$assigned[, c("scientificName", "iNaturalistTaxonId", "iNaturalistTaxonName",
#'                     "nameStatus", "genus")]
#' close_dumps(dumps)
#' \dontrun{
#' # Names the dumps do not settle are looked up through the taxon service at api.imerss.org
#' result <- assign_taxa(read.csv("checklist.csv"), "DwCA")
#' write_assignment(result, "checklist")
#' }
assign_taxa <- function(data, strategy = "DwCA", ..., dumps = NULL, poll_seconds = 60, quiet = FALSE) {
  if (is.null(dumps)) {
    dumps <- open_dumps(quiet = quiet)
    on.exit(close_dumps(dumps))
  }
  pending <- start_assignment(data, strategy, ..., dumps = dumps, quiet = quiet)
  finish_assignment(pending, dumps, poll_seconds, quiet)
}

#' @export
print.taxonomy_assignment <- function(x, ...) {
  cat("Assigned ", x$rows_assigned, " of ", nrow(x$assigned), " rows; ", nrow(x$taxa), " taxa; ", if (is.null(x$review)) 0 else nrow(x$review),
      " names for review\n", sep = "")
  print(x$methods)
  invisible(x)
}

#' Write an assignment's outputs as assignBNames.js writes them
#'
#' @param assignment The assignment, as returned by [assign_taxa()] or [finish_assignment()].
#' @param trunk The path to which "-assigned.csv", "-assigned-taxa.csv", "-mismatches.csv" and "-review.csv" are
#'   appended.
#' @return The paths written, invisibly.
#' @export
#' @examples
#' dumps <- example_dumps()
#' data <- data.frame(scientificName = c("Typha latifolia", "Nothing"), phylum = "Tracheophyta")
#' result <- assign_taxa(data, dumps = dumps, offline = TRUE)
#' written <- write_assignment(result, file.path(tempdir(), "example"))
#' basename(written)
#' unlink(written)
#' close_dumps(dumps)
write_assignment <- function(assignment, trunk) {
  outputs <- list(assigned = assignment$assigned, `assigned-taxa` = assignment$taxa,
                  mismatches = assignment$mismatches, review = assignment$review)
  outputs <- Filter(function(output) !is.null(output) && nrow(output) > 0, outputs)
  paths <- paste0(trunk, "-", names(outputs), ".csv")
  for (i in seq_along(outputs)) {
    utils::write.csv(outputs[[i]], paths[i], row.names = FALSE, na = "", fileEncoding = "UTF-8")
  }
  invisible(paths)
}
