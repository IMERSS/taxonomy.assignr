# Resolution of names against the dumps - a port of dumpResolver.resolve in imerss-bioinfo's
# src/iNaturalist/dumpResolver.js, which must be kept in step with it. A name resolves, in order of preference, as
#   "inat-exact"            - an exact match to one active iNaturalist taxon of the phylum - where several bear the
#                             name, the one of the rank supplied, or else the most specific
#   "inat-hybrid-sign"      - an exact match once a hybrid sign is inserted, e.g. "Typha glauca" for "Typha x glauca"
#   "col-synonymy"          - via COL, whose cluster for the name (its accepted usage with all synonyms) holds the
#                             name of exactly one active iNaturalist taxon
#   "col-accepted-pref"     - as above where several match, preferring the one bearing COL's accepted name
#   "col-ancestor-collapse" - as above, taking the one which is an iNaturalist ancestor of all the others
#   "inat-ambiguous", "col-ambiguous", "unresolved" - no id
# Only the first two are final. Every other name is looked up through the taxon service, whose answer from
# iNaturalist's API prevails unless it is a fuzzy match or none - see merge_resolution.

# Methods which settle a name without the API
exact_methods <- c("inat-exact", "inat-hybrid-sign")

# Records of iNaturalist taxa from rows of inat_taxon, as a list of lists
inat_records <- function(rows) {
  lapply(seq_len(nrow(rows)), function(i) {
    list(id = rows$id[i], name = rows$name[i], rank = rows$rank[i], rank_level = rows$rank_level[i],
         active = rows$active[i] == 1, phylum = rows$phylum[i],
         ancestry = if (is.na(rows$ancestry[i]) || rows$ancestry[i] == "") character() else
           strsplit(rows$ancestry[i], "/", fixed = TRUE)[[1]])
  })
}

#' Look up the record of an iNaturalist taxon
#'
#' From the dumps, or for a taxon newer than the dumps, from the record the taxon service supplied.
#' @param dumps The dumps, as opened by [open_dumps()].
#' @param id The taxon's id.
#' @return A list of `id`, `name`, `rank`, `rank_level`, `active` and `ancestry`, the ids of the taxon's ancestors from
#'   the root, or `NULL` if the taxon is not known.
#' @export
#' @examples
#' dumps <- example_dumps()
#' str(taxon_record(dumps, "62782"))
#' close_dumps(dumps)
taxon_record <- function(dumps, id) {
  id <- as.character(id)
  record <- dumps$records[[id]]
  if (is.null(record)) {
    rows <- DBI::dbGetQuery(dumps$con, "SELECT * FROM inat_taxon WHERE id = ?", params = list(id))
    record <- if (nrow(rows) > 0) inat_records(rows)[[1]] else FALSE
    assign(id, record, envir = dumps$records)
  }
  if (isFALSE(record)) NULL else record
}

# The active iNaturalist taxa of a phylum bearing a name, narrowed where several do to those of the rank supplied, if
# any are, and then to those of the lowest rank level - dumpResolver.activeINat
active_inat <- function(dumps, phylum, name, rank = NULL) {
  rows <- DBI::dbGetQuery(dumps$con, "SELECT * FROM inat_taxon WHERE name_key = ? AND phylum = ? AND active = 1",
                          params = list(name_key(name), phylum))
  if (nrow(rows) > 1 && !is.null(rank) && !is.na(rank) && rank != "" && any(rows$rank == rank)) {
    rows <- rows[rows$rank == rank, ]
  }
  if (nrow(rows) > 1) {
    rows <- rows[rows$rank_level == min(rows$rank_level), ]
  }
  inat_records(rows)
}

# Active taxa for a name exactly, or failing that, for a binomial lacking its hybrid sign, with the sign inserted -
# dumpResolver.activeINatOrHybrid
active_inat_or_hybrid <- function(dumps, phylum, name, rank) {
  exact <- active_inat(dumps, phylum, name, rank)
  words <- strsplit(name, " ", fixed = TRUE)[[1]]
  hybrid <- if (length(exact) == 0 && length(words) == 2 && !grepl("\u00d7", name, fixed = TRUE)) {
    active_inat(dumps, phylum, paste(words[1], "\u00d7", words[2]), rank)
  } else {
    list()
  }
  if (length(hybrid) > 0) list(records = hybrid, hybrid_sign = TRUE) else list(records = exact, hybrid_sign = FALSE)
}

# Resolve one sanitized name of a phylum - dumpResolver.resolve
resolve_one <- function(dumps, name, phylum, rank) {
  result <- list(method = "unresolved", id = NA_character_, candidates = character(), note = "")
  found <- active_inat_or_hybrid(dumps, phylum, name, rank)
  exact <- found$records
  if (length(exact) == 1) {
    result$method <- if (found$hybrid_sign) "inat-hybrid-sign" else "inat-exact"
    result$id <- exact[[1]]$id
  } else if (length(exact) > 1) {
    result$method <- "inat-ambiguous"
    result$candidates <- vapply(exact, `[[`, character(1), "id")
  } else {
    con <- dumps$con
    key <- name_key(name)
    inactive <- DBI::dbGetQuery(con, "SELECT id FROM inat_taxon WHERE name_key = ? AND phylum = ? AND active = 0",
                                params = list(key, phylum))
    usages <- DBI::dbGetQuery(con, "SELECT id, accepted_id FROM col_usage WHERE name_key = ? AND phylum = ?",
                              params = list(key, phylum))
    accepted_ids <- unique(usages$accepted_id)
    accepted <- DBI::dbGetQuery(con, paste0("SELECT id, name FROM col_usage WHERE phylum = ? AND id IN (",
                                            paste(rep("?", length(accepted_ids)), collapse = ", "), ")"),
                                params = c(list(phylum), as.list(accepted_ids)))
    accepted_ids <- accepted_ids[accepted_ids %in% accepted$id]
    candidates <- list()
    for (accepted_id in accepted_ids) {
      synonyms <- DBI::dbGetQuery(con, paste("SELECT id, name FROM col_usage WHERE accepted_id = ? AND phylum = ?",
                                             "AND id <> accepted_id"), params = list(accepted_id, phylum))
      member_names <- c(accepted$name[accepted$id == accepted_id], synonyms$name)
      for (member_name in member_names) {
        for (record in active_inat(dumps, phylum, normalise_col_name(member_name))) {
          if (is.null(candidates[[record$id]])) {
            candidates[[record$id]] <- record
          }
        }
      }
    }
    result$note <- paste0(if (nrow(inactive) > 0) "inactive-in-iNat " else "",
                          if (nrow(usages) > 0) "in-COL" else "not-in-COL")
    if (length(candidates) == 1) {
      result$method <- "col-synonymy"
      result$id <- candidates[[1]]$id
    } else if (length(candidates) > 1) {
      accepted_names <- name_key(normalise_col_name(accepted$name[accepted$id %in% accepted_ids]))
      preferred <- Filter(function(record) name_key(record$name) %in% accepted_names, candidates)
      ancestor <- Filter(function(record) {
        all(vapply(candidates, function(other) identical(other, record) || record$id %in% other$ancestry, logical(1)))
      }, candidates)
      if (length(preferred) == 1) {
        result$method <- "col-accepted-pref"
        result$id <- preferred[[1]]$id
      } else if (length(ancestor) > 0) {
        result$method <- "col-ancestor-collapse"
        result$id <- ancestor[[1]]$id
      } else {
        result$method <- "col-ambiguous"
        result$candidates <- sort(names(candidates), method = "radix")
      }
    }
  }
  result
}

#' Resolve names against the taxonomy dumps
#'
#' Resolves each distinct combination of name, phylum and rank once. Names should already be sanitized, if they are to
#' be - see [sanitize_species_name()] - and phyla mapped onto iNaturalist's - see [adapt_phylum()].
#' @param dumps The dumps, as opened by [open_dumps()].
#' @param name Character vector of names.
#' @param phylum Character vector of iNaturalist phylum names, recycled to the length of `name`.
#' @param rank Optional character vector of ranks, used to choose between taxa bearing the same name.
#' @return A data frame with a row for each name: `name`, `phylum`, `rank`, `method`, `id`, `iNaturalistTaxonName`,
#'   `nameStatus` ("accepted" for an exact match, otherwise "unaccepted"), `final` (`TRUE` if the API need not be
#'   asked), `needsReview` (`TRUE` if resolved via COL), `candidates`, separated by ";", and `note`.
#' @export
#' @examples
#' dumps <- example_dumps()
#' # An exact match, one with a missing hybrid sign, and a synonym known only to the Catalogue of Life
#' resolve_names(dumps, c("Typha latifolia", "Typha glauca", "Typha oldname"), "Tracheophyta")
#' close_dumps(dumps)
resolve_names <- function(dumps, name, phylum, rank = NA_character_) {
  queries <- data.frame(name = as.character(name), phylum = as.character(phylum), rank = as.character(rank),
                        stringsAsFactors = FALSE)
  keys <- paste(queries$name, queries$phylum, queries$rank, sep = "|")
  distinct <- queries[!duplicated(keys), , drop = FALSE]
  phyla <- DBI::dbGetQuery(dumps$con, "SELECT name FROM inat_taxon WHERE rank = 'phylum' AND active = 1")$name
  results <- lapply(seq_len(nrow(distinct)), function(i) {
    query <- distinct[i, ]
    if (is.na(query$phylum) || query$phylum == "") {
      list(method = "no-phylum", id = NA_character_, candidates = character(), note = "")
    } else if (!query$phylum %in% phyla) {
      list(method = "unknown-phylum", id = NA_character_, candidates = character(), note = "")
    } else {
      resolve_one(dumps, query$name, query$phylum, query$rank)
    }
  })
  distinct$method <- vapply(results, `[[`, character(1), "method")
  distinct$id <- vapply(results, `[[`, character(1), "id")
  distinct$iNaturalistTaxonName <- vapply(distinct$id, function(id) {
    if (is.na(id)) NA_character_ else taxon_record(dumps, id)$name
  }, character(1), USE.NAMES = FALSE)
  distinct$nameStatus <- ifelse(is.na(distinct$id), NA_character_,
                                ifelse(distinct$method == "inat-exact", "accepted", "unaccepted"))
  distinct$final <- distinct$method %in% exact_methods
  distinct$needsReview <- !is.na(distinct$id) & !distinct$final
  distinct$candidates <- vapply(results, function(result) paste(result$candidates, collapse = ";"), character(1))
  distinct$note <- vapply(results, `[[`, character(1), "note")
  togo <- distinct[match(keys, keys[!duplicated(keys)]), , drop = FALSE]
  rownames(togo) <- NULL
  togo
}
