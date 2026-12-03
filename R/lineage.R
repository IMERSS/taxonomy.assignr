# Ranks and the taxa table from the dumps - ports of common.assignRanks and nameAssigner's lineage and taxa in
# imerss-bioinfo, which must be kept in step with them.

#' A taxon and its ancestors, nearest first
#'
#' @param dumps The dumps, as opened by [open_dumps()].
#' @param id The taxon's id.
#' @return A list of the records of the taxon and its known ancestors - see [taxon_record()] - or an empty list if
#'   the taxon is not known.
#' @export
#' @examples
#' dumps <- example_dumps()
#' vapply(lineage(dumps, "62782"), function(record) record$name, character(1))
#' close_dumps(dumps)
lineage <- function(dumps, id) {
  record <- taxon_record(dumps, id)
  if (is.null(record)) {
    list()
  } else {
    ancestors <- lapply(rev(record$ancestry), function(ancestor) taxon_record(dumps, ancestor))
    c(list(record), Filter(Negate(is.null), ancestors))
  }
}

#' The names of a taxon's lineage at given ranks
#'
#' As `common.assignRanks` assigns them into a row: a species is named by its epithet alone, and where the taxon is a
#' complex, it is named as the species.
#' @param dumps The dumps, as opened by [open_dumps()].
#' @param id The taxon's id.
#' @param fields Character vector of ranks, lower case.
#' @return A named character vector, holding for each of `fields` among the ranks iNaturalist assigns the name at that
#'   rank, or "" if the lineage has none.
#' @export
#' @examples
#' dumps <- example_dumps()
#' lineage_ranks(dumps, "62782", c("kingdom", "family", "genus", "species"))
#' close_dumps(dumps)
lineage_ranks <- function(dumps, id, fields) {
  taxa <- lineage(dumps, id)
  indexed <- character()
  is_complex <- length(taxa) > 0 && taxa[[1]]$rank == "complex"
  for (record in taxa) {
    rank <- if (is_complex && record$rank == "complex") "species" else record$rank
    indexed[[rank]] <- if (rank == "species") {
      epithet <- strsplit(record$name, " ", fixed = TRUE)[[1]][2]
      if (is.na(epithet)) "" else epithet
    } else {
      record$name
    }
  }
  wanted <- ranks[ranks %in% fields]
  stats::setNames(vapply(wanted, function(rank) if (rank %in% names(indexed)) indexed[[rank]] else "", character(1)),
                  wanted)
}

#' Ids of the taxa of a taxa table
#'
#' The taxa assigned, with each of their ancestors of a rank held in a taxa table.
#' @param dumps The dumps, as opened by [open_dumps()].
#' @param ids The ids of the taxa assigned.
#' @return Character vector of the ids, each once.
#' @export
#' @examples
#' dumps <- example_dumps()
#' taxa_table_ids(dumps, c("62781", "62782"))
#' close_dumps(dumps)
taxa_table_ids <- function(dumps, ids) {
  ids <- unique(as.character(ids[!is.na(ids)]))
  ancestors <- unlist(lapply(ids, function(id) {
    vapply(Filter(function(record) record$rank %in% store_ranks, lineage(dumps, id)[-1]), `[[`, character(1), "id")
  }))
  unique(c(ids, ancestors))
}

#' Assemble the taxa table the visualisations read
#'
#' Each taxon assigned, with every ancestor of a rank held in a taxa table, each with its nearest such ancestor as its
#' parent, its name and rank from the dumps, and its common name and image from the details the taxon service
#' supplied, as `nameAssigner.taxa` assembles it. The rows are sorted from the root downwards.
#' @param dumps The dumps, as opened by [open_dumps()].
#' @param ids The ids of the taxa assigned.
#' @param details Optional data frame of taxon details from the service, with columns `id`, `commonName` and
#'   `iNaturalistTaxonImage`.
#' @return A data frame with columns `id`, `parentId`, `iNaturalistTaxonName`, `commonName`, `rank` and
#'   `iNaturalistTaxonImage`.
#' @export
#' @examples
#' dumps <- example_dumps()
#' taxa_table(dumps, c("62781", "62782"))
#' close_dumps(dumps)
taxa_table <- function(dumps, ids, details = NULL) {
  table_ids <- taxa_table_ids(dumps, ids)
  rows <- lapply(table_ids, function(id) {
    taxa <- lineage(dumps, id)
    parent <- Find(function(record) record$rank %in% store_ranks, taxa[-1])
    if (is.null(parent) && id != life_id) {
      message("Cannot find parent taxon for taxon ", id, " ", if (length(taxa) > 0) taxa[[1]]$name else "")
      NULL
    } else {
      data.frame(id = id, parentId = if (is.null(parent)) NA_character_ else parent$id, depth = length(taxa),
                 iNaturalistTaxonName = taxa[[1]]$name, rank = taxa[[1]]$rank, stringsAsFactors = FALSE)
    }
  })
  table <- do.call(rbind, Filter(Negate(is.null), rows))
  if (is.null(table)) {
    table <- data.frame(id = character(), parentId = character(), depth = integer(), iNaturalistTaxonName = character(),
                        rank = character(), stringsAsFactors = FALSE)
  }
  detail_index <- if (is.null(details)) integer() else match(table$id, as.character(details$id))
  table$commonName <- if (is.null(details)) NA_character_ else details$commonName[detail_index]
  table$iNaturalistTaxonImage <- if (is.null(details)) NA_character_ else details$iNaturalistTaxonImage[detail_index]
  # As assignBNames.js orders them: by depth, and within a depth by id
  table <- table[order(table$depth, as.numeric(table$id)), c("id", "parentId", "iNaturalistTaxonName", "commonName",
                                                            "rank", "iNaturalistTaxonImage")]
  rownames(table) <- NULL
  table
}
