# The taxonomy dumps, and the database built from them on this machine:
#   - iNaturalist's open data taxa table, https://inaturalist-open-data.s3.amazonaws.com/taxa.csv.gz (tab separated:
#     taxon_id, ancestry, rank_level, rank, name, active), which holds inactive taxa as well as active ones, published
#     monthly
#   - the newest Catalogue of Life Extended Release (COL XR), as GBIF uses for its backbone, in ColDP form from
#     ChecklistBank - its NameUsage.tsv, in which a synonym's parentID is its accepted usage
# The database has the schema of imerss-bioinfo's src/iNaturalist/loadDumps.js, so that either can read the other's,
# and is built as that script builds it, in bounded memory.

inat_taxa_url <- "https://inaturalist-open-data.s3.amazonaws.com/taxa.csv.gz"
checklistbank <- "https://api.checklistbank.org"
dumps_db_file <- "taxonomy-dumps.sqlite3"

#' The directory holding the taxonomy dumps
#'
#' By default the package's cache directory for this user, as [tools::R_user_dir()] gives - not the package's own
#' directory, which may not be writable and is replaced on each install. Set the option `taxonomy.assignr.dumps_dir`
#' or the environment variable `TAXONOMY_ASSIGNR_DUMPS` to keep them elsewhere, e.g. on a larger disk - the database
#' takes about 2 GB, and up to about 3 GB more while it is being built.
#' @return The path of the directory.
#' @export
#' @examples
#' dumps_dir()
dumps_dir <- function() {
  from_env <- Sys.getenv("TAXONOMY_ASSIGNR_DUMPS")
  getOption("taxonomy.assignr.dumps_dir",
            if (nzchar(from_env)) from_env else tools::R_user_dir("taxonomy.assignr", "cache"))
}

#' Find the newest releases of the taxonomy dumps
#'
#' @return A list of `inat_release`, the date of iNaturalist's taxa table, and `col_key` and `col_release`, the
#'   ChecklistBank dataset key and issue date of the newest COL Extended Release.
#' @export
#' @examples
#' \donttest{
#' # Asks iNaturalist's open data bucket and ChecklistBank
#' releases <- tryCatch(latest_dump_releases(), error = function(e) NULL)
#' releases
#' }
latest_dump_releases <- function() {
  head <- httr2::req_perform(httr2::req_method(user_agent(httr2::request(inat_taxa_url)), "HEAD"))
  modified <- httr2::resp_header(head, "Last-Modified")
  inat_release <- format(as.Date(curl::parse_date(modified), tz = "UTC"))
  # The newest dataset released from COL (dataset 3) with origin "xrelease"
  req <- httr2::req_url_path_append(httr2::request(checklistbank), "dataset")
  req <- httr2::req_url_query(req, releasedFrom = 3, limit = 10, sortBy = "created", reverse = "false")
  datasets <- httr2::resp_body_json(httr2::req_perform(user_agent(req)))
  xreleases <- Filter(function(dataset) identical(dataset$origin, "xrelease"), datasets$result)
  if (length(xreleases) == 0) {
    stop("No COL Extended Release found at ", checklistbank)
  }
  list(inat_release = inat_release, col_key = as.character(xreleases[[1]]$key),
       col_release = as.character(xreleases[[1]]$issued))
}

#' Read the record of the dumps a database was built from
#'
#' @param db_file Path of the database.
#' @return A named list of the database's table `meta`, or `NULL` if there is no database.
#' @export
#' @examples
#' dumps <- example_dumps()
#' dumps_meta(dumps$file)
#' close_dumps(dumps)
dumps_meta <- function(db_file = file.path(dumps_dir(), dumps_db_file)) {
  if (file.exists(db_file)) {
    con <- DBI::dbConnect(RSQLite::SQLite(), db_file, flags = RSQLite::SQLITE_RO)
    on.exit(DBI::dbDisconnect(con))
    meta <- DBI::dbGetQuery(con, "SELECT key, value FROM meta")
    stats::setNames(as.list(meta$value), meta$key)
  } else {
    NULL
  }
}

#' Fetch the newest taxonomy dumps and build the database from them
#'
#' Downloads iNaturalist's taxa table (about 40 MB) and the newest COL Extended Release (about 180 MB), unless the
#' database was already built from both, and builds the database - which takes a few minutes and about 2 GB of disk.
#' The downloads are deleted once the database is built.
#' @param dir The directory to hold the dumps and database.
#' @param force If `TRUE`, fetch and build even if the database was built from the newest dumps.
#' @param quiet If `TRUE`, report nothing.
#' @return The path of the database, invisibly.
#' @export
#' @examples
#' \dontrun{
#' # Downloads about 220 MB and builds a database of about 2 GB, in a minute or two
#' update_dumps()
#' }
update_dumps <- function(dir = dumps_dir(), force = FALSE, quiet = FALSE) {
  dir <- path.expand(dir)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  db_file <- file.path(dir, dumps_db_file)
  latest <- latest_dump_releases()
  meta <- dumps_meta(db_file)
  if (!force && identical(meta$inatRelease, latest$inat_release) && identical(meta$colRelease, latest$col_release)) {
    say(quiet, "The dumps in ", db_file, " are the newest: iNaturalist ", latest$inat_release, ", COL XR ",
        latest$col_release)
  } else {
    downloads <- file.path(dir, "downloads")
    dir.create(downloads, showWarnings = FALSE)
    inat_file <- file.path(downloads, paste0("inat-taxa-", latest$inat_release, ".csv"))
    col_zip <- file.path(downloads, paste0("col-xr-", latest$col_release, ".zip"))
    download(inat_taxa_url, inat_file, quiet)
    # The table is served gzipped, but with a content encoding which may have the download unpack it - readr chooses
    # how to read a file by its extension, so the file is named for what arrived
    if (identical(readBin(inat_file, "raw", 2), as.raw(c(0x1f, 0x8b)))) {
      file.rename(inat_file, paste0(inat_file, ".gz"))
      inat_file <- paste0(inat_file, ".gz")
    }
    download(paste0(checklistbank, "/dataset/", latest$col_key, "/export.zip?format=ColDP"), col_zip, quiet)
    utils::unzip(col_zip, files = "NameUsage.tsv", exdir = downloads)
    col_file <- file.path(downloads, "NameUsage.tsv")
    build_dumps_db(inat_file, col_file, db_file, quiet = quiet,
                   meta = list(inatRelease = latest$inat_release, colRelease = latest$col_release,
                               colKey = latest$col_key))
    unlink(downloads, recursive = TRUE)
  }
  invisible(db_file)
}

# Download a URL to a file, unless the file is already there - writing it beside, then moving it into place
download <- function(url, file, quiet) {
  if (!file.exists(file)) {
    say(quiet, "Downloading ", url)
    partial <- paste0(file, ".part")
    req <- httr2::req_retry(user_agent(httr2::request(url)), max_tries = 3)
    httr2::req_perform(req, path = partial)
    file.rename(partial, file)
  }
}

# The SQL of loadDumps.js - the schema, and the indexes created once the tables are filled
db_schema <- c(
  "CREATE TABLE meta (key TEXT PRIMARY KEY, value TEXT)",
  paste("CREATE TABLE inat_taxon (id TEXT PRIMARY KEY, ancestry TEXT, rank_level REAL, rank TEXT, name TEXT,",
        "name_key TEXT, active INTEGER, phylum TEXT)"),
  paste("CREATE TABLE col_usage (id TEXT PRIMARY KEY, parent_id TEXT, status TEXT, rank TEXT, name TEXT,",
        "name_key TEXT, accepted_id TEXT, phylum TEXT)")
)
db_indexes <- c(
  "CREATE INDEX inat_taxon_name ON inat_taxon (name_key, phylum)",
  "CREATE INDEX col_usage_name ON col_usage (name_key, phylum)",
  "CREATE INDEX col_usage_accepted ON col_usage (accepted_id, phylum)"
)

# Read a tab separated dump in chunks of all-character columns, without interpreting quotes, as the dumps are written
read_dump_chunked <- function(file, callback, chunk_size = 100000) {
  readr::read_tsv_chunked(file, readr::SideEffectChunkCallback$new(callback), chunk_size = chunk_size,
                          col_types = readr::cols(.default = readr::col_character()), quote = "", na = character(),
                          trim_ws = FALSE, progress = FALSE)
}

#' Build the database of taxonomy dumps
#'
#' Loads iNaturalist's taxa table and a COL NameUsage.tsv into a new SQLite database, with the schema and contents
#' which imerss-bioinfo's loadDumps.js writes, replacing any database at the same path once complete. The dumps are
#' read in chunks, and working tables built in SQLite, so that memory stays bounded whatever their size.
#' @param inat_taxa Path of iNaturalist's taxa table, `taxa.csv` or `taxa.csv.gz`.
#' @param col Path of COL's `NameUsage.tsv`.
#' @param output Path of the database to be written.
#' @param cache_mib SQLite's page cache, in MiB, for each of the database and its staging database.
#' @param meta Further entries for the table `meta`.
#' @param quiet If `TRUE`, report nothing.
#' @return The path of the database, invisibly.
#' @export
#' @examples
#' db <- tempfile(fileext = ".sqlite3")
#' build_dumps_db(system.file("extdata", "example-inat-taxa.csv", package = "taxonomy.assignr"),
#'                system.file("extdata", "example-NameUsage.tsv", package = "taxonomy.assignr"), db)
#' dumps_meta(db)
#' unlink(db)
build_dumps_db <- function(inat_taxa, col, output, cache_mib = 64, meta = list(), quiet = FALSE) {
  # SQLite does not expand "~" in the staging database's path
  output <- path.expand(output)
  building <- paste0(output, ".building")
  staging <- paste0(output, ".staging")
  unlink(c(building, staging))
  con <- DBI::dbConnect(RSQLite::SQLite(), building)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "ATTACH DATABASE ? AS staging", params = list(staging))
  for (pragma in c("journal_mode = OFF", "synchronous = OFF", "staging.journal_mode = OFF",
                   "staging.synchronous = OFF", "temp_store = FILE", paste0("cache_size = -", cache_mib * 1024),
                   paste0("staging.cache_size = -", cache_mib * 1024))) {
    DBI::dbExecute(con, paste("PRAGMA", pragma))
  }
  for (statement in db_schema) {
    DBI::dbExecute(con, statement)
  }
  DBI::dbBegin(con)
  inat_count <- timed(quiet, paste("Loading", inat_taxa), load_inat(con, inat_taxa))
  col_count <- timed(quiet, paste("Loading", col), load_col(con, col, quiet))
  meta <- c(list(inatTaxa = normalizePath(inat_taxa), col = normalizePath(col),
                 loadedAt = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                 loadedBy = paste0("taxonomy.assignr ", utils::packageVersion("taxonomy.assignr"))), meta)
  DBI::dbExecute(con, "INSERT INTO meta VALUES (?, ?)",
                 params = list(names(meta), vapply(meta, as.character, character(1))))
  DBI::dbCommit(con)
  DBI::dbExecute(con, "DETACH DATABASE staging")
  unlink(staging)
  timed(quiet, "Indexing", for (statement in db_indexes) DBI::dbExecute(con, statement))
  timed(quiet, "Analysing", DBI::dbExecute(con, "ANALYZE"))
  DBI::dbDisconnect(con)
  on.exit()
  file.rename(building, output)
  say(quiet, "Loaded ", inat_count, " iNaturalist taxa and ", col_count, " COL usages into ", output)
  invisible(output)
}

# Load iNaturalist's taxa table into inat_taxon, each taxon given the name of the phylum among its ancestors. The file
# is read twice: first for the phyla, then for the taxa.
load_inat <- function(con, file) {
  phyla <- character()
  read_dump_chunked(file, function(chunk, pos) {
    is_phylum <- chunk$rank == "phylum"
    phyla <<- c(phyla, stats::setNames(chunk$name[is_phylum], chunk$taxon_id[is_phylum]))
  })
  count <- 0
  read_dump_chunked(file, function(chunk, pos) {
    ancestries <- strsplit(chunk$ancestry, "/", fixed = TRUE)
    phylum_id <- mapply(function(id, ancestry) {
      if (id %in% names(phyla)) {
        id
      } else {
        found <- ancestry[ancestry %in% names(phyla)]
        if (length(found) > 0) found[1] else NA_character_
      }
    }, chunk$taxon_id, ancestries, USE.NAMES = FALSE)
    rank_level <- suppressWarnings(as.numeric(chunk$rank_level))
    DBI::dbExecute(con, "INSERT INTO inat_taxon VALUES (?, ?, ?, ?, ?, ?, ?, ?)", params = list(
      chunk$taxon_id, chunk$ancestry, ifelse(is.na(rank_level), 0, rank_level), chunk$rank, chunk$name,
      name_key(chunk$name), as.integer(chunk$active == "true"), unname(phyla[phylum_id])
    ))
    count <<- count + nrow(chunk)
  })
  count
}

# Load a COL ColDP NameUsage.tsv into col_usage, in the three stages of loadDumps.loadCol: the raw usages into the
# staging database, then the phylum of each accepted usage by walking down the tree of accepted usages from each
# phylum, then col_usage, each usage taking the phylum of its accepted usage
load_col <- function(con, file, quiet) {
  DBI::dbExecute(con, paste("CREATE TABLE staging.col_raw (id TEXT PRIMARY KEY, parent_id TEXT, status TEXT,",
                            "rank TEXT, name TEXT, name_key TEXT, accepted_id TEXT)"))
  count <- 0
  timed(quiet, "  Inserting usages", read_dump_chunked(file, function(chunk, pos) {
    id <- chunk[[1]]
    parent_id <- chunk[[2]]
    status <- chunk[[3]]
    name <- chunk[[5]]
    # Where an id recurs, the last row read prevails
    DBI::dbExecute(con, "INSERT OR REPLACE INTO staging.col_raw VALUES (?, ?, ?, ?, ?, ?, ?)", params = list(
      id, parent_id, status, chunk[[4]], name, name_key(normalise_col_name(name)),
      ifelse(is_synonym_status(status), parent_id, id)
    ))
    count <<- count + nrow(chunk)
  }))
  timed(quiet, "  Finding the phylum of each accepted usage", {
    # Only accepted usages are walked through - a synonym's parent_id is its accepted usage, not its parent
    DBI::dbExecute(con, "CREATE INDEX staging.col_raw_parent ON col_raw (parent_id) WHERE id = accepted_id")
    DBI::dbExecute(con, "CREATE TABLE staging.col_phylum (id TEXT PRIMARY KEY, phylum TEXT) WITHOUT ROWID")
    DBI::dbExecute(con, "INSERT OR IGNORE INTO staging.col_phylum
      WITH RECURSIVE descendant (id, phylum) AS (
        SELECT id, name FROM staging.col_raw WHERE rank = 'phylum' AND id = accepted_id
        UNION
        SELECT child.id, descendant.phylum FROM staging.col_raw AS child
          JOIN descendant ON child.parent_id = descendant.id
          WHERE child.id = child.accepted_id AND child.rank <> 'phylum'
      )
      SELECT id, phylum FROM descendant")
  })
  timed(quiet, "  Writing usages with their phyla", DBI::dbExecute(con, "INSERT INTO col_usage
    SELECT raw.id, raw.parent_id, raw.status, raw.rank, raw.name, raw.name_key, raw.accepted_id, phylum.phylum
      FROM staging.col_raw AS raw LEFT JOIN staging.col_phylum AS phylum ON phylum.id = raw.accepted_id"))
  count
}

#' Open the database of taxonomy dumps
#'
#' Opens the database, building it first from the newest dumps if there is none. Once a week, by default, checks
#' whether newer dumps have been released, and if so says so - the database is only rebuilt by [update_dumps()], so
#' that a run is not changed under its user.
#' @param db_file Path of the database.
#' @param check_days How often to check for newer dumps, in days, or `Inf` never to check.
#' @param quiet If `TRUE`, report nothing.
#' @return The dumps, an object of class `taxonomy_dumps` to be closed with [close_dumps()].
#' @export
#' @examples
#' \dontrun{
#' # The first time, fetches the dumps and builds their database
#' dumps <- open_dumps()
#' resolve_names(dumps, "Typha latifolia", "Tracheophyta")
#' close_dumps(dumps)
#' }
open_dumps <- function(db_file = file.path(dumps_dir(), dumps_db_file), check_days = 7, quiet = FALSE) {
  db_file <- path.expand(db_file)
  if (!file.exists(db_file)) {
    say(quiet, "No database of taxonomy dumps at ", db_file, " - fetching the dumps and building it")
    update_dumps(dirname(db_file), quiet = quiet)
  }
  meta <- dumps_meta(db_file)
  checked_file <- paste0(db_file, ".checked")
  last_checked <- if (file.exists(checked_file)) file.mtime(checked_file) else as.POSIXct(0)
  if (is.finite(check_days) && !is.null(meta$inatRelease) &&
      difftime(Sys.time(), last_checked, units = "days") > check_days) {
    latest <- tryCatch(latest_dump_releases(), error = function(e) NULL)
    if (!is.null(latest)) {
      file.create(checked_file)
      if (!identical(meta$inatRelease, latest$inat_release) || !identical(meta$colRelease, latest$col_release)) {
        say(quiet, "Newer taxonomy dumps are available - iNaturalist ", latest$inat_release, ", COL XR ",
            latest$col_release, " - run update_dumps() to fetch them")
      }
    }
  }
  con <- DBI::dbConnect(RSQLite::SQLite(), db_file, flags = RSQLite::SQLITE_RO)
  dumps <- new.env(parent = emptyenv())
  dumps$con <- con
  dumps$file <- db_file
  dumps$meta <- meta
  # Taxon records read so far, by id, and records of taxa newer than the dumps, from the service
  dumps$records <- new.env(parent = emptyenv())
  class(dumps) <- "taxonomy_dumps"
  dumps
}

#' Open the package's example taxonomy
#'
#' A tiny taxonomy of the cattail genus *Typha*, in the form of the real dumps, built into a database in the session's
#' temporary directory the first time it is asked for. It serves the examples and tests, which then need no download.
#' It holds an active species, a hybrid, a complex sharing a species' name, a taxon gone inactive in iNaturalist, and
#' COL synonyms.
#' @param quiet If `TRUE`, report nothing.
#' @return The dumps, an object of class `taxonomy_dumps` to be closed with [close_dumps()].
#' @export
#' @examples
#' dumps <- example_dumps()
#' dumps
#' close_dumps(dumps)
example_dumps <- function(quiet = TRUE) {
  db_file <- file.path(tempdir(), "taxonomy.assignr-example.sqlite3")
  if (!file.exists(db_file)) {
    build_dumps_db(system.file("extdata", "example-inat-taxa.csv", package = "taxonomy.assignr"),
                   system.file("extdata", "example-NameUsage.tsv", package = "taxonomy.assignr"), db_file,
                   meta = list(inatRelease = "example", colRelease = "example"), quiet = TRUE)
  }
  open_dumps(db_file, check_days = Inf, quiet = quiet)
}

#' Close the database of taxonomy dumps
#'
#' @param dumps The dumps, as opened by [open_dumps()].
#' @return `NULL`, invisibly.
#' @export
#' @examples
#' dumps <- example_dumps()
#' close_dumps(dumps)
close_dumps <- function(dumps) {
  if (DBI::dbIsValid(dumps$con)) {
    DBI::dbDisconnect(dumps$con)
  }
  invisible(NULL)
}

#' @export
print.taxonomy_dumps <- function(x, ...) {
  cat("Taxonomy dumps at ", x$file, ": iNaturalist ", x$meta$inatRelease %||% x$meta$inatTaxa, ", COL XR ",
      x$meta$colRelease %||% x$meta$col, "\n", sep = "")
  invisible(x)
}

# Report progress, unless quiet
say <- function(quiet, ...) {
  if (!quiet) {
    message(...)
  }
}

# Evaluate an expression, reporting how long it took
timed <- function(quiet, label, expr) {
  start <- Sys.time()
  value <- expr
  say(quiet, label, " took ", format(round(difftime(Sys.time(), start, units = "secs"), 1)))
  value
}

# Identify this package to the services it calls
user_agent <- function(req) {
  httr2::req_user_agent(req, paste0("taxonomy.assignr/", utils::packageVersion("taxonomy.assignr"),
                                    " (https://github.com/IMERSS)"))
}

# The left side unless it is NULL - base R's from 4.4
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}
