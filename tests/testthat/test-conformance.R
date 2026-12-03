# Checks the port against the JavaScript pipeline's answers for a real list of names, as written by imerss-bioinfo's
# scripts/taxonomy-dumps/conformanceFixture.js from the same database of dumps. Skipped unless the environment names
# both: TAXONOMY_ASSIGNR_FIXTURE, the fixture, and TAXONOMY_ASSIGNR_DUMPS_DB, the database.
test_that("resolutions, ranks and the taxa table agree with the JavaScript pipeline", {
  fixture_file <- Sys.getenv("TAXONOMY_ASSIGNR_FIXTURE")
  db_file <- Sys.getenv("TAXONOMY_ASSIGNR_DUMPS_DB")
  skip_if(fixture_file == "" || db_file == "", "No conformance fixture and database named")
  fixture <- jsonlite::fromJSON(fixture_file, simplifyVector = FALSE)
  dumps <- open_dumps(db_file, check_days = Inf, quiet = TRUE)
  on.exit(close_dumps(dumps))
  field <- function(entries, name) {
    vapply(entries, function(entry) if (is.null(entry[[name]])) NA_character_ else as.character(entry[[name]]),
           character(1))
  }
  names <- fixture$names
  expect_equal(sanitize_species_name(field(names, "raw")), field(names, "name"))
  resolved <- resolve_names(dumps, field(names, "name"), field(names, "phylum"), field(names, "rank"))
  for (column in c("method", "id", "iNaturalistTaxonName", "candidates", "note")) {
    expect_equal(resolved[[column]], field(names, column), label = column)
  }
  # Offline, the assignment is the dump's
  expect_equal(resolved$id, field(names, "assignedId"))
  for (i in which(!is.na(resolved$id))) {
    expected <- unlist(names[[i]]$ranks)
    expect_equal(lineage_ranks(dumps, resolved$id[i], names(expected)), expected[ranks[ranks %in% names(expected)]],
                 label = paste("ranks of", resolved$id[i]))
  }
  table <- taxa_table(dumps, resolved$id)
  expect_equal(table$id, field(fixture$taxa, "id"))
  expect_equal(table$parentId, field(fixture$taxa, "parentId"))
  expect_equal(table$iNaturalistTaxonName, field(fixture$taxa, "iNaturalistTaxonName"))
  expect_equal(table$rank, field(fixture$taxa, "rank"))
})
