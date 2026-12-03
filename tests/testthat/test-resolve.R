test_that("names resolve against the dumps as dumpResolver.js resolves them", {
  dir <- withr_tempdir()
  dumps <- open_dumps(build_tiny_dumps(dir), check_days = Inf, quiet = TRUE)
  on.exit(close_dumps(dumps))
  resolved <- resolve_names(dumps, c("Typha latifolia", "Typha glauca", "Typha oldname", "Typha elongata", "Nothing",
                                     "Typha latifolia"),
                            c("Tracheophyta", "Tracheophyta", "Tracheophyta", "Tracheophyta", "Tracheophyta", ""),
                            c(NA, NA, NA, NA, NA, NA))
  expect_equal(resolved$method, c("inat-exact", "inat-hybrid-sign", "col-synonymy", "unresolved", "unresolved",
                                  "no-phylum"))
  # The species is preferred to the complex of the same name, as the lower rank
  expect_equal(resolved$id, c("62782", "62781", "62782", NA, NA, NA))
  expect_equal(resolved$nameStatus, c("accepted", "unaccepted", "unaccepted", NA, NA, NA))
  expect_equal(resolved$note[3], "inactive-in-iNat in-COL")
  # The complex is chosen where its rank is given
  expect_equal(resolve_names(dumps, "Typha latifolia", "Tracheophyta", "complex")$id, "62784")
  expect_equal(lineage_ranks(dumps, "62782", c("kingdom", "family", "genus", "species")),
               c(kingdom = "Plantae", family = "Typhaceae", genus = "Typha", species = "latifolia"))
  table <- taxa_table(dumps, c("62782", "62781"))
  expect_equal(table$id, c("48460", "47126", "211194", "47163", "47162", "62781", "62782"))
  expect_equal(table$parentId, c(NA, "48460", "47126", "211194", "47163", "47162", "47162"))
})

test_that("an offline assignment fills a data frame from the dumps alone", {
  dir <- withr_tempdir()
  dumps <- open_dumps(build_tiny_dumps(dir), check_days = Inf, quiet = TRUE)
  on.exit(close_dumps(dumps))
  data <- data.frame(scientificName = c("Typha latifolia L.", "Typha sp.", "Typha oldname", "Nothing"),
                     phylum = "Anthophyta")
  pending <- start_assignment(data, "DwCA", dumps = dumps, offline = TRUE, quiet = TRUE)
  expect_true(all(is.na(pending$local$rank)))
  # A strategy naming a rank column the data lacks looks names up with no rank - not with the column's name, as R's
  # partial matching of `$` once gave
  absent <- start_assignment(data, "DwCA", overrides = list(rankField = "taxonRank"), dumps = dumps, offline = TRUE,
                             quiet = TRUE)
  expect_true(all(is.na(absent$local$rank)))
  done <- finish_assignment(pending, dumps, quiet = TRUE)
  expect_equal(done$assigned$iNaturalistTaxonId, c("0", "47162", "62782", "0"))
  expect_equal(done$assigned$nameStatus, c("unknown", "accepted", "unaccepted", "unknown"))
  expect_equal(done$assigned$genus, c(NA, "Typha", "Typha", NA))
  expect_equal(done$mismatches$taxonName, c("Typha latifolia L.", "Nothing"))
  expect_equal(nrow(done$review), 3)
  expect_equal(done$review$apiStatus, rep("offline", 3))
})
