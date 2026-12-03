test_that("sanitize_species_name agrees with taxonAPICommon.js", {
  cases <- jsonlite::fromJSON(test_path("fixtures", "sanitize.json"))
  expect_equal(sanitize_species_name(cases$name), cases$sanitized)
})

test_that("adapt_phylum maps obsolete phyla onto iNaturalist's", {
  expect_equal(adapt_phylum(c("Anthophyta", "Tracheophyta", "Craniata")), c("Tracheophyta", "Tracheophyta", "Chordata"))
})

test_that("name_key normalises the spacing of hybrid signs", {
  expect_equal(name_key(c("Typha \u00d7glauca", "Typha  \u00d7 glauca ")), rep("Typha \u00d7 glauca", 2))
})
