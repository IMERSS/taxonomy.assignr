# The package's example taxonomy, built into a database in a directory, as the real dumps are
build_tiny_dumps <- function(dir) {
  db <- file.path(dir, "dumps.sqlite3")
  build_dumps_db(system.file("extdata", "example-inat-taxa.csv", package = "taxonomy.assignr"),
                 system.file("extdata", "example-NameUsage.tsv", package = "taxonomy.assignr"), db, quiet = TRUE)
  db
}
