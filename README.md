# taxonomy.assignr

Assigns the taxon names in a data frame to the [iNaturalist](https://www.inaturalist.org) taxonomy.

**What it gives you:**
- **For each row:** the taxon's id, accepted name, name status and higher ranks.
- **A taxa table:** every taxon assigned, with its ancestors, common names and images, as the IMERSS visualisations
  read it.

It is the R counterpart of the `assignBNames.js` script in
[imerss-bioinfo](https://github.com/IMERSS/imerss-bioinfo). It takes the same strategies and gives the same outputs.

## Installation

```r
# From CRAN, once released
install.packages("taxonomy.assignr")
# The development version
# install.packages("remotes")
remotes::install_github("IMERSS/taxonomy.assignr")
```

## Usage

```r
library(taxonomy.assignr)
checklist <- read.csv("checklist.csv")       # with columns scientificName and phylum
result <- assign_taxa(checklist, "DwCA")
result                                       # how many rows were assigned, and by which method
write_assignment(result, "checklist")        # checklist-assigned.csv, checklist-assigned-taxa.csv, ...
```

Without a download, try it on the example taxonomy the package includes:

```r
dumps <- example_dumps()
assign_taxa(data.frame(scientificName = c("Typha latifolia", "Typha x glauca", "Typha oldname"),
                       phylum = "Tracheophyta"), dumps = dumps, offline = TRUE)
```

See `vignette("taxonomy-assignr")` for a walk-through.

## How names are assigned

1. **On your machine, from taxonomy dumps.**
   - **The database:** the first call downloads about 220 MB, iNaturalist's open data taxa table and the newest
     Catalogue of Life Extended Release (COL XR), the release GBIF uses. It builds a 2 GB SQLite database in
     `dumps_dir()` and deletes the downloads. This takes a minute or two on a local disk.
   - **Updates:** the database is only rebuilt when you call `update_dumps()`, so your results don't change
     unexpectedly. Once a week, opening it tells you if a newer release is out.
2. **Exact matches are settled there.** A name matching exactly one active iNaturalist taxon of its phylum needs no
   request, nor does one that matches once a missing hybrid sign is inserted. This is most names: 1,016 of the
   1,102 in the Saanich Peninsula flora.
3. **The rest go to the IMERSS taxon service**, at `api.imerss.org`, as one job. It holds the remaining names, with
   COL's suggestion for each, and the taxa whose common names and images the table needs.
   - **The rate limit:** the service shares iNaturalist's limit of one request every 2 seconds among all its users,
     and caches the answers. A large job may take a while, so `assign_taxa()` reports progress and an expected
     finish.
   - **Collecting later:** `start_assignment()` and `finish_assignment()` split submitting from collecting, even
     across sessions.
4. **The answers are merged.**
   - **Which wins:** iNaturalist's answer prevails, unless it is a fuzzy match or none and COL's synonymy resolved
     the name.
   - **Review:** every name the dumps didn't settle exactly is listed in `result$review`, with both answers.
   - **Out of date:** a cached answer whose taxon the dumps show has gone inactive or been renamed is asked for
     again.

Use `offline = TRUE` to assign from the dumps alone.

## Validation

- **The port:** sanitizing, resolution, ranks and the taxa table are ports of imerss-bioinfo's JavaScript.
  - **Agreement:** on the Saanich Peninsula flora's two checklists, of 1,102 and 5,712 names, they agree with it in
    every method, id, candidate, rank and taxa-table row.
  - **Keeping in step:** a conformance test checks this, given a fixture written by imerss-bioinfo's
    `scripts/taxonomy-dumps/conformanceFixture.js`. Set `TAXONOMY_ASSIGNR_FIXTURE` and `TAXONOMY_ASSIGNR_DUMPS_DB`
    to run it.
- **The database:** `build_dumps_db()` writes a database identical, row for row, to the one imerss-bioinfo's loader
  writes.
- **Against the live service:** the Saanich summary matches its published assignments in 1,097 of 1,102 rows. The
  other five are newer iNaturalist answers or species-versus-autonym choices.

## Not yet supported

- The "bees" strategy, which assigns two names in each row.
- Driver files.
